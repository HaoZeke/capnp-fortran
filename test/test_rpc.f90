!> Two-party RPC over a socketpair, both vats in one process, pumped in
!> lockstep: bootstrap, pipelined and settled calls, capability results,
!> exceptions, finish/release bookkeeping, and the unimplemented reply.
module test_rpc
   use testdrive, only: unittest_type, error_type, check, test_failed, skip_test
   use iso_c_binding, only: c_int, c_ptr, c_size_t, c_loc, c_f_pointer, &
                            c_associated, c_funptr, c_funloc, c_intptr_t
   use capnp
   use rpc_capnp
   ! The vat speaks the three-party network layer, which names a third
   ! vat and carries the join keys; see capnp_rpc.
   use rpc_threeparty_capnp
   use capnp_posix
   use capnp_rpc
   use capnp_rpc_transport
   use rpc_servers
   implicit none

   private
   public :: bind_counting_membrane_policy_t, bind_many_caps_srv_t, &
      bind_own_pipeline_srv_t, bind_peer_cap_srv_t, bind_stage_srv_t, &
      bind_order_srv_t, bind_reflect_srv_t, bind_pump_srv_t, &
      bind_defer_srv_t, bind_selfie_maker_t, bind_selfie_srv_t, &
      bind_quiet_srv_t, bind_read_srv_t, bind_acc_srv_t, &
      bind_fail_stream_t, bind_table_stream_t
   public :: collect_rpc

   type :: counting_membrane_policy_t
   type(rpc_membrane_policy_t) :: pol
      integer :: inbound_calls = 0
      integer :: outbound_calls = 0
      logical :: block = .false.
end type counting_membrane_policy_t

   !> Answers any call with ncaps fresh adders, adder k with base 100*k.
   type :: many_caps_srv_t
   type(rpc_server_t) :: rpc
      integer :: ncaps = 0
end type many_caps_srv_t

   !> Answers any call with one capability: receiverAnswer(qid, [op]),
   !> a pipeline on one of this vat's own questions.
   type :: own_pipeline_srv_t
   type(rpc_server_t) :: rpc
      integer(int64) :: qid = 0_int64
      integer :: op = 0
end type own_pipeline_srv_t

   !> Answers any call with one capability: receiverHosted(peer_id),
   !> written by hand since no API puts an import in results.
   type :: peer_cap_srv_t
   type(rpc_server_t) :: rpc
      integer(int64) :: peer_id = 0_int64
end type peer_cap_srv_t

   type :: stage_srv_t
   type(rpc_server_t) :: rpc
      type(rpc_held_t) :: staged = rpc_held_t()
end type stage_srv_t

   !> Records method ids in the order they are dispatched.
   type :: order_srv_t
   type(rpc_server_t) :: rpc
      integer :: n = 0
      integer :: seen(4) = 0
end type order_srv_t

   !> Returns the caller's own import as `receiverHosted`, the descriptor
   !> C++ writes when a result points back at the peer.
   type :: reflect_srv_t
   type(rpc_server_t) :: rpc
end type reflect_srv_t

   !> Pumps `conn` once while answering, so a message sent after the
   !> call arrives while the answer is pending. It then calls `probe`
   !> once if set, and fails the call (mode 0), returns a cap to `inner`
   !> in pointer 0 (mode 1), returns a struct with no caps (mode 2),
   !> returns a cap pointer to index 5 of an empty cap table (mode 3), or
   !> returns receiverAnswer(ref_id, [1]) in pointer 0 (mode 4), a pipeline
   !> on a question of this vat, returns receiverHosted(ref_id) (mode 5),
   !> or returns a none entry in pointer 0 (mode 6).
   type :: pump_srv_t
   type(rpc_server_t) :: rpc
      type(rpc_conn_t), pointer :: conn => null()
      integer :: mode = 0
      !> Messages pumped before answering.
      integer :: npump = 1
      integer(int64) :: ref_id = 0_int64
      type(rpc_server_t), pointer :: inner => null()
      type(rpc_cap_t) :: probe = rpc_cap_t()
      integer(int64) :: probe_q = -1_int64
      !> Cancel the probe call right after sending it.
      logical :: cancel_probe = .false.
end type pump_srv_t

   !> Defers every call it gets and keeps the latest answer id.
   type :: defer_srv_t
   type(rpc_server_t) :: rpc
      integer(int64) :: last = -1_int64
end type defer_srv_t

   !> Bootstrap that mints an owned selfie_srv_t (method 1, base from the
   !> params).
   type :: selfie_maker_t
   type(rpc_server_t) :: rpc
end type selfie_maker_t

   !> Method 0 answers its own capability, method 1 base + params. A
   !> finalizer counts each free.
   type :: selfie_srv_t
   type(rpc_server_t) :: rpc
      integer(int64) :: base = 0_int64
      type(rpc_server_t), pointer :: me => null()

   contains
      final :: selfie_final
   end type selfie_srv_t

   integer :: selfie_finals = 0

   !> Answers a call and leaves params unread.
   type :: quiet_srv_t
   type(rpc_server_t) :: rpc
      integer :: method = -1
end type quiet_srv_t

   !> Reads the Call's content. how: 0 capnp_list_len, 1 capnp_ptr_list_len,
   !> 2 capnp_total_size, 3 capnp_copy, 4 capnp_ptr_is_null.
   type :: read_srv_t
   type(rpc_server_t) :: rpc
      integer(int64) :: seen = -1_int64
      integer :: how = 0
      integer :: op_err = CAPNP_OK
end type read_srv_t

   !> Exercises one accessor family on an unread Call content handle and
   !> records its status and traversal budget delta.
   type :: acc_srv_t
   type(rpc_server_t) :: rpc
      integer :: mode = 0
      integer :: op_err = -1
      integer(int64) :: delta = -1_int64
      integer(int64) :: after = -1_int64
      logical :: ok = .false.
end type acc_srv_t

   type, extends(rpc_byte_stream_t) :: fail_stream_t
      integer :: accept_sends = 0
   end type fail_stream_t

   !> Serves a segment table of nsegs entries of 0xFFFFFFFF words without
   !> storing it, so a test can reach sizes whose byte count wraps.
   type, extends(rpc_byte_stream_t) :: table_stream_t
      integer(int64) :: nsegs = 1_int64
      integer(int64) :: pos = 0_int64
   end type table_stream_t

   type(rpc_conn_t), target :: cli, srv
   type(echo_srv_t), target :: echo
   type(rpc_server_t), pointer :: boot
   integer :: fda, fdb, err
   logical :: rpc_up = .false.

   integer(c_int), parameter :: SIGALRM = 14_c_int

   interface
      function c_fork() bind(c, name='fork') result(pid)
         import :: c_int
         integer(c_int) :: pid
      end function c_fork

      function c_alarm(seconds) bind(c, name='alarm') result(previous)
         import :: c_int
         integer(c_int), value :: seconds
         integer(c_int) :: previous
      end function c_alarm

      function c_sleep(seconds) bind(c, name='sleep') result(remaining)
         import :: c_int
         integer(c_int), value :: seconds
         integer(c_int) :: remaining
      end function c_sleep

      function c_signal(signum, handler) bind(c, name='signal') result(previous)
         import :: c_int, c_funptr
         integer(c_int), value :: signum
         type(c_funptr), value :: handler
         type(c_funptr) :: previous
      end function c_signal

      function c_siginterrupt(signum, flag) bind(c, name='siginterrupt') result(rc)
         import :: c_int
         integer(c_int), value :: signum, flag
         integer(c_int) :: rc
      end function c_siginterrupt

      function c_waitpid(pid, status, options) bind(c, name='waitpid') result(waited)
         import :: c_int
         integer(c_int), value :: pid, options
         integer(c_int), intent(out) :: status
         integer(c_int) :: waited
      end function c_waitpid

      subroutine c_exit(status) bind(c, name='_exit')
         import :: c_int
         integer(c_int), value :: status
      end subroutine c_exit

      function rpc_frame_job_new(fd, req, req_len) bind(c, name='rpc_frame_job_new') &
         result(job)
         import :: c_int, c_ptr, c_size_t
         integer(c_int), value :: fd
         type(c_ptr), value :: req
         integer(c_size_t), value :: req_len
         type(c_ptr) :: job
      end function rpc_frame_job_new

      function rpc_frame_job_new_split(fd, server_fd, req, req_len) &
         bind(c, name='rpc_frame_job_new_split') result(job)
         import :: c_int, c_ptr, c_size_t
         integer(c_int), value :: fd, server_fd
         type(c_ptr), value :: req
         integer(c_size_t), value :: req_len
         type(c_ptr) :: job
      end function rpc_frame_job_new_split

      function rpc_frame_job_new_at(fd, server_fd, req, req_len, mode, prefix) &
         bind(c, name='rpc_frame_job_new_at') result(job)
         import :: c_int, c_ptr, c_size_t
         integer(c_int), value :: fd, server_fd, mode, prefix
         type(c_ptr), value :: req
         integer(c_size_t), value :: req_len
         type(c_ptr) :: job
      end function rpc_frame_job_new_at

      function rpc_frame_queued(fd) bind(c, name='rpc_frame_queued') result(n)
         import :: c_int
         integer(c_int), value :: fd
         integer(c_int) :: n
      end function rpc_frame_queued

      subroutine rpc_frame_enlarge(fd) bind(c, name='rpc_frame_enlarge')
         import :: c_int
         integer(c_int), value :: fd
      end subroutine rpc_frame_enlarge

      function rpc_frame_start(job) bind(c, name='rpc_frame_start') result(rc)
         import :: c_ptr, c_int
         type(c_ptr), value :: job
         integer(c_int) :: rc
      end function rpc_frame_start

      function rpc_frame_finish(job) bind(c, name='rpc_frame_finish') result(rc)
         import :: c_ptr, c_int
         type(c_ptr), value :: job
         integer(c_int) :: rc
      end function rpc_frame_finish

      function rpc_frame_reply_ptr(job) bind(c, name='rpc_frame_reply_ptr') result(ptr)
         import :: c_ptr
         type(c_ptr), value :: job
         type(c_ptr) :: ptr
      end function rpc_frame_reply_ptr

      function rpc_frame_reply_len(job) bind(c, name='rpc_frame_reply_len') result(n)
         import :: c_ptr, c_size_t
         type(c_ptr), value :: job
         integer(c_size_t) :: n
      end function rpc_frame_reply_len

      function rpc_frame_reply_err(job) bind(c, name='rpc_frame_reply_err') result(rc)
         import :: c_ptr, c_int
         type(c_ptr), value :: job
         integer(c_int) :: rc
      end function rpc_frame_reply_err

      subroutine rpc_frame_job_free(job) bind(c, name='rpc_frame_job_free')
         import :: c_ptr
         type(c_ptr), value :: job
      end subroutine rpc_frame_job_free
   end interface


contains

   subroutine collect_rpc(testsuite)
      type(unittest_type), allocatable, intent(out) :: testsuite(:)
      ! Ordered cases. They share one socketpair, so a failure
      ! names the check and the later checks still run.
      call bind_echo_srv_t(echo)
      allocate (testsuite(162))
      testsuite(1)%name = "rpc-bootstrap-and-echo"
      testsuite(1)%test => w_bootstrap_and_echo
      testsuite(2)%name = "rpc-cap-result-and-pipeline"
      testsuite(2)%test => w_cap_result_and_pipeline
      testsuite(3)%name = "rpc-exception"
      testsuite(3)%test => w_exception
      testsuite(4)%name = "rpc-unimplemented"
      testsuite(4)%test => w_unimplemented
      testsuite(5)%name = "rpc-persistent-save"
      testsuite(5)%test => w_persistent_save
      testsuite(6)%name = "rpc-resolve-and-tail-calls"
      testsuite(6)%test => w_resolve_and_tail_calls
      testsuite(7)%name = "rpc-sender-promise-import"
      testsuite(7)%test => w_sender_promise_import
      testsuite(8)%name = "rpc-disembargo-echo"
      testsuite(8)%test => w_disembargo_echo
      testsuite(9)%name = "rpc-disembargo-promised-answer"
      testsuite(9)%test => w_disembargo_promised_answer
      testsuite(10)%name = "rpc-disembargo-receiver-loopback-absorbed"
      testsuite(10)%test => w_disembargo_receiver_loopback_absorbed
      testsuite(11)%name = "rpc-pump-poll"
      testsuite(11)%test => w_pump_poll
      testsuite(12)%name = "rpc-provide-and-accept"
      testsuite(12)%test => w_provide_and_accept
      testsuite(13)%name = "rpc-accept-unknown-nonce"
      testsuite(13)%test => w_accept_unknown_nonce
      testsuite(14)%name = "rpc-provide-unhosted"
      testsuite(14)%test => w_provide_unhosted
      testsuite(15)%name = "rpc-two-provisions-independent"
      testsuite(15)%test => w_two_provisions_independent
      testsuite(16)%name = "rpc-accept-embargo"
      testsuite(16)%test => w_accept_embargo
      testsuite(17)%name = "rpc-third-party-introduction"
      testsuite(17)%test => w_third_party_introduction
      testsuite(18)%name = "rpc-introduction-in-an-answer"
      testsuite(18)%test => w_introduction_in_an_answer
      testsuite(19)%name = "rpc-overlong-host-refused"
      testsuite(19)%test => w_overlong_host_refused
      testsuite(20)%name = "rpc-reference-introduction"
      testsuite(20)%test => w_reference_introduction
      testsuite(21)%name = "rpc-reference-frames"
      testsuite(21)%test => w_reference_frames
      testsuite(22)%name = "rpc-join-same-capability"
      testsuite(22)%test => w_join_same_capability
      testsuite(23)%name = "rpc-join-unresolvable-part"
      testsuite(23)%test => w_join_unresolvable_part
      testsuite(24)%name = "rpc-join-all-parts-unresolvable"
      testsuite(24)%test => w_join_all_parts_unresolvable
      testsuite(25)%name = "rpc-join-client-api"
      testsuite(25)%test => w_join_client_api
      testsuite(26)%name = "rpc-join-incomplete-set-is-silent"
      testsuite(26)%test => w_join_incomplete_set_is_silent
      testsuite(27)%name = "rpc-join-finish-one-part"
      testsuite(27)%test => w_join_finish_one_part
      testsuite(28)%name = "rpc-join-send-unwinds"
      testsuite(28)%test => w_join_send_unwinds
      testsuite(29)%name = "rpc-join-finish-releases-cap"
      testsuite(29)%test => w_join_finish_releases_cap
      testsuite(30)%name = "rpc-abandoned-join-cleared"
      testsuite(30)%test => w_abandoned_join_cleared
      testsuite(31)%name = "rpc-finish-provide-qid"
      testsuite(31)%test => w_finish_provide_qid
      testsuite(32)%name = "rpc-request-cancellation"
      testsuite(32)%test => w_request_cancellation
      testsuite(33)%name = "rpc-cancel-reserves-qid"
      testsuite(33)%test => w_cancel_reserves_qid
      testsuite(34)%name = "rpc-send-failure-releases-qid"
      testsuite(34)%test => w_send_failure_releases_qid
      testsuite(35)%name = "rpc-call-send-failure-releases"
      testsuite(35)%test => w_call_send_failure_releases
      testsuite(36)%name = "rpc-malformed-root-is-freed"
      testsuite(36)%test => w_malformed_root_is_freed
      testsuite(37)%name = "rpc-membrane-unwrap-frees"
      testsuite(37)%test => w_membrane_unwrap_frees
      testsuite(38)%name = "rpc-provide-overrelease-keeps-server"
      testsuite(38)%test => w_provide_overrelease_keeps_server
      testsuite(39)%name = "rpc-embargo-finish-answers-recipient"
      testsuite(39)%test => w_embargo_finish_answers_recipient
      testsuite(40)%name = "rpc-accept-finish-releases-cap"
      testsuite(40)%test => w_accept_finish_releases_cap
      testsuite(41)%name = "rpc-accept-finish-after-embargo"
      testsuite(41)%test => w_accept_finish_after_embargo
      testsuite(42)%name = "rpc-embargo-recipient-close"
      testsuite(42)%test => w_embargo_recipient_close
      testsuite(43)%name = "rpc-membrane"
      testsuite(43)%test => w_membrane
      testsuite(44)%name = "rpc-export-table-full"
      testsuite(44)%test => w_export_table_full
      testsuite(45)%name = "rpc-pluggable-transport"
      testsuite(45)%test => w_pluggable_transport
      testsuite(46)%name = "rpc-dial-guard"
      testsuite(46)%test => w_dial_guard
      testsuite(47)%name = "rpc-question-id-duplicate"
      testsuite(47)%test => w_question_id_duplicate
      testsuite(48)%name = "rpc-question-id-out-of-range"
      testsuite(48)%test => w_question_id_out_of_range
      testsuite(49)%name = "rpc-duplicate-return"
      testsuite(49)%test => w_duplicate_return
      testsuite(50)%name = "rpc-take-from-normal-answer"
      testsuite(50)%test => w_take_from_normal_answer
      testsuite(51)%name = "rpc-resolve-to-hosted"
      testsuite(51)%test => w_resolve_to_hosted
      testsuite(52)%name = "rpc-resolve-none"
      testsuite(52)%test => w_resolve_none
      testsuite(53)%name = "rpc-resolve-non-promise"
      testsuite(53)%test => w_resolve_non_promise
      testsuite(54)%name = "rpc-resolve-exception"
      testsuite(54)%test => w_resolve_exception
      testsuite(55)%name = "rpc-resolve-embargo"
      testsuite(55)%test => w_resolve_embargo
      testsuite(56)%name = "rpc-join-duplicate-qid"
      testsuite(56)%test => w_join_duplicate_qid
      testsuite(57)%name = "rpc-disembargo-provide-wrong-conn"
      testsuite(57)%test => w_disembargo_provide_wrong_conn
      testsuite(58)%name = "rpc-third-party-tail-aborts"
      testsuite(58)%test => w_third_party_tail_aborts
      testsuite(59)%name = "rpc-yourself-splice"
      testsuite(59)%test => w_yourself_splice
      testsuite(60)%name = "rpc-release-live-over"
      testsuite(60)%test => w_release_live_over
      testsuite(61)%name = "rpc-call-order"
      testsuite(61)%test => w_call_order
      testsuite(62)%name = "rpc-call-missing-export"
      testsuite(62)%test => w_call_missing_export
      testsuite(63)%name = "rpc-return-unknown-question"
      testsuite(63)%test => w_return_unknown_question
      testsuite(64)%name = "rpc-return-after-finish"
      testsuite(64)%test => w_return_after_finish
      testsuite(65)%name = "rpc-return-answer-id-64"
      testsuite(65)%test => w_return_answer_id_64
      testsuite(66)%name = "rpc-return-high-bit-ignored"
      testsuite(66)%test => w_return_high_bit_ignored
      testsuite(67)%name = "rpc-return-falsely-canceled"
      testsuite(67)%test => w_return_falsely_canceled
      testsuite(68)%name = "rpc-return-canceled-after-cancel"
      testsuite(68)%test => w_return_canceled_after_cancel
      testsuite(69)%name = "rpc-return-elsewhere-not-tail"
      testsuite(69)%test => w_return_elsewhere_not_tail
      testsuite(70)%name = "rpc-tail-return-with-results"
      testsuite(70)%test => w_tail_return_with_results
      testsuite(71)%name = "rpc-tail-return-with-exception"
      testsuite(71)%test => w_tail_return_with_exception
      testsuite(72)%name = "rpc-resolve-second-ignored"
      testsuite(72)%test => w_resolve_second_ignored
      testsuite(73)%name = "rpc-unimplemented-bootstrap"
      testsuite(73)%test => w_unimplemented_bootstrap
      testsuite(74)%name = "rpc-embargo-queues-locally"
      testsuite(74)%test => w_embargo_queues_locally
      testsuite(75)%name = "rpc-no-finish-needed"
      testsuite(75)%test => w_no_finish_needed
      testsuite(76)%name = "rpc-resolve-accepted"
      testsuite(76)%test => w_resolve_accepted
      testsuite(77)%name = "rpc-unknown-tags"
      testsuite(77)%test => w_unknown_tags
      testsuite(78)%name = "rpc-resolve-chained-local"
      testsuite(78)%test => w_resolve_chained_local
      testsuite(79)%name = "rpc-resolve-reused-id-target"
      testsuite(79)%test => w_resolve_reused_id_target
      testsuite(80)%name = "rpc-resolve-released-no-embargo"
      testsuite(80)%test => w_resolve_released_no_embargo
      testsuite(81)%name = "rpc-reused-handle-provide-join"
      testsuite(81)%test => w_reused_handle_provide_join
      testsuite(82)%name = "rpc-resolve-remote-reused-id"
      testsuite(82)%test => w_resolve_remote_reused_id
      testsuite(83)%name = "rpc-sender-loopback-echo"
      testsuite(83)%test => w_sender_loopback_echo
      testsuite(84)%name = "rpc-result-third-party-vine"
      testsuite(84)%test => w_result_third_party_vine
      testsuite(85)%name = "rpc-result-third-party-vine-finish"
      testsuite(85)%test => w_result_third_party_vine_finish
      testsuite(86)%name = "rpc-result-third-party-vine-reused-id"
      testsuite(86)%test => w_result_third_party_vine_reused_id
      testsuite(87)%name = "rpc-delayed-result-cap-reused-id"
      testsuite(87)%test => w_delayed_result_cap_reused_id
      testsuite(88)%name = "rpc-resolve-multiref-release"
      testsuite(88)%test => w_resolve_multiref_release
      testsuite(89)%name = "rpc-disembargo-promised-bad-walk"
      testsuite(89)%test => w_disembargo_promised_bad_walk
      testsuite(90)%name = "rpc-vine-done-after-finish-reused-id"
      testsuite(90)%test => w_vine_done_after_finish_reused_id
      testsuite(91)%name = "rpc-shutdown"
      testsuite(91)%test => w_shutdown
      testsuite(92)%name = "rpc-finish-after-resolve"
      testsuite(92)%test => w_finish_after_resolve
      testsuite(93)%name = "rpc-vine-finish-shared-id"
      testsuite(93)%test => w_vine_finish_shared_id
      testsuite(94)%name = "rpc-vine-done-shared-id-finish"
      testsuite(94)%test => w_vine_done_shared_id_finish
      testsuite(95)%name = "rpc-vine-past-sixteen-caps"
      testsuite(95)%test => w_vine_past_sixteen_caps
      testsuite(96)%name = "rpc-resolve-invalid-receiver-hosted"
      testsuite(96)%test => w_resolve_invalid_receiver_hosted
      testsuite(97)%name = "rpc-resolve-receiver-answer-walk"
      testsuite(97)%test => w_resolve_receiver_answer_walk
      testsuite(98)%name = "rpc-resolve-pending-receiver-answer"
      testsuite(98)%test => w_resolve_pending_receiver_answer
      testsuite(99)%name = "rpc-resolve-receiver-answer-reflected-caps"
      testsuite(99)%test => w_resolve_receiver_answer_reflected_caps
      testsuite(100)%name = "rpc-resolve-receiver-answer-exception"
      testsuite(100)%test => w_resolve_receiver_answer_exception
      testsuite(101)%name = "rpc-resolve-receiver-answer-bad-cap-index"
      testsuite(101)%test => w_resolve_receiver_answer_bad_cap_index
      testsuite(102)%name = "rpc-finish-released-result-export"
      testsuite(102)%test => w_finish_released_result_export
      testsuite(103)%name = "rpc-resolve-unknown-receiver-answer"
      testsuite(103)%test => w_resolve_unknown_receiver_answer
      testsuite(104)%name = "rpc-call-bootstrap-answer-transform"
      testsuite(104)%test => w_call_bootstrap_answer_transform
      testsuite(105)%name = "rpc-resolve-pending-receiver-answer-errors"
      testsuite(105)%test => w_resolve_pending_receiver_answer_errors
      testsuite(106)%name = "rpc-call-promised-answer-outcomes"
      testsuite(106)%test => w_call_promised_answer_outcomes
      testsuite(107)%name = "rpc-call-pending-promised-answer"
      testsuite(107)%test => w_call_pending_promised_answer
      testsuite(108)%name = "rpc-finish-before-return-answers"
      testsuite(108)%test => w_finish_before_return_answers
      testsuite(109)%name = "rpc-resolve-unknown-promise-reads-answer"
      testsuite(109)%test => w_resolve_unknown_promise_reads_answer
      testsuite(110)%name = "rpc-cancel-call-on-pending-answer"
      testsuite(110)%test => w_cancel_call_on_pending_answer
      testsuite(111)%name = "rpc-close-forgets-introductions"
      testsuite(111)%test => w_close_forgets_introductions
      testsuite(112)%name = "rpc-seventy-concurrent-questions"
      testsuite(112)%test => w_seventy_concurrent_questions
      testsuite(113)%name = "rpc-seventy-live-exports"
      testsuite(113)%test => w_seventy_live_exports
      testsuite(114)%name = "rpc-twenty-caps-in-one-result"
      testsuite(114)%test => w_twenty_caps_in_one_result
      testsuite(115)%name = "rpc-pipelined-call-to-import-is-forwarded"
      testsuite(115)%test => w_pipelined_call_to_import_is_forwarded
      testsuite(116)%name = "rpc-resolve-to-own-receiver-answer"
      testsuite(116)%test => w_resolve_to_own_receiver_answer
      testsuite(117)%name = "rpc-queued-call-is-retargeted"
      testsuite(117)%test => w_queued_call_is_retargeted
      testsuite(118)%name = "rpc-take-answer-keeps-promise-transform"
      testsuite(118)%test => w_take_answer_keeps_promise_transform
      testsuite(119)%name = "rpc-finish-cancels-queued-call"
      testsuite(119)%test => w_finish_cancels_queued_call
      testsuite(120)%name = "rpc-early-finish-keeps-queued-call"
      testsuite(120)%test => w_early_finish_keeps_queued_call
      testsuite(121)%name = "rpc-disembargo-on-forwarded-answer"
      testsuite(121)%test => w_disembargo_on_forwarded_answer
      testsuite(122)%name = "rpc-forward-answer-param"
      testsuite(122)%test => w_forward_answer_param
      testsuite(123)%name = "rpc-forward-releases-param-caps"
      testsuite(123)%test => w_forward_releases_param_caps
      testsuite(124)%name = "rpc-forward-opp-keeps-param-caps"
      testsuite(124)%test => w_forward_opp_keeps_param_caps
      testsuite(125)%name = "rpc-pipeline-on-none-entry"
      testsuite(125)%test => w_pipeline_on_none_entry
      testsuite(126)%name = "rpc-resolve-unknown-descriptor-aborts"
      testsuite(126)%test => w_resolve_unknown_descriptor_aborts
      testsuite(127)%name = "rpc-forward-needs-live-question"
      testsuite(127)%test => w_forward_needs_live_question
      testsuite(128)%name = "rpc-finish-after-abort-is-silent"
      testsuite(128)%test => w_finish_after_abort_is_silent
      testsuite(129)%name = "rpc-peer-eof-gets-abort"
      testsuite(129)%test => w_peer_eof_gets_abort
      testsuite(130)%name = "rpc-param-caps-released-at-finish"
      testsuite(130)%test => w_param_caps_released_at_finish
      testsuite(131)%name = "rpc-param-promise-resolve-releases"
      testsuite(131)%test => w_param_promise_resolve_releases
      testsuite(132)%name = "rpc-only-pipeline-call-sends-no-return"
      testsuite(132)%test => w_only_pipeline_call_sends_no_return
      testsuite(133)%name = "rpc-return-after-finish-is-legal"
      testsuite(133)%test => w_return_after_finish_is_legal
      testsuite(134)%name = "rpc-elsewhere-keeps-param-caps"
      testsuite(134)%test => w_elsewhere_keeps_param_caps
      testsuite(135)%name = "rpc-no-pipelining-answer-refuses-pipeline"
      testsuite(135)%test => w_no_pipelining_answer_refuses_pipeline
      testsuite(136)%name = "rpc-finish-queued-yourself-call"
      testsuite(136)%test => w_finish_queued_yourself_call
      testsuite(137)%name = "rpc-no-pipelining-broken-target"
      testsuite(137)%test => w_no_pipelining_broken_target
      testsuite(138)%name = "rpc-deferred-call-answers-later"
      testsuite(138)%test => w_deferred_call_answers_later
      testsuite(139)%name = "rpc-queued-call-param-promise-resolve"
      testsuite(139)%test => w_queued_call_param_promise_resolve
      testsuite(140)%name = "rpc-param-promise-resolves-twice"
      testsuite(140)%test => w_param_promise_resolves_twice
      testsuite(141)%name = "rpc-forward-drops-unreferenced-caps"
      testsuite(141)%test => w_forward_drops_unreferenced_caps
      testsuite(142)%name = "rpc-released-result-export-id-reused"
      testsuite(142)%test => w_released_result_export_id_reused
      testsuite(143)%name = "rpc-npp-call-forwards-plain"
      testsuite(143)%test => w_npp_call_forwards_plain
      testsuite(144)%name = "rpc-failed-plain-forward-finishes"
      testsuite(144)%test => w_failed_plain_forward_finishes
      testsuite(145)%name = "rpc-quiet-results-take-no-export-id"
      testsuite(145)%test => w_quiet_results_take_no_export_id
      testsuite(146)%name = "rpc-npp-walk-aborts-on-bad-path"
      testsuite(146)%test => w_npp_walk_aborts_on_bad_path
      testsuite(147)%name = "rpc-forwarded-promise-resolve-disembargo"
      testsuite(147)%test => w_forwarded_promise_resolve_disembargo
      testsuite(148)%name = "rpc-deferred-call-frees-released-id"
      testsuite(148)%test => w_deferred_call_frees_released_id
      testsuite(149)%name = "posix-recv-eintr-retried"
      testsuite(149)%test => t_recv_all_retries_eintr
      testsuite(150)%name = "rpc-framing-511-accepted"
      testsuite(150)%test => t_framing_511_accepted
      testsuite(151)%name = "rpc-framing-512-rejected"
      testsuite(151)%test => t_framing_512_rejected
      testsuite(152)%name = "rpc-framing-oversized-rejected"
      testsuite(152)%test => t_framing_oversized_rejected
      testsuite(153)%name = "rpc-framing-negative-traversal-rejected"
      testsuite(153)%test => t_framing_negative_traversal_rejected
      testsuite(154)%name = "rpc-framing-short-and-padded"
      testsuite(154)%test => t_framing_short_and_padded
      testsuite(155)%name = "rpc-resolve-long-chain-release"
      testsuite(155)%test => t_resolve_long_chain_release
      testsuite(156)%name = "rpc-framing-segment-size-overflow"
      testsuite(156)%test => t_framing_segment_size_overflow
      testsuite(157)%name = "rpc-take-from-canceled-missing"
      testsuite(157)%test => w_take_from_canceled_missing
      testsuite(158)%name = "rpc-take-from-live-missing"
      testsuite(158)%test => w_take_from_live_missing
      testsuite(159)%name = "rpc-cpp14-unimplemented-echo"
      testsuite(159)%test => t_cpp14_unimplemented_echo
      testsuite(160)%name = "rpc-cpp14-copy-fail-abort"
      testsuite(160)%test => t_cpp14_copy_fail_abort
      testsuite(161)%name = "rpc-cpp14-traversal-boundary"
      testsuite(161)%test => t_cpp14_traversal_boundary
      testsuite(162)%name = "rpc-cpp14-buffer-read"
      testsuite(162)%test => t_cpp14_buffer_read
   end subroutine collect_rpc

   subroutine check_(error, cond, name)
      type(error_type), allocatable, intent(inout) :: error
      logical, intent(in) :: cond
      character(len=*), intent(in) :: name
      call bind_echo_srv_t(echo)
      if (allocated(error)) return
      call check(error, cond, name)
   end subroutine check_

   subroutine alarm_handler(signum) bind(c)
      integer(c_int), value :: signum
   end subroutine alarm_handler

   !> A signal that interrupts recv() must not turn a live socket into I/O
   !> failure. The child sends after SIGALRM has interrupted the parent.
   subroutine t_recv_all_retries_eintr(error)
      type(error_type), allocatable, intent(out) :: error
      integer(int8) :: sent(0:3), received(0:3)
      integer :: fa, fb, e
      integer(c_int) :: pid, status, ignored, waited
      type(c_funptr) :: previous

      call bind_echo_srv_t(echo)
      sent = [11_int8, 22_int8, 33_int8, 44_int8]
      received = -1_int8
      call px_socketpair(fa, fb, e)
      call check_(error, e == CAPNP_OK, 'posix EINTR: socketpair')
      if (allocated(error)) return

      pid = c_fork()
      call check_(error, pid >= 0_c_int, 'posix EINTR: fork')
      if (pid == 0_c_int) then
         ignored = c_sleep(2_c_int)
         call px_send_all(fa, sent, e)
         call px_close(fa)
         call px_close(fb)
         if (e == CAPNP_OK) then
            call c_exit(0_c_int)
         else
            call c_exit(1_c_int)
         end if
      end if
      if (.not. allocated(error)) then
         previous = c_signal(SIGALRM, c_funloc(alarm_handler))
         ignored = c_siginterrupt(SIGALRM, 1_c_int)
         ignored = c_alarm(1_c_int)
         call px_recv_all(fb, received, e)
         ignored = c_alarm(0_c_int)
         previous = c_signal(SIGALRM, previous)
         ignored = c_siginterrupt(SIGALRM, 0_c_int)
         call check_(error, e == CAPNP_OK, 'posix EINTR: recv retried')
         call check_(error, all(received == sent), 'posix EINTR: payload intact')
      end if
      waited = c_waitpid(pid, status, 0_c_int)
      call check_(error, waited == pid .and. status == 0_c_int, 'posix EINTR: child exits cleanly')
      call px_close(fa)
      call px_close(fb)
   end subroutine t_recv_all_retries_eintr

   subroutine many_caps_dispatch(self, ctx, err)
      type(many_caps_srv_t), intent(inout) :: self
      type(rpc_call_ctx_t), intent(inout) :: ctx
      integer, intent(out) :: err
      type(adder_srv_t), pointer :: ad
      type(rpc_server_t), pointer :: sp
      type(capnp_ptr_t) :: s
      integer :: k, idx
      call bind_echo_srv_t(echo)
      s = capnp_new_struct(ctx%rmsg, 0, self%ncaps, err)
      if (err /= CAPNP_OK) return
      do k = 0, self%ncaps - 1
         allocate (ad)
         call bind_adder_srv_t(ad)
         ad%base = int(100 * k, int64)
         sp => ad%rpc
         idx = rpc_ctx_export_cap(ctx, sp, err, owned=.true.)
         if (err /= CAPNP_OK) then
            deallocate (ad)
            return
         end if
         call capnp_setp(s, k, rpc_make_cap_ptr(ctx%rmsg, idx), err)
         if (err /= CAPNP_OK) return
      end do
      call payload_content_set(ctx%results, s, err)
   end subroutine many_caps_dispatch

   subroutine own_pipeline_dispatch(self, ctx, err)
      type(own_pipeline_srv_t), intent(inout) :: self
      type(rpc_call_ctx_t), intent(inout) :: ctx
      integer, intent(out) :: err
      type(capnp_ptr_t) :: s, ctab, ops
      type(cap_descriptor_t) :: cd
      type(promised_answer_t) :: pa
      type(promised_answer_op_t) :: op
      call bind_echo_srv_t(echo)
      s = capnp_new_struct(ctx%rmsg, 0, 1, err)
      if (err == CAPNP_OK) call capnp_setp(s, 0, rpc_make_cap_ptr(ctx%rmsg, 0), err)
      if (err == CAPNP_OK) call payload_content_set(ctx%results, s, err)
      if (err == CAPNP_OK) ctab = payload_cap_table_init(ctx%results, 1_int64, err)
      if (err == CAPNP_OK) cd%p = capnp_list_get_struct(ctab, 0, err)
      if (err == CAPNP_OK) pa = cap_descriptor_receiver_answer_init(cd, err)
      if (err == CAPNP_OK) call promised_answer_question_id_set(pa, self%qid, err)
      if (err == CAPNP_OK) ops = promised_answer_transform_init(pa, 1_int64, err)
      if (err == CAPNP_OK) op%p = capnp_list_get_struct(ops, 0, err)
      if (err == CAPNP_OK) call promised_answer_op_get_pointer_field_set(op, self%op, err)
   end subroutine own_pipeline_dispatch

   subroutine peer_cap_dispatch(self, ctx, err)
      type(peer_cap_srv_t), intent(inout) :: self
      type(rpc_call_ctx_t), intent(inout) :: ctx
      integer, intent(out) :: err
      type(capnp_ptr_t) :: s, ctab
      type(cap_descriptor_t) :: cd
      call bind_echo_srv_t(echo)
      s = capnp_new_struct(ctx%rmsg, 0, 1, err)
      if (err == CAPNP_OK) call capnp_setp(s, 0, rpc_make_cap_ptr(ctx%rmsg, 0), err)
      if (err == CAPNP_OK) call payload_content_set(ctx%results, s, err)
      if (err == CAPNP_OK) ctab = payload_cap_table_init(ctx%results, 1_int64, err)
      if (err == CAPNP_OK) cd%p = capnp_list_get_struct(ctab, 0, err)
      if (err == CAPNP_OK) call cap_descriptor_receiver_hosted_set(cd, self%peer_id, err)
   end subroutine peer_cap_dispatch

   subroutine reset_pump(p)
      type(pump_srv_t), intent(out) :: p
      ! intent(out) applies the component defaults without a constructor.
      p%npump = 1
   end subroutine reset_pump

   subroutine stage_srv_dispatch(self, ctx, err)
      type(stage_srv_t), intent(inout) :: self
      type(rpc_call_ctx_t), intent(inout) :: ctx
      integer, intent(out) :: err
      call bind_echo_srv_t(echo)
      err = CAPNP_OK
      if (.not. held_live(self%staged)) then
         err = CAPNP_ERR_ARG
         return
      end if
      ctx%staged(0)%s = self%staged
      ctx%nexp = 1
   end subroutine stage_srv_dispatch

   subroutine order_dispatch(self, ctx, err)
      type(order_srv_t), intent(inout) :: self
      type(rpc_call_ctx_t), intent(inout) :: ctx
      integer, intent(out) :: err
      type(capnp_ptr_t) :: s
      call bind_echo_srv_t(echo)
      err = CAPNP_OK
      self%n = self%n + 1
      if (self%n <= size(self%seen)) self%seen(self%n) = ctx%method_id
      s = capnp_new_struct(ctx%rmsg, 0, 0, err)
      if (err == CAPNP_OK) call payload_content_set(ctx%results, s, err)
   end subroutine order_dispatch

   subroutine counting_inbound_call(self, interface_id, method_id, err)
      type(counting_membrane_policy_t), intent(inout) :: self
      integer(int64), intent(in) :: interface_id
      integer, intent(in) :: method_id
      integer, intent(out) :: err
      call bind_echo_srv_t(echo)
      self%inbound_calls = self%inbound_calls + 1
      if (method_id < 0) self%inbound_calls = self%inbound_calls + int(interface_id)
      if (self%block) then
         err = RPC_ERR_EXCEPTION
      else
         err = CAPNP_OK
      end if
   end subroutine counting_inbound_call

   subroutine counting_outbound_call(self, interface_id, method_id, err)
      type(counting_membrane_policy_t), intent(inout) :: self
      integer(int64), intent(in) :: interface_id
      integer, intent(in) :: method_id
      integer, intent(out) :: err
      call bind_echo_srv_t(echo)
      self%outbound_calls = self%outbound_calls + 1
      if (method_id < 0) self%outbound_calls = self%outbound_calls + int(interface_id)
      if (self%block) then
         err = RPC_ERR_EXCEPTION
      else
         err = CAPNP_OK
      end if
   end subroutine counting_outbound_call

   subroutine ensure_rpc(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      if (rpc_up) return
      call px_socketpair(fda, fdb, err)
      if (err /= CAPNP_OK) then
         call test_failed(error, 'rpc: socketpair')
         return
      end if
      boot => echo%rpc
      call rpc_conn_init(srv, fdb, boot)
      boot => null()
      call rpc_conn_init(cli, fda)
      rpc_up = .true.
   end subroutine ensure_rpc

   subroutine w_no_finish_needed(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_no_finish_needed(error)
   end subroutine w_no_finish_needed

   subroutine w_resolve_accepted(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_resolve_accepted(error)
   end subroutine w_resolve_accepted

   subroutine w_unknown_tags(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_unknown_tags(error)
   end subroutine w_unknown_tags

   subroutine w_resolve_chained_local(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_resolve_chained_local(error)
   end subroutine w_resolve_chained_local

   subroutine w_resolve_reused_id_target(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_resolve_reused_id_target(error)
   end subroutine w_resolve_reused_id_target

   subroutine w_resolve_released_no_embargo(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_resolve_released_no_embargo(error)
   end subroutine w_resolve_released_no_embargo

   subroutine w_reused_handle_provide_join(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_reused_handle_provide_join(error)
   end subroutine w_reused_handle_provide_join

   subroutine w_resolve_remote_reused_id(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_resolve_remote_reused_id(error)
   end subroutine w_resolve_remote_reused_id

   subroutine reflect_dispatch(self, ctx, err)
      type(reflect_srv_t), intent(inout) :: self
      type(rpc_call_ctx_t), intent(inout) :: ctx
      integer, intent(out) :: err
      type(capnp_ptr_t) :: ctab
      type(cap_descriptor_t) :: cd
      call bind_echo_srv_t(echo)
      err = CAPNP_OK
      if (ctx%method_id < 0) then
         err = CAPNP_ERR_ARG
         return
      end if
      ctab = payload_cap_table_init(ctx%results, 1_int64, err)
      if (err /= CAPNP_OK) return
      cd%p = capnp_list_get_struct(ctab, 0, err)
      if (err /= CAPNP_OK) return
      call cap_descriptor_receiver_hosted_set(cd, 4_int64, err)
      if (err /= CAPNP_OK) return
      call payload_content_set(ctx%results, rpc_make_cap_ptr(ctx%rmsg, 0), err)
   end subroutine reflect_dispatch

   subroutine selfie_final(self)
      type(selfie_srv_t), intent(inout) :: self
      selfie_finals = selfie_finals + 1
   end subroutine selfie_final

   subroutine selfie_maker_dispatch(self, ctx, err)
      type(selfie_maker_t), intent(inout) :: self
      type(rpc_call_ctx_t), intent(inout) :: ctx
      integer, intent(out) :: err
      type(selfie_srv_t), pointer :: t
      type(rpc_server_t), pointer :: sp
      type(capnp_ptr_t) :: s
      integer :: idx
      call bind_echo_srv_t(echo)
      err = CAPNP_OK
      allocate (t)
      call bind_selfie_srv_t(t)
      t%base = capnp_get_i64(ctx%params, 0_int64)
      t%me => t%rpc
      sp => t%rpc
      idx = rpc_ctx_export_cap(ctx, sp, err, owned=.true.)
      if (err /= CAPNP_OK) then
         deallocate (t)
         return
      end if
      s = capnp_new_struct(ctx%rmsg, 0, 1, err)
      if (err == CAPNP_OK) call capnp_setp(s, 0, rpc_make_cap_ptr(ctx%rmsg, idx), err)
      if (err == CAPNP_OK) call payload_content_set(ctx%results, s, err)
   end subroutine selfie_maker_dispatch

   subroutine selfie_dispatch(self, ctx, err)
      type(selfie_srv_t), intent(inout) :: self
      type(rpc_call_ctx_t), intent(inout) :: ctx
      integer, intent(out) :: err
      type(capnp_ptr_t) :: s
      integer :: idx
      call bind_echo_srv_t(echo)
      err = CAPNP_OK
      select case (ctx%method_id)
      case (0)
         idx = rpc_ctx_export_cap(ctx, self%me, err)
         if (err /= CAPNP_OK) return
         s = capnp_new_struct(ctx%rmsg, 0, 1, err)
         if (err == CAPNP_OK) call capnp_setp(s, 0, rpc_make_cap_ptr(ctx%rmsg, idx), err)
         if (err == CAPNP_OK) call payload_content_set(ctx%results, s, err)
      case (1)
         s = capnp_new_struct(ctx%rmsg, 1, 0, err)
         if (err /= CAPNP_OK) return
         call capnp_set_i64(s, 0_int64, self%base + capnp_get_i64(ctx%params, 0_int64), err)
         if (err == CAPNP_OK) call payload_content_set(ctx%results, s, err)
      case default
         err = CAPNP_ERR_ARG
      end select
   end subroutine selfie_dispatch

   subroutine defer_dispatch(self, ctx, err)
      type(defer_srv_t), intent(inout) :: self
      type(rpc_call_ctx_t), intent(inout) :: ctx
      integer, intent(out) :: err
      call bind_echo_srv_t(echo)
      err = CAPNP_OK
      self%last = ctx%answer_id
      call rpc_ctx_defer(ctx)
   end subroutine defer_dispatch

   recursive subroutine pump_dispatch(self, ctx, err)
      type(pump_srv_t), intent(inout) :: self
      type(rpc_call_ctx_t), intent(inout) :: ctx
      integer, intent(out) :: err
      type(capnp_message_t), target :: m
      type(payload_t) :: params
      type(capnp_ptr_t) :: s
      type(cap_descriptor_t) :: cd
      type(promised_answer_t) :: pa
      type(promised_answer_op_t) :: op
      type(capnp_ptr_t) :: ctab, ops
      integer :: e, idx, k
      call bind_echo_srv_t(echo)
      if (associated(self%conn) .and. ctx%method_id >= 0) then
         do k = 1, self%npump
            call rpc_pump_once(self%conn, e)
         end do
      end if
      if (associated(self%conn) .and. self%probe%kind == RPC_CAP_IMPORT) then
         call rpc_call_begin(self%conn, self%probe, ECHO_IFACE, 0, m, params, self%probe_q, e)
         self%probe = rpc_cap_t()
         if (e == CAPNP_OK) then
            s = capnp_new_struct(m, 1, 1, e)
            call capnp_set_i64(s, 0_int64, 21_int64, e)
            call capnp_set_text(s, 0, 'probe', e)
            call payload_content_set(params, s, e)
            call rpc_call_send(self%conn, m, e)
            if (self%cancel_probe) call rpc_request_cancellation(self%conn, self%probe_q, e)
         end if
      end if
      select case (self%mode)
      case (1)
         idx = rpc_ctx_export_cap(ctx, self%inner, err)
         if (err /= CAPNP_OK) return
         s = capnp_new_struct(ctx%rmsg, 0, 1, err)
         if (err == CAPNP_OK) call capnp_setp(s, 0, rpc_make_cap_ptr(ctx%rmsg, idx), err)
         if (err == CAPNP_OK) call payload_content_set(ctx%results, s, err)
      case (2)
         s = capnp_new_struct(ctx%rmsg, 1, 0, err)
         if (err == CAPNP_OK) call payload_content_set(ctx%results, s, err)
      case (3)
         s = capnp_new_struct(ctx%rmsg, 0, 1, err)
         if (err == CAPNP_OK) call capnp_setp(s, 0, rpc_make_cap_ptr(ctx%rmsg, 5), err)
         if (err == CAPNP_OK) call payload_content_set(ctx%results, s, err)
      case (4)
         s = capnp_new_struct(ctx%rmsg, 0, 1, err)
         if (err == CAPNP_OK) call capnp_setp(s, 0, rpc_make_cap_ptr(ctx%rmsg, 0), err)
         if (err == CAPNP_OK) call payload_content_set(ctx%results, s, err)
         if (err == CAPNP_OK) ctab = payload_cap_table_init(ctx%results, 1_int64, err)
         if (err == CAPNP_OK) cd%p = capnp_list_get_struct(ctab, 0, err)
         if (err == CAPNP_OK) pa = cap_descriptor_receiver_answer_init(cd, err)
         if (err == CAPNP_OK) call promised_answer_question_id_set(pa, self%ref_id, err)
         if (err == CAPNP_OK) ops = promised_answer_transform_init(pa, 1_int64, err)
         if (err == CAPNP_OK) op%p = capnp_list_get_struct(ops, 0, err)
         if (err == CAPNP_OK) call promised_answer_op_get_pointer_field_set(op, 1, err)
      case (5)
         s = capnp_new_struct(ctx%rmsg, 0, 1, err)
         if (err == CAPNP_OK) call capnp_setp(s, 0, rpc_make_cap_ptr(ctx%rmsg, 0), err)
         if (err == CAPNP_OK) call payload_content_set(ctx%results, s, err)
         if (err == CAPNP_OK) ctab = payload_cap_table_init(ctx%results, 1_int64, err)
         if (err == CAPNP_OK) cd%p = capnp_list_get_struct(ctab, 0, err)
         if (err == CAPNP_OK) call cap_descriptor_receiver_hosted_set(cd, self%ref_id, err)
      case (6)
         s = capnp_new_struct(ctx%rmsg, 0, 1, err)
         if (err == CAPNP_OK) call capnp_setp(s, 0, rpc_make_cap_ptr(ctx%rmsg, 0), err)
         if (err == CAPNP_OK) call payload_content_set(ctx%results, s, err)
         if (err == CAPNP_OK) ctab = payload_cap_table_init(ctx%results, 1_int64, err)
         if (err == CAPNP_OK) cd%p = capnp_list_get_struct(ctab, 0, err)
         if (err == CAPNP_OK) call cap_descriptor_none_set(cd, err)
      case default
         err = CAPNP_ERR_ARG
      end select
   end subroutine pump_dispatch

   subroutine w_sender_loopback_echo(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_sender_loopback_echo(error)
      if (.not. allocated(error)) call t_sender_loopback_echo_yourself(error)
   end subroutine w_sender_loopback_echo

   subroutine w_result_third_party_vine(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_result_third_party_vine(error)
   end subroutine w_result_third_party_vine

   subroutine w_result_third_party_vine_finish(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_result_third_party_vine_finish(error)
   end subroutine w_result_third_party_vine_finish

   subroutine w_result_third_party_vine_reused_id(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_result_third_party_vine_reused_id(error)
   end subroutine w_result_third_party_vine_reused_id

   subroutine w_delayed_result_cap_reused_id(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_delayed_result_cap_reused_id(error)
   end subroutine w_delayed_result_cap_reused_id

   subroutine w_resolve_multiref_release(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_resolve_multiref_release(error)
   end subroutine w_resolve_multiref_release

   subroutine w_vine_done_after_finish_reused_id(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_vine_done_after_finish_reused_id(error)
   end subroutine w_vine_done_after_finish_reused_id

   subroutine w_disembargo_promised_bad_walk(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_disembargo_promised_bad_walk(error)
   end subroutine w_disembargo_promised_bad_walk

   subroutine w_finish_after_resolve(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_finish_after_resolve(error)
   end subroutine w_finish_after_resolve

   subroutine w_vine_finish_shared_id(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_vine_finish_shared_id(error)
   end subroutine w_vine_finish_shared_id

   subroutine w_vine_done_shared_id_finish(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_vine_done_shared_id_finish(error)
   end subroutine w_vine_done_shared_id_finish

   subroutine w_vine_past_sixteen_caps(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_vine_past_sixteen_caps(error)
   end subroutine w_vine_past_sixteen_caps

   subroutine w_resolve_invalid_receiver_hosted(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_resolve_invalid_receiver_hosted(error)
   end subroutine w_resolve_invalid_receiver_hosted

   subroutine w_resolve_receiver_answer_walk(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_resolve_receiver_answer_walk(error)
   end subroutine w_resolve_receiver_answer_walk

   subroutine w_resolve_pending_receiver_answer(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_resolve_pending_receiver_answer(error)
   end subroutine w_resolve_pending_receiver_answer

   subroutine w_resolve_receiver_answer_reflected_caps(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_resolve_receiver_answer_reflected_caps(error)
   end subroutine w_resolve_receiver_answer_reflected_caps

   subroutine w_resolve_receiver_answer_exception(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_resolve_receiver_answer_exception(error)
   end subroutine w_resolve_receiver_answer_exception

   subroutine w_resolve_receiver_answer_bad_cap_index(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_resolve_receiver_answer_bad_cap_index(error)
   end subroutine w_resolve_receiver_answer_bad_cap_index

   subroutine w_finish_released_result_export(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_finish_released_result_export(error)
   end subroutine w_finish_released_result_export

   subroutine w_resolve_unknown_receiver_answer(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_resolve_unknown_receiver_answer(error)
   end subroutine w_resolve_unknown_receiver_answer

   subroutine w_call_bootstrap_answer_transform(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_call_bootstrap_answer_transform(error)
   end subroutine w_call_bootstrap_answer_transform

   subroutine w_resolve_pending_receiver_answer_errors(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_resolve_pending_receiver_answer_errors(error)
   end subroutine w_resolve_pending_receiver_answer_errors

   subroutine w_call_promised_answer_outcomes(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_call_promised_answer_outcomes(error)
   end subroutine w_call_promised_answer_outcomes

   subroutine w_call_pending_promised_answer(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_call_pending_promised_answer(error)
   end subroutine w_call_pending_promised_answer

   subroutine w_finish_before_return_answers(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_finish_before_return_answers(error)
   end subroutine w_finish_before_return_answers

   subroutine w_resolve_unknown_promise_reads_answer(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_resolve_unknown_promise_reads_answer(error)
   end subroutine w_resolve_unknown_promise_reads_answer

   subroutine w_cancel_call_on_pending_answer(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_cancel_call_on_pending_answer(error)
   end subroutine w_cancel_call_on_pending_answer

   subroutine w_close_forgets_introductions(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_close_forgets_introductions(error)
   end subroutine w_close_forgets_introductions

   subroutine w_seventy_concurrent_questions(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_seventy_concurrent_questions(error)
   end subroutine w_seventy_concurrent_questions

   subroutine w_seventy_live_exports(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_seventy_live_exports(error)
   end subroutine w_seventy_live_exports

   subroutine w_twenty_caps_in_one_result(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_twenty_caps_in_one_result(error)
   end subroutine w_twenty_caps_in_one_result

   subroutine w_pipelined_call_to_import_is_forwarded(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_pipelined_call_to_import_is_forwarded(error)
   end subroutine w_pipelined_call_to_import_is_forwarded

   subroutine w_resolve_to_own_receiver_answer(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_resolve_to_own_receiver_answer(error)
   end subroutine w_resolve_to_own_receiver_answer

   subroutine w_queued_call_is_retargeted(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_queued_call_is_retargeted(error)
   end subroutine w_queued_call_is_retargeted

   subroutine w_take_answer_keeps_promise_transform(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_take_answer_keeps_promise_transform(error)
   end subroutine w_take_answer_keeps_promise_transform

   subroutine w_finish_cancels_queued_call(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_finish_cancels_queued_call(error)
   end subroutine w_finish_cancels_queued_call

   subroutine w_early_finish_keeps_queued_call(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_early_finish_keeps_queued_call(error)
   end subroutine w_early_finish_keeps_queued_call

   subroutine w_disembargo_on_forwarded_answer(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_disembargo_on_forwarded_answer(error)
   end subroutine w_disembargo_on_forwarded_answer

   subroutine w_forward_answer_param(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_forward_answer_param(error)
   end subroutine w_forward_answer_param

   subroutine w_forward_releases_param_caps(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_forward_releases_param_caps(error)
   end subroutine w_forward_releases_param_caps

   subroutine w_forward_opp_keeps_param_caps(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_forward_opp_keeps_param_caps(error)
   end subroutine w_forward_opp_keeps_param_caps
   subroutine w_pipeline_on_none_entry(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_pipeline_on_none_entry(error)
   end subroutine w_pipeline_on_none_entry

   subroutine w_resolve_unknown_descriptor_aborts(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_resolve_unknown_descriptor_aborts(error)
   end subroutine w_resolve_unknown_descriptor_aborts

   subroutine w_forward_needs_live_question(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_forward_needs_live_question(error)
   end subroutine w_forward_needs_live_question

   subroutine w_finish_after_abort_is_silent(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_finish_after_abort_is_silent(error)
   end subroutine w_finish_after_abort_is_silent

   subroutine w_peer_eof_gets_abort(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_peer_eof_gets_abort(error)
   end subroutine w_peer_eof_gets_abort

   subroutine w_param_caps_released_at_finish(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_param_caps_released_at_finish(error)
   end subroutine w_param_caps_released_at_finish

   subroutine w_param_promise_resolve_releases(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_param_promise_resolve_releases(error)
   end subroutine w_param_promise_resolve_releases

   subroutine w_only_pipeline_call_sends_no_return(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_only_pipeline_call_sends_no_return(error)
   end subroutine w_only_pipeline_call_sends_no_return

   subroutine w_return_after_finish_is_legal(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_return_after_finish_is_legal(error)
   end subroutine w_return_after_finish_is_legal

   subroutine w_elsewhere_keeps_param_caps(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_elsewhere_keeps_param_caps(error)
   end subroutine w_elsewhere_keeps_param_caps

   subroutine w_no_pipelining_answer_refuses_pipeline(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_no_pipelining_answer_refuses_pipeline(error)
   end subroutine w_no_pipelining_answer_refuses_pipeline

   subroutine w_finish_queued_yourself_call(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_finish_queued_yourself_call(error)
   end subroutine w_finish_queued_yourself_call

   subroutine w_no_pipelining_broken_target(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_no_pipelining_broken_target(error)
   end subroutine w_no_pipelining_broken_target

   subroutine w_deferred_call_answers_later(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_deferred_call_answers_later(error)
      if (.not. allocated(error)) call t_deferred_call_refused_vine(error)
   end subroutine w_deferred_call_answers_later

   subroutine w_queued_call_param_promise_resolve(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_queued_call_param_promise_resolve(error)
   end subroutine w_queued_call_param_promise_resolve

   subroutine w_param_promise_resolves_twice(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_param_promise_resolves_twice(error)
   end subroutine w_param_promise_resolves_twice

   subroutine w_forward_drops_unreferenced_caps(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_forward_drops_unreferenced_caps(error)
   end subroutine w_forward_drops_unreferenced_caps

   subroutine w_released_result_export_id_reused(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_released_result_export_id_reused(error)
      if (.not. allocated(error)) call t_pinned_export_reexported(error)
      if (.not. allocated(error)) call t_kept_result_export_reexported(error)
   end subroutine w_released_result_export_id_reused

   subroutine w_npp_call_forwards_plain(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_npp_call_forwards_plain(error)
   end subroutine w_npp_call_forwards_plain

   subroutine w_failed_plain_forward_finishes(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_failed_plain_forward_finishes(error)
   end subroutine w_failed_plain_forward_finishes

   subroutine w_quiet_results_take_no_export_id(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_quiet_results_take_no_export_id(error)
   end subroutine w_quiet_results_take_no_export_id

   subroutine w_npp_walk_aborts_on_bad_path(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_npp_walk_aborts_on_bad_path(error)
   end subroutine w_npp_walk_aborts_on_bad_path

   subroutine w_forwarded_promise_resolve_disembargo(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_forwarded_promise_resolve_disembargo(error)
   end subroutine w_forwarded_promise_resolve_disembargo

   subroutine w_deferred_call_frees_released_id(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call t_deferred_call_frees_released_id(error)
   end subroutine w_deferred_call_frees_released_id

   subroutine w_shutdown(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      if (.not. rpc_up) return
      call rpc_conn_close(cli)
      call rpc_conn_close(srv)
      rpc_up = .false.
   end subroutine w_shutdown

   subroutine w_bootstrap_and_echo(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_bootstrap_and_echo(error)
   end subroutine w_bootstrap_and_echo

   subroutine w_cap_result_and_pipeline(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_cap_result_and_pipeline(error)
   end subroutine w_cap_result_and_pipeline

   subroutine w_exception(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_exception(error)
   end subroutine w_exception

   subroutine w_unimplemented(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_unimplemented(error)
   end subroutine w_unimplemented

   subroutine w_persistent_save(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_persistent_save(error)
   end subroutine w_persistent_save

   subroutine w_resolve_and_tail_calls(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_resolve_and_tail_calls(error)
   end subroutine w_resolve_and_tail_calls

   subroutine w_sender_promise_import(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_sender_promise_import(error)
   end subroutine w_sender_promise_import

   subroutine w_disembargo_echo(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_disembargo_echo(error)
   end subroutine w_disembargo_echo

   subroutine w_disembargo_promised_answer(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_disembargo_promised_answer(error)
   end subroutine w_disembargo_promised_answer

   subroutine w_disembargo_receiver_loopback_absorbed(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_disembargo_receiver_loopback_absorbed(error)
   end subroutine w_disembargo_receiver_loopback_absorbed

   subroutine w_pump_poll(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_pump_poll(error)
   end subroutine w_pump_poll

   subroutine w_provide_and_accept(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_provide_and_accept(error)
   end subroutine w_provide_and_accept

   subroutine w_accept_unknown_nonce(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_accept_unknown_nonce(error)
   end subroutine w_accept_unknown_nonce

   subroutine w_provide_unhosted(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_provide_unhosted(error)
   end subroutine w_provide_unhosted

   subroutine w_two_provisions_independent(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_two_provisions_independent(error)
   end subroutine w_two_provisions_independent

   subroutine w_accept_embargo(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_accept_embargo(error)
   end subroutine w_accept_embargo

   subroutine w_third_party_introduction(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_third_party_introduction(error)
   end subroutine w_third_party_introduction

   subroutine w_introduction_in_an_answer(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_introduction_in_an_answer(error)
   end subroutine w_introduction_in_an_answer

   subroutine w_overlong_host_refused(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_overlong_host_refused(error)
   end subroutine w_overlong_host_refused

   subroutine w_reference_introduction(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_reference_introduction(error)
   end subroutine w_reference_introduction

   subroutine w_reference_frames(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_reference_frames(error)
   end subroutine w_reference_frames

   subroutine w_join_same_capability(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_join_same_capability(error)
   end subroutine w_join_same_capability

   subroutine w_join_unresolvable_part(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_join_unresolvable_part(error)
   end subroutine w_join_unresolvable_part

   subroutine w_join_all_parts_unresolvable(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_join_all_parts_unresolvable(error)
   end subroutine w_join_all_parts_unresolvable

   subroutine w_join_client_api(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_join_client_api(error)
   end subroutine w_join_client_api

   subroutine w_join_incomplete_set_is_silent(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_join_incomplete_set_is_silent(error)
   end subroutine w_join_incomplete_set_is_silent

   subroutine w_join_finish_one_part(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_join_finish_one_part(error)
   end subroutine w_join_finish_one_part

   subroutine w_join_send_unwinds(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_join_send_unwinds(error)
   end subroutine w_join_send_unwinds

   subroutine w_join_finish_releases_cap(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_join_finish_releases_cap(error)
   end subroutine w_join_finish_releases_cap

   subroutine w_abandoned_join_cleared(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_abandoned_join_cleared(error)
   end subroutine w_abandoned_join_cleared

   subroutine w_finish_provide_qid(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_finish_provide_qid(error)
   end subroutine w_finish_provide_qid

   subroutine w_request_cancellation(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_request_cancellation(error)
   end subroutine w_request_cancellation

   subroutine w_cancel_reserves_qid(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_cancel_reserves_qid(error)
   end subroutine w_cancel_reserves_qid

   subroutine w_send_failure_releases_qid(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_send_failure_releases_qid(error)
   end subroutine w_send_failure_releases_qid

   subroutine w_call_send_failure_releases(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_call_send_failure_releases(error)
   end subroutine w_call_send_failure_releases

   subroutine w_malformed_root_is_freed(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_malformed_root_is_freed(error)
   end subroutine w_malformed_root_is_freed

   subroutine w_membrane_unwrap_frees(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_membrane_unwrap_frees(error)
   end subroutine w_membrane_unwrap_frees

   subroutine w_provide_overrelease_keeps_server(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_provide_overrelease_keeps_server(error)
   end subroutine w_provide_overrelease_keeps_server

   subroutine w_embargo_finish_answers_recipient(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_embargo_finish_answers_recipient(error)
   end subroutine w_embargo_finish_answers_recipient

   subroutine w_accept_finish_releases_cap(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_accept_finish_releases_cap(error)
   end subroutine w_accept_finish_releases_cap

   subroutine w_accept_finish_after_embargo(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_accept_finish_after_embargo(error)
   end subroutine w_accept_finish_after_embargo

   subroutine w_embargo_recipient_close(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_embargo_recipient_close(error)
   end subroutine w_embargo_recipient_close

   subroutine w_membrane(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_membrane(error)
   end subroutine w_membrane

   subroutine w_export_table_full(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_export_table_full(error)
   end subroutine w_export_table_full

   subroutine w_pluggable_transport(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_pluggable_transport(error)
   end subroutine w_pluggable_transport

   subroutine w_dial_guard(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_dial_guard(error)
   end subroutine w_dial_guard

   subroutine w_question_id_duplicate(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_question_id_duplicate(error)
   end subroutine w_question_id_duplicate

   subroutine w_question_id_out_of_range(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_question_id_out_of_range(error)
   end subroutine w_question_id_out_of_range

   subroutine w_duplicate_return(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_duplicate_return(error)
   end subroutine w_duplicate_return

   subroutine w_take_from_normal_answer(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_take_from_normal_answer(error)
   end subroutine w_take_from_normal_answer

   subroutine w_resolve_to_hosted(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_resolve_to_hosted(error)
   end subroutine w_resolve_to_hosted

   subroutine w_resolve_none(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_resolve_none(error)
   end subroutine w_resolve_none

   subroutine w_resolve_non_promise(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_resolve_non_promise(error)
   end subroutine w_resolve_non_promise

   subroutine w_resolve_exception(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_resolve_exception(error)
   end subroutine w_resolve_exception

   subroutine w_resolve_embargo(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_resolve_embargo(error)
   end subroutine w_resolve_embargo

   subroutine w_join_duplicate_qid(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_join_duplicate_qid(error)
   end subroutine w_join_duplicate_qid

   subroutine w_disembargo_provide_wrong_conn(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_disembargo_provide_wrong_conn(error)
   end subroutine w_disembargo_provide_wrong_conn

   subroutine w_third_party_tail_aborts(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_third_party_tail_aborts(error)
   end subroutine w_third_party_tail_aborts

   subroutine w_yourself_splice(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_yourself_splice(error)
   end subroutine w_yourself_splice

   subroutine w_release_live_over(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_release_live_over(error)
   end subroutine w_release_live_over

   subroutine w_call_order(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_call_order(error)
   end subroutine w_call_order

   subroutine w_call_missing_export(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_call_missing_export(error)
   end subroutine w_call_missing_export

   subroutine w_return_unknown_question(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_return_unknown_question(error)
   end subroutine w_return_unknown_question

   subroutine w_return_after_finish(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_return_after_finish(error)
   end subroutine w_return_after_finish

   subroutine w_return_answer_id_64(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_return_answer_id_64(error)
   end subroutine w_return_answer_id_64

   subroutine w_return_high_bit_ignored(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_return_high_bit_ignored(error)
   end subroutine w_return_high_bit_ignored

   subroutine w_return_falsely_canceled(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_return_falsely_canceled(error)
   end subroutine w_return_falsely_canceled

   subroutine w_return_canceled_after_cancel(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_return_canceled_after_cancel(error)
   end subroutine w_return_canceled_after_cancel

   subroutine w_take_from_canceled_missing(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_take_from_canceled_missing(error)
   end subroutine w_take_from_canceled_missing

   subroutine w_take_from_live_missing(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_take_from_live_missing(error)
   end subroutine w_take_from_live_missing

   subroutine w_return_elsewhere_not_tail(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_return_elsewhere_not_tail(error)
   end subroutine w_return_elsewhere_not_tail

   subroutine w_tail_return_with_results(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_tail_return_with_results(error)
   end subroutine w_tail_return_with_results

   subroutine w_tail_return_with_exception(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_tail_return_with_exception(error)
   end subroutine w_tail_return_with_exception

   subroutine w_resolve_second_ignored(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_resolve_second_ignored(error)
   end subroutine w_resolve_second_ignored

   subroutine w_unimplemented_bootstrap(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_unimplemented_bootstrap(error)
   end subroutine w_unimplemented_bootstrap

   subroutine w_embargo_queues_locally(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call ensure_rpc(error)
      if (allocated(error)) return
      call t_embargo_queues_locally(error)
   end subroutine w_embargo_queues_locally

   !> Send one Join part: question `qid`, targeting export `eid`, carrying
   !> a two-party JoinKeyPart naming the set.
   subroutine send_join_part(fd, qid, eid, jid, pcount, pnum, e)
      integer, intent(in) :: fd
      integer(int64), intent(in) :: qid, jid
      integer, intent(in) :: eid, pcount, pnum
      integer, intent(out) :: e
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(join_t) :: jn
      type(message_target_t) :: tgt
      type(join_key_part_t) :: kp
      call bind_echo_srv_t(echo)
      call capnp_message_init_builder(m, e)
      if (e /= CAPNP_OK) return
      msg = message_new_root(m, e)
      if (e /= CAPNP_OK) return
      jn = message_join_init(msg, e)
      if (e /= CAPNP_OK) return
      call join_question_id_set(jn, qid, e)
      if (e /= CAPNP_OK) return
      tgt = join_target_init(jn, e)
      if (e /= CAPNP_OK) return
      call message_target_imported_cap_set(tgt, int(eid, int64), e)
      if (e /= CAPNP_OK) return
      kp = join_key_part_new(m, e)
      if (e /= CAPNP_OK) return
      call join_key_part_join_id_set(kp, jid, e)
      if (e /= CAPNP_OK) return
      call join_key_part_part_count_set(kp, pcount, e)
      if (e /= CAPNP_OK) return
      call join_key_part_part_num_set(kp, pnum, e)
      if (e /= CAPNP_OK) return
      call join_key_part_set(jn, kp%p, e)
      if (e /= CAPNP_OK) return
      call rpc_send_message(fd, m, e)
      call capnp_message_free(m)
   end subroutine send_join_part

   subroutine send_finish(qid, e)
      integer(int64), intent(in) :: qid
      integer, intent(out) :: e
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(finish_t) :: f
      call bind_echo_srv_t(echo)
      call capnp_message_init_builder(m, e)
      if (e /= CAPNP_OK) return
      msg = message_new_root(m, e)
      if (e /= CAPNP_OK) return
      f = message_finish_init(msg, e)
      if (e == CAPNP_OK) call finish_question_id_set(f, qid, e)
      if (e == CAPNP_OK) call finish_release_result_caps_set(f, .true., e)
      if (e == CAPNP_OK) call finish_require_early_cancellation_workaround_set(f, .false., e)
      if (e == CAPNP_OK) call rpc_send_message(cli%fd, m, e)
      call capnp_message_free(m)
   end subroutine send_finish

   !> Find up to two distinct live exports on the server.
   subroutine two_live_exports(a, b, n)
      integer, intent(out) :: a, b, n
      integer :: i
      call bind_echo_srv_t(echo)
      a = -1
      b = -1
      n = 0
      do i = 0, size(srv%exports) - 1
         if (srv%exports(i)%used) then
            if (a < 0) then
               a = i
            else if (b < 0) then
               b = i
               n = 2
               return
            end if
         end if
      end do
      if (a >= 0) n = 1
   end subroutine two_live_exports

   !> Carol -> us: claim the capability under `nonce`, but hold the
   !> answer until the introducer lifts the embargo.
   subroutine send_accept_embargoed(qid, nonce, e)
      integer(int64), intent(in) :: qid, nonce
      integer, intent(out) :: e
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(accept_t) :: ac
      type(provision_id_t) :: pid
      call bind_echo_srv_t(echo)
      call capnp_message_init_builder(m, e)
      if (e /= CAPNP_OK) return
      msg = message_new_root(m, e)
      if (e /= CAPNP_OK) return
      ac = message_accept_init(msg, e)
      if (e /= CAPNP_OK) return
      call accept_question_id_set(ac, qid, e)
      if (e /= CAPNP_OK) return
      call accept_embargo_set(ac, .true., e)
      if (e /= CAPNP_OK) return
      pid = provision_id_new(m, e)
      if (e /= CAPNP_OK) return
      call provision_id_nonce_set(pid, nonce, e)
      if (e /= CAPNP_OK) return
      call accept_provision_set(ac, pid%p, e)
      if (e /= CAPNP_OK) return
      call rpc_send_message(cli%fd, m, e)
      call capnp_message_free(m)
   end subroutine send_accept_embargoed

   !> Alice -> us: lift the embargo, naming her own Provide question.
   subroutine send_disembargo_provide(provide_qid, e)
      integer(int64), intent(in) :: provide_qid
      integer, intent(out) :: e
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(disembargo_t) :: d
      call bind_echo_srv_t(echo)
      call capnp_message_init_builder(m, e)
      if (e /= CAPNP_OK) return
      msg = message_new_root(m, e)
      if (e /= CAPNP_OK) return
      d = message_disembargo_init(msg, e)
      if (e /= CAPNP_OK) return
      call disembargo_context_provide_set(d, provide_qid, e)
      if (e /= CAPNP_OK) return
      call rpc_send_message(cli%fd, m, e)
      call capnp_message_free(m)
   end subroutine send_disembargo_provide

   !> An embargoed Accept claims the capability but is not answered until
   !> the introducer says the recipient's earlier calls have all arrived.
   !> Answering sooner would let a call sent straight to us overtake one
   !> still in flight through the introducer.
   subroutine t_accept_embargo(error)
      type(error_type), allocatable, intent(inout) :: error
      integer :: a, b, n, kind, before
      integer(int64) :: ansid
      integer(int64), parameter :: nonce = 20816_int64
      logical :: is_exc, readable
      call bind_echo_srv_t(echo)
      call two_live_exports(a, b, n)
      if (allocated(error)) return
      before = rpc_pending_provisions(srv)

      call send_provide(70_int64, a, nonce, err)
      call rpc_pump_once(srv, err)
      call recv_answer(ansid, is_exc, kind, err)
      call check_(error, err == CAPNP_OK .and. .not. is_exc, 'embargo: provide answered')

      call send_accept_embargoed(71_int64, nonce, err)
      call rpc_pump_once(srv, err)
      call px_poll_in(cli%fd, 50, readable, err)
      call check_(error, err == CAPNP_OK .and. .not. readable, &
                  'embargo: an embargoed Accept is not answered yet')
      call check_(error, rpc_embargoed_accepts(srv) == 1, 'embargo: one held')

      ! The arrangement is claimed, so a second Accept finds nothing.
      call send_accept(72_int64, nonce, err)
      call rpc_pump_once(srv, err)
      call recv_answer(ansid, is_exc, kind, err)
      call check_(error, err == CAPNP_OK .and. is_exc, &
                  'embargo: a claimed provision cannot be claimed again')

      ! A Disembargo naming a Provide we never received changes nothing.
      call send_disembargo_provide(999_int64, err)
      call rpc_pump_once(srv, err)
      call px_poll_in(cli%fd, 50, readable, err)
      call check_(error, err == CAPNP_OK .and. .not. readable, &
                  'embargo: unknown provide question ignored')
      call check_(error, rpc_embargoed_accepts(srv) == 1, 'embargo: still held')

      call send_disembargo_provide(70_int64, err)
      call rpc_pump_once(srv, err)
      call recv_answer(ansid, is_exc, kind, err)
      call check_(error, err == CAPNP_OK .and. ansid == 71_int64 .and. .not. is_exc, &
                  'embargo: lifted, the Accept is answered')
      call check_(error, kind == CAPNP_PK_CAP, 'embargo: capability handed over')
      call check_(error, rpc_embargoed_accepts(srv) == 0, 'embargo: cleared')
      call check_(error, rpc_pending_provisions(srv) == before, &
                  'embargo: provision consumed')
   end subroutine t_accept_embargo

   ! ------------------------------------------------------------------
   ! Level 3, receiving half: introductions and vines
   ! ------------------------------------------------------------------

   !> Alice -> us: a Call whose params name a capability hosted by a
   !> third vat, with a vine we can use in the meantime.
   subroutine send_call_with_third_party_cap(qid, eid, host, port, nonce, vine, e)
      integer(int64), intent(in) :: qid, nonce, vine
      integer, intent(in) :: eid, port
      character(len=*), intent(in) :: host
      integer, intent(out) :: e
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(call_t) :: c
      type(message_target_t) :: tgt
      type(payload_t) :: params
      type(cap_descriptor_t) :: cd
      type(capnp_ptr_t) :: ctab
      call bind_echo_srv_t(echo)
      call capnp_message_init_builder(m, e)
      if (e /= CAPNP_OK) return
      msg = message_new_root(m, e)
      if (e /= CAPNP_OK) return
      c = message_call_init(msg, e)
      if (e /= CAPNP_OK) return
      call call_question_id_set(c, qid, e)
      if (e /= CAPNP_OK) return
      tgt = call_target_init(c, e)
      if (e /= CAPNP_OK) return
      call message_target_imported_cap_set(tgt, int(eid, int64), e)
      if (e /= CAPNP_OK) return
      call call_interface_id_set(c, 4660_int64, e)
      if (e /= CAPNP_OK) return
      call call_method_id_set(c, 0, e)
      if (e /= CAPNP_OK) return
      params = call_params_init(c, e)
      if (e /= CAPNP_OK) return
      call payload_content_set(params, capnp_new_struct(m, 1, 0, e), e)
      if (e /= CAPNP_OK) return
      ctab = payload_cap_table_init(params, 1_int64, e)
      if (e /= CAPNP_OK) return
      cd%p = capnp_list_get_struct(ctab, 0, e)
      if (e /= CAPNP_OK) return
      call rpc_write_third_party_cap(cd, host, port, nonce, vine, e)
      if (e /= CAPNP_OK) return
      call rpc_send_message(cli%fd, m, e)
      call capnp_message_free(m)
   end subroutine send_call_with_third_party_cap

   !> Whether the next frame on the client socket is a Release naming
   !> `id`. Consumes one frame if there is one.
   !>
   !> Polls first: a missing frame is the interesting failure here, and
   !> reading a socket that will never speak would hang the suite instead
   !> of failing it.
   function next_is_release_of(id, e) result(match)
      integer(int64), intent(in) :: id
      integer, intent(out) :: e
      logical :: match, readable
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(release_t) :: rel
      call bind_echo_srv_t(echo)
      match = .false.
      call px_poll_in(cli%fd, 50, readable, e)
      if (e /= CAPNP_OK .or. .not. readable) return
      call rpc_recv_message(cli%fd, m, e)
      if (e /= CAPNP_OK) return
      msg = message_read_root(m, e)
      if (e /= CAPNP_OK) return
      if (message_which(msg) == MESSAGE_RELEASE_TAG) then
         rel = message_release_get(msg, e)
         if (e == CAPNP_OK) match = release_id_get(rel) == id .and. &
                                    release_reference_count_get(rel) == 1_int64
      end if
      e = CAPNP_OK
      call capnp_message_free(m)
   end function next_is_release_of

   !> A payload naming a third party's capability is recorded as an
   !> introduction, and the vine survives until the pickup is finished.
   subroutine t_third_party_introduction(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_introduction_t) :: got(4)
      integer :: kind, n
      integer(int64) :: ansid
      logical :: is_exc
      call bind_echo_srv_t(echo)
      call check_(error, rpc_pending_introductions(srv) == 0, &
                  'intro: none held yet')
      if (allocated(error)) return

      call send_call_with_third_party_cap(60_int64, 0, '10.0.0.7', 5000, &
                                          int(z'ABCDEF', int64), 77_int64, err)
      call check_(error, err == CAPNP_OK, 'intro: call sent')
      call rpc_pump_once(srv, err)
      ! The call itself is answered; the introduction rides in its params.
      call recv_answer(ansid, is_exc, kind, err)
      n = rpc_pending_introductions(srv, got)
      call check_(error, n == 1, 'intro: one held')
      if (allocated(error)) return
      call check_(error, got(1)%nonce == int(z'ABCDEF', int64), 'intro: nonce')
      call check_(error, got(1)%vine_id == 77_int64, 'intro: vine')
      call check_(error, got(1)%port == 5000, 'intro: port')
      call check_(error, got(1)%host(1:got(1)%host_len) == '10.0.0.7', 'intro: host')

      ! Nothing is released while the pickup is outstanding: the vine is
      ! the only way to reach the capability until then.
      call rpc_introduction_done(srv, int(z'ABCDEF', int64), err)
      call check_(error, err == CAPNP_OK, 'intro: pickup finished')
      call check_(error, next_is_release_of(77_int64, err) .and. err == CAPNP_OK, &
                  'intro: vine released on pickup')
      call check_(error, rpc_pending_introductions(srv) == 0, 'intro: cleared')

      ! Finishing an introduction nobody handed us is refused, even while
      ! another is outstanding: the nonce picks the arrangement, not the
      ! fact that there is one.
      call send_call_with_third_party_cap(61_int64, 0, '10.0.0.8', 5001, &
                                          153_int64, 78_int64, err)
      call rpc_pump_once(srv, err)
      call recv_answer(ansid, is_exc, kind, err)
      call check_(error, rpc_pending_introductions(srv) == 1, 'intro: second held')
      call rpc_introduction_done(srv, int(z'ABCDEF', int64), err)
      call check_(error, err /= CAPNP_OK, 'intro: unknown nonce refused')
      call check_(error, rpc_pending_introductions(srv) == 1, 'intro: other stands')
      call rpc_introduction_done(srv, 153_int64, err)
      call check_(error, err == CAPNP_OK, 'intro: arranged nonce finishes')
      call check_(error, next_is_release_of(78_int64, err), 'intro: second vine released')
   end subroutine t_third_party_introduction

   !> The introducer can also hand us the descriptor in an answer, not
   !> only in a call's params. Sent to the client vat, which asked the
   !> question, so it lands in handle_return.
   subroutine send_return_with_third_party_cap(qid, host, port, nonce, vine, e)
      integer(int64), intent(in) :: qid, nonce, vine
      integer, intent(in) :: port
      character(len=*), intent(in) :: host
      integer, intent(out) :: e
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(return_t) :: r
      type(payload_t) :: results
      type(cap_descriptor_t) :: cd
      type(capnp_ptr_t) :: ctab
      call bind_echo_srv_t(echo)
      call capnp_message_init_builder(m, e)
      if (e /= CAPNP_OK) return
      msg = message_new_root(m, e)
      if (e /= CAPNP_OK) return
      r = message_return_init(msg, e)
      if (e /= CAPNP_OK) return
      call return_answer_id_set(r, qid, e)
      if (e /= CAPNP_OK) return
      results = return_results_init(r, e)
      if (e /= CAPNP_OK) return
      call payload_content_set(results, capnp_new_struct(m, 1, 0, e), e)
      if (e /= CAPNP_OK) return
      ctab = payload_cap_table_init(results, 1_int64, e)
      if (e /= CAPNP_OK) return
      cd%p = capnp_list_get_struct(ctab, 0, e)
      if (e /= CAPNP_OK) return
      call rpc_write_third_party_cap(cd, host, port, nonce, vine, e)
      if (e /= CAPNP_OK) return
      call rpc_send_message(srv%fd, m, e)
      call capnp_message_free(m)
   end subroutine send_return_with_third_party_cap

   !> The same descriptor in an answer is recorded too.
   subroutine t_introduction_in_an_answer(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_introduction_t) :: got(4)
      type(rpc_cap_t) :: bootcap
      type(capnp_message_t), target :: unused_call
      type(payload_t) :: unused_params
      integer :: n, before
      integer(int64) :: qinj
      call bind_echo_srv_t(echo)
      before = rpc_pending_introductions(cli)
      call rpc_bootstrap_send(cli, bootcap, err)
      ! Let the server answer, and take that answer off the wire, so the
      ! hand-built Return below is what the client reads next and no
      ! later case inherits a half-finished exchange. The injected
      ! Return uses a fresh question id: a second Return for the
      ! bootstrap would abort the connection.
      call rpc_pump_once(srv, err)
      call rpc_pump_once(cli, err)
      call rpc_call_begin(cli, bootcap, ECHO_IFACE, 0, unused_call, &
                          unused_params, qinj, err)
      call capnp_message_free(unused_call)
      call send_return_with_third_party_cap(qinj, '10.0.0.9', 5002, &
                                           119_int64, 80_int64, err)
      call check_(error, err == CAPNP_OK, 'intro: answer sent')
      call rpc_pump_once(cli, err)
      n = rpc_pending_introductions(cli, got)
      call check_(error, n == before + 1, 'intro: answer introduction held')
      if (allocated(error)) return
      call check_(error, got(n)%nonce == 119_int64, 'intro: answer nonce')
      call check_(error, got(n)%vine_id == 80_int64, 'intro: answer vine')
      call check_(error, got(n)%host(1:got(n)%host_len) == '10.0.0.9', &
                  'intro: answer host')
      call rpc_finish_send(cli, qinj, .false., err)
      call rpc_pump_once(srv, err)
   end subroutine t_introduction_in_an_answer

   !> A host too long to store is refused rather than truncated: a
   !> truncated address names a different vat.
   subroutine t_overlong_host_refused(error)
      type(error_type), allocatable, intent(inout) :: error
      character(len=MAXHOST + 8) :: host
      integer :: kind, before
      integer(int64) :: ansid
      logical :: is_exc
      call bind_echo_srv_t(echo)
      host = repeat('h', len(host))
      before = rpc_pending_introductions(srv)
      call send_call_with_third_party_cap(62_int64, 0, host, 5000, &
                                          65261_int64, 79_int64, err)
      call rpc_pump_once(srv, err)
      call recv_answer(ansid, is_exc, kind, err)
      call check_(error, rpc_pending_introductions(srv) == before, &
                  'intro: overlong host refused')
      call check_(error, next_is_release_of(79_int64, err) .and. err == CAPNP_OK, &
                  'intro: refused vine released with the params')
   end subroutine t_overlong_host_refused

   !> The frame the reference encoder writes, rather than one this
   !> library built: a layout the writer and reader share but the wire
   !> format does not would pass every case above.
   subroutine t_reference_introduction(error)
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), allocatable :: frame(:)
      type(rpc_introduction_t) :: got(4)
      integer :: kind, before, n
      integer(int64) :: ansid
      logical :: is_exc
      call bind_echo_srv_t(echo)
      before = rpc_pending_introductions(srv)
      call capnp_read_file('test/fixtures/rpc-introduce.bin', frame, err)
      call check_(error, err == CAPNP_OK, 'frames: introduce golden readable')
      if (allocated(error)) return
      call px_send_all(cli%fd, frame, err)
      call rpc_pump_once(srv, err)
      ! The call names export 0, which is live, so it is answered too;
      ! the introduction rides in its params either way.
      call recv_answer(ansid, is_exc, kind, err)
      n = rpc_pending_introductions(srv, got)
      call check_(error, n == before + 1, 'frames: reference introduction recorded')
      if (allocated(error)) return
      call check_(error, got(n)%nonce == int(z'ABCDEF', int64), 'frames: reference nonce')
      call check_(error, got(n)%vine_id == 77_int64, 'frames: reference vine')
      call check_(error, got(n)%port == 5000, 'frames: reference port')
      call check_(error, got(n)%host(1:got(n)%host_len) == '10.0.0.7', &
                  'frames: reference host')
   end subroutine t_reference_introduction

   !> Level 3 driven by frames the reference `capnp` CLI encoded.
   !>
   !> Every other level 3 case here builds its own Provide and Accept, so
   !> it shows the vat agrees with this library's builder and nothing
   !> more: a layout both sides share but the wire format does not would
   !> pass all of them. These bytes come from the reference
   !> implementation (scripts/gen-rpc-frames.sh), so decoding them is the
   !> claim that a peer can hand this vat a capability.
   !>
   !> The frames say: hold export 0 for whoever presents 0xfeedface
   !> (question 42), then claim it (question 43).
   subroutine t_reference_frames(error)
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), allocatable :: frame(:)
      integer :: a, b, n, kind, before
      integer(int64) :: ansid
      logical :: is_exc
      call bind_echo_srv_t(echo)
      call two_live_exports(a, b, n)
      call check_(error, a == 0, 'frames: export 0 is the bootstrap capability')
      if (allocated(error)) return
      before = rpc_pending_provisions(srv)

      call capnp_read_file('test/fixtures/rpc-provide.bin', frame, err)
      ! A checked-in golden that will not open is a broken tree, not a
      ! reason to pass.
      call check_(error, err == CAPNP_OK, 'frames: provide golden readable')
      if (allocated(error)) return
      call px_send_all(cli%fd, frame, err)
      call rpc_pump_once(srv, err)
      call recv_answer(ansid, is_exc, kind, err)
      call check_(error, err == CAPNP_OK .and. ansid == 42_int64 .and. .not. is_exc, &
                  'frames: reference Provide answered')
      call check_(error, rpc_pending_provisions(srv) == before + 1, &
                  'frames: reference Provide recorded')

      call capnp_read_file('test/fixtures/rpc-accept.bin', frame, err)
      call check_(error, err == CAPNP_OK, 'frames: accept golden readable')
      if (allocated(error)) return
      call px_send_all(cli%fd, frame, err)
      call rpc_pump_once(srv, err)
      call recv_answer(ansid, is_exc, kind, err)
      call check_(error, err == CAPNP_OK .and. ansid == 43_int64 .and. .not. is_exc, &
                  'frames: reference Accept answered')
      ! The nonce the vat matched on is the one the CLI wrote, which is
      ! the whole point: both sides read the same field.
      call check_(error, kind == CAPNP_PK_CAP, 'frames: capability handed over')
      call check_(error, rpc_pending_provisions(srv) == before, &
                  'frames: reference Accept consumed the arrangement')
   end subroutine t_reference_frames

   !> Two Join parts are each echoed and the vat stays up.
   subroutine t_join_same_capability(error)
      type(error_type), allocatable, intent(inout) :: error
      integer :: a, b, n
      call bind_echo_srv_t(echo)
      call two_live_exports(a, b, n)
      call check_(error, n >= 1, 'join: server has a live export')
      if (allocated(error)) return

      call send_join_part(cli%fd, 700_int64, a, 9_int64, 2, 0, err)
      call check_(error, err == CAPNP_OK, 'join: part 0 sent')
      call rpc_pump_once(srv, err)
      call check_(error, err == CAPNP_OK, 'join: server took part 0')
      call send_join_part(cli%fd, 701_int64, a, 9_int64, 2, 1, err)
      call check_(error, err == CAPNP_OK, 'join: part 1 sent')
      call rpc_pump_once(srv, err)
      call check_(error, err == CAPNP_OK, 'join: server took part 1')
      if (allocated(error)) return
      call drain_frames(cli%fd, 2, err)
      call check_(error, err == CAPNP_OK .and. rpc_conn_alive(srv), &
                  'join: both parts echoed and the vat stays up')
   end subroutine t_join_same_capability

   !> A Join that names an unused export id is echoed, and the vat stays up.
   subroutine t_join_unresolvable_part(error)
      type(error_type), allocatable, intent(inout) :: error
      integer :: a, b, n, dead
      call bind_echo_srv_t(echo)
      call two_live_exports(a, b, n)
      call check_(error, n >= 1, 'join: server has a live export')
      if (allocated(error)) return
      dead = free_export_slot()
      call check_(error, dead >= 0, 'join: found an unused export id')
      if (allocated(error)) return

      call send_join_part(cli%fd, 710_int64, a, 11_int64, 2, 0, err)
      call check_(error, err == CAPNP_OK, 'join: resolvable part sent')
      call rpc_pump_once(srv, err)
      call send_join_part(cli%fd, 711_int64, dead, 11_int64, 2, 1, err)
      call check_(error, err == CAPNP_OK, 'join: unresolvable part sent')
      call rpc_pump_once(srv, err)
      if (allocated(error)) return
      call drain_frames(cli%fd, 2, err)
      call check_(error, err == CAPNP_OK .and. rpc_conn_alive(srv), &
                  'join: both parts echoed and the vat stays up')
   end subroutine t_join_unresolvable_part

   !> Two Joins that name an unused export id are echoed, and the vat stays up.
   subroutine t_join_all_parts_unresolvable(error)
      type(error_type), allocatable, intent(inout) :: error
      integer :: dead
      call bind_echo_srv_t(echo)
      dead = free_export_slot()
      call check_(error, dead >= 0, 'join: found an unused export id')
      if (allocated(error)) return

      call send_join_part(cli%fd, 740_int64, dead, 17_int64, 2, 0, err)
      call check_(error, err == CAPNP_OK, 'join: dead part 0 sent')
      call rpc_pump_once(srv, err)
      call send_join_part(cli%fd, 741_int64, dead, 17_int64, 2, 1, err)
      call check_(error, err == CAPNP_OK, 'join: dead part 1 sent')
      call rpc_pump_once(srv, err)
      if (allocated(error)) return
      call drain_frames(cli%fd, 2, err)
      call check_(error, err == CAPNP_OK .and. rpc_conn_alive(srv), &
                  'join: both parts echoed and the vat stays up')
   end subroutine t_join_all_parts_unresolvable

   !> The client API still sends a Join. The echo is taken off the wire
   !> as bytes, so the client vat stays up, and Finish frees the questions.
   subroutine t_join_client_api(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_cap_t) :: caps(2)
      integer(int64) :: qids(2)
      integer :: a, b, n
      call bind_echo_srv_t(echo)
      call two_live_exports(a, b, n)
      call check_(error, n >= 1, 'join client: server has a live export')
      if (allocated(error)) return
      caps%kind = RPC_CAP_IMPORT
      caps%id = int(a, int64)
      call rpc_join_send(cli, caps, 19_int64, qids, err)
      call check_(error, err == CAPNP_OK .and. all(qids >= 0_int64), &
                  'join client: complete set sent')
      if (allocated(error)) return
      call rpc_pump_once(srv, err)
      call rpc_pump_once(srv, err)
      call drain_frames(cli%fd, 2, err)
      call check_(error, err == CAPNP_OK .and. rpc_conn_alive(cli) .and. &
                  rpc_conn_alive(srv), 'join client: echoes leave both vats up')
      if (allocated(error)) return
      call rpc_request_cancellation(cli, qids(1), err)
      call rpc_request_cancellation(cli, qids(2), err)
      call rpc_pump_once(srv, err)
      call rpc_pump_once(srv, err)
      call check_(error, err == CAPNP_OK .and. rpc_conn_alive(srv), &
                  'join client: Finish of an echoed Join stays up')
   end subroutine t_join_client_api

   !> An export id the server is not using.
   function free_export_slot() result(idx)
      integer :: idx, i
      call bind_echo_srv_t(echo)
      idx = -1
      do i = size(srv%exports) - 1, 0, -1
         if (.not. srv%exports(i)%used) then
            idx = i
            return
         end if
      end do
   end function free_export_slot

   !> A lone Join is echoed at once. Finish and a later Join stay up.
   subroutine t_join_incomplete_set_is_silent(error)
      type(error_type), allocatable, intent(inout) :: error
      integer :: a, b, n
      call bind_echo_srv_t(echo)
      call two_live_exports(a, b, n)
      if (allocated(error)) return

      call send_join_part(cli%fd, 720_int64, a, 13_int64, 3, 0, err)
      call check_(error, err == CAPNP_OK, 'join: lone part sent')
      call rpc_pump_once(srv, err)
      call drain_frames(cli%fd, 1, err)
      call check_(error, err == CAPNP_OK .and. rpc_conn_alive(srv), &
                  'join: lone part is echoed')
      if (allocated(error)) return

      call send_finish(720_int64, err)
      call check_(error, err == CAPNP_OK, 'join: cancellation finish sent')
      call rpc_pump_once(srv, err)
      call check_(error, err == CAPNP_OK .and. rpc_conn_alive(srv), &
                  'join: Finish of an echoed Join stays up')

      call send_join_part(cli%fd, 721_int64, a, 13_int64, 1, 0, err)
      call rpc_pump_once(srv, err)
      call drain_frames(cli%fd, 1, err)
      call check_(error, err == CAPNP_OK .and. rpc_conn_alive(srv), &
                  'join: a later Join is echoed too')
   end subroutine t_join_incomplete_set_is_silent

   !> A later Join part that cannot be sent must Finish the parts already
   !> on the wire and return the question that never left.
   subroutine t_join_send_unwinds(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_cap_t) :: caps(2)
      integer(int64) :: qids(2)
      integer :: a, b, n, i
      logical :: held
      call bind_echo_srv_t(echo)
      call two_live_exports(a, b, n)
      call check_(error, n >= 1, 'join unwind: server has a live export')
      if (allocated(error)) return
      caps(1)%kind = RPC_CAP_IMPORT
      caps(1)%id = int(a, int64)
      caps(2) = rpc_cap_t()
      call rpc_join_send(cli, caps, 77_int64, qids, err)
      call check_(error, err == CAPNP_ERR_ARG, 'join unwind: bad part is an argument error')
      call check_(error, qids(1) >= 0_int64 .and. .not. cli%questions(int(qids(1)))%used, &
                  'join unwind: sent part is finished locally')
      call check_(error, qids(2) < 0_int64, 'join unwind: unsent part is not reserved')
      call rpc_pump_once(srv, err)
      call rpc_pump_once(srv, err)
      call drain_frames(cli%fd, 1, err)
      call check_(error, err == CAPNP_OK, 'join unwind: echo drained')
      held = .false.
      do i = 0, 7
         if (srv%joins(i)%used .and. srv%joins(i)%join_id == 77_int64) held = .true.
      end do
      call check_(error, .not. held, 'join unwind: Finish frees the server slot')
   end subroutine t_join_send_unwinds

   !> Finish(releaseResultCaps) drops the export reference a Join result added.
   subroutine t_join_finish_releases_cap(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: local_boot
      type(rpc_cap_t) :: cap, caps(1)
      integer(int64) :: qboot, qids(1)
      integer :: fa, fb, e, before
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call px_socketpair(fa, fb, e)
      call check_(error, e == CAPNP_OK, 'join release: socketpair')
      if (allocated(error)) return
      local_boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, local_boot)
      local_boot => null()
      call rpc_conn_init(cconn, fa)
      call rpc_bootstrap_send(cconn, cap, e)
      qboot = cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call rpc_result_cap(cconn, qboot, [integer ::], cap, e)
      call check_(error, e == CAPNP_OK .and. sconn%exports(0)%used, 'join release: bootstrap')
      if (allocated(error)) return
      before = sconn%exports(0)%refcount
      caps(1) = cap
      call rpc_join_send(cconn, caps, 4_int64, qids, e)
      call rpc_pump_once(sconn, e)
      call drain_frames(cconn%fd, 1, e)
      call check_(error, e == CAPNP_OK .and. sconn%exports(0)%used, &
                  'join release: original export remains')
      call check_(error, sconn%exports(0)%refcount == before .and. rpc_conn_alive(sconn), &
                  'join release: echo leaves the export refcount alone')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_join_finish_releases_cap

   !> A peer that dies mid-join does not leave the join slot occupied.
   subroutine t_abandoned_join_cleared(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: local_boot
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(join_t) :: jn
      type(message_target_t) :: tgt
      type(join_key_part_t) :: kp
      integer :: fa, fb, e, i
      logical :: held
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call px_socketpair(fa, fb, e)
      call check_(error, e == CAPNP_OK, 'join death: socketpair')
      if (allocated(error)) return
      local_boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, local_boot)
      local_boot => null()
      call rpc_conn_init(cconn, fa)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      jn = message_join_init(msg, e)
      call join_question_id_set(jn, 5_int64, e)
      tgt = join_target_init(jn, e)
      call message_target_imported_cap_set(tgt, 0_int64, e)
      kp = join_key_part_new(m, e)
      call join_key_part_join_id_set(kp, 9_int64, e)
      call join_key_part_part_count_set(kp, 2, e)
      call join_key_part_part_num_set(kp, 0, e)
      call join_key_part_set(jn, kp%p, e)
      call rpc_send_message(cconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(sconn, e)
      held = .false.
      do i = 0, 7
         if (sconn%joins(i)%used) held = .true.
      end do
      call check_(error, .not. held, 'join death: echo stores no join slot')
      if (allocated(error)) return
      call rpc_conn_close(cconn)
      call rpc_pump_once(sconn, e)
      call check_(error, e == RPC_ERR_DEAD, 'join death: peer close is reported')
      held = .false.
      do i = 0, 7
         if (sconn%joins(i)%used) held = .true.
      end do
      call check_(error, .not. held, 'join death: slot freed without Finish')
      call rpc_conn_close(sconn)
   end subroutine t_abandoned_join_cleared

   !> Finish names a Provide question that does not fit in the answer table.
   subroutine t_finish_provide_qid(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: local_boot
      type(rpc_cap_t) :: cap
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(provide_t) :: pv
      type(message_target_t) :: tgt
      type(recipient_id_t) :: rid
      type(vat_id_t) :: vat
      type(finish_t) :: f
      integer(int64) :: qboot
      integer :: fa, fb, e, before, refs
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call px_socketpair(fa, fb, e)
      call check_(error, e == CAPNP_OK, 'provide finish: socketpair')
      if (allocated(error)) return
      local_boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, local_boot)
      local_boot => null()
      call rpc_conn_init(cconn, fa)
      call rpc_bootstrap_send(cconn, cap, e)
      qboot = cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call rpc_result_cap(cconn, qboot, [integer ::], cap, e)
      call check_(error, e == CAPNP_OK, 'provide finish: bootstrap')
      if (allocated(error)) return
      before = rpc_pending_provisions(sconn)
      refs = sconn%exports(0)%refcount
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      pv = message_provide_init(msg, e)
      call provide_question_id_set(pv, 100_int64, e)
      tgt = provide_target_init(pv, e)
      call message_target_imported_cap_set(tgt, 0_int64, e)
      rid = recipient_id_new(m, e)
      call recipient_id_nonce_set(rid, 4242_int64, e)
      vat = recipient_id_vat_init(rid, e)
      call vat_id_host_set(vat, '127.0.0.1', e)
      call vat_id_port_set(vat, 9, e)
      call provide_recipient_set(pv, rid%p, e)
      call rpc_send_message(cconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(sconn, e)
      call rpc_recv_message(cconn%fd, m, e)
      call capnp_message_free(m)
      call check_(error, rpc_pending_provisions(sconn) == before + 1, &
                  'provide finish: arrangement is pending')
      if (allocated(error)) return
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      f = message_finish_init(msg, e)
      call finish_question_id_set(f, 100_int64, e)
      call finish_release_result_caps_set(f, .true., e)
      call finish_require_early_cancellation_workaround_set(f, .false., e)
      call rpc_send_message(cconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(sconn, e)
      call check_(error, rpc_pending_provisions(sconn) == before, &
                  'provide finish: Finish releases the arrangement')
      call check_(error, sconn%exports(0)%used .and. sconn%exports(0)%refcount == refs, &
                  'provide finish: only the pin is dropped')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_finish_provide_qid

   !> Cancellation is a Finish sent before Return, with the legacy early
   !> cancellation workaround disabled as required by modern peers.
   subroutine t_request_cancellation(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_cap_t) :: target
      type(capnp_message_t), target :: m, wire
      type(message_t) :: msg
      type(payload_t) :: params
      type(finish_t) :: finish
      integer(int64) :: qid
      integer :: a, b, n
      call bind_echo_srv_t(echo)
      call two_live_exports(a, b, n)
      call check_(error, n >= 1, 'cancel: server has a live export')
      if (allocated(error)) return
      target%kind = RPC_CAP_IMPORT
      target%id = int(a, int64)
      call rpc_call_begin(cli, target, ECHO_IFACE, 0, m, params, qid, err)
      call payload_content_set(params, capnp_new_struct(m, 1, 1, err), err)
      call rpc_call_send(cli, m, err)
      call rpc_request_cancellation(cli, qid, err)
      call check_(error, err == CAPNP_OK, 'cancel: Finish sent')

      ! Drain the Call and inspect the following Finish without dispatching
      ! the call, which models cancellation before application delivery.
      call rpc_recv_message(srv%fd, wire, err)
      call capnp_message_free(wire)
      call rpc_recv_message(srv%fd, wire, err)
      msg = message_read_root(wire, err)
      call check_(error, message_which(msg) == MESSAGE_FINISH_TAG, &
                  'cancel: request is Finish')
      finish = message_finish_get(msg, err)
      call check_(error, finish_question_id_get(finish) == qid, &
                  'cancel: question id')
      call check_(error, finish_release_result_caps_get(finish), &
                  'cancel: result caps released')
      call check_(error, .not. finish_require_early_cancellation_workaround_get(finish), &
                  'cancel: modern cancellation semantics')
      call check_(error, cli%questions(int(qid))%used .and. &
                  cli%questions(int(qid))%canceled, &
                  'cancel: question reserved until its return')
      call capnp_message_free(wire)

      call rpc_finish_send(cli, -1_int64, .false., err)
      call check_(error, err == CAPNP_ERR_BOUNDS, 'cancel: invalid finish id rejected')
      call rpc_request_cancellation(cli, -1_int64, err)
      call check_(error, err == CAPNP_ERR_BOUNDS, 'cancel: invalid cancellation id rejected')
   end subroutine t_request_cancellation

   !> A canceled question keeps its id until the late Return arrives, so
   !> that Return cannot become the result of the next call.
   subroutine t_cancel_reserves_qid(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: local_boot
      type(rpc_cap_t) :: cap
      type(capnp_message_t), target :: m
      type(payload_t) :: params
      type(capnp_ptr_t) :: s, content
      integer(int64) :: qboot, q1, q2
      integer :: fa, fb, e
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call px_socketpair(fa, fb, e)
      call check_(error, e == CAPNP_OK, 'cancel id: socketpair')
      if (allocated(error)) return
      local_boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, local_boot)
      local_boot => null()
      call rpc_conn_init(cconn, fa)
      call rpc_bootstrap_send(cconn, cap, e)
      qboot = cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call rpc_result_cap(cconn, qboot, [integer ::], cap, e)
      call check_(error, e == CAPNP_OK, 'cancel id: bootstrap')
      if (allocated(error)) return

      call capnp_message_init_builder(m, e)
      call rpc_call_begin(cconn, cap, ECHO_IFACE, 0, m, params, q1, e)
      s = capnp_new_struct(m, 1, 1, e)
      call capnp_set_i64(s, 0_int64, 1_int64, e)
      call capnp_set_text(s, 0, 'a', e)
      call payload_content_set(params, s, e)
      call rpc_call_send(cconn, m, e)
      call rpc_request_cancellation(cconn, q1, e)
      call check_(error, e == CAPNP_OK .and. cconn%questions(int(q1))%canceled, &
                  'cancel id: first call reserved')
      call rpc_wait(cconn, q1, e)
      call check_(error, e == RPC_ERR_EXCEPTION, 'cancel id: wait does not block')
      call rpc_wait(cconn, -1_int64, e)
      call check_(error, e == CAPNP_ERR_BOUNDS, 'cancel id: wait rejects a negative id')
      call rpc_wait(cconn, 64_int64, e)
      call check_(error, e == CAPNP_ERR_BOUNDS, 'cancel id: wait rejects an out of range id')

      call capnp_message_init_builder(m, e)
      call rpc_call_begin(cconn, cap, ECHO_IFACE, 0, m, params, q2, e)
      s = capnp_new_struct(m, 1, 1, e)
      call capnp_set_i64(s, 0_int64, 7_int64, e)
      call capnp_set_text(s, 0, 'b', e)
      call payload_content_set(params, s, e)
      call rpc_call_send(cconn, m, e)
      call check_(error, q2 /= q1, 'cancel id: new call does not reuse the id')
      if (allocated(error)) return

      call rpc_pump_once(sconn, e)
      call rpc_pump_once(sconn, e)
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, q2, e)
      call rpc_result_content(cconn, q2, content, e)
      call check_(error, e == CAPNP_OK .and. capnp_get_i64(content, 0_int64) == 14_int64, &
                  'cancel id: late return is not the new result')
      call check_(error, .not. cconn%questions(int(q1))%used, &
                  'cancel id: return releases the reserved id')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_cancel_reserves_qid

   subroutine fail_stream_send(self, bytes, err)
      type(fail_stream_t), intent(inout) :: self
      integer(int8), intent(inout), target :: bytes(:)
      integer, intent(out) :: err
      call bind_echo_srv_t(echo)
      if (self%accept_sends > 0) then
         self%accept_sends = self%accept_sends - 1
         err = CAPNP_OK
         if (size(bytes) < 0) err = CAPNP_ERR_IO
      else
         err = CAPNP_ERR_IO
      end if
   end subroutine fail_stream_send

   subroutine fail_stream_recv(self, bytes, err)
      type(fail_stream_t), intent(inout) :: self
      integer(int8), intent(inout), target :: bytes(:)
      integer, intent(out) :: err
      call bind_echo_srv_t(echo)
      err = CAPNP_ERR_IO
      if (size(bytes) < 0) self%accept_sends = 0
   end subroutine fail_stream_recv

   subroutine fail_stream_poll(self, timeout_ms, readable, err)
      type(fail_stream_t), intent(inout) :: self
      integer, intent(in) :: timeout_ms
      logical, intent(out) :: readable
      integer, intent(out) :: err
      call bind_echo_srv_t(echo)
      readable = .false.
      err = CAPNP_OK
      if (timeout_ms < 0) self%accept_sends = 0
   end subroutine fail_stream_poll

   subroutine fail_stream_close(self)
      type(fail_stream_t), intent(inout) :: self
      call bind_echo_srv_t(echo)
      self%accept_sends = 0
   end subroutine fail_stream_close

   !> A question allocated for a call or bootstrap that never leaves the
   !> vat must not stay reserved, or the table fills after repeated errors.
   subroutine t_send_failure_releases_qid(error)
      type(error_type), allocatable, intent(inout) :: error
      type(fail_stream_t), target :: broken
      type(rpc_conn_t), target :: cconn
      type(rpc_server_t), pointer :: local_boot
      type(rpc_cap_t) :: cap
      type(capnp_message_t), target :: m
      type(payload_t) :: params
      integer(int64) :: qid
      integer :: i, e
      call bind_echo_srv_t(echo)
      call bind_fail_stream_t(broken)
      local_boot => null()
      broken%accept_sends = 0
      call rpc_conn_init_stream(cconn, broken%rpc_byte_stream_t)
      qid = 0_int64
      do i = 1, 65
         call rpc_bootstrap_send(cconn, cap, e)
      end do
      call check_(error, e == CAPNP_ERR_IO, 'send fail: bootstrap reports the stream')
      call check_(error, .not. cconn%questions(0)%used, &
                  'send fail: bootstrap does not keep the question')
      cap = rpc_cap_t()
      call rpc_call_begin(cconn, cap, ECHO_IFACE, 0, m, params, qid, e)
      call check_(error, e == CAPNP_ERR_ARG .and. qid < 0_int64, &
                  'send fail: bad target releases its question')
      call check_(error, .not. cconn%questions(0)%used, &
                  'send fail: question table still empty')
      call rpc_conn_close(cconn)
   end subroutine t_send_failure_releases_qid

   !> A membrane checks calls, recursively wraps result capabilities,
   !> blocks client-side calls through an explicit wrapper, and revokes
   !> every server capability sharing its policy.
   subroutine t_membrane(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: mcli, msrv
      type(echo_srv_t), target :: inner_server
      type(rpc_membrane_server_t), target :: wrapped_server
      type(counting_membrane_policy_t), target :: policy_store
      type(rpc_server_t), pointer :: inner, mboot
      type(rpc_membrane_policy_t), pointer :: policy
      type(rpc_cap_t) :: root, adder, blocked
      type(capnp_message_t), target :: m
      type(payload_t) :: params
      type(capnp_ptr_t) :: s, content
      integer(int64) :: qb, qm, qa
      integer :: ma, mb, e
      logical :: handled

      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(inner_server)
      call bind_counting_membrane_policy_t(policy_store)
      call px_socketpair(ma, mb, e)
      call check_(error, e == CAPNP_OK, 'membrane: socketpair')
      if (allocated(error)) return
      inner => inner_server%rpc
      policy => policy_store%pol
      call rpc_membrane_server_init(wrapped_server, inner, policy)
      mboot => wrapped_server%rpc_server_t
      call rpc_conn_init(msrv, mb, mboot)
      mboot => null()
      call rpc_conn_init(mcli, ma)

      call rpc_bootstrap_send(mcli, root, e)
      qb = root%id
      call rpc_pump_once(msrv, e)
      call rpc_wait(mcli, qb, e)
      call rpc_result_cap(mcli, qb, [integer ::], root, e)
      call rpc_finish_send(mcli, qb, .true., e)
      call rpc_pump_once(msrv, e)

      call rpc_call_begin(mcli, root, ECHO_IFACE, 1, m, params, qm, e)
      s = capnp_new_struct(m, 1, 0, e)
      call capnp_set_i64(s, 0_int64, 100_int64, e)
      call payload_content_set(params, s, e)
      call rpc_call_send(mcli, m, e)
      call rpc_pump_once(msrv, e)
      call rpc_wait(mcli, qm, e)
      call rpc_result_cap(mcli, qm, [0], adder, e)
      call check_(error, e == CAPNP_OK .and. policy_store%inbound_calls == 1, &
                  'membrane: root call checked')

      call rpc_call_begin(mcli, adder, ECHO_IFACE, 0, m, params, qa, e)
      s = capnp_new_struct(m, 1, 0, e)
      call capnp_set_i64(s, 0_int64, 5_int64, e)
      call payload_content_set(params, s, e)
      call rpc_call_send(mcli, m, e)
      call rpc_pump_once(msrv, e)
      call rpc_wait(mcli, qa, e)
      call rpc_result_content(mcli, qa, content, e)
      call check_(error, e == CAPNP_OK .and. capnp_get_i64(content, 0_int64) == 105_int64, &
                  'membrane: recursive result capability works')
      call rpc_finish_send(mcli, qm, .true., e)
      call rpc_pump_once(msrv, e)
      call rpc_finish_send(mcli, qa, .false., e)
      call rpc_pump_once(msrv, e)
      call check_(error, policy_store%inbound_calls == 2, &
                  'membrane: recursive result capability checked')

      policy_store%block = .true.
      blocked = rpc_membrane_cap(adder, policy)
      call rpc_call_begin(mcli, blocked, ECHO_IFACE, 0, m, params, qa, e)
      call check_(error, e == RPC_ERR_EXCEPTION .and. qa < 0_int64, &
                  'membrane: client wrapper blocks before send')
      blocked = rpc_membrane_cap(adder, policy, reverse=.true.)
      call rpc_call_begin(mcli, blocked, ECHO_IFACE, 0, m, params, qa, e)
      call check_(error, e == RPC_ERR_EXCEPTION .and. &
                  policy_store%outbound_calls == 1, &
                  'membrane: reverse wrapper checks outbound calls')
      policy_store%block = .false.

      ! A pipelined capability must carry the question's membrane, so a
      ! revoke stops the call before it is written to the socket.
      blocked = rpc_membrane_cap(adder, policy)
      call capnp_message_init_builder(m, e)
      call rpc_call_begin(mcli, blocked, ECHO_IFACE, 0, m, params, qa, e)
      s = capnp_new_struct(m, 1, 0, e)
      call capnp_set_i64(s, 0_int64, 1_int64, e)
      call payload_content_set(params, s, e)
      call capnp_message_free(m)
      blocked = rpc_pipeline_cap(mcli, qa, [0])

      call rpc_membrane_revoke(policy_store%pol, 'test membrane revoked')
      call rpc_call_begin(mcli, blocked, ECHO_IFACE, 0, m, params, qa, e)
      call check_(error, e == RPC_ERR_EXCEPTION .and. qa < 0_int64, &
                  'membrane: revoked pipeline does not send')
      call rpc_pump_poll(msrv, 20, handled, e)
      call check_(error, e == CAPNP_OK .and. .not. handled, &
                  'membrane: server saw no pipelined call')
      call rpc_call_begin(mcli, adder, ECHO_IFACE, 0, m, params, qa, e)
      s = capnp_new_struct(m, 1, 0, e)
      call payload_content_set(params, s, e)
      call rpc_call_send(mcli, m, e)
      call rpc_pump_once(msrv, e)
      call rpc_wait(mcli, qa, e)
      call rpc_result_content(mcli, qa, content, e)
      call check_(error, e == RPC_ERR_EXCEPTION, &
                  'membrane: revocation reaches recursive wrappers')
      call rpc_finish_send(mcli, qa, .false., e)
      call rpc_pump_once(msrv, e)

      call rpc_conn_close(mcli)
      call rpc_conn_close(msrv)
   end subroutine t_membrane

   !> A cap-returning call against a full export table is an exception,
   !> and the membrane wrapper built for that call is not left allocated.
   subroutine t_export_table_full(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: mcli, msrv
      type(echo_srv_t), target :: inner_server
      type(rpc_membrane_server_t), target :: wrapped_server
      type(counting_membrane_policy_t), target :: policy_store
      type(rpc_server_t), pointer :: inner, mboot
      type(rpc_membrane_policy_t), pointer :: policy
      type(rpc_cap_t) :: root
      type(capnp_message_t), target :: m
      type(payload_t) :: params
      type(capnp_ptr_t) :: s, content
      integer(int64) :: q
      integer :: ma, mb, e, i, nused
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(inner_server)
      call bind_counting_membrane_policy_t(policy_store)
      call px_socketpair(ma, mb, e)
      call check_(error, e == CAPNP_OK, 'export full: socketpair')
      if (allocated(error)) return
      inner => inner_server%rpc
      policy => policy_store%pol
      call rpc_membrane_server_init(wrapped_server, inner, policy)
      mboot => wrapped_server%rpc_server_t
      call rpc_conn_init(msrv, mb, mboot)
      msrv%max_exports = size(msrv%exports)
      mboot => null()
      call rpc_conn_init(mcli, ma)
      call rpc_bootstrap_send(mcli, root, e)
      q = root%id
      call rpc_pump_once(msrv, e)
      call rpc_wait(mcli, q, e)
      call rpc_result_cap(mcli, q, [integer ::], root, e)
      call rpc_finish_send(mcli, q, .true., e)
      call rpc_pump_once(msrv, e)
      do i = 1, 63
         call rpc_call_begin(mcli, root, ECHO_IFACE, 1, m, params, q, e)
         s = capnp_new_struct(m, 1, 0, e)
         call capnp_set_i64(s, 0_int64, int(i, int64), e)
         call payload_content_set(params, s, e)
         call rpc_call_send(mcli, m, e)
         call rpc_pump_once(msrv, e)
         call rpc_wait(mcli, q, e)
         call rpc_result_content(mcli, q, content, e)
         if (e /= CAPNP_OK) exit
         call rpc_finish_send(mcli, q, .true., e)
         call rpc_pump_once(msrv, e)
      end do
      call check_(error, e == CAPNP_OK, 'export full: table filled')
      if (allocated(error)) return
      nused = 0
      do i = 0, size(msrv%exports) - 1
         if (msrv%exports(i)%used) nused = nused + 1
      end do
      call check_(error, nused == size(msrv%exports), 'export full: every slot is live')
      call rpc_call_begin(mcli, root, ECHO_IFACE, 1, m, params, q, e)
      s = capnp_new_struct(m, 1, 0, e)
      call capnp_set_i64(s, 0_int64, 9_int64, e)
      call payload_content_set(params, s, e)
      call rpc_call_send(mcli, m, e)
      call rpc_pump_once(msrv, e)
      call rpc_wait(mcli, q, e)
      call rpc_result_content(mcli, q, content, e)
      call check_(error, e == RPC_ERR_EXCEPTION, 'export full: mint is an exception')
      nused = 0
      do i = 0, size(msrv%exports) - 1
         if (msrv%exports(i)%used) nused = nused + 1
      end do
      call check_(error, nused == size(msrv%exports), 'export full: no partial export kept')
      call rpc_finish_send(mcli, q, .false., e)
      call rpc_pump_once(msrv, e)
      call rpc_call_begin(mcli, root, ECHO_IFACE, 0, m, params, q, e)
      s = capnp_new_struct(m, 1, 1, e)
      call capnp_set_i64(s, 0_int64, 3_int64, e)
      call capnp_set_text(s, 0, 'z', e)
      call payload_content_set(params, s, e)
      call rpc_call_send(mcli, m, e)
      call rpc_pump_once(msrv, e)
      call rpc_wait(mcli, q, e)
      call rpc_result_content(mcli, q, content, e)
      call check_(error, e == CAPNP_OK .and. capnp_get_i64(content, 0_int64) == 6_int64, &
                  'export full: later call still answers')
      call rpc_conn_close(mcli)
      call rpc_conn_close(msrv)
   end subroutine t_export_table_full

   !> Connections can own an abstract byte stream rather than depending
   !> on the integer descriptor adapter in the RPC core.
   subroutine t_pluggable_transport(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_fd_stream_t), target :: astream, bstream
      type(rpc_conn_t), target :: aconn, bconn
      type(echo_srv_t), target :: stream_server
      type(rpc_server_t), pointer :: stream_boot
      type(rpc_cap_t) :: cap
      integer :: e
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(stream_server)
      call rpc_socketpair_streams(astream, bstream, e)
      call check_(error, e == CAPNP_OK, 'transport: stream socketpair')
      if (allocated(error)) return
      stream_boot => null()
      call rpc_conn_init_stream(aconn, astream)
      stream_boot => stream_server%rpc
      call rpc_conn_init_stream(bconn, bstream, stream_boot)
      call rpc_bootstrap_send(aconn, cap, e)
      call rpc_pump_once(bconn, e)
      call rpc_wait(aconn, cap%id, e)
      call check_(error, e == CAPNP_OK, 'transport: bootstrap over byte stream')
      call rpc_conn_close(aconn)
      call rpc_conn_close(bconn)
      call check_(error, astream%fd == PX_BAD_FD .and. bstream%fd == PX_BAD_FD, &
                  'transport: adapter close owns descriptors')
   end subroutine t_pluggable_transport

   !> Bootstrap, then a call on the still-promised bootstrap cap
   !> (pipelining), then settle the cap and call again.
   subroutine t_bootstrap_and_echo(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_cap_t) :: bootcap, settled
      type(capnp_message_t), target :: m
      type(payload_t) :: params
      type(capnp_ptr_t) :: s, content
      integer(int64) :: q0, q1, q2
      character(len=:), allocatable :: txt

      call bind_echo_srv_t(echo)
      call rpc_bootstrap_send(cli, bootcap, err)
      call check_(error, err == CAPNP_OK .and. bootcap%kind == RPC_CAP_PIPELINE, 'rpc: bootstrap sent')
      q0 = bootcap%id
      call rpc_pump_once(srv, err)
      call check_(error, err == CAPNP_OK, 'rpc: server answered bootstrap')

      ! Pipelined call: target the bootstrap promise before waiting.
      call rpc_call_begin(cli, bootcap, ECHO_IFACE, 0, m, params, q1, err)
      call check_(error, err == CAPNP_OK, 'rpc: call begin (pipelined)')
      s = capnp_new_struct(m, 1, 1, err)
      call capnp_set_i64(s, 0_int64, 21_int64, err)
      call capnp_set_text(s, 0, 'hi', err)
      call payload_content_set(params, s, err)
      call rpc_call_send(cli, m, err)
      call check_(error, err == CAPNP_OK, 'rpc: call sent')
      call rpc_pump_once(srv, err)
      call check_(error, err == CAPNP_OK, 'rpc: server dispatched pipelined call')

      call rpc_wait(cli, q0, err)
      call check_(error, err == CAPNP_OK, 'rpc: bootstrap returned')
      call rpc_result_cap(cli, q0, [integer ::], settled, err)
      call check_(error, err == CAPNP_OK .and. settled%kind == RPC_CAP_IMPORT, 'rpc: bootstrap cap settles')

      call rpc_wait(cli, q1, err)
      call check_(error, err == CAPNP_OK, 'rpc: echo returned')
      call rpc_result_content(cli, q1, content, err)
      call check_(error, err == CAPNP_OK, 'rpc: echo content')
      call check_(error, capnp_get_i64(content, 0_int64) == 42_int64, 'rpc: echo doubles')
      call capnp_get_text(content, 0, txt, err)
      call check_(error, txt == 'echo: hi', 'rpc: echo text')

      ! Settled-import call.
      call rpc_call_begin(cli, settled, ECHO_IFACE, 0, m, params, q2, err)
      s = capnp_new_struct(m, 1, 1, err)
      call capnp_set_i64(s, 0_int64, 5_int64, err)
      call capnp_set_text(s, 0, 'yo', err)
      call payload_content_set(params, s, err)
      call rpc_call_send(cli, m, err)
      call rpc_pump_once(srv, err)
      call rpc_wait(cli, q2, err)
      call rpc_result_content(cli, q2, content, err)
      call check_(error, err == CAPNP_OK .and. capnp_get_i64(content, 0_int64) == 10_int64, &
                  'rpc: settled call')

      call rpc_finish_send(cli, q0, .true., err)
      call rpc_pump_once(srv, err)
      call rpc_finish_send(cli, q1, .false., err)
      call rpc_pump_once(srv, err)
      call rpc_finish_send(cli, q2, .false., err)
      call rpc_pump_once(srv, err)
      call check_(error, err == CAPNP_OK, 'rpc: finishes processed')
   end subroutine t_bootstrap_and_echo

   !> Method 1 mints an adder capability in its results; pipeline into it
   !> before the return settles, then settle and call the import.
   subroutine t_cap_result_and_pipeline(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_cap_t) :: bootcap, adder_p, adder
      type(capnp_message_t), target :: m
      type(payload_t) :: params
      type(capnp_ptr_t) :: s, content
      integer(int64) :: qb, qm, qp, qs

      call bind_echo_srv_t(echo)
      call rpc_bootstrap_send(cli, bootcap, err)
      qb = bootcap%id
      call rpc_pump_once(srv, err)

      ! make-adder(base=100)
      call rpc_call_begin(cli, bootcap, ECHO_IFACE, 1, m, params, qm, err)
      s = capnp_new_struct(m, 1, 0, err)
      call capnp_set_i64(s, 0_int64, 100_int64, err)
      call payload_content_set(params, s, err)
      call rpc_call_send(cli, m, err)
      call rpc_pump_once(srv, err)
      call check_(error, err == CAPNP_OK, 'rpc: make-adder dispatched')

      ! Pipeline: add(5) on the promised adder at results ptr field 0.
      adder_p = rpc_pipeline_cap(cli, qm, [0])
      call rpc_call_begin(cli, adder_p, ECHO_IFACE, 0, m, params, qp, err)
      s = capnp_new_struct(m, 1, 0, err)
      call capnp_set_i64(s, 0_int64, 5_int64, err)
      call payload_content_set(params, s, err)
      call rpc_call_send(cli, m, err)
      call rpc_pump_once(srv, err)
      call check_(error, err == CAPNP_OK, 'rpc: pipelined add dispatched')

      call rpc_wait(cli, qb, err)
      call rpc_wait(cli, qm, err)
      call rpc_wait(cli, qp, err)
      call rpc_result_content(cli, qp, content, err)
      call check_(error, err == CAPNP_OK .and. capnp_get_i64(content, 0_int64) == 105_int64, &
                  'rpc: pipelined add result')
      call rpc_finish_send(cli, qb, .true., err)
      call rpc_pump_once(srv, err)
      call rpc_finish_send(cli, qp, .false., err)
      call rpc_pump_once(srv, err)

      ! Settle the adder and call it directly.
      call rpc_result_cap(cli, qm, [0], adder, err)
      call check_(error, err == CAPNP_OK .and. adder%kind == RPC_CAP_IMPORT, 'rpc: adder settles')
      call rpc_call_begin(cli, adder, ECHO_IFACE, 0, m, params, qs, err)
      s = capnp_new_struct(m, 1, 0, err)
      call capnp_set_i64(s, 0_int64, 7_int64, err)
      call payload_content_set(params, s, err)
      call rpc_call_send(cli, m, err)
      call rpc_pump_once(srv, err)
      call rpc_wait(cli, qs, err)
      call rpc_result_content(cli, qs, content, err)
      call check_(error, err == CAPNP_OK .and. capnp_get_i64(content, 0_int64) == 107_int64, &
                  'rpc: settled adder call')
      call rpc_finish_send(cli, qs, .false., err)
      call rpc_pump_once(srv, err)

      ! Retain the adder import across the finish of its origin question.
      call rpc_finish_send(cli, qm, .true., err)
      call rpc_pump_once(srv, err)
      call rpc_call_begin(cli, adder, ECHO_IFACE, 0, m, params, qs, err)
      s = capnp_new_struct(m, 1, 0, err)
      call capnp_set_i64(s, 0_int64, 1_int64, err)
      call payload_content_set(params, s, err)
      call rpc_call_send(cli, m, err)
      call rpc_pump_once(srv, err)
      call rpc_wait(cli, qs, err)
      call rpc_result_content(cli, qs, content, err)
      call check_(error, err == CAPNP_OK .and. capnp_get_i64(content, 0_int64) == 101_int64, &
                  'rpc: retained cap survives finish')
      call rpc_finish_send(cli, qs, .false., err)
      call rpc_pump_once(srv, err)

      ! Release the adder. A call to that export id is no longer a current
      ! export, so the vat aborts, as C++ 1.4.0 does.
      call rpc_release_send(cli, adder, err)
      call rpc_pump_once(srv, err)
      call check_(error, err == CAPNP_OK .and. .not. srv%exports(int(adder%id))%used, &
                  'rpc: release drops the export')
      call rpc_call_begin(cli, adder, ECHO_IFACE, 0, m, params, qs, err)
      s = capnp_new_struct(m, 1, 0, err)
      call capnp_set_i64(s, 0_int64, 1_int64, err)
      call payload_content_set(params, s, err)
      call rpc_call_send(cli, m, err)
      call expect_abort(srv, cli%fd, 'not a current export ID', error, &
                        'rpc: call to a released export aborts')
      call rpc_conn_close(cli)
      call rpc_conn_close(srv)
      rpc_up = .false.
   end subroutine t_cap_result_and_pipeline

   !> Unknown method ids surface as exception returns.
   subroutine t_exception(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_cap_t) :: bootcap
      type(capnp_message_t), target :: m
      type(payload_t) :: params
      type(capnp_ptr_t) :: s, content
      integer(int64) :: qb, qx
      call bind_echo_srv_t(echo)
      call rpc_bootstrap_send(cli, bootcap, err)
      qb = bootcap%id
      call rpc_pump_once(srv, err)
      call rpc_call_begin(cli, bootcap, ECHO_IFACE, 42, m, params, qx, err)
      s = capnp_new_struct(m, 1, 0, err)
      call payload_content_set(params, s, err)
      call rpc_call_send(cli, m, err)
      call rpc_pump_once(srv, err)
      call rpc_wait(cli, qb, err)
      call rpc_wait(cli, qx, err)
      call rpc_result_content(cli, qx, content, err)
      call check_(error, err == RPC_ERR_EXCEPTION, 'rpc: bad method raises')
      call rpc_finish_send(cli, qb, .true., err)
      call rpc_pump_once(srv, err)
      call rpc_finish_send(cli, qx, .false., err)
      call rpc_pump_once(srv, err)
   end subroutine t_exception

   !> The obsolete save/delete messages are gone from the protocol, so
   !> they must come back as Message.unimplemented echoing the original.
   !> An unimplemented reply for any message other than Resolve aborts,
   !> which is what C++ 1.4.0 does.
   subroutine t_unimplemented(error)
      type(error_type), allocatable, intent(inout) :: error
      type(capnp_message_t), target :: m, rm
      type(message_t) :: msg, rmsg
      type(exception_t) :: ex
      character(len=:), allocatable :: reason
      call bind_echo_srv_t(echo)
      call capnp_message_init_builder(m, err)
      msg = message_new_root(m, err)
      call message_obsolete_delete_set(msg, capnp_new_struct(m, 1, 0, err), err)
      call rpc_send_message(cli%fd, m, err)
      call capnp_message_free(m)
      call check_(error, err == CAPNP_OK, 'rpc: obsoleteDelete sent')
      call rpc_pump_once(srv, err)
      call check_(error, err == CAPNP_OK, 'rpc: server handled obsoleteDelete')

      call rpc_recv_message(cli%fd, rm, err)
      call check_(error, err == CAPNP_OK, 'rpc: reply read')
      if (allocated(error)) return
      rmsg = message_read_root(rm, err)
      call check_(error, err == CAPNP_OK .and. &
                  message_which(rmsg) == MESSAGE_UNIMPLEMENTED_TAG, &
                  'rpc: reply is unimplemented')
      ! The reply echoes the message it could not handle, which is how the
      ! sender knows which one was refused.
      msg = message_unimplemented_get(rmsg, err)
      call check_(error, err == CAPNP_OK .and. &
                  message_which(msg) == MESSAGE_OBSOLETE_DELETE_TAG, &
                  'rpc: unimplemented echoes the original')
      call capnp_message_free(rm)

      ! An unimplemented reply for a message this vat sends aborts.
      call capnp_message_init_builder(m, err)
      msg = message_new_root(m, err)
      rmsg = message_unimplemented_init(msg, err)
      call message_obsolete_save_set(rmsg, capnp_new_struct(m, 1, 0, err), err)
      call rpc_send_message(srv%fd, m, err)
      call capnp_message_free(m)
      call rpc_pump_once(cli, err)
      call check_(error, .not. rpc_conn_alive(cli), &
                  'rpc: unimplemented of a required message aborts')
      call recv_within(srv%fd, rm, error, 'rpc: unimplemented abort arrives')
      if (allocated(error)) return
      rmsg = message_read_root(rm, err)
      ex = message_abort_get(rmsg, err)
      call exception_reason_get(ex, reason, err)
      call check_(error, index(reason, 'required RPC message type') > 0, &
                  'rpc: unimplemented abort reason')
      call capnp_message_free(rm)
      call rpc_conn_close(cli)
      call rpc_conn_close(srv)
      rpc_up = .false.
   end subroutine t_unimplemented

   ! ------------------------------------------------------------------
   ! Level 3: handing a capability to a third vat
   ! ------------------------------------------------------------------

   !> Alice -> Bob: hold export `eid` for whoever presents `nonce`.
   subroutine send_provide(qid, eid, nonce, e)
      integer(int64), intent(in) :: qid, nonce
      integer, intent(in) :: eid
      integer, intent(out) :: e
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(provide_t) :: pv
      type(message_target_t) :: tgt
      type(recipient_id_t) :: rid
      type(vat_id_t) :: vat
      call bind_echo_srv_t(echo)
      call capnp_message_init_builder(m, e)
      if (e /= CAPNP_OK) return
      msg = message_new_root(m, e)
      if (e /= CAPNP_OK) return
      pv = message_provide_init(msg, e)
      if (e /= CAPNP_OK) return
      call provide_question_id_set(pv, qid, e)
      if (e /= CAPNP_OK) return
      tgt = provide_target_init(pv, e)
      if (e /= CAPNP_OK) return
      call message_target_imported_cap_set(tgt, int(eid, int64), e)
      if (e /= CAPNP_OK) return
      rid = recipient_id_new(m, e)
      if (e /= CAPNP_OK) return
      call recipient_id_nonce_set(rid, nonce, e)
      if (e /= CAPNP_OK) return
      vat = recipient_id_vat_init(rid, e)
      if (e /= CAPNP_OK) return
      call vat_id_host_set(vat, '127.0.0.1', e)
      if (e /= CAPNP_OK) return
      call vat_id_port_set(vat, 4000, e)
      if (e /= CAPNP_OK) return
      call provide_recipient_set(pv, rid%p, e)
      if (e /= CAPNP_OK) return
      call rpc_send_message(cli%fd, m, e)
      call capnp_message_free(m)
   end subroutine send_provide

   !> Carol -> Bob: claim the capability held under `nonce`.
   subroutine send_accept(qid, nonce, e)
      integer(int64), intent(in) :: qid, nonce
      integer, intent(out) :: e
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(accept_t) :: ac
      type(provision_id_t) :: pid
      call bind_echo_srv_t(echo)
      call capnp_message_init_builder(m, e)
      if (e /= CAPNP_OK) return
      msg = message_new_root(m, e)
      if (e /= CAPNP_OK) return
      ac = message_accept_init(msg, e)
      if (e /= CAPNP_OK) return
      call accept_question_id_set(ac, qid, e)
      if (e /= CAPNP_OK) return
      pid = provision_id_new(m, e)
      if (e /= CAPNP_OK) return
      call provision_id_nonce_set(pid, nonce, e)
      if (e /= CAPNP_OK) return
      call accept_provision_set(ac, pid%p, e)
      if (e /= CAPNP_OK) return
      call rpc_send_message(cli%fd, m, e)
      call capnp_message_free(m)
   end subroutine send_accept

   !> Read one Return: its answerId, whether it is an exception, and the
   !> pointer kind of its content.
   !> Polls first: a Return that never comes is the interesting failure
   !> in these cases, and reading a socket that will never speak would
   !> hang the suite instead of failing it.
   subroutine recv_answer(ansid, is_exc, kind, e)
      integer(int64), intent(out) :: ansid
      logical, intent(out) :: is_exc
      integer, intent(out) :: kind, e
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(return_t) :: r
      type(payload_t) :: pl
      type(capnp_ptr_t) :: content
      logical :: readable
      call bind_echo_srv_t(echo)
      ansid = -1_int64
      is_exc = .false.
      kind = CAPNP_PK_NULL
      call px_poll_in(cli%fd, 200, readable, e)
      if (e /= CAPNP_OK) return
      if (.not. readable) then
         e = CAPNP_ERR_IO
         return
      end if
      call rpc_recv_message(cli%fd, m, e)
      if (e /= CAPNP_OK) return
      msg = message_read_root(m, e)
      if (e /= CAPNP_OK) return
      if (message_which(msg) /= MESSAGE_RETURN_TAG) then
         e = CAPNP_ERR_KIND
         call capnp_message_free(m)
         return
      end if
      r = message_return_get(msg, e)
      if (e /= CAPNP_OK) return
      ansid = return_answer_id_get(r)
      is_exc = return_which(r) /= RETURN_RESULTS_TAG
      if (.not. is_exc) then
         pl = return_results_get(r, e)
         if (e /= CAPNP_OK) return
         content = payload_content_get(pl, e)
         if (e /= CAPNP_OK) return
         kind = content%kind
      end if
      e = CAPNP_OK
      call capnp_message_free(m)
   end subroutine recv_answer

   !> A capability provided for a third vat is claimable exactly once.
   subroutine t_provide_and_accept(error)
      type(error_type), allocatable, intent(inout) :: error
      integer :: a, b, n, kind
      integer(int64) :: ansid
      integer(int64), parameter :: nonce = int(z'FEEDFACE', int64)
      logical :: is_exc
      call bind_echo_srv_t(echo)
      call two_live_exports(a, b, n)
      call check_(error, a >= 0, 'provide: server has a live export')
      if (allocated(error)) return

      call send_provide(80_int64, a, nonce, err)
      call check_(error, err == CAPNP_OK, 'provide: sent')
      call rpc_pump_once(srv, err)
      call check_(error, err == CAPNP_OK, 'provide: server handled')
      call recv_answer(ansid, is_exc, kind, err)
      call check_(error, err == CAPNP_OK .and. ansid == 80_int64 .and. .not. is_exc, &
                  'provide: answered without exception')
      call check_(error, rpc_pending_provisions(srv) == 1, &
                  'provide: arrangement recorded')

      call send_accept(81_int64, nonce, err)
      call rpc_pump_once(srv, err)
      call recv_answer(ansid, is_exc, kind, err)
      call check_(error, err == CAPNP_OK .and. ansid == 81_int64 .and. .not. is_exc, &
                  'accept: answered without exception')
      ! What comes back is a capability, not a struct.
      call check_(error, kind == CAPNP_PK_CAP, 'accept: content is a capability')
      call check_(error, rpc_pending_provisions(srv) == 0, &
                  'accept: arrangement consumed')

      ! A nonce is single-use: leaving it claimable would let anyone who
      ! learned it take the capability again.
      call send_accept(82_int64, nonce, err)
      call rpc_pump_once(srv, err)
      call recv_answer(ansid, is_exc, kind, err)
      call check_(error, err == CAPNP_OK .and. ansid == 82_int64 .and. is_exc, &
                  'accept: replay refused')
   end subroutine t_provide_and_accept

   !> An Accept naming a nonce nobody arranged is refused, even while a
   !> different arrangement is standing: matching is on the nonce, not on
   !> the mere existence of something to hand over.
   subroutine t_accept_unknown_nonce(error)
      type(error_type), allocatable, intent(inout) :: error
      integer :: a, b, n, kind
      integer(int64) :: ansid
      integer(int64), parameter :: arranged = int(z'C0FFEE', int64)
      logical :: is_exc
      call bind_echo_srv_t(echo)
      call two_live_exports(a, b, n)
      call check_(error, a >= 0, 'accept: server has a live export')
      if (allocated(error)) return

      call send_provide(84_int64, a, arranged, err)
      call rpc_pump_once(srv, err)
      call recv_answer(ansid, is_exc, kind, err)
      call check_(error, err == CAPNP_OK .and. .not. is_exc, 'accept: setup provide')

      call send_accept(85_int64, int(z'DEADBEEF', int64), err)
      call rpc_pump_once(srv, err)
      call recv_answer(ansid, is_exc, kind, err)
      call check_(error, err == CAPNP_OK .and. ansid == 85_int64 .and. is_exc, &
                  'accept: unknown nonce refused')
      call check_(error, rpc_pending_provisions(srv) == 1, &
                  'accept: the standing arrangement is untouched')

      ! Clear it, so later cases start from an empty table.
      call send_accept(87_int64, arranged, err)
      call rpc_pump_once(srv, err)
      call recv_answer(ansid, is_exc, kind, err)
      call check_(error, err == CAPNP_OK .and. .not. is_exc, 'accept: arranged nonce claimed')
   end subroutine t_accept_unknown_nonce

   !> Providing a capability the vat does not host is refused, and leaves
   !> no arrangement behind.
   subroutine t_provide_unhosted(error)
      type(error_type), allocatable, intent(inout) :: error
      integer :: kind, before
      integer(int64) :: ansid
      logical :: is_exc
      call bind_echo_srv_t(echo)
      before = rpc_pending_provisions(srv)
      call send_provide(86_int64, size(srv%exports) - 1, 1234_int64, err)
      call rpc_pump_once(srv, err)
      call recv_answer(ansid, is_exc, kind, err)
      call check_(error, err == CAPNP_OK .and. ansid == 86_int64 .and. is_exc, &
                  'provide: unhosted target refused')
      call check_(error, rpc_pending_provisions(srv) == before, &
                  'provide: nothing recorded for a refused target')
   end subroutine t_provide_unhosted

   !> Two arrangements over the same capability are independent: claiming
   !> one leaves the other standing.
   subroutine t_two_provisions_independent(error)
      type(error_type), allocatable, intent(inout) :: error
      integer :: a, b, n, kind, before
      integer(int64) :: ansid
      logical :: is_exc
      call bind_echo_srv_t(echo)
      call two_live_exports(a, b, n)
      if (allocated(error)) return
      before = rpc_pending_provisions(srv)

      call send_provide(90_int64, a, int(z'AAA', int64), err)
      call rpc_pump_once(srv, err)
      call recv_answer(ansid, is_exc, kind, err)
      call send_provide(91_int64, a, int(z'BBB', int64), err)
      call rpc_pump_once(srv, err)
      call recv_answer(ansid, is_exc, kind, err)
      call check_(error, rpc_pending_provisions(srv) == before + 2, &
                  'provide: two arrangements recorded')

      call send_accept(92_int64, int(z'AAA', int64), err)
      call rpc_pump_once(srv, err)
      call recv_answer(ansid, is_exc, kind, err)
      call check_(error, err == CAPNP_OK .and. .not. is_exc, 'accept: first claimed')
      call check_(error, rpc_pending_provisions(srv) == before + 1, &
                  'accept: the other arrangement stands')

      call send_accept(93_int64, int(z'BBB', int64), err)
      call rpc_pump_once(srv, err)
      call recv_answer(ansid, is_exc, kind, err)
      call check_(error, err == CAPNP_OK .and. .not. is_exc, 'accept: second claimed')
      call check_(error, rpc_pending_provisions(srv) == before, &
                  'accept: both arrangements consumed')
   end subroutine t_two_provisions_independent

   !> Level 2 persistence hook: Persistent.save on the bootstrap cap
   !> answers an application-defined SturdyRef.
   subroutine t_persistent_save(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_cap_t) :: bootcap
      type(capnp_message_t), target :: m, owner_msg
      type(capnp_ptr_t) :: owner, sturdy_ref, save_results
      integer(int64) :: qb, qs
      character(len=:), allocatable :: ref
      call bind_echo_srv_t(echo)
      call rpc_bootstrap_send(cli, bootcap, err)
      qb = bootcap%id
      call rpc_pump_once(srv, err)

      ! Persistent<SturdyRef, Owner>.save carries an application-defined
      ! owner in SaveParams.sealFor.
      call capnp_message_init_builder(owner_msg, err)
      owner = capnp_new_struct(owner_msg, 0, 1, err)
      call capnp_set_root(owner_msg, owner, err)
      call capnp_set_text(owner, 0, 'alice', err)
      call rpc_persistent_save_begin(cli, bootcap, m, owner, qs, err)
      call rpc_call_send(cli, m, err)
      call rpc_pump_once(srv, err)
      call rpc_wait(cli, qb, err)
      call rpc_persistent_save_wait(cli, qs, sturdy_ref, err)
      call check_(error, err == CAPNP_OK, 'rpc: save returned')
      call check_(error, sturdy_ref%kind == CAPNP_PK_LIST, 'rpc: sturdy ref pointer returned')
      call rpc_result_content(cli, qs, save_results, err)
      call capnp_get_text(save_results, 0, ref, err)
      call check_(error, err == CAPNP_OK .and. ref == 'sturdy:echo-main:alice', &
                  'rpc: sealed sturdy ref')
      call rpc_finish_send(cli, qb, .true., err)
      call rpc_pump_once(srv, err)
      call rpc_finish_send(cli, qs, .false., err)
      call rpc_pump_once(srv, err)
      call capnp_message_free(owner_msg)
   end subroutine t_persistent_save

   !> An unknown Resolve releases its incoming capability. sendResultsTo.yourself holds the
   !> results and returns resultsSentElsewhere.
   subroutine t_resolve_and_tail_calls(error)
      type(error_type), allocatable, intent(inout) :: error
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(resolve_t) :: rv
      type(cap_descriptor_t) :: cd
      type(call_t) :: c
      type(message_target_t) :: tgt
      type(rpc_cap_t) :: bootcap
      type(payload_t) :: params
      type(capnp_ptr_t) :: s
      integer(int64) :: qb, qy
      logical :: readable

      ! A Resolve for an import this vat has never seen drops the incoming
      ! senderHosted capability, so its sender receives Release(id, 1).
      call bind_echo_srv_t(echo)
      call capnp_message_init_builder(m, err)
      msg = message_new_root(m, err)
      rv = message_resolve_init(msg, err)
      call resolve_promise_id_set(rv, 7_int64, err)
      cd = resolve_cap_init(rv, err)
      call cap_descriptor_sender_hosted_set(cd, 0_int64, err)
      call rpc_send_message(cli%fd, m, err)
      call capnp_message_free(m)
      call rpc_pump_once(srv, err)
      call check_(error, err == CAPNP_OK .and. rpc_conn_alive(srv), &
                  'rpc: unknown resolve is ignored')
      call check_(error, next_is_release_of(0_int64, err), &
                  'rpc: unknown resolve releases incoming capability')

      ! sendResultsTo.yourself runs the call and holds the results.
      ! Nothing is written until a takeFrom names that answer.
      call rpc_bootstrap_send(cli, bootcap, err)
      qb = bootcap%id
      call rpc_pump_once(srv, err)
      call rpc_call_begin(cli, bootcap, ECHO_IFACE, 0, m, params, qy, err)
      msg = message_read_root(m, err)
      c = message_call_get(msg, err)
      call call_send_results_to_yourself_set(c, err)
      s = capnp_new_struct(m, 1, 1, err)
      call capnp_set_i64(s, 0_int64, 1_int64, err)
      call capnp_set_text(s, 0, 'x', err)
      call payload_content_set(params, s, err)
      call rpc_call_send(cli, m, err)
      call rpc_pump_once(srv, err)
      call rpc_wait(cli, qb, err)
      ! resultsSentElsewhere is sent when a takeFrom arrives, not when
      ! the yourself call is delivered.
      call px_poll_in(cli%fd, 50, readable, err)
      call check_(error, err == CAPNP_OK .and. .not. readable, &
                  'rpc: yourself does not return before takeFrom')
      call check_(error, rpc_conn_alive(srv), 'rpc: yourself leaves the connection up')
      call rpc_finish_send(cli, qb, .true., err)
      call rpc_pump_once(srv, err)
      call rpc_finish_send(cli, qy, .false., err)
      call rpc_pump_once(srv, err)
      ! Nothing took the answer, so its Finish draws resultsSentElsewhere.
      call px_poll_in(cli%fd, 200, readable, err)
      call check_(error, err == CAPNP_OK .and. readable, &
                  'rpc: yourself Finish draws resultsSentElsewhere')
      if (readable) call rpc_pump_once(cli, err)
      call check_(error, err == CAPNP_OK .and. rpc_conn_alive(cli), &
                  'rpc: a Return after Finish is legal')
      ! A takeFromOtherQuestion that does not name a yourself redirect
      ! aborts the connection. That case has its own pair
      ! (rpc-take-from-normal-answer) so this shared pair stays up.
   end subroutine t_resolve_and_tail_calls

   !> A senderPromise capTable entry settles into a usable import, per
   !> the continue-using-the-promise allowance.
   subroutine t_sender_promise_import(error)
      type(error_type), allocatable, intent(inout) :: error
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(return_t) :: r
      type(payload_t) :: pl
      type(cap_descriptor_t) :: cd
      type(capnp_ptr_t) :: ctab
      type(rpc_cap_t) :: bootcap, cap
      integer(int64) :: qb

      ! Impersonate the peer: swallow the bootstrap off the raw fd and
      ! answer it with a senderPromise capability.
      call bind_echo_srv_t(echo)
      call rpc_bootstrap_send(cli, bootcap, err)
      qb = bootcap%id
      block
         type(capnp_message_t), target :: drain
         call rpc_recv_message(srv%fd, drain, err)
         call capnp_message_free(drain)
      end block
      call capnp_message_init_builder(m, err)
      msg = message_new_root(m, err)
      r = message_return_init(msg, err)
      call return_answer_id_set(r, qb, err)
      pl = return_results_init(r, err)
      call payload_content_set(pl, rpc_make_cap_ptr(m, 0), err)
      ctab = payload_cap_table_init(pl, 1_int64, err)
      cd%p = capnp_list_get_struct(ctab, 0, err)
      call cap_descriptor_sender_promise_set(cd, 5_int64, err)
      call rpc_send_message(srv%fd, m, err)
      call capnp_message_free(m)
      call rpc_wait(cli, qb, err)
      call rpc_result_cap(cli, qb, [integer ::], cap, err)
      call check_(error, err == CAPNP_OK .and. cap%kind == RPC_CAP_IMPORT .and. &
                  cap%id == 5_int64, 'rpc: senderPromise settles as import')
      call rpc_finish_send(cli, qb, .true., err)
      call rpc_pump_once(srv, err)
   end subroutine t_sender_promise_import

   !> senderLoopback aimed at a capability this vat hosts aborts: that
   !> object does not point back at the sender. An unknown export id
   !> aborts with the export-id reason.
   subroutine t_disembargo_echo(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: boot
      type(rpc_cap_t) :: cap
      type(capnp_message_t), target :: reply
      type(message_t) :: rmsg
      type(disembargo_t) :: rd
      type(message_target_t) :: rtgt
      type(exception_t) :: ex
      character(len=:), allocatable :: reason
      integer :: fa, fb, e
      integer(int64) :: qboot
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call px_socketpair(fa, fb, e)
      boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, boot)
      boot => null()
      call rpc_conn_init(cconn, fa)
      call rpc_bootstrap_send(cconn, cap, e)
      qboot = cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call check_(error, e == CAPNP_OK .and. sconn%exports(0)%used, &
                  'rpc: disembargo export is live')
      if (allocated(error)) return
      call send_loopback(cconn%fd, 99_int64, 0_int64, e)
      call rpc_pump_once(sconn, e)
      call check_(error, .not. rpc_conn_alive(sconn), &
                  'rpc: hosted senderLoopback aborts')
      call recv_within(cconn%fd, reply, error, 'rpc: hosted senderLoopback abort arrives')
      if (allocated(error)) return
      rmsg = message_read_root(reply, e)
      call check_(error, message_which(rmsg) == MESSAGE_ABORT_TAG, &
                  'rpc: hosted senderLoopback is Abort')
      ex = message_abort_get(rmsg, e)
      call exception_reason_get(ex, reason, e)
      call check_(error, index(reason, 'does not point back') > 0, &
                  'rpc: hosted senderLoopback reason')
      call capnp_message_free(reply)
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)

      call px_socketpair(fa, fb, e)
      boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, boot)
      boot => null()
      call rpc_conn_init(cconn, fa)
      call send_loopback(cconn%fd, 100_int64, 3_int64, e)
      call rpc_pump_once(sconn, e)
      call check_(error, .not. rpc_conn_alive(sconn), &
                  'rpc: unknown senderLoopback aborts')
      call recv_within(cconn%fd, reply, error, 'rpc: unknown senderLoopback abort arrives')
      if (allocated(error)) return
      rmsg = message_read_root(reply, e)
      ex = message_abort_get(rmsg, e)
      call exception_reason_get(ex, reason, e)
      call check_(error, index(reason, 'not a current export ID') > 0, &
                  'rpc: unknown senderLoopback reason')
      call capnp_message_free(reply)
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_disembargo_echo

   !> A promisedAnswer that resolves to a local export does not point
   !> back at the sender, so senderLoopback aborts. An unknown question
   !> id names a broken pipeline, and the abort carries its reason.
   subroutine t_disembargo_promised_answer(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: boot
      type(rpc_cap_t) :: cap
      type(capnp_message_t), target :: m, reply
      type(message_t) :: msg, rmsg
      type(disembargo_t) :: d, rd
      type(message_target_t) :: tgt, rtgt
      type(promised_answer_t) :: pa
      type(exception_t) :: ex
      character(len=:), allocatable :: reason
      integer :: fa, fb, e
      integer(int64) :: qboot
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call px_socketpair(fa, fb, e)
      boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, boot)
      boot => null()
      call rpc_conn_init(cconn, fa)
      call rpc_bootstrap_send(cconn, cap, e)
      qboot = cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      d = message_disembargo_init(msg, e)
      call disembargo_context_sender_loopback_set(d, 77_int64, e)
      tgt = disembargo_target_init(d, e)
      pa = message_target_promised_answer_init(tgt, e)
      call promised_answer_question_id_set(pa, qboot, e)
      call rpc_send_message(cconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(sconn, e)
      call check_(error, .not. rpc_conn_alive(sconn), &
                  'rpc: resolved promisedAnswer aborts')
      call recv_within(cconn%fd, reply, error, 'rpc: resolved promisedAnswer abort arrives')
      if (allocated(error)) return
      rmsg = message_read_root(reply, e)
      call check_(error, message_which(rmsg) == MESSAGE_ABORT_TAG, &
                  'rpc: resolved promisedAnswer is Abort')
      ex = message_abort_get(rmsg, e)
      call exception_reason_get(ex, reason, e)
      call check_(error, index(reason, 'does not point back') > 0, &
                  'rpc: resolved promisedAnswer reason')
      call capnp_message_free(reply)
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
      call px_socketpair(fa, fb, e)
      boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, boot)
      boot => null()
      call rpc_conn_init(cconn, fa)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      d = message_disembargo_init(msg, e)
      call disembargo_context_sender_loopback_set(d, 78_int64, e)
      tgt = disembargo_target_init(d, e)
      pa = message_target_promised_answer_init(tgt, e)
      call promised_answer_question_id_set(pa, 42_int64, e)
      call rpc_send_message(cconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(sconn, e)
      call recv_within(cconn%fd, reply, error, 'rpc: unknown promisedAnswer abort arrives')
      if (allocated(error)) return
      rmsg = message_read_root(reply, e)
      call check_(error, message_which(rmsg) == MESSAGE_ABORT_TAG, &
                  'rpc: unknown promisedAnswer aborts')
      ex = message_abort_get(rmsg, e)
      call exception_reason_get(ex, reason, e)
      call check_(error, index(reason, 'returned no capabilities or was already closed') > 0, &
                  'rpc: unknown promisedAnswer reason, got '//reason)
      call capnp_message_free(reply)
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_disembargo_promised_answer

   !> A receiverLoopback whose embargo id this connection did not issue
   !> aborts the connection.
   subroutine t_disembargo_receiver_loopback_absorbed(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: boot
      type(capnp_message_t), target :: m, reply
      type(message_t) :: msg, rmsg
      type(disembargo_t) :: d
      type(message_target_t) :: tgt
      type(exception_t) :: ex
      character(len=:), allocatable :: reason
      integer :: fa, fb, e
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call px_socketpair(fa, fb, e)
      boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, boot)
      boot => null()
      call rpc_conn_init(cconn, fa)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      d = message_disembargo_init(msg, e)
      call disembargo_context_receiver_loopback_set(d, 1_int64, e)
      tgt = disembargo_target_init(d, e)
      call message_target_imported_cap_set(tgt, 0_int64, e)
      call rpc_send_message(cconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(sconn, e)
      call rpc_recv_message(cconn%fd, reply, e)
      rmsg = message_read_root(reply, e)
      call check_(error, message_which(rmsg) == MESSAGE_ABORT_TAG, &
                  'rpc: receiverLoopback aborts')
      ex = message_abort_get(rmsg, e)
      call exception_reason_get(ex, reason, e)
      call check_(error, index(reason, 'receiverLoopback') > 0, &
                  'rpc: receiverLoopback reason')
      call check_(error, .not. rpc_conn_alive(sconn), &
                  'rpc: receiverLoopback kills the connection')
      call capnp_message_free(reply)
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_disembargo_receiver_loopback_absorbed

   !> senderLoopback aimed at one importedCap.
   subroutine send_loopback(fd, emb_id, import_id, e)
      integer, intent(in) :: fd
      integer(int64), intent(in) :: emb_id, import_id
      integer, intent(out) :: e
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(disembargo_t) :: d
      type(message_target_t) :: tgt
      call bind_echo_srv_t(echo)
      call capnp_message_init_builder(m, e)
      if (e /= CAPNP_OK) return
      msg = message_new_root(m, e)
      if (e /= CAPNP_OK) return
      d = message_disembargo_init(msg, e)
      if (e /= CAPNP_OK) return
      call disembargo_context_sender_loopback_set(d, emb_id, e)
      if (e /= CAPNP_OK) return
      tgt = disembargo_target_init(d, e)
      if (e /= CAPNP_OK) return
      call message_target_imported_cap_set(tgt, import_id, e)
      if (e /= CAPNP_OK) return
      call rpc_send_message(fd, m, e)
      call capnp_message_free(m)
   end subroutine send_loopback

   !> Poll-driven pumping: a quiet connection times out with
   !> handled=.false.; a pending message is handled within the window.
   subroutine t_pump_poll(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_cap_t) :: bootcap
      logical :: handled
      call bind_echo_srv_t(echo)
      call rpc_pump_poll(srv, 10, handled, err)
      call check_(error, err == CAPNP_OK .and. .not. handled, 'poll: quiet times out')
      call rpc_bootstrap_send(cli, bootcap, err)
      call rpc_pump_poll(srv, 1000, handled, err)
      call check_(error, err == CAPNP_OK .and. handled, 'poll: pending message handled')
      call rpc_wait(cli, bootcap%id, err)
      call check_(error, err == CAPNP_OK, 'poll: answer arrived')
      call rpc_finish_send(cli, bootcap%id, .true., err)
      call rpc_pump_once(srv, err)
   end subroutine t_pump_poll

   !> Send bytes and close the write side, so a reader that wrongly asks
   !> for more sees EOF (CAPNP_ERR_IO) and fails its check instead of
   !> blocking the suite.
   subroutine send_closed(fd, bytes, e)
      integer, intent(in) :: fd
      integer(int8), intent(in) :: bytes(:)
      integer, intent(out) :: e
      call bind_echo_srv_t(echo)
      call px_send_all(fd, bytes, e)
      call px_shutdown_wr(fd)
   end subroutine send_closed

   !> Cap'n Proto C++ AsyncMessageReader accepts firstWord[0] == 510
   !> (511 segments).
   subroutine t_framing_511_accepted(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: src, dst
      type(capnp_ptr_t) :: s
      integer(int8), allocatable :: single(:), frame(:)
      integer(int64) :: header_bytes, seg0_bytes, seg0_words, extra_bytes
      integer :: fa, fb, e, i
      call bind_echo_srv_t(echo)
      call capnp_message_init_builder(src, e)
      call check_(error, e == CAPNP_OK, 'framing 511: init builder')
      s = capnp_new_struct(src, 1, 0, e)
      call capnp_set_i64(s, 0_int64, 424242_int64, e)
      call capnp_set_root(src, s, e)
      call capnp_serialize_bytes(src, single, e)
      call check_(error, e == CAPNP_OK, 'framing 511: serialize base')
      if (allocated(error)) then
         call capnp_message_free(src)
         return
      end if

      header_bytes = 2048_int64
      seg0_bytes = size(single, kind=int64) - 8_int64
      seg0_words = seg0_bytes/CAPNP_WORD_BYTES
      extra_bytes = 510_int64*CAPNP_WORD_BYTES
      allocate (frame(0:header_bytes + seg0_bytes + extra_bytes - 1_int64))
      frame = 0_int8
      call cp_put_i32(frame, 0_int64, 510_int32)
      call cp_put_i32(frame, 4_int64, int(seg0_words, int32))
      do i = 2, 511
         call cp_put_i32(frame, int(i, int64)*4_int64, 1_int32)
      end do
      frame(header_bytes:header_bytes + seg0_bytes - 1_int64) = &
         single(8:8 + seg0_bytes - 1_int64)

      call px_socketpair(fa, fb, e)
      call check_(error, e == CAPNP_OK, 'framing 511: socketpair')
      if (.not. allocated(error)) then
         call send_closed(fa, frame, e)
         call check_(error, e == CAPNP_OK, 'framing 511: send frame')
         call rpc_recv_message(fb, dst, e)
         call check_(error, e == CAPNP_OK, 'framing 511: recv accepted')
         call check_(error, dst%nsegs == 511, 'framing 511: segment count')
         if (.not. allocated(error)) then
            s = capnp_root(dst, e)
            call check_(error, e == CAPNP_OK, 'framing 511: read root')
            call check_(error, capnp_get_i64(s, 0_int64) == 424242_int64, &
                        'framing 511: payload intact')
         end if
      end if
      call capnp_message_free(src)
      call capnp_message_free(dst)
      call px_close(fa)
      call px_close(fb)
   end subroutine t_framing_511_accepted

   !> Segment-count framing, as C++ reads it. TwoPartyVatNetwork uses
   !> BufferedMessageStream, which has no segment-count limit: 512 and
   !> 4097 segments are served, and only the cases below are refused.
   !> A stream cut inside the header is a short frame, a count that
   !> overflows is refused at once, and a header over the traversal limit
   !> is refused before it is read.
   subroutine t_framing_512_rejected(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: src, dst
      type(capnp_ptr_t) :: s
      integer(int8) :: head(0:7)
      integer(int8), allocatable :: single(:), frame(:)
      character(len=:), allocatable :: why
      integer(int64) :: header_bytes, seg0_bytes
      integer :: fa, fb, e, i, k, nsegs(2)

      call bind_echo_srv_t(echo)
      call capnp_message_init_builder(src, e)
      s = capnp_new_struct(src, 1, 0, e)
      call capnp_set_i64(s, 0_int64, 515151_int64, e)
      call capnp_set_root(src, s, e)
      call capnp_serialize_bytes(src, single, e)
      call check_(error, e == CAPNP_OK, 'framing 512: serialize base')
      if (allocated(error)) then
         call capnp_message_free(src)
         return
      end if
      seg0_bytes = size(single, kind=int64) - 8_int64
      nsegs = [512, 4097]
      do k = 1, 2
         header_bytes = ((1_int64 + nsegs(k))*4_int64 + 7_int64)/8_int64*8_int64
         allocate (frame(0:header_bytes + seg0_bytes - 1_int64))
         frame = 0_int8
         call cp_put_i32(frame, 0_int64, int(nsegs(k) - 1, int32))
         call cp_put_i32(frame, 4_int64, int(seg0_bytes/CAPNP_WORD_BYTES, int32))
         frame(header_bytes:header_bytes + seg0_bytes - 1_int64) = &
            single(8:8 + seg0_bytes - 1_int64)
         call px_socketpair(fa, fb, e)
         call check_(error, e == CAPNP_OK, 'framing 512: socketpair')
         if (.not. allocated(error)) then
            call send_closed(fa, frame, e)
            call rpc_recv_message(fb, dst, e, detail=why)
            call check_(error, e == CAPNP_OK, 'framing 512: valid frame accepted')
            call check_(error, dst%nsegs == nsegs(k), 'framing 512: segment count')
            if (.not. allocated(error)) then
               s = capnp_root(dst, e)
               call check_(error, e == CAPNP_OK .and. capnp_get_i64(s, 0_int64) == 515151_int64, &
                           'framing 512: payload intact')
            end if
         end if
         call capnp_message_free(dst)
         call px_close(fa)
         call px_close(fb)
         deallocate (frame)
         if (allocated(error)) exit
      end do
      call capnp_message_free(src)
      if (allocated(error)) return

      ! The whole header of 512 segments and nothing after it.
      allocate (frame(0:2055))
      frame = 0_int8
      call cp_put_i32(frame, 0_int64, 511_int32)
      call cp_put_i32(frame, 4_int64, 1_int32)
      call px_socketpair(fa, fb, e)
      call check_(error, e == CAPNP_OK, 'framing 512 header: socketpair')
      if (.not. allocated(error)) then
         call send_closed(fa, frame, e)
         call rpc_recv_message(fb, dst, e, detail=why)
         call check_(error, e == CAPNP_ERR_IO, 'framing 512 header: short frame')
         call check_(error, why == 'stream disconnected prematurely', &
                     'framing 512 header: reason')
      end if
      call capnp_message_free(dst)
      call px_close(fa)
      call px_close(fb)
      if (allocated(error)) return

      do i = 1, 3
         call px_socketpair(fa, fb, e)
         call check_(error, e == CAPNP_OK, 'framing 512 cut: socketpair')
         if (allocated(error)) exit
         head = 0_int8
         select case (i)
         case (1)
            call cp_put_i32(head, 0_int64, 511_int32)
            call cp_put_i32(head, 4_int64, 1_int32)
         case (2)
            call cp_put_i32(head, 0_int64, 99999_int32)
            call cp_put_i32(head, 4_int64, 0_int32)
         case default
            call cp_put_i32(head, 0_int64, -1_int32)
            call cp_put_i32(head, 4_int64, 0_int32)
         end select
         call send_closed(fa, head, e)
         call rpc_recv_message(fb, dst, e, detail=why)
         select case (i)
         case (1, 2)
            call check_(error, e == CAPNP_ERR_IO, 'framing 512 cut: short frame')
            call check_(error, why == 'stream disconnected prematurely', &
                        'framing 512 cut: reason')
         case default
            call check_(error, e == CAPNP_ERR_FRAMING, 'framing u32max: rejected')
            call check_(error, why == 'Message segment count too large, caused overflow.', &
                        'framing u32max: reason')
         end select
         call check_(error, dst%nsegs == 0, 'framing cut: message empty')
         call capnp_message_free(dst)
         call px_close(fa)
         call px_close(fb)
         if (allocated(error)) return
      end do

      ! A header past the traversal limit is refused before it is read.
      call px_socketpair(fa, fb, e)
      call check_(error, e == CAPNP_OK, 'framing huge: socketpair')
      if (.not. allocated(error)) then
         head = 0_int8
         call cp_put_i32(head, 0_int64, 2147483647_int32)
         call send_closed(fa, head, e)
         call rpc_recv_message(fb, dst, e, detail=why)
         call check_(error, e == CAPNP_ERR_TRAVERSAL, 'framing huge: rejected')
         call check_(error, why == 'incoming RPC message exceeds size limit', &
                     'framing huge: reason')
      end if
      call capnp_message_free(dst)
      call px_close(fa)
      call px_close(fb)
   end subroutine t_framing_512_rejected

   !> Cap'n Proto C++ AsyncMessageReader rejects totalWords above
   !> traversalLimitInWords before allocating or reading the body.
   subroutine t_framing_oversized_rejected(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: src, dst
      type(capnp_ptr_t) :: s
      integer(int8) :: head(0:7), hdr2(0:15)
      integer(int8), allocatable :: wire(:)
      integer :: fa, fb, e

      ! Single segment one word past the 64 MiB default traversal limit.
      call bind_echo_srv_t(echo)
      call px_socketpair(fa, fb, e)
      call check_(error, e == CAPNP_OK, 'oversized default+1: socketpair')
      if (.not. allocated(error)) then
         head = 0_int8
         call cp_put_i32(head, 0_int64, 0_int32)
         call cp_put_i32(head, 4_int64, int(CAPNP_DEFAULT_TRAVERSAL_WORDS + 1_int64, int32))
         call send_closed(fa, head, e)
         call rpc_recv_message(fb, dst, e)
         call check_(error, e == CAPNP_ERR_TRAVERSAL, 'oversized default+1: rejected')
         call check_(error, dst%nsegs == 0, 'oversized default+1: message empty')
      end if
      call capnp_message_free(dst)
      call px_close(fa)
      call px_close(fb)
      if (allocated(error)) return

      ! Single segment claiming 2^32 - 1 words (32 GiB): must fail before allocation.
      call px_socketpair(fa, fb, e)
      call check_(error, e == CAPNP_OK, 'oversized u32max: socketpair')
      if (.not. allocated(error)) then
         head = 0_int8
         call cp_put_i32(head, 0_int64, 0_int32)
         call cp_put_i32(head, 4_int64, -1_int32)
         call send_closed(fa, head, e)
         call rpc_recv_message(fb, dst, e)
         call check_(error, e == CAPNP_ERR_TRAVERSAL, 'oversized u32max: rejected')
         call check_(error, dst%nsegs == 0, 'oversized u32max: message empty')
      end if
      call capnp_message_free(dst)
      call px_close(fa)
      call px_close(fb)
      if (allocated(error)) return

      ! Two segments each under the limit whose sum exceeds it.
      call px_socketpair(fa, fb, e)
      call check_(error, e == CAPNP_OK, 'oversized sum: socketpair')
      if (.not. allocated(error)) then
         hdr2 = 0_int8
         call cp_put_i32(hdr2, 0_int64, 1_int32)
         call cp_put_i32(hdr2, 4_int64, 4194305_int32)
         call cp_put_i32(hdr2, 8_int64, 4194305_int32)
         call send_closed(fa, hdr2, e)
         call rpc_recv_message(fb, dst, e)
         call check_(error, e == CAPNP_ERR_TRAVERSAL, 'oversized sum: rejected')
         call check_(error, dst%nsegs == 0, 'oversized sum: message empty')
      end if
      call capnp_message_free(dst)
      call px_close(fa)
      call px_close(fb)
      if (allocated(error)) return

      ! Exact boundary: the frame check is totalWords <= limit, so a 3-word
      ! body is rejected at limit 2 and framed at limit 3. Reading the root
      ! then charges the root word twice plus the 2-word struct, so limit 3
      ! fails there and limit 4 reads.
      call capnp_message_init_builder(src, e)
      s = capnp_new_struct(src, 2, 0, e)
      call capnp_set_i64(s, 0_int64, 11_int64, e)
      call capnp_set_i64(s, 8_int64, 22_int64, e)
      call capnp_set_root(src, s, e)
      call capnp_serialize_bytes(src, wire, e)
      call check_(error, e == CAPNP_OK .and. size(wire, kind=int64) == 32_int64, &
                  'oversized boundary: 3-word message serialized')
      if (.not. allocated(error)) then
         call px_socketpair(fa, fb, e)
         call send_closed(fa, wire(0:7), e)
         call rpc_recv_message(fb, dst, e, traversal_words=2_int64)
         call check_(error, e == CAPNP_ERR_TRAVERSAL, 'oversized boundary: limit 2 rejects 3 words')
         call px_close(fa)
         call px_close(fb)

         call px_socketpair(fa, fb, e)
         call send_closed(fa, wire, e)
         call rpc_recv_message(fb, dst, e, traversal_words=3_int64)
         call check_(error, e == CAPNP_OK, 'oversized boundary: limit 3 frames 3 words')
         if (.not. allocated(error)) then
            s = capnp_root(dst, e)
            call check_(error, e == CAPNP_ERR_TRAVERSAL, &
                        'oversized boundary: limit 3 fails at root read')
         end if
         call px_close(fa)
         call px_close(fb)

         call px_socketpair(fa, fb, e)
         call send_closed(fa, wire, e)
         call rpc_recv_message(fb, dst, e, traversal_words=4_int64)
         call check_(error, e == CAPNP_OK, 'oversized boundary: limit 4 frames 3 words')
         if (.not. allocated(error)) then
            s = capnp_root(dst, e)
            call check_(error, e == CAPNP_OK .and. capnp_get_i64(s, 8_int64) == 22_int64, &
                        'oversized boundary: limit 4 payload intact')
         end if
         call px_close(fa)
         call px_close(fb)
      end if
      call capnp_message_free(src)
      call capnp_message_free(dst)
   end subroutine t_framing_oversized_rejected

   !> C++ exposes the traversal budget as uint64_t; reject an invalid
   !> signed Fortran value at this API boundary rather than treating it as
   !> a limit that rejects every valid frame.
   subroutine t_framing_negative_traversal_rejected(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t) :: dst
      integer(int8) :: head(0:7), unread(0:7)
      integer :: fa, fb, e

      call bind_echo_srv_t(echo)
      call px_socketpair(fa, fb, e)
      call check_(error, e == CAPNP_OK, 'negative traversal: socketpair')
      if (.not. allocated(error)) then
         head = 0_int8
         call send_closed(fa, head, e)
         call rpc_recv_message(fb, dst, e, traversal_words=-1_int64)
         call check_(error, e == CAPNP_ERR_ARG, 'negative traversal: argument rejected')
         call check_(error, dst%nsegs == 0, 'negative traversal: message empty')
         unread = 1_int8
         call px_recv_all(fb, unread, e)
         call check_(error, e == CAPNP_OK .and. all(unread == 0_int8), &
                     'negative traversal: header left unread')
      end if
      call capnp_message_free(dst)
      call px_close(fa)
      call px_close(fb)
   end subroutine t_framing_negative_traversal_rejected

   !> Feed raw bytes to rpc_recv_message over a socketpair, closing the
   !> sender afterwards so a short frame reads as EOF.
   subroutine recv_raw(bytes, dst, e)
      integer(int8), intent(in) :: bytes(:)
      type(capnp_message_t), intent(inout) :: dst
      integer, intent(out) :: e
      integer :: fa, fb, se
      call px_socketpair(fa, fb, se)
      if (se /= CAPNP_OK) then
         e = se
         return
      end if
      if (size(bytes) > 0) call px_send_all(fa, bytes, se)
      call px_close(fa)
      call rpc_recv_message(fb, dst, e)
      call px_close(fb)
   end subroutine recv_raw

   !> AsyncMessageReader reads the odd-count padding word without looking
   !> at it, and any EOF inside the header or body is a disconnect.
   subroutine t_framing_short_and_padded(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t) :: dst
      integer(int8) :: buf(0:39)
      integer :: e

      call bind_echo_srv_t(echo)
      buf = 0_int8
      call cp_put_i32(buf, 0_int64, 1_int32)
      call cp_put_i32(buf, 4_int64, 1_int32)
      call cp_put_i32(buf, 8_int64, 1_int32)
      call cp_put_i32(buf, 12_int64, -559038737_int32)
      call recv_raw(buf, dst, e)
      call check_(error, e == CAPNP_OK, 'short/padded: nonzero pad word accepted')
      call check_(error, dst%nsegs == 2, 'short/padded: two segments read')

      call recv_raw(buf(0:0), dst, e)
      call check_(error, e == CAPNP_ERR_IO, 'short/padded: EOF in first word')
      call check_(error, dst%nsegs == 0, 'short/padded: EOF in first word leaves msg empty')

      call recv_raw(buf(0:-1), dst, e)
      call check_(error, e == CAPNP_ERR_IO, 'short/padded: EOF before any byte')

      call recv_raw(buf(0:11), dst, e)
      call check_(error, e == CAPNP_ERR_IO, 'short/padded: EOF inside the size table')
      call check_(error, dst%nsegs == 0, 'short/padded: EOF inside the size table leaves msg empty')

      call recv_raw(buf(0:23), dst, e)
      call check_(error, e == CAPNP_ERR_IO, 'short/padded: EOF inside the body')
      call check_(error, dst%nsegs == 0, 'short/padded: EOF inside the body leaves msg empty')

      buf = 0_int8
      call recv_raw(buf(0:7), dst, e)
      call check_(error, e == CAPNP_OK, 'short/padded: empty one-segment frame is framed')
      call check_(error, dst%nsegs == 1, 'short/padded: empty frame segment count')
      call capnp_message_free(dst)
   end subroutine t_framing_short_and_padded

   subroutine deny_dial(host, port, allow)
      character(len=*), intent(in) :: host
      integer, intent(in) :: port
      logical, intent(out) :: allow
      call bind_echo_srv_t(echo)
      allow = .false.
      if (port < 0 .and. len(host) < 0) allow = .true.
   end subroutine deny_dial

   subroutine allow_local_dial(host, port, allow)
      character(len=*), intent(in) :: host
      integer, intent(in) :: port
      logical, intent(out) :: allow
      call bind_echo_srv_t(echo)
      allow = host == '127.0.0.1' .and. port > 0
   end subroutine allow_local_dial

   subroutine allow_any_dial(host, port, allow)
      character(len=*), intent(in) :: host
      integer, intent(in) :: port
      logical, intent(out) :: allow
      call bind_echo_srv_t(echo)
      allow = .true.
      if (port < 0 .and. len(host) < 0) allow = .false.
   end subroutine allow_any_dial

   !> A dial hook can refuse an introduction, and a timeout returns
   !> instead of blocking. With no hook, a dial is refused.
   subroutine t_dial_guard(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: holder, introduced
      type(rpc_server_t), pointer :: boot
      integer :: fa, fb, lfd, port, acc, e
      logical :: readable
      call bind_echo_srv_t(echo)
      call px_socketpair(fa, fb, e)
      call px_tcp_listen(0, lfd, e)
      call px_tcp_bound_port(lfd, port, e)
      call check_(error, e == CAPNP_OK .and. port > 0, 'dial: listener')
      if (allocated(error)) return
      boot => null()
      call rpc_conn_init(holder, fa)
      holder%introductions(0)%used = .true.
      holder%introductions(0)%nonce = 55_int64
      holder%introductions(0)%host = '127.0.0.1'
      holder%introductions(0)%host_len = 9
      holder%introductions(0)%port = port
      holder%dial_allow => deny_dial
      call rpc_introduction_dial(holder, 55_int64, introduced, err=e)
      call check_(error, e == CAPNP_ERR_ARG, 'dial: hook refusal is an argument error')
      call px_poll_in(lfd, 100, readable, e)
      call check_(error, e == CAPNP_OK .and. .not. readable, 'dial: refused hook does not connect')

      holder%dial_allow => allow_local_dial
      call rpc_introduction_dial(holder, 55_int64, introduced, err=e)
      call check_(error, e == CAPNP_OK, 'dial: allowed local connect')
      call px_poll_in(lfd, 500, readable, e)
      call check_(error, readable, 'dial: listener sees the allowed connect')
      call px_tcp_accept(lfd, acc, e)
      call px_close(acc)
      call rpc_conn_close(introduced)

      holder%introductions(0)%host = '127.0.0.1'
      holder%introductions(0)%port = port
      holder%dial_allow => null()
      call rpc_introduction_dial(holder, 55_int64, introduced, err=e)
      call check_(error, e == CAPNP_ERR_ARG, 'dial: no hook is a refusal')
      call px_poll_in(lfd, 100, readable, e)
      call check_(error, e == CAPNP_OK .and. .not. readable, &
                  'dial: no hook does not connect')

      holder%introductions(0)%host = '192.0.2.1'
      holder%introductions(0)%port = 81
      holder%dial_allow => allow_any_dial
      holder%dial_timeout_ms = 300
      call rpc_introduction_dial(holder, 55_int64, introduced, err=e)
      call check_(error, e /= CAPNP_OK, 'dial: timeout or refusal returns')
      call rpc_conn_close(holder)
      call px_close(fb)
      call px_close(lfd)
   end subroutine t_dial_guard

   !> Finish of one Join part exceptions every other part already in the
   !> set, including one that arrived after the finished part.
   subroutine t_join_finish_one_part(error)
      type(error_type), allocatable, intent(inout) :: error
      integer :: a, b, n, i
      logical :: held
      call bind_echo_srv_t(echo)
      call two_live_exports(a, b, n)
      call check_(error, n >= 1, 'join finish: server has a live export')
      if (allocated(error)) return
      call send_join_part(cli%fd, 910_int64, a, 44_int64, 3, 0, err)
      call rpc_pump_once(srv, err)
      call send_join_part(cli%fd, 911_int64, a, 44_int64, 3, 1, err)
      call rpc_pump_once(srv, err)
      call drain_frames(cli%fd, 2, err)
      call send_finish(910_int64, err)
      call rpc_pump_once(srv, err)
      held = .false.
      do i = 0, 7
         if (srv%joins(i)%used .and. srv%joins(i)%join_id == 44_int64) held = .true.
      end do
      call check_(error, err == CAPNP_OK .and. .not. held .and. rpc_conn_alive(srv), &
                  'join finish: echoes leave no join slot')
   end subroutine t_join_finish_one_part

   !> A failed rpc_call_send returns the question and every export ref
   !> the unsent cap table was holding.
   subroutine t_call_send_failure_releases(error)
      type(error_type), allocatable, intent(inout) :: error
      type(fail_stream_t), target :: broken
      type(rpc_conn_t), target :: cconn
      type(rpc_server_t), pointer :: noboot
      type(rpc_cap_t) :: cap
      type(capnp_message_t), target :: m
      type(payload_t) :: params
      type(capnp_ptr_t) :: ctab
      type(cap_descriptor_t) :: cd
      integer(int64) :: qid
      integer :: e
      call bind_echo_srv_t(echo)
      call bind_fail_stream_t(broken)
      noboot => null()
      broken%accept_sends = 0
      call rpc_conn_init_stream(cconn, broken%rpc_byte_stream_t)
      cconn%exports(0)%used = .true.
      cconn%exports(0)%refcount = 1
      cconn%exports(1)%used = .true.
      cconn%exports(1)%refcount = 1
      cconn%exports(2)%used = .true.
      cconn%exports(2)%refcount = 1
      cap%kind = RPC_CAP_IMPORT
      cap%id = 0_int64
      call rpc_call_begin(cconn, cap, 1_int64, 0, m, params, qid, e)
      call check_(error, e == CAPNP_OK .and. qid >= 0_int64, &
                  'call send: question reserved')
      if (allocated(error)) return
      ctab = payload_cap_table_init(params, 3_int64, e)
      cd%p = capnp_list_get_struct(ctab, 0, e)
      call cap_descriptor_sender_hosted_set(cd, 0_int64, e)
      cd%p = capnp_list_get_struct(ctab, 1, e)
      call cap_descriptor_sender_promise_set(cd, 1_int64, e)
      cd%p = capnp_list_get_struct(ctab, 2, e)
      call rpc_write_third_party_cap(cd, '127.0.0.1', 9, 1_int64, 2_int64, e)
      call rpc_call_send(cconn, m, e)
      call check_(error, e /= CAPNP_OK, 'call send: transport failure is reported')
      call check_(error, .not. cconn%questions(int(qid))%used, &
                  'call send: question is released')
      call check_(error, .not. cconn%exports(0)%used .and. &
                  .not. cconn%exports(1)%used .and. .not. cconn%exports(2)%used, &
                  'call send: hosted, promise and vine refs are dropped')
      call rpc_conn_close(cconn)
   end subroutine t_call_send_failure_releases

   !> A frame whose root pointer does not resolve is freed, and the
   !> connection ends with a failed Abort as from C++ 1.6.1, whose
   !> getAs<rpc::Message>() throws into disconnect().
   subroutine t_malformed_root_is_freed(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: boot
      type(capnp_message_t), target :: reply
      type(message_t) :: msg
      type(exception_t) :: ex
      character(len=:), allocatable :: reason
      character(len=*), parameter :: oob = 'expected boundsCheck(segment, ptr, ' // &
                                           'ref->structRef.wordSize()); Message contained out-of-bounds struct pointer.'
      integer(int8) :: frame(0:15)
      integer :: fa, fb, e
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      frame = 0_int8
      frame(4) = 1_int8
      frame(8) = int(z'90', int8)
      frame(9) = 1_int8
      frame(12) = 1_int8
      call px_socketpair(fa, fb, e)
      boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, boot)
      boot => null()
      call rpc_conn_init(cconn, fa)
      call px_send_all(fa, frame, e)
      call rpc_pump_once(sconn, e)
      call check_(error, e /= CAPNP_OK .and. sconn%dead .and. &
                  index(rpc_conn_reason(sconn), oob) == 1, &
                  'malformed: bad root is an error and the connection aborts')
      if (allocated(error)) return
      call rpc_recv_message(fa, reply, e)
      if (e == CAPNP_OK) msg = message_read_root(reply, e)
      call check_(error, e == CAPNP_OK, 'malformed: an Abort frame is sent')
      if (e == CAPNP_OK) then
         call check_(error, message_which(msg) == MESSAGE_ABORT_TAG, 'malformed: the frame is an Abort')
         if (.not. allocated(error)) then
            ex = message_abort_get(msg, e)
            call exception_reason_get(ex, reason, e)
            call check_(error, exception_type_get(ex) == EXCEPTION_TYPE_FAILED_E .and. &
                        index(reason, oob) == 1, 'malformed: Abort is failed with the reader text')
         end if
      end if
      call capnp_message_free(reply)
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_malformed_root_is_freed

   !> Unwrapping an owned membrane frees that wrapper.
   subroutine t_membrane_unwrap_frees(error)
      type(error_type), allocatable, intent(inout) :: error
      type(echo_srv_t), target :: plain
      type(stage_srv_t), target :: inner_fwd, inner_rev
      type(rpc_membrane_server_t) :: fwd, rev
      type(counting_membrane_policy_t), target :: policy
      type(rpc_membrane_policy_t), pointer :: pol
      type(rpc_server_t), pointer :: pplain, pfwd, prev
      type(rpc_call_ctx_t) :: ctx
      integer :: live, e
      logical :: inner
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(plain)
      call bind_stage_srv_t(inner_fwd)
      call bind_stage_srv_t(inner_rev)
      call bind_counting_membrane_policy_t(policy)
      pol => policy%pol
      pplain => plain%rpc
      call held_from_server(inner_fwd%staged, pplain)

      pfwd => inner_fwd%rpc
      call rpc_membrane_server_init(fwd, pfwd, pol, reverse=.false.)
      live = rpc_membrane_owned_live()
      ctx%interface_id = 1_int64
      ctx%method_id = 0
      call membrane_dispatch(fwd, ctx, e)
      call check_(error, e == CAPNP_OK .and. rpc_membrane_owned_live() == live + 1, &
                  'membrane unwrap: crossing allocates one wrapper')
      if (allocated(error)) return
      block
         type(echo_srv_t), pointer :: unwrap_echo
         type(rpc_membrane_server_t), pointer :: unwrap_mem
         if (ctx%staged(0)%s%kind == RPC_KIND_MEMBRANE) then
            call c_f_pointer(ctx%staged(0)%s%raw, unwrap_mem)
            call held_from_server(inner_rev%staged, unwrap_mem%rpc_server_t)

         else
            call c_f_pointer(ctx%staged(0)%s%raw, unwrap_echo)
            call held_from_server(inner_rev%staged, unwrap_echo%rpc)

         end if
      end block
      prev => inner_rev%rpc
      call rpc_membrane_server_init(rev, prev, pol, reverse=.true.)
      call membrane_dispatch(rev, ctx, e)
      inner = .false.
      block
         type(echo_srv_t), pointer :: unwrap_echo
         if (held_live(ctx%staged(0)%s) .and. &
             ctx%staged(0)%s%kind == RPC_KIND_SERVER) then
            call c_f_pointer(ctx%staged(0)%s%raw, unwrap_echo)
            inner = associated(unwrap_echo, plain)
         end if
      end block
      call check_(error, e == CAPNP_OK .and. inner, &
                  'membrane unwrap: reverse crossing returns the inner server')
      call check_(error, rpc_membrane_owned_live() == live, &
                  'membrane unwrap: the owned wrapper is freed')
   end subroutine t_membrane_unwrap_frees

   !> Releasing more refs than an export holds is a protocol error. The
   !> provision's own reference keeps the server alive for Accept.
   subroutine t_provide_overrelease_keeps_server(error)
      type(error_type), allocatable, intent(inout) :: error
      type(echo_srv_t), target :: plain
      type(stage_srv_t), target :: inner_fwd
      type(rpc_membrane_server_t) :: fwd
      type(counting_membrane_policy_t), target :: policy
      type(rpc_membrane_policy_t), pointer :: pol
      type(rpc_server_t), pointer :: pfwd, owned_boot
      type(rpc_call_ctx_t) :: ctx
      type(rpc_conn_t), target :: cconn, sconn
      type(rpc_cap_t) :: cap
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(release_t) :: rel
      integer(int64) :: qboot, qacc
      integer :: fa, fb, e, live, refs
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(plain)
      call bind_stage_srv_t(inner_fwd)
      call bind_counting_membrane_policy_t(policy)
      pol => policy%pol
      call held_from_server(inner_fwd%staged, plain%rpc)

      pfwd => inner_fwd%rpc
      call rpc_membrane_server_init(fwd, pfwd, pol, reverse=.false.)
      ctx%interface_id = 1_int64
      ctx%method_id = 0
      call membrane_dispatch(fwd, ctx, e)
      call check_(error, e == CAPNP_OK, 'overrelease: wrapper built')
      if (allocated(error)) return
      owned_boot => null()
      if (held_live(ctx%staged(0)%s) .and. &
          ctx%staged(0)%s%kind == RPC_KIND_MEMBRANE) then
         block
            type(rpc_membrane_server_t), pointer :: unwrap_mem
            call c_f_pointer(ctx%staged(0)%s%raw, unwrap_mem)
            owned_boot => unwrap_mem%rpc_server_t
         end block
      end if
      if (.not. associated(owned_boot)) then
         call check_(error, .false., 'overrelease: wrapper is a server')
         return
      end if
      call px_socketpair(fa, fb, e)
      call rpc_conn_init(sconn, fb, owned_boot)
      owned_boot => null()
      call rpc_conn_init(cconn, fa)
      call rpc_bootstrap_send(cconn, cap, e)
      qboot = cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call rpc_result_cap(cconn, qboot, [integer ::], cap, e)
      call check_(error, e == CAPNP_OK .and. sconn%exports(0)%used, &
                  'overrelease: bootstrap exported')
      if (allocated(error)) return
      call rpc_provide_send(cconn, cap%id, '127.0.0.1', 9, 77_int64, qboot, e)
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      live = rpc_membrane_owned_live()
      refs = sconn%exports(0)%refcount
      ! A Release of every remaining ref, including the pin, must not
      ! free the wrapper the provision still holds. Do that before the
      ! protocol error: an over-release aborts the connection.
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      rel = message_release_init(msg, e)
      call release_id_set(rel, 0_int64, e)
      call release_reference_count_set(rel, int(refs, int64), e)
      call rpc_send_message(cconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(sconn, e)
      call check_(error, e == CAPNP_OK, 'overrelease: releasing the pin is legal')
      call check_(error, rpc_membrane_owned_live() == live, &
                  'overrelease: the server is not freed')
      call rpc_accept_send(cconn, 77_int64, .false., qacc, e)
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qacc, e)
      call check_(error, e == CAPNP_OK, 'overrelease: Accept still resolves')
      if (allocated(error)) return
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      rel = message_release_init(msg, e)
      call release_id_set(rel, 0_int64, e)
      call release_reference_count_set(rel, int(refs, int64) + 1_int64, e)
      call rpc_send_message(cconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(sconn, e)
      call check_(error, e == CAPNP_ERR_BOUNDS, 'overrelease: too many refs is an error')
      call check_(error, .not. rpc_conn_alive(sconn), 'overrelease: the connection aborts')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_provide_overrelease_keeps_server

   !> Finish of an embargoed Provide answers the recipient connection and
   !> leaves the introducer's export alone. Closing the introducer's
   !> connection does the same.
   subroutine t_embargo_finish_answers_recipient(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_vat_t), target :: vat_store
      type(rpc_vat_t), pointer :: vat
      type(rpc_conn_t), target :: intro, prov_a, recip, prov_b
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: boot
      type(rpc_cap_t) :: cap
      integer(int64) :: qboot, pq, aq
      integer :: ia, pa, ra, pb, e, refs
      integer(int64) :: ansid
      logical :: is_exc, readable
      integer :: kind
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      vat => vat_store
      call px_socketpair(ia, pa, e)
      call px_socketpair(ra, pb, e)
      call check_(error, e == CAPNP_OK, 'embargo finish: socketpairs')
      if (allocated(error)) return
      boot => local_echo%rpc
      call rpc_conn_init(prov_a, pa, boot)
      call rpc_conn_init(prov_b, pb, boot)
      call rpc_conn_set_vat(prov_a, vat)
      call rpc_conn_set_vat(prov_b, vat)
      boot => null()
      call rpc_conn_init(intro, ia)
      call rpc_conn_init(recip, ra)
      call rpc_bootstrap_send(intro, cap, e)
      qboot = cap%id
      call rpc_pump_once(prov_a, e)
      call rpc_wait(intro, qboot, e)
      call rpc_result_cap(intro, qboot, [integer ::], cap, e)
      call check_(error, e == CAPNP_OK .and. prov_a%exports(0)%used, &
                  'embargo finish: introducer bootstrapped')
      if (allocated(error)) return
      refs = prov_a%exports(0)%refcount
      call rpc_provide_send(intro, cap%id, '127.0.0.1', 9, 88_int64, pq, e)
      call rpc_pump_once(prov_a, e)
      call rpc_wait(intro, pq, e)
      call rpc_accept_send(recip, 88_int64, .true., aq, e)
      call rpc_pump_once(prov_b, e)
      call px_poll_in(recip%fd, 50, readable, e)
      call check_(error, e == CAPNP_OK .and. .not. readable, &
                  'embargo finish: Accept waits')
      call rpc_finish_send(intro, pq, .false., e)
      call rpc_pump_once(prov_a, e)
      call px_poll_in(recip%fd, 200, readable, e)
      call check_(error, readable, 'embargo finish: recipient is answered')
      if (allocated(error)) return
      call recv_on(recip%fd, ansid, is_exc, kind, e)
      call check_(error, e == CAPNP_OK .and. ansid == aq .and. is_exc, &
                  'embargo finish: recipient gets the exception')
      call check_(error, prov_a%exports(0)%used .and. prov_a%exports(0)%refcount == refs, &
                  'embargo finish: introducer export is untouched')
      call rpc_conn_close(intro)
      call rpc_conn_close(recip)
      call rpc_conn_close(prov_a)
      call rpc_conn_close(prov_b)

      ! Closing the introducer's connection answers the recipient too.
      call px_socketpair(ia, pa, e)
      call px_socketpair(ra, pb, e)
      boot => local_echo%rpc
      call rpc_conn_init(prov_a, pa, boot)
      call rpc_conn_init(prov_b, pb, boot)
      call rpc_conn_set_vat(prov_a, vat)
      call rpc_conn_set_vat(prov_b, vat)
      boot => null()
      call rpc_conn_init(intro, ia)
      call rpc_conn_init(recip, ra)
      call rpc_bootstrap_send(intro, cap, e)
      qboot = cap%id
      call rpc_pump_once(prov_a, e)
      call rpc_wait(intro, qboot, e)
      call rpc_result_cap(intro, qboot, [integer ::], cap, e)
      refs = prov_a%exports(0)%refcount
      call rpc_provide_send(intro, cap%id, '127.0.0.1', 9, 89_int64, pq, e)
      call rpc_pump_once(prov_a, e)
      call rpc_wait(intro, pq, e)
      call rpc_accept_send(recip, 89_int64, .true., aq, e)
      call rpc_pump_once(prov_b, e)
      call rpc_conn_close(prov_a)
      call px_poll_in(recip%fd, 200, readable, e)
      call check_(error, readable, 'embargo close: recipient is answered')
      if (allocated(error)) return
      call recv_on(recip%fd, ansid, is_exc, kind, e)
      call check_(error, e == CAPNP_OK .and. ansid == aq .and. is_exc, &
                  'embargo close: recipient gets the exception')
      call rpc_conn_close(intro)
      call rpc_conn_close(recip)
      call rpc_conn_close(prov_b)
   end subroutine t_embargo_finish_answers_recipient

   !> Finish(releaseResultCaps) drops the export an Accept result published.
   subroutine t_accept_finish_releases_cap(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_vat_t), target :: vat_store
      type(rpc_vat_t), pointer :: vat
      type(rpc_conn_t), target :: intro, prov_a, recip, prov_b
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: boot
      type(rpc_cap_t) :: cap
      integer(int64) :: qboot, pq, aq
      integer :: ia, pa, ra, pb, e
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      vat => vat_store
      call px_socketpair(ia, pa, e)
      call px_socketpair(ra, pb, e)
      boot => local_echo%rpc
      call rpc_conn_init(prov_a, pa, boot)
      call rpc_conn_init(prov_b, pb, boot)
      call rpc_conn_set_vat(prov_a, vat)
      call rpc_conn_set_vat(prov_b, vat)
      boot => null()
      call rpc_conn_init(intro, ia)
      call rpc_conn_init(recip, ra)
      call rpc_bootstrap_send(intro, cap, e)
      qboot = cap%id
      call rpc_pump_once(prov_a, e)
      call rpc_wait(intro, qboot, e)
      call rpc_result_cap(intro, qboot, [integer ::], cap, e)
      call check_(error, e == CAPNP_OK, 'accept finish: bootstrap')
      if (allocated(error)) return
      call rpc_provide_send(intro, cap%id, '127.0.0.1', 9, 91_int64, pq, e)
      call rpc_pump_once(prov_a, e)
      call rpc_wait(intro, pq, e)
      call rpc_accept_send(recip, 91_int64, .false., aq, e)
      call rpc_pump_once(prov_b, e)
      call rpc_wait(recip, aq, e)
      call check_(error, e == CAPNP_OK .and. prov_b%exports(0)%used, &
                  'accept finish: the claimed cap is exported')
      if (allocated(error)) return
      call rpc_finish_send(recip, aq, .false., e)
      call rpc_pump_once(prov_b, e)
      call check_(error, e == CAPNP_OK .and. .not. prov_b%exports(0)%used, &
                  'accept finish: Finish releases the result export')
      call rpc_conn_close(intro)
      call rpc_conn_close(recip)
      call rpc_conn_close(prov_a)
      call rpc_conn_close(prov_b)
   end subroutine t_accept_finish_releases_cap

   !> The same release happens when the Accept was held for an embargo
   !> and the result is sent only after that embargo lifts.
   subroutine t_accept_finish_after_embargo(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_vat_t), target :: vat_store
      type(rpc_vat_t), pointer :: vat
      type(rpc_conn_t), target :: intro, prov_a, recip, prov_b
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: boot
      type(rpc_cap_t) :: cap
      integer(int64) :: qboot, pq, aq
      integer :: ia, pa, ra, pb, e
      logical :: readable
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      vat => vat_store
      call px_socketpair(ia, pa, e)
      call px_socketpair(ra, pb, e)
      boot => local_echo%rpc
      call rpc_conn_init(prov_a, pa, boot)
      call rpc_conn_init(prov_b, pb, boot)
      call rpc_conn_set_vat(prov_a, vat)
      call rpc_conn_set_vat(prov_b, vat)
      boot => null()
      call rpc_conn_init(intro, ia)
      call rpc_conn_init(recip, ra)
      call rpc_bootstrap_send(intro, cap, e)
      qboot = cap%id
      call rpc_pump_once(prov_a, e)
      call rpc_wait(intro, qboot, e)
      call rpc_result_cap(intro, qboot, [integer ::], cap, e)
      call check_(error, e == CAPNP_OK, 'embargo accept finish: bootstrap')
      if (allocated(error)) return
      call rpc_provide_send(intro, cap%id, '127.0.0.1', 9, 92_int64, pq, e)
      call rpc_pump_once(prov_a, e)
      call rpc_wait(intro, pq, e)
      call rpc_accept_send(recip, 92_int64, .true., aq, e)
      call rpc_pump_once(prov_b, e)
      call px_poll_in(recip%fd, 50, readable, e)
      call check_(error, e == CAPNP_OK .and. .not. readable, &
                  'embargo accept finish: Accept waits')
      call check_(error, prov_b%exports(0)%used, &
                  'embargo accept finish: export is held during the embargo')
      if (allocated(error)) return
      call rpc_disembargo_provide_send(intro, pq, e)
      call rpc_pump_once(prov_a, e)
      call rpc_wait(recip, aq, e)
      call check_(error, e == CAPNP_OK, 'embargo accept finish: result arrives')
      if (allocated(error)) return
      call rpc_finish_send(recip, aq, .false., e)
      call rpc_pump_once(prov_b, e)
      call check_(error, e == CAPNP_OK .and. .not. prov_b%exports(0)%used, &
                  'embargo accept finish: Finish releases the result export')
      call rpc_conn_close(intro)
      call rpc_conn_close(recip)
      call rpc_conn_close(prov_a)
      call rpc_conn_close(prov_b)
   end subroutine t_accept_finish_after_embargo

   !> Closing the recipient of an embargoed Accept drops the provision.
   !> A later Finish of the Provide must not send on that dead connection.
   subroutine t_embargo_recipient_close(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_vat_t), target :: vat_store
      type(rpc_vat_t), pointer :: vat
      type(rpc_conn_t), target :: intro, prov_a, recip, prov_b
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: boot
      type(rpc_cap_t) :: cap
      integer(int64) :: qboot, pq, aq
      integer :: ia, pa, ra, pb, e, refs
      logical :: readable
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      vat => vat_store
      call px_socketpair(ia, pa, e)
      call px_socketpair(ra, pb, e)
      boot => local_echo%rpc
      call rpc_conn_init(prov_a, pa, boot)
      call rpc_conn_init(prov_b, pb, boot)
      call rpc_conn_set_vat(prov_a, vat)
      call rpc_conn_set_vat(prov_b, vat)
      boot => null()
      call rpc_conn_init(intro, ia)
      call rpc_conn_init(recip, ra)
      call rpc_bootstrap_send(intro, cap, e)
      qboot = cap%id
      call rpc_pump_once(prov_a, e)
      call rpc_wait(intro, qboot, e)
      call rpc_result_cap(intro, qboot, [integer ::], cap, e)
      call check_(error, e == CAPNP_OK .and. prov_a%exports(0)%used, &
                  'recipient close: bootstrap')
      if (allocated(error)) return
      refs = prov_a%exports(0)%refcount
      call rpc_provide_send(intro, cap%id, '127.0.0.1', 9, 93_int64, pq, e)
      call rpc_pump_once(prov_a, e)
      call rpc_wait(intro, pq, e)
      call rpc_accept_send(recip, 93_int64, .true., aq, e)
      call rpc_pump_once(prov_b, e)
      call px_poll_in(recip%fd, 50, readable, e)
      call check_(error, e == CAPNP_OK .and. .not. readable, &
                  'recipient close: Accept waits')
      if (allocated(error)) return
      call rpc_conn_close(prov_b)
      call check_(error, rpc_pending_provisions(prov_a) == 0, &
                  'recipient close: the provision is dropped')
      call check_(error, prov_a%exports(0)%used .and. &
                  prov_a%exports(0)%refcount == refs, &
                  'recipient close: the pin is released')
      if (allocated(error)) return
      call rpc_finish_send(intro, pq, .false., e)
      call rpc_pump_once(prov_a, e)
      call check_(error, e == CAPNP_OK, &
                  'recipient close: Finish does not send to the dead peer')
      call check_(error, prov_a%exports(0)%refcount == refs, &
                  'recipient close: Finish leaves the introducer export')
      call rpc_conn_close(intro)
      call rpc_conn_close(recip)
      call rpc_conn_close(prov_a)
   end subroutine t_embargo_recipient_close

   !> Read one Return from an arbitrary connection.
   subroutine recv_on(fd, ansid, is_exc, kind, e)
      integer, intent(in) :: fd
      integer(int64), intent(out) :: ansid
      logical, intent(out) :: is_exc
      integer, intent(out) :: kind, e
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(return_t) :: r
      call bind_echo_srv_t(echo)
      ansid = -1_int64
      is_exc = .false.
      kind = CAPNP_PK_NULL
      call rpc_recv_message(fd, m, e)
      if (e /= CAPNP_OK) return
      msg = message_read_root(m, e)
      if (e /= CAPNP_OK) then
         call capnp_message_free(m)
         return
      end if
      if (message_which(msg) /= MESSAGE_RETURN_TAG) then
         e = CAPNP_ERR_KIND
         call capnp_message_free(m)
         return
      end if
      r = message_return_get(msg, e)
      if (e /= CAPNP_OK) then
         call capnp_message_free(m)
         return
      end if
      ansid = return_answer_id_get(r)
      is_exc = return_which(r) /= RETURN_RESULTS_TAG
      call capnp_message_free(m)
   end subroutine recv_on

   subroutine send_finish_on(fd, qid, e)
      integer, intent(in) :: fd
      integer(int64), intent(in) :: qid
      integer, intent(out) :: e
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(finish_t) :: f
      call bind_echo_srv_t(echo)
      call capnp_message_init_builder(m, e)
      if (e /= CAPNP_OK) return
      msg = message_new_root(m, e)
      if (e /= CAPNP_OK) return
      f = message_finish_init(msg, e)
      if (e == CAPNP_OK) call finish_question_id_set(f, qid, e)
      if (e == CAPNP_OK) call finish_release_result_caps_set(f, .true., e)
      if (e == CAPNP_OK) call rpc_send_message(fd, m, e)
      call capnp_message_free(m)
   end subroutine send_finish_on

   subroutine send_raw_bootstrap(fd, qid, e)
      integer, intent(in) :: fd
      integer(int64), intent(in) :: qid
      integer, intent(out) :: e
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(bootstrap_t) :: b
      call bind_echo_srv_t(echo)
      call capnp_message_init_builder(m, e)
      if (e /= CAPNP_OK) return
      msg = message_new_root(m, e)
      if (e /= CAPNP_OK) return
      b = message_bootstrap_init(msg, e)
      if (e /= CAPNP_OK) return
      call bootstrap_question_id_set(b, qid, e)
      if (e /= CAPNP_OK) return
      call rpc_send_message(fd, m, e)
      call capnp_message_free(m)
   end subroutine send_raw_bootstrap

   !> A second Bootstrap with a live question id aborts and does not take
   !> another export. Finish of an id we do not know leaves the connection up.
   subroutine t_question_id_duplicate(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: boot
      type(capnp_message_t), target :: reply
      type(message_t) :: rmsg
      type(exception_t) :: ex
      character(len=:), allocatable :: reason
      integer :: fa, fb, e, refs
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call px_socketpair(fa, fb, e)
      boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, boot)
      boot => null()
      call rpc_conn_init(cconn, fa)
      call send_finish_on(cconn%fd, 7_int64, e)
      call rpc_pump_once(sconn, e)
      call check_(error, rpc_conn_alive(sconn), 'qid: unknown Finish stays up')
      call send_raw_bootstrap(cconn%fd, 0_int64, e)
      call rpc_pump_once(sconn, e)
      call rpc_recv_message(cconn%fd, reply, e)
      call capnp_message_free(reply)
      call check_(error, sconn%exports(0)%used, 'qid: first bootstrap exported')
      if (allocated(error)) return
      refs = sconn%exports(0)%refcount
      call send_raw_bootstrap(cconn%fd, 0_int64, e)
      call rpc_pump_once(sconn, e)
      call check_(error, sconn%exports(0)%refcount == refs, &
                  'qid: duplicate does not take another export')
      call check_(error, .not. rpc_conn_alive(sconn), 'qid: duplicate aborts')
      call rpc_recv_message(cconn%fd, reply, e)
      rmsg = message_read_root(reply, e)
      call check_(error, message_which(rmsg) == MESSAGE_ABORT_TAG, &
                  'qid: duplicate is Abort')
      ex = message_abort_get(rmsg, e)
      call exception_reason_get(ex, reason, e)
      call check_(error, index(reason, 'already in use') > 0, 'qid: duplicate reason')
      call capnp_message_free(reply)
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_question_id_duplicate

   !> A question id past the fixed table stays until Finish, and the
   !> capability in its Return can be called.
   subroutine t_question_id_out_of_range(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: boot
      type(rpc_cap_t) :: cap
      type(capnp_message_t), target :: reply, m
      type(message_t) :: msg
      type(return_t) :: r
      type(payload_t) :: pl, params
      type(capnp_ptr_t) :: content, ctab, s
      type(cap_descriptor_t) :: cd
      integer :: fa, fb, e
      integer(int64) :: qcall, hosted
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call px_socketpair(fa, fb, e)
      boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, boot)
      boot => null()
      call rpc_conn_init(cconn, fa)
      call send_raw_bootstrap(cconn%fd, 100_int64, e)
      call rpc_pump_once(sconn, e)
      call check_(error, e == CAPNP_OK, 'qid: id 100 is answered')
      call check_(error, sconn%exports(0)%used, 'qid: id 100 keeps the export')
      call check_(error, rpc_conn_alive(sconn), 'qid: id 100 leaves the connection up')
      if (allocated(error)) return
      call rpc_recv_message(cconn%fd, reply, e)
      msg = message_read_root(reply, e)
      r = message_return_get(msg, e)
      pl = return_results_get(r, e)
      content = payload_content_get(pl, e)
      ctab = payload_cap_table_get(pl, e)
      cd%p = capnp_list_get_struct(ctab, int(content%capidx), e)
      hosted = cap_descriptor_sender_hosted_get(cd)
      call capnp_message_free(reply)
      call check_(error, e == CAPNP_OK .and. hosted == 0_int64, &
                  'qid: id 100 returns export 0')
      if (allocated(error)) return
      cap%kind = RPC_CAP_IMPORT
      cap%id = hosted
      call rpc_call_begin(cconn, cap, ECHO_IFACE, 0, m, params, qcall, e)
      s = capnp_new_struct(m, 1, 1, e)
      call capnp_set_i64(s, 0_int64, 4_int64, e)
      call capnp_set_text(s, 0, 'x', e)
      call payload_content_set(params, s, e)
      call rpc_call_send(cconn, m, e)
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qcall, e)
      call rpc_result_content(cconn, qcall, content, e)
      call check_(error, e == CAPNP_OK .and. capnp_get_i64(content, 0_int64) == 8_int64, &
                  'qid: id 100 capability answers a call')
      call send_finish_on(cconn%fd, 100_int64, e)
      call rpc_pump_once(sconn, e)
      call check_(error, .not. sconn%exports(0)%used, &
                  'qid: Finish releases the high-id export')
      call check_(error, rpc_conn_alive(sconn), 'qid: Finish leaves the connection up')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_question_id_out_of_range

   !> A second Return for a live question aborts and leaves the first
   !> result in place.
   subroutine t_duplicate_return(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: boot
      type(rpc_cap_t) :: cap
      type(capnp_message_t), target :: m, reply
      type(message_t) :: msg, rmsg
      type(return_t) :: r
      type(exception_t) :: ex
      type(capnp_ptr_t) :: content
      character(len=:), allocatable :: reason
      integer :: fa, fb, e
      integer(int64) :: qboot
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call px_socketpair(fa, fb, e)
      boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, boot)
      boot => null()
      call rpc_conn_init(cconn, fa)
      call rpc_bootstrap_send(cconn, cap, e)
      qboot = cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call rpc_result_content(cconn, qboot, content, e)
      call check_(error, e == CAPNP_OK .and. content%kind == CAPNP_PK_CAP, &
                  'dup return: first result is the capability')
      if (allocated(error)) return
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      r = message_return_init(msg, e)
      call return_answer_id_set(r, qboot, e)
      call return_results_sent_elsewhere_set(r, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(cconn, e)
      call check_(error, .not. rpc_conn_alive(cconn), 'dup return: aborts')
      call check_(error, cconn%questions(int(qboot))%returned, &
                  'dup return: the first result stays')
      call recv_within(sconn%fd, reply, error, 'dup return: abort arrives')
      if (allocated(error)) return
      rmsg = message_read_root(reply, e)
      ex = message_abort_get(rmsg, e)
      call exception_reason_get(ex, reason, e)
      call check_(error, index(reason, 'Duplicate Return.') > 0, 'dup return: reason')
      call capnp_message_free(reply)
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_duplicate_return

   !> takeFromOtherQuestion of a normal answer aborts. Only a
   !> sendResultsTo.yourself redirect may be taken.
   subroutine t_take_from_normal_answer(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: boot
      type(rpc_cap_t) :: cap, unused
      type(capnp_message_t), target :: m, reply
      type(message_t) :: msg, rmsg
      type(payload_t) :: params
      type(return_t) :: r
      type(exception_t) :: ex
      type(capnp_ptr_t) :: s
      character(len=:), allocatable :: reason
      integer :: fa, fb, e
      integer(int64) :: qboot, qy, qsrv
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call px_socketpair(fa, fb, e)
      boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, boot)
      boot => null()
      call rpc_conn_init(cconn, fa)
      call rpc_bootstrap_send(cconn, cap, e)
      qboot = cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call rpc_result_cap(cconn, qboot, [integer ::], cap, e)
      call rpc_call_begin(cconn, cap, ECHO_IFACE, 0, m, params, qy, e)
      s = capnp_new_struct(m, 1, 1, e)
      call capnp_set_i64(s, 0_int64, 4_int64, e)
      call capnp_set_text(s, 0, 'x', e)
      call payload_content_set(params, s, e)
      call rpc_call_send(cconn, m, e)
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qy, e)
      call check_(error, e == CAPNP_OK, 'take normal: the call returned')
      if (allocated(error)) return
      call rpc_bootstrap_send(sconn, unused, e)
      qsrv = unused%id
      ! The server's bootstrap is sitting on the client socket. Drain it
      ! so the next read is the Abort this return must provoke.
      call rpc_recv_message(cconn%fd, reply, e)
      call capnp_message_free(reply)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      r = message_return_init(msg, e)
      call return_answer_id_set(r, qsrv, e)
      ! The echo answer was cap-less, so it is already gone. The bootstrap
      ! answer is still stored and was not a yourself call.
      call return_take_from_other_question_set(r, qboot, e)
      call rpc_send_message(cconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(sconn, e)
      call check_(error, .not. rpc_conn_alive(sconn), 'take normal: aborts')
      call recv_within(cconn%fd, reply, error, 'take normal: abort arrives')
      if (allocated(error)) return
      rmsg = message_read_root(reply, e)
      ex = message_abort_get(rmsg, e)
      call exception_reason_get(ex, reason, e)
      call check_(error, index(reason, 'sendResultsTo.yourself') > 0, &
                  'take normal: reason names yourself')
      call capnp_message_free(reply)
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_take_from_normal_answer

   !> Answer `q` with a senderPromise so the client records a promise import.
   subroutine inject_promise(peer_fd, client, base, promise_id, q, e)
      integer, intent(in) :: peer_fd
      type(rpc_conn_t), intent(inout) :: client
      type(rpc_cap_t), intent(in) :: base
      integer(int64), intent(in) :: promise_id
      integer(int64), intent(out) :: q
      integer, intent(out) :: e
      type(capnp_message_t), target :: m
      type(payload_t) :: params, pl
      type(message_t) :: msg
      type(return_t) :: r
      type(cap_descriptor_t) :: cd
      type(capnp_ptr_t) :: ctab
      call bind_echo_srv_t(echo)
      call rpc_call_begin(client, base, ECHO_IFACE, 0, m, params, q, e)
      if (e /= CAPNP_OK) return
      call capnp_message_free(m)
      call capnp_message_init_builder(m, e)
      if (e /= CAPNP_OK) return
      msg = message_new_root(m, e)
      r = message_return_init(msg, e)
      call return_answer_id_set(r, q, e)
      pl = return_results_init(r, e)
      call payload_content_set(pl, rpc_make_cap_ptr(m, 0), e)
      ctab = payload_cap_table_init(pl, 1_int64, e)
      cd%p = capnp_list_get_struct(ctab, 0, e)
      call cap_descriptor_sender_promise_set(cd, promise_id, e)
      if (e /= CAPNP_OK) return
      call rpc_send_message(peer_fd, m, e)
      call capnp_message_free(m)
   end subroutine inject_promise

   subroutine send_resolve_hosted(peer_fd, promise_id, hosted, e, receiver)
      integer, intent(in) :: peer_fd
      integer(int64), intent(in) :: promise_id, hosted
      integer, intent(out) :: e
      !> Resolve to receiverHosted `hosted`, an export of the receiver.
      logical, intent(in), optional :: receiver
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(resolve_t) :: rv
      type(cap_descriptor_t) :: cd
      call bind_echo_srv_t(echo)
      call capnp_message_init_builder(m, e)
      if (e /= CAPNP_OK) return
      msg = message_new_root(m, e)
      rv = message_resolve_init(msg, e)
      call resolve_promise_id_set(rv, promise_id, e)
      cd = resolve_cap_init(rv, e)
      if (present(receiver)) then
         if (receiver) then
            call cap_descriptor_receiver_hosted_set(cd, hosted, e)
         else
            call cap_descriptor_sender_hosted_set(cd, hosted, e)
         end if
      else
         call cap_descriptor_sender_hosted_set(cd, hosted, e)
      end if
      if (e /= CAPNP_OK) return
      call rpc_send_message(peer_fd, m, e)
      call capnp_message_free(m)
   end subroutine send_resolve_hosted

   !> A promise import resolved to a senderHosted cap is called as that cap.
   subroutine t_resolve_to_hosted(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: boot
      type(rpc_cap_t) :: echo_cap, pcap
      type(capnp_message_t), target :: m
      type(payload_t) :: params
      type(capnp_ptr_t) :: s, content
      integer :: fa, fb, e
      integer(int64) :: qboot, qprom, qcall
      logical :: readable
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call px_socketpair(fa, fb, e)
      boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, boot)
      boot => null()
      call rpc_conn_init(cconn, fa)
      call rpc_bootstrap_send(cconn, echo_cap, e)
      qboot = echo_cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call rpc_result_cap(cconn, qboot, [integer ::], echo_cap, e)
      call inject_promise(sconn%fd, cconn, echo_cap, 4_int64, qprom, e)
      call rpc_wait(cconn, qprom, e)
      call rpc_result_cap(cconn, qprom, [integer ::], pcap, e)
      call check_(error, e == CAPNP_OK .and. pcap%id == 4_int64, &
                  'resolve: promise import recorded')
      if (allocated(error)) return
      sconn%exports(4)%used = .true.
      sconn%exports(4)%refcount = 1
      call held_from_server(sconn%exports(4)%srv, local_echo%rpc)
      call send_resolve_hosted(sconn%fd, 4_int64, 0_int64, e)
      call rpc_pump_once(cconn, e)
      call check_(error, e == CAPNP_OK .and. rpc_conn_alive(cconn), &
                  'resolve: hosted resolve accepted')
      call px_poll_in(sconn%fd, 1000, readable, e)
      call check_(error, e == CAPNP_OK .and. readable, &
                  'resolve: promise release arrives')
      if (allocated(error)) return
      call rpc_pump_once(sconn, e)
      call check_(error, .not. sconn%exports(4)%used, &
                  'resolve: promise export is released')
      call check_(error, rpc_conn_alive(sconn), 'resolve: promise release leaves the server up')
      call rpc_call_begin(cconn, pcap, ECHO_IFACE, 0, m, params, qcall, e)
      s = capnp_new_struct(m, 1, 1, e)
      call capnp_set_i64(s, 0_int64, 4_int64, e)
      call capnp_set_text(s, 0, 'x', e)
      call payload_content_set(params, s, e)
      call rpc_call_send(cconn, m, e)
      call rpc_pump_once(sconn, e)
      call wait_for(cconn, qcall, error, 'resolve: call after resolve returns')
      if (allocated(error)) return
      call rpc_result_content(cconn, qcall, content, e)
      call check_(error, e == CAPNP_OK .and. capnp_get_i64(content, 0_int64) == 8_int64, &
                  'resolve: call uses the hosted cap')
      call rpc_release_send(cconn, pcap, e)
      call px_poll_in(sconn%fd, 1000, readable, e)
      call check_(error, e == CAPNP_OK .and. readable, &
                  'resolve: replacement release arrives')
      if (allocated(error)) return
      call rpc_pump_once(sconn, e)
      ! Release drops the wire refcount. The bootstrap answer keeps a
      ! pipeline pin until Finish, so the slot stays until then.
      call check_(error, sconn%exports(0)%refcount == 0, &
                  'resolve: dropping the client releases the replacement')
      call check_(error, rpc_conn_alive(sconn), &
                  'resolve: replacement release leaves the server up')
      call rpc_finish_send(cconn, qboot, .true., e)
      call rpc_pump_once(sconn, e)
      call check_(error, e == CAPNP_OK .and. .not. sconn%exports(0)%used, &
                  'resolve: Finish frees the replacement')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_resolve_to_hosted

   !> CapDescriptor.none in a Resolve aborts.
   subroutine t_resolve_none(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: boot
      type(rpc_cap_t) :: echo_cap, pcap
      type(capnp_message_t), target :: m, reply
      type(message_t) :: msg, rmsg
      type(resolve_t) :: rv
      type(cap_descriptor_t) :: cd
      type(exception_t) :: ex
      character(len=:), allocatable :: reason
      integer :: fa, fb, e
      integer(int64) :: qboot, qprom
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call px_socketpair(fa, fb, e)
      boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, boot)
      boot => null()
      call rpc_conn_init(cconn, fa)
      call rpc_bootstrap_send(cconn, echo_cap, e)
      qboot = echo_cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call rpc_result_cap(cconn, qboot, [integer ::], echo_cap, e)
      call inject_promise(sconn%fd, cconn, echo_cap, 4_int64, qprom, e)
      call rpc_wait(cconn, qprom, e)
      call rpc_result_cap(cconn, qprom, [integer ::], pcap, e)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      rv = message_resolve_init(msg, e)
      call resolve_promise_id_set(rv, 4_int64, e)
      cd = resolve_cap_init(rv, e)
      call cap_descriptor_none_set(cd, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(cconn, e)
      call check_(error, .not. rpc_conn_alive(cconn), 'resolve: none aborts')
      call rpc_recv_message(sconn%fd, reply, e)
      rmsg = message_read_root(reply, e)
      ex = message_abort_get(rmsg, e)
      call exception_reason_get(ex, reason, e)
      call check_(error, index(reason, 'CapDescriptor.none') > 0, 'resolve: none reason')
      call capnp_message_free(reply)
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_resolve_none

   !> Resolve for a settled senderHosted import aborts.
   subroutine t_resolve_non_promise(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: boot
      type(rpc_cap_t) :: echo_cap
      type(capnp_message_t), target :: reply
      type(message_t) :: rmsg
      type(exception_t) :: ex
      character(len=:), allocatable :: reason
      integer :: fa, fb, e
      integer(int64) :: qboot
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call px_socketpair(fa, fb, e)
      boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, boot)
      boot => null()
      call rpc_conn_init(cconn, fa)
      call rpc_bootstrap_send(cconn, echo_cap, e)
      qboot = echo_cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call send_resolve_hosted(sconn%fd, 0_int64, 1_int64, e)
      call rpc_pump_once(cconn, e)
      call check_(error, .not. rpc_conn_alive(cconn), 'resolve: non-promise aborts')
      call rpc_recv_message(sconn%fd, reply, e)
      rmsg = message_read_root(reply, e)
      ex = message_abort_get(rmsg, e)
      call exception_reason_get(ex, reason, e)
      call check_(error, index(reason, 'non-promise import') > 0, &
                  'resolve: non-promise reason')
      call capnp_message_free(reply)
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_resolve_non_promise

   !> A Resolve exception makes a later call on the promise fail.
   subroutine t_resolve_exception(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: boot
      type(rpc_cap_t) :: echo_cap, pcap
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(resolve_t) :: rv
      type(exception_t) :: ex
      type(payload_t) :: params
      integer :: fa, fb, e
      integer(int64) :: qboot, qprom, qcall
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call px_socketpair(fa, fb, e)
      boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, boot)
      boot => null()
      call rpc_conn_init(cconn, fa)
      call rpc_bootstrap_send(cconn, echo_cap, e)
      qboot = echo_cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call rpc_result_cap(cconn, qboot, [integer ::], echo_cap, e)
      call inject_promise(sconn%fd, cconn, echo_cap, 4_int64, qprom, e)
      call rpc_wait(cconn, qprom, e)
      call rpc_result_cap(cconn, qprom, [integer ::], pcap, e)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      rv = message_resolve_init(msg, e)
      call resolve_promise_id_set(rv, 4_int64, e)
      ex = resolve_exception_init(rv, e)
      call exception_type_set(ex, EXCEPTION_TYPE_FAILED_E, e)
      call exception_reason_set(ex, 'broken promise', e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(cconn, e)
      call check_(error, rpc_conn_alive(cconn), 'resolve: exception keeps the connection')
      call rpc_call_begin(cconn, pcap, ECHO_IFACE, 0, m, params, qcall, e)
      call check_(error, e == RPC_ERR_EXCEPTION, 'resolve: later call fails')
      call check_(error, index(rpc_conn_reason(cconn), 'broken promise') > 0, &
                  'resolve: exception reason kept')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_resolve_exception

   !> A call on a promise that then resolves to a local cap issues an
   !> embargo. The matching receiverLoopback is accepted. Any other id
   !> aborts. A reflected resolve with no prior call releases the
   !> promise and sends no disembargo.
   subroutine t_resolve_embargo(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: boot
      type(rpc_cap_t) :: echo_cap, quiet, called, reused
      type(capnp_message_t), target :: m, reply, drained
      type(message_t) :: msg, rmsg
      type(resolve_t) :: rv
      type(cap_descriptor_t) :: cd
      type(payload_t) :: params
      type(disembargo_t) :: d
      type(release_t) :: rel
      type(message_target_t) :: tgt
      integer :: fa, fb, e, nmsg
      integer(int64) :: qboot, qquiet, qprom, qcall, qreuse, emb
      logical :: readable
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call px_socketpair(fa, fb, e)
      boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, boot)
      boot => null()
      call rpc_conn_init(cconn, fa)
      ! receiverHosted 0 names this export; a missing id would be broken.
      cconn%exports(0)%used = .true.
      cconn%exports(0)%refcount = 1
      call held_from_server(cconn%exports(0)%srv, local_echo%rpc)
      call rpc_bootstrap_send(cconn, echo_cap, e)
      qboot = echo_cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call rpc_result_cap(cconn, qboot, [integer ::], echo_cap, e)
      call inject_promise(sconn%fd, cconn, echo_cap, 4_int64, qquiet, e)
      call rpc_wait(cconn, qquiet, e)
      call rpc_result_cap(cconn, qquiet, [integer ::], quiet, e)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      rv = message_resolve_init(msg, e)
      call resolve_promise_id_set(rv, 4_int64, e)
      cd = resolve_cap_init(rv, e)
      call cap_descriptor_receiver_hosted_set(cd, 0_int64, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(cconn, e)
      call px_poll_in(sconn%fd, 200, readable, e)
      call check_(error, e == CAPNP_OK .and. readable .and. rpc_conn_alive(cconn), &
                  'resolve: quiet resolve releases the promise')
      call recv_within(sconn%fd, reply, error, 'resolve: promise release arrives')
      if (allocated(error)) return
      rmsg = message_read_root(reply, e)
      rel = message_release_get(rmsg, e)
      call check_(error, message_which(rmsg) == MESSAGE_RELEASE_TAG .and. &
                  release_id_get(rel) == 4_int64, 'resolve: quiet release id')
      call capnp_message_free(reply)
      call px_poll_in(sconn%fd, 0, readable, e)
      call check_(error, e == CAPNP_OK .and. .not. readable, &
                  'resolve: no call means no embargo')
      if (allocated(error)) return
      ! The peer may now reuse wire id 4. The earlier application handle
      ! must keep naming its reflected local capability, while the new
      ! delivery receives a separate local import handle.
      sconn%exports(4)%used = .true.
      sconn%exports(4)%refcount = 1
      call held_from_server(sconn%exports(4)%srv, local_echo%rpc)
      call inject_promise(sconn%fd, cconn, echo_cap, 4_int64, qreuse, e)
      call rpc_wait(cconn, qreuse, e)
      call rpc_result_cap(cconn, qreuse, [integer ::], reused, e)
      call check_(error, e == CAPNP_OK .and. reused%kind == RPC_CAP_IMPORT .and. &
                  reused%id /= 4_int64, 'resolve: reused wire id gets private handle')
      if (allocated(error)) return
      call rpc_call_begin(cconn, quiet, ECHO_IFACE, 0, m, params, qcall, e)
      if (e == CAPNP_OK) call payload_content_set(params, capnp_new_struct(m, 0, 0, e), e)
      if (e == CAPNP_OK) call rpc_call_send(cconn, m, e)
      if (e == CAPNP_OK) call rpc_wait(cconn, qcall, e)
      call px_poll_in(sconn%fd, 0, readable, e)
      call check_(error, e == CAPNP_OK .and. .not. readable, &
                  'resolve: reflected capability remains local after reuse')
      if (allocated(error)) return
      ! Finish with releaseResultCaps already released the reused id, so
      ! the later release of the handle sends nothing more.
      call rpc_finish_send(cconn, qreuse, .false., e)
      if (e == CAPNP_OK) call rpc_release_send(cconn, reused, e)
      nmsg = 0
      do while (e == CAPNP_OK)
         call px_poll_in(sconn%fd, 0, readable, e)
         if (e /= CAPNP_OK .or. .not. readable) exit
         call rpc_recv_message(sconn%fd, drained, e)
         call capnp_message_free(drained)
         nmsg = nmsg + 1
      end do
      call check_(error, e == CAPNP_OK .and. nmsg == 1, &
                  'resolve: reused id is released once')
      if (allocated(error)) return
      call inject_promise(sconn%fd, cconn, echo_cap, 6_int64, qprom, e)
      call rpc_wait(cconn, qprom, e)
      call rpc_result_cap(cconn, qprom, [integer ::], called, e)
      call rpc_call_begin(cconn, called, ECHO_IFACE, 0, m, params, qcall, e)
      call rpc_call_send(cconn, m, e)
      sconn%exports(6)%used = .true.
      sconn%exports(6)%refcount = 1
      call held_from_server(sconn%exports(6)%srv, local_echo%rpc)
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qcall, e)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      rv = message_resolve_init(msg, e)
      call resolve_promise_id_set(rv, 6_int64, e)
      cd = resolve_cap_init(rv, e)
      call cap_descriptor_receiver_hosted_set(cd, 0_int64, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(cconn, e)
      call rpc_recv_message(sconn%fd, reply, e)
      rmsg = message_read_root(reply, e)
      call check_(error, message_which(rmsg) == MESSAGE_DISEMBARGO_TAG, &
                  'resolve: reflected resolve sends Disembargo')
      d = message_disembargo_get(rmsg, e)
      emb = disembargo_context_sender_loopback_get(d)
      tgt = disembargo_target_get(d, e)
      call check_(error, message_target_imported_cap_get(tgt) == 6_int64, &
                  'resolve: embargo targets the promise')
      call capnp_message_free(reply)
      call recv_within(sconn%fd, reply, error, &
                       'resolve: promise release follows the embargo')
      if (allocated(error)) return
      rmsg = message_read_root(reply, e)
      rel = message_release_get(rmsg, e)
      call check_(error, e == CAPNP_OK .and. &
                  message_which(rmsg) == MESSAGE_RELEASE_TAG .and. &
                  release_id_get(rel) == 6_int64, &
                  'resolve: embargoed promise is released')
      call capnp_message_free(reply)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      d = message_disembargo_init(msg, e)
      call disembargo_context_receiver_loopback_set(d, emb, e)
      tgt = disembargo_target_init(d, e)
      call message_target_imported_cap_set(tgt, 6_int64, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(cconn, e)
      call check_(error, e == CAPNP_OK .and. rpc_conn_alive(cconn), &
                  'resolve: issued receiverLoopback accepted')
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      d = message_disembargo_init(msg, e)
      call disembargo_context_receiver_loopback_set(d, emb + 1_int64, e)
      tgt = disembargo_target_init(d, e)
      call message_target_imported_cap_set(tgt, 6_int64, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(cconn, e)
      call check_(error, .not. rpc_conn_alive(cconn), 'resolve: unknown embargo aborts')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_resolve_embargo

   !> A Join part that reuses a live question id aborts. The export count
   !> stays where the first part left it.
   subroutine t_join_duplicate_qid(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: boot
      type(rpc_cap_t) :: cap
      integer :: fa, fb, e, refs
      integer(int64) :: qboot
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call px_socketpair(fa, fb, e)
      boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, boot)
      boot => null()
      call rpc_conn_init(cconn, fa)
      call rpc_bootstrap_send(cconn, cap, e)
      qboot = cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call check_(error, sconn%exports(0)%used, 'join qid: export is live')
      if (allocated(error)) return
      call send_join_part(cconn%fd, 5_int64, 0, 80_int64, 2, 0, e)
      call rpc_pump_once(sconn, e)
      refs = sconn%exports(0)%refcount
      call send_join_part(cconn%fd, 5_int64, 0, 80_int64, 2, 1, e)
      call rpc_pump_once(sconn, e)
      call check_(error, sconn%exports(0)%refcount == refs, &
                  'join qid: duplicate leaves the export refcount alone')
      call check_(error, rpc_conn_alive(sconn), &
                  'join qid: duplicate echo leaves the vat up')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_join_duplicate_qid

   !> Disembargo.provide from the recipient must not lift the embargo.
   !> The introducer's connection still can.
   subroutine t_disembargo_provide_wrong_conn(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_vat_t), target :: vat_store
      type(rpc_vat_t), pointer :: vat
      type(rpc_conn_t), target :: intro, prov_a, recip, prov_b
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: boot
      type(rpc_cap_t) :: cap
      integer(int64) :: qboot, pq, aq
      integer :: ia, pa, ra, pb, e
      logical :: readable
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      vat => vat_store
      call px_socketpair(ia, pa, e)
      call px_socketpair(ra, pb, e)
      boot => local_echo%rpc
      call rpc_conn_init(prov_a, pa, boot)
      call rpc_conn_init(prov_b, pb, boot)
      call rpc_conn_set_vat(prov_a, vat)
      call rpc_conn_set_vat(prov_b, vat)
      boot => null()
      call rpc_conn_init(intro, ia)
      call rpc_conn_init(recip, ra)
      call rpc_bootstrap_send(intro, cap, e)
      qboot = cap%id
      call rpc_pump_once(prov_a, e)
      call rpc_wait(intro, qboot, e)
      call rpc_result_cap(intro, qboot, [integer ::], cap, e)
      call check_(error, e == CAPNP_OK, 'provide embargo: bootstrap')
      if (allocated(error)) return
      call rpc_provide_send(intro, cap%id, '127.0.0.1', 9, 94_int64, pq, e)
      call rpc_pump_once(prov_a, e)
      call rpc_wait(intro, pq, e)
      call rpc_accept_send(recip, 94_int64, .true., aq, e)
      call rpc_pump_once(prov_b, e)
      call check_(error, rpc_embargoed_accepts(prov_b) == 1, &
                  'provide embargo: held')
      call rpc_disembargo_provide_send(recip, pq, e)
      call rpc_pump_once(prov_b, e)
      call px_poll_in(recip%fd, 50, readable, e)
      call check_(error, e == CAPNP_OK .and. .not. readable, &
                  'provide embargo: recipient cannot lift it')
      call check_(error, rpc_embargoed_accepts(prov_a) == 1, &
                  'provide embargo: still held')
      call rpc_disembargo_provide_send(intro, pq, e)
      call rpc_pump_once(prov_a, e)
      call px_poll_in(recip%fd, 200, readable, e)
      call check_(error, readable, 'provide embargo: introducer lifts it')
      call check_(error, rpc_embargoed_accepts(prov_a) == 0, &
                  'provide embargo: cleared')
      call rpc_conn_close(intro)
      call rpc_conn_close(recip)
      call rpc_conn_close(prov_a)
      call rpc_conn_close(prov_b)
   end subroutine t_disembargo_provide_wrong_conn

   !> sendResultsTo.thirdParty aborts, which is what C++ 1.4.0 does.
   subroutine t_third_party_tail_aborts(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: boot
      type(rpc_cap_t) :: cap
      type(capnp_message_t), target :: m, reply
      type(message_t) :: msg, rmsg
      type(call_t) :: c
      type(payload_t) :: params
      type(recipient_id_t) :: rid
      type(exception_t) :: ex
      type(capnp_ptr_t) :: s
      character(len=:), allocatable :: reason
      integer :: fa, fb, e
      integer(int64) :: qboot, qy
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call px_socketpair(fa, fb, e)
      boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, boot)
      boot => null()
      call rpc_conn_init(cconn, fa)
      call rpc_bootstrap_send(cconn, cap, e)
      qboot = cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call rpc_result_cap(cconn, qboot, [integer ::], cap, e)
      call rpc_call_begin(cconn, cap, ECHO_IFACE, 0, m, params, qy, e)
      msg = message_read_root(m, e)
      c = message_call_get(msg, e)
      rid = recipient_id_new(m, e)
      call call_send_results_to_third_party_set(c, rid%p, e)
      s = capnp_new_struct(m, 1, 1, e)
      call capnp_set_i64(s, 0_int64, 1_int64, e)
      call capnp_set_text(s, 0, 'x', e)
      call payload_content_set(params, s, e)
      call rpc_call_send(cconn, m, e)
      call rpc_pump_once(sconn, e)
      call rpc_recv_message(cconn%fd, reply, e)
      rmsg = message_read_root(reply, e)
      call check_(error, message_which(rmsg) == MESSAGE_ABORT_TAG, &
                  'tail: thirdParty aborts')
      ex = message_abort_get(rmsg, e)
      call exception_reason_get(ex, reason, e)
      call check_(error, index(reason, 'sendResultsTo') > 0, 'tail: thirdParty reason')
      call check_(error, .not. rpc_conn_alive(sconn), 'tail: thirdParty kills the connection')
      call capnp_message_free(reply)
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_third_party_tail_aborts

   !> Results held for sendResultsTo.yourself are what a later
   !> takeFromOtherQuestion Return delivers.
   subroutine t_yourself_splice(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: boot
      type(rpc_cap_t) :: cap, unused
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(call_t) :: c
      type(payload_t) :: params
      type(return_t) :: r
      type(capnp_ptr_t) :: s, content
      integer :: fa, fb, e
      integer(int64) :: qboot, qy, qsrv
      logical :: readable
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call px_socketpair(fa, fb, e)
      boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, boot)
      boot => null()
      call rpc_conn_init(cconn, fa)
      call rpc_bootstrap_send(cconn, cap, e)
      qboot = cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call rpc_result_cap(cconn, qboot, [integer ::], cap, e)
      call rpc_call_begin(cconn, cap, ECHO_IFACE, 0, m, params, qy, e)
      msg = message_read_root(m, e)
      c = message_call_get(msg, e)
      call call_send_results_to_yourself_set(c, e)
      s = capnp_new_struct(m, 1, 1, e)
      call capnp_set_i64(s, 0_int64, 4_int64, e)
      call capnp_set_text(s, 0, 'x', e)
      call payload_content_set(params, s, e)
      call rpc_call_send(cconn, m, e)
      call rpc_pump_once(sconn, e)
      call px_poll_in(cconn%fd, 50, readable, e)
      call check_(error, e == CAPNP_OK .and. .not. readable, &
                  'splice: yourself waits for takeFrom')
      if (allocated(error)) return
      call rpc_bootstrap_send(sconn, unused, e)
      qsrv = unused%id
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      r = message_return_init(msg, e)
      call return_answer_id_set(r, qsrv, e)
      call return_take_from_other_question_set(r, qy, e)
      call rpc_send_message(cconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_wait(sconn, qsrv, e)
      call rpc_result_content(sconn, qsrv, content, e)
      call check_(error, e == CAPNP_OK .and. capnp_get_i64(content, 0_int64) == 8_int64, &
                  'splice: takeFromOtherQuestion yields the held result')
      if (allocated(error)) return
      call rpc_wait(cconn, qy, e)
      msg = message_read_root(cconn%questions(int(qy))%retmsg, e)
      r = message_return_get(msg, e)
      call check_(error, return_which(r) == RETURN_RESULTS_SENT_ELSEWHERE_TAG, &
                  'splice: takeFrom sends resultsSentElsewhere')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_yourself_splice

   !> Releasing more references than an export holds aborts and leaves
   !> the count unchanged.
   subroutine t_release_live_over(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: boot
      type(rpc_cap_t) :: cap
      type(capnp_message_t), target :: m, reply
      type(message_t) :: msg, rmsg
      type(release_t) :: rel
      type(exception_t) :: ex
      character(len=:), allocatable :: reason
      integer :: fa, fb, e, refs
      integer(int64) :: qboot
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call px_socketpair(fa, fb, e)
      boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, boot)
      boot => null()
      call rpc_conn_init(cconn, fa)
      call rpc_bootstrap_send(cconn, cap, e)
      qboot = cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      refs = sconn%exports(0)%refcount
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      rel = message_release_init(msg, e)
      call release_id_set(rel, 0_int64, e)
      call release_reference_count_set(rel, int(refs, int64) + 1_int64, e)
      call rpc_send_message(cconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(sconn, e)
      call check_(error, sconn%exports(0)%used .and. sconn%exports(0)%refcount == refs, &
                  'release: over-release leaves the count')
      call check_(error, .not. rpc_conn_alive(sconn), 'release: over-release aborts')
      call rpc_recv_message(cconn%fd, reply, e)
      rmsg = message_read_root(reply, e)
      ex = message_abort_get(rmsg, e)
      call exception_reason_get(ex, reason, e)
      call check_(error, index(reason, 'below zero') > 0, 'release: over-release reason')
      call capnp_message_free(reply)
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_release_live_over

   !> Two calls on one promise stay in receipt order across a Resolve
   !> for an unknown import.
   subroutine t_call_order(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(order_srv_t), target :: order
      type(rpc_server_t), pointer :: boot
      type(rpc_cap_t) :: cap
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(resolve_t) :: rv
      type(cap_descriptor_t) :: cd
      type(payload_t) :: params
      type(capnp_ptr_t) :: s
      integer :: fa, fb, e
      integer(int64) :: qa, qb
      call bind_echo_srv_t(echo)
      call bind_order_srv_t(order)
      call px_socketpair(fa, fb, e)
      boot => order%rpc
      call rpc_conn_init(sconn, fb, boot)
      boot => null()
      call rpc_conn_init(cconn, fa)
      call rpc_bootstrap_send(cconn, cap, e)
      call rpc_call_begin(cconn, cap, ECHO_IFACE, 1, m, params, qa, e)
      s = capnp_new_struct(m, 0, 0, e)
      call payload_content_set(params, s, e)
      call rpc_call_send(cconn, m, e)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      rv = message_resolve_init(msg, e)
      call resolve_promise_id_set(rv, 1_int64, e)
      cd = resolve_cap_init(rv, e)
      call cap_descriptor_sender_hosted_set(cd, 0_int64, e)
      call rpc_send_message(cconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_call_begin(cconn, cap, ECHO_IFACE, 2, m, params, qb, e)
      s = capnp_new_struct(m, 0, 0, e)
      call payload_content_set(params, s, e)
      call rpc_call_send(cconn, m, e)
      call rpc_pump_once(sconn, e)
      call rpc_pump_once(sconn, e)
      call rpc_pump_once(sconn, e)
      call rpc_pump_once(sconn, e)
      call check_(error, order%n == 2 .and. order%seen(1) == 1 .and. order%seen(2) == 2, &
                  'order: calls stay in receipt order')
      call check_(error, rpc_conn_alive(sconn), 'order: unknown resolve leaves it up')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_call_order

   subroutine recv_within(fd, m, error, name)
      integer, intent(in) :: fd
      type(capnp_message_t), intent(inout), target :: m
      type(error_type), allocatable, intent(inout) :: error
      character(len=*), intent(in) :: name
      logical :: readable
      integer :: e
      call bind_echo_srv_t(echo)
      if (allocated(error)) return
      call px_poll_in(fd, 1000, readable, e)
      call check_(error, e == CAPNP_OK .and. readable, trim(name)//' timed out')
      if (allocated(error)) return
      call rpc_recv_message(fd, m, e)
      call check_(error, e == CAPNP_OK, name)
   end subroutine recv_within

   subroutine pump_ready(conn, error, name)
      type(rpc_conn_t), intent(inout), target :: conn
      type(error_type), allocatable, intent(inout) :: error
      character(len=*), intent(in) :: name
      logical :: readable
      integer :: e
      call bind_echo_srv_t(echo)
      if (allocated(error)) return
      call px_poll_in(conn%fd, 1000, readable, e)
      call check_(error, e == CAPNP_OK .and. readable, name)
      if (allocated(error)) return
      call rpc_pump_once(conn, e)
   end subroutine pump_ready

   subroutine wait_for(conn, qid, error, name)
      type(rpc_conn_t), intent(inout), target :: conn
      integer(int64), intent(in) :: qid
      type(error_type), allocatable, intent(inout) :: error
      character(len=*), intent(in) :: name
      integer :: i, e, q
      logical :: handled
      call bind_echo_srv_t(echo)
      if (allocated(error)) return
      if (qid < 0_int64 .or. qid >= int(size(conn%questions), int64)) then
         call check_(error, .false., name)
         return
      end if
      q = int(qid)
      do i = 1, 40
         if (conn%dead .or. conn%questions(q)%returned) exit
         call rpc_pump_poll(conn, 25, handled, e)
         if (e /= CAPNP_OK .and. e /= RPC_ERR_DEAD) exit
      end do
      call check_(error, conn%questions(q)%returned, name)
   end subroutine wait_for

   subroutine open_echo_pair(cconn, sconn, echo, e)
      type(rpc_conn_t), intent(inout), target :: cconn, sconn
      type(echo_srv_t), intent(inout), target :: echo
      integer, intent(out) :: e
      type(rpc_server_t), pointer :: boot
      integer :: fa, fb
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(echo)
      call px_socketpair(fa, fb, e)
      if (e /= CAPNP_OK) return
      boot => echo%rpc
      call rpc_conn_init(sconn, fb, boot)
      boot => null()
      call rpc_conn_init(cconn, fa)
   end subroutine open_echo_pair

   subroutine send_raw_call(fd, qid, export_id, e, npp, opp)
      integer, intent(in) :: fd
      integer(int64), intent(in) :: qid, export_id
      integer, intent(out) :: e
      !> The noPromisePipelining and onlyPromisePipeline hints.
      logical, intent(in), optional :: npp, opp
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(call_t) :: c
      type(message_target_t) :: tgt
      type(payload_t) :: params
      call bind_echo_srv_t(echo)
      call capnp_message_init_builder(m, e)
      if (e /= CAPNP_OK) return
      msg = message_new_root(m, e)
      if (e /= CAPNP_OK) return
      c = message_call_init(msg, e)
      if (e /= CAPNP_OK) return
      call call_question_id_set(c, qid, e)
      if (e /= CAPNP_OK) return
      tgt = call_target_init(c, e)
      if (e /= CAPNP_OK) return
      call message_target_imported_cap_set(tgt, export_id, e)
      if (e /= CAPNP_OK) return
      call call_interface_id_set(c, ECHO_IFACE, e)
      if (e /= CAPNP_OK) return
      call call_method_id_set(c, 0_int32, e)
      if (e /= CAPNP_OK) return
      call call_send_results_to_caller_set(c, e)
      if (e /= CAPNP_OK) return
      if (present(npp)) call call_no_promise_pipelining_set(c, npp, e)
      if (present(opp)) call call_only_promise_pipeline_set(c, opp, e)
      if (e /= CAPNP_OK) return
      params = call_params_init(c, e)
      if (e /= CAPNP_OK) return
      call payload_content_set(params, capnp_new_struct(m, 0, 0, e), e)
      if (e /= CAPNP_OK) return
      call rpc_send_message(fd, m, e)
      call capnp_message_free(m)
   end subroutine send_raw_call

   subroutine send_raw_return(fd, qid, kind, e)
      integer, intent(in) :: fd
      integer(int64), intent(in) :: qid
      character(len=*), intent(in) :: kind
      integer, intent(out) :: e
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(return_t) :: r
      type(payload_t) :: pl
      type(exception_t) :: ex
      call bind_echo_srv_t(echo)
      call capnp_message_init_builder(m, e)
      if (e /= CAPNP_OK) return
      msg = message_new_root(m, e)
      if (e /= CAPNP_OK) return
      r = message_return_init(msg, e)
      if (e /= CAPNP_OK) return
      call return_answer_id_set(r, qid, e)
      if (e /= CAPNP_OK) return
      select case (kind)
      case ('canceled')
         call return_canceled_set(r, e)
      case ('elsewhere')
         call return_results_sent_elsewhere_set(r, e)
      case ('results')
         pl = return_results_init(r, e)
         if (e == CAPNP_OK) call payload_content_set(pl, capnp_new_struct(m, 0, 0, e), e)
      case ('exception')
         ex = return_exception_init(r, e)
         if (e == CAPNP_OK) call exception_reason_set(ex, 'no', e)
      end select
      if (e /= CAPNP_OK) return
      call rpc_send_message(fd, m, e)
      call capnp_message_free(m)
   end subroutine send_raw_return

   subroutine send_take_from(fd, qid, other, e)
      integer, intent(in) :: fd
      integer(int64), intent(in) :: qid, other
      integer, intent(out) :: e
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(return_t) :: r
      call bind_echo_srv_t(echo)
      call capnp_message_init_builder(m, e)
      if (e /= CAPNP_OK) return
      msg = message_new_root(m, e)
      if (e /= CAPNP_OK) return
      r = message_return_init(msg, e)
      if (e /= CAPNP_OK) return
      call return_answer_id_set(r, qid, e)
      if (e /= CAPNP_OK) return
      call return_take_from_other_question_set(r, other, e)
      if (e /= CAPNP_OK) return
      call rpc_send_message(fd, m, e)
      call capnp_message_free(m)
   end subroutine send_take_from

   subroutine expect_abort(conn, peer_fd, fragment, error, name)
      type(rpc_conn_t), intent(inout) :: conn
      integer, intent(in) :: peer_fd
      character(len=*), intent(in) :: fragment, name
      type(error_type), allocatable, intent(inout) :: error
      type(capnp_message_t), target :: reply
      type(message_t) :: rmsg
      type(exception_t) :: ex
      character(len=:), allocatable :: reason
      integer :: e
      call bind_echo_srv_t(echo)
      if (allocated(error)) return
      call rpc_pump_once(conn, e)
      call check_(error, .not. rpc_conn_alive(conn), name)
      call recv_within(peer_fd, reply, error, name)
      if (allocated(error)) return
      rmsg = message_read_root(reply, e)
      ex = message_abort_get(rmsg, e)
      call exception_reason_get(ex, reason, e)
      call check_(error, index(reason, fragment) > 0, name)
      call capnp_message_free(reply)
   end subroutine expect_abort

   subroutine drain_one(fd, error, name)
      integer, intent(in) :: fd
      type(error_type), allocatable, intent(inout) :: error
      character(len=*), intent(in) :: name
      type(capnp_message_t), target :: m
      call bind_echo_srv_t(echo)
      if (allocated(error)) return
      call recv_within(fd, m, error, name)
      if (allocated(error)) return
      call capnp_message_free(m)
   end subroutine drain_one

   !> A Call whose importedCap is not a live export aborts.
   subroutine t_call_missing_export(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: echo
      integer :: e
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(echo)
      call open_echo_pair(cconn, sconn, echo, e)
      call send_raw_call(cconn%fd, 1_int64, 9_int64, e)
      call expect_abort(sconn, cconn%fd, 'not a current export ID', error, &
                        'call: missing export aborts')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_call_missing_export

   !> A Return for a question this vat never asked aborts.
   subroutine t_return_unknown_question(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: echo
      integer :: e
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(echo)
      call open_echo_pair(cconn, sconn, echo, e)
      call send_raw_return(sconn%fd, 3_int64, 'results', e)
      call expect_abort(cconn, sconn%fd, 'Invalid question ID in Return message.', error, &
                        'return: unknown question aborts')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_return_unknown_question

   !> Finish frees the question. A Return that arrives afterwards aborts.
   subroutine t_return_after_finish(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: echo
      type(rpc_cap_t) :: cap
      integer :: e
      integer(int64) :: q
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(echo)
      call open_echo_pair(cconn, sconn, echo, e)
      call rpc_bootstrap_send(cconn, cap, e)
      q = cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, q, e)
      call rpc_finish_send(cconn, q, .true., e)
      call rpc_pump_once(sconn, e)
      call send_raw_return(sconn%fd, q, 'results', e)
      call expect_abort(cconn, sconn%fd, 'Invalid question ID in Return message.', error, &
                        'return: after Finish aborts')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_return_after_finish

   !> Answer id 64 is outside the question table and aborts.
   subroutine t_return_answer_id_64(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: echo
      integer :: e
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(echo)
      call open_echo_pair(cconn, sconn, echo, e)
      call send_raw_return(sconn%fd, 64_int64, 'results', e)
      call expect_abort(cconn, sconn%fd, 'Invalid question ID in Return message.', error, &
                        'return: answer id 64 aborts')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_return_answer_id_64

   !> The high bit marks a pipeline-only question. That Return is ignored.
   subroutine t_return_high_bit_ignored(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: echo
      logical :: readable
      integer :: e
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(echo)
      call open_echo_pair(cconn, sconn, echo, e)
      call send_raw_return(sconn%fd, 2147483648_int64, 'results', e)
      call rpc_pump_once(cconn, e)
      call check_(error, e == CAPNP_OK .and. rpc_conn_alive(cconn), &
                  'return: high bit is ignored')
      call px_poll_in(sconn%fd, 0, readable, e)
      call check_(error, e == CAPNP_OK .and. .not. readable, &
                  'return: high bit sends nothing back')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_return_high_bit_ignored

   !> Return.canceled for a question the caller did not cancel aborts.
   subroutine t_return_falsely_canceled(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: echo
      type(rpc_cap_t) :: cap
      type(capnp_message_t), target :: m
      type(payload_t) :: params
      type(capnp_ptr_t) :: s
      integer :: e
      integer(int64) :: qboot, q
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(echo)
      call open_echo_pair(cconn, sconn, echo, e)
      call rpc_bootstrap_send(cconn, cap, e)
      qboot = cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call rpc_result_cap(cconn, qboot, [integer ::], cap, e)
      call rpc_call_begin(cconn, cap, ECHO_IFACE, 0, m, params, q, e)
      s = capnp_new_struct(m, 1, 1, e)
      call capnp_set_i64(s, 0_int64, 1_int64, e)
      call capnp_set_text(s, 0, 'x', e)
      call payload_content_set(params, s, e)
      call rpc_call_send(cconn, m, e)
      call drain_one(sconn%fd, error, 'return: canceled drains the call')
      call send_raw_return(sconn%fd, q, 'canceled', e)
      call expect_abort(cconn, sconn%fd, 'falsely claims call was canceled', error, &
                        'return: false cancel aborts')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_return_falsely_canceled

   !> A Return.canceled for a question this vat already canceled is legal.
   subroutine t_return_canceled_after_cancel(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: echo
      type(rpc_cap_t) :: cap
      type(capnp_message_t), target :: m
      type(payload_t) :: params
      type(capnp_ptr_t) :: s
      integer :: e
      integer(int64) :: qboot, q
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(echo)
      call open_echo_pair(cconn, sconn, echo, e)
      call rpc_bootstrap_send(cconn, cap, e)
      qboot = cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call rpc_result_cap(cconn, qboot, [integer ::], cap, e)
      call rpc_call_begin(cconn, cap, ECHO_IFACE, 0, m, params, q, e)
      s = capnp_new_struct(m, 1, 1, e)
      call capnp_set_i64(s, 0_int64, 1_int64, e)
      call capnp_set_text(s, 0, 'x', e)
      call payload_content_set(params, s, e)
      call rpc_call_send(cconn, m, e)
      call drain_one(sconn%fd, error, 'return: cancel drains the call')
      call rpc_request_cancellation(cconn, q, e)
      call drain_one(sconn%fd, error, 'return: cancel drains the finish')
      call send_raw_return(sconn%fd, q, 'canceled', e)
      call rpc_pump_once(cconn, e)
      call check_(error, e == CAPNP_OK .and. rpc_conn_alive(cconn), &
                  'return: canceled question accepts Return.canceled')
      call check_(error, .not. cconn%questions(int(q))%used, &
                  'return: canceled question frees the slot')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_return_canceled_after_cancel

   !> A canceled question may takeFrom an answer id that is not present.
   subroutine t_take_from_canceled_missing(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: echo
      type(rpc_cap_t) :: cap
      type(capnp_message_t), target :: m
      type(payload_t) :: params
      type(capnp_ptr_t) :: s
      integer :: e
      integer(int64) :: qboot, q
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(echo)
      call open_echo_pair(cconn, sconn, echo, e)
      call rpc_bootstrap_send(cconn, cap, e)
      qboot = cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call rpc_result_cap(cconn, qboot, [integer ::], cap, e)
      call rpc_call_begin(cconn, cap, ECHO_IFACE, 0, m, params, q, e)
      s = capnp_new_struct(m, 1, 1, e)
      call capnp_set_i64(s, 0_int64, 1_int64, e)
      call capnp_set_text(s, 0, 'x', e)
      call payload_content_set(params, s, e)
      call rpc_call_send(cconn, m, e)
      call drain_one(sconn%fd, error, 'return: missing takeFrom drains the call')
      call rpc_request_cancellation(cconn, q, e)
      call drain_one(sconn%fd, error, 'return: missing takeFrom drains the finish')
      call send_take_from(sconn%fd, q, -1_int64, e)
      call rpc_pump_once(cconn, e)
      call check_(error, e == CAPNP_OK .and. rpc_conn_alive(cconn), &
                  'return: canceled takeFrom of a missing answer stays up')
      call check_(error, .not. cconn%questions(int(q))%used, &
                  'return: canceled takeFrom frees the question')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_take_from_canceled_missing

   !> A live question aborts when takeFrom names an answer that is not present.
   subroutine t_take_from_live_missing(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: echo
      type(rpc_cap_t) :: cap
      type(capnp_message_t), target :: m
      type(payload_t) :: params
      type(capnp_ptr_t) :: s
      integer :: e
      integer(int64) :: qboot, q
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(echo)
      call open_echo_pair(cconn, sconn, echo, e)
      call rpc_bootstrap_send(cconn, cap, e)
      qboot = cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call rpc_result_cap(cconn, qboot, [integer ::], cap, e)
      call rpc_call_begin(cconn, cap, ECHO_IFACE, 0, m, params, q, e)
      s = capnp_new_struct(m, 1, 1, e)
      call capnp_set_i64(s, 0_int64, 1_int64, e)
      call capnp_set_text(s, 0, 'x', e)
      call payload_content_set(params, s, e)
      call rpc_call_send(cconn, m, e)
      call drain_one(sconn%fd, error, 'return: live takeFrom drains the call')
      call send_take_from(sconn%fd, q, -1_int64, e)
      call expect_abort(cconn, sconn%fd, 'invalid answer ID', error, &
                        'return: live takeFrom of a missing answer aborts')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_take_from_live_missing

   !> resultsSentElsewhere on a call that was not sendResultsTo.yourself aborts.
   subroutine t_return_elsewhere_not_tail(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: echo
      type(rpc_cap_t) :: cap
      type(capnp_message_t), target :: m
      type(payload_t) :: params
      type(capnp_ptr_t) :: s
      integer :: e
      integer(int64) :: qboot, q
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(echo)
      call open_echo_pair(cconn, sconn, echo, e)
      call rpc_bootstrap_send(cconn, cap, e)
      qboot = cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call rpc_result_cap(cconn, qboot, [integer ::], cap, e)
      call rpc_call_begin(cconn, cap, ECHO_IFACE, 0, m, params, q, e)
      s = capnp_new_struct(m, 1, 1, e)
      call capnp_set_i64(s, 0_int64, 1_int64, e)
      call capnp_set_text(s, 0, 'x', e)
      call payload_content_set(params, s, e)
      call rpc_call_send(cconn, m, e)
      call drain_one(sconn%fd, error, 'return: elsewhere drains the call')
      call send_raw_return(sconn%fd, q, 'elsewhere', e)
      call expect_abort(cconn, sconn%fd, 'not a tail call', error, &
                        'return: elsewhere on a normal call aborts')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_return_elsewhere_not_tail

   !> A yourself call must not be answered with results.
   subroutine t_tail_return_with_results(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: echo
      type(rpc_cap_t) :: cap
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(call_t) :: c
      type(payload_t) :: params
      type(capnp_ptr_t) :: s
      integer :: e
      integer(int64) :: qboot, q
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(echo)
      call open_echo_pair(cconn, sconn, echo, e)
      call rpc_bootstrap_send(cconn, cap, e)
      qboot = cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call rpc_result_cap(cconn, qboot, [integer ::], cap, e)
      call rpc_call_begin(cconn, cap, ECHO_IFACE, 0, m, params, q, e)
      msg = message_read_root(m, e)
      c = message_call_get(msg, e)
      call call_send_results_to_yourself_set(c, e)
      s = capnp_new_struct(m, 1, 1, e)
      call capnp_set_i64(s, 0_int64, 1_int64, e)
      call capnp_set_text(s, 0, 'x', e)
      call payload_content_set(params, s, e)
      call rpc_call_send(cconn, m, e)
      call drain_one(sconn%fd, error, 'return: tail drains the call')
      call send_raw_return(sconn%fd, q, 'results', e)
      call expect_abort(cconn, sconn%fd, 'not `results`', error, &
                        'return: results on a tail call abort')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_tail_return_with_results

   !> A yourself call must not be answered with an exception.
   subroutine t_tail_return_with_exception(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: echo
      type(rpc_cap_t) :: cap
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(call_t) :: c
      type(payload_t) :: params
      type(capnp_ptr_t) :: s
      integer :: e
      integer(int64) :: qboot, q
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(echo)
      call open_echo_pair(cconn, sconn, echo, e)
      call rpc_bootstrap_send(cconn, cap, e)
      qboot = cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call rpc_result_cap(cconn, qboot, [integer ::], cap, e)
      call rpc_call_begin(cconn, cap, ECHO_IFACE, 0, m, params, q, e)
      msg = message_read_root(m, e)
      c = message_call_get(msg, e)
      call call_send_results_to_yourself_set(c, e)
      s = capnp_new_struct(m, 1, 1, e)
      call capnp_set_i64(s, 0_int64, 1_int64, e)
      call capnp_set_text(s, 0, 'x', e)
      call payload_content_set(params, s, e)
      call rpc_call_send(cconn, m, e)
      call drain_one(sconn%fd, error, 'return: tail exception drains the call')
      call send_raw_return(sconn%fd, q, 'exception', e)
      call expect_abort(cconn, sconn%fd, 'not `exception`', error, &
                        'return: exception on a tail call aborts')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_tail_return_with_exception

   !> A second Resolve for a promise that already resolved releases the
   !> capability it carries without retargeting the original promise.
   subroutine t_resolve_second_ignored(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: echo
      type(rpc_cap_t) :: cap, pcap
      type(capnp_message_t), target :: m
      type(payload_t) :: params
      type(capnp_ptr_t) :: s, content
      logical :: readable
      integer :: e
      integer(int64) :: qboot, qprom, qcall
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(echo)
      call open_echo_pair(cconn, sconn, echo, e)
      call rpc_bootstrap_send(cconn, cap, e)
      qboot = cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call rpc_result_cap(cconn, qboot, [integer ::], cap, e)
      call inject_promise(sconn%fd, cconn, cap, 4_int64, qprom, e)
      call rpc_wait(cconn, qprom, e)
      call rpc_result_cap(cconn, qprom, [integer ::], pcap, e)
      sconn%exports(4)%used = .true.
      sconn%exports(4)%refcount = 1
      call held_from_server(sconn%exports(4)%srv, echo%rpc)
      call send_resolve_hosted(sconn%fd, 4_int64, 0_int64, e)
      call rpc_pump_once(cconn, e)
      call drain_one(sconn%fd, error, 'resolve: second drains the promise release')
      call send_resolve_hosted(sconn%fd, 4_int64, 2_int64, e)
      call rpc_pump_once(cconn, e)
      call check_(error, rpc_conn_alive(cconn), 'resolve: second resolve is ignored')
      call drain_one(sconn%fd, error, &
                     'resolve: second resolve releases incoming capability')
      call rpc_call_begin(cconn, pcap, ECHO_IFACE, 0, m, params, qcall, e)
      s = capnp_new_struct(m, 1, 1, e)
      call capnp_set_i64(s, 0_int64, 4_int64, e)
      call capnp_set_text(s, 0, 'x', e)
      call payload_content_set(params, s, e)
      call rpc_call_send(cconn, m, e)
      call rpc_pump_once(sconn, e)
      call wait_for(cconn, qcall, error, 'resolve: second still calls the first cap')
      if (allocated(error)) return
      call rpc_result_content(cconn, qcall, content, e)
      call check_(error, e == CAPNP_OK .and. capnp_get_i64(content, 0_int64) == 8_int64, &
                  'resolve: second resolve does not retarget the call')
      call check_(error, rpc_conn_alive(sconn), 'resolve: second resolve leaves the server up')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_resolve_second_ignored

   !> Unimplemented(Bootstrap) aborts. The question would otherwise never return.
   subroutine t_unimplemented_bootstrap(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: echo
      type(capnp_message_t), target :: m
      type(message_t) :: msg, inner
      type(bootstrap_t) :: b
      integer :: e
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(echo)
      call open_echo_pair(cconn, sconn, echo, e)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      inner = message_unimplemented_init(msg, e)
      b = message_bootstrap_init(inner, e)
      call bootstrap_question_id_set(b, 1_int64, e)
      call rpc_send_message(cconn%fd, m, e)
      call capnp_message_free(m)
      call expect_abort(sconn, cconn%fd, 'required RPC message type', error, &
                        'unimplemented: bootstrap aborts')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_unimplemented_bootstrap

   !> Calls made while a reflected promise is embargoed stay off the wire
   !> and run on the local export after the receiverLoopback.
   subroutine t_embargo_queues_locally(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: client_echo, server_echo
      type(rpc_server_t), pointer :: boot
      type(rpc_cap_t) :: remote, promise, localboot
      type(capnp_message_t), target :: m, reply
      type(message_t) :: msg, rmsg
      type(resolve_t) :: rv
      type(cap_descriptor_t) :: cd
      type(payload_t) :: params
      type(disembargo_t) :: d
      type(message_target_t) :: tgt
      type(capnp_ptr_t) :: s, content
      logical :: readable
      integer :: fa, fb, e
      integer(int64) :: qboot, qsrv, qprom, qprobe, qheld, qlater, emb
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(client_echo)
      call bind_echo_srv_t(server_echo)
      call px_socketpair(fa, fb, e)
      boot => server_echo%rpc
      call rpc_conn_init(sconn, fb, boot)
      boot => client_echo%rpc
      call rpc_conn_init(cconn, fa, boot)
      call rpc_bootstrap_send(cconn, remote, e)
      qboot = remote%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call rpc_result_cap(cconn, qboot, [integer ::], remote, e)
      call rpc_bootstrap_send(sconn, localboot, e)
      qsrv = localboot%id
      call rpc_pump_once(cconn, e)
      call rpc_wait(sconn, qsrv, e)
      call check_(error, cconn%exports(0)%used, 'embargo: client exported its bootstrap')
      call inject_promise(sconn%fd, cconn, remote, 4_int64, qprom, e)
      call rpc_wait(cconn, qprom, e)
      call rpc_result_cap(cconn, qprom, [integer ::], promise, e)
      call rpc_call_begin(cconn, promise, ECHO_IFACE, 0, m, params, qprobe, e)
      s = capnp_new_struct(m, 1, 1, e)
      call capnp_set_i64(s, 0_int64, 1_int64, e)
      call capnp_set_text(s, 0, 'x', e)
      call payload_content_set(params, s, e)
      call rpc_call_send(cconn, m, e)
      call drain_one(sconn%fd, error, 'embargo: probe call leaves the wire')
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      rv = message_resolve_init(msg, e)
      call resolve_promise_id_set(rv, 4_int64, e)
      cd = resolve_cap_init(rv, e)
      call cap_descriptor_receiver_hosted_set(cd, 0_int64, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(cconn, e)
      call recv_within(sconn%fd, reply, error, 'embargo: disembargo arrives')
      if (allocated(error)) return
      rmsg = message_read_root(reply, e)
      call check_(error, message_which(rmsg) == MESSAGE_DISEMBARGO_TAG, &
                  'embargo: reflected resolve sends Disembargo')
      d = message_disembargo_get(rmsg, e)
      emb = disembargo_context_sender_loopback_get(d)
      call capnp_message_free(reply)
      call recv_within(sconn%fd, reply, error, 'embargo: promise release arrives')
      if (allocated(error)) return
      rmsg = message_read_root(reply, e)
      call check_(error, message_which(rmsg) == MESSAGE_RELEASE_TAG, &
                  'embargo: promise id is released after the disembargo')
      call capnp_message_free(reply)
      call rpc_call_begin(cconn, promise, ECHO_IFACE, 0, m, params, qheld, e)
      s = capnp_new_struct(m, 1, 1, e)
      call capnp_set_i64(s, 0_int64, 4_int64, e)
      call capnp_set_text(s, 0, 'x', e)
      call payload_content_set(params, s, e)
      call rpc_call_send(cconn, m, e)
      call px_poll_in(sconn%fd, 50, readable, e)
      call check_(error, e == CAPNP_OK .and. .not. readable, &
                  'embargo: a call during the embargo is not sent')
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      d = message_disembargo_init(msg, e)
      call disembargo_context_receiver_loopback_set(d, emb, e)
      tgt = disembargo_target_init(d, e)
      call message_target_imported_cap_set(tgt, 4_int64, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(cconn, e)
      call wait_for(cconn, qheld, error, 'embargo: queued call returns locally')
      if (allocated(error)) return
      call rpc_result_content(cconn, qheld, content, e)
      call check_(error, e == CAPNP_OK .and. capnp_get_i64(content, 0_int64) == 8_int64, &
                  'embargo: queued call ran on the local cap')
      call rpc_call_begin(cconn, promise, ECHO_IFACE, 0, m, params, qlater, e)
      s = capnp_new_struct(m, 1, 1, e)
      call capnp_set_i64(s, 0_int64, 5_int64, e)
      call capnp_set_text(s, 0, 'y', e)
      call payload_content_set(params, s, e)
      call rpc_call_send(cconn, m, e)
      call px_poll_in(sconn%fd, 50, readable, e)
      call check_(error, e == CAPNP_OK .and. .not. readable, &
                  'embargo: a later call stays local')
      call wait_for(cconn, qlater, error, 'embargo: later call returns locally')
      if (allocated(error)) return
      call rpc_result_content(cconn, qlater, content, e)
      call check_(error, e == CAPNP_OK .and. capnp_get_i64(content, 0_int64) == 10_int64, &
                  'embargo: later call ran on the local cap')
      call check_(error, rpc_conn_alive(cconn) .and. rpc_conn_alive(sconn), &
                  'embargo: local delivery leaves both vats up')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_embargo_queues_locally

   !> A cap-less result carries noFinishNeeded. A result that exports a
   !> capability does not.
   subroutine t_no_finish_needed(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: boot
      type(rpc_cap_t) :: cap
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(payload_t) :: params
      type(return_t) :: r
      type(capnp_ptr_t) :: s
      integer :: fa, fb, e
      integer(int64) :: qboot, q
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call px_socketpair(fa, fb, e)
      boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, boot)
      boot => null()
      call rpc_conn_init(cconn, fa)
      call rpc_bootstrap_send(cconn, cap, e)
      qboot = cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      msg = message_read_root(cconn%questions(int(qboot))%retmsg, e)
      r = message_return_get(msg, e)
      call check_(error, .not. return_no_finish_needed_get(r), &
                  'noFinish: a capability result still needs Finish')
      if (allocated(error)) return
      call rpc_result_cap(cconn, qboot, [integer ::], cap, e)
      call rpc_call_begin(cconn, cap, ECHO_IFACE, 0, m, params, q, e)
      s = capnp_new_struct(m, 1, 1, e)
      call capnp_set_i64(s, 0_int64, 4_int64, e)
      call capnp_set_text(s, 0, 'x', e)
      call payload_content_set(params, s, e)
      call rpc_call_send(cconn, m, e)
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, q, e)
      msg = message_read_root(cconn%questions(int(q))%retmsg, e)
      r = message_return_get(msg, e)
      call check_(error, return_which(r) == RETURN_RESULTS_TAG, &
                  'noFinish: echo returned results')
      call check_(error, return_no_finish_needed_get(r), &
                  'noFinish: a cap-less result sets the flag')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_no_finish_needed

   !> Resolve to a third-party vine or to one of our own answers is
   !> accepted. Neither form aborts the connection.
   subroutine t_resolve_accepted(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: boot
      type(rpc_cap_t) :: cap, promise
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(resolve_t) :: rv
      type(cap_descriptor_t) :: cd
      type(third_party_cap_descriptor_t) :: tp
      type(promised_answer_t) :: pa
      type(payload_t) :: params
      type(capnp_ptr_t) :: s, content, ops
      integer :: fa, fb, e
      integer(int64) :: qboot, qprom, qcall
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call px_socketpair(fa, fb, e)
      boot => local_echo%rpc
      call rpc_conn_init(cconn, fa, boot)
      boot => null()
      call rpc_conn_init(sconn, fb)
      ! The client answers this bootstrap, so receiverAnswer can name it.
      call rpc_bootstrap_send(sconn, cap, e)
      qboot = cap%id
      call pump_ready(cconn, error, 'bootstrap call arrives')
      call wait_for(sconn, qboot, error, 'question returns')
      cap = rpc_cap_t()
      cap%kind = RPC_CAP_IMPORT
      cap%id = 0_int64
      call inject_promise(sconn%fd, cconn, cap, 6_int64, qprom, e)
      call wait_for(cconn, qprom, error, 'question returns')
      call rpc_result_cap(cconn, qprom, [integer ::], promise, e)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      rv = message_resolve_init(msg, e)
      call resolve_promise_id_set(rv, 6_int64, e)
      cd = resolve_cap_init(rv, e)
      tp = cap_descriptor_third_party_hosted_init(cd, e)
      call third_party_cap_descriptor_vine_id_set(tp, 9_int64, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call pump_ready(cconn, error, 'message arrives')
      call check_(error, e == CAPNP_OK .and. rpc_conn_alive(cconn), &
                  'resolve: thirdPartyHosted is accepted')
      if (allocated(error)) return
      call inject_promise(sconn%fd, cconn, cap, 7_int64, qprom, e)
      call wait_for(cconn, qprom, error, 'question returns')
      call rpc_result_cap(cconn, qprom, [integer ::], promise, e)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      rv = message_resolve_init(msg, e)
      call resolve_promise_id_set(rv, 7_int64, e)
      cd = resolve_cap_init(rv, e)
      pa = cap_descriptor_receiver_answer_init(cd, e)
      call promised_answer_question_id_set(pa, qboot, e)
      ops = promised_answer_transform_init(pa, 0_int64, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call pump_ready(cconn, error, 'message arrives')
      call check_(error, e == CAPNP_OK .and. rpc_conn_alive(cconn), &
                  'resolve: receiverAnswer is accepted')
      if (allocated(error)) return
      call rpc_call_begin(cconn, promise, ECHO_IFACE, 0, m, params, qcall, e)
      s = capnp_new_struct(m, 1, 1, e)
      call capnp_set_i64(s, 0_int64, 4_int64, e)
      call capnp_set_text(s, 0, 'x', e)
      call payload_content_set(params, s, e)
      call rpc_call_send(cconn, m, e)
      call wait_for(cconn, qcall, error, 'question returns')
      call rpc_result_content(cconn, qcall, content, e)
      call check_(error, e == CAPNP_OK .and. capnp_get_i64(content, 0_int64) == 8_int64, &
                  'resolve: receiverAnswer calls the local export')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_resolve_accepted

   !> Unknown union tags abort with the same text Cap'n Proto 1.4.0 uses.
   subroutine t_unknown_tags(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: boot
      type(rpc_cap_t) :: cap
      type(capnp_message_t), target :: m, reply
      type(message_t) :: msg, rmsg, inner
      type(call_t) :: c
      type(return_t) :: r
      type(resolve_t) :: rv
      type(payload_t) :: params, pl
      type(message_target_t) :: tgt
      type(promised_answer_t) :: pa
      type(promised_answer_op_t) :: op
      type(cap_descriptor_t) :: cd
      type(exception_t) :: ex
      type(capnp_ptr_t) :: ops, ctab, s
      character(len=:), allocatable :: reason
      integer :: fa, fb, e
      integer(int64) :: q
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call px_socketpair(fa, fb, e)
      boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, boot)
      boot => null()
      call rpc_conn_init(cconn, fa)
      call rpc_bootstrap_send(cconn, cap, e)
      call pump_ready(sconn, error, 'message arrives')
      call wait_for(cconn, cap%id, error, 'question returns')
      call rpc_result_cap(cconn, cap%id, [integer ::], cap, e)
      call rpc_call_begin(cconn, cap, ECHO_IFACE, 0, m, params, q, e)
      call capnp_message_free(m)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      r = message_return_init(msg, e)
      call return_answer_id_set(r, q, e)
      call capnp_set_u16(r%p, 6_int64, 99_int32, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call pump_ready(cconn, error, 'message arrives')
      call check_(error, .not. rpc_conn_alive(cconn), 'unknown return aborts')
      call recv_within(sconn%fd, reply, error, 'unknown return abort arrives')
      if (allocated(error)) return
      rmsg = message_read_root(reply, e)
      ex = message_abort_get(rmsg, e)
      call exception_reason_get(ex, reason, e)
      call check_(error, index(reason, "Unknown 'Return' type.") > 0, &
                  'unknown return names the type')
      call capnp_message_free(reply)
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
      if (allocated(error)) return

      call px_socketpair(fa, fb, e)
      boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, boot)
      boot => null()
      call rpc_conn_init(cconn, fa)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      c = message_call_init(msg, e)
      call call_question_id_set(c, 1_int64, e)
      call call_interface_id_set(c, ECHO_IFACE, e)
      call call_method_id_set(c, 0_int32, e)
      tgt = call_target_init(c, e)
      call capnp_set_u16(tgt%p, 4_int64, 9_int32, e)
      params = call_params_init(c, e)
      call rpc_send_message(cconn%fd, m, e)
      call capnp_message_free(m)
      call pump_ready(sconn, error, 'message arrives')
      call check_(error, .not. rpc_conn_alive(sconn), 'unknown target aborts')
      call recv_within(cconn%fd, reply, error, 'unknown target abort arrives')
      if (allocated(error)) return
      rmsg = message_read_root(reply, e)
      ex = message_abort_get(rmsg, e)
      call exception_reason_get(ex, reason, e)
      call check_(error, index(reason, 'Unknown message target type.') > 0, &
                  'unknown target names the type')
      call capnp_message_free(reply)
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)

      call px_socketpair(fa, fb, e)
      boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, boot)
      boot => null()
      call rpc_conn_init(cconn, fa)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      inner = message_unimplemented_init(msg, e)
      call capnp_set_u16(inner%p, 0_int64, int(MESSAGE_RESOLVE_TAG, int32), e)
      rv = message_resolve_init(inner, e)
      call resolve_promise_id_set(rv, 1_int64, e)
      cd = resolve_cap_init(rv, e)
      call cap_descriptor_sender_hosted_set(cd, 40_int64, e)
      call rpc_send_message(cconn%fd, m, e)
      call capnp_message_free(m)
      call pump_ready(sconn, error, 'message arrives')
      call check_(error, .not. rpc_conn_alive(sconn), 'bad unimplemented aborts')
      call recv_within(cconn%fd, reply, error, 'bad unimplemented abort arrives')
      if (allocated(error)) return
      rmsg = message_read_root(reply, e)
      ex = message_abort_get(rmsg, e)
      call exception_reason_get(ex, reason, e)
      call check_(error, index(reason, 'Tried to release invalid export ID.') > 0, &
                  'bad unimplemented names the export')
      call capnp_message_free(reply)
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)

      call px_socketpair(fa, fb, e)
      boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, boot)
      boot => null()
      call rpc_conn_init(cconn, fa)
      call rpc_bootstrap_send(cconn, cap, e)
      q = cap%id
      call pump_ready(sconn, error, 'message arrives')
      call wait_for(cconn, q, error, 'question returns')
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      c = message_call_init(msg, e)
      call call_question_id_set(c, 3_int64, e)
      call call_interface_id_set(c, ECHO_IFACE, e)
      call call_method_id_set(c, 0_int32, e)
      tgt = call_target_init(c, e)
      pa = message_target_promised_answer_init(tgt, e)
      call promised_answer_question_id_set(pa, q, e)
      ops = promised_answer_transform_init(pa, 1_int64, e)
      op%p = capnp_list_get_struct(ops, 0, e)
      call capnp_set_u16(op%p, 0_int64, 9_int32, e)
      params = call_params_init(c, e)
      call rpc_send_message(cconn%fd, m, e)
      call capnp_message_free(m)
      call pump_ready(sconn, error, 'message arrives')
      call check_(error, .not. rpc_conn_alive(sconn), 'unknown op aborts')
      call recv_within(cconn%fd, reply, error, 'unknown op abort arrives')
      if (allocated(error)) return
      rmsg = message_read_root(reply, e)
      ex = message_abort_get(rmsg, e)
      call exception_reason_get(ex, reason, e)
      call check_(error, index(reason, 'Unsupported pipeline op.') > 0, &
                  'unknown op names the op')
      call capnp_message_free(reply)
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)

      call px_socketpair(fa, fb, e)
      boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, boot)
      boot => null()
      call rpc_conn_init(cconn, fa)
      call rpc_bootstrap_send(cconn, cap, e)
      call pump_ready(sconn, error, 'message arrives')
      call wait_for(cconn, cap%id, error, 'question returns')
      call rpc_result_cap(cconn, cap%id, [integer ::], cap, e)
      call rpc_call_begin(cconn, cap, ECHO_IFACE, 0, m, params, q, e)
      call capnp_message_free(m)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      r = message_return_init(msg, e)
      call return_answer_id_set(r, q, e)
      pl = return_results_init(r, e)
      ctab = payload_cap_table_init(pl, 1_int64, e)
      cd%p = capnp_list_get_struct(ctab, 0, e)
      call capnp_set_u16(cd%p, 0_int64, 9_int32, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call pump_ready(cconn, error, 'message arrives')
      call check_(error, .not. rpc_conn_alive(cconn), 'unknown descriptor aborts')
      call recv_within(sconn%fd, reply, error, 'unknown descriptor abort arrives')
      if (allocated(error)) return
      rmsg = message_read_root(reply, e)
      ex = message_abort_get(rmsg, e)
      call exception_reason_get(ex, reason, e)
      call check_(error, index(reason, 'unknown CapDescriptor type') > 0, &
                  'unknown descriptor names the type')
      call capnp_message_free(reply)
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_unknown_tags

   !> Calling an original promise handle after chained Resolve
   !> (promise -> senderPromise -> receiverHosted) must dispatch locally
   !> and record `received_call` on the followed promise handle.
   subroutine t_resolve_chained_local(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: boot
      type(rpc_cap_t) :: echo_cap, p10, p11
      type(capnp_message_t), target :: m, reply
      type(message_t) :: msg, rmsg
      type(resolve_t) :: rv
      type(cap_descriptor_t) :: cd
      type(payload_t) :: params
      type(disembargo_t) :: d
      type(message_target_t) :: tgt
      integer :: fa, fb, e
      integer(int64) :: qboot, q10, q11, qcall
      logical :: readable

      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call px_socketpair(fa, fb, e)
      boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, boot)
      boot => local_echo%rpc
      call rpc_conn_init(cconn, fa, boot)
      ! Give cconn export 0 so receiverHosted(0) is a live export on cconn.
      call rpc_bootstrap_send(sconn, echo_cap, e)
      call rpc_pump_once(cconn, e)
      call rpc_wait(sconn, echo_cap%id, e)
      call rpc_bootstrap_send(cconn, echo_cap, e)
      qboot = echo_cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call rpc_result_cap(cconn, qboot, [integer ::], echo_cap, e)

      ! Part A: 10 -> senderPromise(20) -> receiverHosted(0).
      call inject_promise(sconn%fd, cconn, echo_cap, 10_int64, q10, e)
      call rpc_wait(cconn, q10, e)
      call rpc_result_cap(cconn, q10, [integer ::], p10, e)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      rv = message_resolve_init(msg, e)
      call resolve_promise_id_set(rv, 10_int64, e)
      cd = resolve_cap_init(rv, e)
      call cap_descriptor_sender_promise_set(cd, 20_int64, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(cconn, e)
      call recv_within(sconn%fd, reply, error, 'chained: release 10')
      if (.not. allocated(error)) call capnp_message_free(reply)

      if (.not. allocated(error)) then
         call capnp_message_init_builder(m, e)
         msg = message_new_root(m, e)
         rv = message_resolve_init(msg, e)
         call resolve_promise_id_set(rv, 20_int64, e)
         cd = resolve_cap_init(rv, e)
         call cap_descriptor_receiver_hosted_set(cd, 0_int64, e)
         call rpc_send_message(sconn%fd, m, e)
         call capnp_message_free(m)
         call rpc_pump_once(cconn, e)
         call recv_within(sconn%fd, reply, error, 'chained: release 20')
         if (.not. allocated(error)) call capnp_message_free(reply)
      end if

      if (.not. allocated(error)) then
         call rpc_call_begin(cconn, p10, ECHO_IFACE, 0, m, params, qcall, e)
         if (e == CAPNP_OK) call payload_content_set(params, capnp_new_struct(m, 0, 0, e), e)
         if (e == CAPNP_OK) call rpc_call_send(cconn, m, e)
         call px_poll_in(sconn%fd, 50, readable, e)
         call check_(error, e == CAPNP_OK .and. .not. readable, &
                     'chained: call on original handle dispatches locally')
         if (.not. allocated(error)) then
            call rpc_wait(cconn, qcall, e)
            call check_(error, e == CAPNP_OK, 'chained: local call returns ok')
         end if
      end if

      ! Part B: 11 -> senderPromise(21), call on p11, then 21 -> receiverHosted(0).
      if (.not. allocated(error)) then
         call inject_promise(sconn%fd, cconn, echo_cap, 11_int64, q11, e)
         call rpc_wait(cconn, q11, e)
         call rpc_result_cap(cconn, q11, [integer ::], p11, e)
         call capnp_message_init_builder(m, e)
         msg = message_new_root(m, e)
         rv = message_resolve_init(msg, e)
         call resolve_promise_id_set(rv, 11_int64, e)
         cd = resolve_cap_init(rv, e)
         call cap_descriptor_sender_promise_set(cd, 21_int64, e)
         call rpc_send_message(sconn%fd, m, e)
         call capnp_message_free(m)
         call rpc_pump_once(cconn, e)
         call recv_within(sconn%fd, reply, error, 'chained-call: release 11')
         if (.not. allocated(error)) call capnp_message_free(reply)
      end if
      if (.not. allocated(error)) then
         call rpc_call_begin(cconn, p11, ECHO_IFACE, 0, m, params, qcall, e)
         if (e == CAPNP_OK) call payload_content_set(params, capnp_new_struct(m, 0, 0, e), e)
         if (e == CAPNP_OK) call rpc_call_send(cconn, m, e)
         call recv_within(sconn%fd, reply, error, 'chained-call: wire call to 21')
         if (.not. allocated(error)) call capnp_message_free(reply)
      end if
      if (.not. allocated(error)) then
         call capnp_message_init_builder(m, e)
         msg = message_new_root(m, e)
         rv = message_resolve_init(msg, e)
         call resolve_promise_id_set(rv, 21_int64, e)
         cd = resolve_cap_init(rv, e)
         call cap_descriptor_receiver_hosted_set(cd, 0_int64, e)
         call rpc_send_message(sconn%fd, m, e)
         call capnp_message_free(m)
         call rpc_pump_once(cconn, e)
         call recv_within(sconn%fd, reply, error, 'chained-call: disembargo arrives')
         if (.not. allocated(error)) then
            rmsg = message_read_root(reply, e)
            call check_(error, message_which(rmsg) == MESSAGE_DISEMBARGO_TAG, &
                        'chained-call: sends Disembargo on followed promise')
            if (.not. allocated(error)) then
               d = message_disembargo_get(rmsg, e)
               tgt = disembargo_target_get(d, e)
               call check_(error, message_target_imported_cap_get(tgt) == 21_int64, &
                           'chained-call: Disembargo targets wire id 21')
            end if
            call capnp_message_free(reply)
         end if
      end if
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_resolve_chained_local

   !> When Resolve names a reused wire id that was previously reflected
   !> to IMP_LOCAL, `resolve_remote` must act on the new private handle:
   !> release it when the promise was already dropped, and propagate
   !> `received_call` onto it when the promise had a call.
   subroutine t_resolve_reused_id_target(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: boot
      type(rpc_cap_t) :: echo_cap, p4, p5, p6
      type(capnp_message_t), target :: m, reply
      type(message_t) :: msg, rmsg
      type(resolve_t) :: rv
      type(cap_descriptor_t) :: cd
      type(payload_t) :: params
      type(release_t) :: rel
      type(disembargo_t) :: d
      type(message_target_t) :: tgt
      integer :: fa, fb, e
      integer(int64) :: qboot, q4, q5, q6, qcall

      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call px_socketpair(fa, fb, e)
      boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, boot)
      boot => local_echo%rpc
      call rpc_conn_init(cconn, fa, boot)
      call rpc_bootstrap_send(sconn, echo_cap, e)
      call rpc_pump_once(cconn, e)
      call rpc_wait(sconn, echo_cap%id, e)
      call rpc_bootstrap_send(cconn, echo_cap, e)
      qboot = echo_cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call rpc_result_cap(cconn, qboot, [integer ::], echo_cap, e)

      ! Turn wire id 4 into a reflected local capability.
      call inject_promise(sconn%fd, cconn, echo_cap, 4_int64, q4, e)
      call rpc_wait(cconn, q4, e)
      call rpc_result_cap(cconn, q4, [integer ::], p4, e)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      rv = message_resolve_init(msg, e)
      call resolve_promise_id_set(rv, 4_int64, e)
      cd = resolve_cap_init(rv, e)
      call cap_descriptor_receiver_hosted_set(cd, 0_int64, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(cconn, e)
      call recv_within(sconn%fd, reply, error, 'reused-target: release 4')
      if (.not. allocated(error)) call capnp_message_free(reply)

      ! Part A: drop promise 5, then Resolve(5 -> senderHosted(4)).
      if (.not. allocated(error)) then
         call inject_promise(sconn%fd, cconn, echo_cap, 5_int64, q5, e)
         call rpc_wait(cconn, q5, e)
         call rpc_result_cap(cconn, q5, [integer ::], p5, e)
         call rpc_release_send(cconn, p5, e)
         call recv_within(sconn%fd, reply, error, 'reused-target: release 5')
         if (.not. allocated(error)) call capnp_message_free(reply)
      end if
      if (.not. allocated(error)) then
         call capnp_message_init_builder(m, e)
         msg = message_new_root(m, e)
         rv = message_resolve_init(msg, e)
         call resolve_promise_id_set(rv, 5_int64, e)
         cd = resolve_cap_init(rv, e)
         call cap_descriptor_sender_hosted_set(cd, 4_int64, e)
         call rpc_send_message(sconn%fd, m, e)
         call capnp_message_free(m)
         call rpc_pump_once(cconn, e)
         call recv_within(sconn%fd, reply, error, 'reused-target: release reused 4')
         if (.not. allocated(error)) then
            rmsg = message_read_root(reply, e)
            rel = message_release_get(rmsg, e)
            call check_(error, message_which(rmsg) == MESSAGE_RELEASE_TAG .and. &
                        release_id_get(rel) == 4_int64, &
                        'reused-target: released promise drops reused replacement')
            call capnp_message_free(reply)
         end if
      end if

      ! Part B: call promise 6, Resolve(6 -> senderPromise(4)), then
      ! Resolve(4 -> receiverHosted(0)) must emit Disembargo for 4.
      if (.not. allocated(error)) then
         call inject_promise(sconn%fd, cconn, echo_cap, 6_int64, q6, e)
         call rpc_wait(cconn, q6, e)
         call rpc_result_cap(cconn, q6, [integer ::], p6, e)
         call rpc_call_begin(cconn, p6, ECHO_IFACE, 0, m, params, qcall, e)
         if (e == CAPNP_OK) call payload_content_set(params, capnp_new_struct(m, 0, 0, e), e)
         if (e == CAPNP_OK) call rpc_call_send(cconn, m, e)
         call recv_within(sconn%fd, reply, error, 'reused-target: wire call to 6')
         if (.not. allocated(error)) call capnp_message_free(reply)
      end if
      if (.not. allocated(error)) then
         call capnp_message_init_builder(m, e)
         msg = message_new_root(m, e)
         rv = message_resolve_init(msg, e)
         call resolve_promise_id_set(rv, 6_int64, e)
         cd = resolve_cap_init(rv, e)
         call cap_descriptor_sender_promise_set(cd, 4_int64, e)
         call rpc_send_message(sconn%fd, m, e)
         call capnp_message_free(m)
         call rpc_pump_once(cconn, e)
         call recv_within(sconn%fd, reply, error, 'reused-target: release 6')
         if (.not. allocated(error)) call capnp_message_free(reply)
      end if
      if (.not. allocated(error)) then
         call capnp_message_init_builder(m, e)
         msg = message_new_root(m, e)
         rv = message_resolve_init(msg, e)
         call resolve_promise_id_set(rv, 4_int64, e)
         cd = resolve_cap_init(rv, e)
         call cap_descriptor_receiver_hosted_set(cd, 0_int64, e)
         call rpc_send_message(sconn%fd, m, e)
         call capnp_message_free(m)
         call rpc_pump_once(cconn, e)
         call recv_within(sconn%fd, reply, error, 'reused-target: disembargo for 4')
         if (.not. allocated(error)) then
            rmsg = message_read_root(reply, e)
            call check_(error, message_which(rmsg) == MESSAGE_DISEMBARGO_TAG, &
                        'reused-target: propagated call sends Disembargo')
            if (.not. allocated(error)) then
               d = message_disembargo_get(rmsg, e)
               tgt = disembargo_target_get(d, e)
               call check_(error, message_target_imported_cap_get(tgt) == 4_int64, &
                           'reused-target: Disembargo targets wire id 4')
            end if
            call capnp_message_free(reply)
         end if
      end if
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_resolve_reused_id_target

   !> A reflected Resolve arriving after the client already released a
   !> called promise must not emit Disembargo. A Resolve naming a
   !> thirdPartyHosted cap for an unknown or already-released import must
   !> release the vine without aborting.
   subroutine t_resolve_released_no_embargo(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: boot
      type(rpc_cap_t) :: echo_cap, p7
      type(capnp_message_t), target :: m, reply
      type(message_t) :: msg, rmsg
      type(resolve_t) :: rv
      type(cap_descriptor_t) :: cd
      type(payload_t) :: params
      type(release_t) :: rel
      integer :: fa, fb, e
      integer(int64) :: qboot, q7, qcall
      logical :: readable

      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call px_socketpair(fa, fb, e)
      boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, boot)
      boot => local_echo%rpc
      call rpc_conn_init(cconn, fa, boot)
      call rpc_bootstrap_send(sconn, echo_cap, e)
      call rpc_pump_once(cconn, e)
      call rpc_wait(sconn, echo_cap%id, e)
      call rpc_bootstrap_send(cconn, echo_cap, e)
      qboot = echo_cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call rpc_result_cap(cconn, qboot, [integer ::], echo_cap, e)

      ! Part A: call promise 7, release 7, then Resolve(7 -> receiverHosted(0)).
      call inject_promise(sconn%fd, cconn, echo_cap, 7_int64, q7, e)
      call rpc_wait(cconn, q7, e)
      call rpc_result_cap(cconn, q7, [integer ::], p7, e)
      call rpc_call_begin(cconn, p7, ECHO_IFACE, 0, m, params, qcall, e)
      if (e == CAPNP_OK) call payload_content_set(params, capnp_new_struct(m, 0, 0, e), e)
      if (e == CAPNP_OK) call rpc_call_send(cconn, m, e)
      call recv_within(sconn%fd, reply, error, 'released-resolve: call on 7')
      if (.not. allocated(error)) call capnp_message_free(reply)
      if (.not. allocated(error)) then
         call rpc_release_send(cconn, p7, e)
         call recv_within(sconn%fd, reply, error, 'released-resolve: release 7')
         if (.not. allocated(error)) call capnp_message_free(reply)
      end if
      if (.not. allocated(error)) then
         call capnp_message_init_builder(m, e)
         msg = message_new_root(m, e)
         rv = message_resolve_init(msg, e)
         call resolve_promise_id_set(rv, 7_int64, e)
         cd = resolve_cap_init(rv, e)
         call cap_descriptor_receiver_hosted_set(cd, 0_int64, e)
         call rpc_send_message(sconn%fd, m, e)
         call capnp_message_free(m)
         call rpc_pump_once(cconn, e)
         call px_poll_in(sconn%fd, 50, readable, e)
         call check_(error, e == CAPNP_OK .and. .not. readable, &
                     'released-resolve: no Disembargo after Release')
      end if

      ! Part B: Resolve(99 -> thirdPartyHosted(vine=8)) releases vine 8.
      if (.not. allocated(error)) then
         call capnp_message_init_builder(m, e)
         msg = message_new_root(m, e)
         rv = message_resolve_init(msg, e)
         call resolve_promise_id_set(rv, 99_int64, e)
         cd = resolve_cap_init(rv, e)
         call rpc_write_third_party_cap(cd, '127.0.0.1', 9, 55_int64, 8_int64, e)
         call rpc_send_message(sconn%fd, m, e)
         call capnp_message_free(m)
         call rpc_pump_once(cconn, e)
         call recv_within(sconn%fd, reply, error, 'released-resolve: vine release arrives')
         if (.not. allocated(error)) then
            rmsg = message_read_root(reply, e)
            rel = message_release_get(rmsg, e)
            call check_(error, message_which(rmsg) == MESSAGE_RELEASE_TAG .and. &
                        release_id_get(rel) == 8_int64, &
                        'released-resolve: unknown promise releases thirdParty vine')
            call capnp_message_free(reply)
         end if
      end if

      ! Part C: late Resolve for an already-released IMP_HOSTED import
      ! does not abort and releases the replacement.
      if (.not. allocated(error)) then
         call rpc_release_send(cconn, echo_cap, e)
         call recv_within(sconn%fd, reply, error, 'released-resolve: release echo_cap')
         if (.not. allocated(error)) call capnp_message_free(reply)
      end if
      if (.not. allocated(error)) then
         call capnp_message_init_builder(m, e)
         msg = message_new_root(m, e)
         rv = message_resolve_init(msg, e)
         call resolve_promise_id_set(rv, echo_cap%id, e)
         cd = resolve_cap_init(rv, e)
         call cap_descriptor_sender_hosted_set(cd, 12_int64, e)
         call rpc_send_message(sconn%fd, m, e)
         call capnp_message_free(m)
         call rpc_pump_once(cconn, e)
         call check_(error, rpc_conn_alive(cconn), &
                     'released-resolve: late Resolve on released hosted import ignored')
         call recv_within(sconn%fd, reply, error, 'released-resolve: replacement released')
         if (.not. allocated(error)) then
            rmsg = message_read_root(reply, e)
            rel = message_release_get(rmsg, e)
            call check_(error, message_which(rmsg) == MESSAGE_RELEASE_TAG .and. &
                        release_id_get(rel) == 12_int64, &
                        'released-resolve: late Resolve drops replacement 12')
            call capnp_message_free(reply)
         end if
      end if
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_resolve_released_no_embargo

   !> Provide and Join must translate private import handles allocated
   !> for reused wire ids back to the peer's wire export id.
   subroutine t_reused_handle_provide_join(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_vat_t), target :: vat
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: boot
      type(rpc_cap_t) :: echo_cap, p4, reused, parts(2)
      type(capnp_message_t), target :: m, reply
      type(message_t) :: msg
      type(resolve_t) :: rv
      type(cap_descriptor_t) :: cd
      integer :: fa, fb, e
      integer(int64) :: qboot, q4, qreuse, pq, jq(2)

      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call px_socketpair(fa, fb, e)
      boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, boot)
      call rpc_conn_set_vat(sconn, vat)
      boot => local_echo%rpc
      call rpc_conn_init(cconn, fa, boot)
      call rpc_bootstrap_send(sconn, echo_cap, e)
      call rpc_pump_once(cconn, e)
      call rpc_wait(sconn, echo_cap%id, e)
      call rpc_bootstrap_send(cconn, echo_cap, e)
      qboot = echo_cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call rpc_result_cap(cconn, qboot, [integer ::], echo_cap, e)

      ! Reflect wire id 4 to IMP_LOCAL so a later delivery of wire id 4
      ! receives a negative private handle.
      call inject_promise(sconn%fd, cconn, echo_cap, 4_int64, q4, e)
      call rpc_wait(cconn, q4, e)
      call rpc_result_cap(cconn, q4, [integer ::], p4, e)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      rv = message_resolve_init(msg, e)
      call resolve_promise_id_set(rv, 4_int64, e)
      cd = resolve_cap_init(rv, e)
      call cap_descriptor_receiver_hosted_set(cd, 0_int64, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(cconn, e)
      call recv_within(sconn%fd, reply, error, 'reused-handle: release 4')
      if (.not. allocated(error)) call capnp_message_free(reply)

      if (.not. allocated(error)) then
         sconn%exports(4)%used = .true.
         sconn%exports(4)%refcount = 1
         call held_from_server(sconn%exports(4)%srv, local_echo%rpc)
         call inject_promise(sconn%fd, cconn, echo_cap, 4_int64, qreuse, e)
         call rpc_wait(cconn, qreuse, e)
         call rpc_result_cap(cconn, qreuse, [integer ::], reused, e)
         call check_(error, e == CAPNP_OK .and. reused%id < 0_int64, &
                     'reused-handle: got private handle')
      end if

      if (.not. allocated(error)) then
         call rpc_provide_send(cconn, reused%id, '127.0.0.1', 9, 88_int64, pq, e)
         if (e == CAPNP_OK) call rpc_pump_once(sconn, e)
         if (e == CAPNP_OK) call rpc_wait(cconn, pq, e)
         call check_(error, e == CAPNP_OK .and. rpc_conn_alive(sconn), &
                     'reused-handle: Provide translates private handle to wire id')
      end if

      if (.not. allocated(error)) then
         parts(1) = reused
         parts(2) = reused
         call rpc_join_send(cconn, parts, 91_int64, jq, e)
         if (e == CAPNP_OK) call rpc_pump_once(sconn, e)
         if (e == CAPNP_OK) call rpc_pump_once(sconn, e)
         if (e == CAPNP_OK) call drain_frames(cconn%fd, 2, e)
         call check_(error, e == CAPNP_OK .and. rpc_conn_alive(sconn) .and. &
                     rpc_conn_alive(cconn), &
                     'reused-handle: Join echo leaves both vats up')
      end if
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_reused_handle_provide_join

   !> A promise that resolved to a remote capability keeps naming that
   !> capability when the peer hands the promise's export id out again.
   subroutine t_resolve_remote_reused_id(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: boot
      type(rpc_cap_t) :: echo_cap, old, fresh
      type(capnp_message_t), target :: reply, drained
      type(message_t) :: rmsg
      type(release_t) :: rel
      integer :: fa, fb, e, nmsg
      integer(int64) :: qboot, qold, qfresh
      logical :: readable
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call px_socketpair(fa, fb, e)
      boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, boot)
      boot => null()
      call rpc_conn_init(cconn, fa)
      call rpc_bootstrap_send(cconn, echo_cap, e)
      qboot = echo_cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call rpc_result_cap(cconn, qboot, [integer ::], echo_cap, e)
      call inject_promise(sconn%fd, cconn, echo_cap, 4_int64, qold, e)
      call rpc_wait(cconn, qold, e)
      call rpc_result_cap(cconn, qold, [integer ::], old, e)
      call send_resolve_hosted(sconn%fd, 4_int64, 5_int64, e)
      call rpc_pump_once(cconn, e)
      call recv_within(sconn%fd, reply, error, 'remote-reuse: promise release')
      if (allocated(error)) return
      rmsg = message_read_root(reply, e)
      rel = message_release_get(rmsg, e)
      call check_(error, message_which(rmsg) == MESSAGE_RELEASE_TAG .and. &
                  release_id_get(rel) == 4_int64, 'remote-reuse: promise 4 released')
      call capnp_message_free(reply)
      if (allocated(error)) return
      call inject_promise(sconn%fd, cconn, echo_cap, 4_int64, qfresh, e)
      call rpc_wait(cconn, qfresh, e)
      call rpc_result_cap(cconn, qfresh, [integer ::], fresh, e)
      call check_(error, e == CAPNP_OK .and. fresh%id /= old%id, &
                  'remote-reuse: reused id gets its own handle')
      if (allocated(error)) return
      call rpc_release_send(cconn, old, e)
      call recv_within(sconn%fd, reply, error, 'remote-reuse: replacement release')
      if (allocated(error)) return
      rmsg = message_read_root(reply, e)
      rel = message_release_get(rmsg, e)
      call check_(error, message_which(rmsg) == MESSAGE_RELEASE_TAG .and. &
                  release_id_get(rel) == 5_int64 .and. &
                  release_reference_count_get(rel) == 1_int64, &
                  'remote-reuse: old handle releases its replacement')
      call capnp_message_free(reply)
      if (allocated(error)) return
      call rpc_release_send(cconn, fresh, e)
      call recv_within(sconn%fd, reply, error, 'remote-reuse: fresh release')
      if (allocated(error)) return
      rmsg = message_read_root(reply, e)
      rel = message_release_get(rmsg, e)
      call check_(error, message_which(rmsg) == MESSAGE_RELEASE_TAG .and. &
                  release_id_get(rel) == 4_int64, &
                  'remote-reuse: fresh handle releases the reused id')
      call capnp_message_free(reply)
      nmsg = 0
      do while (e == CAPNP_OK)
         call px_poll_in(sconn%fd, 0, readable, e)
         if (e /= CAPNP_OK .or. .not. readable) exit
         call rpc_recv_message(sconn%fd, drained, e)
         call capnp_message_free(drained)
         nmsg = nmsg + 1
      end do
      call check_(error, e == CAPNP_OK .and. nmsg == 0, &
                  'remote-reuse: nothing else is released')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_resolve_remote_reused_id

   !> A result that points back at the peer is `receiverHosted`. C++
   !> echoes `senderLoopback` as `receiverLoopback` aimed at that import
   !> (`rpc.c++` `handleDisembargo`, lines 3477-3510).
   subroutine t_sender_loopback_echo(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(reflect_srv_t), target :: reflector
      type(rpc_server_t), pointer :: boot
      type(rpc_cap_t) :: cap
      type(capnp_message_t), target :: m, reply
      type(message_t) :: msg, rmsg
      type(disembargo_t) :: d, rd
      type(message_target_t) :: tgt, rtgt
      type(promised_answer_t) :: pa
      type(payload_t) :: params
      type(capnp_ptr_t) :: s
      integer :: fa, fb, e
      integer(int64) :: qboot, qcall
      call bind_echo_srv_t(echo)
      call bind_reflect_srv_t(reflector)
      call px_socketpair(fa, fb, e)
      boot => reflector%rpc
      call rpc_conn_init(sconn, fb, boot)
      boot => null()
      call rpc_conn_init(cconn, fa)
      call rpc_bootstrap_send(cconn, cap, e)
      qboot = cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call rpc_result_cap(cconn, qboot, [integer ::], cap, e)
      call check_(error, e == CAPNP_OK, 'loopback echo: bootstrap')
      if (allocated(error)) return
      call rpc_call_begin(cconn, cap, 1_int64, 0, m, params, qcall, e)
      s = capnp_new_struct(m, 0, 0, e)
      call payload_content_set(params, s, e)
      call rpc_call_send(cconn, m, e)
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qcall, e)
      call check_(error, e == CAPNP_OK, 'loopback echo: reflected result')
      if (allocated(error)) return
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      d = message_disembargo_init(msg, e)
      call disembargo_context_sender_loopback_set(d, 41_int64, e)
      tgt = disembargo_target_init(d, e)
      pa = message_target_promised_answer_init(tgt, e)
      call promised_answer_question_id_set(pa, qcall, e)
      call rpc_send_message(cconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(sconn, e)
      call recv_within(cconn%fd, reply, error, 'loopback echo: reply arrives')
      if (allocated(error)) return
      rmsg = message_read_root(reply, e)
      call check_(error, e == CAPNP_OK .and. &
                  message_which(rmsg) == MESSAGE_DISEMBARGO_TAG, &
                  'loopback echo: reply is Disembargo')
      rd = message_disembargo_get(rmsg, e)
      call check_(error, disembargo_context_which(rd) == &
                  DISEMBARGO_CONTEXT_RECEIVER_LOOPBACK_TAG .and. &
                  disembargo_context_receiver_loopback_get(rd) == 41_int64, &
                  'loopback echo: receiverLoopback carries the embargo id')
      rtgt = disembargo_target_get(rd, e)
      call check_(error, message_target_which(rtgt) == &
                  MESSAGE_TARGET_IMPORTED_CAP_TAG .and. &
                  message_target_imported_cap_get(rtgt) == 4_int64, &
                  'loopback echo: target is the reflected import')
      call check_(error, rpc_conn_alive(sconn), 'loopback echo: vat stays up')
      call capnp_message_free(reply)
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_sender_loopback_echo

   !> The same echo for a call with sendResultsTo.yourself. Its results
   !> stay here, and a result that points back at the peer still echoes.
   subroutine t_sender_loopback_echo_yourself(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(reflect_srv_t), target :: reflector
      type(rpc_server_t), pointer :: boot
      type(rpc_cap_t) :: cap
      type(capnp_message_t), target :: m, reply
      type(message_t) :: msg, rmsg
      type(call_t) :: c
      type(disembargo_t) :: d, rd
      type(message_target_t) :: tgt, rtgt
      type(promised_answer_t) :: pa
      type(payload_t) :: params
      type(capnp_ptr_t) :: s
      integer :: fa, fb, e
      integer(int64) :: qboot, qcall
      call bind_echo_srv_t(echo)
      call bind_reflect_srv_t(reflector)
      call px_socketpair(fa, fb, e)
      boot => reflector%rpc
      call rpc_conn_init(sconn, fb, boot)
      boot => null()
      call rpc_conn_init(cconn, fa)
      call rpc_bootstrap_send(cconn, cap, e)
      qboot = cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call rpc_result_cap(cconn, qboot, [integer ::], cap, e)
      call rpc_call_begin(cconn, cap, 1_int64, 0, m, params, qcall, e)
      msg = message_read_root(m, e)
      c = message_call_get(msg, e)
      call call_send_results_to_yourself_set(c, e)
      s = capnp_new_struct(m, 0, 0, e)
      call payload_content_set(params, s, e)
      call rpc_call_send(cconn, m, e)
      call rpc_pump_once(sconn, e)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      d = message_disembargo_init(msg, e)
      call disembargo_context_sender_loopback_set(d, 42_int64, e)
      tgt = disembargo_target_init(d, e)
      pa = message_target_promised_answer_init(tgt, e)
      call promised_answer_question_id_set(pa, qcall, e)
      call rpc_send_message(cconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(sconn, e)
      call check_(error, rpc_conn_alive(sconn), 'loopback echo yourself: vat stays up')
      if (.not. allocated(error)) then
         call recv_within(cconn%fd, reply, error, 'loopback echo yourself: reply arrives')
      end if
      if (.not. allocated(error)) then
         rmsg = message_read_root(reply, e)
         call check_(error, e == CAPNP_OK .and. &
                     message_which(rmsg) == MESSAGE_DISEMBARGO_TAG, &
                     'loopback echo yourself: reply is Disembargo')
         rd = message_disembargo_get(rmsg, e)
         call check_(error, disembargo_context_which(rd) == &
                     DISEMBARGO_CONTEXT_RECEIVER_LOOPBACK_TAG .and. &
                     disembargo_context_receiver_loopback_get(rd) == 42_int64, &
                     'loopback echo yourself: receiverLoopback carries the id')
         rtgt = disembargo_target_get(rd, e)
         call check_(error, message_target_which(rtgt) == &
                     MESSAGE_TARGET_IMPORTED_CAP_TAG .and. &
                     message_target_imported_cap_get(rtgt) == 4_int64, &
                     'loopback echo yourself: target is the reflected import')
         call capnp_message_free(reply)
      end if
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_sender_loopback_echo_yourself

   !> C++ `receiveCap` imports the vine of a `thirdPartyHosted` result
   !> (`rpc.c++` lines 1628-1630). `rpc_result_cap` must return that
   !> import, and the level-3 pickup must share its one reference.
   subroutine t_result_third_party_vine(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: boot
      type(rpc_cap_t) :: cap, vine
      type(rpc_introduction_t) :: got(4)
      type(capnp_message_t), target :: m, reply
      type(message_t) :: msg, rmsg
      type(return_t) :: r
      type(payload_t) :: params, results
      type(cap_descriptor_t) :: cd
      type(capnp_ptr_t) :: ctab
      type(release_t) :: rel
      integer :: fa, fb, e, n
      integer(int64) :: qboot, qcall
      logical :: readable
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call px_socketpair(fa, fb, e)
      boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, boot)
      boot => null()
      call rpc_conn_init(cconn, fa)
      call rpc_bootstrap_send(cconn, cap, e)
      qboot = cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call rpc_result_cap(cconn, qboot, [integer ::], cap, e)
      call check_(error, e == CAPNP_OK, 'vine result: bootstrap')
      if (allocated(error)) return
      call rpc_call_begin(cconn, cap, 1_int64, 0, m, params, qcall, e)
      call capnp_message_free(m)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      r = message_return_init(msg, e)
      call return_answer_id_set(r, qcall, e)
      results = return_results_init(r, e)
      call payload_content_set(results, rpc_make_cap_ptr(m, 0), e)
      ctab = payload_cap_table_init(results, 1_int64, e)
      cd%p = capnp_list_get_struct(ctab, 0, e)
      call rpc_write_third_party_cap(cd, '10.1.0.3', 5003, 909_int64, 80_int64, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(cconn, e)
      call rpc_result_cap(cconn, qcall, [integer ::], vine, e)
      call check_(error, e == CAPNP_OK .and. vine%kind == RPC_CAP_IMPORT .and. &
                  vine%id == 80_int64, 'vine result: the vine is the result cap')
      if (allocated(error)) return
      n = rpc_pending_introductions(cconn, got)
      call check_(error, n == 1 .and. got(1)%vine_id == 80_int64 .and. &
                  got(1)%nonce == 909_int64, 'vine result: introduction recorded')
      if (allocated(error)) return
      call rpc_release_send(cconn, vine, e)
      call px_poll_in(sconn%fd, 1000, readable, e)
      call check_(error, e == CAPNP_OK .and. readable, 'vine result: release arrives')
      if (allocated(error)) return
      call rpc_recv_message(sconn%fd, reply, e)
      rmsg = message_read_root(reply, e)
      rel = message_release_get(rmsg, e)
      call check_(error, e == CAPNP_OK .and. &
                  message_which(rmsg) == MESSAGE_RELEASE_TAG .and. &
                  release_id_get(rel) == 80_int64 .and. &
                  release_reference_count_get(rel) == 1_int64, &
                  'vine result: one reference of the vine')
      call capnp_message_free(reply)
      call rpc_introduction_done(cconn, 909_int64, e)
      call px_poll_in(sconn%fd, 50, readable, e)
      call check_(error, e == CAPNP_OK .and. .not. readable, &
                  'vine result: pickup shares that reference')
      call check_(error, rpc_pending_introductions(cconn) == 0, &
                  'vine result: introduction cleared')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_result_third_party_vine

   !> Finish(releaseResultCaps=true) drops a thirdPartyHosted vine import so a
   !> later rpc_introduction_done sends no duplicate Release.
   subroutine t_result_third_party_vine_finish(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: boot
      type(rpc_cap_t) :: cap
      type(capnp_message_t), target :: m, reply
      type(message_t) :: msg, rmsg
      type(return_t) :: r
      type(payload_t) :: params, results
      type(cap_descriptor_t) :: cd
      type(capnp_ptr_t) :: ctab
      integer :: fa, fb, e
      integer(int64) :: qboot, qcall
      logical :: readable
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call px_socketpair(fa, fb, e)
      boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, boot)
      boot => null()
      call rpc_conn_init(cconn, fa)
      call rpc_bootstrap_send(cconn, cap, e)
      qboot = cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call rpc_result_cap(cconn, qboot, [integer ::], cap, e)
      call rpc_call_begin(cconn, cap, 1_int64, 0, m, params, qcall, e)
      call capnp_message_free(m)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      r = message_return_init(msg, e)
      call return_answer_id_set(r, qcall, e)
      results = return_results_init(r, e)
      call payload_content_set(results, rpc_make_cap_ptr(m, 0), e)
      ctab = payload_cap_table_init(results, 1_int64, e)
      cd%p = capnp_list_get_struct(ctab, 0, e)
      call rpc_write_third_party_cap(cd, '10.1.0.4', 5004, 910_int64, 81_int64, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(cconn, e)
      call rpc_finish_send(cconn, qcall, .false., e)
      call px_poll_in(sconn%fd, 1000, readable, e)
      call check_(error, e == CAPNP_OK .and. readable, 'vine finish: Finish arrives')
      if (allocated(error)) then
         call rpc_conn_close(cconn); call rpc_conn_close(sconn); return
      end if
      call rpc_recv_message(sconn%fd, reply, e)
      rmsg = message_read_root(reply, e)
      call check_(error, e == CAPNP_OK .and. message_which(rmsg) == MESSAGE_FINISH_TAG, &
                  'vine finish: Finish tag')
      call capnp_message_free(reply)
      call rpc_introduction_done(cconn, 910_int64, e)
      call px_poll_in(sconn%fd, 50, readable, e)
      call check_(error, e == CAPNP_OK .and. .not. readable, &
                  'vine finish: no duplicate Release after Finish')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_result_third_party_vine_finish

   !> A closed connection has no peer left to pick an introduction up
   !> from, so close forgets them, and a later pickup is refused.
   subroutine t_close_forgets_introductions(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: boot
      type(rpc_cap_t) :: cap
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(return_t) :: r
      type(payload_t) :: params, results
      type(cap_descriptor_t) :: cd
      type(capnp_ptr_t) :: ctab
      integer :: fa, fb, e
      integer(int64) :: qboot, qcall
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call px_socketpair(fa, fb, e)
      boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, boot)
      boot => null()
      call rpc_conn_init(cconn, fa)
      call rpc_bootstrap_send(cconn, cap, e)
      qboot = cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call rpc_result_cap(cconn, qboot, [integer ::], cap, e)
      call rpc_call_begin(cconn, cap, 1_int64, 0, m, params, qcall, e)
      call capnp_message_free(m)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      r = message_return_init(msg, e)
      call return_answer_id_set(r, qcall, e)
      results = return_results_init(r, e)
      call payload_content_set(results, rpc_make_cap_ptr(m, 0), e)
      ctab = payload_cap_table_init(results, 1_int64, e)
      cd%p = capnp_list_get_struct(ctab, 0, e)
      call rpc_write_third_party_cap(cd, '10.1.0.4', 5004, 921_int64, 82_int64, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(cconn, e)
      call check_(error, rpc_pending_introductions(cconn) == 1, &
                  'close: the introduction is recorded')
      call rpc_conn_close(cconn)
      call check_(error, rpc_pending_introductions(cconn) == 0, &
                  'close: introductions are forgotten')
      call rpc_introduction_done(cconn, 921_int64, e)
      call check_(error, e /= CAPNP_OK, 'close: a later pickup is refused')
      call rpc_conn_close(sconn)
   end subroutine t_close_forgets_introductions

   !> C++ 1.4.0 grows its question table on demand, so a client may have
   !> more calls in flight than the table first holds. A reader taken
   !> before the table grows must stay valid after it.
   subroutine t_seventy_concurrent_questions(error)
      type(error_type), allocatable, intent(inout) :: error
      integer, parameter :: ncalls = 70
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: local_boot
      type(rpc_cap_t) :: cap
      type(capnp_message_t), target :: m
      type(payload_t) :: params
      type(capnp_ptr_t) :: s, content, first
      integer(int64) :: qboot, qids(ncalls)
      integer :: fa, fb, e, i, nok
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call px_socketpair(fa, fb, e)
      local_boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, local_boot)
      local_boot => null()
      call rpc_conn_init(cconn, fa)
      call rpc_bootstrap_send(cconn, cap, e)
      qboot = cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call rpc_result_cap(cconn, qboot, [integer ::], cap, e)
      call rpc_finish_send(cconn, qboot, .true., e)
      call check_(error, e == CAPNP_OK, 'seventy: bootstrap')
      if (allocated(error)) return
      nok = 0
      do i = 1, ncalls
         call capnp_message_init_builder(m, e)
         call rpc_call_begin(cconn, cap, ECHO_IFACE, 0, m, params, qids(i), e)
         if (e /= CAPNP_OK) exit
         s = capnp_new_struct(m, 1, 1, e)
         call capnp_set_i64(s, 0_int64, int(i, int64), e)
         call capnp_set_text(s, 0, 'x', e)
         call payload_content_set(params, s, e)
         call rpc_call_send(cconn, m, e)
         if (e /= CAPNP_OK) exit
         nok = nok + 1
         if (i == 1) then
            call rpc_pump_once(sconn, e)
            call rpc_pump_once(sconn, e)
            call rpc_wait(cconn, qids(1), e)
            call rpc_result_content(cconn, qids(1), first, e)
         end if
      end do
      call check_(error, nok == ncalls, 'seventy: every call is sent')
      if (allocated(error)) return
      do i = 2, ncalls
         call rpc_pump_once(sconn, e)
      end do
      nok = 0
      do i = 1, ncalls
         call rpc_wait(cconn, qids(i), e)
         if (e /= CAPNP_OK) cycle
         call rpc_result_content(cconn, qids(i), content, e)
         if (e == CAPNP_OK .and. capnp_get_i64(content, 0_int64) == 2_int64 * i) nok = nok + 1
      end do
      call check_(error, nok == ncalls, 'seventy: every call returns its own result')
      call check_(error, capnp_get_i64(first, 0_int64) == 2_int64, &
                  'seventy: an earlier reader survives the growth')
      do i = 1, ncalls
         call rpc_finish_send(cconn, qids(i), .false., e)
      end do
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_seventy_concurrent_questions

   !> A server may hand out more capabilities than the export table
   !> first holds; C++ 1.4.0 grows that table too.
   subroutine t_seventy_live_exports(error)
      type(error_type), allocatable, intent(inout) :: error
      integer, parameter :: ncaps = 70
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: local_boot
      type(rpc_cap_t) :: cap, adders(ncaps)
      type(capnp_message_t), target :: m
      type(payload_t) :: params
      type(capnp_ptr_t) :: s, content
      integer(int64) :: qboot, q
      integer :: fa, fb, e, i, nok
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call px_socketpair(fa, fb, e)
      local_boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, local_boot)
      local_boot => null()
      call rpc_conn_init(cconn, fa)
      call rpc_bootstrap_send(cconn, cap, e)
      qboot = cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call rpc_result_cap(cconn, qboot, [integer ::], cap, e)
      call check_(error, e == CAPNP_OK, 'exports: bootstrap')
      if (allocated(error)) return
      nok = 0
      do i = 1, ncaps
         call capnp_message_init_builder(m, e)
         call rpc_call_begin(cconn, cap, ECHO_IFACE, 1, m, params, q, e)
         s = capnp_new_struct(m, 1, 0, e)
         call capnp_set_i64(s, 0_int64, int(1000 * i, int64), e)
         call payload_content_set(params, s, e)
         call rpc_call_send(cconn, m, e)
         call rpc_pump_once(sconn, e)
         call rpc_wait(cconn, q, e)
         if (e /= CAPNP_OK) cycle
         call rpc_result_cap(cconn, q, [0], adders(i), e)
         if (e == CAPNP_OK) nok = nok + 1
         call rpc_finish_send(cconn, q, .true., e)
         call rpc_pump_once(sconn, e)
      end do
      call check_(error, nok == ncaps, 'exports: every adder is exported')
      if (allocated(error)) return
      call capnp_message_init_builder(m, e)
      call rpc_call_begin(cconn, adders(ncaps), 0_int64, 0, m, params, q, e)
      s = capnp_new_struct(m, 1, 0, e)
      call capnp_set_i64(s, 0_int64, 5_int64, e)
      call payload_content_set(params, s, e)
      call rpc_call_send(cconn, m, e)
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, q, e)
      call rpc_result_content(cconn, q, content, e)
      call check_(error, e == CAPNP_OK .and. &
                  capnp_get_i64(content, 0_int64) == int(1000 * ncaps + 5, int64), &
                  'exports: the last adder answers')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
      call free_minted_adders()
   end subroutine t_seventy_live_exports

   !> C++ 1.4.0 puts no bound on a capTable, so a result may carry more
   !> capabilities than a dispatch first has room for.
   subroutine t_twenty_caps_in_one_result(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(many_caps_srv_t), target :: local_many
      type(rpc_server_t), pointer :: local_boot
      type(rpc_cap_t) :: cap, last
      type(capnp_message_t), target :: m
      type(payload_t) :: params
      type(capnp_ptr_t) :: s, content
      integer(int64) :: qboot, q
      integer :: fa, fb, e
      call bind_echo_srv_t(echo)
      call bind_many_caps_srv_t(local_many)
      local_many%ncaps = 20
      call px_socketpair(fa, fb, e)
      local_boot => local_many%rpc
      call rpc_conn_init(sconn, fb, local_boot)
      local_boot => null()
      call rpc_conn_init(cconn, fa)
      call rpc_bootstrap_send(cconn, cap, e)
      qboot = cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call rpc_result_cap(cconn, qboot, [integer ::], cap, e)
      call check_(error, e == CAPNP_OK, 'twenty caps: bootstrap')
      if (allocated(error)) return
      call capnp_message_init_builder(m, e)
      call rpc_call_begin(cconn, cap, 1_int64, 0, m, params, q, e)
      s = capnp_new_struct(m, 0, 0, e)
      call payload_content_set(params, s, e)
      call rpc_call_send(cconn, m, e)
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, q, e)
      call check_(error, e == CAPNP_OK, 'twenty caps: the call returns results')
      if (allocated(error)) return
      call rpc_result_cap(cconn, q, [19], last, e)
      call check_(error, e == CAPNP_OK, 'twenty caps: the last cap is readable')
      if (allocated(error)) return
      call rpc_finish_send(cconn, q, .true., e)
      call rpc_pump_once(sconn, e)
      call capnp_message_init_builder(m, e)
      call rpc_call_begin(cconn, last, 0_int64, 0, m, params, q, e)
      s = capnp_new_struct(m, 1, 0, e)
      call capnp_set_i64(s, 0_int64, 7_int64, e)
      call payload_content_set(params, s, e)
      call rpc_call_send(cconn, m, e)
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, q, e)
      call rpc_result_content(cconn, q, content, e)
      call check_(error, e == CAPNP_OK .and. capnp_get_i64(content, 0_int64) == 1907_int64, &
                  'twenty caps: the last cap reaches its own server')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_twenty_caps_in_one_result

   !> A Finish that released a thirdPartyHosted vine frees its export id.
   !> When the peer hands that id out again, a late `rpc_introduction_done`
   !> for the first Return must not release the new reference.
   subroutine t_vine_done_after_finish_reused_id(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: boot
      type(rpc_cap_t) :: cap, cap2
      type(capnp_message_t), target :: m, reply
      type(message_t) :: msg, rmsg
      type(return_t) :: r
      type(release_t) :: rel
      type(payload_t) :: params, results
      type(cap_descriptor_t) :: cd
      type(capnp_ptr_t) :: ctab
      integer :: fa, fb, e
      integer(int64) :: qboot, qcall, qcall2
      logical :: readable
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call px_socketpair(fa, fb, e)
      boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, boot)
      boot => null()
      call rpc_conn_init(cconn, fa)
      call rpc_bootstrap_send(cconn, cap, e)
      qboot = cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call rpc_result_cap(cconn, qboot, [integer ::], cap, e)
      call rpc_call_begin(cconn, cap, 1_int64, 0, m, params, qcall, e)
      call capnp_message_free(m)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      r = message_return_init(msg, e)
      call return_answer_id_set(r, qcall, e)
      results = return_results_init(r, e)
      call payload_content_set(results, rpc_make_cap_ptr(m, 0), e)
      ctab = payload_cap_table_init(results, 1_int64, e)
      cd%p = capnp_list_get_struct(ctab, 0, e)
      call rpc_write_third_party_cap(cd, '10.1.0.4', 5004, 911_int64, 81_int64, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(cconn, e)
      call rpc_finish_send(cconn, qcall, .false., e)
      call rpc_recv_message(sconn%fd, reply, e)
      rmsg = message_read_root(reply, e)
      call check_(error, e == CAPNP_OK .and. message_which(rmsg) == MESSAGE_FINISH_TAG, &
                  'vine reuse: Finish tag')
      call capnp_message_free(reply)
      call rpc_call_begin(cconn, cap, 1_int64, 0, m, params, qcall2, e)
      call capnp_message_free(m)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      r = message_return_init(msg, e)
      call return_answer_id_set(r, qcall2, e)
      results = return_results_init(r, e)
      call payload_content_set(results, rpc_make_cap_ptr(m, 0), e)
      ctab = payload_cap_table_init(results, 1_int64, e)
      cd%p = capnp_list_get_struct(ctab, 0, e)
      call cap_descriptor_sender_hosted_set(cd, 81_int64, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(cconn, e)
      call rpc_result_cap(cconn, qcall2, [integer ::], cap2, e)
      call check_(error, e == CAPNP_OK .and. cap2%kind == RPC_CAP_IMPORT, &
                  'vine reuse: second result cap')
      call rpc_introduction_done(cconn, 911_int64, e)
      call px_poll_in(sconn%fd, 50, readable, e)
      call check_(error, e == CAPNP_OK .and. .not. readable, &
                  'vine reuse: stale done leaves the new reference alone')
      call rpc_release_send(cconn, cap2, e)
      call px_poll_in(sconn%fd, 1000, readable, e)
      call check_(error, e == CAPNP_OK .and. readable, &
                  'vine reuse: releasing the new capability sends Release')
      if (.not. allocated(error)) then
         call rpc_recv_message(sconn%fd, reply, e)
         rmsg = message_read_root(reply, e)
         call check_(error, e == CAPNP_OK .and. message_which(rmsg) == MESSAGE_RELEASE_TAG, &
                     'vine reuse: Release tag')
         if (.not. allocated(error)) then
            rel = message_release_get(rmsg, e)
            call check_(error, release_id_get(rel) == 81_int64 .and. &
                        release_reference_count_get(rel) == 1_int64, &
                        'vine reuse: Release names the reused id once')
         end if
         call capnp_message_free(reply)
      end if
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_vine_done_after_finish_reused_id

   !> A thirdPartyHosted vine whose wire id collides with a resolved promise
   !> uses its private import handle in rpc_introduction_done.
   subroutine t_result_third_party_vine_reused_id(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: boot
      type(rpc_cap_t) :: cap, pcap, vine
      type(capnp_message_t), target :: m, reply
      type(message_t) :: msg, rmsg
      type(return_t) :: r
      type(resolve_t) :: rv
      type(payload_t) :: params, results
      type(cap_descriptor_t) :: cd
      type(capnp_ptr_t) :: ctab
      type(release_t) :: rel
      integer :: fa, fb, e
      integer(int64) :: qboot, q1, q2
      logical :: readable
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call px_socketpair(fa, fb, e)
      boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, boot)
      boot => null()
      call rpc_conn_init(cconn, fa)
      call rpc_bootstrap_send(cconn, cap, e)
      qboot = cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call rpc_result_cap(cconn, qboot, [integer ::], cap, e)

      ! q1 returns senderPromise(1), then resolves 1 -> senderHosted(2).
      call rpc_call_begin(cconn, cap, 1_int64, 0, m, params, q1, e)
      call capnp_message_free(m)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      r = message_return_init(msg, e)
      call return_answer_id_set(r, q1, e)
      results = return_results_init(r, e)
      call payload_content_set(results, rpc_make_cap_ptr(m, 0), e)
      ctab = payload_cap_table_init(results, 1_int64, e)
      cd%p = capnp_list_get_struct(ctab, 0, e)
      call cap_descriptor_sender_promise_set(cd, 1_int64, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(cconn, e)
      call rpc_result_cap(cconn, q1, [integer ::], pcap, e)

      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      rv = message_resolve_init(msg, e)
      call resolve_promise_id_set(rv, 1_int64, e)
      cd = resolve_cap_init(rv, e)
      call cap_descriptor_sender_hosted_set(cd, 2_int64, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(cconn, e)
      ! Drain Release(1, 1) from Resolve.
      call rpc_recv_message(sconn%fd, reply, e)
      call capnp_message_free(reply)

      ! q2 reuses wire id 1 as a thirdPartyHosted vine.
      call rpc_call_begin(cconn, cap, 1_int64, 0, m, params, q2, e)
      call capnp_message_free(m)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      r = message_return_init(msg, e)
      call return_answer_id_set(r, q2, e)
      results = return_results_init(r, e)
      call payload_content_set(results, rpc_make_cap_ptr(m, 0), e)
      ctab = payload_cap_table_init(results, 1_int64, e)
      cd%p = capnp_list_get_struct(ctab, 0, e)
      call rpc_write_third_party_cap(cd, '10.1.0.5', 5005, 911_int64, 1_int64, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(cconn, e)
      call rpc_result_cap(cconn, q2, [integer ::], vine, e)
      call check_(error, e == CAPNP_OK .and. vine%id < -1_int64, &
                  'vine reuse: private handle assigned')
      if (allocated(error)) then
         call rpc_conn_close(cconn); call rpc_conn_close(sconn); return
      end if

      ! rpc_introduction_done must release wire id 1 (the vine), not 2 (pcap).
      call rpc_introduction_done(cconn, 911_int64, e)
      call px_poll_in(sconn%fd, 1000, readable, e)
      call check_(error, e == CAPNP_OK .and. readable, 'vine reuse: release arrives')
      if (allocated(error)) then
         call rpc_conn_close(cconn); call rpc_conn_close(sconn); return
      end if
      call rpc_recv_message(sconn%fd, reply, e)
      rmsg = message_read_root(reply, e)
      rel = message_release_get(rmsg, e)
      call check_(error, e == CAPNP_OK .and. &
                  message_which(rmsg) == MESSAGE_RELEASE_TAG .and. &
                  release_id_get(rel) == 1_int64 .and. &
                  release_reference_count_get(rel) == 1_int64, &
                  'vine reuse: releases vine wire id 1')
      call capnp_message_free(reply)

      ! Releasing pcap then releases wire id 2.
      call rpc_release_send(cconn, pcap, e)
      call rpc_recv_message(sconn%fd, reply, e)
      rmsg = message_read_root(reply, e)
      rel = message_release_get(rmsg, e)
      call check_(error, e == CAPNP_OK .and. &
                  message_which(rmsg) == MESSAGE_RELEASE_TAG .and. &
                  release_id_get(rel) == 2_int64 .and. &
                  release_reference_count_get(rel) == 1_int64, &
                  'vine reuse: pcap still releases wire id 2')
      call capnp_message_free(reply)
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_result_third_party_vine_reused_id

   !> Delayed rpc_result_cap returns each question's own import handle even
   !> after its wire id was resolved and reused by a later Return.
   subroutine t_delayed_result_cap_reused_id(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: boot
      type(rpc_cap_t) :: cap, c1, c2
      type(capnp_message_t), target :: m, reply
      type(message_t) :: msg, rmsg
      type(return_t) :: r
      type(resolve_t) :: rv
      type(payload_t) :: params, results
      type(cap_descriptor_t) :: cd
      type(capnp_ptr_t) :: ctab
      type(release_t) :: rel
      integer :: fa, fb, e
      integer(int64) :: qboot, q1, q2
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call px_socketpair(fa, fb, e)
      boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, boot)
      boot => null()
      call rpc_conn_init(cconn, fa)
      call rpc_bootstrap_send(cconn, cap, e)
      qboot = cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call rpc_result_cap(cconn, qboot, [integer ::], cap, e)

      ! q1 returns senderPromise(1); do not read rpc_result_cap yet.
      call rpc_call_begin(cconn, cap, 1_int64, 0, m, params, q1, e)
      call capnp_message_free(m)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      r = message_return_init(msg, e)
      call return_answer_id_set(r, q1, e)
      results = return_results_init(r, e)
      call payload_content_set(results, rpc_make_cap_ptr(m, 0), e)
      ctab = payload_cap_table_init(results, 1_int64, e)
      cd%p = capnp_list_get_struct(ctab, 0, e)
      call cap_descriptor_sender_promise_set(cd, 1_int64, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(cconn, e)

      ! Resolve 1 -> senderHosted(2), draining Release(1, 1).
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      rv = message_resolve_init(msg, e)
      call resolve_promise_id_set(rv, 1_int64, e)
      cd = resolve_cap_init(rv, e)
      call cap_descriptor_sender_hosted_set(cd, 2_int64, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(cconn, e)
      call rpc_recv_message(sconn%fd, reply, e)
      call capnp_message_free(reply)

      ! q2 reuses wire id 1 as senderHosted(1).
      call rpc_call_begin(cconn, cap, 1_int64, 0, m, params, q2, e)
      call capnp_message_free(m)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      r = message_return_init(msg, e)
      call return_answer_id_set(r, q2, e)
      results = return_results_init(r, e)
      call payload_content_set(results, rpc_make_cap_ptr(m, 0), e)
      ctab = payload_cap_table_init(results, 1_int64, e)
      cd%p = capnp_list_get_struct(ctab, 0, e)
      call cap_descriptor_sender_hosted_set(cd, 1_int64, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(cconn, e)

      ! Now extract both handles.
      call rpc_result_cap(cconn, q1, [integer ::], c1, e)
      call rpc_result_cap(cconn, q2, [integer ::], c2, e)
      call check_(error, c1%id == 1_int64 .and. c2%id < -1_int64, &
                  'delayed result cap: distinct handles preserved')
      if (allocated(error)) then
         call rpc_conn_close(cconn); call rpc_conn_close(sconn); return
      end if

      call rpc_release_send(cconn, c1, e)
      call rpc_recv_message(sconn%fd, reply, e)
      rmsg = message_read_root(reply, e)
      rel = message_release_get(rmsg, e)
      call check_(error, message_which(rmsg) == MESSAGE_RELEASE_TAG .and. &
                  release_id_get(rel) == 2_int64, &
                  'delayed result cap: c1 releases resolved target 2')
      call capnp_message_free(reply)

      call rpc_release_send(cconn, c2, e)
      call rpc_recv_message(sconn%fd, reply, e)
      rmsg = message_read_root(reply, e)
      rel = message_release_get(rmsg, e)
      call check_(error, message_which(rmsg) == MESSAGE_RELEASE_TAG .and. &
                  release_id_get(rel) == 1_int64, &
                  'delayed result cap: c2 releases reused wire id 1')
      call capnp_message_free(reply)
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_delayed_result_cap_reused_id

   !> A promise delivered twice owns one Resolve reference to its target.
   !> Releasing both promise handles must send one Release for the target,
   !> leaving a direct handle to that same target alive.
   subroutine t_resolve_multiref_release(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: boot
      type(rpc_cap_t) :: cap, p1, p2, direct
      type(capnp_message_t), target :: m, reply
      type(message_t) :: msg, rmsg
      type(return_t) :: r
      type(resolve_t) :: rv
      type(payload_t) :: params, results
      type(cap_descriptor_t) :: cd
      type(capnp_ptr_t) :: ctab
      type(release_t) :: rel
      integer :: fa, fb, e
      integer(int64) :: qboot, q1, q2, q3
      logical :: readable
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call px_socketpair(fa, fb, e)
      boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, boot)
      boot => null()
      call rpc_conn_init(cconn, fa)
      call rpc_bootstrap_send(cconn, cap, e)
      qboot = cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call rpc_result_cap(cconn, qboot, [integer ::], cap, e)

      ! Deliver senderPromise(1) twice (refs=2) and senderHosted(2) directly.
      call rpc_call_begin(cconn, cap, 1_int64, 0, m, params, q1, e)
      call capnp_message_free(m)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      r = message_return_init(msg, e)
      call return_answer_id_set(r, q1, e)
      results = return_results_init(r, e)
      call payload_content_set(results, rpc_make_cap_ptr(m, 0), e)
      ctab = payload_cap_table_init(results, 1_int64, e)
      cd%p = capnp_list_get_struct(ctab, 0, e)
      call cap_descriptor_sender_promise_set(cd, 1_int64, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(cconn, e)
      call rpc_result_cap(cconn, q1, [integer ::], p1, e)

      call rpc_call_begin(cconn, cap, 1_int64, 0, m, params, q2, e)
      call capnp_message_free(m)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      r = message_return_init(msg, e)
      call return_answer_id_set(r, q2, e)
      results = return_results_init(r, e)
      call payload_content_set(results, rpc_make_cap_ptr(m, 0), e)
      ctab = payload_cap_table_init(results, 1_int64, e)
      cd%p = capnp_list_get_struct(ctab, 0, e)
      call cap_descriptor_sender_promise_set(cd, 1_int64, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(cconn, e)
      call rpc_result_cap(cconn, q2, [integer ::], p2, e)

      call rpc_call_begin(cconn, cap, 1_int64, 0, m, params, q3, e)
      call capnp_message_free(m)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      r = message_return_init(msg, e)
      call return_answer_id_set(r, q3, e)
      results = return_results_init(r, e)
      call payload_content_set(results, rpc_make_cap_ptr(m, 0), e)
      ctab = payload_cap_table_init(results, 1_int64, e)
      cd%p = capnp_list_get_struct(ctab, 0, e)
      call cap_descriptor_sender_hosted_set(cd, 2_int64, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(cconn, e)
      call rpc_result_cap(cconn, q3, [integer ::], direct, e)

      ! Resolve 1 -> senderHosted(2); drains Release(1, 2).
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      rv = message_resolve_init(msg, e)
      call resolve_promise_id_set(rv, 1_int64, e)
      cd = resolve_cap_init(rv, e)
      call cap_descriptor_sender_hosted_set(cd, 2_int64, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(cconn, e)
      call rpc_recv_message(sconn%fd, reply, e)
      rmsg = message_read_root(reply, e)
      rel = message_release_get(rmsg, e)
      call check_(error, message_which(rmsg) == MESSAGE_RELEASE_TAG .and. &
                  release_id_get(rel) == 1_int64 .and. &
                  release_reference_count_get(rel) == 2_int64, &
                  'multiref resolve: drops both promise refs')
      call capnp_message_free(reply)
      if (allocated(error)) then
         call rpc_conn_close(cconn); call rpc_conn_close(sconn); return
      end if

      ! First promise handle release must not release target 2 yet.
      call rpc_release_send(cconn, p1, e)
      call px_poll_in(sconn%fd, 50, readable, e)
      call check_(error, e == CAPNP_OK .and. .not. readable, &
                  'multiref resolve: first handle keeps target alive')
      if (allocated(error)) then
         call rpc_conn_close(cconn); call rpc_conn_close(sconn); return
      end if

      ! Second promise handle release drops the one Resolve ref on 2.
      call rpc_release_send(cconn, p2, e)
      call rpc_recv_message(sconn%fd, reply, e)
      rmsg = message_read_root(reply, e)
      rel = message_release_get(rmsg, e)
      call check_(error, message_which(rmsg) == MESSAGE_RELEASE_TAG .and. &
                  release_id_get(rel) == 2_int64 .and. &
                  release_reference_count_get(rel) == 1_int64, &
                  'multiref resolve: last promise handle releases target')
      call capnp_message_free(reply)

      ! A redundant release of p2 must not touch direct's ref on 2.
      call rpc_release_send(cconn, p2, e)
      call px_poll_in(sconn%fd, 50, readable, e)
      call check_(error, e == CAPNP_OK .and. .not. readable, &
                  'multiref resolve: redundant release is ignored')
      if (allocated(error)) then
         call rpc_conn_close(cconn); call rpc_conn_close(sconn); return
      end if

      ! Releasing direct drops the final reference on 2.
      call rpc_release_send(cconn, direct, e)
      call rpc_recv_message(sconn%fd, reply, e)
      rmsg = message_read_root(reply, e)
      rel = message_release_get(rmsg, e)
      call check_(error, message_which(rmsg) == MESSAGE_RELEASE_TAG .and. &
                  release_id_get(rel) == 2_int64 .and. &
                  release_reference_count_get(rel) == 1_int64, &
                  'multiref resolve: direct handle still owns its ref')
      call capnp_message_free(reply)
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_resolve_multiref_release

   !> A senderLoopback Disembargo walking a non-struct field in a
   !> promisedAnswer must abort the connection rather than return an
   !> unhandled read error.
   subroutine t_disembargo_promised_bad_walk(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(reflect_srv_t), target :: rsrv
      type(rpc_server_t), pointer :: boot
      type(rpc_cap_t) :: cap
      type(capnp_message_t), target :: m, reply
      type(message_t) :: msg, rmsg
      type(payload_t) :: params
      type(disembargo_t) :: dis
      type(message_target_t) :: tgt
      type(promised_answer_t) :: pa
      type(promised_answer_op_t) :: op
      type(capnp_ptr_t) :: ops
      integer :: fa, fb, e
      integer(int64) :: qboot, qcall
      logical :: readable
      call bind_echo_srv_t(echo)
      call bind_reflect_srv_t(rsrv)
      call px_socketpair(fa, fb, e)
      boot => rsrv%rpc
      call rpc_conn_init(sconn, fb, boot)
      boot => null()
      call rpc_conn_init(cconn, fa)
      call rpc_bootstrap_send(cconn, cap, e)
      qboot = cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call rpc_result_cap(cconn, qboot, [integer ::], cap, e)
      call rpc_call_begin(cconn, cap, 1_int64, 0, m, params, qcall, e)
      call rpc_call_send(cconn, m, e)
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qcall, e)

      ! reflect_dispatch returns a bare cap pointer (non-struct content).
      ! Walking getPointerField(0) fails capnp_getp and must send Abort.
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      dis = message_disembargo_init(msg, e)
      call disembargo_context_sender_loopback_set(dis, 77_int64, e)
      tgt = disembargo_target_init(dis, e)
      pa = message_target_promised_answer_init(tgt, e)
      call promised_answer_question_id_set(pa, qcall, e)
      ops = promised_answer_transform_init(pa, 1_int64, e)
      op%p = capnp_list_get_struct(ops, 0, e)
      call promised_answer_op_get_pointer_field_set(op, 0, e)
      call rpc_send_message(cconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(sconn, e)
      call check_(error, .not. rpc_conn_alive(sconn), &
                  'bad loopback walk: server aborted connection')
      if (allocated(error)) then
         call rpc_conn_close(cconn); call rpc_conn_close(sconn); return
      end if
      call px_poll_in(cconn%fd, 1000, readable, e)
      call check_(error, e == CAPNP_OK .and. readable, &
                  'bad loopback walk: Abort arrives at peer')
      if (allocated(error)) then
         call rpc_conn_close(cconn); call rpc_conn_close(sconn); return
      end if
      call rpc_recv_message(cconn%fd, reply, e)
      rmsg = message_read_root(reply, e)
      call check_(error, e == CAPNP_OK .and. &
                  message_which(rmsg) == MESSAGE_ABORT_TAG, &
                  'bad loopback walk: peer receives Abort')
      call capnp_message_free(reply)
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_disembargo_promised_bad_walk

   !> Resolve releases the promise export. Finish after that must set
   !> releaseResultCaps false and Release the resolved capability once.
   !> releaseResultCaps true makes a C++ 1.4.0 peer abort with
   !> "Tried to release invalid export ID."
   subroutine t_finish_after_resolve(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: boot
      type(rpc_cap_t) :: cap, promised
      type(capnp_message_t), target :: m, reply
      type(message_t) :: msg, rmsg
      type(return_t) :: r
      type(resolve_t) :: rv
      type(payload_t) :: params, results
      type(cap_descriptor_t) :: cd
      type(capnp_ptr_t) :: ctab
      type(finish_t) :: fin
      type(release_t) :: rel
      integer :: fa, fb, e, nmsg
      integer(int64) :: qboot, q1
      logical :: readable, saw_finish, saw_target, saw_promise_again
      logical :: flag
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call px_socketpair(fa, fb, e)
      boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, boot)
      boot => null()
      call rpc_conn_init(cconn, fa)
      call rpc_bootstrap_send(cconn, cap, e)
      qboot = cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call rpc_result_cap(cconn, qboot, [integer ::], cap, e)

      call rpc_call_begin(cconn, cap, 1_int64, 0, m, params, q1, e)
      call capnp_message_free(m)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      r = message_return_init(msg, e)
      call return_answer_id_set(r, q1, e)
      results = return_results_init(r, e)
      call payload_content_set(results, rpc_make_cap_ptr(m, 0), e)
      ctab = payload_cap_table_init(results, 1_int64, e)
      cd%p = capnp_list_get_struct(ctab, 0, e)
      call cap_descriptor_sender_promise_set(cd, 4_int64, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(cconn, e)
      call rpc_result_cap(cconn, q1, [integer ::], promised, e)
      call check_(error, e == CAPNP_OK .and. promised%kind == RPC_CAP_IMPORT, &
                  'finish-after-resolve: promise cap')
      if (allocated(error)) then
         call rpc_conn_close(cconn); call rpc_conn_close(sconn); return
      end if

      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      rv = message_resolve_init(msg, e)
      call resolve_promise_id_set(rv, 4_int64, e)
      cd = resolve_cap_init(rv, e)
      call cap_descriptor_sender_hosted_set(cd, 5_int64, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(cconn, e)
      call rpc_recv_message(sconn%fd, reply, e)
      rmsg = message_read_root(reply, e)
      rel = message_release_get(rmsg, e)
      call check_(error, e == CAPNP_OK .and. &
                  message_which(rmsg) == MESSAGE_RELEASE_TAG .and. &
                  release_id_get(rel) == 4_int64 .and. &
                  release_reference_count_get(rel) == 1_int64, &
                  'finish-after-resolve: Resolve releases the promise')
      call capnp_message_free(reply)
      if (allocated(error)) then
         call rpc_conn_close(cconn); call rpc_conn_close(sconn); return
      end if

      call rpc_finish_send(cconn, q1, .false., e)
      call check_(error, e == CAPNP_OK .and. rpc_conn_alive(cconn), &
                  'finish-after-resolve: client stays up')
      saw_finish = .false.
      saw_target = .false.
      saw_promise_again = .false.
      flag = .true.
      do nmsg = 1, 4
         call px_poll_in(sconn%fd, 200, readable, e)
         if (e /= CAPNP_OK .or. .not. readable) exit
         call rpc_recv_message(sconn%fd, reply, e)
         if (e /= CAPNP_OK) exit
         rmsg = message_read_root(reply, e)
         if (message_which(rmsg) == MESSAGE_FINISH_TAG) then
            fin = message_finish_get(rmsg, e)
            saw_finish = e == CAPNP_OK .and. finish_question_id_get(fin) == q1
            if (saw_finish) flag = finish_release_result_caps_get(fin)
         else if (message_which(rmsg) == MESSAGE_RELEASE_TAG) then
            rel = message_release_get(rmsg, e)
            if (e == CAPNP_OK .and. release_id_get(rel) == 5_int64 .and. &
                release_reference_count_get(rel) == 1_int64) saw_target = .true.
            if (e == CAPNP_OK .and. release_id_get(rel) == 4_int64) &
               saw_promise_again = .true.
         end if
         call capnp_message_free(reply)
      end do
      call check_(error, saw_finish .and. .not. flag, &
                  'finish-after-resolve: releaseResultCaps is false')
      call check_(error, saw_target, &
                  'finish-after-resolve: Releases the resolved capability')
      call check_(error, .not. saw_promise_again, &
                  'finish-after-resolve: promise export is not released again')
      call check_(error, rpc_conn_alive(cconn), &
                  'finish-after-resolve: connection stays up')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_finish_after_resolve

   !> A client on `cconn` holding the scripted peer's bootstrap as `cap`.
   subroutine scripted_pair(cconn, sconn, srv, cap)
      type(rpc_conn_t), intent(inout), target :: cconn, sconn
      type(rpc_server_t), pointer, intent(in) :: srv
      type(rpc_cap_t), intent(out) :: cap
      type(rpc_server_t), pointer :: none
      integer :: fa, fb, e
      integer(int64) :: qboot
      call bind_echo_srv_t(echo)
      call px_socketpair(fa, fb, e)
      call rpc_conn_init(sconn, fb, srv)
      none => null()
      call rpc_conn_init(cconn, fa)
      call rpc_bootstrap_send(cconn, cap, e)
      qboot = cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call rpc_result_cap(cconn, qboot, [integer ::], cap, e)
   end subroutine scripted_pair

   !> Return `ncaps` results for `qid`, pointer field i holding cap i.
   !> Cap i is senderHosted `id0 + i`, except index `vine_at`, which is
   !> thirdPartyHosted with that id as its vine and `nonce`, and index
   !> `promise_at`, which is senderPromise.
   subroutine scripted_caps_return(cconn, sconn, qid, ncaps, vine_at, id0, nonce, promise_at)
      type(rpc_conn_t), intent(inout), target :: cconn, sconn
      integer(int64), intent(in) :: qid, id0, nonce
      integer, intent(in) :: ncaps, vine_at
      integer, intent(in), optional :: promise_at
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(return_t) :: r
      type(payload_t) :: results
      type(capnp_ptr_t) :: s, ctab
      type(cap_descriptor_t) :: cd
      integer :: i, e
      call bind_echo_srv_t(echo)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      r = message_return_init(msg, e)
      call return_answer_id_set(r, qid, e)
      results = return_results_init(r, e)
      s = capnp_new_struct(m, 0, ncaps, e)
      do i = 0, ncaps - 1
         call capnp_setp(s, i, rpc_make_cap_ptr(m, i), e)
      end do
      call payload_content_set(results, s, e)
      ctab = payload_cap_table_init(results, int(ncaps, int64), e)
      do i = 0, ncaps - 1
         cd%p = capnp_list_get_struct(ctab, i, e)
         if (i == vine_at) then
            call rpc_write_third_party_cap(cd, '10.1.0.4', 5004, nonce, id0 + i, e)
         else if (present(promise_at)) then
            if (i == promise_at) then
               call cap_descriptor_sender_promise_set(cd, id0 + i, e)
            else
               call cap_descriptor_sender_hosted_set(cd, id0 + i, e)
            end if
         else
            call cap_descriptor_sender_hosted_set(cd, id0 + i, e)
         end if
      end do
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(cconn, e)
   end subroutine scripted_caps_return

   !> Next frame the client sent, if any arrives within `ms`. For Finish
   !> `a` is the question and `b` is 1 when releaseResultCaps is set; for
   !> Release they are the id and the count.
   subroutine scripted_frame(sconn, ms, got, tag, a, b)
      type(rpc_conn_t), intent(inout), target :: sconn
      integer, intent(in) :: ms
      logical, intent(out) :: got
      integer, intent(out) :: tag
      integer(int64), intent(out) :: a, b
      type(capnp_message_t), target :: reply
      type(message_t) :: rmsg
      type(finish_t) :: fin
      type(release_t) :: rel
      integer :: e
      call bind_echo_srv_t(echo)
      got = .false.
      tag = -1
      a = -1_int64
      b = -1_int64
      call px_poll_in(sconn%fd, ms, got, e)
      if (e /= CAPNP_OK .or. .not. got) then
         got = .false.
         return
      end if
      call rpc_recv_message(sconn%fd, reply, e)
      if (e /= CAPNP_OK) then
         got = .false.
         return
      end if
      rmsg = message_read_root(reply, e)
      tag = message_which(rmsg)
      if (tag == MESSAGE_FINISH_TAG) then
         fin = message_finish_get(rmsg, e)
         a = finish_question_id_get(fin)
         b = merge(1_int64, 0_int64, finish_release_result_caps_get(fin))
      else if (tag == MESSAGE_RELEASE_TAG) then
         rel = message_release_get(rmsg, e)
         a = release_id_get(rel)
         b = release_reference_count_get(rel)
      end if
      call capnp_message_free(reply)
   end subroutine scripted_frame

   !> Two concurrent Returns name the same export: q1 as a thirdPartyHosted
   !> vine, q2 as senderHosted. Finish(q1) releasing its caps already
   !> returns q1's reference, so the pickup must not release q2's.
   subroutine t_vine_finish_shared_id(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: srv
      type(rpc_cap_t) :: cap, cap2
      type(capnp_message_t), target :: m
      type(payload_t) :: params
      integer(int64) :: q1, q2, a, b
      integer :: e, tag
      logical :: got
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      srv => local_echo%rpc
      call scripted_pair(cconn, sconn, srv, cap)
      call rpc_call_begin(cconn, cap, 1_int64, 0, m, params, q1, e)
      call capnp_message_free(m)
      call rpc_call_begin(cconn, cap, 1_int64, 0, m, params, q2, e)
      call capnp_message_free(m)
      call scripted_caps_return(cconn, sconn, q1, 1, 0, 81_int64, 911_int64)
      call scripted_caps_return(cconn, sconn, q2, 1, -1, 81_int64, 0_int64)
      call rpc_result_cap(cconn, q2, [0], cap2, e)
      call check_(error, e == CAPNP_OK .and. cap2%kind == RPC_CAP_IMPORT, &
                  'shared vine: second result cap')
      call rpc_finish_send(cconn, q1, .false., e)
      call scripted_frame(sconn, 1000, got, tag, a, b)
      call check_(error, got .and. tag == MESSAGE_FINISH_TAG .and. a == q1 .and. &
                  b == 1_int64, 'shared vine: Finish releases q1 results')
      call rpc_introduction_done(cconn, 911_int64, e)
      call check_(error, e == CAPNP_OK, 'shared vine: pickup after Finish succeeds')
      call scripted_frame(sconn, 50, got, tag, a, b)
      call check_(error, .not. got, 'shared vine: pickup after Finish sends no Release')
      call rpc_finish_send(cconn, q2, .true., e)
      call scripted_frame(sconn, 1000, got, tag, a, b)
      call rpc_release_send(cconn, cap2, e)
      call scripted_frame(sconn, 1000, got, tag, a, b)
      call check_(error, got .and. tag == MESSAGE_RELEASE_TAG .and. a == 81_int64 .and. &
                  b == 1_int64, 'shared vine: q2 releases its reference once')
      call check_(error, rpc_conn_alive(cconn), 'shared vine: connection stays up')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_vine_finish_shared_id

   !> The pickup comes first and releases q1's reference. A releasing
   !> Finish or cancellation of q1 must then leave that cap out.
   subroutine t_vine_done_shared_id_finish(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: srv
      type(rpc_cap_t) :: cap
      type(capnp_message_t), target :: m
      type(payload_t) :: params
      integer(int64) :: q1, q2, q3, q4, a, b
      integer :: e, tag
      logical :: got
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      srv => local_echo%rpc
      call scripted_pair(cconn, sconn, srv, cap)
      call rpc_call_begin(cconn, cap, 1_int64, 0, m, params, q1, e)
      call capnp_message_free(m)
      call rpc_call_begin(cconn, cap, 1_int64, 0, m, params, q2, e)
      call capnp_message_free(m)
      call scripted_caps_return(cconn, sconn, q1, 1, 0, 81_int64, 911_int64)
      call scripted_caps_return(cconn, sconn, q2, 1, -1, 81_int64, 0_int64)
      call rpc_introduction_done(cconn, 911_int64, e)
      call scripted_frame(sconn, 1000, got, tag, a, b)
      call check_(error, e == CAPNP_OK .and. got .and. tag == MESSAGE_RELEASE_TAG .and. &
                  a == 81_int64 .and. b == 1_int64, 'done first: pickup releases the vine')
      call rpc_finish_send(cconn, q1, .false., e)
      call scripted_frame(sconn, 1000, got, tag, a, b)
      call check_(error, got .and. tag == MESSAGE_FINISH_TAG .and. a == q1 .and. &
                  b == 0_int64, 'done first: Finish keeps q2 reference')
      call scripted_frame(sconn, 50, got, tag, a, b)
      call check_(error, .not. got, 'done first: Finish sends no second Release')
      call rpc_finish_send(cconn, q2, .false., e)
      call scripted_frame(sconn, 1000, got, tag, a, b)
      call check_(error, got .and. tag == MESSAGE_FINISH_TAG .and. a == q2 .and. &
                  b == 1_int64, 'done first: q2 Finish releases its result')

      call rpc_call_begin(cconn, cap, 1_int64, 0, m, params, q3, e)
      call capnp_message_free(m)
      call rpc_call_begin(cconn, cap, 1_int64, 0, m, params, q4, e)
      call capnp_message_free(m)
      call scripted_caps_return(cconn, sconn, q3, 1, 0, 82_int64, 912_int64)
      call scripted_caps_return(cconn, sconn, q4, 1, -1, 82_int64, 0_int64)
      call rpc_introduction_done(cconn, 912_int64, e)
      call scripted_frame(sconn, 1000, got, tag, a, b)
      call rpc_request_cancellation(cconn, q3, e)
      call scripted_frame(sconn, 1000, got, tag, a, b)
      call check_(error, e == CAPNP_OK .and. got .and. tag == MESSAGE_FINISH_TAG .and. &
                  a == q3 .and. b == 0_int64, 'done first: cancel keeps q4 reference')
      call check_(error, rpc_conn_alive(cconn), 'done first: connection stays up')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_vine_done_shared_id_finish

   !> A vine past the sixteenth result cap is tracked like any other: the
   !> pickup releases it through its handle, and the releasing Finish
   !> that follows releases only the other sixteen.
   subroutine t_vine_past_sixteen_caps(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: srv
      type(rpc_cap_t) :: cap, vine
      type(capnp_message_t), target :: m
      type(payload_t) :: params
      integer(int64) :: q, a, b
      integer :: e, tag, n, nrel
      logical :: got, saw_finish, saw_vine
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      srv => local_echo%rpc
      call scripted_pair(cconn, sconn, srv, cap)
      call rpc_call_begin(cconn, cap, 1_int64, 0, m, params, q, e)
      call capnp_message_free(m)
      call scripted_caps_return(cconn, sconn, q, 17, 16, 1_int64, 913_int64)
      call rpc_result_cap(cconn, q, [16], vine, e)
      call check_(error, e == CAPNP_OK .and. vine%kind == RPC_CAP_IMPORT .and. &
                  vine%id == 17_int64, 'cap 16: vine import')
      call rpc_introduction_done(cconn, 913_int64, e)
      call scripted_frame(sconn, 1000, got, tag, a, b)
      call check_(error, e == CAPNP_OK .and. got .and. tag == MESSAGE_RELEASE_TAG .and. &
                  a == 17_int64 .and. b == 1_int64, 'cap 16: pickup releases the vine')
      call rpc_finish_send(cconn, q, .false., e)
      saw_finish = .false.
      saw_vine = .false.
      nrel = 0
      do n = 1, 20
         call scripted_frame(sconn, 200, got, tag, a, b)
         if (.not. got) exit
         if (tag == MESSAGE_FINISH_TAG) saw_finish = a == q .and. b == 0_int64
         if (tag == MESSAGE_RELEASE_TAG) then
            nrel = nrel + 1
            if (a == 17_int64) saw_vine = .true.
         end if
      end do
      call check_(error, saw_finish, 'cap 16: Finish leaves the released vine out')
      call check_(error, nrel == 16 .and. .not. saw_vine, &
                  'cap 16: Finish releases the other sixteen once')
      call check_(error, rpc_conn_alive(cconn), 'cap 16: connection stays up')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_vine_past_sixteen_caps

   !> Promise `pid` from the scripted peer, with one call already sent
   !> through it, so a reflected resolution would need an embargo.
   subroutine scripted_called_promise(cconn, sconn, cap, pid, promised)
      type(rpc_conn_t), intent(inout), target :: cconn, sconn
      type(rpc_cap_t), intent(in) :: cap
      integer(int64), intent(in) :: pid
      type(rpc_cap_t), intent(out) :: promised
      type(capnp_message_t), target :: m
      type(payload_t) :: params
      integer(int64) :: q, qc, a, b
      integer :: e, tag
      logical :: got
      call bind_echo_srv_t(echo)
      call rpc_call_begin(cconn, cap, 1_int64, 0, m, params, q, e)
      call capnp_message_free(m)
      call scripted_caps_return(cconn, sconn, q, 1, -1, pid, 0_int64, promise_at=0)
      call rpc_result_cap(cconn, q, [0], promised, e)
      call rpc_finish_send(cconn, q, .true., e)
      call scripted_frame(sconn, 1000, got, tag, a, b)
      call rpc_call_begin(cconn, promised, 1_int64, 0, m, params, qc, e)
      call payload_content_set(params, capnp_new_struct(m, 0, 0, e), e)
      call rpc_call_send(cconn, m, e)
      call scripted_frame(sconn, 1000, got, tag, a, b)
   end subroutine scripted_called_promise

   subroutine scripted_resolve_receiver_hosted(cconn, sconn, pid, eid)
      type(rpc_conn_t), intent(inout), target :: cconn, sconn
      integer(int64), intent(in) :: pid, eid
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(resolve_t) :: rv
      type(cap_descriptor_t) :: cd
      integer :: e
      call bind_echo_srv_t(echo)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      rv = message_resolve_init(msg, e)
      call resolve_promise_id_set(rv, pid, e)
      cd = resolve_cap_init(rv, e)
      call cap_descriptor_receiver_hosted_set(cd, eid, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(cconn, e)
   end subroutine scripted_resolve_receiver_hosted

   !> A called promise that resolves to an export this vat does not have
   !> on the wire, missing or pin-only, is broken: C++ releases the promise
   !> and sends no Disembargo (rpc.c++ 1171-1181).
   subroutine t_resolve_invalid_receiver_hosted(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo, pinned_echo
      type(rpc_server_t), pointer :: srv
      type(rpc_cap_t) :: cap, promised
      type(capnp_message_t), target :: m
      type(payload_t) :: params
      integer(int64) :: qc, a, b
      integer :: e, tag
      logical :: got
      character(len=*), parameter :: why = "invalid 'receiverHosted' export ID"
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call bind_echo_srv_t(pinned_echo)
      srv => local_echo%rpc
      call scripted_pair(cconn, sconn, srv, cap)

      call scripted_called_promise(cconn, sconn, cap, 4_int64, promised)
      call scripted_resolve_receiver_hosted(cconn, sconn, 4_int64, 999_int64)
      call scripted_frame(sconn, 1000, got, tag, a, b)
      call check_(error, got .and. tag == MESSAGE_RELEASE_TAG .and. a == 4_int64 .and. &
                  b == 1_int64, 'invalid receiverHosted: promise released')
      call scripted_frame(sconn, 50, got, tag, a, b)
      call check_(error, .not. got, 'invalid receiverHosted: no Disembargo')
      call rpc_call_begin(cconn, promised, 1_int64, 0, m, params, qc, e)
      call check_(error, e == RPC_ERR_EXCEPTION .and. rpc_conn_reason(cconn) == why, &
                  'invalid receiverHosted: calls fail as broken')

      srv => pinned_echo%rpc
      cconn%exports(5)%used = .true.
      cconn%exports(5)%refcount = 0
      cconn%exports(5)%pins = 1
      call held_from_server(cconn%exports(5)%srv, srv)
      call scripted_called_promise(cconn, sconn, cap, 6_int64, promised)
      call scripted_resolve_receiver_hosted(cconn, sconn, 6_int64, 5_int64)
      call scripted_frame(sconn, 1000, got, tag, a, b)
      call check_(error, got .and. tag == MESSAGE_RELEASE_TAG .and. a == 6_int64 .and. &
                  b == 1_int64, 'pin-only receiverHosted: promise released')
      call scripted_frame(sconn, 50, got, tag, a, b)
      call check_(error, .not. got, 'pin-only receiverHosted: no Disembargo')
      call check_(error, cconn%exports(5)%pins == 1, &
                  'pin-only receiverHosted: export gains no pin')
      call check_(error, rpc_conn_alive(cconn), 'receiverHosted: connection stays up')
      cconn%exports(5)%used = .false.
      cconn%exports(5)%pins = 0
      call held_clear(cconn%exports(5)%srv)
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_resolve_invalid_receiver_hosted


   !> `cconn` hosts the echo bootstrap and holds two active answers for
   !> the peer `sconn`: `qboot`, whose content is the bootstrap cap with
   !> export id `eid`, and `qadder`, a struct holding an adder in ptr 0.
   subroutine ra_pair(cconn, sconn, srv, qboot, qadder, eid)
      type(rpc_conn_t), intent(inout), target :: cconn, sconn
      type(rpc_server_t), pointer, intent(in) :: srv
      integer(int64), intent(out) :: qboot, qadder, eid
      type(rpc_server_t), pointer :: none
      type(rpc_cap_t) :: boot
      type(capnp_message_t), target :: m
      type(payload_t) :: params
      integer :: fa, fb, e
      call bind_echo_srv_t(echo)
      call px_socketpair(fa, fb, e)
      call rpc_conn_init(cconn, fa, srv)
      none => null()
      call rpc_conn_init(sconn, fb)
      call rpc_bootstrap_send(sconn, boot, e)
      qboot = boot%id
      call rpc_pump_once(cconn, e)
      call rpc_wait(sconn, qboot, e)
      call rpc_result_cap(sconn, qboot, [integer ::], boot, e)
      eid = boot%id
      call rpc_call_begin(sconn, boot, ECHO_IFACE, 1, m, params, qadder, e)
      call payload_content_set(params, capnp_new_struct(m, 1, 0, e), e)
      call rpc_call_send(sconn, m, e)
      call rpc_pump_once(cconn, e)
      call rpc_wait(sconn, qadder, e)
   end subroutine ra_pair

   !> Promise `pid` on `cconn` with one call already sent through it.
   subroutine ra_called_promise(cconn, sconn, pid, promised)
      type(rpc_conn_t), intent(inout), target :: cconn, sconn
      integer(int64), intent(in) :: pid
      type(rpc_cap_t), intent(out) :: promised
      type(rpc_cap_t) :: base
      type(capnp_message_t), target :: m
      type(payload_t) :: params
      integer(int64) :: q, qc
      integer :: e
      call bind_echo_srv_t(echo)
      base = rpc_cap_t()
      base%kind = RPC_CAP_IMPORT
      base%id = 0_int64
      call inject_promise(sconn%fd, cconn, base, pid, q, e)
      call rpc_wait(cconn, q, e)
      call rpc_result_cap(cconn, q, [integer ::], promised, e)
      call rpc_call_begin(cconn, promised, ECHO_IFACE, 0, m, params, qc, e)
      call payload_content_set(params, capnp_new_struct(m, 1, 1, e), e)
      call rpc_call_send(cconn, m, e)
   end subroutine ra_called_promise

   !> Resolve `pid` to receiverAnswer `qid` walking pointer `fields`.
   !> A negative field is sent as a noop op.
   subroutine ra_resolve(cconn, sconn, pid, qid, fields)
      type(rpc_conn_t), intent(inout), target :: cconn, sconn
      integer(int64), intent(in) :: pid, qid
      integer, intent(in) :: fields(:)
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(resolve_t) :: rv
      type(cap_descriptor_t) :: cd
      type(promised_answer_t) :: pa
      type(promised_answer_op_t) :: op
      type(capnp_ptr_t) :: ops
      integer :: i, e
      call bind_echo_srv_t(echo)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      rv = message_resolve_init(msg, e)
      call resolve_promise_id_set(rv, pid, e)
      cd = resolve_cap_init(rv, e)
      pa = cap_descriptor_receiver_answer_init(cd, e)
      call promised_answer_question_id_set(pa, qid, e)
      ops = promised_answer_transform_init(pa, int(size(fields), int64), e)
      do i = 1, size(fields)
         op%p = capnp_list_get_struct(ops, i - 1, e)
         if (fields(i) < 0) then
            call promised_answer_op_noop_set(op, e)
         else
            call promised_answer_op_get_pointer_field_set(op, int(fields(i), int32), e)
         end if
      end do
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(cconn, e)
   end subroutine ra_resolve

   !> Drain what `cconn` sent to the raw peer socket: whether it released
   !> promise `pid` and whether it sent a Disembargo.
   subroutine ra_drain(sconn, pid, released, disembargo)
      type(rpc_conn_t), intent(inout), target :: sconn
      integer(int64), intent(in) :: pid
      logical, intent(out) :: released, disembargo
      integer(int64) :: a, b
      integer :: n, tag
      logical :: got
      call bind_echo_srv_t(echo)
      released = .false.
      disembargo = .false.
      do n = 1, 20
         call scripted_frame(sconn, 100, got, tag, a, b)
         if (.not. got) exit
         if (tag == MESSAGE_RELEASE_TAG .and. a == pid) released = .true.
         if (tag == MESSAGE_DISEMBARGO_TAG) disembargo = .true.
      end do
   end subroutine ra_drain

   !> receiverAnswer as C++ 1.4.0 reads it (rpc.c++ 1604-1624): a walk
   !> of a Call answer through a cap aborts with a schema mismatch, a
   !> walk to a null pointer gives a broken promise, any transform on a
   !> Bootstrap answer gives a broken promise (SingleCapPipeline,
   !> rpc.c++ 2915-2921), and an export the active answer still pins
   !> resolves as reflected even after its last Release.
   subroutine t_resolve_receiver_answer_walk(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: srv
      type(rpc_cap_t) :: promised, peer_boot
      type(capnp_message_t), target :: m
      type(payload_t) :: params
      integer(int64) :: qboot, qadder, eid, qc
      integer :: e
      logical :: released, disembargo
      character(len=*), parameter :: not_struct = "Schema mismatch: Message contains " // &
                                     "non-struct pointer where struct pointerwas expected."
      character(len=*), parameter :: bad_transform = 'Invalid pipeline transform.'
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      srv => local_echo%rpc

      call ra_pair(cconn, sconn, srv, qboot, qadder, eid)
      call ra_called_promise(cconn, sconn, 4_int64, promised)
      call ra_resolve(cconn, sconn, 4_int64, qadder, [0, 0])
      call check_(error, .not. rpc_conn_alive(cconn) .and. &
                  rpc_conn_reason(cconn) == not_struct, &
                  'receiverAnswer: walk through a cap aborts')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
      if (allocated(error)) return

      call ra_pair(cconn, sconn, srv, qboot, qadder, eid)
      call ra_called_promise(cconn, sconn, 4_int64, promised)
      call ra_resolve(cconn, sconn, 4_int64, qboot, [0])
      call ra_drain(sconn, 4_int64, released, disembargo)
      call check_(error, rpc_conn_alive(cconn) .and. released .and. .not. disembargo, &
                  'receiverAnswer: bootstrap field walk releases the promise')
      call rpc_call_begin(cconn, promised, ECHO_IFACE, 0, m, params, qc, e)
      call check_(error, e == RPC_ERR_EXCEPTION .and. &
                  rpc_conn_reason(cconn) == bad_transform, &
                  'receiverAnswer: bootstrap field walk breaks the promise')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
      if (allocated(error)) return

      call ra_pair(cconn, sconn, srv, qboot, qadder, eid)
      call ra_called_promise(cconn, sconn, 4_int64, promised)
      call ra_resolve(cconn, sconn, 4_int64, qboot, [-1])
      call ra_drain(sconn, 4_int64, released, disembargo)
      call check_(error, rpc_conn_alive(cconn) .and. released .and. .not. disembargo, &
                  'receiverAnswer: bootstrap noop releases the promise')
      call rpc_call_begin(cconn, promised, ECHO_IFACE, 0, m, params, qc, e)
      call check_(error, e == RPC_ERR_EXCEPTION .and. &
                  rpc_conn_reason(cconn) == bad_transform, &
                  'receiverAnswer: bootstrap noop breaks the promise')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
      if (allocated(error)) return

      call ra_pair(cconn, sconn, srv, qboot, qadder, eid)
      call ra_called_promise(cconn, sconn, 5_int64, promised)
      call ra_resolve(cconn, sconn, 5_int64, qadder, [5, 0])
      call ra_drain(sconn, 5_int64, released, disembargo)
      call check_(error, rpc_conn_alive(cconn) .and. released .and. .not. disembargo, &
                  'receiverAnswer: null walk releases the promise')
      call rpc_call_begin(cconn, promised, ECHO_IFACE, 0, m, params, qc, e)
      call check_(error, e == RPC_ERR_EXCEPTION .and. &
                  rpc_conn_reason(cconn) == 'Called null capability.', &
                  'receiverAnswer: null walk breaks the promise')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
      if (allocated(error)) return

      call ra_pair(cconn, sconn, srv, qboot, qadder, eid)
      peer_boot = rpc_cap_t()
      peer_boot%kind = RPC_CAP_IMPORT
      peer_boot%id = eid
      call rpc_release_send(sconn, peer_boot, e)
      call rpc_pump_once(cconn, e)
      call check_(error, cconn%exports(int(eid))%used .and. &
                  cconn%exports(int(eid))%refcount == 0, &
                  'receiverAnswer: answer pins the released export')
      call ra_called_promise(cconn, sconn, 6_int64, promised)
      call ra_resolve(cconn, sconn, 6_int64, qboot, [integer ::])
      call ra_drain(sconn, 6_int64, released, disembargo)
      call check_(error, rpc_conn_alive(cconn) .and. disembargo, &
                  'receiverAnswer: pinned export resolves as reflected')
      call rpc_call_begin(cconn, promised, ECHO_IFACE, 0, m, params, qc, e)
      call check_(error, e == CAPNP_OK, 'receiverAnswer: pinned export takes calls')
      if (e == CAPNP_OK) call capnp_message_free(m)
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_resolve_receiver_answer_walk

   !> A promise resolved to a pipelined cap of a pending local answer is
   !> reflected at Resolve time in C++ 1.4.0 (rpc.c++ 1170-1245): the
   !> Disembargo and Release go out before the answer returns. When the
   !> answer returns a local cap, calls wait for the embargo and then
   !> reach that cap. When it returns no caps, the promise breaks with
   !> "Called null capability.", including calls made while pending.
   subroutine t_resolve_pending_receiver_answer(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(pump_srv_t), target :: pumper
      type(rpc_server_t), pointer :: srv
      type(rpc_cap_t) :: promised
      integer(int64) :: qp, qc, emb
      integer :: e, mode, dis_at, rel_at, ret_at
      character(len=*), parameter :: null_cap = 'Called null capability.'

      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call bind_pump_srv_t(pumper)
      do mode = 1, 2
         call reset_pump(pumper)
         call bind_pump_srv_t(pumper)
         pumper%mode = mode
         srv => local_echo%rpc
         pumper%inner => srv
         call pa_pending_pair(cconn, sconn, pumper, promised, qp)
         pumper%probe = promised
         call ra_resolve(cconn, sconn, 4_int64, qp, [0])
         call ra_order(sconn, 4_int64, dis_at, rel_at, ret_at)
         call check_(error, rpc_conn_alive(cconn) .and. dis_at > 0 .and. &
                     rel_at > dis_at .and. ret_at > rel_at, &
                     'pending receiverAnswer: Disembargo and Release precede the Return')
         if (allocated(error)) exit
         call check_(error, pumper%probe_q >= 0_int64, &
                     'pending receiverAnswer: call while pending is accepted')
         if (allocated(error)) exit
         if (mode == 1) then
            call check_(error, .not. cconn%questions(int(pumper%probe_q))%returned, &
                        'pending receiverAnswer: call waits for the embargo')
            if (allocated(error)) exit
            emb = cconn%embargoes%id
            call ra_loopback(cconn, sconn, 4_int64, emb)
            call check_(error, rpc_conn_alive(cconn) .and. &
                        pa_i64(cconn, pumper%probe_q) == 42_int64, &
                        'pending receiverAnswer: call reaches the returned cap')
            if (allocated(error)) exit
            call pa_echo(cconn, promised, qc, e)
            call check_(error, e == CAPNP_OK .and. pa_i64(cconn, qc) == 42_int64, &
                        'pending receiverAnswer: later call reaches the returned cap')
         else
            call check_(error, cconn%questions(int(pumper%probe_q))%returned .and. &
                        pa_reason(cconn, pumper%probe_q) == null_cap, &
                        'pending receiverAnswer: capless answer fails the waiting call')
            if (allocated(error)) exit
            call pa_echo(cconn, promised, qc, e)
            call check_(error, e == RPC_ERR_EXCEPTION .and. &
                        rpc_conn_reason(cconn) == null_cap, &
                        'pending receiverAnswer: capless answer breaks the promise')
         end if
         if (allocated(error)) exit
         pumper%conn => null()
         call rpc_conn_close(cconn)
         call rpc_conn_close(sconn)
      end do
      pumper%conn => null()
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_resolve_pending_receiver_answer

   !> A call canceled while it waits on a pending receiverAnswer is
   !> dropped with its queued promise in C++ 1.4.0, so it never runs and
   !> never takes over the question id after the answer returns.
   subroutine t_cancel_call_on_pending_answer(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(pump_srv_t), target :: pumper
      type(rpc_server_t), pointer :: srv
      type(rpc_cap_t) :: promised
      integer(int64) :: qp, emb
      integer :: dis_at, rel_at, ret_at

      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call bind_pump_srv_t(pumper)
      call reset_pump(pumper)
      call bind_pump_srv_t(pumper)
      pumper%mode = 1
      pumper%cancel_probe = .true.
      srv => local_echo%rpc
      pumper%inner => srv
      call pa_pending_pair(cconn, sconn, pumper, promised, qp)
      pumper%probe = promised
      call ra_resolve(cconn, sconn, 4_int64, qp, [0])
      call ra_order(sconn, 4_int64, dis_at, rel_at, ret_at)
      call check_(error, rpc_conn_alive(cconn) .and. pumper%probe_q >= 0_int64 .and. &
                  ret_at > 0, 'canceled pending call: answer returned')
      if (.not. allocated(error)) then
         emb = cconn%embargoes%id
         call ra_loopback(cconn, sconn, 4_int64, emb)
         call check_(error, .not. cconn%questions(int(pumper%probe_q))%used .and. &
                     .not. cconn%questions(int(pumper%probe_q))%returned, &
                     'canceled pending call: never runs')
      end if
      pumper%conn => null()
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_cancel_call_on_pending_answer

   !> C++ 1.4.0 reads a pending answer in a continuation (QueuedPipeline),
   !> so a walk or pointer error there breaks the promise with the text
   !> the read threw (layout.c++ 2231-2246) and the connection stays up.
   subroutine t_resolve_pending_receiver_answer_errors(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(pump_srv_t), target :: pumper
      type(rpc_server_t), pointer :: srv
      type(rpc_cap_t) :: promised
      integer(int64) :: qp, qc
      integer :: e, k
      integer, parameter :: modes(3) = [2, 1, 3]
      character(len=*), parameter :: not_cap = 'Schema mismatch: Message contains ' // &
                                     'non-capability pointer where capability pointer was expected.'
      character(len=*), parameter :: not_struct = 'Schema mismatch: Message contains ' // &
                                     'non-struct pointer where struct pointerwas expected.'
      character(len=*), parameter :: bad_cap = 'Message contains invalid capability pointer.'
      character(len=120) :: want

      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call bind_pump_srv_t(pumper)
      do k = 1, 3
         call reset_pump(pumper)
         call bind_pump_srv_t(pumper)
         pumper%mode = modes(k)
         srv => local_echo%rpc
         pumper%inner => srv
         call pa_pending_pair(cconn, sconn, pumper, promised, qp)
         select case (k)
         case (1)
            call ra_resolve(cconn, sconn, 4_int64, qp, [integer ::])
            want = not_cap
         case (2)
            call ra_resolve(cconn, sconn, 4_int64, qp, [0, 0])
            want = not_struct
         case default
            call ra_resolve(cconn, sconn, 4_int64, qp, [0])
            want = bad_cap
         end select
         call pa_echo(cconn, promised, qc, e)
         call check_(error, rpc_conn_alive(cconn) .and. e == RPC_ERR_EXCEPTION .and. &
                     rpc_conn_reason(cconn) == trim(want), &
                     'pending receiverAnswer: read error breaks the promise: '//trim(want))
         pumper%conn => null()
         call rpc_conn_close(cconn)
         call rpc_conn_close(sconn)
         if (allocated(error)) return
      end do
   end subroutine t_resolve_pending_receiver_answer_errors

   !> `cconn` serves `pumper` to the raw peer `sconn`, holds promise 4
   !> with one call through it, and has the peer's call `qp` pending
   !> until the next message is pumped.
   subroutine pa_pending_pair(cconn, sconn, pumper, promised, qp)
      type(rpc_conn_t), intent(inout), target :: cconn, sconn
      type(pump_srv_t), intent(inout), target :: pumper
      type(rpc_cap_t), intent(out) :: promised
      integer(int64), intent(out) :: qp
      type(rpc_server_t), pointer :: srv, none
      type(rpc_cap_t) :: peer_boot
      type(capnp_message_t), target :: m
      type(payload_t) :: params
      integer(int64) :: qboot
      integer :: fa, fb, e
      call bind_echo_srv_t(echo)
      call bind_pump_srv_t(pumper)
      call px_socketpair(fa, fb, e)
      pumper%conn => cconn
      srv => pumper%rpc
      call rpc_conn_init(cconn, fa, srv)
      none => null()
      call rpc_conn_init(sconn, fb)
      call rpc_bootstrap_send(sconn, peer_boot, e)
      qboot = peer_boot%id
      call rpc_pump_once(cconn, e)
      call rpc_wait(sconn, qboot, e)
      call rpc_result_cap(sconn, qboot, [integer ::], peer_boot, e)
      call ra_called_promise(cconn, sconn, 4_int64, promised)
      call rpc_call_begin(sconn, peer_boot, ECHO_IFACE, 0, m, params, qp, e)
      call payload_content_set(params, capnp_new_struct(m, 1, 0, e), e)
      call rpc_call_send(sconn, m, e)
   end subroutine pa_pending_pair

   !> Positions, among frames `cconn` sent to the raw peer, of the first
   !> Disembargo, the Release of promise `pid`, and the first Return.
   subroutine ra_order(sconn, pid, dis_at, rel_at, ret_at)
      type(rpc_conn_t), intent(inout), target :: sconn
      integer(int64), intent(in) :: pid
      integer, intent(out) :: dis_at, rel_at, ret_at
      integer(int64) :: a, b
      integer :: n, tag
      logical :: got
      call bind_echo_srv_t(echo)
      dis_at = 0
      rel_at = 0
      ret_at = 0
      do n = 1, 20
         call scripted_frame(sconn, 100, got, tag, a, b)
         if (.not. got) exit
         if (tag == MESSAGE_DISEMBARGO_TAG .and. dis_at == 0) dis_at = n
         if (tag == MESSAGE_RELEASE_TAG .and. a == pid .and. rel_at == 0) rel_at = n
         if (tag == MESSAGE_RETURN_TAG .and. ret_at == 0) ret_at = n
      end do
   end subroutine ra_order

   !> Reflect embargo `emb` on promise `pid` back to `cconn`.
   subroutine ra_loopback(cconn, sconn, pid, emb)
      type(rpc_conn_t), intent(inout), target :: cconn, sconn
      integer(int64), intent(in) :: pid, emb
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(disembargo_t) :: d
      type(message_target_t) :: tgt
      integer :: e
      call bind_echo_srv_t(echo)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      d = message_disembargo_init(msg, e)
      call disembargo_context_receiver_loopback_set(d, emb, e)
      tgt = disembargo_target_init(d, e)
      call message_target_imported_cap_set(tgt, pid, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(cconn, e)
   end subroutine ra_loopback

   subroutine pa_echo(conn, cap, q, e)
      type(rpc_conn_t), intent(inout), target :: conn
      type(rpc_cap_t), intent(in) :: cap
      integer(int64), intent(out) :: q
      integer, intent(out) :: e
      type(capnp_message_t), target :: m
      type(payload_t) :: params
      type(capnp_ptr_t) :: s
      call bind_echo_srv_t(echo)
      call rpc_call_begin(conn, cap, ECHO_IFACE, 0, m, params, q, e)
      if (e /= CAPNP_OK) return
      s = capnp_new_struct(m, 1, 1, e)
      call capnp_set_i64(s, 0_int64, 21_int64, e)
      call capnp_set_text(s, 0, 'later', e)
      call payload_content_set(params, s, e)
      call rpc_call_send(conn, m, e)
   end subroutine pa_echo

   !> results.i64 of the returned question q, or -1.
   function pa_i64(conn, q) result(v)
      type(rpc_conn_t), intent(inout), target :: conn
      integer(int64), intent(in) :: q
      integer(int64) :: v
      type(capnp_ptr_t) :: content
      integer :: e
      call bind_echo_srv_t(echo)
      v = -1_int64
      if (q < 0_int64) return
      if (.not. conn%questions(int(q))%returned) return
      call rpc_result_content(conn, q, content, e)
      if (e == CAPNP_OK) v = capnp_get_i64(content, 0_int64)
   end function pa_i64

   !> Exception reason stored for the returned question q.
   function pa_reason(conn, q) result(txt)
      type(rpc_conn_t), intent(inout), target :: conn
      integer(int64), intent(in) :: q
      character(len=:), allocatable :: txt
      type(message_t) :: msg
      type(return_t) :: ret
      type(exception_t) :: ex
      integer :: e
      call bind_echo_srv_t(echo)
      txt = ''
      msg = message_read_root(conn%questions(int(q))%retmsg, e)
      if (e == CAPNP_OK) ret = message_return_get(msg, e)
      if (e /= CAPNP_OK) return
      if (return_which(ret) /= RETURN_EXCEPTION_TAG) return
      ex = return_exception_get(ret, e)
      if (e == CAPNP_OK) call exception_reason_get(ex, txt, e)
      if (.not. allocated(txt)) txt = ''
   end function pa_reason

   subroutine t_resolve_receiver_answer_reflected_caps(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: srv
      type(rpc_cap_t) :: promised
      type(message_t) :: msg
      type(return_t) :: ret
      type(payload_t) :: pl
      type(capnp_ptr_t) :: ctab
      type(cap_descriptor_t) :: cd
      type(rpc_cap_t) :: other
      integer(int64) :: qboot, qadder, eid, qc
      integer :: e
      logical :: released, disembargo

      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      srv => local_echo%rpc
      call ra_pair(cconn, sconn, srv, qboot, qadder, eid)
      msg = message_read_root(cconn%answers(int(qboot))%retmsg, e)
      if (e == CAPNP_OK) ret = message_return_get(msg, e)
      if (e == CAPNP_OK) pl = return_results_get(ret, e)
      if (e == CAPNP_OK) ctab = payload_cap_table_get(pl, e)
      if (e == CAPNP_OK) cd%p = capnp_list_get_struct(ctab, 0, e)
      if (e == CAPNP_OK) call cap_descriptor_sender_promise_set(cd, eid, e)
      call check_(error, e == CAPNP_OK, 'receiverAnswer: senderPromise prepared')
      if (.not. allocated(error)) then
         call ra_called_promise(cconn, sconn, 9_int64, promised)
         call ra_resolve(cconn, sconn, 9_int64, qboot, [integer ::])
         call ra_drain(sconn, 9_int64, released, disembargo)
         call check_(error, disembargo, 'receiverAnswer: senderPromise is reflected')
      end if
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
      if (allocated(error)) return

      ! receiverHosted in our own answer names our import, here promise
      ! 11 (rpc.c++ 1595-1616): reflected, then calls go to import 11.
      call ra_pair(cconn, sconn, srv, qboot, qadder, eid)
      msg = message_read_root(cconn%answers(int(qboot))%retmsg, e)
      if (e == CAPNP_OK) ret = message_return_get(msg, e)
      if (e == CAPNP_OK) pl = return_results_get(ret, e)
      if (e == CAPNP_OK) ctab = payload_cap_table_get(pl, e)
      if (e == CAPNP_OK) cd%p = capnp_list_get_struct(ctab, 0, e)
      if (e == CAPNP_OK) call cap_descriptor_receiver_hosted_set(cd, 11_int64, e)
      call check_(error, e == CAPNP_OK, 'receiverAnswer: receiverHosted prepared')
      if (.not. allocated(error)) then
         call ra_called_promise(cconn, sconn, 11_int64, other)
         call ra_called_promise(cconn, sconn, 10_int64, promised)
         call ra_drain(sconn, 10_int64, released, disembargo)
         call ra_resolve(cconn, sconn, 10_int64, qboot, [integer ::])
         call ra_drain(sconn, 10_int64, released, disembargo)
         call check_(error, rpc_conn_alive(cconn) .and. released .and. disembargo, &
                     'receiverAnswer: receiverHosted is reflected')
      end if
      if (.not. allocated(error)) then
         call pa_echo(cconn, promised, qc, e)
         call check_(error, e == CAPNP_OK .and. ra_next_call_target(sconn) == -1_int64, &
                     'receiverAnswer: receiverHosted call waits for the embargo')
      end if
      if (.not. allocated(error)) then
         call ra_loopback(cconn, sconn, 10_int64, cconn%embargoes%id)
         call check_(error, rpc_conn_alive(cconn) .and. &
                     ra_next_call_target(sconn) == 11_int64, &
                     'receiverAnswer: receiverHosted call goes to that import')
      end if
      if (.not. allocated(error)) then
         call pa_echo(cconn, promised, qc, e)
         call check_(error, e == CAPNP_OK .and. ra_next_call_target(sconn) == 11_int64, &
                     'receiverAnswer: later receiverHosted call goes to that import')
      end if
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
      if (allocated(error)) return

      ! An id that is none of our imports breaks the promise.
      call ra_pair(cconn, sconn, srv, qboot, qadder, eid)
      msg = message_read_root(cconn%answers(int(qboot))%retmsg, e)
      if (e == CAPNP_OK) ret = message_return_get(msg, e)
      if (e == CAPNP_OK) pl = return_results_get(ret, e)
      if (e == CAPNP_OK) ctab = payload_cap_table_get(pl, e)
      if (e == CAPNP_OK) cd%p = capnp_list_get_struct(ctab, 0, e)
      if (e == CAPNP_OK) call cap_descriptor_receiver_hosted_set(cd, 77_int64, e)
      if (e == CAPNP_OK) then
         call ra_called_promise(cconn, sconn, 10_int64, promised)
         call ra_resolve(cconn, sconn, 10_int64, qboot, [integer ::])
         call ra_drain(sconn, 10_int64, released, disembargo)
         call check_(error, rpc_conn_alive(cconn) .and. released .and. .not. disembargo, &
                     'receiverAnswer: unknown receiverHosted import releases the promise')
      end if
      if (.not. allocated(error)) then
         call pa_echo(cconn, promised, qc, e)
         call check_(error, e == RPC_ERR_EXCEPTION .and. &
                     rpc_conn_reason(cconn) == "invalid 'receiverHosted' export ID", &
                     'receiverAnswer: unknown receiverHosted import breaks the promise')
      end if
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_resolve_receiver_answer_reflected_caps

   !> Target import id of the next Call `cconn` sent to the raw peer, or
   !> -1 when no Call arrives.
   function ra_next_call_target(sconn) result(id)
      type(rpc_conn_t), intent(inout), target :: sconn
      integer(int64) :: id
      type(capnp_message_t), target :: reply
      type(message_t) :: rmsg
      type(call_t) :: c
      type(message_target_t) :: tgt
      logical :: got
      integer :: e, n
      call bind_echo_srv_t(echo)
      id = -1_int64
      do n = 1, 10
         call px_poll_in(sconn%fd, 100, got, e)
         if (e /= CAPNP_OK .or. .not. got) return
         call rpc_recv_message(sconn%fd, reply, e)
         if (e /= CAPNP_OK) return
         rmsg = message_read_root(reply, e)
         if (e == CAPNP_OK .and. message_which(rmsg) == MESSAGE_CALL_TAG) then
            c = message_call_get(rmsg, e)
            if (e == CAPNP_OK) tgt = call_target_get(c, e)
            if (e == CAPNP_OK) id = message_target_imported_cap_get(tgt)
            call capnp_message_free(reply)
            return
         end if
         call capnp_message_free(reply)
      end do
   end function ra_next_call_target

   !> A Call answer that returned an exception keeps its pipeline in
   !> C++ 1.4.0 (rpc.c++ 2533-2535), so a receiverAnswer to it, with
   !> or without a transform, breaks with that exception. The same holds
   !> when the exception arrives after the answer was pipelined.
   subroutine t_resolve_receiver_answer_exception(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(pump_srv_t), target :: pumper
      type(rpc_server_t), pointer :: srv, none
      type(rpc_cap_t) :: promised, peer_boot
      type(capnp_message_t), target :: m
      type(payload_t) :: params
      type(message_t) :: msg
      type(return_t) :: ret
      integer(int64) :: qboot, qadder, eid, qbad, qc
      integer :: e, fa, fb
      logical :: released, disembargo
      character(len=*), parameter :: raised = 'method raised error'

      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call bind_pump_srv_t(pumper)
      srv => local_echo%rpc
      call ra_pair(cconn, sconn, srv, qboot, qadder, eid)
      peer_boot = rpc_cap_t()
      peer_boot%kind = RPC_CAP_IMPORT
      peer_boot%id = eid
      call rpc_call_begin(sconn, peer_boot, ECHO_IFACE, 7, m, params, qbad, e)
      call payload_content_set(params, capnp_new_struct(m, 1, 0, e), e)
      call rpc_call_send(sconn, m, e)
      call rpc_pump_once(cconn, e)
      call rpc_wait(sconn, qbad, e)
      msg = message_read_root(cconn%answers(int(qbad))%retmsg, e)
      if (e == CAPNP_OK) ret = message_return_get(msg, e)
      call check_(error, e == CAPNP_OK .and. cconn%answers(int(qbad))%has_results, &
                  'receiverAnswer: the call answer is recorded')
      if (.not. allocated(error)) &
         call check_(error, return_which(ret) == RETURN_EXCEPTION_TAG, &
                     'receiverAnswer: the call answer returned an exception')
      if (.not. allocated(error)) then
         call ra_called_promise(cconn, sconn, 4_int64, promised)
         call ra_resolve(cconn, sconn, 4_int64, qbad, [integer ::])
         call ra_drain(sconn, 4_int64, released, disembargo)
         call check_(error, rpc_conn_alive(cconn) .and. released .and. .not. disembargo, &
                     'receiverAnswer: exception answer releases the promise')
         call rpc_call_begin(cconn, promised, ECHO_IFACE, 0, m, params, qc, e)
         call check_(error, e == RPC_ERR_EXCEPTION .and. rpc_conn_reason(cconn) == raised, &
                     'receiverAnswer: exception answer breaks with its reason')
      end if
      if (.not. allocated(error)) then
         call ra_called_promise(cconn, sconn, 5_int64, promised)
         call ra_resolve(cconn, sconn, 5_int64, qbad, [0])
         call ra_drain(sconn, 5_int64, released, disembargo)
         call check_(error, rpc_conn_alive(cconn) .and. released .and. .not. disembargo, &
                     'receiverAnswer: exception answer walk releases the promise')
         call rpc_call_begin(cconn, promised, ECHO_IFACE, 0, m, params, qc, e)
         call check_(error, e == RPC_ERR_EXCEPTION .and. rpc_conn_reason(cconn) == raised, &
                     'receiverAnswer: exception answer walk breaks with its reason')
      end if
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
      if (allocated(error)) return

      call px_socketpair(fa, fb, e)
      pumper%conn => cconn
      srv => pumper%rpc
      call rpc_conn_init(cconn, fa, srv)
      none => null()
      call rpc_conn_init(sconn, fb)
      call rpc_bootstrap_send(sconn, peer_boot, e)
      qboot = peer_boot%id
      call rpc_pump_once(cconn, e)
      call rpc_wait(sconn, qboot, e)
      call rpc_result_cap(sconn, qboot, [integer ::], peer_boot, e)
      call ra_called_promise(cconn, sconn, 4_int64, promised)
      call rpc_call_begin(sconn, peer_boot, ECHO_IFACE, 0, m, params, qbad, e)
      call payload_content_set(params, capnp_new_struct(m, 1, 0, e), e)
      call rpc_call_send(sconn, m, e)
      call ra_resolve(cconn, sconn, 4_int64, qbad, [integer ::])
      call ra_drain(sconn, 4_int64, released, disembargo)
      call check_(error, rpc_conn_alive(cconn) .and. released .and. disembargo, &
                  'receiverAnswer: pending exception embargoes and releases the promise')
      call rpc_call_begin(cconn, promised, ECHO_IFACE, 0, m, params, qc, e)
      call check_(error, e == RPC_ERR_EXCEPTION .and. rpc_conn_reason(cconn) == raised, &
                  'receiverAnswer: pending exception breaks with its reason')
      pumper%conn => null()
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_resolve_receiver_answer_exception

   !> A returned answer is read as it stands (rpc.c++ PostReturnRpcPipeline),
   !> so a walk that ends on a cap pointer past the end of the cap table
   !> aborts the way layout.c++ 2243 does.
   subroutine t_resolve_receiver_answer_bad_cap_index(error)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: srv
      type(rpc_cap_t) :: promised
      type(message_t) :: msg
      type(return_t) :: ret
      type(payload_t) :: pl
      type(capnp_ptr_t) :: content, cap
      integer(int64) :: qboot, qadder, eid, slot
      integer :: e

      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      srv => local_echo%rpc
      call ra_pair(cconn, sconn, srv, qboot, qadder, eid)
      msg = message_read_root(cconn%answers(int(qadder))%retmsg, e)
      if (e == CAPNP_OK) ret = message_return_get(msg, e)
      if (e == CAPNP_OK) pl = return_results_get(ret, e)
      if (e == CAPNP_OK) content = payload_content_get(pl, e)
      if (e == CAPNP_OK) then
         slot = content%off + int(content%dwords, int64)*8_int64
         call capnp_message_table(cconn%answers(int(qadder))%retmsg, capnp__s1)
         call capnp_seg_view(capnp__s1(content%seg), capnp__sb1, &
            cconn%answers(int(qadder))%retmsg)
         capnp__sb1(slot:slot + 7) = &
            transfer(3_int64 + shiftl(5_int64, 32), [0_int8])
         cap = capnp_getp(content, 0, e)
      end if
      call check_(error, e == CAPNP_OK .and. cap%kind == CAPNP_PK_CAP .and. &
                  cap%capidx == 5_int64, 'receiverAnswer: cap index moved past the table')
      if (.not. allocated(error)) then
         call ra_called_promise(cconn, sconn, 4_int64, promised)
         call ra_resolve(cconn, sconn, 4_int64, qadder, [0])
         call check_(error, .not. rpc_conn_alive(cconn) .and. &
                     rpc_conn_reason(cconn) == 'Message contains invalid capability pointer.', &
                     'receiverAnswer: invalid cap index aborts')
      end if
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_resolve_receiver_answer_bad_cap_index

   !> Send a raw Finish for `qid` from the peer socket of `sconn`.
   subroutine raw_finish(cconn, sconn, qid, release)
      type(rpc_conn_t), intent(inout), target :: cconn, sconn
      integer(int64), intent(in) :: qid
      logical, intent(in) :: release
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(finish_t) :: f
      integer :: e
      call bind_echo_srv_t(echo)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      f = message_finish_init(msg, e)
      call finish_question_id_set(f, qid, e)
      call finish_release_result_caps_set(f, release, e)
      call finish_require_early_cancellation_workaround_set(f, .false., e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(cconn, e)
   end subroutine raw_finish

   !> Finish with releaseResultCaps releases each result export once
   !> (rpc.c++ releaseExports). An export the peer already released to
   !> zero is gone from the C++ table even though the answer pipeline
   !> still refers to it, so that release aborts.
   subroutine t_finish_released_result_export(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: srv
      type(rpc_cap_t) :: peer_boot
      integer(int64) :: qboot, qadder, eid
      integer :: e

      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      srv => local_echo%rpc
      call ra_pair(cconn, sconn, srv, qboot, qadder, eid)
      call raw_finish(cconn, sconn, qadder, .true.)
      call check_(error, rpc_conn_alive(cconn) .and. .not. cconn%answers(int(qadder))%used, &
                  'finish: releasing live result exports is accepted')
      if (.not. allocated(error)) then
         peer_boot = rpc_cap_t()
         peer_boot%kind = RPC_CAP_IMPORT
         peer_boot%id = eid
         call rpc_release_send(sconn, peer_boot, e)
         call rpc_pump_once(cconn, e)
         call check_(error, rpc_conn_alive(cconn) .and. cconn%exports(int(eid))%used .and. &
                     cconn%exports(int(eid))%refcount == 0, &
                     'finish: the answer pins the released export')
      end if
      if (.not. allocated(error)) then
         call raw_finish(cconn, sconn, qboot, .true.)
         call check_(error, .not. rpc_conn_alive(cconn) .and. &
                     rpc_conn_reason(cconn) == 'Tried to release invalid export ID.', &
                     'finish: releasing a released result export aborts')
      end if
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_finish_released_result_export

   !> A receiverAnswer naming an answer id this vat never issued, in the
   !> overflow range where no slot exists, is a broken capability and the
   !> promise is released (rpc.c++ 1606-1627).
   subroutine t_resolve_unknown_receiver_answer(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: srv
      type(rpc_cap_t) :: promised
      type(capnp_message_t), target :: m
      type(payload_t) :: params
      integer(int64) :: qboot, qadder, eid, qc
      integer :: e
      logical :: released, disembargo

      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      srv => local_echo%rpc
      call ra_pair(cconn, sconn, srv, qboot, qadder, eid)
      call ra_called_promise(cconn, sconn, 4_int64, promised)
      call ra_resolve(cconn, sconn, 4_int64, 700_int64, [-1, 0])
      call ra_drain(sconn, 4_int64, released, disembargo)
      call check_(error, rpc_conn_alive(cconn) .and. released .and. .not. disembargo, &
                  'receiverAnswer: unknown answer releases the promise')
      call rpc_call_begin(cconn, promised, ECHO_IFACE, 0, m, params, qc, e)
      call check_(error, e == RPC_ERR_EXCEPTION .and. &
                  rpc_conn_reason(cconn) == "invalid 'receiverAnswer'", &
                  'receiverAnswer: unknown answer breaks the promise')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_resolve_unknown_receiver_answer

   !> C++ 1.4.0 reads a Resolve's descriptor before it looks up the
   !> promise, so a receiverAnswer into a returned answer that fails to
   !> read aborts even when the promise id is unknown.
   subroutine t_resolve_unknown_promise_reads_answer(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: srv
      integer(int64) :: qboot, qadder, eid

      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      srv => local_echo%rpc
      call ra_pair(cconn, sconn, srv, qboot, qadder, eid)
      call ra_resolve(cconn, sconn, 900_int64, qadder, [1])
      call check_(error, rpc_conn_alive(cconn), &
                  'unknown promise: receiverAnswer to a null field is dropped')
      call ra_resolve(cconn, sconn, 901_int64, 700_int64, [0, 0])
      call check_(error, rpc_conn_alive(cconn), &
                  'unknown promise: receiverAnswer to an unknown answer is dropped')
      call ra_resolve(cconn, sconn, 902_int64, qadder, [0, 0])
      call check_(error, .not. rpc_conn_alive(cconn) .and. rpc_conn_reason(cconn) == &
                  'Schema mismatch: Message contains non-struct pointer where ' // &
                  'struct pointerwas expected.', &
                  'unknown promise: receiverAnswer read error aborts')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_resolve_unknown_promise_reads_answer

   !> Raw Call from the peer socket of `sconn` on promisedAnswer `qid`
   !> walking `fields` (negative is noop). Returns the Return's outcome.
   subroutine pa_call(cconn, sconn, cq, qid, fields, is_exception, reason)
      type(rpc_conn_t), intent(inout), target :: cconn, sconn
      integer(int64), intent(in) :: cq, qid
      integer, intent(in) :: fields(:)
      logical, intent(out) :: is_exception
      character(len=:), allocatable, intent(out) :: reason
      logical :: got
      integer :: e
      call bind_echo_srv_t(echo)
      call pa_send(sconn, cq, qid, fields)
      call rpc_pump_once(cconn, e)
      call pa_await(sconn, cq, got, is_exception, reason)
   end subroutine pa_call

   !> Send that Call without pumping `cconn`.
   subroutine pa_send(sconn, cq, qid, fields)
      type(rpc_conn_t), intent(inout), target :: sconn
      integer(int64), intent(in) :: cq, qid
      integer, intent(in) :: fields(:)
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(call_t) :: c
      type(message_target_t) :: tgt
      type(promised_answer_t) :: pa
      type(promised_answer_op_t) :: op
      type(capnp_ptr_t) :: ops
      type(payload_t) :: params
      integer :: i, e
      call bind_echo_srv_t(echo)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      c = message_call_init(msg, e)
      call call_question_id_set(c, cq, e)
      call call_interface_id_set(c, ECHO_IFACE, e)
      call call_method_id_set(c, 0_int32, e)
      tgt = call_target_init(c, e)
      pa = message_target_promised_answer_init(tgt, e)
      call promised_answer_question_id_set(pa, qid, e)
      ops = promised_answer_transform_init(pa, int(size(fields), int64), e)
      do i = 1, size(fields)
         op%p = capnp_list_get_struct(ops, i - 1, e)
         if (fields(i) < 0) then
            call promised_answer_op_noop_set(op, e)
         else
            call promised_answer_op_get_pointer_field_set(op, int(fields(i), int32), e)
         end if
      end do
      params = call_params_init(c, e)
      call payload_content_set(params, capnp_new_struct(m, 1, 1, e), e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
   end subroutine pa_send

   !> Read frames on the raw peer socket until the Return for answer
   !> `cq`; `got` is false when none arrives.
   subroutine pa_await(sconn, cq, got, is_exception, reason, tag)
      type(rpc_conn_t), intent(inout), target :: sconn
      integer(int64), intent(in) :: cq
      logical, intent(out) :: got, is_exception
      character(len=:), allocatable, intent(out) :: reason
      integer, intent(out), optional :: tag
      type(capnp_message_t), target :: reply
      type(message_t) :: msg
      type(return_t) :: r
      type(exception_t) :: ex
      logical :: ready
      integer :: n, e
      call bind_echo_srv_t(echo)
      got = .false.
      is_exception = .false.
      reason = ''
      do n = 1, 20
         call px_poll_in(sconn%fd, 100, ready, e)
         if (e /= CAPNP_OK .or. .not. ready) return
         call rpc_recv_message(sconn%fd, reply, e)
         if (e /= CAPNP_OK) return
         msg = message_read_root(reply, e)
         if (e == CAPNP_OK .and. message_which(msg) == MESSAGE_RETURN_TAG) then
            r = message_return_get(msg, e)
            if (return_answer_id_get(r) == cq) then
               got = .true.
               if (present(tag)) tag = return_which(r)
               if (return_which(r) == RETURN_EXCEPTION_TAG) then
                  is_exception = .true.
                  ex = return_exception_get(r, e)
                  call exception_reason_get(ex, reason, e)
               end if
               call capnp_message_free(reply)
               return
            end if
         end if
         call capnp_message_free(reply)
      end do
   end subroutine pa_await

   !> A Bootstrap answer's pipeline is its one capability, so a call
   !> through any transform on it, noop included, fails with "Invalid
   !> pipeline transform." (rpc.c++ 2915-2921, 3108-3125).
   subroutine t_call_bootstrap_answer_transform(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: srv
      integer(int64) :: qboot, qadder, eid
      logical :: is_exception
      character(len=:), allocatable :: reason

      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      srv => local_echo%rpc
      call ra_pair(cconn, sconn, srv, qboot, qadder, eid)
      call pa_call(cconn, sconn, 30_int64, qboot, [integer ::], is_exception, reason)
      call check_(error, .not. is_exception, 'bootstrap answer: empty transform is called')
      call pa_call(cconn, sconn, 31_int64, qboot, [-1], is_exception, reason)
      call check_(error, is_exception .and. reason == 'Invalid pipeline transform.', &
                  'bootstrap answer: noop transform fails')
      call pa_call(cconn, sconn, 32_int64, qboot, [0], is_exception, reason)
      call check_(error, is_exception .and. reason == 'Invalid pipeline transform.', &
                  'bootstrap answer: field transform fails')
      call check_(error, rpc_conn_alive(cconn), 'bootstrap answer: connection stays up')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_call_bootstrap_answer_transform

   !> A promisedAnswer Call reads the answer's pipeline (rpc.c++
   !> 3108-3129). A missing, finished or capless answer has none, an
   !> exception answer keeps one that fails with its reason, and a
   !> returned answer is read on the spot, so a schema error aborts.
   subroutine t_call_promised_answer_outcomes(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: srv
      type(rpc_cap_t) :: boot
      type(capnp_message_t), target :: m
      type(payload_t) :: params
      integer(int64) :: qboot, qadder, eid, qcapless, qexc
      integer :: e
      logical :: is_exception
      character(len=:), allocatable :: reason
      character(len=*), parameter :: closed = 'Pipeline call on a request that ' // &
                                     'returned no capabilities or was already closed.'

      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      srv => local_echo%rpc
      call ra_pair(cconn, sconn, srv, qboot, qadder, eid)
      boot = rpc_cap_t()
      boot%kind = RPC_CAP_IMPORT
      boot%id = eid
      call pa_call(cconn, sconn, 30_int64, qadder, [0], is_exception, reason)
      call check_(error, .not. is_exception, 'promisedAnswer: returned cap is called')
      call pa_call(cconn, sconn, 31_int64, 700_int64, [0], is_exception, reason)
      call check_(error, is_exception .and. reason == closed, &
                  'promisedAnswer: unknown answer has no pipeline')
      call pa_call(cconn, sconn, 32_int64, qadder, [1], is_exception, reason)
      call check_(error, is_exception .and. reason == 'Called null capability.', &
                  'promisedAnswer: null field is a null capability')

      call rpc_call_begin(sconn, boot, ECHO_IFACE, 0, m, params, qcapless, e)
      call payload_content_set(params, capnp_new_struct(m, 1, 1, e), e)
      call rpc_call_send(sconn, m, e)
      call rpc_pump_once(cconn, e)
      call rpc_wait(sconn, qcapless, e)
      call pa_call(cconn, sconn, 33_int64, qcapless, [0], is_exception, reason)
      call check_(error, is_exception .and. reason == closed, &
                  'promisedAnswer: capless answer has no pipeline')

      call rpc_call_begin(sconn, boot, ECHO_IFACE, 9, m, params, qexc, e)
      call payload_content_set(params, capnp_new_struct(m, 1, 1, e), e)
      call rpc_call_send(sconn, m, e)
      call rpc_pump_once(cconn, e)
      call rpc_wait(sconn, qexc, e)
      call pa_call(cconn, sconn, 34_int64, qexc, [0], is_exception, reason)
      call check_(error, is_exception .and. reason == 'method raised error', &
                  'promisedAnswer: exception answer fails with its reason')
      call pa_call(cconn, sconn, 35_int64, qexc, [integer ::], is_exception, reason)
      call check_(error, is_exception .and. reason == 'method raised error', &
                  'promisedAnswer: exception answer fails without a transform')

      call rpc_finish_send(sconn, qadder, .true., e)
      call rpc_pump_once(cconn, e)
      call pa_call(cconn, sconn, 36_int64, qadder, [0], is_exception, reason)
      call check_(error, is_exception .and. reason == closed, &
                  'promisedAnswer: finished answer has no pipeline')
      call check_(error, rpc_conn_alive(cconn), 'promisedAnswer: connection stays up')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
      if (allocated(error)) return

      call ra_pair(cconn, sconn, srv, qboot, qadder, eid)
      call pa_call(cconn, sconn, 30_int64, qadder, [0, 0], is_exception, reason)
      call check_(error, .not. rpc_conn_alive(cconn) .and. rpc_conn_reason(cconn) == &
                  'Schema mismatch: Message contains non-struct pointer where ' // &
                  'struct pointerwas expected.', &
                  'promisedAnswer: walk through a capability aborts')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_call_promised_answer_outcomes

   !> Next frame on a raw peer socket, or ok = .false. after 200 ms.
   subroutine raw_next(fd, reply, msg, ok)
      integer, intent(in) :: fd
      type(capnp_message_t), intent(inout), target :: reply
      type(message_t), intent(out) :: msg
      logical, intent(out) :: ok
      logical :: ready
      integer :: e
      call bind_echo_srv_t(echo)
      ok = .false.
      call px_poll_in(fd, 200, ready, e)
      if (e /= CAPNP_OK .or. .not. ready) return
      call rpc_recv_message(fd, reply, e)
      if (e /= CAPNP_OK) return
      msg = message_read_root(reply, e)
      ok = e == CAPNP_OK
   end subroutine raw_next

   !> A pipelined call that lands on a capability the caller hosts goes
   !> back to the caller as a tail call (rpc.c++ directTailCall): a Call
   !> with sendResultsTo.yourself, then Return.takeFromOtherQuestion.
   !> That question is finished once its Return and the answer's Finish
   !> are both in.
   subroutine t_pipelined_call_to_import_is_forwarded(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(peer_cap_srv_t), target :: local_peer_cap
      type(rpc_server_t), pointer :: srv
      type(capnp_message_t), target :: reply, m
      type(message_t) :: msg
      type(call_t) :: c
      type(message_target_t) :: tgt
      type(return_t) :: r
      type(finish_t) :: f
      integer(int64) :: qboot, qadder, eid, tq
      integer :: e
      logical :: ok, forwarded, took

      call bind_echo_srv_t(echo)
      call bind_peer_cap_srv_t(local_peer_cap)
      local_peer_cap%peer_id = 77_int64
      srv => local_peer_cap%rpc
      call ra_pair(cconn, sconn, srv, qboot, qadder, eid)
      call pa_send(sconn, 30_int64, qadder, [0])
      call rpc_pump_once(cconn, e)
      forwarded = .false.
      tq = -1_int64
      call raw_next(sconn%fd, reply, msg, ok)
      if (ok .and. message_which(msg) == MESSAGE_CALL_TAG) then
         c = message_call_get(msg, e)
         tgt = call_target_get(c, e)
         tq = call_question_id_get(c)
         forwarded = message_target_which(tgt) == MESSAGE_TARGET_IMPORTED_CAP_TAG .and. &
                     call_send_results_to_which(c) == CALL_SEND_RESULTS_TO_YOURSELF_TAG .and. &
                     call_interface_id_get(c) == ECHO_IFACE .and. call_method_id_get(c) == 0
         if (forwarded) forwarded = message_target_imported_cap_get(tgt) == 77_int64
      end if
      call capnp_message_free(reply)
      call check_(error, forwarded, 'forward: the call goes back to the peer')
      if (allocated(error)) return
      took = .false.
      call raw_next(sconn%fd, reply, msg, ok)
      if (ok .and. message_which(msg) == MESSAGE_RETURN_TAG) then
         r = message_return_get(msg, e)
         took = return_answer_id_get(r) == 30_int64 .and. &
                return_which(r) == RETURN_TAKE_FROM_OTHER_QUESTION_TAG
         if (took) took = return_take_from_other_question_get(r) == tq
      end if
      call capnp_message_free(reply)
      call check_(error, took, 'forward: the answer takes the forwarded results')
      if (allocated(error)) return

      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      r = message_return_init(msg, e)
      call return_answer_id_set(r, tq, e)
      call return_results_sent_elsewhere_set(r, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(cconn, e)
      call raw_next(sconn%fd, reply, msg, ok)
      call capnp_message_free(reply)
      call check_(error, .not. ok, 'forward: no Finish while the answer is live')

      call pa_send(sconn, 31_int64, 30_int64, [integer ::])
      call rpc_pump_once(cconn, e)
      forwarded = .false.
      call raw_next(sconn%fd, reply, msg, ok)
      if (ok .and. message_which(msg) == MESSAGE_CALL_TAG) then
         c = message_call_get(msg, e)
         tgt = call_target_get(c, e)
         forwarded = message_target_which(tgt) == MESSAGE_TARGET_PROMISED_ANSWER_TAG .and. &
                     call_send_results_to_which(c) == CALL_SEND_RESULTS_TO_YOURSELF_TAG
         if (forwarded) then
            block
               type(promised_answer_t) :: pa
               pa = message_target_promised_answer_get(tgt, e)
               forwarded = promised_answer_question_id_get(pa) == tq
            end block
         end if
      end if
      call capnp_message_free(reply)
      call raw_next(sconn%fd, reply, msg, ok)
      took = .false.
      if (ok .and. message_which(msg) == MESSAGE_RETURN_TAG) then
         r = message_return_get(msg, e)
         took = return_answer_id_get(r) == 31_int64 .and. &
                return_which(r) == RETURN_TAKE_FROM_OTHER_QUESTION_TAG
      end if
      call capnp_message_free(reply)
      call check_(error, forwarded .and. took, &
                  'forward: a call on the forwarded answer pipelines on its question')

      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      f = message_finish_init(msg, e)
      call finish_question_id_set(f, 30_int64, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(cconn, e)
      ok = .false.
      call raw_next(sconn%fd, msg=msg, reply=reply, ok=took)
      if (took .and. message_which(msg) == MESSAGE_FINISH_TAG) then
         f = message_finish_get(msg, e)
         ok = finish_question_id_get(f) == tq .and. .not. finish_release_result_caps_get(f)
      end if
      call capnp_message_free(reply)
      call check_(error, ok, 'forward: the answer Finish finishes the forwarded question')
      call check_(error, rpc_conn_alive(cconn), 'forward: connection stays up')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_pipelined_call_to_import_is_forwarded

   !> A promise resolved through our answer to receiverAnswer(q, ops) in
   !> our own Return becomes the pipeline of our question q. It is
   !> reflected like a receiverHosted entry, and once the embargo lifts
   !> calls go to the peer as promisedAnswer(q, ops).
   subroutine t_resolve_to_own_receiver_answer(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(own_pipeline_srv_t), target :: local_pipe
      type(rpc_server_t), pointer :: srv
      type(rpc_cap_t) :: promised
      type(capnp_message_t), target :: reply
      type(message_t) :: msg
      type(call_t) :: c
      type(message_target_t) :: tgt
      type(promised_answer_t) :: pa
      type(promised_answer_op_t) :: op
      type(capnp_ptr_t) :: ops
      integer(int64) :: qboot, qadder, eid, qc
      integer :: e, n
      logical :: released, disembargo, ok, pipelined

      call bind_echo_srv_t(echo)
      call bind_own_pipeline_srv_t(local_pipe)
      local_pipe%qid = 0_int64
      local_pipe%op = 1
      srv => local_pipe%rpc
      call ra_pair(cconn, sconn, srv, qboot, qadder, eid)
      call ra_called_promise(cconn, sconn, 4_int64, promised)
      call check_(error, cconn%questions(0)%used, 'own receiverAnswer: question 0 is live')
      if (allocated(error)) return
      call ra_resolve(cconn, sconn, 4_int64, qadder, [0])
      call ra_drain(sconn, 4_int64, released, disembargo)
      call check_(error, rpc_conn_alive(cconn) .and. released .and. disembargo, &
                  'own receiverAnswer: the called promise is reflected')
      if (allocated(error)) return
      call ra_loopback(cconn, sconn, 4_int64, cconn%embargoes%id)
      call pa_echo(cconn, promised, qc, e)
      call check_(error, e == CAPNP_OK, 'own receiverAnswer: the promise takes calls')
      if (allocated(error)) return
      pipelined = .false.
      do n = 1, 4
         call raw_next(sconn%fd, reply, msg, ok)
         if (.not. ok) exit
         if (message_which(msg) == MESSAGE_CALL_TAG) then
            c = message_call_get(msg, e)
            if (call_question_id_get(c) == qc) then
               tgt = call_target_get(c, e)
               if (message_target_which(tgt) == MESSAGE_TARGET_PROMISED_ANSWER_TAG) then
                  pa = message_target_promised_answer_get(tgt, e)
                  ops = promised_answer_transform_get(pa, e)
                  if (promised_answer_question_id_get(pa) == 0_int64 .and. &
                      capnp_list_len(ops) == 1_int64) then
                     op%p = capnp_list_get_struct(ops, 0, e)
                     pipelined = promised_answer_op_get_pointer_field_get(op) == 1
                  end if
               end if
            end if
         end if
         call capnp_message_free(reply)
         if (pipelined) exit
      end do
      call check_(error, pipelined, 'own receiverAnswer: calls pipeline on question 0')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_resolve_to_own_receiver_answer

   !> A promisedAnswer Call on an answer still running waits in the C++
   !> answer pipeline (QueuedPipeline) and then reads the Return: the
   !> returned capability is called, and a capless answer, an exception
   !> and a read error fail the call with their text.
   subroutine t_call_pending_promised_answer(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(pump_srv_t), target :: pumper
      type(rpc_server_t), pointer :: srv
      type(rpc_cap_t) :: promised
      integer(int64) :: qp
      integer :: e, k
      logical :: got, is_exception
      character(len=:), allocatable :: reason
      integer, parameter :: modes(4) = [1, 2, 0, 3]
      character(len=60), parameter :: want(4) = [character(len=60) :: '', &
                                                 'Called null capability.', &
                                                 'method raised error', &
                                                 'Message contains invalid capability pointer.']

      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call bind_pump_srv_t(pumper)
      do k = 1, 4
         call reset_pump(pumper)
         call bind_pump_srv_t(pumper)
         pumper%mode = modes(k)
         srv => local_echo%rpc
         pumper%inner => srv
         call pa_pending_pair(cconn, sconn, pumper, promised, qp)
         call pa_send(sconn, 40_int64, qp, [0])
         call rpc_pump_once(cconn, e)
         call pa_await(sconn, 40_int64, got, is_exception, reason)
         if (k == 1) then
            call check_(error, got .and. .not. is_exception, &
                        'pending promisedAnswer: call reaches the returned cap')
         else
            call check_(error, got .and. is_exception .and. reason == trim(want(k)), &
                        'pending promisedAnswer: call fails with '//trim(want(k)))
         end if
         call check_(error, rpc_conn_alive(cconn), 'pending promisedAnswer: connection stays up')
         pumper%conn => null()
         call rpc_conn_close(cconn)
         call rpc_conn_close(sconn)
         if (allocated(error)) return
      end do
   end subroutine t_call_pending_promised_answer

   !> Finish before the Return does not cancel a running call. C++ 1.4.0
   !> drops the task that would send the Return (rpc.c++ 3289-3361), so
   !> results and an exception alike give Return.canceled when the call
   !> ends (rpc.c++ 2404-2431).
   subroutine t_finish_before_return_answers(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(pump_srv_t), target :: pumper
      type(rpc_server_t), pointer :: srv
      type(rpc_cap_t) :: promised
      integer(int64) :: qp
      integer :: e, k, tag
      logical :: got, is_exception
      character(len=:), allocatable :: reason
      integer, parameter :: modes(3) = [1, 2, 0]

      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call bind_pump_srv_t(pumper)
      do k = 1, 3
         call reset_pump(pumper)
         call bind_pump_srv_t(pumper)
         pumper%mode = modes(k)
         srv => local_echo%rpc
         pumper%inner => srv
         call pa_pending_pair(cconn, sconn, pumper, promised, qp)
         call rpc_request_cancellation(sconn, qp, e)
         call rpc_pump_once(cconn, e)
         tag = -1
         call pa_await(sconn, qp, got, is_exception, reason, tag)
         if (modes(k) == 0) then
            call check_(error, got .and. tag == RETURN_CANCELED_TAG, &
                        'early Finish: an exception is replaced by Return.canceled')
         else
            call check_(error, got .and. tag == RETURN_CANCELED_TAG, &
                        'early Finish: results are replaced by Return.canceled')
         end if
         call check_(error, rpc_conn_alive(cconn), 'early Finish: connection stays up')
         pumper%conn => null()
         call rpc_conn_close(cconn)
         call rpc_conn_close(sconn)
         if (allocated(error)) return
      end do
   end subroutine t_finish_before_return_answers

   !> Frames `cconn` sent to the raw peer, scanned for the Call of
   !> question `q`. `which` is its target tag, or -1 when no such Call
   !> came. `id` is the import id, or the question of a promisedAnswer
   !> target whose pointer fields are `ops`.
   subroutine raw_call_target(sconn, q, which, id, ops)
      type(rpc_conn_t), intent(inout), target :: sconn
      integer(int64), intent(in) :: q
      integer, intent(out) :: which
      integer(int64), intent(out) :: id
      integer, allocatable, intent(out) :: ops(:)
      type(capnp_message_t), target :: reply
      type(message_t) :: msg
      type(call_t) :: c
      type(message_target_t) :: tgt
      type(promised_answer_t) :: pa
      type(promised_answer_op_t) :: op
      type(capnp_ptr_t) :: lst
      integer :: n, i, e
      logical :: ok
      call bind_echo_srv_t(echo)
      which = -1
      id = -1_int64
      allocate (ops(0))
      do n = 1, 30
         call raw_next(sconn%fd, reply, msg, ok)
         if (.not. ok) return
         if (message_which(msg) == MESSAGE_CALL_TAG) then
            c = message_call_get(msg, e)
            if (call_question_id_get(c) == q) then
               tgt = call_target_get(c, e)
               which = message_target_which(tgt)
               if (which == MESSAGE_TARGET_IMPORTED_CAP_TAG) then
                  id = message_target_imported_cap_get(tgt)
               else if (which == MESSAGE_TARGET_PROMISED_ANSWER_TAG) then
                  pa = message_target_promised_answer_get(tgt, e)
                  id = promised_answer_question_id_get(pa)
                  lst = promised_answer_transform_get(pa, e)
                  deallocate (ops)
                  allocate (ops(capnp_list_len(lst)))
                  do i = 1, size(ops)
                     op%p = capnp_list_get_struct(lst, i - 1, e)
                     ops(i) = promised_answer_op_get_pointer_field_get(op)
                  end do
               end if
               call capnp_message_free(reply)
               return
            end if
         end if
         call capnp_message_free(reply)
      end do
   end subroutine raw_call_target

   !> A call queued on a promise that waits on a pending answer goes out
   !> when the answer returns a pipeline on one of our questions. The
   !> queued copy is rewritten to that promisedAnswer target, which C++
   !> 1.4.0 reaches through PromiseClient::resolve.
   subroutine t_queued_call_is_retargeted(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(pump_srv_t), target :: pumper
      type(rpc_server_t), pointer :: srv
      type(rpc_cap_t) :: promised
      integer(int64) :: qp, id
      integer :: which
      integer, allocatable :: ops(:)

      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call bind_pump_srv_t(pumper)
      call reset_pump(pumper)
      call bind_pump_srv_t(pumper)
      pumper%mode = 4
      pumper%ref_id = 0_int64
      srv => local_echo%rpc
      pumper%inner => srv
      call pa_pending_pair(cconn, sconn, pumper, promised, qp)
      pumper%probe = promised
      call ra_resolve(cconn, sconn, 4_int64, qp, [0])
      call check_(error, rpc_conn_alive(cconn) .and. pumper%probe_q >= 0_int64 .and. &
                  cconn%questions(0)%used, &
                  'queued retarget: a call is made while the answer is pending')
      if (.not. allocated(error)) then
         if (associated(cconn%embargoes)) &
            call ra_loopback(cconn, sconn, 4_int64, cconn%embargoes%id)
         call raw_call_target(sconn, pumper%probe_q, which, id, ops)
         call check_(error, which == MESSAGE_TARGET_PROMISED_ANSWER_TAG .and. &
                     id == 0_int64 .and. size(ops) == 1, &
                     'queued retarget: the call pipelines on our question')
         if (.not. allocated(error)) &
            call check_(error, ops(1) == 1, 'queued retarget: the transform is kept')
      end if
      pumper%conn => null()
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_queued_call_is_retargeted

   !> pa_pending_pair, with `cconn` also importing the peer's export
   !> `hosted` before the pending call arrives.
   subroutine pa_hosted_pending_pair(cconn, sconn, pumper, hosted, promised, qp)
      type(rpc_conn_t), intent(inout), target :: cconn, sconn
      type(pump_srv_t), intent(inout), target :: pumper
      integer(int64), intent(in) :: hosted
      type(rpc_cap_t), intent(out) :: promised
      integer(int64), intent(out) :: qp
      type(rpc_server_t), pointer :: srv, none
      type(rpc_cap_t) :: peer_boot, base, held
      type(capnp_message_t), target :: m
      type(payload_t) :: params, pl
      type(message_t) :: msg
      type(return_t) :: r
      type(cap_descriptor_t) :: cd
      type(capnp_ptr_t) :: ctab
      integer(int64) :: qboot, q
      integer :: fa, fb, e
      call bind_echo_srv_t(echo)
      call bind_pump_srv_t(pumper)
      call px_socketpair(fa, fb, e)
      pumper%conn => cconn
      srv => pumper%rpc
      call rpc_conn_init(cconn, fa, srv)
      none => null()
      call rpc_conn_init(sconn, fb)
      call rpc_bootstrap_send(sconn, peer_boot, e)
      qboot = peer_boot%id
      call rpc_pump_once(cconn, e)
      call rpc_wait(sconn, qboot, e)
      call rpc_result_cap(sconn, qboot, [integer ::], peer_boot, e)
      base = rpc_cap_t()
      base%kind = RPC_CAP_IMPORT
      base%id = 0_int64
      call rpc_call_begin(cconn, base, ECHO_IFACE, 0, m, params, q, e)
      call capnp_message_free(m)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      r = message_return_init(msg, e)
      call return_answer_id_set(r, q, e)
      pl = return_results_init(r, e)
      call payload_content_set(pl, rpc_make_cap_ptr(m, 0), e)
      ctab = payload_cap_table_init(pl, 1_int64, e)
      cd%p = capnp_list_get_struct(ctab, 0, e)
      call cap_descriptor_sender_hosted_set(cd, hosted, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_wait(cconn, q, e)
      call rpc_result_cap(cconn, q, [integer ::], held, e)
      call ra_called_promise(cconn, sconn, 4_int64, promised)
      call rpc_call_begin(sconn, peer_boot, ECHO_IFACE, 0, m, params, qp, e)
      call payload_content_set(params, capnp_new_struct(m, 1, 0, e), e)
      call rpc_call_send(sconn, m, e)
   end subroutine pa_hosted_pending_pair

   !> Promise 4 resolves to receiverAnswer(30, [0]) while answer 30 waits
   !> on a pending answer. The pending answer then returns a peer export,
   !> so 30 is forwarded and returns takeFromOtherQuestion(tq). A call
   !> made on the promise meanwhile must pipeline on tq with the
   !> promise's own transform.
   subroutine t_take_answer_keeps_promise_transform(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(pump_srv_t), target :: pumper
      type(rpc_server_t), pointer :: srv
      type(rpc_cap_t) :: promised
      type(capnp_message_t), target :: reply
      type(message_t) :: msg
      type(call_t) :: c
      type(message_target_t) :: tgt
      type(promised_answer_t) :: pa
      type(promised_answer_op_t) :: op
      type(capnp_ptr_t) :: lst
      integer(int64) :: qp, tq, pq
      integer :: e, n, nops, op0
      logical :: ok

      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call bind_pump_srv_t(pumper)
      call reset_pump(pumper)
      call bind_pump_srv_t(pumper)
      pumper%mode = 5
      pumper%npump = 2
      pumper%ref_id = 77_int64
      srv => local_echo%rpc
      pumper%inner => srv
      call pa_hosted_pending_pair(cconn, sconn, pumper, 77_int64, promised, qp)
      pumper%probe = promised
      call pa_send(sconn, 30_int64, qp, [0])
      call ra_resolve(cconn, sconn, 4_int64, 30_int64, [0])
      call check_(error, rpc_conn_alive(cconn) .and. pumper%probe_q >= 0_int64, &
                  'take transform: a call is made while the answer is pending')
      if (allocated(error)) then
         pumper%conn => null()
         call rpc_conn_close(cconn)
         call rpc_conn_close(sconn)
         return
      end if
      if (associated(cconn%embargoes)) &
         call ra_loopback(cconn, sconn, 4_int64, cconn%embargoes%id)
      tq = -1_int64
      pq = -2_int64
      nops = -1
      op0 = -1
      do n = 1, 30
         call raw_next(sconn%fd, reply, msg, ok)
         if (.not. ok) exit
         if (message_which(msg) == MESSAGE_CALL_TAG) then
            c = message_call_get(msg, e)
            tgt = call_target_get(c, e)
            if (call_send_results_to_which(c) == CALL_SEND_RESULTS_TO_YOURSELF_TAG) &
               tq = call_question_id_get(c)
            if (call_question_id_get(c) == pumper%probe_q .and. &
                message_target_which(tgt) == MESSAGE_TARGET_PROMISED_ANSWER_TAG) then
               pa = message_target_promised_answer_get(tgt, e)
               pq = promised_answer_question_id_get(pa)
               lst = promised_answer_transform_get(pa, e)
               nops = int(capnp_list_len(lst))
               if (nops == 1) then
                  op%p = capnp_list_get_struct(lst, 0, e)
                  op0 = promised_answer_op_get_pointer_field_get(op)
               end if
            end if
         end if
         call capnp_message_free(reply)
      end do
      call check_(error, tq >= 0_int64 .and. pq == tq, &
                  'take transform: the call pipelines on the forwarded question')
      if (.not. allocated(error)) &
         call check_(error, nops == 1 .and. op0 == 0, &
                     'take transform: the promise transform is kept')
      pumper%conn => null()
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_take_answer_keeps_promise_transform

   !> pa_send with params whose content is cap 0, senderHosted(`hosted`).
   !> `yourself` asks for the results to stay with the callee.
   subroutine pa_send_cap(sconn, cq, qid, fields, hosted, yourself, spare, npp)
      type(rpc_conn_t), intent(inout), target :: sconn
      integer(int64), intent(in) :: cq, qid, hosted
      integer, intent(in) :: fields(:)
      logical, intent(in), optional :: yourself
      !> Set noPromisePipelining on the call.
      logical, intent(in), optional :: npp
      !> A senderHosted entry ahead of `hosted` that the content does not
      !> point to.
      integer(int64), intent(in), optional :: spare
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(call_t) :: c
      type(message_target_t) :: tgt
      type(promised_answer_t) :: pa
      type(promised_answer_op_t) :: op
      type(capnp_ptr_t) :: ops, ctab
      type(cap_descriptor_t) :: cd
      type(payload_t) :: params
      integer :: i, e
      call bind_echo_srv_t(echo)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      c = message_call_init(msg, e)
      call call_question_id_set(c, cq, e)
      call call_interface_id_set(c, ECHO_IFACE, e)
      call call_method_id_set(c, 0_int32, e)
      if (present(yourself)) then
         if (yourself) call call_send_results_to_yourself_set(c, e)
      end if
      if (present(npp)) call call_no_promise_pipelining_set(c, npp, e)
      tgt = call_target_init(c, e)
      pa = message_target_promised_answer_init(tgt, e)
      call promised_answer_question_id_set(pa, qid, e)
      ops = promised_answer_transform_init(pa, int(size(fields), int64), e)
      do i = 1, size(fields)
         op%p = capnp_list_get_struct(ops, i - 1, e)
         call promised_answer_op_get_pointer_field_set(op, int(fields(i), int32), e)
      end do
      params = call_params_init(c, e)
      if (present(spare)) then
         call payload_content_set(params, rpc_make_cap_ptr(m, 1), e)
         ctab = payload_cap_table_init(params, 2_int64, e)
         cd%p = capnp_list_get_struct(ctab, 0, e)
         call cap_descriptor_sender_hosted_set(cd, spare, e)
         cd%p = capnp_list_get_struct(ctab, 1, e)
      else
         call payload_content_set(params, rpc_make_cap_ptr(m, 0), e)
         ctab = payload_cap_table_init(params, 1_int64, e)
         cd%p = capnp_list_get_struct(ctab, 0, e)
      end if
      call cap_descriptor_sender_hosted_set(cd, hosted, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
   end subroutine pa_send_cap

   !> raw_finish without pumping `cconn`.
   subroutine raw_finish_only(sconn, q, release_caps)
      type(rpc_conn_t), intent(inout), target :: sconn
      integer(int64), intent(in) :: q
      logical, intent(in) :: release_caps
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(finish_t) :: f
      integer :: e
      call bind_echo_srv_t(echo)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      f = message_finish_init(msg, e)
      call finish_question_id_set(f, q, e)
      call finish_release_result_caps_set(f, release_caps, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
   end subroutine raw_finish_only

   !> A Finish for a call queued on a pending answer cancels it at once
   !> in C++ 1.4.0 (rpc.c++ handleFinish drops the task): Return
   !> canceled goes out before the pending answer returns, the param
   !> cap is released, and the call never runs.
   subroutine t_finish_cancels_queued_call(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(order_srv_t), target :: inner
      type(pump_srv_t), target :: pumper
      type(rpc_server_t), pointer :: srv
      type(rpc_cap_t) :: promised
      type(capnp_message_t), target :: reply
      type(message_t) :: msg
      type(return_t) :: r
      type(release_t) :: rel
      integer(int64) :: qp
      integer :: e, n, at30, atqp, n30
      logical :: ok, canceled, released

      call bind_echo_srv_t(echo)
      call bind_order_srv_t(inner)
      call bind_pump_srv_t(pumper)
      call reset_pump(pumper)
      call bind_pump_srv_t(pumper)
      pumper%mode = 1
      pumper%npump = 2
      srv => inner%rpc
      pumper%inner => srv
      call pa_pending_pair(cconn, sconn, pumper, promised, qp)
      call pa_send_cap(sconn, 30_int64, qp, [0], 55_int64)
      call raw_finish_only(sconn, 30_int64, .false.)
      call rpc_pump_once(cconn, e)
      at30 = 0
      atqp = 0
      n30 = 0
      canceled = .false.
      released = .false.
      do n = 1, 30
         call raw_next(sconn%fd, reply, msg, ok)
         if (.not. ok) exit
         if (message_which(msg) == MESSAGE_RETURN_TAG) then
            r = message_return_get(msg, e)
            if (return_answer_id_get(r) == 30_int64) then
               n30 = n30 + 1
               if (at30 == 0) at30 = n
               canceled = return_which(r) == RETURN_CANCELED_TAG .and. &
                          .not. return_release_param_caps_get(r)
            else if (return_answer_id_get(r) == qp .and. atqp == 0) then
               atqp = n
            end if
         else if (message_which(msg) == MESSAGE_RELEASE_TAG) then
            rel = message_release_get(msg, e)
            if (release_id_get(rel) == 55_int64 .and. &
                release_reference_count_get(rel) == 1_int64) released = .true.
         end if
         call capnp_message_free(reply)
      end do
      call check_(error, rpc_conn_alive(cconn) .and. atqp > 0, &
                  'finish queued: the pending answer returns')
      if (.not. allocated(error)) &
         call check_(error, at30 > 0 .and. at30 < atqp .and. n30 == 1 .and. canceled, &
                     'finish queued: canceled Return before the pending answer returns')
      if (.not. allocated(error)) &
         call check_(error, inner%n == 0, 'finish queued: the call never runs')
      if (.not. allocated(error)) &
         call check_(error, released, 'finish queued: the param cap is released')
      pumper%conn => null()
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_finish_cancels_queued_call

   !> Finish for a running answer with a call queued on its pipeline: the
   !> answer ends canceled, and the queued call still reaches the cap the
   !> answer returned. C++ 1.4.0 hands the queued call the pipeline
   !> before the Finish drops the answer.
   subroutine t_early_finish_keeps_queued_call(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(order_srv_t), target :: inner
      type(pump_srv_t), target :: pumper
      type(rpc_server_t), pointer :: srv
      type(rpc_cap_t) :: promised
      type(capnp_message_t), target :: reply
      type(message_t) :: msg
      type(return_t) :: r
      integer(int64) :: qp
      integer :: e, n, w30, wqp
      logical :: ok

      call bind_echo_srv_t(echo)
      call bind_order_srv_t(inner)
      call bind_pump_srv_t(pumper)
      call reset_pump(pumper)
      call bind_pump_srv_t(pumper)
      pumper%mode = 1
      pumper%npump = 2
      srv => inner%rpc
      pumper%inner => srv
      call pa_pending_pair(cconn, sconn, pumper, promised, qp)
      call pa_send(sconn, 30_int64, qp, [0])
      call raw_finish_only(sconn, qp, .false.)
      call rpc_pump_once(cconn, e)
      w30 = -1
      wqp = -1
      do n = 1, 30
         call raw_next(sconn%fd, reply, msg, ok)
         if (.not. ok) exit
         if (message_which(msg) == MESSAGE_RETURN_TAG) then
            r = message_return_get(msg, e)
            if (return_answer_id_get(r) == 30_int64) w30 = return_which(r)
            if (return_answer_id_get(r) == qp) wqp = return_which(r)
         end if
         call capnp_message_free(reply)
      end do
      call check_(error, rpc_conn_alive(cconn) .and. wqp == RETURN_CANCELED_TAG, &
                  'early finish: the finished answer is canceled')
      if (.not. allocated(error)) &
         call check_(error, w30 == RETURN_RESULTS_TAG .and. inner%n == 1, &
                     'early finish: the queued call reaches the returned cap')
      pumper%conn => null()
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_early_finish_keeps_queued_call

   !> senderLoopback aimed at an answer that was forwarded to the peer is
   !> echoed on the forwarded question. C++ 1.4.0 resolves that answer to
   !> its tail call pipeline and writes promisedAnswer(tq, transform).
   subroutine t_disembargo_on_forwarded_answer(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(peer_cap_srv_t), target :: local_peer_cap
      type(rpc_server_t), pointer :: srv
      type(capnp_message_t), target :: reply, m
      type(message_t) :: msg
      type(call_t) :: c
      type(disembargo_t) :: d
      type(message_target_t) :: tgt
      type(promised_answer_t) :: pa
      type(capnp_ptr_t) :: ops
      integer(int64) :: qboot, qadder, eid, tq
      integer :: e, n
      logical :: ok, echoed

      call bind_echo_srv_t(echo)
      call bind_peer_cap_srv_t(local_peer_cap)
      local_peer_cap%peer_id = 77_int64
      srv => local_peer_cap%rpc
      call ra_pair(cconn, sconn, srv, qboot, qadder, eid)
      call pa_send(sconn, 30_int64, qadder, [0])
      call rpc_pump_once(cconn, e)
      tq = -1_int64
      do n = 1, 4
         call raw_next(sconn%fd, reply, msg, ok)
         if (.not. ok) exit
         if (message_which(msg) == MESSAGE_CALL_TAG) then
            c = message_call_get(msg, e)
            if (call_send_results_to_which(c) == CALL_SEND_RESULTS_TO_YOURSELF_TAG) &
               tq = call_question_id_get(c)
         end if
         call capnp_message_free(reply)
      end do
      call check_(error, tq >= 0_int64, 'forwarded disembargo: the call is forwarded')
      if (allocated(error)) return

      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      d = message_disembargo_init(msg, e)
      call disembargo_context_sender_loopback_set(d, 900_int64, e)
      tgt = disembargo_target_init(d, e)
      pa = message_target_promised_answer_init(tgt, e)
      call promised_answer_question_id_set(pa, 30_int64, e)
      ops = promised_answer_transform_init(pa, 0_int64, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(cconn, e)
      echoed = .false.
      call raw_next(sconn%fd, reply, msg, ok)
      if (ok .and. message_which(msg) == MESSAGE_DISEMBARGO_TAG) then
         d = message_disembargo_get(msg, e)
         tgt = disembargo_target_get(d, e)
         if (disembargo_context_which(d) == DISEMBARGO_CONTEXT_RECEIVER_LOOPBACK_TAG .and. &
             message_target_which(tgt) == MESSAGE_TARGET_PROMISED_ANSWER_TAG) then
            pa = message_target_promised_answer_get(tgt, e)
            ops = promised_answer_transform_get(pa, e)
            echoed = disembargo_context_receiver_loopback_get(d) == 900_int64 .and. &
                     promised_answer_question_id_get(pa) == tq .and. &
                     capnp_list_len(ops) == 0_int64
         end if
      end if
      if (ok) call capnp_message_free(reply)
      call check_(error, rpc_conn_alive(cconn) .and. echoed, &
                  'forwarded disembargo: echoed on the forwarded question')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_disembargo_on_forwarded_answer

   !> pa_send with params whose content is cap 0, receiverAnswer(`aq`, []).
   subroutine pa_send_answer_cap(sconn, cq, qid, fields, aq)
      type(rpc_conn_t), intent(inout), target :: sconn
      integer(int64), intent(in) :: cq, qid, aq
      integer, intent(in) :: fields(:)
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(call_t) :: c
      type(message_target_t) :: tgt
      type(promised_answer_t) :: pa, ra
      type(promised_answer_op_t) :: op
      type(capnp_ptr_t) :: ops, ctab
      type(cap_descriptor_t) :: cd
      type(payload_t) :: params
      integer :: i, e
      call bind_echo_srv_t(echo)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      c = message_call_init(msg, e)
      call call_question_id_set(c, cq, e)
      call call_interface_id_set(c, ECHO_IFACE, e)
      call call_method_id_set(c, 0_int32, e)
      tgt = call_target_init(c, e)
      pa = message_target_promised_answer_init(tgt, e)
      call promised_answer_question_id_set(pa, qid, e)
      ops = promised_answer_transform_init(pa, int(size(fields), int64), e)
      do i = 1, size(fields)
         op%p = capnp_list_get_struct(ops, i - 1, e)
         call promised_answer_op_get_pointer_field_set(op, int(fields(i), int32), e)
      end do
      params = call_params_init(c, e)
      call payload_content_set(params, rpc_make_cap_ptr(m, 0), e)
      ctab = payload_cap_table_init(params, 1_int64, e)
      cd%p = capnp_list_get_struct(ctab, 0, e)
      ra = cap_descriptor_receiver_answer_init(cd, e)
      call promised_answer_question_id_set(ra, aq, e)
      ops = promised_answer_transform_init(ra, 0_int64, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
   end subroutine pa_send_answer_cap

   !> A forwarded call whose param is receiverAnswer on one of our
   !> answers carries the cap that answer returned. C++ 1.4.0 writes our
   !> export there as senderHosted, with one more reference.
   subroutine t_forward_answer_param(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(peer_cap_srv_t), target :: local_peer_cap
      type(rpc_server_t), pointer :: srv
      type(capnp_message_t), target :: reply
      type(message_t) :: msg
      type(call_t) :: c
      type(payload_t) :: pl
      type(capnp_ptr_t) :: ctab
      type(cap_descriptor_t) :: cd
      integer(int64) :: qboot, qadder, eid
      integer :: e, n, refs
      logical :: ok, carried

      call bind_echo_srv_t(echo)
      call bind_peer_cap_srv_t(local_peer_cap)
      local_peer_cap%peer_id = 77_int64
      srv => local_peer_cap%rpc
      call ra_pair(cconn, sconn, srv, qboot, qadder, eid)
      refs = cconn%exports(int(eid))%refcount
      call pa_send_answer_cap(sconn, 30_int64, qadder, [0], qboot)
      call rpc_pump_once(cconn, e)
      carried = .false.
      do n = 1, 4
         call raw_next(sconn%fd, reply, msg, ok)
         if (.not. ok) exit
         if (message_which(msg) == MESSAGE_CALL_TAG) then
            c = message_call_get(msg, e)
            pl = call_params_get(c, e)
            ctab = payload_cap_table_get(pl, e)
            if (capnp_list_len(ctab) == 1_int64) then
               cd%p = capnp_list_get_struct(ctab, 0, e)
               carried = cap_descriptor_which(cd) == CAP_DESCRIPTOR_SENDER_HOSTED_TAG
               if (carried) carried = cap_descriptor_sender_hosted_get(cd) == eid
            end if
         end if
         call capnp_message_free(reply)
      end do
      call check_(error, rpc_conn_alive(cconn) .and. carried, &
                  'forward answer param: the param is our export')
      if (.not. allocated(error)) &
         call check_(error, cconn%exports(int(eid))%refcount == refs + 1, &
                     'forward answer param: the export gains a reference')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_forward_answer_param

   !> A forwarded call's senderHosted param goes back as receiverHosted.
   !> C++ 1.4.0 holds the import for the original call and releases it
   !> once that call ends, here when the forwarded question returns.
   subroutine t_forward_releases_param_caps(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(peer_cap_srv_t), target :: local_peer_cap
      type(rpc_server_t), pointer :: srv
      type(capnp_message_t), target :: reply, m
      type(message_t) :: msg
      type(call_t) :: c
      type(return_t) :: r
      type(release_t) :: rel
      integer(int64) :: qboot, qadder, eid, tq
      integer :: e, n
      logical :: ok, early, released

      call bind_echo_srv_t(echo)
      call bind_peer_cap_srv_t(local_peer_cap)
      local_peer_cap%peer_id = 77_int64
      srv => local_peer_cap%rpc
      call ra_pair(cconn, sconn, srv, qboot, qadder, eid)
      call pa_send_cap(sconn, 30_int64, qadder, [0], 55_int64)
      call rpc_pump_once(cconn, e)
      tq = -1_int64
      early = .false.
      do n = 1, 4
         call raw_next(sconn%fd, reply, msg, ok)
         if (.not. ok) exit
         if (message_which(msg) == MESSAGE_CALL_TAG) then
            c = message_call_get(msg, e)
            if (call_send_results_to_which(c) == CALL_SEND_RESULTS_TO_YOURSELF_TAG) &
               tq = call_question_id_get(c)
         else if (message_which(msg) == MESSAGE_RELEASE_TAG) then
            early = .true.
         end if
         call capnp_message_free(reply)
      end do
      call check_(error, tq >= 0_int64 .and. .not. early, &
                  'forward params: forwarded and nothing released yet')
      if (allocated(error)) return

      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      r = message_return_init(msg, e)
      call return_answer_id_set(r, tq, e)
      call return_results_sent_elsewhere_set(r, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(cconn, e)
      released = .false.
      do n = 1, 4
         call raw_next(sconn%fd, reply, msg, ok)
         if (.not. ok) exit
         if (message_which(msg) == MESSAGE_RELEASE_TAG) then
            rel = message_release_get(msg, e)
            released = release_id_get(rel) == 55_int64 .and. &
                       release_reference_count_get(rel) == 1_int64
         end if
         call capnp_message_free(reply)
      end do
      call check_(error, rpc_conn_alive(cconn) .and. released, &
                  'forward params: the param cap is released when the call ends')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_forward_releases_param_caps

   !> A forwarded call that hinted onlyPromisePipeline. C++ 1.4.0 attaches
   !> its context to the answer, so the param import lasts until the
   !> Finish and its Release follows the Finish of the forwarded question.
   subroutine t_forward_opp_keeps_param_caps(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(peer_cap_srv_t), target :: local_peer_cap
      type(rpc_server_t), pointer :: srv
      type(capnp_message_t), target :: reply, m
      type(message_t) :: msg
      type(call_t) :: c
      type(return_t) :: r
      type(finish_t) :: f
      type(release_t) :: rel
      integer(int64) :: qboot, qadder, eid, tq
      integer :: e, n, fin_at, rel_at
      logical :: ok, early

      call bind_echo_srv_t(echo)
      call bind_peer_cap_srv_t(local_peer_cap)
      local_peer_cap%peer_id = 77_int64
      srv => local_peer_cap%rpc
      call ra_pair(cconn, sconn, srv, qboot, qadder, eid)
      call pa_send_cap_opp(sconn, 30_int64, qadder, 55_int64)
      call rpc_pump_once(cconn, e)
      tq = -1_int64
      early = .false.
      do n = 1, 4
         call raw_next(sconn%fd, reply, msg, ok)
         if (.not. ok) exit
         if (message_which(msg) == MESSAGE_CALL_TAG) then
            c = message_call_get(msg, e)
            if (call_send_results_to_which(c) == CALL_SEND_RESULTS_TO_YOURSELF_TAG) &
               tq = call_question_id_get(c)
         else if (message_which(msg) == MESSAGE_RELEASE_TAG) then
            early = .true.
         end if
         call capnp_message_free(reply)
      end do
      call check_(error, tq >= 0_int64 .and. .not. early, &
                  'forward opp params: forwarded and nothing released yet')
      if (allocated(error)) return

      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      r = message_return_init(msg, e)
      call return_answer_id_set(r, tq, e)
      call return_results_sent_elsewhere_set(r, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(cconn, e)
      do n = 1, 4
         call raw_next(sconn%fd, reply, msg, ok)
         if (.not. ok) exit
         if (message_which(msg) == MESSAGE_RELEASE_TAG) early = .true.
         call capnp_message_free(reply)
      end do
      call check_(error, .not. early, &
                  'forward opp params: the Return releases nothing')
      if (allocated(error)) return

      call raw_finish_only(sconn, 30_int64, .true.)
      call rpc_pump_once(cconn, e)
      fin_at = 0
      rel_at = 0
      do n = 1, 4
         call raw_next(sconn%fd, reply, msg, ok)
         if (.not. ok) exit
         if (message_which(msg) == MESSAGE_FINISH_TAG) then
            f = message_finish_get(msg, e)
            if (finish_question_id_get(f) == tq) fin_at = n
         else if (message_which(msg) == MESSAGE_RELEASE_TAG) then
            rel = message_release_get(msg, e)
            if (release_id_get(rel) == 55_int64 .and. &
                release_reference_count_get(rel) == 1_int64) rel_at = n
         end if
         call capnp_message_free(reply)
      end do
      call check_(error, rpc_conn_alive(cconn) .and. fin_at > 0 .and. rel_at > fin_at, &
                  'forward opp params: the Release follows the Finish')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_forward_opp_keeps_param_caps

   !> A Call on pa(qid, [0]) that hints onlyPromisePipeline, with one
   !> senderHosted `hosted` param.
   subroutine pa_send_cap_opp(sconn, cq, qid, hosted)
      type(rpc_conn_t), intent(inout), target :: sconn
      integer(int64), intent(in) :: cq, qid, hosted
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(call_t) :: c
      type(message_target_t) :: tgt
      type(promised_answer_t) :: pa
      type(promised_answer_op_t) :: op
      type(capnp_ptr_t) :: ops, ctab
      type(cap_descriptor_t) :: cd
      type(payload_t) :: params
      integer :: e
      call bind_echo_srv_t(echo)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      c = message_call_init(msg, e)
      call call_question_id_set(c, cq, e)
      call call_interface_id_set(c, ECHO_IFACE, e)
      call call_method_id_set(c, 0_int32, e)
      call call_only_promise_pipeline_set(c, .true., e)
      tgt = call_target_init(c, e)
      pa = message_target_promised_answer_init(tgt, e)
      call promised_answer_question_id_set(pa, qid, e)
      ops = promised_answer_transform_init(pa, 1_int64, e)
      op%p = capnp_list_get_struct(ops, 0, e)
      call promised_answer_op_get_pointer_field_set(op, 0_int32, e)
      params = call_params_init(c, e)
      call payload_content_set(params, rpc_make_cap_ptr(m, 0), e)
      ctab = payload_cap_table_init(params, 1_int64, e)
      cd%p = capnp_list_get_struct(ctab, 0, e)
      call cap_descriptor_sender_hosted_set(cd, hosted, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
   end subroutine pa_send_cap_opp
   !> A pipelined call on a returned answer whose cap entry is none fails
   !> as a call on a null capability. C++ 1.4.0 writes a null cap as none,
   !> and its answer pipeline gives "Called null capability." for it.
   subroutine t_pipeline_on_none_entry(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(pump_srv_t), target :: pumper
      type(rpc_server_t), pointer :: srv
      integer(int64) :: qboot, qnone, eid
      logical :: is_exception
      character(len=:), allocatable :: reason

      call bind_echo_srv_t(echo)
      call bind_pump_srv_t(pumper)
      call reset_pump(pumper)
      call bind_pump_srv_t(pumper)
      pumper%mode = 6
      srv => pumper%rpc
      call ra_pair(cconn, sconn, srv, qboot, qnone, eid)
      call pa_call(cconn, sconn, 30_int64, qnone, [0], is_exception, reason)
      call check_(error, rpc_conn_alive(cconn) .and. is_exception .and. &
                  reason == 'Called null capability.', &
                  'none entry: the pipelined call is a null capability call')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_pipeline_on_none_entry

   !> A Resolve whose CapDescriptor type is unknown aborts with "unknown
   !> CapDescriptor type", for a promise that is gone and for a live
   !> one. C++ 1.4.0 handleResolve runs receiveCap before the lookup.
   subroutine t_resolve_unknown_descriptor_aborts(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: srv
      type(rpc_cap_t) :: promised
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(resolve_t) :: rv
      type(cap_descriptor_t) :: cd
      integer(int64) :: qboot, qadder, eid, pid
      integer :: e, k

      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      do k = 1, 2
         srv => local_echo%rpc
         call ra_pair(cconn, sconn, srv, qboot, qadder, eid)
         pid = 99_int64
         if (k == 2) then
            call ra_called_promise(cconn, sconn, 4_int64, promised)
            pid = 4_int64
         end if
         call capnp_message_init_builder(m, e)
         msg = message_new_root(m, e)
         rv = message_resolve_init(msg, e)
         call resolve_promise_id_set(rv, pid, e)
         cd = resolve_cap_init(rv, e)
         call capnp_set_u16(cd%p, 0_int64, 9_int32, e)
         call rpc_send_message(sconn%fd, m, e)
         call capnp_message_free(m)
         call rpc_pump_once(cconn, e)
         call check_(error, .not. rpc_conn_alive(cconn) .and. &
                     rpc_conn_reason(cconn) == 'unknown CapDescriptor type', &
                     'unknown descriptor: the Resolve aborts')
         call rpc_conn_close(cconn)
         call rpc_conn_close(sconn)
         if (allocated(error)) return
      end do
   end subroutine t_resolve_unknown_descriptor_aborts

   !> An answer whose cap is receiverAnswer on a question this vat no
   !> longer has cannot be forwarded there. The pipelined call fails
   !> with "invalid 'receiverAnswer'" and nothing goes to the peer.
   subroutine t_forward_needs_live_question(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(own_pipeline_srv_t), target :: local_pipe
      type(rpc_server_t), pointer :: srv
      type(capnp_message_t), target :: reply
      type(message_t) :: msg
      type(return_t) :: r
      type(exception_t) :: ex
      character(len=:), allocatable :: reason
      integer(int64) :: qboot, qadder, eid
      integer :: e, n
      logical :: ok, sent, failed

      call bind_echo_srv_t(echo)
      call bind_own_pipeline_srv_t(local_pipe)
      local_pipe%qid = 50_int64
      local_pipe%op = 1
      srv => local_pipe%rpc
      call ra_pair(cconn, sconn, srv, qboot, qadder, eid)
      call pa_send(sconn, 30_int64, qadder, [0])
      call rpc_pump_once(cconn, e)
      sent = .false.
      failed = .false.
      do n = 1, 4
         call raw_next(sconn%fd, reply, msg, ok)
         if (.not. ok) exit
         if (message_which(msg) == MESSAGE_CALL_TAG) sent = .true.
         if (message_which(msg) == MESSAGE_RETURN_TAG) then
            r = message_return_get(msg, e)
            if (return_answer_id_get(r) == 30_int64 .and. &
                return_which(r) == RETURN_EXCEPTION_TAG) then
               ex = return_exception_get(r, e)
               call exception_reason_get(ex, reason, e)
               failed = reason == "invalid 'receiverAnswer'"
            end if
         end if
         call capnp_message_free(reply)
      end do
      call check_(error, rpc_conn_alive(cconn) .and. .not. sent .and. failed, &
                  'dead pipeline question: the call fails here')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_forward_needs_live_question

   !> After this vat aborts the connection, a Finish of a question it
   !> still has sends nothing more. The Abort is the last frame.
   subroutine t_finish_after_abort_is_silent(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: echo
      type(rpc_server_t), pointer :: srv
      type(capnp_message_t), target :: m, reply
      type(message_t) :: msg
      type(release_t) :: rel
      integer(int64) :: qboot, qadder, eid
      integer :: e, n, after
      logical :: ok, aborted

      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(echo)
      srv => echo%rpc
      call ra_pair(cconn, sconn, srv, qboot, qadder, eid)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      rel = message_release_init(msg, e)
      call release_id_set(rel, 77_int64, e)
      call release_reference_count_set(rel, 1_int64, e)
      call rpc_send_message(cconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(sconn, e)
      call rpc_finish_send(sconn, qadder, .false., e)
      aborted = .false.
      after = 0
      do n = 1, 4
         call raw_next(cconn%fd, reply, msg, ok)
         if (.not. ok) exit
         if (aborted) after = after + 1
         if (message_which(msg) == MESSAGE_ABORT_TAG) aborted = .true.
         call capnp_message_free(reply)
      end do
      call check_(error, aborted .and. after == 0 .and. .not. rpc_conn_alive(sconn), &
                  'no Finish follows the Abort')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_finish_after_abort_is_silent

   !> A peer that shuts down its write side still gets an Abort of type
   !> disconnected with "Peer disconnected.", as from C++. Serving still
   !> ends cleanly.
   subroutine t_peer_eof_gets_abort(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: conn
      type(echo_srv_t), target :: echo
      type(rpc_server_t), pointer :: srv
      type(capnp_message_t), target :: reply
      type(message_t) :: msg
      type(exception_t) :: ex
      character(len=:), allocatable :: reason
      integer :: fa, fb, e
      logical :: ok, got

      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(echo)
      srv => echo%rpc
      call px_socketpair(fa, fb, e)
      call rpc_conn_init(conn, fa, srv)
      call px_shutdown_wr(fb)
      call rpc_serve(conn, e)
      call check_(error, e == CAPNP_OK, 'peer EOF: serving ends cleanly')
      got = .false.
      call raw_next(fb, reply, msg, ok)
      if (ok) then
         if (message_which(msg) == MESSAGE_ABORT_TAG) then
            ex = message_abort_get(msg, e)
            call exception_reason_get(ex, reason, e)
            got = reason == "Peer disconnected." .and. &
                  exception_type_get(ex) == EXCEPTION_TYPE_DISCONNECTED_E
         end if
         call capnp_message_free(reply)
      end if
      call check_(error, got, 'peer EOF: the Abort says the peer disconnected')
      call rpc_conn_close(conn)
      call px_close(fb)
   end subroutine t_peer_eof_gets_abort

   !> One raw frame as text: "RET <id> <releaseParamCaps>", "REL <id>
   !> <count>", or the message tag. '' after 200 ms with nothing.
   function raw_frame_text(fd) result(txt)
      integer, intent(in) :: fd
      character(len=:), allocatable :: txt
      type(capnp_message_t), target :: reply
      type(message_t) :: msg
      type(return_t) :: r
      type(release_t) :: rel
      character(len=64) :: buf
      integer :: e
      logical :: ok
      call bind_echo_srv_t(echo)
      txt = ''
      call raw_next(fd, reply, msg, ok)
      if (.not. ok) return
      select case (message_which(msg))
      case (MESSAGE_RETURN_TAG)
         r = message_return_get(msg, e)
         write (buf, '(a,i0,a,l1)') 'RET ', return_answer_id_get(r), ' ', &
            return_release_param_caps_get(r)
      case (MESSAGE_RELEASE_TAG)
         rel = message_release_get(msg, e)
         write (buf, '(a,i0,a,i0)') 'REL ', release_id_get(rel), ' ', &
            release_reference_count_get(rel)
      case default
         write (buf, '(a,i0)') 'TAG ', message_which(msg)
      end select
      txt = trim(buf)
      call capnp_message_free(reply)
   end function raw_frame_text

   !> Call method `method` of export `eid` from a raw peer. The params
   !> content is cap 0, senderHosted or senderPromise `id`. `yourself`
   !> asks for the results to stay with the callee.
   subroutine raw_param_call(fd, q, eid, method, promise, id, yourself)
      integer, intent(in) :: fd, method
      integer(int64), intent(in) :: q, eid, id
      logical, intent(in) :: promise
      logical, intent(in), optional :: yourself
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(call_t) :: c
      type(message_target_t) :: tgt
      type(capnp_ptr_t) :: ctab
      type(cap_descriptor_t) :: cd
      type(payload_t) :: params
      integer :: e
      call bind_echo_srv_t(echo)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      c = message_call_init(msg, e)
      call call_question_id_set(c, q, e)
      call call_interface_id_set(c, ECHO_IFACE, e)
      call call_method_id_set(c, int(method, int32), e)
      if (present(yourself)) then
         if (yourself) call call_send_results_to_yourself_set(c, e)
      end if
      tgt = call_target_init(c, e)
      call message_target_imported_cap_set(tgt, eid, e)
      params = call_params_init(c, e)
      call payload_content_set(params, rpc_make_cap_ptr(m, 0), e)
      ctab = payload_cap_table_init(params, 1_int64, e)
      cd%p = capnp_list_get_struct(ctab, 0, e)
      if (promise) then
         call cap_descriptor_sender_promise_set(cd, id, e)
      else
         call cap_descriptor_sender_hosted_set(cd, id, e)
      end if
      call rpc_send_message(fd, m, e)
      call capnp_message_free(m)
   end subroutine raw_param_call

   subroutine raw_finish_fd(fd, q)
      integer, intent(in) :: fd
      integer(int64), intent(in) :: q
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(finish_t) :: f
      integer :: e
      call bind_echo_srv_t(echo)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      f = message_finish_init(msg, e)
      call finish_question_id_set(f, q, e)
      call finish_release_result_caps_set(f, .false., e)
      call rpc_send_message(fd, m, e)
      call capnp_message_free(m)
   end subroutine raw_finish_fd

   !> The params of a call whose results hold a cap live until Finish,
   !> as the C++ call context does. The Return keeps releaseParamCaps
   !> false and the Release follows the Finish. Two calls naming the
   !> same cap share one Release with both refs.
   subroutine t_param_caps_released_at_finish(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: conn
      type(echo_srv_t), target :: echo
      type(rpc_server_t), pointer :: srv
      character(len=:), allocatable :: a, b, c, d
      integer :: fa, fb, e

      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(echo)
      srv => echo%rpc
      call px_socketpair(fa, fb, e)
      call rpc_conn_init(conn, fa, srv)
      call send_raw_bootstrap(fb, 0_int64, e)
      call rpc_pump_once(conn, e)
      a = raw_frame_text(fb)
      call raw_param_call(fb, 1_int64, 0_int64, 1, .false., 5_int64)
      call rpc_pump_once(conn, e)
      call raw_param_call(fb, 2_int64, 0_int64, 1, .false., 5_int64)
      call rpc_pump_once(conn, e)
      a = raw_frame_text(fb)
      b = raw_frame_text(fb)
      c = raw_frame_text(fb)
      call check_(error, a == 'RET 1 F' .and. b == 'RET 2 F' .and. c == '', &
                  'param caps: nothing is released with the Return, got '// &
                  a//' | '//b//' | '//c)
      if (allocated(error)) return
      call raw_finish_fd(fb, 1_int64)
      call rpc_pump_once(conn, e)
      c = raw_frame_text(fb)
      call raw_finish_fd(fb, 2_int64)
      call rpc_pump_once(conn, e)
      d = raw_frame_text(fb)
      call check_(error, c == '' .and. d == 'REL 5 2', &
                  'param caps: one Release after the last Finish, got '//c//' | '//d)
      call rpc_conn_close(conn)
      call px_close(fb)
      call free_minted_adders()
   end subroutine t_param_caps_released_at_finish

   !> A senderPromise param resolved while the call context lives: the
   !> promise is Released at the Resolve and its resolution at Finish.
   subroutine t_param_promise_resolve_releases(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: conn
      type(echo_srv_t), target :: echo
      type(rpc_server_t), pointer :: srv
      character(len=:), allocatable :: a, b, c
      integer :: fa, fb, e

      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(echo)
      srv => echo%rpc
      call px_socketpair(fa, fb, e)
      call rpc_conn_init(conn, fa, srv)
      call send_raw_bootstrap(fb, 0_int64, e)
      call rpc_pump_once(conn, e)
      a = raw_frame_text(fb)
      call raw_param_call(fb, 1_int64, 0_int64, 1, .true., 6_int64)
      call rpc_pump_once(conn, e)
      a = raw_frame_text(fb)
      call send_resolve_hosted(fb, 6_int64, 7_int64, e)
      call rpc_pump_once(conn, e)
      b = raw_frame_text(fb)
      call raw_finish_fd(fb, 1_int64)
      call rpc_pump_once(conn, e)
      c = raw_frame_text(fb)
      call check_(error, a == 'RET 1 F' .and. b == 'REL 6 1' .and. c == 'REL 7 1', &
                  'param promise: got '//a//' | '//b//' | '//c)
      call rpc_conn_close(conn)
      call px_close(fb)
      call free_minted_adders()
   end subroutine t_param_promise_resolve_releases

   !> A call with onlyPromisePipeline gets no Return, as from C++. A
   !> call pipelined on it is still answered, and its Finish sends
   !> nothing either.
   subroutine t_only_pipeline_call_sends_no_return(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: conn, raw
      type(echo_srv_t), target :: echo
      type(rpc_server_t), pointer :: srv
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(call_t) :: c
      type(message_target_t) :: tgt
      type(payload_t) :: params
      character(len=:), allocatable :: a, b, d
      integer :: fa, fb, e

      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(echo)
      srv => echo%rpc
      call px_socketpair(fa, fb, e)
      call rpc_conn_init(conn, fa, srv)
      raw%fd = fb
      call send_raw_bootstrap(fb, 0_int64, e)
      call rpc_pump_once(conn, e)
      a = raw_frame_text(fb)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      c = message_call_init(msg, e)
      call call_question_id_set(c, 1_int64, e)
      call call_interface_id_set(c, ECHO_IFACE, e)
      call call_method_id_set(c, 1_int32, e)
      call call_only_promise_pipeline_set(c, .true., e)
      tgt = call_target_init(c, e)
      call message_target_imported_cap_set(tgt, 0_int64, e)
      params = call_params_init(c, e)
      call payload_content_set(params, capnp_new_struct(m, 1, 0, e), e)
      call rpc_send_message(fb, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(conn, e)
      a = raw_frame_text(fb)
      call pa_send(raw, 2_int64, 1_int64, [0])
      call rpc_pump_once(conn, e)
      b = raw_frame_text(fb)
      call raw_finish_fd(fb, 1_int64)
      call rpc_pump_once(conn, e)
      d = raw_frame_text(fb)
      call check_(error, a == '' .and. b == 'RET 2 F' .and. d == '', &
                  'only pipeline: got '//a//' | '//b//' | '//d)
      raw%fd = PX_BAD_FD
      call rpc_conn_close(conn)
      call px_close(fb)
      call free_minted_adders()
   end subroutine t_only_pipeline_call_sends_no_return

   !> A Finish sent before the Return keeps the question id until that
   !> Return comes. C++ answers such a call with a canceled Return, and
   !> taking it must leave the connection up.
   subroutine t_return_after_finish_is_legal(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: conn
      type(rpc_server_t), pointer :: none
      type(rpc_cap_t) :: cap
      type(capnp_message_t), target :: m, reply
      type(message_t) :: msg
      type(return_t) :: r
      type(payload_t) :: params
      integer(int64) :: q
      integer :: fa, fb, e
      logical :: ok

      call bind_echo_srv_t(echo)
      none => null()
      call px_socketpair(fa, fb, e)
      call rpc_conn_init(conn, fa)
      cap = rpc_cap_t()
      cap%kind = RPC_CAP_IMPORT
      cap%id = 0_int64
      call rpc_call_begin(conn, cap, ECHO_IFACE, 0, m, params, q, e)
      call payload_content_set(params, capnp_new_struct(m, 1, 1, e), e)
      call rpc_call_send(conn, m, e)
      call rpc_finish_send(conn, q, .false., e)
      call raw_next(fb, reply, msg, ok)
      if (ok) call capnp_message_free(reply)
      call raw_next(fb, reply, msg, ok)
      if (ok) call capnp_message_free(reply)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      r = message_return_init(msg, e)
      call return_answer_id_set(r, q, e)
      call return_release_param_caps_set(r, .false., e)
      call return_canceled_set(r, e)
      call rpc_send_message(fb, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(conn, e)
      call check_(error, e == CAPNP_OK .and. rpc_conn_alive(conn) .and. &
                  .not. conn%questions(int(q))%used, &
                  'a Return after Finish ends the question and keeps the connection')
      call rpc_conn_close(conn)
      call px_close(fb)
   end subroutine t_return_after_finish_is_legal

   !> Every Return for a call leaves the params to the callee, as in
   !> C++. The resultsSentElsewhere that ends a yourself call says so
   !> too, and the param cap is Released once, after that Return. The
   !> Bootstrap Return keeps the default, as `handleBootstrap` does.
   subroutine t_elsewhere_keeps_param_caps(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: conn
      type(echo_srv_t), target :: echo
      type(rpc_server_t), pointer :: srv
      character(len=:), allocatable :: a, b, c
      integer :: fa, fb, e

      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(echo)
      srv => echo%rpc
      call px_socketpair(fa, fb, e)
      call rpc_conn_init(conn, fa, srv)
      call send_raw_bootstrap(fb, 0_int64, e)
      call rpc_pump_once(conn, e)
      a = raw_frame_text(fb)
      call check_(error, a == 'RET 0 T', 'elsewhere: the Bootstrap Return, got '//a)
      call raw_param_call(fb, 1_int64, 0_int64, 1, .false., 5_int64, yourself=.true.)
      call rpc_pump_once(conn, e)
      call raw_finish_fd(fb, 1_int64)
      call rpc_pump_once(conn, e)
      a = raw_frame_text(fb)
      b = raw_frame_text(fb)
      c = raw_frame_text(fb)
      call check_(error, a == 'RET 1 F' .and. b == 'REL 5 1' .and. c == '', &
                  'elsewhere: got '//a//' | '//b//' | '//c)
      call rpc_conn_close(conn)
      call px_close(fb)
      call free_minted_adders()
   end subroutine t_elsewhere_keeps_param_caps

   !> A call that set noPromisePipelining has no pipeline, as in C++. A
   !> call made on a cap of its answer fails at once, before and after
   !> the Return, and the server never sees it.
   subroutine t_no_pipelining_answer_refuses_pipeline(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: conn, raw
      type(echo_srv_t), target :: echo
      type(rpc_server_t), pointer :: srv
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(call_t) :: c
      type(message_target_t) :: tgt
      type(payload_t) :: params
      character(len=:), allocatable :: a, reason
      integer :: fa, fb, e
      logical :: got, is_exc

      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(echo)
      srv => echo%rpc
      call px_socketpair(fa, fb, e)
      call rpc_conn_init(conn, fa, srv)
      raw%fd = fb
      call send_raw_bootstrap(fb, 0_int64, e)
      call rpc_pump_once(conn, e)
      a = raw_frame_text(fb)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      c = message_call_init(msg, e)
      call call_question_id_set(c, 1_int64, e)
      call call_interface_id_set(c, ECHO_IFACE, e)
      call call_method_id_set(c, 1_int32, e)
      call call_no_promise_pipelining_set(c, .true., e)
      tgt = call_target_init(c, e)
      call message_target_imported_cap_set(tgt, 0_int64, e)
      params = call_params_init(c, e)
      call payload_content_set(params, capnp_new_struct(m, 1, 0, e), e)
      call rpc_send_message(fb, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(conn, e)
      a = raw_frame_text(fb)
      call pa_send(raw, 2_int64, 1_int64, [0])
      call rpc_pump_once(conn, e)
      call pa_await(raw, 2_int64, got, is_exc, reason)
      call check_(error, a == 'RET 1 F' .and. got .and. is_exc, &
                  'no pipelining: the pipelined call fails')
      if (allocated(error)) return
      call check_(error, reason == 'caller specified noPromisePipelining hint, ' // &
                  'but then tried to pipeline', 'no pipelining: C++ text, got '//reason)
      raw%fd = PX_BAD_FD
      call rpc_conn_close(conn)
      call px_close(fb)
      call free_minted_adders()
   end subroutine t_no_pipelining_answer_refuses_pipeline

   !> A Finish for a queued yourself call ends it with resultsSentElsewhere,
   !> as the C++ call context does for a redirected call.
   subroutine t_finish_queued_yourself_call(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(order_srv_t), target :: inner
      type(pump_srv_t), target :: pumper
      type(rpc_server_t), pointer :: srv
      type(rpc_cap_t) :: promised
      type(capnp_message_t), target :: reply
      type(message_t) :: msg
      type(return_t) :: r
      integer(int64) :: qp
      integer :: e, n, which30
      logical :: ok

      call bind_echo_srv_t(echo)
      call bind_order_srv_t(inner)
      call bind_pump_srv_t(pumper)
      call reset_pump(pumper)
      call bind_pump_srv_t(pumper)
      pumper%mode = 1
      pumper%npump = 2
      srv => inner%rpc
      pumper%inner => srv
      call pa_pending_pair(cconn, sconn, pumper, promised, qp)
      call pa_send_cap(sconn, 30_int64, qp, [0], 55_int64, yourself=.true.)
      call raw_finish_only(sconn, 30_int64, .false.)
      call rpc_pump_once(cconn, e)
      which30 = -1
      do n = 1, 30
         call raw_next(sconn%fd, reply, msg, ok)
         if (.not. ok) exit
         if (message_which(msg) == MESSAGE_RETURN_TAG) then
            r = message_return_get(msg, e)
            if (return_answer_id_get(r) == 30_int64) which30 = return_which(r)
         end if
         call capnp_message_free(reply)
      end do
      call check_(error, which30 == RETURN_RESULTS_SENT_ELSEWHERE_TAG .and. inner%n == 0, &
                  'finish queued yourself: resultsSentElsewhere and no run')
      pumper%conn => null()
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_finish_queued_yourself_call

   !> A noPromisePipelining call on a broken target keeps that broken
   !> pipeline, as in C++. A call made on its answer gets the target's
   !> own exception, not the noPromisePipelining text.
   subroutine t_no_pipelining_broken_target(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: conn, raw
      type(echo_srv_t), target :: echo
      type(rpc_server_t), pointer :: srv
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(call_t) :: c
      type(message_target_t) :: tgt
      type(promised_answer_t) :: pa
      type(payload_t) :: params
      character(len=:), allocatable :: a, r1, r2
      character(len=*), parameter :: gone = 'Pipeline call on a request that ' // &
                                             'returned no capabilities or was already closed.'
      integer :: fa, fb, e
      logical :: got1, got2, x1, x2

      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(echo)
      srv => echo%rpc
      call px_socketpair(fa, fb, e)
      call rpc_conn_init(conn, fa, srv)
      raw%fd = fb
      call send_raw_bootstrap(fb, 0_int64, e)
      call rpc_pump_once(conn, e)
      a = raw_frame_text(fb)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      c = message_call_init(msg, e)
      call call_question_id_set(c, 1_int64, e)
      call call_interface_id_set(c, ECHO_IFACE, e)
      call call_method_id_set(c, 1_int32, e)
      call call_no_promise_pipelining_set(c, .true., e)
      tgt = call_target_init(c, e)
      pa = message_target_promised_answer_init(tgt, e)
      call promised_answer_question_id_set(pa, 9_int64, e)
      params = call_params_init(c, e)
      call payload_content_set(params, capnp_new_struct(m, 1, 0, e), e)
      call rpc_send_message(fb, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(conn, e)
      call pa_await(raw, 1_int64, got1, x1, r1)
      call pa_send(raw, 2_int64, 1_int64, [0])
      call rpc_pump_once(conn, e)
      call pa_await(raw, 2_int64, got2, x2, r2)
      call check_(error, got1 .and. x1 .and. got2 .and. x2, &
                  'broken npp target: both calls fail')
      if (allocated(error)) return
      call check_(error, r1 == gone .and. r2 == gone, &
                  'broken npp target: the target text, got '//r2)
      raw%fd = PX_BAD_FD
      call rpc_conn_close(conn)
      call px_close(fb)
   end subroutine t_no_pipelining_broken_target

   !> A deferred call answers when its server asks, as a C++ server
   !> answers when its promise resolves. Pipelined calls queue on it
   !> meanwhile. A Finish before then leaves the call to run, and its
   !> Return is canceled (rpc.c++ sendReturn after receivedFinish).
   subroutine t_deferred_call_answers_later(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: conn, raw
      type(defer_srv_t), target :: dsrv
      type(echo_srv_t), target :: echo_local
      type(rpc_server_t), pointer :: srvp, ep
      type(rpc_call_ctx_t), pointer :: ctx
      type(capnp_ptr_t) :: s
      character(len=:), allocatable :: a, r1, r2, r3
      integer :: fa, fb, e, idx, tag3
      logical :: got1, got2, got3, x1, x2, x3, early

      call bind_echo_srv_t(echo)
      call bind_defer_srv_t(dsrv)
      call bind_echo_srv_t(echo_local)
      srvp => dsrv%rpc
      ep => echo_local%rpc
      call px_socketpair(fa, fb, e)
      call rpc_conn_init(conn, fa, srvp)
      raw%fd = fb
      call send_raw_bootstrap(fb, 0_int64, e)
      call rpc_pump_once(conn, e)
      a = raw_frame_text(fb)
      call defer_raw_call(fb, 1_int64)
      call rpc_pump_once(conn, e)
      call pa_send(raw, 2_int64, 1_int64, [0])
      call rpc_pump_once(conn, e)
      call px_poll_in(fb, 0, early, e)
      ctx => rpc_deferred_ctx(conn, 1_int64)
      call check_(error, dsrv%last == 1_int64 .and. associated(ctx) .and. .not. early, &
                  'deferred: no Return before the server answers')
      if (allocated(error)) return
      idx = rpc_ctx_export_cap(ctx, ep, e)
      s = capnp_new_struct(ctx%rmsg, 0, 1, e)
      call capnp_setp(s, 0, rpc_make_cap_ptr(ctx%rmsg, idx), e)
      call payload_content_set(ctx%results, s, e)
      call rpc_deferred_return(conn, 1_int64, e)
      call pa_await(raw, 1_int64, got1, x1, r1)
      call pa_await(raw, 2_int64, got2, x2, r2)
      call check_(error, e == CAPNP_OK .and. got1 .and. .not. x1 .and. got2 .and. .not. x2, &
                  'deferred: the Return, then the queued pipelined call')
      if (allocated(error)) return
      call defer_raw_call(fb, 3_int64)
      call rpc_pump_once(conn, e)
      call raw_finish_fd(fb, 3_int64)
      call rpc_pump_once(conn, e)
      ctx => rpc_deferred_ctx(conn, 3_int64)
      call check_(error, associated(ctx), 'deferred: a Finish leaves the call running')
      if (allocated(error)) return
      call set_struct_n(ctx, 5_int64, e)
      call rpc_deferred_return(conn, 3_int64, e)
      call pa_await(raw, 3_int64, got3, x3, r3, tag=tag3)
      call check_(error, got3 .and. tag3 == RETURN_CANCELED_TAG, &
                  'deferred: Return after Finish is canceled')
      if (allocated(error)) return
      call rpc_deferred_return(conn, 3_int64, e)
      call check_(error, e == CAPNP_ERR_ARG, 'deferred: a second return is refused')
      raw%fd = PX_BAD_FD
      call rpc_conn_close(conn)
      call px_close(fb)
   end subroutine t_deferred_call_answers_later

   !> A thirdPartyHosted param this vat refuses to keep stays imported
   !> while a deferred call runs. C++ drops its vine with the params, so
   !> the Release comes with the Return.
   subroutine t_deferred_call_refused_vine(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: conn
      type(defer_srv_t), target :: dsrv
      type(rpc_server_t), pointer :: srvp
      type(rpc_call_ctx_t), pointer :: ctx
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(call_t) :: c
      type(message_target_t) :: tgt
      type(payload_t) :: params
      type(capnp_ptr_t) :: ctab
      type(cap_descriptor_t) :: cd
      character(len=:), allocatable :: a, f1, f2
      character(len=MAXHOST + 8) :: host
      integer :: fa, fb, e
      logical :: early

      call bind_echo_srv_t(echo)
      call bind_defer_srv_t(dsrv)
      srvp => dsrv%rpc
      host = repeat('h', len(host))
      call px_socketpair(fa, fb, e)
      call rpc_conn_init(conn, fa, srvp)
      call send_raw_bootstrap(fb, 0_int64, e)
      call rpc_pump_once(conn, e)
      a = raw_frame_text(fb)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      c = message_call_init(msg, e)
      call call_question_id_set(c, 1_int64, e)
      call call_interface_id_set(c, ECHO_IFACE, e)
      call call_method_id_set(c, 0_int32, e)
      tgt = call_target_init(c, e)
      call message_target_imported_cap_set(tgt, 0_int64, e)
      params = call_params_init(c, e)
      call payload_content_set(params, capnp_new_struct(m, 1, 0, e), e)
      ctab = payload_cap_table_init(params, 1_int64, e)
      cd%p = capnp_list_get_struct(ctab, 0, e)
      call rpc_write_third_party_cap(cd, host, 5000, 65261_int64, 90_int64, e)
      call rpc_send_message(fb, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(conn, e)
      call px_poll_in(fb, 50, early, e)
      call check_(error, dsrv%last == 1_int64 .and. .not. early, &
                  'refused vine: kept while the call runs')
      if (.not. allocated(error)) then
         ctx => rpc_deferred_ctx(conn, 1_int64)
         call set_struct_n(ctx, 5_int64, e)
         call rpc_deferred_return(conn, 1_int64, e)
         f1 = raw_frame_text(fb)
         f2 = raw_frame_text(fb)
         call check_(error, (f1 == 'REL 90 1' .and. f2(1:5) == 'RET 1') .or. &
                     (f2 == 'REL 90 1' .and. f1(1:5) == 'RET 1'), &
                     'refused vine: released with the Return, got '//f1//' '//f2)
      end if
      call rpc_conn_close(conn)
      call px_close(fb)
   end subroutine t_deferred_call_refused_vine

   subroutine defer_raw_call(fd, q)
      integer, intent(in) :: fd
      integer(int64), intent(in) :: q
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(call_t) :: c
      type(message_target_t) :: tgt
      type(payload_t) :: params
      integer :: e
      call bind_echo_srv_t(echo)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      c = message_call_init(msg, e)
      call call_question_id_set(c, q, e)
      call call_interface_id_set(c, ECHO_IFACE, e)
      call call_method_id_set(c, 0_int32, e)
      tgt = call_target_init(c, e)
      call message_target_imported_cap_set(tgt, 0_int64, e)
      params = call_params_init(c, e)
      call payload_content_set(params, capnp_new_struct(m, 1, 0, e), e)
      call rpc_send_message(fd, m, e)
      call capnp_message_free(m)
   end subroutine defer_raw_call

   subroutine set_struct_n(ctx, n, err)
      type(rpc_call_ctx_t), intent(inout) :: ctx
      integer(int64), intent(in) :: n
      integer, intent(out) :: err
      type(capnp_ptr_t) :: s
      call bind_echo_srv_t(echo)
      s = capnp_new_struct(ctx%rmsg, 1, 0, err)
      if (err == CAPNP_OK) call capnp_set_i64(s, 0_int64, n, err)
      if (err == CAPNP_OK) call payload_content_set(ctx%results, s, err)
   end subroutine set_struct_n

   !> A call queued on a pending answer takes its param caps when it
   !> arrives, as C++ imports them in handleCall. A Resolve of a param
   !> promise meanwhile releases the promise, and the call ends by
   !> releasing what it resolved to.
   subroutine t_queued_call_param_promise_resolve(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: conn
      type(defer_srv_t), target :: dsrv
      type(echo_srv_t), target :: echo_local
      type(rpc_server_t), pointer :: srvp, ep
      type(rpc_call_ctx_t), pointer :: ctx
      type(capnp_ptr_t) :: s
      character(len=:), allocatable :: a, rel1, ret1, ret2, rel2
      integer :: fa, fb, e, idx

      call bind_echo_srv_t(echo)
      call bind_defer_srv_t(dsrv)
      call bind_echo_srv_t(echo_local)
      srvp => dsrv%rpc
      ep => echo_local%rpc
      call px_socketpair(fa, fb, e)
      call rpc_conn_init(conn, fa, srvp)
      call send_raw_bootstrap(fb, 0_int64, e)
      call rpc_pump_once(conn, e)
      a = raw_frame_text(fb)
      call defer_raw_call(fb, 1_int64)
      call rpc_pump_once(conn, e)
      call raw_pa_promise_call(fb, 2_int64, 1_int64, 40_int64)
      call rpc_pump_once(conn, e)
      call send_resolve_hosted(fb, 40_int64, 41_int64, e)
      call rpc_pump_once(conn, e)
      rel1 = raw_frame_text(fb)
      ctx => rpc_deferred_ctx(conn, 1_int64)
      idx = rpc_ctx_export_cap(ctx, ep, e)
      s = capnp_new_struct(ctx%rmsg, 0, 1, e)
      call capnp_setp(s, 0, rpc_make_cap_ptr(ctx%rmsg, idx), e)
      call payload_content_set(ctx%results, s, e)
      call rpc_deferred_return(conn, 1_int64, e)
      ret1 = raw_frame_text(fb)
      ret2 = raw_frame_text(fb)
      call raw_finish_fd(fb, 2_int64)
      call rpc_pump_once(conn, e)
      rel2 = raw_frame_text(fb)
      call check_(error, rel1 == 'REL 40 1', 'queued call: Resolve releases the promise, got '//rel1)
      if (allocated(error)) return
      call check_(error, ret1 == 'RET 1 F' .and. ret2 == 'RET 2 F' .and. rel2 == 'REL 41 1', &
                  'queued call: the resolved cap goes with the call, got '//ret1//'|'//ret2// &
                  '|'//rel2)
      call rpc_conn_close(conn)
      call px_close(fb)
   end subroutine t_queued_call_param_promise_resolve

   !> Call echo on pointer 0 of answer `aq`. The params content is cap 0,
   !> senderPromise `id`.
   subroutine raw_pa_promise_call(fd, q, aq, id)
      integer, intent(in) :: fd
      integer(int64), intent(in) :: q, aq, id
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(call_t) :: c
      type(message_target_t) :: tgt
      type(promised_answer_t) :: pa
      type(promised_answer_op_t) :: op
      type(capnp_ptr_t) :: ops, ctab
      type(cap_descriptor_t) :: cd
      type(payload_t) :: params
      integer :: e
      call bind_echo_srv_t(echo)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      c = message_call_init(msg, e)
      call call_question_id_set(c, q, e)
      call call_interface_id_set(c, ECHO_IFACE, e)
      call call_method_id_set(c, 0_int32, e)
      tgt = call_target_init(c, e)
      pa = message_target_promised_answer_init(tgt, e)
      call promised_answer_question_id_set(pa, aq, e)
      ops = promised_answer_transform_init(pa, 1_int64, e)
      op%p = capnp_list_get_struct(ops, 0, e)
      call promised_answer_op_get_pointer_field_set(op, 0_int32, e)
      params = call_params_init(c, e)
      call payload_content_set(params, rpc_make_cap_ptr(m, 0), e)
      ctab = payload_cap_table_init(params, 1_int64, e)
      cd%p = capnp_list_get_struct(ctab, 0, e)
      call cap_descriptor_sender_promise_set(cd, id, e)
      call rpc_send_message(fd, m, e)
      call capnp_message_free(m)
   end subroutine raw_pa_promise_call

   !> A param promise that resolves to another promise is followed by
   !> its new id, so a Resolve of that id releases it in turn. The
   !> final cap goes at Finish.
   subroutine t_param_promise_resolves_twice(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: conn
      type(echo_srv_t), target :: echo
      type(rpc_server_t), pointer :: srv
      character(len=:), allocatable :: a, b, c, d
      integer :: fa, fb, e

      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(echo)
      srv => echo%rpc
      call px_socketpair(fa, fb, e)
      call rpc_conn_init(conn, fa, srv)
      call send_raw_bootstrap(fb, 0_int64, e)
      call rpc_pump_once(conn, e)
      a = raw_frame_text(fb)
      call raw_param_call(fb, 1_int64, 0_int64, 1, .true., 6_int64)
      call rpc_pump_once(conn, e)
      a = raw_frame_text(fb)
      call send_resolve_promise(fb, 6_int64, 7_int64, e)
      call rpc_pump_once(conn, e)
      b = raw_frame_text(fb)
      call send_resolve_hosted(fb, 7_int64, 8_int64, e)
      call rpc_pump_once(conn, e)
      c = raw_frame_text(fb)
      call raw_finish_fd(fb, 1_int64)
      call rpc_pump_once(conn, e)
      d = raw_frame_text(fb)
      call check_(error, a == 'RET 1 F' .and. b == 'REL 6 1' .and. c == 'REL 7 1' .and. &
                  d == 'REL 8 1', 'param promise twice: got '//a//' | '//b//' | '//c//' | '//d)
      call rpc_conn_close(conn)
      call px_close(fb)
      call free_minted_adders()
   end subroutine t_param_promise_resolves_twice

   subroutine send_resolve_promise(peer_fd, promise_id, next, e)
      integer, intent(in) :: peer_fd
      integer(int64), intent(in) :: promise_id, next
      integer, intent(out) :: e
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(resolve_t) :: rv
      type(cap_descriptor_t) :: cd
      call bind_echo_srv_t(echo)
      call capnp_message_init_builder(m, e)
      if (e /= CAPNP_OK) return
      msg = message_new_root(m, e)
      rv = message_resolve_init(msg, e)
      call resolve_promise_id_set(rv, promise_id, e)
      cd = resolve_cap_init(rv, e)
      call cap_descriptor_sender_promise_set(cd, next, e)
      if (e /= CAPNP_OK) return
      call rpc_send_message(peer_fd, m, e)
      call capnp_message_free(m)
   end subroutine send_resolve_promise

   !> A forwarded call sends on only the caps its content points to,
   !> numbered from zero, as C++ copies the params and injects each cap
   !> it meets. A cap table entry nothing points to stays behind.
   subroutine t_forward_drops_unreferenced_caps(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(peer_cap_srv_t), target :: local_peer_cap
      type(rpc_server_t), pointer :: srv
      type(capnp_message_t), target :: reply
      type(message_t) :: msg
      type(call_t) :: c
      type(payload_t) :: pl
      type(capnp_ptr_t) :: ctab, content
      type(cap_descriptor_t) :: cd
      integer(int64) :: qboot, qadder, eid, ncaps, rh
      integer :: e, n
      logical :: ok, seen

      call bind_echo_srv_t(echo)
      call bind_peer_cap_srv_t(local_peer_cap)
      local_peer_cap%peer_id = 77_int64
      srv => local_peer_cap%rpc
      call ra_pair(cconn, sconn, srv, qboot, qadder, eid)
      call pa_send_cap(sconn, 30_int64, qadder, [0], 55_int64, spare=54_int64)
      call rpc_pump_once(cconn, e)
      seen = .false.
      ncaps = -1_int64
      rh = -1_int64
      do n = 1, 4
         call raw_next(sconn%fd, reply, msg, ok)
         if (.not. ok) exit
         if (message_which(msg) == MESSAGE_CALL_TAG .and. .not. seen) then
            c = message_call_get(msg, e)
            if (call_send_results_to_which(c) == CALL_SEND_RESULTS_TO_YOURSELF_TAG) then
               seen = .true.
               pl = call_params_get(c, e)
               content = payload_content_get(pl, e)
               ctab = payload_cap_table_get(pl, e)
               ncaps = capnp_list_len(ctab)
               if (ncaps == 1_int64 .and. content%kind == CAPNP_PK_CAP .and. &
                   content%capidx == 0_int64) then
                  cd%p = capnp_list_get_struct(ctab, 0, e)
                  if (cap_descriptor_which(cd) == CAP_DESCRIPTOR_RECEIVER_HOSTED_TAG) &
                     rh = cap_descriptor_receiver_hosted_get(cd)
               end if
            end if
         end if
         call capnp_message_free(reply)
      end do
      call check_(error, seen .and. ncaps == 1_int64 .and. rh == 55_int64, &
                  'forward caps: only the referenced cap goes on')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_forward_drops_unreferenced_caps

   !> A result kept off the wire (onlyPromisePipeline) has an owned export
   !> on the answer's pin alone. A call on that answer that returns the
   !> server exports it under an id, and Finish frees the pin, not that
   !> export.
   subroutine t_kept_result_export_reexported(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(selfie_maker_t), target :: maker
      type(rpc_server_t), pointer :: srv, none
      type(rpc_cap_t) :: boot, pcap, ncap
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(call_t) :: c
      type(payload_t) :: params
      type(capnp_ptr_t) :: content
      integer(int64) :: qboot, qmake, q2, q3
      integer :: fa, fb, e

      call bind_echo_srv_t(echo)
      call bind_selfie_maker_t(maker)
      selfie_finals = 0
      srv => maker%rpc
      none => null()
      call px_socketpair(fa, fb, e)
      call rpc_conn_init(cconn, fa, srv)
      call rpc_conn_init(sconn, fb)
      call rpc_bootstrap_send(sconn, boot, e)
      qboot = boot%id
      call rpc_pump_once(cconn, e)
      call rpc_wait(sconn, qboot, e)
      call rpc_result_cap(sconn, qboot, [integer ::], boot, e)
      call rpc_call_begin(sconn, boot, ECHO_IFACE, 1, m, params, qmake, e)
      msg = message_read_root(m, e)
      c = message_call_get(msg, e)
      call call_only_promise_pipeline_set(c, .true., e)
      call payload_content_set(params, capnp_new_struct(m, 1, 0, e), e)
      call rpc_call_send(sconn, m, e)
      call rpc_pump_once(cconn, e)
      pcap = rpc_pipeline_cap(sconn, qmake, [0])
      call rpc_call_begin(sconn, pcap, ECHO_IFACE, 0, m, params, q2, e)
      call payload_content_set(params, capnp_new_struct(m, 1, 0, e), e)
      call rpc_call_send(sconn, m, e)
      call rpc_pump_once(cconn, e)
      call rpc_wait(sconn, q2, e)
      call rpc_result_cap(sconn, q2, [0], ncap, e)
      call check_(error, e == CAPNP_OK .and. ncap%kind == RPC_CAP_IMPORT, &
                  'kept result: the server is exported')
      if (allocated(error)) return
      call raw_finish(cconn, sconn, qmake, .false.)
      call check_(error, selfie_finals == 0, &
                  'kept result: the Finish keeps the server of a live export')
      if (.not. allocated(error)) then
         call rpc_call_begin(sconn, ncap, ECHO_IFACE, 1, m, params, q3, e)
         call payload_content_set(params, capnp_new_struct(m, 1, 0, e), e)
         call rpc_call_send(sconn, m, e)
         call rpc_pump_once(cconn, e)
         call rpc_wait(sconn, q3, e)
         call rpc_result_content(sconn, q3, content, e)
         call check_(error, e == CAPNP_OK .and. capnp_get_i64(content, 0_int64) == 0_int64, &
                     'kept result: the export answers')
      end if
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
      if (.not. allocated(error)) &
         call check_(error, selfie_finals == 1, 'kept result: the server is freed once')
   end subroutine t_kept_result_export_reexported

   !> An owned result export the peer released to zero lives on the
   !> answer's pin. A call on that answer that returns the server again
   !> exports it under a new id, and that export owns the server beside
   !> the pinned one: Finish frees the pin, not the live export.
   subroutine t_pinned_export_reexported(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(selfie_maker_t), target :: maker
      type(rpc_server_t), pointer :: srv
      type(rpc_cap_t) :: acap, pcap, ncap
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(release_t) :: rel
      type(payload_t) :: params
      type(capnp_ptr_t) :: content
      integer(int64) :: qboot, qmake, eid, q2, q3, aid
      integer :: e

      call bind_echo_srv_t(echo)
      call bind_selfie_maker_t(maker)
      selfie_finals = 0
      srv => maker%rpc
      call ra_pair(cconn, sconn, srv, qboot, qmake, eid)
      call rpc_result_cap(sconn, qmake, [0], acap, e)
      aid = acap%id
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      rel = message_release_init(msg, e)
      call release_id_set(rel, aid, e)
      call release_reference_count_set(rel, 1_int64, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(cconn, e)
      pcap = rpc_pipeline_cap(sconn, qmake, [0])
      call rpc_call_begin(sconn, pcap, ECHO_IFACE, 0, m, params, q2, e)
      call payload_content_set(params, capnp_new_struct(m, 1, 0, e), e)
      call rpc_call_send(sconn, m, e)
      call rpc_pump_once(cconn, e)
      call rpc_wait(sconn, q2, e)
      call rpc_result_cap(sconn, q2, [0], ncap, e)
      call check_(error, e == CAPNP_OK .and. ncap%kind == RPC_CAP_IMPORT, &
                  'pinned export: the server is exported again')
      if (allocated(error)) return
      call raw_finish(cconn, sconn, qmake, .false.)
      call check_(error, selfie_finals == 0, &
                  'pinned export: the Finish keeps the server of a live export')
      if (.not. allocated(error)) then
         call rpc_call_begin(sconn, ncap, ECHO_IFACE, 1, m, params, q3, e)
         call payload_content_set(params, capnp_new_struct(m, 1, 0, e), e)
         call rpc_call_send(sconn, m, e)
         call rpc_pump_once(cconn, e)
         call rpc_wait(sconn, q3, e)
         call rpc_result_content(sconn, q3, content, e)
         call check_(error, e == CAPNP_OK .and. capnp_get_i64(content, 0_int64) == 0_int64, &
                     'pinned export: the new export answers')
      end if
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
      if (.not. allocated(error)) &
         call check_(error, selfie_finals == 1, 'pinned export: the server is freed once')
   end subroutine t_pinned_export_reexported

   !> A result export the peer released to zero has a free id in C++,
   !> though the answer pipeline still holds its server. The next export
   !> takes that id, and a Finish that releases result caps then drops
   !> a ref of the new export (rpc.c++ releaseExport) instead of aborting.
   subroutine t_released_result_export_id_reused(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: srv
      type(rpc_cap_t) :: boot, acap, bcap
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(release_t) :: rel
      type(payload_t) :: params
      integer(int64) :: qboot, qadder, eid, q2, aid
      integer :: e

      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      srv => local_echo%rpc
      call ra_pair(cconn, sconn, srv, qboot, qadder, eid)
      call rpc_result_cap(sconn, qadder, [0], acap, e)
      aid = acap%id
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      rel = message_release_init(msg, e)
      call release_id_set(rel, aid, e)
      call release_reference_count_set(rel, 1_int64, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(cconn, e)
      call rpc_result_cap(sconn, qboot, [integer ::], boot, e)
      call rpc_call_begin(sconn, boot, ECHO_IFACE, 1, m, params, q2, e)
      call payload_content_set(params, capnp_new_struct(m, 1, 0, e), e)
      call rpc_call_send(sconn, m, e)
      call rpc_pump_once(cconn, e)
      call rpc_wait(sconn, q2, e)
      call rpc_result_cap(sconn, q2, [0], bcap, e)
      call check_(error, e == CAPNP_OK .and. bcap%id == aid, &
                  'released export: the next export takes its id')
      if (allocated(error)) return
      call raw_finish(cconn, sconn, qadder, .true.)
      call check_(error, rpc_conn_alive(cconn) .and. cconn%exports(int(aid))%refcount == 0, &
                  'released export: the Finish drops the ref of the new export')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_released_result_export_id_reused

   !> A call that may not tail-call goes on as a plain call, as C++
   !> directTailCall sends it and copies the response. Under
   !> noPromisePipelining the question is finished before our Return.
   subroutine t_npp_call_forwards_plain(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(peer_cap_srv_t), target :: local_peer_cap
      type(rpc_server_t), pointer :: srv
      type(capnp_message_t), target :: reply
      type(message_t) :: msg
      type(call_t) :: c
      type(return_t) :: r
      type(finish_t) :: f
      integer(int64) :: qboot, qadder, eid, fq, finq, retq
      integer :: e, n, which, rwhich
      logical :: ok, npp, fin_first

      call bind_echo_srv_t(echo)
      call bind_peer_cap_srv_t(local_peer_cap)
      local_peer_cap%peer_id = 77_int64
      srv => local_peer_cap%rpc
      call ra_pair(cconn, sconn, srv, qboot, qadder, eid)
      call pa_send_cap(sconn, 30_int64, qadder, [0], 55_int64, npp=.true.)
      call rpc_pump_once(cconn, e)
      fq = -1_int64
      which = -1
      npp = .false.
      do n = 1, 4
         call raw_next(sconn%fd, reply, msg, ok)
         if (.not. ok) exit
         if (message_which(msg) == MESSAGE_CALL_TAG) then
            c = message_call_get(msg, e)
            fq = call_question_id_get(c)
            which = call_send_results_to_which(c)
            npp = call_no_promise_pipelining_get(c)
            call capnp_message_free(reply)
            exit
         end if
         call capnp_message_free(reply)
      end do
      call check_(error, fq >= 0_int64 .and. which == CALL_SEND_RESULTS_TO_CALLER_TAG .and. npp, &
                  'npp forward: a plain call with the hint goes on')
      if (allocated(error)) return
      call send_raw_return(sconn%fd, fq, 'results', e)
      call rpc_pump_once(cconn, e)
      finq = -1_int64
      retq = -1_int64
      rwhich = -1
      fin_first = .false.
      do n = 1, 4
         call raw_next(sconn%fd, reply, msg, ok)
         if (.not. ok) exit
         select case (message_which(msg))
         case (MESSAGE_FINISH_TAG)
            f = message_finish_get(msg, e)
            finq = finish_question_id_get(f)
            fin_first = retq < 0_int64
         case (MESSAGE_RETURN_TAG)
            r = message_return_get(msg, e)
            retq = return_answer_id_get(r)
            rwhich = return_which(r)
         end select
         call capnp_message_free(reply)
         if (retq >= 0_int64) exit
      end do
      call check_(error, finq == fq .and. fin_first .and. retq == 30_int64 .and. &
                  rwhich == RETURN_RESULTS_TAG, &
                  'npp forward: Finish, then the copied results')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_npp_call_forwards_plain

   !> A yourself call whose plain forward fails has no pipeline left, so
   !> C++ finishes the forwarded question as soon as it returns.
   subroutine t_failed_plain_forward_finishes(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(peer_cap_srv_t), target :: local_peer_cap
      type(rpc_server_t), pointer :: srv
      type(capnp_message_t), target :: reply
      type(message_t) :: msg
      type(call_t) :: c
      type(finish_t) :: f
      integer(int64) :: qboot, qadder, eid, fq, finq
      integer :: e, n, which
      logical :: ok

      call bind_echo_srv_t(echo)
      call bind_peer_cap_srv_t(local_peer_cap)
      local_peer_cap%peer_id = 77_int64
      srv => local_peer_cap%rpc
      call ra_pair(cconn, sconn, srv, qboot, qadder, eid)
      call pa_send_cap(sconn, 30_int64, qadder, [0], 55_int64, yourself=.true.)
      call rpc_pump_once(cconn, e)
      fq = -1_int64
      which = -1
      do n = 1, 4
         call raw_next(sconn%fd, reply, msg, ok)
         if (.not. ok) exit
         if (message_which(msg) == MESSAGE_CALL_TAG) then
            c = message_call_get(msg, e)
            fq = call_question_id_get(c)
            which = call_send_results_to_which(c)
            call capnp_message_free(reply)
            exit
         end if
         call capnp_message_free(reply)
      end do
      call check_(error, fq >= 0_int64 .and. which == CALL_SEND_RESULTS_TO_CALLER_TAG, &
                  'failed forward: a yourself call goes on as a plain call')
      if (allocated(error)) return
      call send_raw_return(sconn%fd, fq, 'exception', e)
      call rpc_pump_once(cconn, e)
      finq = -1_int64
      do n = 1, 4
         call raw_next(sconn%fd, reply, msg, ok)
         if (.not. ok) exit
         if (message_which(msg) == MESSAGE_FINISH_TAG) then
            f = message_finish_get(msg, e)
            finq = finish_question_id_get(f)
         end if
         call capnp_message_free(reply)
      end do
      call check_(error, finq == fq, 'failed forward: the question is finished at its Return')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_failed_plain_forward_finishes

   !> C++ assigns export ids as it writes a Return. An
   !> onlyPromisePipeline call sends none, so the caps in its results
   !> leave the next id free.
   subroutine t_quiet_results_take_no_export_id(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: conn
      type(many_caps_srv_t), target :: many
      type(rpc_server_t), pointer :: srvp
      character(len=:), allocatable :: a
      integer(int64) :: id
      integer :: fa, fb, e

      call bind_echo_srv_t(echo)
      call bind_many_caps_srv_t(many)
      many%ncaps = 1
      srvp => many%rpc
      call px_socketpair(fa, fb, e)
      call rpc_conn_init(conn, fa, srvp)
      call send_raw_bootstrap(fb, 0_int64, e)
      call rpc_pump_once(conn, e)
      a = raw_frame_text(fb)
      call send_raw_call(fb, 1_int64, 0_int64, e, opp=.true.)
      call rpc_pump_once(conn, e)
      call send_raw_call(fb, 2_int64, 0_int64, e)
      call rpc_pump_once(conn, e)
      id = raw_return_hosted(fb, 2_int64)
      call check_(error, id == 1_int64, 'quiet results: the next export takes id 1')
      call rpc_conn_close(conn)
      call px_close(fb)
   end subroutine t_quiet_results_take_no_export_id

   !> The first senderHosted id in the Return for `q`, or -1.
   function raw_return_hosted(fd, q) result(id)
      integer, intent(in) :: fd
      integer(int64), intent(in) :: q
      integer(int64) :: id
      type(capnp_message_t), target :: reply
      type(message_t) :: msg
      type(return_t) :: r
      type(payload_t) :: pl
      type(capnp_ptr_t) :: ctab
      type(cap_descriptor_t) :: cd
      integer :: n, e
      logical :: ok
      call bind_echo_srv_t(echo)
      id = -1_int64
      do n = 1, 4
         call raw_next(fd, reply, msg, ok)
         if (.not. ok) return
         if (message_which(msg) == MESSAGE_RETURN_TAG) then
            r = message_return_get(msg, e)
            if (return_answer_id_get(r) == q .and. return_which(r) == RETURN_RESULTS_TAG) then
               pl = return_results_get(r, e)
               ctab = payload_cap_table_get(pl, e)
               if (capnp_list_len(ctab) > 0_int64) then
                  cd%p = capnp_list_get_struct(ctab, 0, e)
                  if (cap_descriptor_which(cd) == CAP_DESCRIPTOR_SENDER_HOSTED_TAG) &
                     id = cap_descriptor_sender_hosted_get(cd)
               end if
               call capnp_message_free(reply)
               return
            end if
         end if
         call capnp_message_free(reply)
      end do
   end function raw_return_hosted

   !> Once a noPromisePipelining call has returned caps, C++ walks the
   !> results before it asks the disabled pipeline. A walk through a
   !> capability pointer aborts, as for any returned answer.
   subroutine t_npp_walk_aborts_on_bad_path(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: conn
      type(many_caps_srv_t), target :: many
      type(rpc_server_t), pointer :: srvp
      character(len=:), allocatable :: a, why
      integer(int64) :: id
      integer :: fa, fb, e

      call bind_echo_srv_t(echo)
      call bind_many_caps_srv_t(many)
      many%ncaps = 1
      srvp => many%rpc
      call px_socketpair(fa, fb, e)
      call rpc_conn_init(conn, fa, srvp)
      call send_raw_bootstrap(fb, 0_int64, e)
      call rpc_pump_once(conn, e)
      a = raw_frame_text(fb)
      call send_raw_call(fb, 1_int64, 0_int64, e, npp=.true.)
      call rpc_pump_once(conn, e)
      id = raw_return_hosted(fb, 1_int64)
      call raw_pa_ops_call(fb, 2_int64, 1_int64, [0, 0])
      call rpc_pump_once(conn, e)
      why = rpc_conn_reason(conn)
      call check_(error, id >= 0_int64 .and. .not. rpc_conn_alive(conn) .and. &
                  index(why, 'non-struct pointer') > 0, &
                  'npp walk: a walk through a cap aborts, got '//why)
      call rpc_conn_close(conn)
      call px_close(fb)
   end subroutine t_npp_walk_aborts_on_bad_path

   !> Call echo on answer `aq` through pointer fields `fields`, with
   !> empty params.
   subroutine raw_pa_ops_call(fd, q, aq, fields)
      integer, intent(in) :: fd
      integer(int64), intent(in) :: q, aq
      integer, intent(in) :: fields(:)
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(call_t) :: c
      type(message_target_t) :: tgt
      type(promised_answer_t) :: pa
      type(promised_answer_op_t) :: op
      type(capnp_ptr_t) :: ops
      type(payload_t) :: params
      integer :: i, e
      call bind_echo_srv_t(echo)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      c = message_call_init(msg, e)
      call call_question_id_set(c, q, e)
      call call_interface_id_set(c, ECHO_IFACE, e)
      call call_method_id_set(c, 0_int32, e)
      tgt = call_target_init(c, e)
      pa = message_target_promised_answer_init(tgt, e)
      call promised_answer_question_id_set(pa, aq, e)
      ops = promised_answer_transform_init(pa, int(size(fields), int64), e)
      do i = 1, size(fields)
         op%p = capnp_list_get_struct(ops, i - 1, e)
         call promised_answer_op_get_pointer_field_set(op, int(fields(i), int32), e)
      end do
      params = call_params_init(c, e)
      call payload_content_set(params, capnp_new_struct(m, 0, 0, e), e)
      call rpc_send_message(fd, m, e)
      call capnp_message_free(m)
   end subroutine raw_pa_ops_call

   !> A forward that writes a param promise back to its host counts as a
   !> call on the promise (rpc.c++ PromiseClient::writeDescriptor). When
   !> it resolves to one of our exports, a Disembargo goes out first.
   subroutine t_forwarded_promise_resolve_disembargo(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(peer_cap_srv_t), target :: local_peer_cap
      type(rpc_server_t), pointer :: srv
      type(capnp_message_t), target :: reply
      type(message_t) :: msg
      type(disembargo_t) :: d
      type(message_target_t) :: tgt
      type(release_t) :: rel
      integer(int64) :: qboot, qadder, eid, dis_target, rel_id
      integer :: e, n
      logical :: ok, seen_call, dis_first

      call bind_echo_srv_t(echo)
      call bind_peer_cap_srv_t(local_peer_cap)
      local_peer_cap%peer_id = 77_int64
      srv => local_peer_cap%rpc
      call ra_pair(cconn, sconn, srv, qboot, qadder, eid)
      call raw_pa_promise_call(sconn%fd, 30_int64, qadder, 40_int64)
      call rpc_pump_once(cconn, e)
      seen_call = .false.
      do n = 1, 4
         call raw_next(sconn%fd, reply, msg, ok)
         if (.not. ok) exit
         seen_call = message_which(msg) == MESSAGE_CALL_TAG
         call capnp_message_free(reply)
         if (seen_call) exit
      end do
      call check_(error, seen_call, 'forwarded promise: the call goes on')
      if (allocated(error)) return
      call send_resolve_hosted(sconn%fd, 40_int64, eid, e, receiver=.true.)
      call rpc_pump_once(cconn, e)
      dis_target = -1_int64
      rel_id = -1_int64
      dis_first = .false.
      do n = 1, 4
         call raw_next(sconn%fd, reply, msg, ok)
         if (.not. ok) exit
         select case (message_which(msg))
         case (MESSAGE_DISEMBARGO_TAG)
            d = message_disembargo_get(msg, e)
            if (disembargo_context_which(d) == DISEMBARGO_CONTEXT_SENDER_LOOPBACK_TAG) then
               tgt = disembargo_target_get(d, e)
               dis_target = message_target_imported_cap_get(tgt)
               dis_first = rel_id < 0_int64
            end if
         case (MESSAGE_RELEASE_TAG)
            rel = message_release_get(msg, e)
            rel_id = release_id_get(rel)
         end select
         call capnp_message_free(reply)
         if (rel_id >= 0_int64) exit
      end do
      call check_(error, dis_target == 40_int64 .and. dis_first .and. rel_id == 40_int64, &
                  'forwarded promise: senderLoopback, then the Release')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_forwarded_promise_resolve_disembargo

   !> A deferred call keeps its server, while C++ frees the export id
   !> once the peer releases it. A new export then takes that id.
   subroutine t_deferred_call_frees_released_id(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: conn
      type(defer_srv_t), target :: dsrv
      type(echo_srv_t), target :: echo_local
      type(rpc_server_t), pointer :: srvp, ep
      type(rpc_call_ctx_t), pointer :: ctx
      type(capnp_ptr_t) :: s
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(release_t) :: rel
      character(len=:), allocatable :: a
      integer(int64) :: id
      integer :: fa, fb, e, idx

      call bind_echo_srv_t(echo)
      call bind_defer_srv_t(dsrv)
      call bind_echo_srv_t(echo_local)
      srvp => dsrv%rpc
      ep => echo_local%rpc
      call px_socketpair(fa, fb, e)
      call rpc_conn_init(conn, fa, srvp)
      call send_raw_bootstrap(fb, 0_int64, e)
      call rpc_pump_once(conn, e)
      a = raw_frame_text(fb)
      call raw_finish_fd(fb, 0_int64)
      call rpc_pump_once(conn, e)
      call defer_raw_call(fb, 1_int64)
      call rpc_pump_once(conn, e)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      rel = message_release_init(msg, e)
      call release_id_set(rel, 0_int64, e)
      call release_reference_count_set(rel, 1_int64, e)
      call rpc_send_message(fb, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(conn, e)
      ctx => rpc_deferred_ctx(conn, 1_int64)
      call check_(error, associated(ctx), 'deferred id: the call is still deferred')
      if (allocated(error)) return
      idx = rpc_ctx_export_cap(ctx, ep, e)
      s = capnp_new_struct(ctx%rmsg, 0, 1, e)
      call capnp_setp(s, 0, rpc_make_cap_ptr(ctx%rmsg, idx), e)
      call payload_content_set(ctx%results, s, e)
      call rpc_deferred_return(conn, 1_int64, e)
      id = raw_return_hosted(fb, 1_int64)
      call check_(error, id == 0_int64, 'deferred id: the new export takes the freed id 0')
      call rpc_conn_close(conn)
      call px_close(fb)
   end subroutine t_deferred_call_frees_released_id

   subroutine table_stream_send(self, bytes, err)
      type(table_stream_t), intent(inout) :: self
      integer(int8), intent(inout), target :: bytes(:)
      integer, intent(out) :: err
      call bind_echo_srv_t(echo)
      err = CAPNP_ERR_IO
      if (size(bytes) < 0) self%pos = 0_int64
   end subroutine table_stream_send

   subroutine table_stream_recv(self, bytes, err)
      type(table_stream_t), intent(inout) :: self
      integer(int8), intent(inout), target :: bytes(:)
      integer, intent(out) :: err
      integer(int8) :: head(0:3)
      integer(int64) :: k, n, table_end
      call bind_echo_srv_t(echo)
      n = size(bytes, kind=int64)
      table_end = (self%nsegs + 1_int64)*4_int64
      call cp_put_i32(head, 0_int64, int(self%nsegs - 1_int64, int32))
      bytes = -1_int8
      do k = self%pos, min(3_int64, self%pos + n - 1_int64)
         bytes(k - self%pos + 1_int64) = head(k)
      end do
      if (table_end < self%pos + n) bytes(max(1_int64, table_end - self%pos + 1_int64):) = 0_int8
      self%pos = self%pos + n
      err = CAPNP_OK
      if (self%pos > table_end + 8_int64) err = CAPNP_ERR_IO
   end subroutine table_stream_recv

   subroutine table_stream_poll(self, timeout_ms, readable, err)
      type(table_stream_t), intent(inout) :: self
      integer, intent(in) :: timeout_ms
      logical, intent(out) :: readable
      integer, intent(out) :: err
      call bind_echo_srv_t(echo)
      readable = .true.
      err = CAPNP_OK
      if (timeout_ms < 0) self%pos = 0_int64
   end subroutine table_stream_poll

   subroutine table_stream_close(self)
      type(table_stream_t), intent(inout) :: self
      call bind_echo_srv_t(echo)
      self%pos = 0_int64
   end subroutine table_stream_close

   !> 2**28 + 1 segments of 0xFFFFFFFF words: the word count fits in 64
   !> bits but its byte count does not. Reading it must be a framing error.
   subroutine t_framing_segment_size_overflow(error)
      type(error_type), allocatable, intent(out) :: error
      type(table_stream_t) :: table
      type(capnp_message_t) :: dst
      character(len=:), allocatable :: why
      integer :: e
      call bind_echo_srv_t(echo)
      call bind_table_stream_t(table)
      table%nsegs = 268435457_int64
      call rpc_recv_message(table%rpc_byte_stream_t, dst, e, traversal_words=huge(0_int64), detail=why)
      call check_(error, e == CAPNP_ERR_FRAMING, 'size overflow: framing error')
      call check_(error, dst%nsegs == 0, 'size overflow: message empty')
      call check_(error, table%pos <= (table%nsegs + 2_int64)*4_int64, &
                  'size overflow: no body is read')
      call capnp_message_free(dst)
   end subroutine t_framing_segment_size_overflow

   !> A promise resolved through ten more promises to a hosted capability:
   !> releasing the first handle releases the terminal import.
   subroutine t_resolve_long_chain_release(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: local_echo
      type(rpc_server_t), pointer :: boot
      type(rpc_cap_t) :: cap, p1
      type(capnp_message_t), target :: m, reply
      type(message_t) :: msg
      type(return_t) :: r
      type(resolve_t) :: rv
      type(payload_t) :: params, results
      type(cap_descriptor_t) :: cd
      type(capnp_ptr_t) :: ctab
      integer, parameter :: links = 10
      integer :: fa, fb, e, k
      integer(int64) :: qboot, q1
      logical :: readable
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(local_echo)
      call px_socketpair(fa, fb, e)
      boot => local_echo%rpc
      call rpc_conn_init(sconn, fb, boot)
      boot => null()
      call rpc_conn_init(cconn, fa)
      call rpc_bootstrap_send(cconn, cap, e)
      qboot = cap%id
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, qboot, e)
      call rpc_result_cap(cconn, qboot, [integer ::], cap, e)

      call rpc_call_begin(cconn, cap, 1_int64, 0, m, params, q1, e)
      call capnp_message_free(m)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      r = message_return_init(msg, e)
      call return_answer_id_set(r, q1, e)
      results = return_results_init(r, e)
      call payload_content_set(results, rpc_make_cap_ptr(m, 0), e)
      ctab = payload_cap_table_init(results, 1_int64, e)
      cd%p = capnp_list_get_struct(ctab, 0, e)
      call cap_descriptor_sender_promise_set(cd, 1_int64, e)
      call rpc_send_message(sconn%fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(cconn, e)
      call rpc_result_cap(cconn, q1, [integer ::], p1, e)
      call check_(error, e == CAPNP_OK, 'long chain: first promise received')

      ! Promise k resolves to promise k + 1; the last resolves to hosted 50.
      do k = 1, links + 1
         call capnp_message_init_builder(m, e)
         msg = message_new_root(m, e)
         rv = message_resolve_init(msg, e)
         call resolve_promise_id_set(rv, int(k, int64), e)
         cd = resolve_cap_init(rv, e)
         if (k <= links) then
            call cap_descriptor_sender_promise_set(cd, int(k + 1, int64), e)
         else
            call cap_descriptor_sender_hosted_set(cd, 50_int64, e)
         end if
         call rpc_send_message(sconn%fd, m, e)
         call capnp_message_free(m)
         call rpc_pump_once(cconn, e)
      end do
      call check_(error, rpc_conn_alive(cconn), 'long chain: connection stays up')
      do
         call px_poll_in(sconn%fd, 50, readable, e)
         if (e /= CAPNP_OK .or. .not. readable) exit
         call rpc_recv_message(sconn%fd, reply, e)
         call capnp_message_free(reply)
         if (e /= CAPNP_OK) exit
      end do

      call rpc_release_send(cconn, p1, e)
      call check_(error, e == CAPNP_OK, 'long chain: release sent')
      call check_(error, release_seen(sconn%fd, 50_int64), &
                  'long chain: terminal import is released')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_resolve_long_chain_release

   !> True when a Release of id arrives on fd before the line goes quiet.
   function release_seen(fd, id) result(seen)
      integer, intent(in) :: fd
      integer(int64), intent(in) :: id
      logical :: seen, readable
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(release_t) :: rel
      integer :: e
      call bind_echo_srv_t(echo)
      seen = .false.
      do
         call px_poll_in(fd, 50, readable, e)
         if (e /= CAPNP_OK .or. .not. readable) return
         call rpc_recv_message(fd, m, e)
         if (e /= CAPNP_OK) return
         msg = message_read_root(m, e)
         if (e == CAPNP_OK .and. message_which(msg) == MESSAGE_RELEASE_TAG) then
            rel = message_release_get(msg, e)
            if (e == CAPNP_OK .and. release_id_get(rel) == id) seen = .true.
         end if
         call capnp_message_free(m)
         if (seen) return
      end do
   end function release_seen

   !> Read one single-segment frame. A missing frame is an I/O error.
   subroutine read_one_frame(fd, frame, err)
      integer, intent(in) :: fd
      integer(int8), allocatable, intent(out) :: frame(:)
      integer, intent(out) :: err
      integer(int8) :: hdr(0:7)
      integer :: nwords, nbytes
      logical :: readable
      call bind_echo_srv_t(echo)
      call px_poll_in(fd, 200, readable, err)
      if (err /= CAPNP_OK) return
      if (.not. readable) then
         err = CAPNP_ERR_IO
         return
      end if
      call px_recv_all(fd, hdr, err)
      if (err /= CAPNP_OK) return
      if (cp_get_i32(hdr, 0_int64) /= 0) then
         err = CAPNP_ERR_FRAMING
         return
      end if
      nwords = cp_get_i32(hdr, 4_int64)
      if (nwords < 0 .or. nwords > 4096) then
         err = CAPNP_ERR_FRAMING
         return
      end if
      nbytes = nwords*8
      allocate (frame(0:7 + nbytes))
      frame(0:7) = hdr
      if (nbytes > 0) call px_recv_all(fd, frame(8:), err)
   end subroutine read_one_frame

   subroutine drain_frames(fd, n, err)
      integer, intent(in) :: fd, n
      integer, intent(out) :: err
      integer :: i
      integer(int8), allocatable :: frame(:)
      call bind_echo_srv_t(echo)
      err = CAPNP_OK
      do i = 1, n
         call read_one_frame(fd, frame, err)
         if (err /= CAPNP_OK) return
      end do
   end subroutine drain_frames

   subroutine frames_match(got, expect, same)
      integer(int8), intent(in) :: got(:), expect(:)
      logical, intent(out) :: same
      call bind_echo_srv_t(echo)
      same = size(got) == size(expect)
      if (same) same = all(got == expect)
   end subroutine frames_match

   subroutine drive_echo(conn, fd, req_path, rep_path, label, error)
      type(rpc_conn_t), intent(inout), target :: conn
      integer, intent(in) :: fd
      character(len=*), intent(in) :: req_path, rep_path, label
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), allocatable :: req(:), reply(:), got(:)
      integer :: e
      logical :: same
      call bind_echo_srv_t(echo)
      call capnp_read_file(req_path, req, e)
      call check_(error, e == CAPNP_OK, label // ' request readable')
      if (allocated(error)) return
      ! The request is written while the server reads, so a frame larger
      ! than the socket buffer still completes.
      call pump_exchange(conn, fd, req, got, e)
      call check_(error, e == CAPNP_OK, label // ' served')
      if (allocated(error)) return
      call capnp_read_file(rep_path, reply, e)
      call check_(error, e == CAPNP_OK, label // ' golden readable')
      if (allocated(error)) return
      call frames_match(got, reply, same)
      call check_(error, same, label // ' echo matches 1.4.0')
   end subroutine drive_echo

   !> Join, obsoleteSave, obsoleteDelete, and an unknown tag are echoed
   !> as Unimplemented, byte for byte with Cap'n Proto 1.4.0, and a
   !> following call is still served. Frames: interop/join_unimpl_probe.cpp.
   subroutine t_cpp14_unimplemented_echo(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: echo
      type(rpc_cap_t) :: cap
      integer :: e
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(echo)
      call open_echo_pair(cconn, sconn, echo, e)
      call check_(error, e == CAPNP_OK, 'echo: socketpair')
      if (allocated(error)) return
      call drive_echo(sconn, cconn%fd, 'test/fixtures/cpp14-j.req', &
                      'test/fixtures/cpp14-j.rep', 'join', error)
      if (allocated(error)) return
      call drive_echo(sconn, cconn%fd, 'test/fixtures/cpp14-s.req', &
                      'test/fixtures/cpp14-s.rep', 'obsoleteSave', error)
      if (allocated(error)) return
      call drive_echo(sconn, cconn%fd, 'test/fixtures/cpp14-d.req', &
                      'test/fixtures/cpp14-d.rep', 'obsoleteDelete', error)
      if (allocated(error)) return
      call drive_echo(sconn, cconn%fd, 'test/fixtures/cpp14-u.req', &
                      'test/fixtures/cpp14-u.rep', 'unknown', error)
      if (allocated(error)) return
      call drive_echo(sconn, cconn%fd, 'test/fixtures/cpp14-self1.req', &
                      'test/fixtures/cpp14-self1.rep', 'offset-1', error)
      if (allocated(error)) return
      call drive_echo(sconn, cconn%fd, 'test/fixtures/cpp14-dw255.req', &
                      'test/fixtures/cpp14-dw255.rep', 'data-255', error)
      if (allocated(error)) return
      call drive_echo(sconn, cconn%fd, 'test/fixtures/cpp14-dw256.req', &
                      'test/fixtures/cpp14-dw256.rep', 'data-256', error)
      if (allocated(error)) return
      call drive_echo(sconn, cconn%fd, 'test/fixtures/cpp14-dw257.req', &
                      'test/fixtures/cpp14-dw257.rep', 'data-257', error)
      if (allocated(error)) return
      call drive_echo(sconn, cconn%fd, 'test/fixtures/cpp14-dw256p.req', &
                      'test/fixtures/cpp14-dw256p.rep', 'data-256-ptr', error)
      if (allocated(error)) return
      call drive_comp(sconn, cconn%fd, 4194000_int64, 1, &
                      'test/fixtures/cpp14-c4194000.rep', 'comp-4194000', error)
      if (allocated(error)) return
      call drive_comp(sconn, cconn%fd, 3000000_int64, 0, &
                      'test/fixtures/cpp14-e3000000.rep', 'empty-3000000', error)
      if (allocated(error)) return
      call drive_far_echo(sconn, cconn%fd, 2000000_int64, 'far-2000000', error)
      if (allocated(error)) return
      call rpc_bootstrap_send(cconn, cap, e)
      call check_(error, e == CAPNP_OK, 'echo: follow-up call sent')
      if (allocated(error)) return
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, cap%id, e)
      call check_(error, e == CAPNP_OK .and. rpc_conn_alive(sconn) .and. &
                  rpc_conn_alive(cconn), 'echo: connection keeps serving')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine t_cpp14_unimplemented_echo

   !> A copy that fails sends the 1.4.0 Abort and later calls write nothing.
   !> Each row is one check, and the reply is that check's Abort frame.
   subroutine t_cpp14_copy_fail_abort(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call fail_row('bad', 'struct', error)
      call fail_row('cap', 'cap', error)
      call fail_row('ldata', 'list-data', error)
      call fail_row('lptr', 'list-ptr', error)
      call fail_row('ctago', 'comp-oob', error)
      call fail_row('ctagk', 'comp-tag', error)
      call fail_row('cover', 'comp-over', error)
      call fail_row('other', 'other', error)
      call fail_row('farseg', 'far-seg', error)
      call fail_row('farpd', 'far-pad', error)
      call fail_row('dfar', 'dfar', error)
      call fail_row('trav', 'trav', error)
      call fail_row('nest', 'nest', error)
      call fail_row('capst', 'cap-struct', error)
      call fail_row('capls', 'cap-list', error)
      call fail_row('vlist', 'void-list', error)
      call fail_row('cap140', 'cap-140', error)
      call fail_row('wide', 'wide', error)
      call fail_row('fan32', 'fan-32', error)
      call fail_row('fan22', 'fan-22', error)
      call fail_comp(4194302_int64, 1, 'test/fixtures/cpp14-c4194302.rep', &
                     'comp-4194302', error)
      call fail_comp(4300000_int64, 1, 'test/fixtures/cpp14-c4300000.rep', &
                     'comp-4300000', error)
      call fail_comp(4500000_int64, 0, 'test/fixtures/cpp14-e4500000.rep', &
                     'empty-4500000', error)
      call fail_comp(8000000_int64, 0, 'test/fixtures/cpp14-e8000000.rep', &
                     'empty-8000000', error)
      call fail_far(2100000_int64, 'test/fixtures/cpp14-f2100000.rep', &
                    'far-2100000', error)
      call fail_far(3000000_int64, 'test/fixtures/cpp14-f3000000.rep', &
                    'far-3000000', error)
   end subroutine t_cpp14_copy_fail_abort

   !> Element counts on both sides of the 1.4.0 traversal limit.
   !> Void lists, zero-size composites, and the same lists behind a far
   !> pointer are checked against the reply bytes. The shared far-pointer
   !> list is checked the same way: the abort is the traversal frame, and
   !> the echo below the limit stays an Unimplemented.
   subroutine t_cpp14_traversal_boundary(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: echo
      type(rpc_cap_t) :: cap
      integer(int8), allocatable :: req(:)
      integer :: e
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(echo)
      call open_echo_pair(cconn, sconn, echo, e)
      call check_(error, e == CAPNP_OK, 'boundary: socketpair')
      if (allocated(error)) return
      call make_void_slot(8388596_int64, req, e)
      call check_(error, e == CAPNP_OK, 'void-8388596 built')
      if (allocated(error)) return
      call drive_frame_echo(sconn, cconn%fd, req, &
                            'test/fixtures/cpp14-v8388596.rep', &
                            'void-8388596', error)
      if (allocated(error)) return
      call make_zcomp_slot(8388595_int64, req, e)
      call check_(error, e == CAPNP_OK, 'zcomp-8388595 built')
      if (allocated(error)) return
      call drive_frame_echo(sconn, cconn%fd, req, &
                            'test/fixtures/cpp14-z8388595.rep', &
                            'zcomp-8388595', error)
      if (allocated(error)) return
      call make_far_void(8388594_int64, req, e)
      call check_(error, e == CAPNP_OK, 'farvoid-8388594 built')
      if (allocated(error)) return
      call drive_frame_echo(sconn, cconn%fd, req, &
                            'test/fixtures/cpp14-fv8388594.rep', &
                            'farvoid-8388594', error)
      if (allocated(error)) return
      call make_far_zcomp(8388593_int64, req, e)
      call check_(error, e == CAPNP_OK, 'farz-8388593 built')
      if (allocated(error)) return
      call drive_frame_echo(sconn, cconn%fd, req, &
                            'test/fixtures/cpp14-fz8388593.rep', &
                            'farz-8388593', error)
      if (allocated(error)) return
      call drive_far_echo(sconn, cconn%fd, 2097150_int64, 'far-2097150', error)
      if (allocated(error)) return
      call rpc_bootstrap_send(cconn, cap, e)
      call check_(error, e == CAPNP_OK, 'boundary: follow-up sent')
      if (allocated(error)) return
      call rpc_pump_once(sconn, e)
      call rpc_wait(cconn, cap%id, e)
      call check_(error, e == CAPNP_OK .and. rpc_conn_alive(sconn) .and. &
                  rpc_conn_alive(cconn), 'boundary: connection keeps serving')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
      call bound_abort('void', 8388597_int64, 'void-8388597', error)
      call bound_abort('void', 8388600_int64, 'void-8388600', error)
      call bound_abort('zcomp', 8388596_int64, 'zcomp-8388596', error)
      call bound_abort('zcomp', 8388599_int64, 'zcomp-8388599', error)
      call bound_abort('farvoid', 8388595_int64, 'farvoid-8388595', error)
      call bound_abort('farz', 8388594_int64, 'farz-8388594', error)
      call fail_far(2097151_int64, 'test/fixtures/cpp14-trav.rep', &
                    'far-2097151', error)
   end subroutine t_cpp14_traversal_boundary

   subroutine quiet_dispatch(self, ctx, err)
      type(quiet_srv_t), intent(inout) :: self
      type(rpc_call_ctx_t), intent(inout) :: ctx
      integer, intent(out) :: err
      call bind_echo_srv_t(echo)
      self%method = ctx%method_id
      err = CAPNP_OK
   end subroutine quiet_dispatch

   subroutine read_dispatch(self, ctx, err)
      type(read_srv_t), intent(inout) :: self
      type(rpc_call_ctx_t), intent(inout) :: ctx
      integer, intent(out) :: err
      type(capnp_message_t), target :: dst
      type(capnp_ptr_t) :: copied
      integer :: e
      call bind_echo_srv_t(echo)
      self%op_err = CAPNP_OK
      select case (self%how)
      case (1)
         self%seen = capnp_ptr_list_len(ctx%params)
      case (2)
         self%seen = capnp_total_size(ctx%params, e)
         self%op_err = e
      case (3)
         call capnp_message_init_builder(dst, e)
         if (e == CAPNP_OK) copied = capnp_copy(dst, ctx%params, e)
         self%op_err = e
         if (e == CAPNP_OK) then
            self%seen = capnp_list_len(copied)
         else
            self%seen = 0_int64
         end if
         call capnp_message_free(dst)
      case (4)
         self%seen = merge(1_int64, 0_int64, capnp_ptr_is_null(ctx%params))
      case default
         self%seen = capnp_list_len(ctx%params)
      end select
      err = CAPNP_OK
   end subroutine read_dispatch

   subroutine acc_dispatch(self, ctx, err)
      type(acc_srv_t), intent(inout) :: self
      type(rpc_call_ctx_t), intent(inout) :: ctx
      integer, intent(out) :: err
      logical, allocatable :: barr(:)
      integer(int8), allocatable :: iarr(:)
      character(len=:), allocatable :: s
      integer(int64) :: before
      integer :: e
      logical :: bv
      call bind_echo_srv_t(echo)
      err = CAPNP_OK
      self%ok = .false.
      self%op_err = CAPNP_OK
      if (self%mode == 2 .or. self%mode == 5) ctx%params%msg%traversal_words = 3_int64
      before = ctx%params%msg%traversal_words
      select case (self%mode)
      case (1)
         call capnp_list_get_all_bool(ctx%params, barr, e)
         self%op_err = e
         self%ok = e == CAPNP_OK .and. size(barr) == 3 .and. &
                   all(barr .eqv. [.true., .false., .true.])
      case (2)
         call capnp_list_set_all_bool(ctx%params, [.false., .true., .false.], e)
         self%op_err = e
         self%ok = e == CAPNP_OK
      case (3)
         bv = capnp_list_get_bool(ctx%params, 0_int64, e)
         self%op_err = e
         self%ok = e == CAPNP_OK .and. bv
      case (4)
         call capnp_list_get_all_i8(ctx%params, iarr, e)
         self%op_err = e
         self%ok = e == CAPNP_OK .and. size(iarr) == 3 .and. &
                   all(iarr == [9_int8, 8_int8, 7_int8])
      case (5)
         call capnp_list_set_all_i8(ctx%params, [1_int8, 2_int8, 3_int8], e)
         self%op_err = e
         self%ok = e == CAPNP_OK
      case (6)
         call capnp_list_get_text(ctx%params, 0, s, e)
         self%op_err = e
         self%ok = e == CAPNP_OK .and. s == 'hi'
      case (7)
         call capnp_count_fits(ctx%params, 3_int64, e)
         self%op_err = e
         self%ok = e == CAPNP_OK
      case (8)
         self%ok = capnp_get_i32(ctx%params, 0_int64, 0_int32) == 42_int32
      case (9)
         self%ok = capnp_hasp(ctx%params, 0)
      case (10)
         call capnp_get_text(ctx%params, 0, s, e)
         self%op_err = e
         self%ok = e == CAPNP_OK .and. s == 'ok'
      end select
      self%after = ctx%params%msg%traversal_words
      self%delta = before - self%after
   end subroutine acc_dispatch

   !> Whole and split delivery of a Join, and a Call whose void list sits
   !> on the traversal limit. Reply bytes are the 1.4.0 oracle's.
   subroutine t_cpp14_buffer_read(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(echo)
      call type_size_row(error)
      call buffer_row(4096_int64, .false., .false., .true., 's4096-whole', error)
      call buffer_row(4096_int64, .false., .true., .true., 's4096-split', error)
      call buffer_row(4097_int64, .false., .false., .true., 's4097-whole', error)
      call buffer_row(4097_int64, .false., .true., .false., 's4097-split', error)
      call buffer_row(8192_int64, .false., .false., .true., 's8192-whole', error)
      call buffer_row(8192_int64, .false., .true., .false., 's8192-split', error)
      call buffer_row(8193_int64, .false., .false., .false., 's8193-whole', error)
      call buffer_row(8193_int64, .false., .true., .false., 's8193-split', error)
      call buffer_row(4097_int64, .true., .false., .true., 's2-4097-whole', error)
      call buffer_row(4097_int64, .true., .true., .true., 's2-4097-split', error)
      call three_seg_rows(error)
      call prefix_rows(error)
      call call_limit_rows(error)
      call many_conn_row(error)
   end subroutine t_cpp14_buffer_read

   !> `two` builds a two-segment frame. `split` delivers the first word
   !> alone. `abort` expects the traversal Abort; otherwise the echo.
   subroutine buffer_row(words, two, split, abort, label, error)
      integer(int64), intent(in) :: words
      logical, intent(in) :: two, split, abort
      character(len=*), intent(in) :: label
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: echo
      integer(int8), allocatable :: req(:), got(:)
      character(len=:), allocatable :: golden
      integer :: e
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(echo)
      if (allocated(error)) return
      if (two) then
         call make_two_seg_void(8388597_int64, words, req, e)
      else
         call make_padded_void(8388597_int64, words, req, e)
      end if
      call check_(error, e == CAPNP_OK, label // ' built')
      if (allocated(error)) return
      call open_echo_pair(cconn, sconn, echo, e)
      call check_(error, e == CAPNP_OK, label // ' socketpair')
      if (allocated(error)) return
      call rpc_frame_enlarge(int(cconn%fd, c_int))
      call rpc_frame_enlarge(int(sconn%fd, c_int))
      if (split) then
         call drive_split(sconn, cconn%fd, sconn%fd, req, got, e)
      else
         call drive_whole(sconn, cconn%fd, req, got, e)
      end if
      call check_(error, e == CAPNP_OK, label // ' served')
      if (allocated(error)) return
      if (abort) then
         golden = 'test/fixtures/cpp14-trav.rep'
      else
         golden = 'test/fixtures/cpp14-v8388597.rep'
      end if
      call expect_reply(cconn, sconn, got, golden, abort, label, error)
   end subroutine buffer_row

   !> Calls checked against Cap'n Proto 1.4.0. A server that skips params
   !> accepts every void-list count, even on a frame padded out to 8193
   !> words. A server that reads the list succeeds through 8388594 elements
   !> and gets the traversal exception at 8388595.
   subroutine call_limit_rows(error)
      type(error_type), allocatable, intent(inout) :: error
      character(len=*), parameter :: ok = 'test/fixtures/cpp14-call-v8388588.rep'
      character(len=*), parameter :: bad = 'test/fixtures/cpp14-call-trav.rep'
      call bind_echo_srv_t(echo)
      call call_row(8388588_int64, 0_int64, .false., .false., ok, 'noread-8388588', error)
      call call_row(8388589_int64, 0_int64, .false., .false., ok, 'noread-8388589', error)
      call call_row(8388600_int64, 0_int64, .false., .false., ok, 'noread-8388600', error)
      call call_row(9000000_int64, 0_int64, .false., .false., ok, 'noread-9000000', error)
      call call_row(16777216_int64, 0_int64, .false., .false., ok, 'noread-16777216', error)
      call call_row(536870911_int64, 0_int64, .false., .false., ok, 'noread-536870911', error)
      call call_row(8388600_int64, 4096_int64, .false., .false., ok, 'noread-pad-4096', error)
      call call_row(8388600_int64, 4097_int64, .false., .false., ok, 'noread-pad-4097', error)
      call call_row(8388600_int64, 8192_int64, .false., .false., ok, 'noread-pad-8192', error)
      call call_row(8388600_int64, 8193_int64, .false., .false., ok, 'noread-pad-8193', error)
      call call_row(8388600_int64, 8193_int64, .true., .false., ok, 'noread-pad-8193-split', error)
      call call_row(8388588_int64, 0_int64, .false., .true., ok, 'read-8388588', error)
      call call_row(8388589_int64, 0_int64, .false., .true., ok, 'read-8388589', error)
      call call_row(8388594_int64, 0_int64, .false., .true., ok, 'read-8388594', error)
      call call_row(8388595_int64, 0_int64, .false., .true., bad, 'read-8388595', error)
      call call_row(8388596_int64, 0_int64, .false., .true., bad, 'read-8388596', error)
      call call_row(8388594_int64, 0_int64, .false., .true., ok, 'plen-8388594', error, how=1)
      call call_row(8388595_int64, 0_int64, .false., .true., bad, 'plen-8388595', error, how=1)
      call call_row(8388594_int64, 0_int64, .false., .true., ok, 'tsize-8388594', error, how=2)
      call call_row(8388595_int64, 0_int64, .false., .true., ok, 'tsize-8388595', error, how=2)
      call call_row(9000000_int64, 0_int64, .false., .true., ok, 'tsize-9000000', error, how=2)
      call call_row(536870911_int64, 0_int64, .false., .true., ok, 'tsize-536870911', error, how=2)
      call call_row(-1_int64, 0_int64, .false., .true., ok, 'isnull-zero', error, how=4)
      call call_row(8388595_int64, 0_int64, .false., .true., ok, 'isnull-void-8388595', error, how=4)
      call call_row(8388594_int64, 0_int64, .false., .true., ok, 'copy-8388594', error, how=3)
      call call_row(8388595_int64, 0_int64, .false., .true., bad, 'copy-8388595', error, how=3)
      call shaped_rows(1, 'far', error)
      call shaped_rows(2, 'dfar', error)
      call shaped_rows(3, 'zfar', error)
      call unread_accessor_rows(error)
      call header_then_body_row(error)
      call bound_then_body_row(error)
   end subroutine call_limit_rows

   !> Far, double-far and far zero-size composite content, read by the
   !> application. 1.4.0's limiter includes the landing pad.
   subroutine shaped_rows(shape, label, error)
      integer, intent(in) :: shape
      character(len=*), intent(in) :: label
      type(error_type), allocatable, intent(inout) :: error
      character(len=*), parameter :: bad = 'test/fixtures/cpp14-call-trav.rep'
      call bind_echo_srv_t(echo)
      call call_row(8388594_int64, 0_int64, .false., .true., bad, &
                    label // '-8388594', error, shape)
      call call_row(8388595_int64, 0_int64, .false., .true., bad, &
                    label // '-8388595', error, shape)
      call call_row(16777216_int64, 0_int64, .false., .true., bad, &
                    label // '-16777216', error, shape)
      call call_row(536870911_int64, 0_int64, .false., .true., bad, &
                    label // '-536870911', error, shape)
   end subroutine shaped_rows

   !> Two-segment 8192-word Join: both header words arrive in the first
   !> read, then the body follows. The estimate is already 8192 words, so
   !> the root read is dropped and the void list of 8388597 echoes.
   subroutine header_then_body_row(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: echo
      integer(int8), allocatable :: req(:), got(:)
      integer :: e
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(echo)
      if (allocated(error)) return
      call make_two_seg_void(8388597_int64, 8192_int64, req, e)
      call check_(error, e == CAPNP_OK, 's2-8192-hdr-body built')
      if (allocated(error)) return
      call open_echo_pair(cconn, sconn, echo, e)
      call check_(error, e == CAPNP_OK, 's2-8192-hdr-body socketpair')
      if (allocated(error)) return
      call rpc_frame_enlarge(int(cconn%fd, c_int))
      call rpc_frame_enlarge(int(sconn%fd, c_int))
      call drive_split(sconn, cconn%fd, sconn%fd, req, got, e, mode=3, prefix=16)
      call check_(error, e == CAPNP_OK, 's2-8192-hdr-body served')
      if (allocated(error)) return
      call expect_reply(cconn, sconn, got, 'test/fixtures/cpp14-v8388597.rep', &
                        .false., 's2-8192-hdr-body', error)
   end subroutine header_then_body_row

   !> The read that completes the first-word estimate stops before the
   !> body. The full size is already above 4096 words, so the root read
   !> is dropped and the void list of 8388597 echoes.
   subroutine bound_then_body_row(error)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: echo
      integer(int8), allocatable :: req(:), got(:)
      integer(int64) :: seg0, bound
      integer :: e
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(echo)
      if (allocated(error)) return
      call make_two_seg_void(8388597_int64, 8192_int64, req, e)
      call check_(error, e == CAPNP_OK, 'bound built')
      if (allocated(error)) return
      seg0 = iand(int(cp_get_i32(req, 4_int64), int64), 4294967295_int64)
      bound = (2_int64 + seg0)*8_int64
      call open_echo_pair(cconn, sconn, echo, e)
      call check_(error, e == CAPNP_OK, 'bound socketpair')
      if (allocated(error)) return
      call rpc_frame_enlarge(int(cconn%fd, c_int))
      call rpc_frame_enlarge(int(sconn%fd, c_int))
      call drive_split(sconn, cconn%fd, sconn%fd, req, got, e, mode=4, &
                      prefix=int(bound))
      call check_(error, e == CAPNP_OK, 'bound served')
      if (allocated(error)) return
      call expect_reply(cconn, sconn, got, 'test/fixtures/cpp14-v8388597.rep', &
                        .false., 'bound', error)
   end subroutine bound_then_body_row

   !> Three-segment Joins on deterministic schedules. Each chunk before
   !> the body settles, and each final write stays below one AF_UNIX skb.
   subroutine three_seg_rows(error)
      type(error_type), allocatable, intent(inout) :: error
      call bind_echo_srv_t(echo)
      call three_seg_row(8192_int64, 0_int64, 0, 0, .true., 's3-8192-whole', error)
      call three_seg_row(8192_int64, 4094_int64, 4, 32760, .true., 's3-8192-under-min', error)
      call three_seg_row(8192_int64, 4094_int64, 4, 32768, .false., 's3-8192-at-min', error)
      call three_seg_row(4097_int64, 0_int64, 4, 16, .true., 's3-4097-short-chunk', error)
      call three_seg_row(4097_int64, 0_int64, 4, 87, .true., 's3-4097-under-min', error)
      call three_seg_row(4097_int64, 0_int64, 4, 88, .false., 's3-4097-at-min', error)
   end subroutine three_seg_rows

   subroutine three_seg_row(words, seg0_pad, mode, prefix, abort, label, error)
      integer(int64), intent(in) :: words, seg0_pad
      integer, intent(in) :: mode, prefix
      logical, intent(in) :: abort
      character(len=*), intent(in) :: label
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: echo
      integer(int8), allocatable :: req(:), got(:)
      character(len=:), allocatable :: golden
      integer :: e
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(echo)
      if (allocated(error)) return
      call make_three_seg_void(8388597_int64, words, req, e, seg0_words=seg0_pad)
      call check_(error, e == CAPNP_OK, label // ' built')
      if (allocated(error)) return
      call open_echo_pair(cconn, sconn, echo, e)
      call check_(error, e == CAPNP_OK, label // ' socketpair')
      if (allocated(error)) return
      call rpc_frame_enlarge(int(cconn%fd, c_int))
      call rpc_frame_enlarge(int(sconn%fd, c_int))
      if (mode == 0) then
         call drive_whole(sconn, cconn%fd, req, got, e)
      else
         call drive_split(sconn, cconn%fd, sconn%fd, req, got, e, &
                          mode=mode, prefix=prefix)
      end if
      call check_(error, e == CAPNP_OK, label // ' served')
      if (allocated(error)) return
      if (abort) then
         golden = 'test/fixtures/cpp14-trav.rep'
      else
         golden = 'test/fixtures/cpp14-v8388597.rep'
      end if
      call expect_reply(cconn, sconn, got, golden, abort, label, error)
   end subroutine three_seg_row

   !> Every accessor family opens an unread Call content handle once and
   !> charges the traversal budget once per target object.
   subroutine unread_accessor_rows(error)
      type(error_type), allocatable, intent(inout) :: error
      call bind_echo_srv_t(echo)
      call acc_row(1, 1, 1_int64, 'acc-bool-get-all', error)
      call acc_row(1, 2, 1_int64, 'acc-bool-set-all', error)
      call acc_row(1, 3, 1_int64, 'acc-bool-elem', error)
      call acc_row(2, 4, 1_int64, 'acc-i8-get-all', error)
      call acc_row(2, 5, 1_int64, 'acc-i8-set-all', error)
      call acc_row(3, 6, 2_int64, 'acc-list-text', error)
      call acc_row(2, 7, 1_int64, 'acc-count-fits', error)
      call acc_row(4, 8, 3_int64, 'acc-struct-i32', error)
      call acc_row(4, 9, 3_int64, 'acc-struct-hasp', error)
      call acc_row(4, 10, 4_int64, 'acc-struct-text', error)
   end subroutine unread_accessor_rows

   !> payload_kind: 1 List(Bool) [T,F,T], 2 List(Int8) [9,8,7],
   !> 3 List(Text) ["hi"], 4 Struct(dwords=2,pwords=1,i32=42,text="ok").
   subroutine acc_row(payload_kind, mode, want_delta, label, error)
      integer, intent(in) :: payload_kind, mode
      integer(int64), intent(in) :: want_delta
      character(len=*), intent(in) :: label
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(acc_srv_t), target :: srv
      type(rpc_cap_t) :: cap
      type(capnp_message_t), target :: m
      type(payload_t) :: params
      type(capnp_ptr_t) :: obj
      integer(int64) :: qid
      integer :: e
      call bind_echo_srv_t(echo)
      call bind_acc_srv_t(srv)
      if (allocated(error)) return
      srv%mode = mode
      call open_boot_pair(cconn, sconn, srv%rpc, e)
      call check_(error, e == CAPNP_OK, label // ' socketpair')
      if (allocated(error)) return
      call rpc_bootstrap_send(cconn, cap, e)
      if (e == CAPNP_OK) call rpc_pump_once(sconn, e)
      if (e == CAPNP_OK) call rpc_wait(cconn, cap%id, e)
      call check_(error, e == CAPNP_OK, label // ' bootstrap')
      if (allocated(error)) then
         call rpc_conn_close(cconn); call rpc_conn_close(sconn); return
      end if
      call rpc_call_begin(cconn, cap, 1_int64, 0, m, params, qid, e)
      select case (payload_kind)
      case (1)
         obj = capnp_new_list(m, CAPNP_SZ_BIT, 3_int64, e)
         if (e == CAPNP_OK) call capnp_list_set_bool(obj, 0_int64, .true., e)
         if (e == CAPNP_OK) call capnp_list_set_bool(obj, 1_int64, .false., e)
         if (e == CAPNP_OK) call capnp_list_set_bool(obj, 2_int64, .true., e)
      case (2)
         obj = capnp_new_list(m, CAPNP_SZ_BYTE, 3_int64, e)
         if (e == CAPNP_OK) call capnp_list_set_i8(obj, 0_int64, 9_int8, e)
         if (e == CAPNP_OK) call capnp_list_set_i8(obj, 1_int64, 8_int8, e)
         if (e == CAPNP_OK) call capnp_list_set_i8(obj, 2_int64, 7_int8, e)
      case (3)
         obj = capnp_new_list(m, CAPNP_SZ_PTR, 1_int64, e)
         if (e == CAPNP_OK) call capnp_list_set_text(obj, 0, 'hi', e)
      case (4)
         obj = capnp_new_struct(m, 2, 1, e)
         if (e == CAPNP_OK) call capnp_set_i32(obj, 0_int64, 42_int32, e)
         if (e == CAPNP_OK) call capnp_set_text(obj, 0, 'ok', e)
      end select
      if (e == CAPNP_OK) call capnp_setp(params%p, 0, obj, e)
      if (e == CAPNP_OK) call rpc_call_send(cconn, m, e)
      call capnp_message_free(m)
      if (e == CAPNP_OK) call rpc_pump_once(sconn, e)
      if (e == CAPNP_OK) call rpc_wait(cconn, qid, e)
      call check_(error, e == CAPNP_OK, label // ' call ok')
      call check_(error, srv%ok, label // ' accessor result ok')
      call check_(error, srv%delta == want_delta, label // ' single-open budget delta')
      if (mode == 2 .or. mode == 5) &
         call check_(error, srv%after == 2_int64, label // ' bulk write keeps budget 2')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine acc_row

   !> A two-segment frame whose table is split after 1..7 bytes, with the
   !> next frame in the same delivery. The second frame stays queued.
   subroutine prefix_rows(error)
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), allocatable :: first(:), second(:), req(:)
      integer :: e, k
      call bind_echo_srv_t(echo)
      if (allocated(error)) return
      call make_two_seg_void(0_int64, 12_int64, first, e)
      if (e == CAPNP_OK) call capnp_read_file('test/fixtures/cpp14-joinkey.req', second, e)
      call check_(error, e == CAPNP_OK, 'prefix frames')
      if (allocated(error)) return
      allocate (req(0:size(first) + size(second) - 1), stat=e)
      call check_(error, e == 0, 'prefix buffer')
      if (allocated(error)) return
      req(0:size(first) - 1) = first
      req(size(first):) = second
      do k = 1, 7
         call prefix_row(k, req, size(second), error)
      end do
   end subroutine prefix_rows

   subroutine prefix_row(k, req, second_len, error)
      integer, intent(in) :: k, second_len
      integer(int8), intent(in), target :: req(0:)
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: echo
      integer(int8), allocatable :: got(:)
      character(len=8) :: label
      integer :: e, queued
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(echo)
      if (allocated(error)) return
      write (label, '(a,i1)') 'pre', k
      call open_echo_pair(cconn, sconn, echo, e)
      call check_(error, e == CAPNP_OK, trim(label) // ' socketpair')
      if (allocated(error)) return
      call drive_split(sconn, cconn%fd, sconn%fd, req, got, e, mode=3, prefix=k)
      queued = rpc_frame_queued(int(sconn%fd, c_int))
      call check_(error, e == CAPNP_OK, trim(label) // ' first frame served')
      if (allocated(error)) return
      call check_(error, queued == second_len, trim(label) // ' second frame stays queued')
      if (allocated(error)) then
         call rpc_conn_close(cconn)
         call rpc_conn_close(sconn)
         return
      end if
      call rpc_pump_once(sconn, e)
      call check_(error, e == CAPNP_OK, trim(label) // ' second pump')
      if (allocated(error)) return
      call read_raw_frame(cconn%fd, got, e)
      call check_(error, e == CAPNP_OK, trim(label) // ' second reply')
      if (allocated(error)) return
      call expect_reply(cconn, sconn, got, 'test/fixtures/cpp14-joinkey.rep', &
                        .false., trim(label), error)
   end subroutine prefix_row

   !> Frozen stays at one offset, so a mixed unit reads it there. The
   !> bytes after it are the message pointer, whose descriptor size is a
   !> compiler choice. The message holds allocatable arrays, and that
   !> descriptor size is also a compiler choice, so the pin is that npad
   !> is the last component and lies inside the object.
   subroutine type_size_row(error)
      type(error_type), allocatable, intent(inout) :: error
      type(capnp_ptr_t), target :: p
      type(capnp_message_t), target :: m
      integer(c_intptr_t) :: frozen_at, npad_at, msize, npad_bytes
      call bind_echo_srv_t(echo)
      if (allocated(error)) return
      frozen_at = transfer(c_loc(p%frozen), 0_c_intptr_t) - transfer(c_loc(p), 0_c_intptr_t)
      npad_at = transfer(c_loc(m%npad), 0_c_intptr_t) - transfer(c_loc(m), 0_c_intptr_t)
      msize = int(storage_size(m), c_intptr_t) / 8_c_intptr_t
      npad_bytes = int(storage_size(m%npad), c_intptr_t) / 8_c_intptr_t
      call check_(error, storage_size(p)/8 >= 80, 'capnp_ptr_t holds its fields')
      call check_(error, frozen_at == 68_c_intptr_t, 'frozen stays at offset 68')
      call check_(error, npad_at > 0_c_intptr_t, 'npad is inside the message')
      call check_(error, npad_at + npad_bytes <= msize, 'npad fits in the message')
   end subroutine type_size_row

   subroutine call_row(count, words, split, read_list, golden, label, error, shape, how)
      integer(int64), intent(in) :: count, words
      logical, intent(in) :: split, read_list
      character(len=*), intent(in) :: golden, label
      type(error_type), allocatable, intent(inout) :: error
      !> 0 near list, 1 far void, 2 double-far void, 3 far zero-size composite.
      integer, intent(in), optional :: shape
      !> 0 list_len, 1 ptr_list_len, 2 total_size, 3 copy, 4 ptr_is_null.
      integer, intent(in), optional :: how
      type(rpc_conn_t), target :: cconn, sconn
      type(quiet_srv_t), target :: quiet
      type(read_srv_t), target :: reader
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(bootstrap_t) :: b
      integer(int8), allocatable :: req(:), boot_rep(:), got(:)
      integer :: e
      call bind_echo_srv_t(echo)
      call bind_quiet_srv_t(quiet)
      call bind_read_srv_t(reader)
      if (allocated(error)) return
      if (present(how)) reader%how = how
      if (read_list) then
         call open_boot_pair(cconn, sconn, reader%rpc, e)
      else
         call open_boot_pair(cconn, sconn, quiet%rpc, e)
      end if
      call check_(error, e == CAPNP_OK, label // ' socketpair')
      if (allocated(error)) return
      call rpc_frame_enlarge(int(cconn%fd, c_int))
      call rpc_frame_enlarge(int(sconn%fd, c_int))
      call capnp_message_init_builder(m, e)
      if (e == CAPNP_OK) msg = message_new_root(m, e)
      if (e == CAPNP_OK) b = message_bootstrap_init(msg, e)
      if (e == CAPNP_OK) call bootstrap_question_id_set(b, 7_int64, e)
      if (e == CAPNP_OK) call rpc_send_message(cconn%fd, m, e)
      call capnp_message_free(m)
      call check_(error, e == CAPNP_OK, label // ' bootstrap sent')
      if (allocated(error)) return
      call rpc_pump_once(sconn, e)
      call check_(error, e == CAPNP_OK, label // ' bootstrap served')
      if (allocated(error)) return
      call read_raw_frame(cconn%fd, boot_rep, e)
      call check_(error, e == CAPNP_OK, label // ' bootstrap reply')
      if (allocated(error)) return
      if (present(shape)) then
         if (shape /= 0) then
            call load_shaped_call(shape, count, req, e)
         else
            call load_call_frame(count, words, req, e)
         end if
      else
         call load_call_frame(count, words, req, e)
      end if
      call check_(error, e == CAPNP_OK, label // ' request built')
      if (allocated(error)) return
      if (split) then
         call drive_split(sconn, cconn%fd, sconn%fd, req, got, e)
      else
         call drive_whole(sconn, cconn%fd, req, got, e)
      end if
      call check_(error, e == CAPNP_OK, label // ' served')
      if (allocated(error)) return
      call expect_reply(cconn, sconn, got, golden, .false., label, error)
      if (allocated(error)) return
      if (read_list) then
         if (index(golden, 'call-trav') > 0) then
            call check_(error, reader%seen == 0_int64, label // ' list was rejected')
            if (reader%how >= 2) &
               call check_(error, reader%op_err == CAPNP_ERR_TRAVERSAL, label // ' traversal err')
         else if (reader%how == 2) then
            call check_(error, reader%op_err == CAPNP_OK .and. reader%seen == 0_int64, &
                        label // ' total_size ok')
         else if (reader%how == 4) then
            call check_(error, reader%op_err == CAPNP_OK .and. &
                        reader%seen == merge(1_int64, 0_int64, count < 0_int64), &
                        label // ' is_null matches 1.4.0')
         else
            call check_(error, reader%op_err == CAPNP_OK .and. reader%seen == count, &
                        label // ' list was read')
         end if
      else
         call check_(error, quiet%method == 0, label // ' method recorded')
      end if
   end subroutine call_row

   !> Two Joins queued on each of 129 connections. The second message on
   !> the last connection is the 1.4.0 unimplemented echo.
   subroutine many_conn_row(error)
      type(error_type), allocatable, intent(inout) :: error
      integer, parameter :: nconn = 129
      type(rpc_conn_t), allocatable, target :: srv(:)
      integer, allocatable :: fa(:)
      integer :: i, e, fb
      integer(int8), allocatable :: req(:), got(:), golden(:)
      type(rpc_server_t), pointer :: boot
      logical :: same
      call bind_echo_srv_t(echo)
      if (allocated(error)) return
      same = .false.
      call capnp_read_file('test/fixtures/cpp14-joinkey.req', req, e)
      if (e == CAPNP_OK) call capnp_read_file('test/fixtures/cpp14-joinkey.rep', golden, e)
      call check_(error, e == CAPNP_OK, '129-join fixtures')
      if (allocated(error)) return
      allocate (srv(nconn), fa(nconn))
      boot => null()
      do i = 1, nconn
         call px_socketpair(fa(i), fb, e)
         if (e /= CAPNP_OK) exit
         call rpc_conn_init(srv(i), fb)
         call px_send_all(fa(i), req, e)
         if (e /= CAPNP_OK) exit
         call px_send_all(fa(i), req, e)
         if (e /= CAPNP_OK) exit
         call px_shutdown_wr(fa(i))
      end do
      call check_(error, e == CAPNP_OK, '129-join setup')
      if (allocated(error)) return
      do i = 1, nconn
         call rpc_pump_once(srv(i), e)
         if (e /= CAPNP_OK) exit
         call read_raw_frame(fa(i), got, e)
         if (e /= CAPNP_OK) exit
         call frames_match(got, golden, same)
         if (.not. same) exit
      end do
      call check_(error, e == CAPNP_OK .and. same, '129-join first echo')
      if (allocated(error)) return
      same = .false.
      do i = 1, nconn
         call rpc_pump_once(srv(i), e)
         if (e /= CAPNP_OK) exit
         call read_raw_frame(fa(i), got, e)
         if (e /= CAPNP_OK) exit
         call frames_match(got, golden, same)
         if (.not. same .or. .not. rpc_conn_alive(srv(i))) then
            same = .false.
            exit
         end if
      end do
      call check_(error, e == CAPNP_OK .and. same, '129-join second echo')
      do i = 1, nconn
         call rpc_conn_close(srv(i))
         call px_close(fa(i))
      end do
   end subroutine many_conn_row

   subroutine load_call_frame(count, words, frame, err)
      integer(int64), intent(in) :: count, words
      integer(int8), allocatable, intent(out) :: frame(:)
      integer, intent(out) :: err
      integer(int8), allocatable :: src(:)
      integer(int64) :: w, nbytes
      integer :: astat
      call bind_echo_srv_t(echo)
      call capnp_read_file('test/fixtures/cpp14-call-v8388588.req', src, err)
      if (err /= CAPNP_OK) return
      if (count < 0_int64) then
         call cp_put_i64(src, 96_int64, 0_int64)
      else
         w = cp_get_i64(src, 96_int64)
         w = iand(w, shiftl(1_int64, 35) - 1_int64)
         w = ior(w, shiftl(count, 35))
         call cp_put_i64(src, 96_int64, w)
      end if
      if (words <= 14_int64) then
         call move_alloc(src, frame)
         return
      end if
      nbytes = words*8_int64
      allocate (frame(0:nbytes - 1_int64), stat=astat)
      if (astat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      frame = 0_int8
      frame(0:size(src) - 1) = src
      call cp_put_i32(frame, 4_int64, int(words - 1_int64, int32))
   end subroutine load_call_frame

   !> Call content behind a far pointer. The landing pad is appended to
   !> the fixture's segment. 1 is a void list, 2 is double-far, 3 is a
   !> far zero-size composite.
   subroutine load_shaped_call(shape, count, frame, err)
      integer, intent(in) :: shape
      integer(int64), intent(in) :: count
      integer(int8), allocatable, intent(out) :: frame(:)
      integer, intent(out) :: err
      integer(int8), allocatable :: src(:)
      integer(int64) :: body, extra, nbytes, at
      integer :: astat
      call bind_echo_srv_t(echo)
      call capnp_read_file('test/fixtures/cpp14-call-v8388588.req', src, err)
      if (err /= CAPNP_OK) return
      body = int(cp_get_i32(src, 4_int64), int64)
      extra = 1_int64
      if (shape /= 1) extra = 2_int64
      nbytes = 8_int64 + (body + extra)*8_int64
      allocate (frame(0:nbytes - 1_int64), stat=astat)
      if (astat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      frame = 0_int8
      frame(0:size(src) - 1) = src
      call cp_put_i32(frame, 4_int64, int(body + extra, int32))
      at = 8_int64 + body*8_int64
      if (shape == 2) then
         call cp_put_i64(frame, 96_int64, wp_make_far(.true., body, 0_int64))
         call cp_put_i64(frame, at, wp_make_far(.false., 0_int64, 0_int64))
         call cp_put_i64(frame, at + 8_int64, list_word(0, count))
      else if (shape == 3) then
         call cp_put_i64(frame, 96_int64, wp_make_far(.false., body, 0_int64))
         call cp_put_i64(frame, at, list_word(7, 0_int64))
         call cp_put_i64(frame, at + 8_int64, shiftl(count, 2))
      else
         call cp_put_i64(frame, 96_int64, wp_make_far(.false., body, 0_int64))
         call cp_put_i64(frame, at, list_word(0, count))
      end if
   end subroutine load_shaped_call

   subroutine open_boot_pair(cconn, sconn, boot, e)
      type(rpc_conn_t), intent(inout), target :: cconn, sconn
      type(rpc_server_t), intent(inout), target :: boot
      integer, intent(out) :: e
      type(rpc_server_t), pointer :: p
      integer :: fa, fb
      call bind_echo_srv_t(echo)
      call px_socketpair(fa, fb, e)
      if (e /= CAPNP_OK) return
      p => boot
      call rpc_conn_init(sconn, fb, p)
      p => null()
      call rpc_conn_init(cconn, fa)
   end subroutine open_boot_pair

   subroutine expect_reply(cconn, sconn, got, golden, abort, label, error)
      type(rpc_conn_t), intent(inout), target :: cconn, sconn
      integer(int8), intent(in) :: got(0:)
      character(len=*), intent(in) :: golden, label
      logical, intent(in) :: abort
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), allocatable :: reply(:)
      type(rpc_cap_t) :: cap
      type(capnp_message_t), target :: m
      type(payload_t) :: params
      integer :: e
      integer(int64) :: qid
      logical :: same, readable
      call bind_echo_srv_t(echo)
      call capnp_read_file(golden, reply, e)
      call check_(error, e == CAPNP_OK, label // ' golden readable')
      if (allocated(error)) return
      call frames_match(got, reply, same)
      call check_(error, same, label // ' matches 1.4.0')
      if (allocated(error)) return
      if (abort) then
         call check_(error, .not. rpc_conn_alive(sconn), label // ' connection is dead')
         call rpc_bootstrap_send(sconn, cap, e)
         call check_(error, e == RPC_ERR_DEAD, label // ' later bootstrap writes nothing')
         cap%kind = RPC_CAP_IMPORT
         cap%id = 0_int64
         call rpc_call_begin(sconn, cap, 1_int64, 0, m, params, qid, e)
         if (e == CAPNP_OK) call rpc_call_send(sconn, m, e)
         call check_(error, e == RPC_ERR_DEAD, label // ' later call writes nothing')
         call px_poll_in(cconn%fd, 50, readable, e)
         call check_(error, e == CAPNP_OK .and. .not. readable, &
                     label // ' peer sees no later bytes')
      else
         call check_(error, rpc_conn_alive(sconn) .and. rpc_conn_alive(cconn), &
                     label // ' connection stays up')
         call rpc_bootstrap_send(cconn, cap, e)
         call check_(error, e == CAPNP_OK, label // ' follow-up sent')
         if (allocated(error)) return
         call rpc_pump_once(sconn, e)
         call rpc_wait(cconn, cap%id, e)
         call check_(error, e == CAPNP_OK .and. rpc_conn_alive(sconn), &
                     label // ' follow-up is served')
      end if
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine expect_reply

   !> The whole frame is queued before the server reads.
   subroutine drive_whole(conn, fd, req, reply, err)
      type(rpc_conn_t), intent(inout), target :: conn
      integer, intent(in) :: fd
      integer(int8), intent(in) :: req(0:)
      integer(int8), allocatable, intent(out) :: reply(:)
      integer, intent(out) :: err
      call bind_echo_srv_t(echo)
      call px_send_all(fd, req, err)
      if (err /= CAPNP_OK) return
      call rpc_pump_once(conn, err)
      if (err /= CAPNP_OK .and. .not. rpc_conn_alive(conn)) err = CAPNP_OK
      if (err /= CAPNP_OK) return
      call read_raw_frame(fd, reply, err)
   end subroutine drive_whole

   !> The first word arrives alone; the rest follows after that read settles.
   !> mode 3 writes `prefix` bytes and then the rest. mode 4 writes one
   !> word, then bytes through `prefix`, then the body.
   subroutine drive_split(conn, fd, server_fd, req, reply, err, mode, prefix)
      type(rpc_conn_t), intent(inout), target :: conn
      integer, intent(in) :: fd, server_fd
      integer(int8), intent(in), target :: req(0:)
      integer(int8), allocatable, intent(out) :: reply(:)
      integer, intent(out) :: err
      integer, intent(in), optional :: mode, prefix
      type(c_ptr) :: job, rptr
      integer(c_size_t) :: nrep
      integer(c_int) :: rc, rerr
      integer(int8), pointer :: view(:)
      integer :: ignored, nshape(1), at
      call bind_echo_srv_t(echo)
      err = CAPNP_ERR_IO
      at = 0
      if (present(prefix)) at = prefix
      if (present(mode)) then
         job = rpc_frame_job_new_at(int(fd, c_int), int(server_fd, c_int), &
                                    c_loc(req(0)), int(size(req), c_size_t), &
                                    int(mode, c_int), int(at, c_int))
      else
         job = rpc_frame_job_new_split(int(fd, c_int), int(server_fd, c_int), &
                                       c_loc(req(0)), int(size(req), c_size_t))
      end if
      if (.not. c_associated(job)) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      rc = rpc_frame_start(job)
      if (rc /= 0_c_int) then
         call rpc_frame_job_free(job)
         return
      end if
      call rpc_pump_once(conn, ignored)
      rc = rpc_frame_finish(job)
      rerr = rpc_frame_reply_err(job)
      nrep = rpc_frame_reply_len(job)
      rptr = rpc_frame_reply_ptr(job)
      if (rc == 0_c_int .and. rerr == 0_c_int .and. c_associated(rptr) &
          .and. nrep > 0_c_size_t) then
         nshape(1) = int(nrep)
         call c_f_pointer(rptr, view, nshape)
         allocate (reply(0:int(nrep, int64) - 1), stat=ignored)
         if (ignored == 0) then
            reply = view
            err = CAPNP_OK
         else
            err = CAPNP_ERR_ALLOC
         end if
      end if
      call rpc_frame_job_free(job)
   end subroutine drive_split

   subroutine read_raw_frame(fd, frame, err)
      integer, intent(in) :: fd
      integer(int8), allocatable, intent(out) :: frame(:)
      integer, intent(out) :: err
      integer(int8) :: raw(0:3)
      integer(int8), allocatable :: hdr(:)
      integer(int64) :: nsegs, header, words, i, n, total
      logical :: readable
      call bind_echo_srv_t(echo)
      call px_poll_in(fd, 2000, readable, err)
      if (err /= CAPNP_OK) return
      if (.not. readable) then
         err = CAPNP_ERR_IO
         return
      end if
      call px_recv_all(fd, raw, err)
      if (err /= CAPNP_OK) return
      nsegs = iand(int(cp_get_i32(raw, 0_int64), int64), 4294967295_int64) + 1_int64
      header = ((1_int64 + nsegs)*4_int64 + 7_int64)/8_int64*8_int64
      allocate (hdr(0:header - 1_int64))
      hdr(0:3) = raw
      if (header > 4_int64) then
         call px_recv_all(fd, hdr(4:), err)
         if (err /= CAPNP_OK) return
      end if
      words = 0_int64
      do i = 1_int64, nsegs
         n = iand(int(cp_get_i32(hdr, i*4_int64), int64), 4294967295_int64)
         words = words + n
      end do
      total = header + words*8_int64
      allocate (frame(0:total - 1_int64))
      frame(0:header - 1_int64) = hdr
      if (words > 0_int64) call px_recv_all(fd, frame(header:), err)
   end subroutine read_raw_frame

   subroutine bound_abort(kind, n, label, error)
      character(len=*), intent(in) :: kind, label
      integer(int64), intent(in) :: n
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), allocatable :: req(:)
      integer :: e
      call bind_echo_srv_t(echo)
      if (allocated(error)) return
      call make_boundary(kind, n, req, e)
      call check_(error, e == CAPNP_OK, label // ': request built')
      if (allocated(error)) return
      call drive_abort_frame(req, 'test/fixtures/cpp14-trav.rep', label, error)
   end subroutine bound_abort

   subroutine make_boundary(kind, n, frame, err)
      character(len=*), intent(in) :: kind
      integer(int64), intent(in) :: n
      integer(int8), allocatable, intent(out) :: frame(:)
      integer, intent(out) :: err
      call bind_echo_srv_t(echo)
      err = CAPNP_ERR_ARG
      select case (kind)
      case ('void')
         call make_void_slot(n, frame, err)
      case ('zcomp')
         call make_zcomp_slot(n, frame, err)
      case ('farvoid')
         call make_far_void(n, frame, err)
      case ('farz')
         call make_far_zcomp(n, frame, err)
      end select
   end subroutine make_boundary

   !> Compare one built frame with a saved 1.4.0 reply.
   subroutine drive_frame_echo(conn, fd, req, rep_path, label, error)
      type(rpc_conn_t), intent(inout), target :: conn
      integer, intent(in) :: fd
      integer(int8), intent(in), target :: req(0:)
      character(len=*), intent(in) :: rep_path, label
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), allocatable :: reply(:), got(:)
      integer :: e
      logical :: same
      call bind_echo_srv_t(echo)
      call pump_exchange(conn, fd, req, got, e)
      call check_(error, e == CAPNP_OK, label // ' served')
      if (allocated(error)) return
      call capnp_read_file(rep_path, reply, e)
      call check_(error, e == CAPNP_OK, label // ' golden readable')
      if (allocated(error)) return
      call frames_match(got, reply, same)
      call check_(error, same, label // ' echo matches 1.4.0')
   end subroutine drive_frame_echo

   subroutine fail_row(stem, label, error)
      character(len=*), intent(in) :: stem, label
      type(error_type), allocatable, intent(inout) :: error
      call bind_echo_srv_t(echo)
      if (allocated(error)) return
      call drive_copy_fail('test/fixtures/cpp14-' // trim(stem) // '.req', &
                           'test/fixtures/cpp14-' // trim(stem) // '.rep', &
                           label, error)
   end subroutine fail_row

   subroutine drive_copy_fail(req_path, rep_path, label, error)
      character(len=*), intent(in) :: req_path, rep_path, label
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), allocatable :: req(:)
      integer :: e
      call bind_echo_srv_t(echo)
      call capnp_read_file(req_path, req, e)
      call check_(error, e == CAPNP_OK, label // ': request readable')
      if (allocated(error)) return
      call drive_abort_frame(req, rep_path, label, error)
   end subroutine drive_copy_fail

   !> Same checks as a saved abort fixture, for a request built in the test.
   subroutine drive_abort_frame(req, rep_path, label, error)
      integer(int8), intent(in) :: req(0:)
      character(len=*), intent(in) :: rep_path, label
      type(error_type), allocatable, intent(inout) :: error
      type(rpc_conn_t), target :: cconn, sconn
      type(echo_srv_t), target :: echo
      type(rpc_cap_t) :: cap
      type(capnp_message_t), target :: m
      type(payload_t) :: params
      integer(int8), allocatable :: reply(:), got(:)
      integer :: e
      integer(int64) :: qid
      logical :: same, readable
      call bind_echo_srv_t(echo)
      call bind_echo_srv_t(echo)
      call open_echo_pair(cconn, sconn, echo, e)
      call check_(error, e == CAPNP_OK, label // ': socketpair')
      if (allocated(error)) return
      ! The request is written while the server reads, so a frame larger
      ! than the socket buffer still completes.
      call pump_exchange(sconn, cconn%fd, req, got, e)
      call check_(error, e == CAPNP_OK, label // ': frame read')
      if (allocated(error)) return
      call capnp_read_file(rep_path, reply, e)
      call check_(error, e == CAPNP_OK, label // ': golden readable')
      if (allocated(error)) return
      call frames_match(got, reply, same)
      call check_(error, same, label // ': failed copy sends the 1.4.0 Abort')
      if (allocated(error)) return
      call check_(error, .not. rpc_conn_alive(sconn), label // ': connection is dead')
      call rpc_bootstrap_send(sconn, cap, e)
      call check_(error, e == RPC_ERR_DEAD, label // ': later bootstrap writes nothing')
      cap%kind = RPC_CAP_IMPORT
      cap%id = 0_int64
      call rpc_call_begin(sconn, cap, 1_int64, 0, m, params, qid, e)
      if (e == CAPNP_OK) call rpc_call_send(sconn, m, e)
      call check_(error, e == RPC_ERR_DEAD, label // ': later call writes nothing')
      call px_poll_in(cconn%fd, 50, readable, e)
      call check_(error, e == CAPNP_OK .and. .not. readable, &
                  label // ': peer sees no later bytes')
      call rpc_conn_close(cconn)
      call rpc_conn_close(sconn)
   end subroutine drive_abort_frame

   subroutine fail_comp(claim, data_words, rep_path, label, error)
      integer(int64), intent(in) :: claim
      integer, intent(in) :: data_words
      character(len=*), intent(in) :: rep_path, label
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), allocatable :: req(:)
      integer :: e
      call bind_echo_srv_t(echo)
      if (allocated(error)) return
      call make_comp_claim(claim, data_words, req, e)
      call check_(error, e == CAPNP_OK, label // ': request built')
      if (allocated(error)) return
      call drive_abort_frame(req, rep_path, label, error)
   end subroutine fail_comp

   subroutine fail_far(n, rep_path, label, error)
      integer(int64), intent(in) :: n
      character(len=*), intent(in) :: rep_path, label
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), allocatable :: req(:)
      integer :: e
      call bind_echo_srv_t(echo)
      if (allocated(error)) return
      call make_far_shared(n, req, e)
      call check_(error, e == CAPNP_OK, label // ': request built')
      if (allocated(error)) return
      call drive_abort_frame(req, rep_path, label, error)
   end subroutine fail_far

   !> Inline-composite keyPart. The echo drops the claimed slack, so the
   !> recorded reply is the small copy 1.4.0 sends.
   subroutine drive_comp(conn, fd, claim, data_words, rep_path, label, error)
      type(rpc_conn_t), intent(inout), target :: conn
      integer, intent(in) :: fd
      integer(int64), intent(in) :: claim
      integer, intent(in) :: data_words
      character(len=*), intent(in) :: rep_path, label
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), allocatable :: req(:), reply(:), got(:)
      integer :: e
      logical :: same
      call bind_echo_srv_t(echo)
      call make_comp_claim(claim, data_words, req, e)
      call check_(error, e == CAPNP_OK, label // ' request built')
      if (allocated(error)) return
      call pump_exchange(conn, fd, req, got, e)
      call check_(error, e == CAPNP_OK, label // ' served')
      if (allocated(error)) return
      call capnp_read_file(rep_path, reply, e)
      call check_(error, e == CAPNP_OK, label // ' golden readable')
      if (allocated(error)) return
      call frames_match(got, reply, same)
      call check_(error, same, label // ' echo matches 1.4.0')
   end subroutine drive_comp

   !> 2000000 single-far pointers echo and the connection stays up.
   !> Cap'n Proto 1.4.0 splits that copy across segments. Segment
   !> splitting is outside this change, so the check is the reply tag
   !> and that the reply is the echo, which is far larger than an Abort.
   subroutine drive_far_echo(conn, fd, n, label, error)
      type(rpc_conn_t), intent(inout), target :: conn
      integer, intent(in) :: fd
      integer(int64), intent(in) :: n
      character(len=*), intent(in) :: label
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), allocatable :: req(:), got(:)
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      integer :: e, which
      call bind_echo_srv_t(echo)
      which = -1
      call make_far_shared(n, req, e)
      call check_(error, e == CAPNP_OK, label // ' request built')
      if (allocated(error)) return
      call pump_exchange(conn, fd, req, got, e)
      call check_(error, e == CAPNP_OK, label // ' served')
      if (allocated(error)) return
      call capnp_deserialize_bytes(got, m, e)
      if (e == CAPNP_OK) msg = message_read_root(m, e)
      if (e == CAPNP_OK) which = message_which(msg)
      call capnp_message_free(m)
      call check_(error, e == CAPNP_OK .and. which == MESSAGE_UNIMPLEMENTED_TAG &
                  .and. size(got) > 120, label // ' echo stays an Unimplemented')
   end subroutine drive_far_echo

   !> Write the request on a side thread and read its reply there, while
   !> this thread runs one server turn. The socket buffer then only has
   !> to hold a window of the frame.
   subroutine pump_exchange(conn, fd, req, reply, err)
      type(rpc_conn_t), intent(inout), target :: conn
      integer, intent(in) :: fd
      integer(int8), intent(in), target :: req(0:)
      integer(int8), allocatable, intent(out) :: reply(:)
      integer, intent(out) :: err
      type(c_ptr) :: job, rptr
      integer(c_size_t) :: nrep
      integer(c_int) :: rc, rerr
      integer(int8), pointer :: view(:)
      integer :: ignored, nshape(1)
      call bind_echo_srv_t(echo)
      err = CAPNP_ERR_IO
      job = rpc_frame_job_new(int(fd, c_int), c_loc(req(0)), &
                              int(size(req), c_size_t))
      if (.not. c_associated(job)) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      rc = rpc_frame_start(job)
      if (rc /= 0_c_int) then
         call rpc_frame_job_free(job)
         return
      end if
      call rpc_pump_once(conn, ignored)
      rc = rpc_frame_finish(job)
      rerr = rpc_frame_reply_err(job)
      nrep = rpc_frame_reply_len(job)
      rptr = rpc_frame_reply_ptr(job)
      if (rc == 0_c_int .and. rerr == 0_c_int .and. c_associated(rptr) &
          .and. nrep > 0_c_size_t) then
         nshape(1) = int(nrep)
         call c_f_pointer(rptr, view, nshape)
         allocate (reply(0:int(nrep, int64) - 1), stat=ignored)
         if (ignored == 0) then
            reply = view
            err = CAPNP_OK
         else
            err = CAPNP_ERR_ALLOC
         end if
      end if
      call rpc_frame_job_free(job)
   end subroutine pump_exchange

   !> keyPart is an inline-composite list. `claim` content words follow
   !> the tag. One element has `data_words` data words (0 or 1).
   subroutine make_comp_claim(claim, data_words, frame, err)
      integer(int64), intent(in) :: claim
      integer, intent(in) :: data_words
      integer(int8), allocatable, intent(out) :: frame(:)
      integer, intent(out) :: err
      integer(int8), allocatable :: skel(:)
      integer(int64) :: old_words, new_words, nbytes, tag, listw, at
      integer :: astat
      call bind_echo_srv_t(echo)
      call load_joinkey(skel, old_words, err)
      if (err /= CAPNP_OK) return
      new_words = old_words + 1_int64 + claim
      nbytes = 8_int64 + new_words*8_int64
      allocate (frame(0:nbytes - 1), stat=astat)
      if (astat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      frame = 0_int8
      frame(0:size(skel) - 1) = skel
      listw = list_word(7, claim)
      at = int(size(skel), int64)
      call cp_put_i64(frame, at - 8_int64, listw)
      tag = ior(shiftl(1_int64, 2), shiftl(int(data_words, int64), 32))
      call cp_put_i64(frame, at, tag)
      call cp_put_i32(frame, 4_int64, int(new_words, int32))
   end subroutine make_comp_claim

   !> keyPart is a pointer list of `n` single-far pointers at one shared
   !> landing pad and one 1-word struct.
   subroutine make_far_shared(n, frame, err)
      integer(int64), intent(in) :: n
      integer(int8), allocatable, intent(out) :: frame(:)
      integer, intent(out) :: err
      integer(int8), allocatable :: skel(:)
      integer(int64) :: old_words, new_words, nbytes, far, pad, at, i
      integer :: astat
      call bind_echo_srv_t(echo)
      call load_joinkey(skel, old_words, err)
      if (err /= CAPNP_OK) return
      new_words = old_words + n + 2_int64
      nbytes = 8_int64 + new_words*8_int64
      allocate (frame(0:nbytes - 1), stat=astat)
      if (astat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      frame = 0_int8
      frame(0:size(skel) - 1) = skel
      at = int(size(skel), int64)
      call cp_put_i64(frame, at - 8_int64, list_word(6, n))
      far = ior(2_int64, shiftl(old_words + n, 3))
      pad = shiftl(1_int64, 32)
      do i = 0_int64, n - 1_int64
         call cp_put_i64(frame, at + i*8_int64, far)
      end do
      call cp_put_i64(frame, at + n*8_int64, pad)
      call cp_put_i32(frame, 4_int64, int(new_words, int32))
   end subroutine make_far_shared

   !> keyPart's inner pointer is List(Void) of `n` elements.
   subroutine make_void_slot(n, frame, err)
      integer(int64), intent(in) :: n
      integer(int8), allocatable, intent(out) :: frame(:)
      integer, intent(out) :: err
      integer(int8), allocatable :: skel(:)
      integer(int64) :: old_words, nbytes
      integer :: astat
      call bind_echo_srv_t(echo)
      call load_joinkey(skel, old_words, err)
      if (err /= CAPNP_OK) return
      nbytes = 8_int64 + old_words*8_int64
      allocate (frame(0:nbytes - 1), stat=astat)
      if (astat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      frame = 0_int8
      frame(0:size(skel) - 1) = skel
      call cp_put_i64(frame, int(size(skel), int64) - 8_int64, list_word(0, n))
   end subroutine make_void_slot

   !> keyPart's inner pointer is a zero-size composite list of `n` elements.
   subroutine make_zcomp_slot(n, frame, err)
      integer(int64), intent(in) :: n
      integer(int8), allocatable, intent(out) :: frame(:)
      integer, intent(out) :: err
      integer(int8), allocatable :: skel(:)
      integer(int64) :: old_words, new_words, nbytes, at
      integer :: astat
      call bind_echo_srv_t(echo)
      call load_joinkey(skel, old_words, err)
      if (err /= CAPNP_OK) return
      new_words = old_words + 1_int64
      nbytes = 8_int64 + new_words*8_int64
      allocate (frame(0:nbytes - 1), stat=astat)
      if (astat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      frame = 0_int8
      frame(0:size(skel) - 1) = skel
      at = int(size(skel), int64)
      call cp_put_i64(frame, at - 8_int64, list_word(7, 0_int64))
      call cp_put_i64(frame, at, shiftl(n, 2))
      call cp_put_i32(frame, 4_int64, int(new_words, int32))
   end subroutine make_zcomp_slot

   !> The void list sits behind one far landing pad.
   subroutine make_far_void(n, frame, err)
      integer(int64), intent(in) :: n
      integer(int8), allocatable, intent(out) :: frame(:)
      integer, intent(out) :: err
      integer(int8), allocatable :: skel(:)
      integer(int64) :: old_words, new_words, nbytes, at
      integer :: astat
      call bind_echo_srv_t(echo)
      call load_joinkey(skel, old_words, err)
      if (err /= CAPNP_OK) return
      new_words = old_words + 1_int64
      nbytes = 8_int64 + new_words*8_int64
      allocate (frame(0:nbytes - 1), stat=astat)
      if (astat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      frame = 0_int8
      frame(0:size(skel) - 1) = skel
      at = int(size(skel), int64)
      call cp_put_i64(frame, at - 8_int64, ior(2_int64, shiftl(old_words, 3)))
      call cp_put_i64(frame, at, list_word(0, n))
      call cp_put_i32(frame, 4_int64, int(new_words, int32))
   end subroutine make_far_void

   !> The zero-size composite sits behind one far landing pad.
   subroutine make_far_zcomp(n, frame, err)
      integer(int64), intent(in) :: n
      integer(int8), allocatable, intent(out) :: frame(:)
      integer, intent(out) :: err
      integer(int8), allocatable :: skel(:)
      integer(int64) :: old_words, new_words, nbytes, at
      integer :: astat
      call bind_echo_srv_t(echo)
      call load_joinkey(skel, old_words, err)
      if (err /= CAPNP_OK) return
      new_words = old_words + 2_int64
      nbytes = 8_int64 + new_words*8_int64
      allocate (frame(0:nbytes - 1), stat=astat)
      if (astat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      frame = 0_int8
      frame(0:size(skel) - 1) = skel
      at = int(size(skel), int64)
      call cp_put_i64(frame, at - 8_int64, ior(2_int64, shiftl(old_words, 3)))
      call cp_put_i64(frame, at, list_word(7, 0_int64))
      call cp_put_i64(frame, at + 8_int64, shiftl(n, 2))
      call cp_put_i32(frame, 4_int64, int(new_words, int32))
   end subroutine make_far_zcomp

   subroutine load_joinkey(skel, words, err)
      integer(int8), allocatable, intent(out) :: skel(:)
      integer(int64), intent(out) :: words
      integer, intent(out) :: err
      call bind_echo_srv_t(echo)
      call capnp_read_file('test/fixtures/cpp14-joinkey.req', skel, err)
      if (err /= CAPNP_OK) return
      words = int(cp_get_i32(skel, 4_int64), int64)
   end subroutine load_joinkey

   !> Single-segment Join padded with zero words so the frame is `words`
   !> words, header included; the void list stays in the leading words.
   subroutine make_padded_void(n, words, frame, err)
      integer(int64), intent(in) :: n, words
      integer(int8), allocatable, intent(out) :: frame(:)
      integer, intent(out) :: err
      integer(int8), allocatable :: skel(:)
      integer(int64) :: old_words, nbytes
      integer :: astat
      call bind_echo_srv_t(echo)
      call load_joinkey(skel, old_words, err)
      if (err /= CAPNP_OK) return
      nbytes = words*8_int64
      allocate (frame(0:nbytes - 1_int64), stat=astat)
      if (astat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      frame = 0_int8
      frame(0:size(skel) - 1) = skel
      call cp_put_i64(frame, int(size(skel), int64) - 8_int64, list_word(0, n))
      call cp_put_i32(frame, 4_int64, int(words - 1_int64, int32))
   end subroutine make_padded_void

   !> Two-segment Join of `words` words. Segment 0 is the Join object,
   !> and the second segment's size sits in the second word.
   subroutine make_two_seg_void(n, words, frame, err)
      integer(int64), intent(in) :: n, words
      integer(int8), allocatable, intent(out) :: frame(:)
      integer, intent(out) :: err
      integer(int8), allocatable :: skel(:)
      integer(int64) :: old_words, seg1, nbytes
      integer :: astat
      call bind_echo_srv_t(echo)
      call load_joinkey(skel, old_words, err)
      if (err /= CAPNP_OK) return
      seg1 = words - 2_int64 - old_words
      nbytes = words*8_int64
      allocate (frame(0:nbytes - 1_int64), stat=astat)
      if (astat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      frame = 0_int8
      call cp_put_i32(frame, 0_int64, 1_int32)
      call cp_put_i32(frame, 4_int64, int(old_words, int32))
      call cp_put_i32(frame, 8_int64, int(seg1, int32))
      frame(16:16 + size(skel) - 8 - 1) = skel(8:)
      call cp_put_i64(frame, 16_int64 + int(size(skel), int64) - 16_int64, list_word(0, n))
   end subroutine make_two_seg_void

   !> Three-segment Join of `words` words. Segment 0 holds the Join object
   !> (optionally zero-padded to `seg0_words`), and segment 1 and segment 2
   !> sizes occupy the second header word.
   subroutine make_three_seg_void(n, words, frame, err, seg0_words)
      integer(int64), intent(in) :: n, words
      integer(int8), allocatable, intent(out) :: frame(:)
      integer, intent(out) :: err
      integer(int64), intent(in), optional :: seg0_words
      integer(int8), allocatable :: skel(:)
      integer(int64) :: old_words, s0, seg2, nbytes
      integer :: astat
      call bind_echo_srv_t(echo)
      call load_joinkey(skel, old_words, err)
      if (err /= CAPNP_OK) return
      s0 = old_words
      if (present(seg0_words)) then
         if (seg0_words > s0) s0 = seg0_words
      end if
      seg2 = words - 2_int64 - s0 - 1_int64
      nbytes = words*8_int64
      allocate (frame(0:nbytes - 1_int64), stat=astat)
      if (astat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      frame = 0_int8
      call cp_put_i32(frame, 0_int64, 2_int32)
      call cp_put_i32(frame, 4_int64, int(s0, int32))
      call cp_put_i32(frame, 8_int64, 1_int32)
      call cp_put_i32(frame, 12_int64, int(seg2, int32))
      frame(16:16 + size(skel) - 8 - 1) = skel(8:)
      call cp_put_i64(frame, 16_int64 + int(size(skel), int64) - 16_int64, list_word(0, n))
   end subroutine make_three_seg_void

   pure function list_word(esize, count) result(w)
      integer, intent(in) :: esize
      integer(int64), intent(in) :: count
      integer(int64) :: w
      w = 1_int64
      w = ior(w, shiftl(int(esize, int64), 32))
      w = ior(w, shiftl(count, 35))
   end function list_word


   subroutine counting_membrane_policy_t_in_raw(raw, interface_id, method_id, err)
      type(c_ptr), intent(in) :: raw
      integer(int64), intent(in) :: interface_id
      integer, intent(in) :: method_id
      integer, intent(out) :: err
      type(counting_membrane_policy_t), pointer :: self
      call c_f_pointer(raw, self)
      call counting_inbound_call(self, interface_id, method_id, err)
   end subroutine counting_membrane_policy_t_in_raw

   subroutine counting_membrane_policy_t_out_raw(raw, interface_id, method_id, err)
      type(c_ptr), intent(in) :: raw
      integer(int64), intent(in) :: interface_id
      integer, intent(in) :: method_id
      integer, intent(out) :: err
      type(counting_membrane_policy_t), pointer :: self
      call c_f_pointer(raw, self)
      call counting_outbound_call(self, interface_id, method_id, err)
   end subroutine counting_membrane_policy_t_out_raw

   subroutine bind_counting_membrane_policy_t(obj)
      type(counting_membrane_policy_t), intent(inout), target :: obj
      call rpc_policy_bind(obj%pol, &
         inbound=counting_membrane_policy_t_in_raw, &
         outbound=counting_membrane_policy_t_out_raw)
   end subroutine bind_counting_membrane_policy_t


   subroutine many_caps_srv_t_dispatch_raw(raw, ctx, err)
      type(c_ptr), intent(in) :: raw
      type(rpc_call_ctx_t), intent(inout) :: ctx
      integer, intent(out) :: err
      type(many_caps_srv_t), pointer :: self
      call c_f_pointer(raw, self)
      call many_caps_dispatch(self, ctx, err)
   end subroutine many_caps_srv_t_dispatch_raw

   subroutine many_caps_srv_t_free_raw(raw)
      type(c_ptr), intent(in) :: raw
      type(many_caps_srv_t), pointer :: self
      call c_f_pointer(raw, self)
      if (associated(self)) deallocate (self)
   end subroutine many_caps_srv_t_free_raw

   subroutine bind_many_caps_srv_t(obj)
      type(many_caps_srv_t), intent(inout), target :: obj
      call rpc_server_bind(obj%rpc, many_caps_srv_t_dispatch_raw, many_caps_srv_t_free_raw)
   end subroutine bind_many_caps_srv_t


   subroutine own_pipeline_srv_t_dispatch_raw(raw, ctx, err)
      type(c_ptr), intent(in) :: raw
      type(rpc_call_ctx_t), intent(inout) :: ctx
      integer, intent(out) :: err
      type(own_pipeline_srv_t), pointer :: self
      call c_f_pointer(raw, self)
      call own_pipeline_dispatch(self, ctx, err)
   end subroutine own_pipeline_srv_t_dispatch_raw

   subroutine own_pipeline_srv_t_free_raw(raw)
      type(c_ptr), intent(in) :: raw
      type(own_pipeline_srv_t), pointer :: self
      call c_f_pointer(raw, self)
      if (associated(self)) deallocate (self)
   end subroutine own_pipeline_srv_t_free_raw

   subroutine bind_own_pipeline_srv_t(obj)
      type(own_pipeline_srv_t), intent(inout), target :: obj
      call rpc_server_bind(obj%rpc, own_pipeline_srv_t_dispatch_raw, own_pipeline_srv_t_free_raw)
   end subroutine bind_own_pipeline_srv_t


   subroutine peer_cap_srv_t_dispatch_raw(raw, ctx, err)
      type(c_ptr), intent(in) :: raw
      type(rpc_call_ctx_t), intent(inout) :: ctx
      integer, intent(out) :: err
      type(peer_cap_srv_t), pointer :: self
      call c_f_pointer(raw, self)
      call peer_cap_dispatch(self, ctx, err)
   end subroutine peer_cap_srv_t_dispatch_raw

   subroutine peer_cap_srv_t_free_raw(raw)
      type(c_ptr), intent(in) :: raw
      type(peer_cap_srv_t), pointer :: self
      call c_f_pointer(raw, self)
      if (associated(self)) deallocate (self)
   end subroutine peer_cap_srv_t_free_raw

   subroutine bind_peer_cap_srv_t(obj)
      type(peer_cap_srv_t), intent(inout), target :: obj
      call rpc_server_bind(obj%rpc, peer_cap_srv_t_dispatch_raw, peer_cap_srv_t_free_raw)
   end subroutine bind_peer_cap_srv_t


   subroutine stage_srv_t_dispatch_raw(raw, ctx, err)
      type(c_ptr), intent(in) :: raw
      type(rpc_call_ctx_t), intent(inout) :: ctx
      integer, intent(out) :: err
      type(stage_srv_t), pointer :: self
      call c_f_pointer(raw, self)
      call stage_srv_dispatch(self, ctx, err)
   end subroutine stage_srv_t_dispatch_raw

   subroutine stage_srv_t_free_raw(raw)
      type(c_ptr), intent(in) :: raw
      type(stage_srv_t), pointer :: self
      call c_f_pointer(raw, self)
      if (associated(self)) deallocate (self)
   end subroutine stage_srv_t_free_raw

   subroutine bind_stage_srv_t(obj)
      type(stage_srv_t), intent(inout), target :: obj
      call rpc_server_bind(obj%rpc, stage_srv_t_dispatch_raw, stage_srv_t_free_raw)
   end subroutine bind_stage_srv_t


   subroutine order_srv_t_dispatch_raw(raw, ctx, err)
      type(c_ptr), intent(in) :: raw
      type(rpc_call_ctx_t), intent(inout) :: ctx
      integer, intent(out) :: err
      type(order_srv_t), pointer :: self
      call c_f_pointer(raw, self)
      call order_dispatch(self, ctx, err)
   end subroutine order_srv_t_dispatch_raw

   subroutine order_srv_t_free_raw(raw)
      type(c_ptr), intent(in) :: raw
      type(order_srv_t), pointer :: self
      call c_f_pointer(raw, self)
      if (associated(self)) deallocate (self)
   end subroutine order_srv_t_free_raw

   subroutine bind_order_srv_t(obj)
      type(order_srv_t), intent(inout), target :: obj
      call rpc_server_bind(obj%rpc, order_srv_t_dispatch_raw, order_srv_t_free_raw)
   end subroutine bind_order_srv_t


   subroutine reflect_srv_t_dispatch_raw(raw, ctx, err)
      type(c_ptr), intent(in) :: raw
      type(rpc_call_ctx_t), intent(inout) :: ctx
      integer, intent(out) :: err
      type(reflect_srv_t), pointer :: self
      call c_f_pointer(raw, self)
      call reflect_dispatch(self, ctx, err)
   end subroutine reflect_srv_t_dispatch_raw

   subroutine reflect_srv_t_free_raw(raw)
      type(c_ptr), intent(in) :: raw
      type(reflect_srv_t), pointer :: self
      call c_f_pointer(raw, self)
      if (associated(self)) deallocate (self)
   end subroutine reflect_srv_t_free_raw

   subroutine bind_reflect_srv_t(obj)
      type(reflect_srv_t), intent(inout), target :: obj
      call rpc_server_bind(obj%rpc, reflect_srv_t_dispatch_raw, reflect_srv_t_free_raw)
   end subroutine bind_reflect_srv_t


   subroutine pump_srv_t_dispatch_raw(raw, ctx, err)
      type(c_ptr), intent(in) :: raw
      type(rpc_call_ctx_t), intent(inout) :: ctx
      integer, intent(out) :: err
      type(pump_srv_t), pointer :: self
      call c_f_pointer(raw, self)
      call pump_dispatch(self, ctx, err)
   end subroutine pump_srv_t_dispatch_raw

   subroutine pump_srv_t_free_raw(raw)
      type(c_ptr), intent(in) :: raw
      type(pump_srv_t), pointer :: self
      call c_f_pointer(raw, self)
      if (associated(self)) deallocate (self)
   end subroutine pump_srv_t_free_raw

   subroutine bind_pump_srv_t(obj)
      type(pump_srv_t), intent(inout), target :: obj
      call rpc_server_bind(obj%rpc, pump_srv_t_dispatch_raw, pump_srv_t_free_raw)
   end subroutine bind_pump_srv_t


   subroutine defer_srv_t_dispatch_raw(raw, ctx, err)
      type(c_ptr), intent(in) :: raw
      type(rpc_call_ctx_t), intent(inout) :: ctx
      integer, intent(out) :: err
      type(defer_srv_t), pointer :: self
      call c_f_pointer(raw, self)
      call defer_dispatch(self, ctx, err)
   end subroutine defer_srv_t_dispatch_raw

   subroutine defer_srv_t_free_raw(raw)
      type(c_ptr), intent(in) :: raw
      type(defer_srv_t), pointer :: self
      call c_f_pointer(raw, self)
      if (associated(self)) deallocate (self)
   end subroutine defer_srv_t_free_raw

   subroutine bind_defer_srv_t(obj)
      type(defer_srv_t), intent(inout), target :: obj
      call rpc_server_bind(obj%rpc, defer_srv_t_dispatch_raw, defer_srv_t_free_raw)
   end subroutine bind_defer_srv_t


   subroutine selfie_maker_t_dispatch_raw(raw, ctx, err)
      type(c_ptr), intent(in) :: raw
      type(rpc_call_ctx_t), intent(inout) :: ctx
      integer, intent(out) :: err
      type(selfie_maker_t), pointer :: self
      call c_f_pointer(raw, self)
      call selfie_maker_dispatch(self, ctx, err)
   end subroutine selfie_maker_t_dispatch_raw

   subroutine selfie_maker_t_free_raw(raw)
      type(c_ptr), intent(in) :: raw
      type(selfie_maker_t), pointer :: self
      call c_f_pointer(raw, self)
      if (associated(self)) deallocate (self)
   end subroutine selfie_maker_t_free_raw

   subroutine bind_selfie_maker_t(obj)
      type(selfie_maker_t), intent(inout), target :: obj
      call rpc_server_bind(obj%rpc, selfie_maker_t_dispatch_raw, selfie_maker_t_free_raw)
   end subroutine bind_selfie_maker_t


   subroutine selfie_srv_t_dispatch_raw(raw, ctx, err)
      type(c_ptr), intent(in) :: raw
      type(rpc_call_ctx_t), intent(inout) :: ctx
      integer, intent(out) :: err
      type(selfie_srv_t), pointer :: self
      call c_f_pointer(raw, self)
      call selfie_dispatch(self, ctx, err)
   end subroutine selfie_srv_t_dispatch_raw

   subroutine selfie_srv_t_free_raw(raw)
      type(c_ptr), intent(in) :: raw
      type(selfie_srv_t), pointer :: self
      call c_f_pointer(raw, self)
      if (associated(self)) deallocate (self)
   end subroutine selfie_srv_t_free_raw

   subroutine bind_selfie_srv_t(obj)
      type(selfie_srv_t), intent(inout), target :: obj
      call rpc_server_bind(obj%rpc, selfie_srv_t_dispatch_raw, selfie_srv_t_free_raw)
   end subroutine bind_selfie_srv_t


   subroutine quiet_srv_t_dispatch_raw(raw, ctx, err)
      type(c_ptr), intent(in) :: raw
      type(rpc_call_ctx_t), intent(inout) :: ctx
      integer, intent(out) :: err
      type(quiet_srv_t), pointer :: self
      call c_f_pointer(raw, self)
      call quiet_dispatch(self, ctx, err)
   end subroutine quiet_srv_t_dispatch_raw

   subroutine quiet_srv_t_free_raw(raw)
      type(c_ptr), intent(in) :: raw
      type(quiet_srv_t), pointer :: self
      call c_f_pointer(raw, self)
      if (associated(self)) deallocate (self)
   end subroutine quiet_srv_t_free_raw

   subroutine bind_quiet_srv_t(obj)
      type(quiet_srv_t), intent(inout), target :: obj
      call rpc_server_bind(obj%rpc, quiet_srv_t_dispatch_raw, quiet_srv_t_free_raw)
   end subroutine bind_quiet_srv_t


   subroutine read_srv_t_dispatch_raw(raw, ctx, err)
      type(c_ptr), intent(in) :: raw
      type(rpc_call_ctx_t), intent(inout) :: ctx
      integer, intent(out) :: err
      type(read_srv_t), pointer :: self
      call c_f_pointer(raw, self)
      call read_dispatch(self, ctx, err)
   end subroutine read_srv_t_dispatch_raw

   subroutine read_srv_t_free_raw(raw)
      type(c_ptr), intent(in) :: raw
      type(read_srv_t), pointer :: self
      call c_f_pointer(raw, self)
      if (associated(self)) deallocate (self)
   end subroutine read_srv_t_free_raw

   subroutine bind_read_srv_t(obj)
      type(read_srv_t), intent(inout), target :: obj
      call rpc_server_bind(obj%rpc, read_srv_t_dispatch_raw, read_srv_t_free_raw)
   end subroutine bind_read_srv_t


   subroutine acc_srv_t_dispatch_raw(raw, ctx, err)
      type(c_ptr), intent(in) :: raw
      type(rpc_call_ctx_t), intent(inout) :: ctx
      integer, intent(out) :: err
      type(acc_srv_t), pointer :: self
      call c_f_pointer(raw, self)
      call acc_dispatch(self, ctx, err)
   end subroutine acc_srv_t_dispatch_raw

   subroutine acc_srv_t_free_raw(raw)
      type(c_ptr), intent(in) :: raw
      type(acc_srv_t), pointer :: self
      call c_f_pointer(raw, self)
      if (associated(self)) deallocate (self)
   end subroutine acc_srv_t_free_raw

   subroutine bind_acc_srv_t(obj)
      type(acc_srv_t), intent(inout), target :: obj
      call rpc_server_bind(obj%rpc, acc_srv_t_dispatch_raw, acc_srv_t_free_raw)
   end subroutine bind_acc_srv_t


   subroutine fail_stream_t_send_raw(raw, bytes, err)
      type(c_ptr), intent(in) :: raw
      integer(int8), intent(inout), target :: bytes(:)
      integer, intent(out) :: err
      type(fail_stream_t), pointer :: self
      call c_f_pointer(raw, self)
      call fail_stream_send(self, bytes, err)
   end subroutine fail_stream_t_send_raw

   subroutine fail_stream_t_recv_raw(raw, bytes, err)
      type(c_ptr), intent(in) :: raw
      integer(int8), intent(inout), target :: bytes(:)
      integer, intent(out) :: err
      type(fail_stream_t), pointer :: self
      call c_f_pointer(raw, self)
      call fail_stream_recv(self, bytes, err)
   end subroutine fail_stream_t_recv_raw

   subroutine fail_stream_t_poll_raw(raw, timeout_ms, readable, err)
      type(c_ptr), intent(in) :: raw
      integer, intent(in) :: timeout_ms
      logical, intent(out) :: readable
      integer, intent(out) :: err
      type(fail_stream_t), pointer :: self
      call c_f_pointer(raw, self)
      call fail_stream_poll(self, timeout_ms, readable, err)
   end subroutine fail_stream_t_poll_raw

   subroutine fail_stream_t_close_raw(raw)
      type(c_ptr), intent(in) :: raw
      type(fail_stream_t), pointer :: self
      call c_f_pointer(raw, self)
      call fail_stream_close(self)
   end subroutine fail_stream_t_close_raw

   subroutine bind_fail_stream_t(obj)
      type(fail_stream_t), intent(inout), target :: obj
      call rpc_stream_bind(obj%rpc_byte_stream_t, fail_stream_t_send_raw, &
         fail_stream_t_recv_raw, fail_stream_t_poll_raw, fail_stream_t_close_raw, c_loc(obj))
   end subroutine bind_fail_stream_t


   subroutine table_stream_t_send_raw(raw, bytes, err)
      type(c_ptr), intent(in) :: raw
      integer(int8), intent(inout), target :: bytes(:)
      integer, intent(out) :: err
      type(table_stream_t), pointer :: self
      call c_f_pointer(raw, self)
      call table_stream_send(self, bytes, err)
   end subroutine table_stream_t_send_raw

   subroutine table_stream_t_recv_raw(raw, bytes, err)
      type(c_ptr), intent(in) :: raw
      integer(int8), intent(inout), target :: bytes(:)
      integer, intent(out) :: err
      type(table_stream_t), pointer :: self
      call c_f_pointer(raw, self)
      call table_stream_recv(self, bytes, err)
   end subroutine table_stream_t_recv_raw

   subroutine table_stream_t_poll_raw(raw, timeout_ms, readable, err)
      type(c_ptr), intent(in) :: raw
      integer, intent(in) :: timeout_ms
      logical, intent(out) :: readable
      integer, intent(out) :: err
      type(table_stream_t), pointer :: self
      call c_f_pointer(raw, self)
      call table_stream_poll(self, timeout_ms, readable, err)
   end subroutine table_stream_t_poll_raw

   subroutine table_stream_t_close_raw(raw)
      type(c_ptr), intent(in) :: raw
      type(table_stream_t), pointer :: self
      call c_f_pointer(raw, self)
      call table_stream_close(self)
   end subroutine table_stream_t_close_raw

   subroutine bind_table_stream_t(obj)
      type(table_stream_t), intent(inout), target :: obj
      call rpc_stream_bind(obj%rpc_byte_stream_t, table_stream_t_send_raw, &
         table_stream_t_recv_raw, table_stream_t_poll_raw, table_stream_t_close_raw, c_loc(obj))
   end subroutine bind_table_stream_t

end module test_rpc

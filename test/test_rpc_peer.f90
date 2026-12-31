!> A raw peer scripts each session and reads every frame back as text.
!> Each case scripts one exchange and expects what C++ 1.4.0 does in
!> it. Many replay a script of the differential checker
!> (interop/rpc-diff) and expect the frames C++ sends.
module test_rpc_peer
   use, intrinsic :: iso_c_binding, only: c_ptr, c_f_pointer, c_loc
   use testdrive, only: unittest_type, error_type, check
   use capnp
   use rpc_capnp
   use capnp_posix
   use capnp_rpc
   use capnp_rpc_transport
   use rpc_servers, only: echo_srv_t, ECHO_IFACE, bind_echo_srv_t
   implicit none
   private

   public :: bind_mix_srv_t
   public :: collect_rpc_peer

   !> Method 2 returns a new local export, and method 7 answers later.
   !> Any other method returns the caller's export 4 as receiverHosted,
   !> as a reflect call does.
   !> Method 6 keeps parameter cap 0 and returns it when it is this server.
   type :: mix_srv_t
   type(rpc_server_t) :: rpc
      type(rpc_server_t), pointer :: inner => null()
      type(rpc_conn_t), pointer :: conn => null()
end type mix_srv_t

   !> Server for the kept-capability cases, after the C++ 1.6.1 probe
   !> Probe interface. Params hold n in data word 0 and a capability in
   !> pointer 0. Method 0 answers n = base, 1 keeps param cap 0 as
   !> kp_kept(n), 3 releases kp_kept(n), and 4 returns a capability
   !> chosen by n: 200 kp_child, 300 kp_child2, 400 a new owned server,
   !> 600 kp_wrap (a membrane around kp_child). Method 5 pumps twice, then
   !> keeps as method 1 does. Method 6 returns kp_boot and defers.
   type :: kp_srv_t
      type(rpc_server_t) :: rpc
      integer(int64) :: base = 100_int64
      logical :: counted = .false.
   end type kp_srv_t

   type(echo_srv_t), target :: made
   type(kp_srv_t), target :: kp_boot, kp_child, kp_child2
   type(rpc_membrane_server_t), target :: kp_wrap
   type(rpc_membrane_policy_t), target :: kp_pol
   type(rpc_conn_t), pointer :: kp_conn => null()
   type(rpc_cap_t) :: kp_kept(0:3)
   integer :: kp_keep_err = 0, kp_freed = 0, kp_inbound = 0
   integer :: kp_no_ops(0)
   type(rpc_membrane_policy_t), target :: kp_rpol
   character(len=2), parameter :: NOCAPS(0) = [character(len=2) ::]
   integer(int64), parameter :: NOIDS(0) = [integer(int64) ::]

contains

   subroutine collect_rpc_peer(testsuite)
      type(unittest_type), allocatable, intent(out) :: testsuite(:)
      call bind_echo_srv_t(made)
      allocate (testsuite(79))
      testsuite(1)%name = "param-promise-merge-hosted"
      testsuite(1)%test => t_merge_hosted
      testsuite(2)%name = "param-promise-merge-promise"
      testsuite(2)%test => t_merge_promise
      testsuite(3)%name = "fwd-ra-released-param"
      testsuite(3)%test => t_fwd_ra_released
      testsuite(4)%name = "released-export-reuse-in-dispatch"
      testsuite(4)%test => t_reuse_in_dispatch
      testsuite(5)%name = "yourself-drops-opp"
      testsuite(5)%test => t_yourself_opp
      testsuite(6)%name = "npp-fwd-keeps-promise-import"
      testsuite(6)%test => t_npp_keeps_promise
      testsuite(7)%name = "finish-plain-fwd-npp"
      testsuite(7)%test => t_fin_plain_npp
      testsuite(8)%name = "finish-plain-fwd-yourself"
      testsuite(8)%test => t_fin_plain_yourself
      testsuite(9)%name = "fwd-ra-plain-pending"
      testsuite(9)%test => t_fwd_ra_plain
      testsuite(10)%name = "proxy-early-finish"
      testsuite(10)%test => t_proxy_early_finish
      testsuite(11)%name = "disembargo-plain-fwd"
      testsuite(11)%test => t_dis_plain
      testsuite(12)%name = "disembargo-plain-fwd-cap"
      testsuite(12)%test => t_dis_plain_cap
      testsuite(13)%name = "disembargo-plain-fwd-finish"
      testsuite(13)%test => t_dis_plain_finish
      testsuite(14)%name = "disembargo-plain-fwd-promise-cap"
      testsuite(14)%test => t_dis_plain_promise
      testsuite(15)%name = "fwd-ra-running-answer"
      testsuite(15)%test => t_fwd_ra_running
      testsuite(16)%name = "disembargo-running-answer-proxy"
      testsuite(16)%test => t_dis_ra_running
      testsuite(17)%name = "param-promise-resolve-to-live-import"
      testsuite(17)%test => t_live_import
      testsuite(18)%name = "yourself-npp-plain-fwd"
      testsuite(18)%test => t_yourself_npp
      testsuite(19)%name = "disembargo-plain-fwd-npp"
      testsuite(19)%test => t_dis_plain_npp
      testsuite(20)%name = "fwd-ra-pending-npp"
      testsuite(20)%test => t_fwd_ra_pending_npp
      testsuite(21)%name = "fwd-ra-returned-npp"
      testsuite(21)%test => t_fwd_ra_returned_npp
      testsuite(22)%name = "disembargo-plain-fwd-opp"
      testsuite(22)%test => t_dis_plain_opp
      testsuite(23)%name = "finish-plain-fwd-opp"
      testsuite(23)%test => t_fin_plain_opp
      testsuite(24)%name = "plain-fwd-opp-after-return"
      testsuite(24)%test => t_opp_after_return
      testsuite(25)%name = "fwd-ra-failed-answer"
      testsuite(25)%test => t_fwd_ra_failed
      testsuite(26)%name = "fwd-ra-unknown-answer"
      testsuite(26)%test => t_fwd_ra_unknown
      testsuite(27)%name = "fwd-rh-broken-proxy"
      testsuite(27)%test => t_fwd_rh_broken
      testsuite(28)%name = "fwd-rh-broken-promise-again"
      testsuite(28)%test => t_fwd_rh_broken_again
      testsuite(29)%name = "fwd-rh-npp-promise-again"
      testsuite(29)%test => t_fwd_rh_npp_again
      testsuite(30)%name = "fwd-sp-resolve-to-ra"
      testsuite(30)%test => t_fwd_sp_ra
      testsuite(31)%name = "param-promise-written-merge"
      testsuite(31)%test => t_written_merge
      testsuite(32)%name = "fwd-sp-resolve-to-ra-import"
      testsuite(32)%test => t_fwd_sp_ra_import
      testsuite(33)%name = "fwd-sp-resolve-to-ra-pending-npp"
      testsuite(33)%test => t_fwd_sp_ra_npp
      testsuite(34)%name = "embargo-id-reused"
      testsuite(34)%test => t_embargo_reuse
      testsuite(35)%name = "fwd-rh-resolved-proxy"
      testsuite(35)%test => t_fwd_rh_resolved
      testsuite(36)%name = "fwd-rh-null-proxy"
      testsuite(36)%test => t_fwd_rh_null
      testsuite(37)%name = "released-proxy-unindexes"
      testsuite(37)%test => t_proxy_unindexes
      testsuite(38)%name = "resolve-to-ra-returned-npp"
      testsuite(38)%test => t_ra_ret_npp
      testsuite(39)%name = "disembargo-running-answer-proxy-question"
      testsuite(39)%test => t_dis_ra_running_q
      testsuite(40)%name = "call-promised-answer-self"
      testsuite(40)%test => t_call_pa_self
      testsuite(41)%name = "peer-abort-echoes-remote-exception"
      testsuite(41)%test => t_peer_abort_reply
      testsuite(42)%name = "disembargo-promised-answer-noncap"
      testsuite(42)%test => t_dis_pa_noncap
      testsuite(43)%name = "disembargo-unimplemented-text"
      testsuite(43)%test => t_dis_unimpl_text
      testsuite(44)%name = "pipeline-preserves-exception-type"
      testsuite(44)%test => t_pipeline_exc_type
      testsuite(45)%name = "proxy-pin-frees-released-export-id"
      testsuite(45)%test => t_proxy_pin_frees_id
      testsuite(46)%name = "fwd-rh-running-proxy"
      testsuite(46)%test => t_fwd_rh_running_proxy
      testsuite(47)%name = "bad-root-abort"
      testsuite(47)%test => t_bad_root_abort
      testsuite(48)%name = "dup-question-call-return"
      testsuite(48)%test => t_dup_question_call
      testsuite(49)%name = "keep-param-receiver-answer"
      testsuite(49)%test => t_keep_receiver_answer
      testsuite(50)%name = "clamp-exception-type-result"
      testsuite(50)%test => t_clamp_result_type
      testsuite(51)%name = "clamp-exception-type-forwarded-return"
      testsuite(51)%test => t_clamp_fwd_return_type
      testsuite(52)%name = "clamp-exception-type-pipelined-call"
      testsuite(52)%test => t_clamp_pipeline_type
      testsuite(53)%name = "clamp-exception-type-disembargo"
      testsuite(53)%test => t_clamp_disembargo_type
      call collect_kept_caps(testsuite(54:79))
   end subroutine collect_rpc_peer

   subroutine collect_kept_caps(ts)
      type(unittest_type), intent(inout) :: ts(:)
      call bind_echo_srv_t(made)
      ts(1)%name = "kept-ra-bootstrap-after-release"
      ts(1)%test => t_kp_ra_boot_release
      ts(2)%name = "kept-ra-bootstrap-release-keeps-wire-ref"
      ts(2)%test => t_kp_ra_boot_drop
      ts(3)%name = "kept-ra-noop-transforms"
      ts(3)%test => t_kp_noop
      ts(4)%name = "kept-ra-only-promise-pipeline"
      ts(4)%test => t_kp_opp
      ts(5)%name = "kept-ra-yourself"
      ts(5)%test => t_kp_yourself
      ts(6)%name = "kept-rh-after-release-reuses-id"
      ts(6)%test => t_kp_rh_release
      ts(7)%name = "kept-same-export-twice"
      ts(7)%test => t_kp_twice
      ts(8)%name = "kept-passed-on-as-result"
      ts(8)%test => t_kp_give
      ts(9)%name = "kept-passed-on-as-param"
      ts(9)%test => t_kp_pass
      ts(10)%name = "kept-then-conn-close"
      ts(10)%test => t_kp_close
      ts(11)%name = "kept-membrane-export"
      ts(11)%test => t_kp_membrane
      ts(12)%name = "kept-rh-pipe-proxy-refused"
      ts(12)%test => t_kp_pipe_proxy
      ts(13)%name = "kept-local-call-across-move"
      ts(13)%test => t_kp_local_call_move
      ts(14)%name = "kept-membrane-redirect-after-move"
      ts(14)%test => t_kp_mem_redirect
      ts(15)%name = "kept-rh-released-and-forged-refused"
      ts(15)%test => t_kp_rh_released_forged
      ts(16)%name = "kept-membrane-redirect-same-id"
      ts(16)%test => t_kp_mem_redirect_same_id
      ts(17)%name = "kept-release-between-begin-and-send"
      ts(17)%test => t_kp_release_before_send
      ts(18)%name = "kept-release-then-abandon"
      ts(18)%test => t_kp_release_then_abandon
      ts(19)%name = "kept-token-cross-connection"
      ts(19)%test => t_kp_token_cross_conn
      ts(20)%name = "kept-ra-resolve-after-move"
      ts(20)%test => t_kp_ra_resolve_moved
      ts(21)%name = "kept-proxy-rh-released-refused"
      ts(21)%test => t_proxy_rh_released
      ts(22)%name = "kept-disembargo-proxy-released"
      ts(22)%test => t_dis_proxy_released
      ts(23)%name = "kept-rh-param-released-during-dispatch"
      ts(23)%test => t_kp_rh_param_pump
      ts(24)%name = "kept-rh-param-released-while-queued"
      ts(24)%test => t_kp_rh_param_queued
      ts(25)%name = "rh-param-pin-dropped-at-return-and-close"
      ts(25)%test => t_rh_param_pin_lifetime
      ts(26)%name = "queued-pipeline-after-result-moved"
      ts(26)%test => t_queued_pipeline_moved
   end subroutine collect_kept_caps

   subroutine mix_dispatch(self, ctx, err)
      type(mix_srv_t), intent(inout) :: self
      type(rpc_call_ctx_t), intent(inout) :: ctx
      integer, intent(out) :: err
      type(capnp_ptr_t) :: s, ctab
      type(cap_descriptor_t) :: cd
      integer :: idx
      call bind_echo_srv_t(made)
      if (ctx%method_id == 7) then
         err = CAPNP_OK
         call rpc_ctx_defer(ctx)
         return
      end if
      if (ctx%method_id == 99) then
         call rpc_ctx_unimplemented_method(ctx, 'test.capnp:Mix', ECHO_IFACE, err)
         return
      end if
      if (ctx%method_id == 6 .and. associated(self%conn)) then
         block
            type(rpc_cap_t) :: kept
            type(capnp_ptr_t) :: cp
            type(rpc_held_t) :: h
            cp = capnp_getp(ctx%params, 0, err)
            if (err == CAPNP_OK) call rpc_ctx_keep_param_cap(self%conn, ctx, cp%capidx, kept, err)
            if (err /= CAPNP_OK) then
               call rpc_ctx_fail(ctx, 'keep_param_cap failed', err)
               return
            end if
            call held_from_server(h, self%rpc)
            if (kept%kind /= RPC_CAP_LOCAL .or. .not. held_same(h, self%conn%exports(kept%id)%srv)) then
               call rpc_release_send(self%conn, kept, err)
               call rpc_ctx_fail(ctx, 'kept a different capability', err)
               return
            end if
            call rpc_release_send(self%conn, kept, err)
            idx = rpc_ctx_export_cap(ctx, self%rpc, err)
            s = capnp_new_struct(ctx%rmsg, 0, 1, err)
            if (err == CAPNP_OK) call capnp_setp(s, 0, rpc_make_cap_ptr(ctx%rmsg, idx), err)
            if (err == CAPNP_OK) call payload_content_set(ctx%results, s, err)
         end block
         return
      end if
      s = capnp_new_struct(ctx%rmsg, 0, 1, err)
      if (err /= CAPNP_OK) return
      if (ctx%method_id == 2) then
         idx = rpc_ctx_export_cap(ctx, self%inner, err)
         if (err /= CAPNP_OK) return
         call capnp_setp(s, 0, rpc_make_cap_ptr(ctx%rmsg, idx), err)
         if (err == CAPNP_OK) call payload_content_set(ctx%results, s, err)
         return
      end if
      call capnp_setp(s, 0, rpc_make_cap_ptr(ctx%rmsg, 0), err)
      if (err == CAPNP_OK) call payload_content_set(ctx%results, s, err)
      if (err == CAPNP_OK) ctab = payload_cap_table_init(ctx%results, 1_int64, err)
      if (err == CAPNP_OK) cd%p = capnp_list_get_struct(ctab, 0, err)
      if (err == CAPNP_OK) call cap_descriptor_receiver_hosted_set(cd, 4_int64, err)
   end subroutine mix_dispatch

   !> A connection under test on `conn`, its raw peer on `fd`, with the
   !> bootstrap export 0 taken.
   subroutine open_peer(conn, fd, srv)
      type(rpc_conn_t), intent(inout), target :: conn
      integer, intent(out) :: fd
      type(rpc_server_t), pointer, intent(in) :: srv
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(bootstrap_t) :: b
      character(len=:), allocatable :: t
      integer :: fa, e
      call bind_echo_srv_t(made)
      call px_socketpair(fa, fd, e)
      call rpc_conn_init(conn, fa, srv)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      b = message_bootstrap_init(msg, e)
      call bootstrap_question_id_set(b, 0_int64, e)
      call rpc_send_message(fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(conn, e)
      t = wtext(fd)
   end subroutine open_peer

   subroutine close_peer(conn, fd)
      type(rpc_conn_t), intent(inout), target :: conn
      integer, intent(in) :: fd
      call bind_echo_srv_t(made)
      call rpc_conn_close(conn)
      call px_close(fd)
   end subroutine close_peer

   !> Call `method` on export 0, or on pa(aq, [0]) when aq >= 0. The
   !> params point at cap 0 of the entries `ck` ('sh', 'sp', 'rh', or 'ra'
   !> for receiverAnswer(id, [0])) with ids `cid`.
   subroutine wcall(fd, q, method, aq, ck, cid, yourself, npp, opp)
      integer, intent(in) :: fd, method
      integer(int64), intent(in) :: q, aq
      character(len=2), intent(in) :: ck(:)
      integer(int64), intent(in) :: cid(:)
      logical, intent(in), optional :: yourself, npp, opp
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(call_t) :: c
      type(message_target_t) :: tgt
      type(promised_answer_t) :: pa
      type(payload_t) :: params
      type(capnp_ptr_t) :: ctab
      type(cap_descriptor_t) :: cd
      integer :: i, e
      call bind_echo_srv_t(made)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      c = message_call_init(msg, e)
      call call_question_id_set(c, q, e)
      call call_interface_id_set(c, ECHO_IFACE, e)
      call call_method_id_set(c, int(method, int32), e)
      if (present(yourself)) then
         if (yourself) call call_send_results_to_yourself_set(c, e)
      end if
      if (present(npp)) call call_no_promise_pipelining_set(c, npp, e)
      if (present(opp)) call call_only_promise_pipeline_set(c, opp, e)
      tgt = call_target_init(c, e)
      if (aq < 0_int64) then
         call message_target_imported_cap_set(tgt, 0_int64, e)
      else
         pa = message_target_promised_answer_init(tgt, e)
         call set_answer(pa, aq)
      end if
      params = call_params_init(c, e)
      if (size(ck) == 0) then
         call payload_content_set(params, capnp_new_struct(m, 1, 0, e), e)
      else
         call payload_content_set(params, rpc_make_cap_ptr(m, 0), e)
         ctab = payload_cap_table_init(params, int(size(ck), int64), e)
         do i = 1, size(ck)
            cd%p = capnp_list_get_struct(ctab, i - 1, e)
            select case (ck(i))
            case ('sh')
               call cap_descriptor_sender_hosted_set(cd, cid(i), e)
            case ('sp')
               call cap_descriptor_sender_promise_set(cd, cid(i), e)
            case ('rh')
               call cap_descriptor_receiver_hosted_set(cd, cid(i), e)
            case ('ra')
               pa = cap_descriptor_receiver_answer_init(cd, e)
               call set_answer(pa, cid(i))
            end select
         end do
      end if
      call rpc_send_message(fd, m, e)
      call capnp_message_free(m)
   end subroutine wcall

   !> promisedAnswer(aq, [0]).
   subroutine set_answer(pa, aq)
      type(promised_answer_t), intent(in) :: pa
      integer(int64), intent(in) :: aq
      type(promised_answer_op_t) :: op
      type(capnp_ptr_t) :: ops
      integer :: e
      call bind_echo_srv_t(made)
      call promised_answer_question_id_set(pa, aq, e)
      ops = promised_answer_transform_init(pa, 1_int64, e)
      op%p = capnp_list_get_struct(ops, 0, e)
      call promised_answer_op_get_pointer_field_set(op, 0_int32, e)
   end subroutine set_answer

   !> Return for question `q`: results, with cap 0 senderHosted `cap`
   !> (senderPromise when `promise`) when given, or resultsSentElsewhere.
   subroutine wret(fd, q, elsewhere, cap, promise, hosted)
      integer, intent(in) :: fd
      integer(int64), intent(in) :: q
      logical, intent(in) :: elsewhere
      integer(int64), intent(in), optional :: cap
      logical, intent(in), optional :: promise, hosted
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(return_t) :: r
      type(payload_t) :: pl
      type(capnp_ptr_t) :: s, ctab
      type(cap_descriptor_t) :: cd
      integer :: e
      call bind_echo_srv_t(made)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      r = message_return_init(msg, e)
      call return_answer_id_set(r, q, e)
      call return_release_param_caps_set(r, .false., e)
      if (elsewhere) then
         call return_results_sent_elsewhere_set(r, e)
      else
         pl = return_results_init(r, e)
         if (present(cap)) then
            s = capnp_new_struct(m, 0, 1, e)
            call capnp_setp(s, 0, rpc_make_cap_ptr(m, 0), e)
            call payload_content_set(pl, s, e)
            ctab = payload_cap_table_init(pl, 1_int64, e)
            cd%p = capnp_list_get_struct(ctab, 0, e)
            if (present(hosted)) then
               if (hosted) call cap_descriptor_receiver_hosted_set(cd, cap, e)
            else if (present(promise)) then
               if (promise) then
                  call cap_descriptor_sender_promise_set(cd, cap, e)
               else
                  call cap_descriptor_sender_hosted_set(cd, cap, e)
               end if
            else
               call cap_descriptor_sender_hosted_set(cd, cap, e)
            end if
         else
            call payload_content_set(pl, capnp_new_struct(m, 1, 0, e), e)
         end if
      end if
      call rpc_send_message(fd, m, e)
      call capnp_message_free(m)
   end subroutine wret

   subroutine wfin(fd, q, rrc)
      integer, intent(in) :: fd
      integer(int64), intent(in) :: q
      logical, intent(in) :: rrc
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(finish_t) :: f
      integer :: e
      call bind_echo_srv_t(made)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      f = message_finish_init(msg, e)
      call finish_question_id_set(f, q, e)
      call finish_release_result_caps_set(f, rrc, e)
      call rpc_send_message(fd, m, e)
      call capnp_message_free(m)
   end subroutine wfin

   subroutine wrel(fd, id, n)
      integer, intent(in) :: fd
      integer(int64), intent(in) :: id, n
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(release_t) :: rel
      integer :: e
      call bind_echo_srv_t(made)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      rel = message_release_init(msg, e)
      call release_id_set(rel, id, e)
      call release_reference_count_set(rel, n, e)
      call rpc_send_message(fd, m, e)
      call capnp_message_free(m)
   end subroutine wrel

   !> Resolve promise `pid` to senderHosted, senderPromise or
   !> receiverHosted `id` ('sh', 'sp', 'rh'), or to receiverAnswer(id,
   !> [0]) ('ra').
   subroutine wres(fd, pid, kind, id)
      integer, intent(in) :: fd
      integer(int64), intent(in) :: pid, id
      character(len=2), intent(in) :: kind
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(resolve_t) :: rv
      type(cap_descriptor_t) :: cd
      type(promised_answer_t) :: pa
      integer :: e
      call bind_echo_srv_t(made)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      rv = message_resolve_init(msg, e)
      call resolve_promise_id_set(rv, pid, e)
      cd = resolve_cap_init(rv, e)
      select case (kind)
      case ('sh')
         call cap_descriptor_sender_hosted_set(cd, id, e)
      case ('sp')
         call cap_descriptor_sender_promise_set(cd, id, e)
      case ('rh')
         call cap_descriptor_receiver_hosted_set(cd, id, e)
      case ('ra')
         pa = cap_descriptor_receiver_answer_init(cd, e)
         call set_answer(pa, id)
      end select
      call rpc_send_message(fd, m, e)
      call capnp_message_free(m)
   end subroutine wres

   !> Disembargo senderLoopback `id` on pa(aq, [0]).
   subroutine wdis(fd, aq, id)
      integer, intent(in) :: fd
      integer(int64), intent(in) :: aq, id
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(disembargo_t) :: d
      type(message_target_t) :: tgt
      type(promised_answer_t) :: pa
      integer :: e
      call bind_echo_srv_t(made)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      d = message_disembargo_init(msg, e)
      tgt = disembargo_target_init(d, e)
      pa = message_target_promised_answer_init(tgt, e)
      call set_answer(pa, aq)
      call disembargo_context_sender_loopback_set(d, id, e)
      call rpc_send_message(fd, m, e)
      call capnp_message_free(m)
   end subroutine wdis

   !> The next frame as text, '' after 200 ms with nothing:
   !> "CALL <q> I<id>|P<q> c|y [caps]", "RET <id> res [caps]|exc|can|else|
   !> take<q>", "FIN <q> T|F", "REL <id> <n>", "DIS I<id>|P<q> sl|rl
   !> <id>", "RES <id> cap|exc", "ABORT", or "TAG <n>". A Call that
   !> hints onlyPromisePipeline ends in " opp". A cap is sh<id>, sp<id>,
   !> rh<id>, ra<q> or no. `q` gets the question id of a Call.
   function wtext(fd, q) result(txt)
      integer, intent(in) :: fd
      integer(int64), intent(out), optional :: q
      character(len=:), allocatable :: txt
      type(capnp_message_t), target :: reply
      type(message_t) :: msg
      type(call_t) :: c
      type(return_t) :: r
      type(finish_t) :: f
      type(release_t) :: rel
      type(disembargo_t) :: d
      type(resolve_t) :: rv
      type(message_target_t) :: tgt
      character(len=64) :: buf
      logical :: ready
      integer :: e
      call bind_echo_srv_t(made)
      txt = ''
      if (present(q)) q = -1_int64
      call px_poll_in(fd, 200, ready, e)
      if (e /= CAPNP_OK .or. .not. ready) return
      call rpc_recv_message(fd, reply, e)
      if (e /= CAPNP_OK) return
      msg = message_read_root(reply, e)
      if (e /= CAPNP_OK) then
         call capnp_message_free(reply)
         return
      end if
      select case (message_which(msg))
      case (MESSAGE_CALL_TAG)
         c = message_call_get(msg, e)
         if (present(q)) q = call_question_id_get(c)
         tgt = call_target_get(c, e)
         write (buf, '(a,i0,a)') 'CALL ', call_question_id_get(c), ' '
         txt = trim(buf) // ' ' // target_text(tgt)
         if (call_send_results_to_which(c) == CALL_SEND_RESULTS_TO_YOURSELF_TAG) then
            txt = txt // ' y '
         else
            txt = txt // ' c '
         end if
         txt = txt // caps_text(call_params_get(c, e))
         if (call_only_promise_pipeline_get(c)) txt = txt // ' opp'
      case (MESSAGE_RETURN_TAG)
         r = message_return_get(msg, e)
         write (buf, '(a,i0)') 'RET ', return_answer_id_get(r)
         txt = trim(buf)
         select case (return_which(r))
         case (RETURN_RESULTS_TAG)
            txt = txt // ' res ' // caps_text(return_results_get(r, e))
         case (RETURN_EXCEPTION_TAG)
            txt = txt // ' exc'
         case (RETURN_CANCELED_TAG)
            txt = txt // ' can'
         case (RETURN_RESULTS_SENT_ELSEWHERE_TAG)
            txt = txt // ' else'
         case (RETURN_TAKE_FROM_OTHER_QUESTION_TAG)
            write (buf, '(a,i0)') ' take', return_take_from_other_question_get(r)
            txt = txt // trim(buf)
         end select
      case (MESSAGE_FINISH_TAG)
         f = message_finish_get(msg, e)
         write (buf, '(a,i0,a,l1)') 'FIN ', finish_question_id_get(f), ' ', &
            finish_release_result_caps_get(f)
         txt = trim(buf)
      case (MESSAGE_RELEASE_TAG)
         rel = message_release_get(msg, e)
         write (buf, '(a,i0,a,i0)') 'REL ', release_id_get(rel), ' ', &
            release_reference_count_get(rel)
         txt = trim(buf)
      case (MESSAGE_DISEMBARGO_TAG)
         d = message_disembargo_get(msg, e)
         tgt = disembargo_target_get(d, e)
         txt = 'DIS ' // target_text(tgt)
         select case (disembargo_context_which(d))
         case (DISEMBARGO_CONTEXT_SENDER_LOOPBACK_TAG)
            write (buf, '(a,i0)') ' sl ', disembargo_context_sender_loopback_get(d)
         case (DISEMBARGO_CONTEXT_RECEIVER_LOOPBACK_TAG)
            write (buf, '(a,i0)') ' rl ', disembargo_context_receiver_loopback_get(d)
         case default
            buf = ' other'
         end select
         txt = txt // trim(buf)
      case (MESSAGE_RESOLVE_TAG)
         rv = message_resolve_get(msg, e)
         write (buf, '(a,i0)') 'RES ', resolve_promise_id_get(rv)
         if (resolve_which(rv) == RESOLVE_EXCEPTION_TAG) then
            txt = trim(buf) // ' exc'
         else
            txt = trim(buf) // ' cap'
         end if
      case (MESSAGE_ABORT_TAG)
         txt = 'ABORT'
      case default
         write (buf, '(a,i0)') 'TAG ', message_which(msg)
         txt = trim(buf)
      end select
      call capnp_message_free(reply)
   end function wtext

   function target_text(tgt) result(txt)
      type(message_target_t), intent(in) :: tgt
      character(len=:), allocatable :: txt
      type(promised_answer_t) :: pa
      character(len=32) :: buf
      integer :: e
      call bind_echo_srv_t(made)
      if (message_target_which(tgt) == MESSAGE_TARGET_IMPORTED_CAP_TAG) then
         write (buf, '(a,i0)') 'I', message_target_imported_cap_get(tgt)
      else
         pa = message_target_promised_answer_get(tgt, e)
         write (buf, '(a,i0)') 'P', promised_answer_question_id_get(pa)
      end if
      txt = trim(buf)
   end function target_text

   function caps_text(pl) result(txt)
      type(payload_t), intent(in) :: pl
      character(len=:), allocatable :: txt
      type(capnp_ptr_t) :: ctab
      type(cap_descriptor_t) :: cd
      type(promised_answer_t) :: pa
      character(len=32) :: buf
      integer :: i, e
      call bind_echo_srv_t(made)
      txt = '['
      ctab = payload_cap_table_get(pl, e)
      if (e == CAPNP_OK) then
         do i = 0, int(capnp_list_len(ctab)) - 1
            cd%p = capnp_list_get_struct(ctab, i, e)
            select case (cap_descriptor_which(cd))
            case (CAP_DESCRIPTOR_SENDER_HOSTED_TAG)
               write (buf, '(a,i0)') 'sh', cap_descriptor_sender_hosted_get(cd)
            case (CAP_DESCRIPTOR_SENDER_PROMISE_TAG)
               write (buf, '(a,i0)') 'sp', cap_descriptor_sender_promise_get(cd)
            case (CAP_DESCRIPTOR_RECEIVER_HOSTED_TAG)
               write (buf, '(a,i0)') 'rh', cap_descriptor_receiver_hosted_get(cd)
            case (CAP_DESCRIPTOR_RECEIVER_ANSWER_TAG)
               pa = cap_descriptor_receiver_answer_get(cd, e)
               write (buf, '(a,i0)') 'ra', promised_answer_question_id_get(pa)
            case default
               buf = 'no'
            end select
            if (i > 0) txt = txt // ' '
            txt = txt // trim(buf)
         end do
      end if
      txt = txt // ']'
   end function caps_text

   !> Every frame until the peer is quiet, joined by ' | '.
   function drain(fd) result(txt)
      integer, intent(in) :: fd
      character(len=:), allocatable :: txt, t
      integer :: n
      call bind_echo_srv_t(made)
      txt = ''
      do n = 1, 16
         t = wtext(fd)
         if (len(t) == 0) exit
         if (len(txt) > 0) txt = txt // ' | '
         txt = txt // t
      end do
   end function drain

   !> Pump `conn` for each frame the peer sent, then read its replies.
   function step(conn, fd, n) result(txt)
      type(rpc_conn_t), intent(inout), target :: conn
      integer, intent(in) :: fd, n
      character(len=:), allocatable :: txt
      integer :: i, e
      call bind_echo_srv_t(made)
      do i = 1, n
         if (.not. rpc_conn_alive(conn)) exit
         call rpc_pump_once(conn, e)
      end do
      txt = drain(fd)
   end function step

   !> A param promise resolves to the hosted cap another call holds. C++
   !> counts both under one import, Released with both refs at the end.
   subroutine t_merge_hosted(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      character(len=:), allocatable :: a, b, c, d
      integer :: fd
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      srv => mix%rpc
      call open_peer(conn, fd, srv)
      call wcall(fd, 1_int64, 1, -1_int64, ['sh'], [6_int64])
      call wcall(fd, 2_int64, 1, -1_int64, ['sp'], [7_int64])
      a = step(conn, fd, 2)
      call wres(fd, 7_int64, 'sh', 6_int64)
      b = step(conn, fd, 1)
      call wfin(fd, 1_int64, .true.)
      c = step(conn, fd, 1)
      call wfin(fd, 2_int64, .true.)
      d = step(conn, fd, 1)
      call check(error, b == 'REL 7 1' .and. c == '' .and. d == 'REL 6 2', &
                 'merge hosted: got '//b//' / '//c//' / '//d)
      call close_peer(conn, fd)
   end subroutine t_merge_hosted

   !> A param promise resolves to another param promise, which then
   !> resolves to a hosted cap. The second Release counts both refs.
   subroutine t_merge_promise(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      character(len=:), allocatable :: a, b, c, d, f
      integer :: fd
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      srv => mix%rpc
      call open_peer(conn, fd, srv)
      call wcall(fd, 1_int64, 1, -1_int64, ['sp'], [6_int64])
      call wcall(fd, 2_int64, 1, -1_int64, ['sp'], [7_int64])
      a = step(conn, fd, 2)
      call wres(fd, 7_int64, 'sp', 6_int64)
      b = step(conn, fd, 1)
      call wres(fd, 6_int64, 'sh', 8_int64)
      c = step(conn, fd, 1)
      call wfin(fd, 1_int64, .true.)
      d = step(conn, fd, 1)
      call wfin(fd, 2_int64, .true.)
      f = step(conn, fd, 1)
      call check(error, b == 'REL 7 1' .and. c == 'REL 6 2' .and. d == '' .and. &
                 f == 'REL 8 1', 'merge promise: got '//b//' / '//c//' / '//d//' / '//f)
      call close_peer(conn, fd)
   end subroutine t_merge_promise

   !> A forwarded receiverAnswer param names a result cap the peer has
   !> released. The answer still pins it, and C++ exports it again.
   subroutine t_fwd_ra_released(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      character(len=:), allocatable :: a, b
      integer :: fd
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      mix%inner => made%rpc
      srv => mix%rpc
      call open_peer(conn, fd, srv)
      call wcall(fd, 1_int64, 2, -1_int64, NOCAPS, NOIDS)
      call wcall(fd, 2_int64, 5, -1_int64, NOCAPS, NOIDS)
      a = step(conn, fd, 2)
      call wrel(fd, 1_int64, 1_int64)
      a = step(conn, fd, 1)
      call wcall(fd, 5_int64, 0, 2_int64, ['ra'], [1_int64])
      b = step(conn, fd, 1)
      call check(error, index(b, ' I4 y [sh') > 0, 'released param: got '//b)
      call close_peer(conn, fd)
   end subroutine t_fwd_ra_released

   !> A call on the pipeline of an answer whose result cap the peer has
   !> released makes a new export while it runs. C++ has freed the id,
   !> so the new export takes it, and the Finish that releases result
   !> caps drops a ref of that new export.
   subroutine t_reuse_in_dispatch(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix, mid
      type(rpc_server_t), pointer :: srv
      character(len=:), allocatable :: a, b, c
      integer :: fd
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      call bind_mix_srv_t(mid)
      mid%inner => made%rpc
      mix%inner => mid%rpc
      srv => mix%rpc
      call open_peer(conn, fd, srv)
      call wcall(fd, 1_int64, 2, -1_int64, NOCAPS, NOIDS)
      a = step(conn, fd, 1)
      call wrel(fd, 1_int64, 1_int64)
      a = step(conn, fd, 1)
      call wcall(fd, 2_int64, 2, 1_int64, NOCAPS, NOIDS)
      b = step(conn, fd, 1)
      call wfin(fd, 1_int64, .true.)
      c = step(conn, fd, 1)
      call check(error, b == 'RET 2 res [sh1]' .and. c == '' .and. rpc_conn_alive(conn), &
                 'reuse in dispatch: got '//b//' / '//c)
      call close_peer(conn, fd)
   end subroutine t_reuse_in_dispatch

   !> C++ ignores onlyPromisePipeline on a yourself call, so the call it
   !> sends on does not hint it.
   subroutine t_yourself_opp(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      character(len=:), allocatable :: a, b
      integer(int64) :: k
      integer :: fd, e
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      srv => mix%rpc
      call open_peer(conn, fd, srv)
      call wcall(fd, 1_int64, 5, -1_int64, NOCAPS, NOIDS)
      a = step(conn, fd, 1)
      call wcall(fd, 3_int64, 0, 1_int64, NOCAPS, NOIDS, yourself=.true., opp=.true.)
      call rpc_pump_once(conn, e)
      b = wtext(fd, k)
      call check(error, index(b, ' I4 c []') > 0 .and. index(b, 'opp') == 0, &
                 'yourself opp: got '//b)
      call close_peer(conn, fd)
   end subroutine t_yourself_opp

   !> A noPromisePipelining call goes on as a plain call, and its Return
   !> names a promise that then resolves to our own export. C++ keeps the
   !> promise import the Return named (resolutionsAtReturnTime) until our
   !> answer's Finish, so no Release goes at the Resolve.
   subroutine t_npp_keeps_promise(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      character(len=:), allocatable :: a, b, c, d
      integer(int64) :: k
      integer :: fd, e
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      mix%inner => made%rpc
      srv => mix%rpc
      call open_peer(conn, fd, srv)
      call wcall(fd, 1_int64, 5, -1_int64, NOCAPS, NOIDS)
      call wcall(fd, 2_int64, 2, -1_int64, NOCAPS, NOIDS)
      a = step(conn, fd, 2)
      call wcall(fd, 3_int64, 0, 1_int64, NOCAPS, NOIDS, npp=.true.)
      call rpc_pump_once(conn, e)
      a = wtext(fd, k)
      call wret(fd, k, .false., 9_int64, promise=.true.)
      b = step(conn, fd, 1)
      call wres(fd, 9_int64, 'rh', 1_int64)
      c = step(conn, fd, 1)
      call wfin(fd, 3_int64, .true.)
      d = step(conn, fd, 1)
      call check(error, k >= 0_int64 .and. b == 'FIN '//itoa(k)//' F | RET 3 res [rh9]' .and. &
                 index(c, 'REL') == 0 .and. d == 'REL 9 1', 'npp keeps promise: got '//b//' / '//c//' / '//d)
      call close_peer(conn, fd)
   end subroutine t_npp_keeps_promise

   !> Finish on a call that went on as a plain call cancels it at once:
   !> the question is finished, and the caller gets a canceled Return, or
   !> resultsSentElsewhere first for a yourself call.
   subroutine fin_plain_case(error, npp, label)
      type(error_type), allocatable, intent(out) :: error
      logical, intent(in) :: npp
      character(len=*), intent(in) :: label
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      character(len=:), allocatable :: a, b, c, want
      integer(int64) :: k
      integer :: fd, e
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      srv => mix%rpc
      call open_peer(conn, fd, srv)
      call wcall(fd, 1_int64, 5, -1_int64, NOCAPS, NOIDS)
      a = step(conn, fd, 1)
      call wcall(fd, 3_int64, 0, 1_int64, NOCAPS, NOIDS, yourself=.not. npp, npp=npp)
      call rpc_pump_once(conn, e)
      a = wtext(fd, k)
      call wfin(fd, 3_int64, .true.)
      b = step(conn, fd, 1)
      call wret(fd, k, .false.)
      c = step(conn, fd, 1)
      if (npp) then
         want = 'FIN '//itoa(k)//' T | RET 3 can'
      else
         want = 'RET 3 else | FIN '//itoa(k)//' T'
      end if
      call check(error, k >= 0_int64 .and. b == want .and. c == '', &
                 label//': got '//b//' / '//c)
      call close_peer(conn, fd)
   end subroutine fin_plain_case

   subroutine t_fin_plain_npp(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(made)
      call fin_plain_case(error, .true., 'finish plain npp')
   end subroutine t_fin_plain_npp

   subroutine t_fin_plain_yourself(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(made)
      call fin_plain_case(error, .false., 'finish plain yourself')
   end subroutine t_fin_plain_yourself

   !> A forwarded receiverAnswer param names an answer whose call went on
   !> as a plain call and is still pending. C++ exports a hosted cap that
   !> keeps the import the plain call returns until it is released.
   subroutine t_fwd_ra_plain(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      character(len=:), allocatable :: a, b, c, d, f
      integer(int64) :: k1, k2
      integer :: fd, e
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      srv => mix%rpc
      call open_peer(conn, fd, srv)
      call wcall(fd, 1_int64, 5, -1_int64, NOCAPS, NOIDS)
      a = step(conn, fd, 1)
      call wcall(fd, 3_int64, 2, 1_int64, NOCAPS, NOIDS, yourself=.true.)
      call rpc_pump_once(conn, e)
      a = wtext(fd, k1)
      call wcall(fd, 5_int64, 0, 1_int64, ['ra'], [3_int64])
      call rpc_pump_once(conn, e)
      b = wtext(fd, k2)
      a = drain(fd)
      call wret(fd, k2, .true.)
      call wret(fd, k1, .false., 9_int64)
      c = step(conn, fd, 2)
      call wfin(fd, 5_int64, .true.)
      call wfin(fd, 3_int64, .true.)
      d = step(conn, fd, 2)
      call wrel(fd, 1_int64, 1_int64)
      f = step(conn, fd, 1)
      call check(error, index(b, ' I4 y [sh1]') > 0 .and. c == '' .and. &
                 d == 'FIN '//itoa(k2)//' F | RET 3 else | FIN '//itoa(k1)//' F' .and. &
                 f == 'REL 9 1', 'plain pending: got '//b//' / '//c//' / '//d//' / '//f)
      call close_peer(conn, fd)
   end subroutine t_fwd_ra_plain

   !> The Return of a plain forward names receiverHosted 1, an export the
   !> peer has released. C++ gives the proxy of that question a broken cap
   !> (rpc.c++ 1605-1614), so a call on the proxy fails.
   subroutine t_proxy_rh_released(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      type(capnp_message_t), target :: rm
      type(message_t) :: msg
      type(return_t) :: ret
      type(exception_t) :: ex
      character(len=:), allocatable :: a, b, c, d
      integer(int64) :: k1, k2
      integer :: fd, e
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      mix%inner => made%rpc
      srv => mix%rpc
      call open_peer(conn, fd, srv)
      call wcall(fd, 1_int64, 5, -1_int64, NOCAPS, NOIDS)
      a = step(conn, fd, 1)
      call wcall(fd, 2_int64, 2, -1_int64, NOCAPS, NOIDS)
      a = a // ' | ' // step(conn, fd, 1)
      call wcall(fd, 3_int64, 2, 1_int64, NOCAPS, NOIDS, yourself=.true.)
      call rpc_pump_once(conn, e)
      b = wtext(fd, k1)
      call wcall(fd, 5_int64, 0, 1_int64, ['ra'], [3_int64])
      call rpc_pump_once(conn, e)
      b = b // ' | ' // wtext(fd, k2)
      call wrel(fd, 1_int64, 1_int64)
      call wret(fd, k1, .false., 1_int64, hosted=.true.)
      c = step(conn, fd, 2)
      call kp_call(fd, 7_int64, 2_int64, 0, 0_int64)
      call rpc_pump_once(conn, e)
      d = 'no Return'
      call rpc_recv_message(fd, rm, e)
      if (e == CAPNP_OK) then
         msg = message_read_root(rm, e)
         ret = message_return_get(msg, e)
         d = 'RET '//itoa(return_answer_id_get(ret))//' res'
         if (return_which(ret) == RETURN_EXCEPTION_TAG) then
            ex = return_exception_get(ret, e)
            call exception_reason_get(ex, d, e)
            d = 'RET '//itoa(return_answer_id_get(ret))//' exc '//d
         end if
         call capnp_message_free(rm)
      end if
      call check(error, a == 'RET 1 res [rh4] | RET 2 res [sh1]' .and. index(b, ' I4 y [sh2]') > 0 .and. &
                 index(d, "RET 7 exc invalid 'receiverHosted' export ID") == 1, &
                 'proxy rh released: '//a//' / '//b//' / '//c//' / '//d)
      call close_peer(conn, fd)
   end subroutine t_proxy_rh_released

   !> A senderLoopback Disembargo on proxy export 1 waits for plain forward
   !> k1, and the peer releases the proxy before k1 returns. C++ holds the
   !> target in the Disembargo task (rpc.c++ 3452-3510), so it still echoes
   !> receiverLoopback on import 9 once k1 returns.
   subroutine t_dis_proxy_released(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(disembargo_t) :: d
      type(message_target_t) :: tgt
      character(len=:), allocatable :: a, b, c, w
      integer(int64) :: k1, k2
      integer :: fd, e
      logical :: handled
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      srv => mix%rpc
      call open_peer(conn, fd, srv)
      call wcall(fd, 1_int64, 5, -1_int64, NOCAPS, NOIDS)
      a = step(conn, fd, 1)
      call wcall(fd, 3_int64, 0, 1_int64, NOCAPS, NOIDS, yourself=.true.)
      call rpc_pump_once(conn, e)
      b = wtext(fd, k1)
      call wcall(fd, 5_int64, 0, 1_int64, ['ra'], [3_int64])
      call rpc_pump_once(conn, e)
      b = b // ' | ' // wtext(fd, k2)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      d = message_disembargo_init(msg, e)
      tgt = disembargo_target_init(d, e)
      call message_target_imported_cap_set(tgt, 1_int64, e)
      call disembargo_context_sender_loopback_set(d, 556_int64, e)
      call rpc_send_message(fd, m, e)
      call capnp_message_free(m)
      w = step(conn, fd, 1)
      call wrel(fd, 1_int64, 1_int64)
      w = w // step(conn, fd, 1)
      call wret(fd, k1, .false., 9_int64)
      c = step(conn, fd, 1)
      call rpc_pump_poll(conn, 0, handled, e)
      c = c // ' | ' // drain(fd)
      call check(error, index(b, ' I4 y [sh1]') > 0 .and. index(w, 'DIS') == 0 .and. &
                 index(c, 'DIS I9 rl 556') > 0, &
                 'disembargo released proxy: got '//b//' / '//w//' / '//c)
      call close_peer(conn, fd)
   end subroutine t_dis_proxy_released

   !> A Finish on a plain forward whose answer a forwarded receiverAnswer
   !> param still uses. The proxy keeps the question and its result cap.
   subroutine t_proxy_early_finish(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      character(len=:), allocatable :: a, b, c, d, f, g
      integer(int64) :: k1, k2
      integer :: fd, e
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      srv => mix%rpc
      call open_peer(conn, fd, srv)
      call wcall(fd, 1_int64, 5, -1_int64, NOCAPS, NOIDS)
      a = step(conn, fd, 1)
      call wcall(fd, 3_int64, 2, 1_int64, NOCAPS, NOIDS, yourself=.true.)
      call rpc_pump_once(conn, e)
      a = wtext(fd, k1)
      call wcall(fd, 5_int64, 0, 1_int64, ['ra'], [3_int64])
      call rpc_pump_once(conn, e)
      b = wtext(fd, k2)
      a = drain(fd)
      call wret(fd, k2, .true.)
      a = step(conn, fd, 1)
      call wfin(fd, 3_int64, .true.)
      c = step(conn, fd, 1)
      call wret(fd, k1, .false., 9_int64)
      d = step(conn, fd, 1)
      call wfin(fd, 5_int64, .true.)
      f = step(conn, fd, 1)
      call wrel(fd, 1_int64, 1_int64)
      g = step(conn, fd, 1)
      call check(error, index(b, ' I4 y [sh1]') > 0 .and. c == 'RET 3 else' .and. &
                 d == 'FIN '//itoa(k1)//' F' .and. f == 'FIN '//itoa(k2)//' F' .and. &
                 g == 'REL 9 1', 'proxy early finish: got '//b//' / '//c//' / '//d// &
                 ' / '//f//' / '//g)
      call close_peer(conn, fd)
   end subroutine t_proxy_early_finish

   !> A plain forward still running, with a Disembargo on its answer, and
   !> the first `kind` of three endings: a null result (1), a cap (2), or
   !> a Finish before the cap (3). C++ waits for the answer, then echoes
   !> on the cap or aborts on the null one.
   subroutine dis_plain_case(error, kind, label)
      type(error_type), allocatable, intent(out) :: error
      integer, intent(in) :: kind
      character(len=*), intent(in) :: label
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      character(len=:), allocatable :: a, b, c, d
      integer(int64) :: k
      integer :: fd, e
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      srv => mix%rpc
      call open_peer(conn, fd, srv)
      call wcall(fd, 1_int64, 5, -1_int64, NOCAPS, NOIDS)
      a = step(conn, fd, 1)
      call wcall(fd, 3_int64, 0, 1_int64, NOCAPS, NOIDS, yourself=.true.)
      call rpc_pump_once(conn, e)
      a = wtext(fd, k)
      call wdis(fd, 3_int64, 556_int64)
      b = step(conn, fd, 1)
      d = ''
      select case (kind)
      case (1)
         call wret(fd, k, .false.)
         c = step(conn, fd, 1)
         call check(error, k >= 0_int64 .and. b == '' .and. c == 'ABORT', &
                    label//': got '//b//' / '//c)
      case (2)
         call wret(fd, k, .false., 9_int64)
         c = step(conn, fd, 1)
         call wfin(fd, 3_int64, .true.)
         d = step(conn, fd, 1)
         call check(error, k >= 0_int64 .and. b == '' .and. c == 'DIS I9 rl 556' .and. &
                    d == 'RET 3 else | FIN '//itoa(k)//' F | REL 9 1', &
                    label//': got '//b//' / '//c//' / '//d)
      case default
         call wfin(fd, 3_int64, .true.)
         c = step(conn, fd, 1)
         call wret(fd, k, .false., 9_int64)
         d = step(conn, fd, 1)
         call check(error, k >= 0_int64 .and. b == '' .and. c == 'RET 3 else' .and. &
                    d == 'FIN '//itoa(k)//' F | DIS I9 rl 556 | REL 9 1', &
                    label//': got '//b//' / '//c//' / '//d)
      end select
      call close_peer(conn, fd)
   end subroutine dis_plain_case

   subroutine t_dis_plain(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(made)
      call dis_plain_case(error, 1, 'disembargo plain')
   end subroutine t_dis_plain

   subroutine t_dis_plain_cap(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(made)
      call dis_plain_case(error, 2, 'disembargo plain cap')
   end subroutine t_dis_plain_cap

   subroutine t_dis_plain_finish(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(made)
      call dis_plain_case(error, 3, 'disembargo plain finish')
   end subroutine t_dis_plain_finish

   !> A Disembargo waits on a plain forward that returns a promise cap.
   !> C++ echoes it once that promise resolves, after the Release.
   subroutine t_dis_plain_promise(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      character(len=:), allocatable :: a, b, c, d
      integer(int64) :: k
      integer :: fd, e
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      srv => mix%rpc
      call open_peer(conn, fd, srv)
      call wcall(fd, 1_int64, 5, -1_int64, NOCAPS, NOIDS)
      a = step(conn, fd, 1)
      call wcall(fd, 3_int64, 0, 1_int64, NOCAPS, NOIDS, yourself=.true.)
      call rpc_pump_once(conn, e)
      a = wtext(fd, k)
      call wdis(fd, 3_int64, 556_int64)
      a = step(conn, fd, 1)
      call wret(fd, k, .false., 9_int64, promise=.true.)
      b = step(conn, fd, 1)
      call wres(fd, 9_int64, 'sh', 10_int64)
      c = step(conn, fd, 1)
      call wfin(fd, 3_int64, .true.)
      d = step(conn, fd, 1)
      call check(error, k >= 0_int64 .and. a == '' .and. b == '' .and. &
                 c == 'REL 9 1 | DIS I10 rl 556' .and. &
                 d == 'RET 3 else | FIN '//itoa(k)//' F | REL 10 1', &
                 'disembargo plain promise: got '//a//' / '//b//' / '//c//' / '//d)
      call close_peer(conn, fd)
   end subroutine t_dis_plain_promise

   !> A forwarded receiverAnswer param names an answer still running in
   !> this vat. C++ takes the cap from its queued pipeline, writes it as
   !> senderPromise, and resolves it when the call returns.
   subroutine t_fwd_ra_running(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      type(rpc_call_ctx_t), pointer :: ctx
      type(capnp_ptr_t) :: s
      character(len=:), allocatable :: a, b, c
      integer(int64) :: k
      integer :: fd, e, idx
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      mix%inner => made%rpc
      srv => mix%rpc
      call open_peer(conn, fd, srv)
      call wcall(fd, 1_int64, 5, -1_int64, NOCAPS, NOIDS)
      call wcall(fd, 2_int64, 7, -1_int64, NOCAPS, NOIDS)
      a = step(conn, fd, 2)
      call wcall(fd, 5_int64, 0, 1_int64, ['ra'], [2_int64])
      call rpc_pump_once(conn, e)
      b = wtext(fd, k)
      a = drain(fd)
      ctx => rpc_deferred_ctx(conn, 2_int64)
      if (.not. associated(ctx)) then
         call check(error, .false., 'running answer: call 2 is not deferred')
         call close_peer(conn, fd)
         return
      end if
      idx = rpc_ctx_export_cap(ctx, made%rpc, e)
      s = capnp_new_struct(ctx%rmsg, 0, 1, e)
      call capnp_setp(s, 0, rpc_make_cap_ptr(ctx%rmsg, idx), e)
      call payload_content_set(ctx%results, s, e)
      call rpc_deferred_return(conn, 2_int64, e)
      c = drain(fd)
      call check(error, index(b, ' I4 y [sp') > 0 .and. index(c, 'RET 2 res [sh') == 1 .and. &
                 index(c, ' | RES ') > 0 .and. index(c, ' cap') > 0, &
                 'running answer: got '//b//' / '//c)
      call close_peer(conn, fd)
   end subroutine t_fwd_ra_running

   !> A senderLoopback Disembargo names the proxy written for an answer
   !> still running. C++ waits for the answer to return, and fails once no
   !> message is left to read, since the answer is a cap of this vat.
   subroutine t_dis_ra_running(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      type(rpc_call_ctx_t), pointer :: ctx
      type(capnp_ptr_t) :: s
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(disembargo_t) :: d
      type(message_target_t) :: tgt
      character(len=:), allocatable :: a, b, c, w
      integer(int64) :: k, pid
      integer :: fd, e, idx, j
      logical :: handled
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      mix%inner => made%rpc
      srv => mix%rpc
      call open_peer(conn, fd, srv)
      call wcall(fd, 1_int64, 5, -1_int64, NOCAPS, NOIDS)
      call wcall(fd, 2_int64, 7, -1_int64, NOCAPS, NOIDS)
      a = step(conn, fd, 2)
      call wcall(fd, 5_int64, 0, 1_int64, ['ra'], [2_int64])
      call rpc_pump_once(conn, e)
      b = wtext(fd, k)
      a = drain(fd)
      pid = -1_int64
      j = index(b, ' I4 y [sp')
      if (j > 0) then
         pid = 0_int64
         j = j + 9
         do while (j <= len(b))
            if (b(j:j) < '0' .or. b(j:j) > '9') exit
            pid = 10_int64*pid + int(ichar(b(j:j)) - ichar('0'), int64)
            j = j + 1
         end do
      end if
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      d = message_disembargo_init(msg, e)
      tgt = disembargo_target_init(d, e)
      call message_target_imported_cap_set(tgt, pid, e)
      call disembargo_context_sender_loopback_set(d, 9_int64, e)
      call rpc_send_message(fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(conn, e)
      w = drain(fd)
      ctx => rpc_deferred_ctx(conn, 2_int64)
      if (.not. associated(ctx)) then
         call check(error, .false., 'disembargo running answer: call 2 is not deferred, got '//w)
         call close_peer(conn, fd)
         return
      end if
      idx = rpc_ctx_export_cap(ctx, made%rpc, e)
      s = capnp_new_struct(ctx%rmsg, 0, 1, e)
      call capnp_setp(s, 0, rpc_make_cap_ptr(ctx%rmsg, idx), e)
      call payload_content_set(ctx%results, s, e)
      call rpc_deferred_return(conn, 2_int64, e)
      c = drain(fd)
      call rpc_pump_poll(conn, 0, handled, e)
      a = drain(fd)
      call check(error, pid >= 0_int64 .and. w == '' .and. index(c, 'RET 2 res [sh') == 1 .and. &
                 index(c, ' | RES ') > 0 .and. a == 'ABORT' .and. allocated(conn%abort_reason), &
                 'disembargo running answer: got '//b//' / '//w//' / '//c//' / '//a)
      if (allocated(error)) then
         call close_peer(conn, fd)
         return
      end if
      call check(error, index(conn%abort_reason, 'does not point back') > 0, &
                 'disembargo running answer: reason '//conn%abort_reason)
      call close_peer(conn, fd)
   end subroutine t_dis_ra_running

   !> A running-answer proxy resolves to our own question's pipeline
   !> (bootstrap q0). A senderLoopback Disembargo on the proxy waits
   !> until the peer answers q0, then echoes receiverLoopback on the
   !> returned import.
   subroutine t_dis_ra_running_q(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      type(rpc_call_ctx_t), pointer :: ctx
      type(rpc_cap_t) :: bcap
      type(capnp_ptr_t) :: s, ctab
      type(cap_descriptor_t) :: cd
      type(promised_answer_t) :: pa
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(disembargo_t) :: d
      type(message_target_t) :: tgt
      type(return_t) :: r
      type(payload_t) :: pl
      character(len=:), allocatable :: a, b, c, w, d1, d2
      integer(int64) :: k, pid
      integer :: fd, e, j
      logical :: handled
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      mix%inner => made%rpc
      srv => mix%rpc
      call open_peer(conn, fd, srv)
      call rpc_bootstrap_send(conn, bcap, e)
      a = drain(fd)
      call wcall(fd, 1_int64, 5, -1_int64, NOCAPS, NOIDS)
      call wcall(fd, 2_int64, 7, -1_int64, NOCAPS, NOIDS)
      a = step(conn, fd, 2)
      call wcall(fd, 5_int64, 0, 1_int64, ['ra'], [2_int64])
      call rpc_pump_once(conn, e)
      b = wtext(fd, k)
      a = drain(fd)
      pid = -1_int64
      j = index(b, ' I4 y [sp')
      if (j > 0) then
         pid = 0_int64
         j = j + 9
         do while (j <= len(b))
            if (b(j:j) < '0' .or. b(j:j) > '9') exit
            pid = 10_int64*pid + int(ichar(b(j:j)) - ichar('0'), int64)
            j = j + 1
         end do
      end if
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      d = message_disembargo_init(msg, e)
      tgt = disembargo_target_init(d, e)
      call message_target_imported_cap_set(tgt, pid, e)
      call disembargo_context_sender_loopback_set(d, 9_int64, e)
      call rpc_send_message(fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(conn, e)
      w = drain(fd)
      ctx => rpc_deferred_ctx(conn, 2_int64)
      if (.not. associated(ctx)) then
         call check(error, .false., 'disembargo running q: call 2 is not deferred, got '//w)
         call close_peer(conn, fd)
         return
      end if
      s = capnp_new_struct(ctx%rmsg, 0, 1, e)
      call capnp_setp(s, 0, rpc_make_cap_ptr(ctx%rmsg, 0), e)
      call payload_content_set(ctx%results, s, e)
      ctab = payload_cap_table_init(ctx%results, 1_int64, e)
      cd%p = capnp_list_get_struct(ctab, 0, e)
      pa = cap_descriptor_receiver_answer_init(cd, e)
      call promised_answer_question_id_set(pa, 0_int64, e)
      call rpc_deferred_return(conn, 2_int64, e)
      c = drain(fd)
      call rpc_pump_poll(conn, 0, handled, e)
      d1 = drain(fd)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      r = message_return_init(msg, e)
      call return_answer_id_set(r, 0_int64, e)
      call return_release_param_caps_set(r, .true., e)
      pl = return_results_init(r, e)
      call payload_content_set(pl, rpc_make_cap_ptr(m, 0), e)
      ctab = payload_cap_table_init(pl, 1_int64, e)
      cd%p = capnp_list_get_struct(ctab, 0, e)
      call cap_descriptor_sender_hosted_set(cd, 7_int64, e)
      call rpc_send_message(fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(conn, e)
      call rpc_pump_poll(conn, 0, handled, e)
      d2 = drain(fd)
      call check(error, pid >= 0_int64 .and. w == '' .and. &
                 index(c, 'RET 2 res [ra0]') == 1 .and. index(c, ' | RES ') > 0 .and. &
                 d1 == '' .and. d2 == 'DIS I7 rl 9', &
                 'disembargo running q: got '//b//' / '//w//' / '//c//' / '//d1//' / '//d2// &
                 " (expected 'DIS I7 rl 9')")
      call close_peer(conn, fd)
   end subroutine t_dis_ra_running_q

   !> A Call whose target is promisedAnswer of its own question id fails
   !> with C++'s closed-pipeline exception instead of waiting on itself.
   subroutine t_call_pa_self(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      type(capnp_message_t), target :: m, reply
      type(message_t) :: msg
      type(call_t) :: c
      type(message_target_t) :: tgt
      type(promised_answer_t) :: pa
      type(return_t) :: r
      type(exception_t) :: ex
      character(len=:), allocatable :: reason
      logical :: ready
      integer :: fd, e
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      mix%inner => made%rpc
      srv => mix%rpc
      call open_peer(conn, fd, srv)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      c = message_call_init(msg, e)
      call call_question_id_set(c, 1_int64, e)
      call call_interface_id_set(c, ECHO_IFACE, e)
      call call_method_id_set(c, 0_int32, e)
      tgt = call_target_init(c, e)
      pa = message_target_promised_answer_init(tgt, e)
      call promised_answer_question_id_set(pa, 1_int64, e)
      call rpc_send_message(fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(conn, e)
      call px_poll_in(fd, 200, ready, e)
      if (.not. ready) then
         call check(error, .false., 'call-pa-self: no Return received')
         call close_peer(conn, fd)
         return
      end if
      call rpc_recv_message(fd, reply, e)
      msg = message_read_root(reply, e)
      r = message_return_get(msg, e)
      call check(error, return_which(r) == RETURN_EXCEPTION_TAG, 'call-pa-self: expected exception')
      if (.not. allocated(error)) then
         ex = return_exception_get(r, e)
         call exception_reason_get(ex, reason, e)
         call check(error, exception_type_get(ex) == EXCEPTION_TYPE_FAILED_E .and. &
                    reason == 'Pipeline call on a request that returned no ' // &
                    'capabilities or was already closed.' .and. rpc_conn_alive(conn), &
                    'call-pa-self: got '//reason)
      end if
      call capnp_message_free(reply)
      call close_peer(conn, fd)
   end subroutine t_call_pa_self

   !> On a peer Abort, reply with Abort carrying "remote exception: "
   !> and the peer's exception type, matching C++ disconnect().
   !> A type outside 0..3 is sent back as failed, as C++ 1.6.1 does for
   !> 4, 9 and 65535.
   subroutine t_peer_abort_reply(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      type(capnp_message_t), target :: m, reply
      type(message_t) :: msg
      type(exception_t) :: ex
      character(len=:), allocatable :: reason
      logical :: ready
      integer :: fd, e, k
      integer, parameter :: ncase = 8
      integer, parameter :: types(ncase) = [EXCEPTION_TYPE_FAILED_E, EXCEPTION_TYPE_UNIMPLEMENTED_E, &
                                            EXCEPTION_TYPE_OVERLOADED_E, EXCEPTION_TYPE_DISCONNECTED_E, &
                                            EXCEPTION_TYPE_UNIMPLEMENTED_E, 4, 9, 65535]
      integer, parameter :: wtypes(ncase) = [EXCEPTION_TYPE_FAILED_E, EXCEPTION_TYPE_UNIMPLEMENTED_E, &
                                             EXCEPTION_TYPE_OVERLOADED_E, EXCEPTION_TYPE_DISCONNECTED_E, &
                                             EXCEPTION_TYPE_UNIMPLEMENTED_E, EXCEPTION_TYPE_FAILED_E, &
                                             EXCEPTION_TYPE_FAILED_E, EXCEPTION_TYPE_FAILED_E]
      character(len=25), parameter :: sent(ncase) = [character(len=25) :: 'bye', &
                                                     'remote exception: already', 'probe', 'probe', &
                                                     'probe', 'probe', 'probe', 'probe']
      character(len=25), parameter :: want(ncase) = [character(len=25) :: 'remote exception: bye', &
                                                     'remote exception: already', &
                                                     'remote exception: probe', 'remote exception: probe', &
                                                     'remote exception: probe', 'remote exception: probe', &
                                                     'remote exception: probe', 'remote exception: probe']
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      mix%inner => made%rpc
      srv => mix%rpc
      do k = 1, ncase
         call open_peer(conn, fd, srv)
         call capnp_message_init_builder(m, e)
         msg = message_new_root(m, e)
         ex = message_abort_init(msg, e)
         call exception_type_set(ex, types(k), e)
         call exception_reason_set(ex, trim(sent(k)), e)
         call rpc_send_message(fd, m, e)
         call capnp_message_free(m)
         call rpc_pump_once(conn, e)
         call px_poll_in(fd, 200, ready, e)
         if (.not. ready) then
            call check(error, .false., 'peer-abort: no Abort reply received')
            call close_peer(conn, fd)
            return
         end if
         call rpc_recv_message(fd, reply, e)
         msg = message_read_root(reply, e)
         call check(error, message_which(msg) == MESSAGE_ABORT_TAG, &
                    'peer-abort: expected Abort frame')
         if (.not. allocated(error)) then
            ex = message_abort_get(msg, e)
            call exception_reason_get(ex, reason, e)
            call check(error, exception_type_get(ex) == wtypes(k) .and. &
                       reason == trim(want(k)) .and. .not. rpc_conn_alive(conn), &
                       'peer-abort: got '//reason)
         end if
         call capnp_message_free(reply)
         call close_peer(conn, fd)
         if (allocated(error)) return
      end do
   end subroutine t_peer_abort_reply

   !> A senderLoopback Disembargo on a returned struct answer with empty
   !> transform aborts with C++'s non-capability schema mismatch text.
   subroutine t_dis_pa_noncap(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      type(capnp_message_t), target :: m, reply
      type(message_t) :: msg
      type(disembargo_t) :: d
      type(message_target_t) :: tgt
      type(promised_answer_t) :: pa
      type(exception_t) :: ex
      character(len=:), allocatable :: a, reason
      integer :: fd, e
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      mix%inner => made%rpc
      srv => mix%rpc
      call open_peer(conn, fd, srv)
      call wcall(fd, 1_int64, 2, -1_int64, NOCAPS, NOIDS)
      a = step(conn, fd, 1)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      d = message_disembargo_init(msg, e)
      tgt = disembargo_target_init(d, e)
      pa = message_target_promised_answer_init(tgt, e)
      call promised_answer_question_id_set(pa, 1_int64, e)
      call disembargo_context_sender_loopback_set(d, 9_int64, e)
      call rpc_send_message(fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(conn, e)
      call rpc_recv_message(fd, reply, e)
      msg = message_read_root(reply, e)
      call check(error, message_which(msg) == MESSAGE_ABORT_TAG, 'dis-pa-noncap: expected Abort')
      if (.not. allocated(error)) then
         ex = message_abort_get(msg, e)
         call exception_reason_get(ex, reason, e)
         call check(error, reason == 'Schema mismatch: Message contains non-capability ' // &
                    'pointer where capability pointer was expected.', &
                    'dis-pa-noncap: got '//reason)
      end if
      call capnp_message_free(reply)
      call close_peer(conn, fd)
   end subroutine t_dis_pa_noncap

   !> An unimplemented Disembargo context appends C++'s formatted
   !> disembargo value to the Abort reason.
   subroutine t_dis_unimpl_text(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      type(capnp_message_t), target :: m, reply
      type(message_t) :: msg
      type(disembargo_t) :: d
      type(message_target_t) :: tgt
      type(promised_answer_t) :: pa
      type(exception_t) :: ex
      character(len=:), allocatable :: reason
      integer :: fd, e
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      mix%inner => made%rpc
      srv => mix%rpc

      call open_peer(conn, fd, srv)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      d = message_disembargo_init(msg, e)
      tgt = disembargo_target_init(d, e)
      call message_target_imported_cap_set(tgt, 0_int64, e)
      call disembargo_context_accept_set(d, e)
      call rpc_send_message(fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(conn, e)
      call rpc_recv_message(fd, reply, e)
      msg = message_read_root(reply, e)
      ex = message_abort_get(msg, e)
      call exception_reason_get(ex, reason, e)
      call check(error, reason == 'Unimplemented Disembargo type.; disembargo = ' // &
                 '(target = (importedCap = 0), context = (accept = void))', &
                 'dis-unimpl imp: got '//reason)
      call capnp_message_free(reply)
      call close_peer(conn, fd)
      if (allocated(error)) return

      call open_peer(conn, fd, srv)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      d = message_disembargo_init(msg, e)
      tgt = disembargo_target_init(d, e)
      pa = message_target_promised_answer_init(tgt, e)
      call set_answer(pa, 1_int64)
      call disembargo_context_accept_set(d, e)
      call rpc_send_message(fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(conn, e)
      call rpc_recv_message(fd, reply, e)
      msg = message_read_root(reply, e)
      ex = message_abort_get(msg, e)
      call exception_reason_get(ex, reason, e)
      call check(error, reason == 'Unimplemented Disembargo type.; disembargo = ' // &
                 '(target = (promisedAnswer = (questionId = 1, ' // &
                 'transform = [(getPointerField = 0)])), context = (accept = void))', &
                 'dis-unimpl pa: got '//reason)
      call capnp_message_free(reply)
      call close_peer(conn, fd)
   end subroutine t_dis_unimpl_text

   !> A param promise resolves to a cap a plain forward's answer imports.
   !> The call keeps that import, and one Release counts both refs.
   subroutine t_live_import(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      character(len=:), allocatable :: a, b, c, d
      integer(int64) :: k
      integer :: fd, e
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      srv => mix%rpc
      call open_peer(conn, fd, srv)
      call wcall(fd, 1_int64, 5, -1_int64, NOCAPS, NOIDS)
      a = step(conn, fd, 1)
      call wcall(fd, 3_int64, 2, 1_int64, NOCAPS, NOIDS, npp=.true.)
      call rpc_pump_once(conn, e)
      a = wtext(fd, k)
      call wret(fd, k, .false., 9_int64)
      a = step(conn, fd, 1)
      call wcall(fd, 6_int64, 1, -1_int64, ['sp'], [7_int64])
      a = step(conn, fd, 1)
      call wres(fd, 7_int64, 'sh', 9_int64)
      b = step(conn, fd, 1)
      call wfin(fd, 3_int64, .true.)
      c = step(conn, fd, 1)
      call wfin(fd, 6_int64, .true.)
      d = step(conn, fd, 1)
      call check(error, b == 'REL 7 1' .and. c == '' .and. d == 'REL 9 2', &
                 'live import: got '//b//' / '//c//' / '//d)
      call close_peer(conn, fd)
   end subroutine t_live_import

   !> A yourself call with noPromisePipelining goes on as a plain call.
   !> C++ leaves its result chain unconsumed, so the question lives until
   !> Finish, and goes before resultsSentElsewhere.
   subroutine t_yourself_npp(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      character(len=:), allocatable :: a, b, c
      integer(int64) :: k
      integer :: fd, e
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      srv => mix%rpc
      call open_peer(conn, fd, srv)
      call wcall(fd, 1_int64, 5, -1_int64, NOCAPS, NOIDS)
      a = step(conn, fd, 1)
      call wcall(fd, 3_int64, 0, 1_int64, NOCAPS, NOIDS, yourself=.true., npp=.true.)
      call rpc_pump_once(conn, e)
      a = wtext(fd, k)
      call wret(fd, k, .false.)
      b = step(conn, fd, 1)
      call wfin(fd, 3_int64, .true.)
      c = step(conn, fd, 1)
      call check(error, k >= 0_int64 .and. b == '' .and. &
                 c == 'FIN '//itoa(k)//' F | RET 3 else', &
                 'yourself npp: got '//b//' / '//c)
      call close_peer(conn, fd)
   end subroutine t_yourself_npp

   !> A Disembargo on a plain forward that hinted noPromisePipelining.
   !> C++ aborts, as the disabled pipeline is broken.
   subroutine t_dis_plain_npp(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      character(len=:), allocatable :: a, b
      integer(int64) :: k
      integer :: fd, e
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      srv => mix%rpc
      call open_peer(conn, fd, srv)
      call wcall(fd, 1_int64, 5, -1_int64, NOCAPS, NOIDS)
      a = step(conn, fd, 1)
      call wcall(fd, 3_int64, 0, 1_int64, NOCAPS, NOIDS, npp=.true.)
      call rpc_pump_once(conn, e)
      a = wtext(fd, k)
      call wdis(fd, 3_int64, 556_int64)
      b = step(conn, fd, 1)
      call check(error, k >= 0_int64 .and. b == 'ABORT', 'disembargo plain npp: got '//b)
      call close_peer(conn, fd)
   end subroutine t_dis_plain_npp

   !> A forwarded receiverAnswer param on a noPromisePipelining answer.
   !> C++ writes the disabled pipeline, a broken senderPromise, and then
   !> resolves it to an exception.
   subroutine ra_npp_case(error, pending, label)
      type(error_type), allocatable, intent(out) :: error
      logical, intent(in) :: pending
      character(len=*), intent(in) :: label
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      character(len=:), allocatable :: a, b, c
      integer(int64) :: k1, k2
      integer :: fd, e
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      mix%inner => made%rpc
      srv => mix%rpc
      call open_peer(conn, fd, srv)
      call wcall(fd, 1_int64, 5, -1_int64, NOCAPS, NOIDS)
      a = step(conn, fd, 1)
      if (pending) then
         call wcall(fd, 3_int64, 2, 1_int64, NOCAPS, NOIDS, npp=.true.)
         call rpc_pump_once(conn, e)
         a = wtext(fd, k1)
      else
         call wcall(fd, 3_int64, 2, -1_int64, NOCAPS, NOIDS, npp=.true.)
         a = step(conn, fd, 1)
      end if
      call wcall(fd, 5_int64, 0, 1_int64, ['ra'], [3_int64])
      call rpc_pump_once(conn, e)
      b = wtext(fd, k2)
      c = drain(fd)
      call check(error, index(b, ' I4 y [sp') > 0 .and. &
                 index(c, 'RET 5 take'//itoa(k2)//' | RES ') == 1 .and. &
                 index(c, ' exc') == len(c) - 3, label//': got '//b//' / '//c)
      call close_peer(conn, fd)
   end subroutine ra_npp_case

   subroutine t_fwd_ra_pending_npp(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(made)
      call ra_npp_case(error, .true., 'pending npp')
   end subroutine t_fwd_ra_pending_npp

   subroutine t_fwd_ra_returned_npp(error)
      type(error_type), allocatable, intent(out) :: error
      call bind_echo_srv_t(made)
      call ra_npp_case(error, .false., 'returned npp')
   end subroutine t_fwd_ra_returned_npp

   !> A plain forward that hinted both noPromisePipelining and
   !> onlyPromisePipeline goes out with sendForPipeline (rpc.c++ 2646). Its
   !> pipeline lives whatever the hint says, and C++ ignores the Return,
   !> so a Disembargo on the answer is echoed on the forwarded question.
   subroutine t_dis_plain_opp(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      character(len=:), allocatable :: a, b, c
      integer(int64) :: k
      integer :: fd, e
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      srv => mix%rpc
      call open_peer(conn, fd, srv)
      call wcall(fd, 1_int64, 5, -1_int64, NOCAPS, NOIDS)
      a = step(conn, fd, 1)
      call wcall(fd, 3_int64, 0, 1_int64, NOCAPS, NOIDS, npp=.true., opp=.true.)
      call rpc_pump_once(conn, e)
      a = wtext(fd, k)
      call wret(fd, k, .false., 9_int64)
      b = step(conn, fd, 1)
      call wdis(fd, 3_int64, 556_int64)
      c = step(conn, fd, 1)
      call check(error, k >= 0_int64 .and. b == '' .and. c == 'DIS P'//itoa(k)//' rl 556', &
                 'disembargo plain opp: got '//b//' / '//c)
      call close_peer(conn, fd)
   end subroutine t_dis_plain_opp

   !> A Finish on that plain forward before its Return. C++ sent the call
   !> with isAwaitingReturn false, so the Finish for the forwarded
   !> question has releaseResultCaps false.
   subroutine t_fin_plain_opp(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      character(len=:), allocatable :: a, b
      integer(int64) :: k
      integer :: fd, e
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      srv => mix%rpc
      call open_peer(conn, fd, srv)
      call wcall(fd, 1_int64, 5, -1_int64, NOCAPS, NOIDS)
      a = step(conn, fd, 1)
      call wcall(fd, 3_int64, 0, 1_int64, NOCAPS, NOIDS, npp=.true., opp=.true.)
      call rpc_pump_once(conn, e)
      a = wtext(fd, k)
      call wfin(fd, 3_int64, .true.)
      b = step(conn, fd, 1)
      call check(error, k >= 0_int64 .and. b == 'FIN '//itoa(k)//' F', &
                 'finish plain opp: got '//b)
      call close_peer(conn, fd)
   end subroutine t_fin_plain_opp

   !> Once the peer has returned a pipeline-only question, C++ sends later
   !> such calls as ordinary calls. Under noPromisePipelining the dropped
   !> response finishes the question at once.
   subroutine t_opp_after_return(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      character(len=:), allocatable :: a, b, c
      integer(int64) :: k1, k2
      integer :: fd, e
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      srv => mix%rpc
      call open_peer(conn, fd, srv)
      call wcall(fd, 1_int64, 5, -1_int64, NOCAPS, NOIDS)
      a = step(conn, fd, 1)
      call wcall(fd, 3_int64, 0, 1_int64, NOCAPS, NOIDS, npp=.true., opp=.true.)
      call rpc_pump_once(conn, e)
      a = wtext(fd, k1)
      call wret(fd, k1, .false.)
      a = step(conn, fd, 1)
      call wcall(fd, 5_int64, 0, 1_int64, NOCAPS, NOIDS, npp=.true., opp=.true.)
      call rpc_pump_once(conn, e)
      b = wtext(fd, k2)
      c = drain(fd)
      call check(error, k1 > 1000_int64 .and. k2 >= 0_int64 .and. k2 < 1000_int64 .and. &
                 b == 'CALL '//itoa(k2)//' I4 c [] opp' .and. c == 'FIN '//itoa(k2)//' T', &
                 'opp after return: got '//itoa(k1)//' / '//b//' / '//c)
      call close_peer(conn, fd)
   end subroutine t_opp_after_return

   !> A forwarded receiverAnswer param names an answer that failed. C++
   !> takes a broken cap from its pipeline and writes it as a new
   !> senderPromise export, which it then resolves to the exception.
   subroutine t_fwd_ra_failed(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      character(len=:), allocatable :: a, b, c
      integer(int64) :: k
      integer :: fd, e
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      srv => mix%rpc
      call open_peer(conn, fd, srv)
      call wcall(fd, 1_int64, 5, -1_int64, NOCAPS, NOIDS)
      call wcall(fd, 2_int64, 7, -1_int64, NOCAPS, NOIDS)
      a = step(conn, fd, 2)
      call rpc_deferred_return(conn, 2_int64, e, failed=.true., reason='boom')
      a = drain(fd)
      call wcall(fd, 5_int64, 0, 1_int64, ['ra'], [2_int64])
      call rpc_pump_once(conn, e)
      b = wtext(fd, k)
      c = drain(fd)
      call check(error, a == 'RET 2 exc' .and. index(b, ' I4 y [sp') > 0 .and. &
                 index(c, 'RES ') > 0 .and. index(c, ' exc') == len(c) - 3, &
                 'failed answer: got '//a//' / '//b//' / '//c)
      call close_peer(conn, fd)
   end subroutine t_fwd_ra_failed

   !> A forwarded receiverAnswer param names no answer. C++ writes the
   !> broken cap for "invalid 'receiverAnswer'" as a new promise export.
   subroutine t_fwd_ra_unknown(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      character(len=:), allocatable :: a, b, c
      integer(int64) :: k
      integer :: fd, e
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      srv => mix%rpc
      call open_peer(conn, fd, srv)
      call wcall(fd, 1_int64, 5, -1_int64, NOCAPS, NOIDS)
      a = step(conn, fd, 1)
      call wcall(fd, 5_int64, 0, 1_int64, ['ra'], [77_int64])
      call rpc_pump_once(conn, e)
      b = wtext(fd, k)
      c = drain(fd)
      call check(error, index(b, ' I4 y [sp') > 0 .and. index(c, 'RES ') > 0 .and. &
                 index(c, ' exc') == len(c) - 3, 'unknown answer: got '//b//' / '//c)
      call close_peer(conn, fd)
   end subroutine t_fwd_ra_unknown

   !> A forwarded receiverHosted param names our promise export that has
   !> resolved to an exception. C++ writes that broken cap as a new
   !> senderPromise export and resolves it to the exception.
   subroutine t_fwd_rh_broken(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      character(len=:), allocatable :: a, b, c, d, f
      integer(int64) :: k, px
      integer :: fd, e, i
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      srv => mix%rpc
      call open_peer(conn, fd, srv)
      call wcall(fd, 1_int64, 5, -1_int64, NOCAPS, NOIDS)
      call wcall(fd, 2_int64, 7, -1_int64, NOCAPS, NOIDS)
      a = step(conn, fd, 2)
      call wcall(fd, 5_int64, 0, 1_int64, ['ra'], [2_int64])
      call rpc_pump_once(conn, e)
      b = wtext(fd, k)
      a = drain(fd)
      i = index(b, '[sp')
      px = -1_int64
      if (i > 0) read (b(i + 3:index(b, ']') - 1), *) px
      call rpc_deferred_return(conn, 2_int64, e, failed=.true., reason='boom')
      c = drain(fd)
      call wcall(fd, 6_int64, 0, 1_int64, ['rh'], [px])
      call rpc_pump_once(conn, e)
      d = wtext(fd, k)
      f = drain(fd)
      call check(error, px >= 0_int64 .and. c == 'RET 2 exc | RES '//itoa(px)//' exc' .and. &
                 index(d, ' I4 y [sp') > 0 .and. index(d, '[sp'//itoa(px)//']') == 0 .and. &
                 index(f, 'RES ') > 0 .and. index(f, ' exc') == len(f) - 3, &
                 'broken proxy: got '//b//' / '//c//' / '//d//' / '//f)
      call close_peer(conn, fd)
   end subroutine t_fwd_rh_broken

   !> A forwarded receiverHosted param names the broken promise an earlier
   !> forward wrote. C++ writes that broken cap again as the same
   !> senderPromise export, with no second Resolve.
   subroutine t_fwd_rh_broken_again(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      character(len=:), allocatable :: a, b, c, d, f
      integer(int64) :: k, px
      integer :: fd, e, i
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      srv => mix%rpc
      call open_peer(conn, fd, srv)
      call wcall(fd, 1_int64, 5, -1_int64, NOCAPS, NOIDS)
      a = step(conn, fd, 1)
      call wcall(fd, 5_int64, 0, 1_int64, ['ra'], [77_int64])
      call rpc_pump_once(conn, e)
      b = wtext(fd, k)
      c = drain(fd)
      i = index(b, '[sp')
      px = -1_int64
      if (i > 0) read (b(i + 3:index(b, ']') - 1), *) px
      call wcall(fd, 6_int64, 0, 1_int64, ['rh'], [px])
      call rpc_pump_once(conn, e)
      d = wtext(fd, k)
      f = drain(fd)
      call check(error, px >= 0_int64 .and. index(c, 'RES '//itoa(px)//' ') > 0 .and. &
                 index(d, ' I4 y [sp'//itoa(px)//']') > 0 .and. index(f, 'RES ') == 0, &
                 'broken again: got '//b//' / '//c//' / '//d//' / '//f)
      call close_peer(conn, fd)
   end subroutine t_fwd_rh_broken_again

   !> The same with a receiverAnswer on a returned noPromisePipelining
   !> answer that has caps. C++ wraps its disabled pipeline after the
   !> Return, so the broken cap is a local promise, and writing it again
   !> makes a new senderPromise with its own Resolve.
   subroutine t_fwd_rh_npp_again(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      character(len=:), allocatable :: a, b, c, d, f
      integer(int64) :: k, px, py
      integer :: fd, e, i
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      mix%inner => made%rpc
      srv => mix%rpc
      call open_peer(conn, fd, srv)
      call wcall(fd, 1_int64, 5, -1_int64, NOCAPS, NOIDS)
      call wcall(fd, 2_int64, 2, -1_int64, NOCAPS, NOIDS, npp=.true.)
      a = step(conn, fd, 2)
      call wcall(fd, 5_int64, 0, 1_int64, ['ra'], [2_int64])
      call rpc_pump_once(conn, e)
      b = wtext(fd, k)
      c = drain(fd)
      i = index(b, '[sp')
      px = -1_int64
      if (i > 0) read (b(i + 3:index(b, ']') - 1), *) px
      call wcall(fd, 6_int64, 0, 1_int64, ['rh'], [px])
      call rpc_pump_once(conn, e)
      d = wtext(fd, k)
      f = drain(fd)
      i = index(d, '[sp')
      py = -1_int64
      if (i > 0) read (d(i + 3:index(d, ']') - 1), *) py
      call check(error, index(a, 'RET 2 res [sh') > 0 .and. px >= 0_int64 .and. &
                 index(c, 'RES '//itoa(px)//' ') > 0 .and. py >= 0_int64 .and. py /= px .and. &
                 index(f, 'RES '//itoa(py)//' ') > 0, &
                 'npp broken again: got '//a//' / '//b//' / '//c//' / '//d//' / '//f)
      call close_peer(conn, fd)
   end subroutine t_fwd_rh_npp_again

   !> A forwarded param promise resolves to receiverAnswer naming our own
   !> export. The forward wrote the promise, so a Disembargo goes first.
   subroutine t_fwd_sp_ra(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      character(len=:), allocatable :: a, b
      integer :: fd
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      mix%inner => made%rpc
      srv => mix%rpc
      call open_peer(conn, fd, srv)
      call wcall(fd, 1_int64, 2, -1_int64, NOCAPS, NOIDS)
      call wcall(fd, 2_int64, 5, -1_int64, NOCAPS, NOIDS)
      a = step(conn, fd, 2)
      call wcall(fd, 4_int64, 0, 2_int64, ['sp'], [6_int64])
      a = step(conn, fd, 1)
      call wres(fd, 6_int64, 'ra', 1_int64)
      b = step(conn, fd, 1)
      call check(error, index(a, '[rh6]') > 0 .and. index(b, 'DIS I6 sl ') == 1 .and. &
                 index(b, ' | REL 6 1') > 0, 'resolve to receiverAnswer: got '//a//' / '//b)
      call close_peer(conn, fd)
   end subroutine t_fwd_sp_ra

   !> Two param promises merge under one import after the forward wrote
   !> one of them. Its resolution to our export still needs a Disembargo.
   subroutine t_written_merge(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      character(len=:), allocatable :: a, b, c
      integer :: fd
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      mix%inner => made%rpc
      srv => mix%rpc
      call open_peer(conn, fd, srv)
      call wcall(fd, 1_int64, 2, -1_int64, NOCAPS, NOIDS)
      call wcall(fd, 2_int64, 5, -1_int64, NOCAPS, NOIDS)
      a = step(conn, fd, 2)
      call wcall(fd, 4_int64, 1, -1_int64, ['sp'], [6_int64])
      call wcall(fd, 5_int64, 0, 2_int64, ['sp'], [7_int64])
      a = step(conn, fd, 2)
      call wres(fd, 7_int64, 'sp', 6_int64)
      b = step(conn, fd, 1)
      call wres(fd, 6_int64, 'rh', 1_int64)
      c = step(conn, fd, 1)
      call check(error, index(a, '[rh7]') > 0 .and. b == 'REL 7 1' .and. &
                 index(c, 'DIS I6 sl ') == 1 .and. index(c, ' | REL 6 2') > 0, &
                 'written merge: got '//a//' / '//b//' / '//c)
      call close_peer(conn, fd)
   end subroutine t_written_merge

   !> A forwarded param promise resolves to receiverAnswer on an answer
   !> whose cap is the peer's own export. C++ wraps a cap of this
   !> connection in a TribbleRaceBlocker, so the resolution is reflected
   !> and the Disembargo goes ahead of the Release.
   subroutine t_fwd_sp_ra_import(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      character(len=:), allocatable :: a, b
      integer :: fd
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      srv => mix%rpc
      call open_peer(conn, fd, srv)
      call wcall(fd, 2_int64, 5, -1_int64, NOCAPS, NOIDS)
      a = step(conn, fd, 1)
      call wcall(fd, 4_int64, 0, 2_int64, ['sp'], [6_int64])
      a = step(conn, fd, 1)
      call wres(fd, 6_int64, 'ra', 2_int64)
      b = step(conn, fd, 1)
      call check(error, index(a, '[rh6]') > 0 .and. index(b, 'DIS I6 sl ') == 1 .and. &
                 index(b, ' | REL 6 1') > 0, 'resolve to reflected import: got '//a//' / '//b)
      call close_peer(conn, fd)
   end subroutine t_fwd_sp_ra_import

   !> Two forwarded param promises resolve to receiverAnswer: one on a
   !> pending noPromisePipelining answer, one on an answer whose cap is
   !> the peer's export. Only the second is a cap, so only it gets a
   !> Disembargo ahead of its Release.
   subroutine t_fwd_sp_ra_npp(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      character(len=:), allocatable :: a, b, c, d
      integer(int64) :: k1, k2, k3
      integer :: fd, e
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      srv => mix%rpc
      call open_peer(conn, fd, srv)
      call wcall(fd, 1_int64, 5, -1_int64, NOCAPS, NOIDS)
      a = step(conn, fd, 1)
      call wcall(fd, 3_int64, 2, 1_int64, NOCAPS, NOIDS, npp=.true.)
      call rpc_pump_once(conn, e)
      a = wtext(fd, k1)
      call wcall(fd, 5_int64, 0, 1_int64, ['sp'], [6_int64])
      call rpc_pump_once(conn, e)
      a = wtext(fd, k2)
      a = drain(fd)
      call wcall(fd, 7_int64, 0, 1_int64, ['sp'], [8_int64])
      call rpc_pump_once(conn, e)
      a = wtext(fd, k3)
      a = drain(fd)
      call wres(fd, 6_int64, 'ra', 3_int64)
      b = step(conn, fd, 1)
      call wres(fd, 8_int64, 'ra', 1_int64)
      d = step(conn, fd, 1)
      call wret(fd, k2, .true.)
      call wret(fd, k1, .false.)
      a = step(conn, fd, 2)
      call wfin(fd, 5_int64, .true.)
      call wfin(fd, 3_int64, .true.)
      c = step(conn, fd, 2)
      call check(error, b == 'REL 6 1' .and. index(d, 'DIS I8 sl ') == 1 .and. &
                 index(d, ' | REL 8 1') > 0 .and. c == 'FIN '//itoa(k2)//' F', &
                 'resolve to pending npp: got '//b//' / '//d//' / '//c)
      call close_peer(conn, fd)
   end subroutine t_fwd_sp_ra_npp

   !> Two embargoes, one after the other. C++ keeps embargoes in an
   !> ExportTable, so the second takes the id the first freed.
   subroutine t_embargo_reuse(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      character(len=:), allocatable :: a, b, c, d
      integer :: fd
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      mix%inner => made%rpc
      srv => mix%rpc
      call open_peer(conn, fd, srv)
      call wcall(fd, 1_int64, 2, -1_int64, NOCAPS, NOIDS)
      call wcall(fd, 2_int64, 5, -1_int64, NOCAPS, NOIDS)
      a = step(conn, fd, 2)
      call wcall(fd, 4_int64, 0, 2_int64, ['sp'], [6_int64])
      a = step(conn, fd, 1)
      call wres(fd, 6_int64, 'ra', 1_int64)
      b = step(conn, fd, 1)
      call wdisrl(fd, 1_int64, 0_int64)
      c = step(conn, fd, 1)
      call wcall(fd, 5_int64, 0, 2_int64, ['sp'], [7_int64])
      a = step(conn, fd, 1)
      call wres(fd, 7_int64, 'ra', 1_int64)
      d = step(conn, fd, 1)
      call check(error, b == 'DIS I6 sl 0 | REL 6 1' .and. c == '' .and. &
                 d == 'DIS I7 sl 0 | REL 7 1', 'embargo reuse: got '//b//' / '//c//' / '//d)
      call close_peer(conn, fd)
   end subroutine t_embargo_reuse

   !> Disembargo receiverLoopback `id` on importedCap `tid`.
   subroutine wdisrl(fd, tid, id)
      integer, intent(in) :: fd
      integer(int64), intent(in) :: tid, id
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(disembargo_t) :: d
      type(message_target_t) :: tgt
      integer :: e
      call bind_echo_srv_t(made)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      d = message_disembargo_init(msg, e)
      tgt = disembargo_target_init(d, e)
      call message_target_imported_cap_set(tgt, tid, e)
      call disembargo_context_receiver_loopback_set(d, id, e)
      call rpc_send_message(fd, m, e)
      call capnp_message_free(m)
   end subroutine wdisrl

   !> Our promise export resolved to another export. C++ sets its
   !> clientHook to the resolution (resolveExportedPromise), so a
   !> receiverHosted param naming it is forwarded as that export.
   subroutine t_fwd_rh_resolved(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      type(rpc_call_ctx_t), pointer :: ctx
      type(capnp_ptr_t) :: s
      character(len=:), allocatable :: a, b, c, d
      integer(int64) :: k, px
      integer :: fd, e, i, idx
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      mix%inner => made%rpc
      srv => mix%rpc
      call open_peer(conn, fd, srv)
      call wcall(fd, 1_int64, 5, -1_int64, NOCAPS, NOIDS)
      call wcall(fd, 2_int64, 7, -1_int64, NOCAPS, NOIDS)
      a = step(conn, fd, 2)
      call wcall(fd, 5_int64, 0, 1_int64, ['ra'], [2_int64])
      call rpc_pump_once(conn, e)
      b = wtext(fd, k)
      a = drain(fd)
      i = index(b, '[sp')
      px = -1_int64
      if (i > 0) read (b(i + 3:index(b, ']') - 1), *) px
      ctx => rpc_deferred_ctx(conn, 2_int64)
      if (.not. associated(ctx)) then
         call check(error, .false., 'resolved proxy: call 2 is not deferred')
         call close_peer(conn, fd)
         return
      end if
      idx = rpc_ctx_export_cap(ctx, made%rpc, e)
      s = capnp_new_struct(ctx%rmsg, 0, 1, e)
      call capnp_setp(s, 0, rpc_make_cap_ptr(ctx%rmsg, idx), e)
      call payload_content_set(ctx%results, s, e)
      call rpc_deferred_return(conn, 2_int64, e)
      c = drain(fd)
      call wcall(fd, 6_int64, 0, 1_int64, ['rh'], [px])
      call rpc_pump_once(conn, e)
      d = wtext(fd, k)
      call check(error, px >= 0_int64 .and. index(c, 'RET 2 res [sh') == 1 .and. &
                 index(c, ' | RES '//itoa(px)//' cap') > 0 .and. index(d, ' I4 y [sh') > 0 .and. &
                 index(d, '[sh'//itoa(px)//']') == 0, &
                 'resolved proxy: got '//b//' / '//c//' / '//d)
      call close_peer(conn, fd)
   end subroutine t_fwd_rh_resolved

   !> Our promise export resolved to a null cap. C++ writes a null cap as
   !> a null pointer, so a param naming it is forwarded with no cap.
   subroutine t_fwd_rh_null(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      type(rpc_call_ctx_t), pointer :: ctx
      character(len=:), allocatable :: a, b, c, d
      integer(int64) :: k, px
      integer :: fd, e, i
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      srv => mix%rpc
      call open_peer(conn, fd, srv)
      call wcall(fd, 1_int64, 5, -1_int64, NOCAPS, NOIDS)
      call wcall(fd, 2_int64, 7, -1_int64, NOCAPS, NOIDS)
      a = step(conn, fd, 2)
      call wcall(fd, 5_int64, 0, 1_int64, ['ra'], [2_int64])
      call rpc_pump_once(conn, e)
      b = wtext(fd, k)
      a = drain(fd)
      i = index(b, '[sp')
      px = -1_int64
      if (i > 0) read (b(i + 3:index(b, ']') - 1), *) px
      ctx => rpc_deferred_ctx(conn, 2_int64)
      if (.not. associated(ctx)) then
         call check(error, .false., 'null proxy: call 2 is not deferred')
         call close_peer(conn, fd)
         return
      end if
      call payload_content_set(ctx%results, capnp_new_struct(ctx%rmsg, 0, 1, e), e)
      call rpc_deferred_return(conn, 2_int64, e)
      c = drain(fd)
      call wcall(fd, 6_int64, 0, 1_int64, ['rh'], [px])
      call rpc_pump_once(conn, e)
      d = wtext(fd, k)
      call check(error, px >= 0_int64 .and. index(c, 'RET 2 res []') == 1 .and. &
                 index(d, ' I4 y []') > 0, 'null proxy: got '//b//' / '//c//' / '//d)
      call close_peer(conn, fd)
   end subroutine t_fwd_rh_null

   !> The peer releases our promise export after it resolved to another
   !> export. C++ releaseExport erases exportsByCap for the clientHook
   !> both share, so the next write of that server makes a new export.
   subroutine t_proxy_unindexes(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      type(rpc_call_ctx_t), pointer :: ctx
      type(capnp_ptr_t) :: s
      character(len=:), allocatable :: a, b, c, d
      integer(int64) :: k, px
      integer :: fd, e, i, idx
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      mix%inner => made%rpc
      srv => mix%rpc
      call open_peer(conn, fd, srv)
      call wcall(fd, 1_int64, 5, -1_int64, NOCAPS, NOIDS)
      call wcall(fd, 2_int64, 7, -1_int64, NOCAPS, NOIDS)
      a = step(conn, fd, 2)
      call wcall(fd, 5_int64, 0, 1_int64, ['ra'], [2_int64])
      call rpc_pump_once(conn, e)
      b = wtext(fd, k)
      a = drain(fd)
      i = index(b, '[sp')
      px = -1_int64
      if (i > 0) read (b(i + 3:index(b, ']') - 1), *) px
      ctx => rpc_deferred_ctx(conn, 2_int64)
      if (.not. associated(ctx)) then
         call check(error, .false., 'unindexed: call 2 is not deferred')
         call close_peer(conn, fd)
         return
      end if
      idx = rpc_ctx_export_cap(ctx, made%rpc, e)
      s = capnp_new_struct(ctx%rmsg, 0, 1, e)
      call capnp_setp(s, 0, rpc_make_cap_ptr(ctx%rmsg, idx), e)
      call payload_content_set(ctx%results, s, e)
      call rpc_deferred_return(conn, 2_int64, e)
      c = drain(fd)
      call wrel(fd, px, 1_int64)
      a = step(conn, fd, 1)
      call wcall(fd, 7_int64, 2, -1_int64, NOCAPS, NOIDS)
      d = step(conn, fd, 1)
      call check(error, px >= 0_int64 .and. index(c, 'RET 2 res [sh') == 1 .and. &
                 index(d, 'RET 7 res [sh') == 1 .and. index(c, d(index(d, '[sh'):)) == 0, &
                 'unindexed: got '//c//' / '//d)
      call close_peer(conn, fd)
   end subroutine t_proxy_unindexes

   !> A promise import resolves to receiverAnswer on a returned
   !> noPromisePipelining answer whose results name our export. The
   !> answer keeps its disabled pipeline, so the cap is broken: the import
   !> is released, and sending a call on it fails with the hint's reason.
   subroutine t_ra_ret_npp(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      type(rpc_cap_t) :: cap
      type(capnp_message_t), target :: m
      type(payload_t) :: pl
      character(len=:), allocatable :: a, b, c, d
      integer(int64) :: k, qb, q
      integer :: fd, e
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      mix%inner => made%rpc
      srv => mix%rpc
      call open_peer(conn, fd, srv)
      call wcall(fd, 2_int64, 2, -1_int64, NOCAPS, NOIDS, npp=.true.)
      a = step(conn, fd, 1)
      call rpc_bootstrap_send(conn, cap, e)
      qb = cap%id
      b = wtext(fd, k)
      call wret(fd, qb, .false., 9_int64, promise=.true.)
      call rpc_pump_once(conn, e)
      call rpc_result_cap(conn, qb, [0], cap, e)
      call wres(fd, 9_int64, 'ra', 2_int64)
      c = step(conn, fd, 1)
      call rpc_call_begin(conn, cap, ECHO_IFACE, 0, m, pl, q, e)
      call payload_content_set(pl, capnp_new_struct(m, 1, 1, e), e)
      call rpc_call_send(conn, m, e)
      call capnp_message_free(m)
      d = drain(fd)
      call check(error, c == 'REL 9 1' .and. d == '' .and. e == CAPNP_ERR_ARG .and. &
                 index(conn%abort_reason, 'noPromisePipelining') > 0, &
                 'resolve to returned npp: got '//a//' / '//c//' / '//d//' / '//conn%abort_reason)
      call close_peer(conn, fd)
   end subroutine t_ra_ret_npp

   !> A pipelined call on an answer that returned an unimplemented
   !> exception preserves the exception type, matching C++ 1.4.0.
   subroutine t_pipeline_exc_type(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      type(capnp_message_t), target :: rm
      type(message_t) :: msg
      type(return_t) :: ret
      type(exception_t) :: ex
      character(len=:), allocatable :: a, txt
      integer :: fd, e
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      mix%inner => made%rpc
      srv => mix%rpc
      call open_peer(conn, fd, srv)
      call wcall(fd, 1_int64, 99, -1_int64, NOCAPS, NOIDS)
      a = step(conn, fd, 1)
      call wcall(fd, 2_int64, 0, 1_int64, NOCAPS, NOIDS)
      call rpc_pump_once(conn, e)
      call rpc_recv_message(fd, rm, e)
      if (e /= CAPNP_OK) then
         call check(error, .false., 'pipeline-exc-type: no Return received')
         call close_peer(conn, fd)
         return
      end if
      msg = message_read_root(rm, e)
      ret = message_return_get(msg, e)
      if (return_which(ret) /= RETURN_EXCEPTION_TAG) then
         call check(error, .false., 'pipeline-exc-type: expected exception Return')
         call capnp_message_free(rm)
         call close_peer(conn, fd)
         return
      end if
      ex = return_exception_get(ret, e)
      call exception_reason_get(ex, txt, e)
      call check(error, exception_type_get(ex) == EXCEPTION_TYPE_UNIMPLEMENTED_E .and. &
                 index(txt, 'Method not implemented.') > 0, &
                 'pipeline-exc-type: got type='//itoa(int(exception_type_get(ex), int64))// &
                 ' text='//txt)
      call capnp_message_free(rm)
      call close_peer(conn, fd)
   end subroutine t_pipeline_exc_type

   !> A resolved proxy export pins its target server without locking its
   !> export id once the peer releases all wire references, matching C++.
   subroutine t_proxy_pin_frees_id(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(echo_srv_t), target :: extra
      type(rpc_server_t), pointer :: srv, sp
      type(rpc_call_ctx_t), pointer :: ctx
      type(capnp_ptr_t) :: s
      character(len=:), allocatable :: a, b, c, d
      integer(int64) :: k, eid
      integer :: fd, e, i, idx
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      call bind_echo_srv_t(extra)
      mix%inner => made%rpc
      srv => mix%rpc
      sp => extra%rpc
      call open_peer(conn, fd, srv)
      call wcall(fd, 1_int64, 5, -1_int64, NOCAPS, NOIDS)
      call wcall(fd, 2_int64, 7, -1_int64, NOCAPS, NOIDS)
      a = step(conn, fd, 2)
      call wcall(fd, 5_int64, 0, 1_int64, ['ra'], [2_int64])
      call rpc_pump_once(conn, e)
      b = wtext(fd, k)
      a = drain(fd)
      ctx => rpc_deferred_ctx(conn, 2_int64)
      if (.not. associated(ctx)) then
         call check(error, .false., 'proxy-pin-free: call 2 is not deferred')
         call close_peer(conn, fd)
         return
      end if
      idx = rpc_ctx_export_cap(ctx, sp, e)
      s = capnp_new_struct(ctx%rmsg, 0, 1, e)
      call capnp_setp(s, 0, rpc_make_cap_ptr(ctx%rmsg, idx), e)
      call payload_content_set(ctx%results, s, e)
      call rpc_deferred_return(conn, 2_int64, e)
      c = drain(fd)
      i = index(c, '[sh')
      eid = -1_int64
      if (i > 0) read (c(i + 3:index(c(i:), ']') + i - 2), *) eid
      call wrel(fd, eid, 2_int64)
      a = step(conn, fd, 1)
      call wcall(fd, 7_int64, 2, -1_int64, NOCAPS, NOIDS)
      d = step(conn, fd, 1)
      call check(error, eid >= 0_int64 .and. index(d, '[sh'//itoa(eid)//']') > 0, &
                 'proxy-pin-free: expected reuse of sh'//itoa(eid)//', got '//c//' / '//d)
      call close_peer(conn, fd)
   end subroutine t_proxy_pin_frees_id

   !> Forwarding a receiverHosted param that names an unsettled running-
   !> answer proxy writes senderPromise, matching C++ exportPromise.
   subroutine t_fwd_rh_running_proxy(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      character(len=:), allocatable :: a, b, c
      integer(int64) :: k, px
      integer :: fd, e, i
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      mix%inner => made%rpc
      srv => mix%rpc
      call open_peer(conn, fd, srv)
      call wcall(fd, 1_int64, 5, -1_int64, NOCAPS, NOIDS)
      call wcall(fd, 2_int64, 7, -1_int64, NOCAPS, NOIDS)
      a = step(conn, fd, 2)
      call wcall(fd, 5_int64, 0, 1_int64, ['ra'], [2_int64])
      call rpc_pump_once(conn, e)
      b = wtext(fd, k)
      a = drain(fd)
      i = index(b, '[sp')
      px = -1_int64
      if (i > 0) read (b(i + 3:index(b, ']') - 1), *) px
      call wcall(fd, 6_int64, 0, 1_int64, ['rh'], [px])
      call rpc_pump_once(conn, e)
      c = wtext(fd, k)
      a = drain(fd)
      call check(error, px >= 0_int64 .and. index(c, '[sp'//itoa(px)//']') > 0, &
                 'fwd-rh-running-proxy: expected [sp'//itoa(px)//'], got '//c)
      call close_peer(conn, fd)
   end subroutine t_fwd_rh_running_proxy

   !> A frame whose root is not a readable struct gets a FAILED Abort
   !> with the reader's text before the connection closes. The frames
   !> and texts are the raw-list-root, raw-oob-root, raw-zero-segment,
   !> raw-valid-list-root, raw-cap-root and raw-dfar-list-root sessions
   !> of the differential harness (rpc_raw.py), sent to the
   !> TwoPartyServer of C++ 1.6.1 and decoded with capnp 1.6.1.
   !> A null root and an empty struct root read as a Message whose union
   !> is unimplemented, and C++ answers both with the Abort for an
   !> unknown message type, adding "; (uint)message.which() = 0".
   subroutine t_bad_root_abort(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      type(capnp_message_t), target :: reply
      type(message_t) :: msg
      type(exception_t) :: ex
      character(len=:), allocatable :: reason, want
      integer(int8), allocatable :: frame(:)
      logical :: ready
      integer :: fd, e, k
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      mix%inner => made%rpc
      srv => mix%rpc
      do k = 1, 8
         select case (k)
         case (1)
            frame = hexbytes('000000000200000001000000170000000000000000000000')
            want = 'expected ref->kind() == WirePointer::STRUCT [1 == 0]; Schema mismatch: ' // &
                   'Message contains non-struct pointer where struct pointerwas expected.'
         case (2)
            frame = hexbytes('00000000010000005000000001000100')
            want = 'expected boundsCheck(segment, ptr, ref->structRef.wordSize()); ' // &
                   'Message contained out-of-bounds struct pointer. This usually indicates ' // &
                   'that the input data was corrupted, used a different encoding than ' // &
                   'specified (e.g. packed vs. non-packed), or was not a Cap''n Proto ' // &
                   'message to begin with. Note that this error is NOT due to a schema ' // &
                   'mismatch; the input is invalid regardless of schema.'
         case (3)
            frame = hexbytes('0000000000000000')
            want = 'expected segment != nullptr && segment->checkObject(' // &
                   'segment->getStartPtr(), ONE * WORDS); Message did not contain a root pointer.'
         case (4)
            frame = hexbytes('0000000002000000010000000c0000000000000000000000')
            want = 'expected ref->kind() == WirePointer::STRUCT [1 == 0]; Schema mismatch: ' // &
                   'Message contains non-struct pointer where struct pointerwas expected.'
         case (5)
            frame = hexbytes('00000000010000000300000000000000')
            want = 'expected ref->kind() == WirePointer::STRUCT [3 == 0]; Schema mismatch: ' // &
                   'Message contains non-struct pointer where struct pointerwas expected.'
         case (6)
            frame = hexbytes('010000000100000003000000000000000600000001000000' // &
                             '120000000100000001000000000000000000000000000000')
            want = 'expected ref->kind() == WirePointer::STRUCT [1 == 0]; Schema mismatch: ' // &
                   'Message contains non-struct pointer where struct pointerwas expected.'
         case (7)
            frame = hexbytes('00000000010000000000000000000000')
            want = 'Peer did not implement required RPC message type.'
         case default
            frame = hexbytes('0000000001000000fcffffff00000000')
            want = 'Peer did not implement required RPC message type.'
         end select
         call open_peer(conn, fd, srv)
         call px_send_all(fd, frame, e)
         call rpc_pump_once(conn, e)
         call px_poll_in(fd, 200, ready, e)
         if (.not. ready) then
            call check(error, .false., 'bad-root: no Abort for case '//itoa(int(k, int64)))
            call close_peer(conn, fd)
            return
         end if
         call rpc_recv_message(fd, reply, e)
         msg = message_read_root(reply, e)
         call check(error, e == CAPNP_OK .and. message_which(msg) == MESSAGE_ABORT_TAG, &
                    'bad-root: expected Abort frame for case '//itoa(int(k, int64)))
         if (.not. allocated(error)) then
            ex = message_abort_get(msg, e)
            call exception_reason_get(ex, reason, e)
            call check(error, exception_type_get(ex) == EXCEPTION_TYPE_FAILED_E .and. &
                       reason == want .and. .not. rpc_conn_alive(conn), &
                       'bad-root: got '//reason)
         end if
         call capnp_message_free(reply)
         call close_peer(conn, fd)
         if (allocated(error)) return
      end do
   end subroutine t_bad_root_abort

   !> A Call that reuses an answered question id gets the Return the
   !> discarded call context sends, then the Abort: canceled for a
   !> caller, resultsSentElsewhere for sendResultsTo.yourself, and none
   !> for onlyPromisePipeline. Expected frames are from the TwoPartyServer
   !> of C++ 1.6.1 given bootstrap(0) then Call(0) on promisedAnswer(0),
   !> sent with the raw-session code of the differential harness.
   subroutine t_dup_question_call(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(call_t) :: c
      type(message_target_t) :: tgt
      type(promised_answer_t) :: pa
      character(len=:), allocatable :: got
      integer :: fd, e, k
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      mix%inner => made%rpc
      srv => mix%rpc
      do k = 1, 3
         call open_peer(conn, fd, srv)
         call capnp_message_init_builder(m, e)
         msg = message_new_root(m, e)
         c = message_call_init(msg, e)
         call call_question_id_set(c, 0_int64, e)
         call call_interface_id_set(c, ECHO_IFACE, e)
         call call_method_id_set(c, 0_int32, e)
         if (k == 2) call call_send_results_to_yourself_set(c, e)
         if (k == 3) call call_only_promise_pipeline_set(c, .true., e)
         tgt = call_target_init(c, e)
         pa = message_target_promised_answer_init(tgt, e)
         call promised_answer_question_id_set(pa, 0_int64, e)
         call payload_content_set(call_params_init(c, e), capnp_new_struct(m, 1, 0, e), e)
         call rpc_send_message(fd, m, e)
         call capnp_message_free(m)
         call rpc_pump_once(conn, e)
         got = drain(fd)
         call check(error, got == dup_want(k) .and. .not. rpc_conn_alive(conn), &
                    'dup-question-call: case '//itoa(int(k, int64))//' got '//got// &
                    ' (expected '//dup_want(k)//')')
         call close_peer(conn, fd)
         if (allocated(error)) return
      end do
   contains
      ! Convert to SIMPLE once gfortran, flang and LFortran support it.
      function dup_want(i) result(s)
         integer, intent(in) :: i
         character(len=:), allocatable :: s
         select case (i)
         case (1)
            s = 'RET 0 can | ABORT'
         case (2)
            s = 'RET 0 else | ABORT'
         case default
            s = 'ABORT'
         end select
      end function dup_want
   end subroutine t_dup_question_call

   !> A server keeps a parameter capability that the caller still holds
   !> as the promise of its bootstrap answer (receiverAnswer(0, [])) and
   !> returns it. The C++ 1.6.1 cpeer server answers that Call with
   !> Return(1, capTable [senderHosted 0]), captured by logging the frames
   !> between the 1.6.1 cpeer client and server for the harness script
   !> 'echo:0:0 base:0'.
   subroutine t_keep_receiver_answer(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(call_t) :: c
      type(message_target_t) :: tgt
      type(promised_answer_t) :: pa
      type(payload_t) :: params
      type(capnp_ptr_t) :: s, ctab, ops
      type(cap_descriptor_t) :: cd
      character(len=:), allocatable :: got
      integer :: fd, e
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      mix%inner => made%rpc
      mix%conn => conn
      srv => mix%rpc
      call open_peer(conn, fd, srv)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      c = message_call_init(msg, e)
      call call_question_id_set(c, 1_int64, e)
      call call_interface_id_set(c, ECHO_IFACE, e)
      call call_method_id_set(c, 6_int32, e)
      tgt = call_target_init(c, e)
      pa = message_target_promised_answer_init(tgt, e)
      call promised_answer_question_id_set(pa, 0_int64, e)
      ops = promised_answer_transform_init(pa, 0_int64, e)
      params = call_params_init(c, e)
      s = capnp_new_struct(m, 0, 1, e)
      call capnp_setp(s, 0, rpc_make_cap_ptr(m, 0), e)
      call payload_content_set(params, s, e)
      ctab = payload_cap_table_init(params, 1_int64, e)
      cd%p = capnp_list_get_struct(ctab, 0, e)
      pa = cap_descriptor_receiver_answer_init(cd, e)
      call promised_answer_question_id_set(pa, 0_int64, e)
      ops = promised_answer_transform_init(pa, 0_int64, e)
      call rpc_send_message(fd, m, e)
      call capnp_message_free(m)
      call rpc_pump_once(conn, e)
      got = drain(fd)
      call check(error, got == 'RET 1 res [sh0]' .and. rpc_conn_alive(conn), &
                 'keep-receiver-answer: got '//got//' (expected RET 1 res [sh0])')
      call close_peer(conn, fd)
   end subroutine t_keep_receiver_answer

   !> Return for question `q` with an exception of wire type `etype`.
   subroutine wret_exc(fd, q, etype, reason)
      integer, intent(in) :: fd, etype
      integer(int64), intent(in) :: q
      character(len=*), intent(in) :: reason
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(return_t) :: r
      type(exception_t) :: ex
      integer :: e
      call bind_echo_srv_t(made)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      r = message_return_init(msg, e)
      call return_answer_id_set(r, q, e)
      call return_release_param_caps_set(r, .false., e)
      ex = return_exception_init(r, e)
      call exception_type_set(ex, etype, e)
      call exception_reason_set(ex, reason, e)
      call rpc_send_message(fd, m, e)
      call capnp_message_free(m)
   end subroutine wret_exc

   !> The next frame: "RET <id> exc" or "ABORT" with the exception type
   !> and reason, or '' and type -1 for anything else.
   subroutine wexc(fd, txt, etype, reason)
      integer, intent(in) :: fd
      character(len=:), allocatable, intent(out) :: txt, reason
      integer, intent(out) :: etype
      type(capnp_message_t), target :: reply
      type(message_t) :: msg
      type(return_t) :: r
      type(exception_t) :: ex
      logical :: ready
      integer :: e
      call bind_echo_srv_t(made)
      txt = ''
      reason = ''
      etype = -1
      call px_poll_in(fd, 200, ready, e)
      if (e /= CAPNP_OK .or. .not. ready) return
      call rpc_recv_message(fd, reply, e)
      if (e /= CAPNP_OK) return
      msg = message_read_root(reply, e)
      if (e == CAPNP_OK) then
         select case (message_which(msg))
         case (MESSAGE_RETURN_TAG)
            r = message_return_get(msg, e)
            if (return_which(r) == RETURN_EXCEPTION_TAG) then
               txt = 'RET '//itoa(return_answer_id_get(r))//' exc'
               ex = return_exception_get(r, e)
            end if
         case (MESSAGE_ABORT_TAG)
            txt = 'ABORT'
            ex = message_abort_get(msg, e)
         end select
         if (len(txt) > 0 .and. e == CAPNP_OK) then
            etype = exception_type_get(ex)
            call exception_reason_get(ex, reason, e)
            if (.not. allocated(reason)) reason = ''
         end if
      end if
      call capnp_message_free(reply)
   end subroutine wexc

   !> An exception Return on a Persistent.save question reports a wire
   !> type outside 0..3 as failed, through rpc_persistent_save_wait and
   !> rpc_result_content. A C++ 1.6.1 client reads types 4, 7, 9, 32768
   !> and 65535 as failed and keeps 0..3.
   subroutine t_clamp_result_type(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      type(rpc_cap_t) :: boot
      type(capnp_message_t), target :: m
      type(capnp_ptr_t) :: ref, content
      character(len=:), allocatable :: a
      integer(int64) :: qs, k
      integer :: fa, fd, e, err, t1, t2, i
      integer, parameter :: ncase = 9
      integer, parameter :: raw(ncase) = [0, 1, 2, 3, 4, 7, 9, 32768, 65535]
      integer, parameter :: want(ncase) = [0, 1, 2, 3, 0, 0, 0, 0, 0]
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      srv => mix%rpc
      do i = 1, ncase
         call px_socketpair(fa, fd, e)
         call rpc_conn_init(conn, fa, srv)
         call rpc_bootstrap_send(conn, boot, e)
         a = wtext(fd)
         call rpc_persistent_save_begin(conn, boot, m, qid=qs, err=e)
         call rpc_call_send(conn, m, e)
         a = wtext(fd, k)
         call wret_exc(fd, qs, raw(i), 'boom')
         call rpc_persistent_save_wait(conn, qs, ref, err, t1)
         call check(error, err == RPC_ERR_EXCEPTION .and. t1 == want(i) .and. &
                    conn%abort_reason == 'boom', 'clamp save_wait raw='//itoa(int(raw(i), int64))// &
                    ': got err='//itoa(int(err, int64))//' type='//itoa(int(t1, int64)))
         if (.not. allocated(error)) then
            call rpc_result_content(conn, qs, content, err, t2)
            call check(error, k == qs .and. err == RPC_ERR_EXCEPTION .and. t2 == want(i), &
                       'clamp result_content raw='//itoa(int(raw(i), int64))// &
                       ': got type='//itoa(int(t2, int64)))
         end if
         call close_peer(conn, fd)
         if (allocated(error)) return
      end do
   end subroutine t_clamp_result_type

   !> A noPromisePipelining call forwarded to the peer as a plain call
   !> gets an exception Return of wire type `raw`. C++ 1.6.1 sends Finish,
   !> then Return(exception) with types 0..3 kept and others as failed.
   subroutine t_clamp_fwd_return_type(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      character(len=:), allocatable :: a, b, c, why, rest
      integer(int64) :: k
      integer :: fd, e, i, t
      integer, parameter :: ncase = 9
      integer, parameter :: raw(ncase) = [0, 1, 2, 3, 4, 7, 9, 32768, 65535]
      integer, parameter :: want(ncase) = [0, 1, 2, 3, 0, 0, 0, 0, 0]
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      srv => mix%rpc
      do i = 1, ncase
         call open_peer(conn, fd, srv)
         call wcall(fd, 1_int64, 5, -1_int64, NOCAPS, NOIDS)
         a = step(conn, fd, 1)
         call wcall(fd, 3_int64, 0, 1_int64, NOCAPS, NOIDS, npp=.true.)
         call rpc_pump_once(conn, e)
         a = wtext(fd, k)
         call wret_exc(fd, k, raw(i), 'boom')
         call rpc_pump_once(conn, e)
         b = wtext(fd)
         call wexc(fd, c, t, why)
         rest = drain(fd)
         call check(error, k >= 0_int64 .and. b == 'FIN '//itoa(k)//' F' .and. c == 'RET 3 exc' .and. &
                    t == want(i) .and. why == 'remote exception: boom' .and. rest == '', &
                    'clamp fwd raw='//itoa(int(raw(i), int64))//': got '//b//' / '//c// &
                    ' type='//itoa(int(t, int64))//' '//why//' / '//rest)
         call close_peer(conn, fd)
         if (allocated(error)) return
      end do
   end subroutine t_clamp_fwd_return_type

   !> A pipelined call on an answer that failed with exception type `raw`
   !> is answered with that exception, its type outside 0..3 as failed,
   !> as rpc.c++ toException reads it.
   subroutine t_clamp_pipeline_type(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      character(len=:), allocatable :: a, c, why
      integer :: fd, e, i, t
      integer, parameter :: ncase = 9
      integer, parameter :: raw(ncase) = [0, 1, 2, 3, 4, 7, 9, 32768, 65535]
      integer, parameter :: want(ncase) = [0, 1, 2, 3, 0, 0, 0, 0, 0]
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      srv => mix%rpc
      do i = 1, ncase
         call open_peer(conn, fd, srv)
         call wcall(fd, 2_int64, 7, -1_int64, NOCAPS, NOIDS)
         a = step(conn, fd, 1)
         call rpc_deferred_return(conn, 2_int64, e, failed=.true., reason='boom', exc_type=raw(i))
         a = drain(fd)
         call wcall(fd, 5_int64, 0, 2_int64, NOCAPS, NOIDS)
         call rpc_pump_once(conn, e)
         call wexc(fd, c, t, why)
         call check(error, c == 'RET 5 exc' .and. t == want(i) .and. index(why, 'boom') > 0, &
                    'clamp pipeline raw='//itoa(int(raw(i), int64))//': got '//c// &
                    ' type='//itoa(int(t, int64))//' '//why)
         call close_peer(conn, fd)
         if (allocated(error)) return
      end do
   end subroutine t_clamp_pipeline_type

   !> A Disembargo on an answer that failed with exception type `raw`
   !> aborts with that exception, its type outside 0..3 as failed, as
   !> C++ 1.6.1 does for 7 and 65535.
   subroutine t_clamp_disembargo_type(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      character(len=:), allocatable :: a, c, why
      integer :: fd, e, i, t
      integer, parameter :: ncase = 9
      integer, parameter :: raw(ncase) = [0, 1, 2, 3, 4, 7, 9, 32768, 65535]
      integer, parameter :: want(ncase) = [0, 1, 2, 3, 0, 0, 0, 0, 0]
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      srv => mix%rpc
      do i = 1, ncase
         call open_peer(conn, fd, srv)
         call wcall(fd, 2_int64, 7, -1_int64, NOCAPS, NOIDS)
         a = step(conn, fd, 1)
         call rpc_deferred_return(conn, 2_int64, e, failed=.true., reason='boom', exc_type=raw(i))
         a = drain(fd)
         call wdis(fd, 2_int64, 556_int64)
         call rpc_pump_once(conn, e)
         call wexc(fd, c, t, why)
         call check(error, c == 'ABORT' .and. t == want(i) .and. index(why, 'boom') > 0 .and. &
                    .not. rpc_conn_alive(conn), &
                    'clamp disembargo raw='//itoa(int(raw(i), int64))//': got '//c// &
                    ' type='//itoa(int(t, int64))//' '//why)
         call close_peer(conn, fd)
         if (allocated(error)) return
      end do
   end subroutine t_clamp_disembargo_type

   function hexbytes(hex) result(b)
      character(len=*), intent(in) :: hex
      integer(int8), allocatable :: b(:)
      integer :: i, v
      call bind_echo_srv_t(made)
      allocate (b(len(hex)/2))
      do i = 1, size(b)
         read (hex(2*i - 1:2*i), '(z2)') v
         b(i) = int(merge(v - 256, v, v > 127), int8)
      end do
   end function hexbytes

   function itoa(i) result(s)
      integer(int64), intent(in) :: i
      character(len=:), allocatable :: s
      character(len=24) :: buf
      call bind_echo_srv_t(made)
      write (buf, '(i0)') i
      s = trim(buf)
   end function itoa

   !> Kept-capability cases. Each expectation comes from the C++ 1.6.1
   !> probe in which the C++ server keeps the parameter capability and
   !> calls it later; here the test calls the kept cap with kp_get.

   !> receiverAnswer(0, []) on the bootstrap answer. After the peer's
   !> Finish and Release of export 0 the kept cap still answers, and the
   !> next new export takes id 0 (C++ 1.6.1: RET 5 res [sh0]).
   subroutine t_kp_ra_boot_release(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      character(len=:), allocatable :: a, b, c, d
      integer(int64) :: g1, g2, g3, g4
      integer :: fd, e, e2
      call kp_open(conn, fd)
      call kp_call(fd, 1_int64, 0_int64, 4, 200_int64)
      a = step(conn, fd, 1)
      call kp_call(fd, 2_int64, 1_int64, 1, 0_int64, 'ra', 0_int64, kp_no_ops)
      b = step(conn, fd, 1)
      g1 = kp_get(conn, kp_kept(0))
      call wfin(fd, 0_int64, .false.)
      call wrel(fd, 0_int64, 1_int64)
      c = step(conn, fd, 2)
      g2 = kp_get(conn, kp_kept(0))
      call kp_call(fd, 5_int64, 1_int64, 4, 300_int64)
      d = step(conn, fd, 1)
      g3 = kp_get(conn, kp_kept(0))
      call rpc_release_send(conn, kp_kept(0), e)
      call rpc_release_send(conn, kp_kept(0), e2)
      g4 = kp_get(conn, kp_kept(0))
      call check(error, a == 'RET 1 res [sh1]' .and. b == 'RET 2 res []' .and. c == '' .and. &
                 d == 'RET 5 res [sh0]' .and. g1 == 100 .and. g2 == 100 .and. g3 == 100 .and. &
                 g4 == -1 .and. e == CAPNP_OK .and. e2 == CAPNP_OK .and. &
                 count(conn%exports%used) == 2 .and. conn%exports(0)%refcount == 1 .and. &
                 conn%exports(1)%refcount == 1 .and. rpc_conn_alive(conn), &
                 'kept ra bootstrap: got '//a//' / '//b//' / '//c//' / '//d//' / '// &
                 itoa(g1)//' '//itoa(g2)//' '//itoa(g3)//' '//itoa(g4))
      call kp_close(conn, fd)
   end subroutine t_kp_ra_boot_release

   !> rpc_release_send of a kept cap, twice, leaves the peer's ref on
   !> export 0: after Finish(0) a call on it still answers (C++ 1.6.1:
   !> RET 3 res n=100, then RET 4 res [sh1]).
   subroutine t_kp_ra_boot_drop(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(rpc_cap_t) :: copy
      character(len=:), allocatable :: a, b, c, d
      integer :: fd, e, r1, r2
      call kp_open(conn, fd)
      call kp_call(fd, 1_int64, 0_int64, 1, 0_int64, 'ra', 0_int64, kp_no_ops)
      a = step(conn, fd, 1)
      copy = kp_kept(0)
      call rpc_release_send(conn, kp_kept(0), e)
      call rpc_release_send(conn, copy, e)
      r1 = conn%exports(0)%refcount
      call wfin(fd, 0_int64, .false.)
      b = step(conn, fd, 1)
      r2 = conn%exports(0)%refcount
      call kp_call(fd, 3_int64, 0_int64, 0, 0_int64)
      c = step(conn, fd, 1)
      call kp_call(fd, 4_int64, 0_int64, 4, 300_int64)
      d = step(conn, fd, 1)
      call check(error, a == 'RET 1 res []' .and. b == '' .and. c == 'RET 3 res []' .and. &
                 d == 'RET 4 res [sh1]' .and. r1 == 1 .and. r2 == 1 .and. rpc_conn_alive(conn), &
                 'kept release keeps wire ref: got '//a//' / '//b//' / '//c//' / '//d)
      call kp_close(conn, fd)
   end subroutine t_kp_ra_boot_drop

   !> Any transform on the bootstrap answer, a noop too, is refused, as
   !> C++ 1.6.1 breaks that cap ("Invalid pipeline transform."). On any
   !> other answer a noop is skipped (C++ 1.6.1: RET 3 res n=200).
   subroutine t_kp_noop(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      character(len=:), allocatable :: a, b, c
      integer(int64) :: g
      integer :: fd, e, kerr
      call kp_open(conn, fd)
      call kp_call(fd, 1_int64, 0_int64, 1, 0_int64, 'ra', 0_int64, [-1])
      a = step(conn, fd, 1)
      kerr = kp_keep_err
      call kp_call(fd, 2_int64, 0_int64, 4, 200_int64)
      b = step(conn, fd, 1)
      call kp_call(fd, 3_int64, 0_int64, 1, 1_int64, 'ra', 2_int64, [-1, 0, -1])
      c = step(conn, fd, 1)
      g = kp_get(conn, kp_kept(1))
      call rpc_release_send(conn, kp_kept(1), e)
      call check(error, a == 'RET 1 exc' .and. kerr == CAPNP_ERR_KIND .and. &
                 b == 'RET 2 res [sh1]' .and. c == 'RET 3 res []' .and. g == 200 .and. &
                 conn%exports(1)%used .and. conn%exports(1)%refcount == 1 .and. &
                 conn%nkept == 0, 'kept noop: got '//a//' / '//b//' / '//c//' / '//itoa(g))
      call kp_close(conn, fd)
   end subroutine t_kp_noop

   !> receiverAnswer on an onlyPromisePipeline answer (C++ 1.6.1:
   !> RET 3 res n=200, and again after Finish(1)).
   subroutine t_kp_opp(error)
      type(error_type), allocatable, intent(out) :: error
      call kp_local_results(error, 'opp')
   end subroutine t_kp_opp

   !> receiverAnswer on a sendResultsTo.yourself answer (C++ 1.6.1:
   !> RET 3 res n=200, and again after Finish(1)).
   subroutine t_kp_yourself(error)
      type(error_type), allocatable, intent(out) :: error
      call kp_local_results(error, 'yourself')
   end subroutine t_kp_yourself

   subroutine kp_local_results(error, hint)
      type(error_type), allocatable, intent(out) :: error
      character(len=*), intent(in) :: hint
      type(rpc_conn_t), target :: conn
      character(len=:), allocatable :: b
      integer(int64) :: g1, g2
      integer :: fd, e
      call kp_open(conn, fd)
      call kp_call(fd, 1_int64, 0_int64, 4, 200_int64, hint=hint)
      call rpc_pump_once(conn, e)
      call kp_call(fd, 2_int64, 0_int64, 1, 0_int64, 'ra', 1_int64, [0])
      call rpc_pump_once(conn, e)
      b = drain(fd)
      g1 = kp_get(conn, kp_kept(0))
      call wfin(fd, 1_int64, .true.)
      call rpc_pump_once(conn, e)
      g2 = kp_get(conn, kp_kept(0))
      call rpc_release_send(conn, kp_kept(0), e)
      call check(error, index(b, 'RET 2 res []') > 0 .and. g1 == 200 .and. g2 == 200 .and. &
                 count(conn%exports%used) == 1 .and. conn%nkept == 0 .and. rpc_conn_alive(conn), &
                 'kept '//hint//': got '//b//' / '//itoa(g1)//' '//itoa(g2))
      call kp_close(conn, fd)
   end subroutine kp_local_results

   !> receiverHosted export 1, then the peer's Release and Finish. The
   !> kept cap answers, and the next new export takes id 1 (C++ 1.6.1:
   !> RET 3 res n=200, RET 4 res [sh1]).
   subroutine t_kp_rh_release(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      character(len=:), allocatable :: a, b, c, d
      integer(int64) :: g1, g2
      integer :: fd, e
      call kp_open(conn, fd)
      call kp_call(fd, 1_int64, 0_int64, 4, 200_int64)
      a = step(conn, fd, 1)
      call kp_call(fd, 2_int64, 0_int64, 1, 0_int64, 'rh', 1_int64)
      b = step(conn, fd, 1)
      call wrel(fd, 1_int64, 1_int64)
      call wfin(fd, 1_int64, .false.)
      c = step(conn, fd, 2)
      g1 = kp_get(conn, kp_kept(0))
      call kp_call(fd, 4_int64, 0_int64, 4, 300_int64)
      d = step(conn, fd, 1)
      g2 = kp_get(conn, kp_kept(0))
      call rpc_release_send(conn, kp_kept(0), e)
      call check(error, a == 'RET 1 res [sh1]' .and. b == 'RET 2 res []' .and. c == '' .and. &
                 d == 'RET 4 res [sh1]' .and. g1 == 200 .and. g2 == 200 .and. &
                 count(conn%exports%used) == 2 .and. conn%nkept == 0, &
                 'kept rh after release: got '//a//' / '//b//' / '//c//' / '//d//' / '// &
                 itoa(g1)//' '//itoa(g2))
      call kp_close(conn, fd)
   end subroutine t_kp_rh_release

   !> The same export kept twice. Each release drops its own pin only, a
   !> repeated release does nothing, and the peer's ref is untouched
   !> (C++ 1.6.1: RET 5 res n=200, RET 7 res n=200, RET 8 res [sh1]).
   subroutine t_kp_twice(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(rpc_cap_t) :: copy
      character(len=:), allocatable :: a, b, c, d
      integer(int64) :: g
      integer :: fd, e, r1, r2
      call kp_open(conn, fd)
      call kp_call(fd, 1_int64, 0_int64, 4, 200_int64)
      a = step(conn, fd, 1)
      call kp_call(fd, 2_int64, 0_int64, 1, 0_int64, 'rh', 1_int64)
      call kp_call(fd, 3_int64, 0_int64, 1, 1_int64, 'rh', 1_int64)
      b = step(conn, fd, 2)
      copy = kp_kept(0)
      call rpc_release_send(conn, kp_kept(0), e)
      g = kp_get(conn, kp_kept(1))
      call rpc_release_send(conn, kp_kept(1), e)
      call rpc_release_send(conn, copy, e)
      r1 = conn%exports(1)%refcount
      call kp_call(fd, 7_int64, 1_int64, 0, 0_int64)
      c = step(conn, fd, 1)
      call wrel(fd, 1_int64, 1_int64)
      call rpc_pump_once(conn, e)
      r2 = conn%exports(1)%refcount
      call kp_call(fd, 8_int64, 0_int64, 4, 300_int64)
      d = step(conn, fd, 1)
      call check(error, a == 'RET 1 res [sh1]' .and. b == 'RET 2 res [] | RET 3 res []' .and. &
                 g == 200 .and. r1 == 1 .and. c == 'RET 7 res []' .and. r2 == 0 .and. &
                 d == 'RET 8 res [sh1]' .and. conn%nkept == 0, &
                 'kept twice: got '//a//' / '//b//' / '//c//' / '//d//' / '//itoa(g))
      call kp_close(conn, fd)
   end subroutine t_kp_twice

   !> A kept cap passed on as a result: the live export gains a ref.
   !> Once the peer releases it, the server is exported again under the
   !> freed id (C++ 1.6.1: RET 3 res [sh1], RET 4 res [sh1], RET 5 res
   !> n=200).
   subroutine t_kp_give(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      character(len=:), allocatable :: a, b, c, d, f
      integer(int64) :: g
      integer :: fd, e, r1, r2, r3
      logical :: used1
      call kp_open(conn, fd)
      call kp_call(fd, 1_int64, 0_int64, 4, 200_int64)
      a = step(conn, fd, 1)
      call kp_call(fd, 2_int64, 0_int64, 1, 0_int64, 'rh', 1_int64)
      call kp_call(fd, 3_int64, 0_int64, 4, 200_int64)
      b = step(conn, fd, 2)
      r1 = conn%exports(1)%refcount
      call wrel(fd, 1_int64, 2_int64)
      call wfin(fd, 1_int64, .false.)
      call wfin(fd, 3_int64, .false.)
      c = step(conn, fd, 3)
      used1 = conn%exports(1)%used
      r2 = conn%exports(1)%refcount
      call kp_call(fd, 4_int64, 0_int64, 4, 200_int64)
      d = step(conn, fd, 1)
      r3 = conn%exports(1)%refcount
      call kp_call(fd, 5_int64, 1_int64, 0, 0_int64)
      f = step(conn, fd, 1)
      g = kp_get(conn, kp_kept(0))
      call rpc_release_send(conn, kp_kept(0), e)
      call check(error, a == 'RET 1 res [sh1]' .and. b == 'RET 2 res [] | RET 3 res [sh1]' .and. &
                 r1 == 2 .and. c == '' .and. used1 .and. r2 == 0 .and. &
                 d == 'RET 4 res [sh1]' .and. r3 == 1 .and. f == 'RET 5 res []' .and. g == 200 .and. &
                 count(conn%exports%used) == 2 .and. conn%nkept == 0, &
                 'kept as result: got '//a//' / '//b//' / '//c//' / '//d//' / '//f//' / '//itoa(g))
      call kp_close(conn, fd)
   end subroutine t_kp_give

   !> A kept cap passed on as a call parameter to the peer: the live
   !> export gains a ref. After the peer released it the kept cap still
   !> answers and passing it again exports it under the freed id
   !> (C++ 1.6.1: CALL 0 I7 m1 [sh1] both times, RET n=200).
   subroutine t_kp_pass(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(rpc_cap_t) :: peer
      character(len=:), allocatable :: a, b, c
      integer(int64) :: g0, g, q1, q2
      integer :: fd, e, r1, r2, r3, r4
      call kp_open(conn, fd)
      call kp_call(fd, 1_int64, 0_int64, 4, 200_int64)
      a = step(conn, fd, 1)
      call kp_call(fd, 2_int64, 0_int64, 1, 0_int64, 'rh', 1_int64)
      a = a // ' | ' // step(conn, fd, 1)
      call rpc_bootstrap_send(conn, peer, e)
      b = drain(fd)
      q1 = kp_pass_child(conn, peer)
      b = drain(fd)
      r1 = conn%exports(1)%refcount
      call wret(fd, q1, .false.)
      call wrel(fd, 1_int64, 1_int64)
      call rpc_pump_once(conn, e)
      call rpc_pump_once(conn, e)
      r2 = conn%exports(1)%refcount
      call wrel(fd, 1_int64, 1_int64)
      call wfin(fd, 1_int64, .false.)
      c = step(conn, fd, 2)
      r3 = conn%exports(1)%refcount
      g0 = kp_get(conn, kp_kept(0))
      q2 = kp_pass_child(conn, peer)
      c = drain(fd)
      r4 = conn%exports(1)%refcount
      g = kp_get(conn, kp_kept(0))
      call rpc_release_send(conn, kp_kept(0), e)
      call check(error, a == 'RET 1 res [sh1] | RET 2 res []' .and. &
                 index(b, ' P0 c [sh1]') > 0 .and. index(c, ' P0 c [sh1]') > 0 .and. &
                 r1 == 2 .and. r2 == 1 .and. r3 == 0 .and. r4 == 1 .and. g0 == 200 .and. g == 200 .and. &
                 conn%nkept == 0 .and. q2 > q1, &
                 'kept as param: got '//a//' / '//b//' / '//c//' / '//itoa(g0)//' '//itoa(g))
      call kp_close(conn, fd)
   end subroutine t_kp_pass

   !> Closing the connection releases kept caps, so an owned server only
   !> a kept cap holds is freed there, once. Releasing the caps after the
   !> close does nothing. C++ shows nothing on the wire here.
   subroutine t_kp_close(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      character(len=:), allocatable :: a, b
      integer :: fd, e1, e2, freed_before, freed_close, nkept_close
      kp_freed = 0
      call kp_open(conn, fd)
      call kp_call(fd, 1_int64, 0_int64, 4, 400_int64)
      a = step(conn, fd, 1)
      call kp_call(fd, 2_int64, 0_int64, 1, 0_int64, 'rh', 1_int64)
      call kp_call(fd, 3_int64, 0_int64, 1, 1_int64, 'ra', 0_int64, kp_no_ops)
      b = step(conn, fd, 2)
      call wrel(fd, 1_int64, 1_int64)
      call wfin(fd, 1_int64, .false.)
      b = b // step(conn, fd, 2)
      freed_before = kp_freed
      call rpc_conn_close(conn)
      freed_close = kp_freed
      nkept_close = conn%nkept
      call rpc_release_send(conn, kp_kept(0), e1)
      call rpc_release_send(conn, kp_kept(1), e2)
      call check(error, a == 'RET 1 res [sh1]' .and. b == 'RET 2 res [] | RET 3 res []' .and. &
                 freed_before == 0 .and. freed_close == 1 .and. kp_freed == 1 .and. &
                 nkept_close == 0 .and. e1 == CAPNP_OK .and. e2 == CAPNP_OK .and. &
                 count(conn%exports%used) == 0, &
                 'kept then close: got '//a//' / '//b//' freed '//itoa(int(freed_before, int64))// &
                 ' '//itoa(int(freed_close, int64)))
      call px_close(fd)
      kp_conn => null()
   end subroutine t_kp_close

   !> A membrane export kept past the peer's Release: calls on the kept
   !> cap still pass the membrane, and releasing it frees the slot.
   subroutine t_kp_membrane(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      character(len=:), allocatable :: a, b
      integer(int64) :: g
      integer :: fd, e, kind1
      call kp_open(conn, fd)
      call kp_call(fd, 1_int64, 0_int64, 4, 600_int64)
      a = step(conn, fd, 1)
      kind1 = conn%exports(1)%srv%kind
      call kp_call(fd, 2_int64, 0_int64, 1, 0_int64, 'rh', 1_int64)
      b = step(conn, fd, 1)
      call wrel(fd, 1_int64, 1_int64)
      call wfin(fd, 1_int64, .false.)
      b = b // step(conn, fd, 2)
      kp_inbound = 0
      g = kp_get(conn, kp_kept(0))
      call rpc_release_send(conn, kp_kept(0), e)
      call check(error, a == 'RET 1 res [sh1]' .and. b == 'RET 2 res []' .and. &
                 kind1 == RPC_KIND_MEMBRANE .and. g == 200 .and. kp_inbound == 1 .and. &
                 count(conn%exports%used) == 1 .and. conn%nkept == 0, &
                 'kept membrane: got '//a//' / '//b//' / '//itoa(g))
      call kp_close(conn, fd)
   end subroutine t_kp_membrane

   !> receiverHosted naming the proxy export a forwarded receiverAnswer
   !> param made (as in fwd-ra-plain-pending) is CAPNP_ERR_KIND: C++
   !> 1.6.1 keeps that proxy and sends a call on it to the peer, which
   !> this vat does not do. The proxy's wire ref is untouched.
   subroutine t_kp_pipe_proxy(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(mix_srv_t), target :: mix
      type(rpc_server_t), pointer :: srv
      character(len=:), allocatable :: a, b, c
      integer(int64) :: k1, k2
      integer :: fd, e, kind1, r1
      call bind_echo_srv_t(made)
      call bind_mix_srv_t(mix)
      mix%conn => conn
      srv => mix%rpc
      call open_peer(conn, fd, srv)
      call wcall(fd, 1_int64, 5, -1_int64, NOCAPS, NOIDS)
      a = step(conn, fd, 1)
      call wcall(fd, 3_int64, 2, 1_int64, NOCAPS, NOIDS, yourself=.true.)
      call rpc_pump_once(conn, e)
      a = wtext(fd, k1)
      call wcall(fd, 5_int64, 0, 1_int64, ['ra'], [3_int64])
      call rpc_pump_once(conn, e)
      b = wtext(fd, k2)
      a = drain(fd)
      kind1 = conn%exports(1)%srv%kind
      r1 = conn%exports(1)%refcount
      call kp_call(fd, 7_int64, 0_int64, 6, 0_int64, 'rh', 1_int64)
      c = step(conn, fd, 1)
      call check(error, index(b, ' I4 y [sh1]') > 0 .and. kind1 == RPC_KIND_PIPE .and. &
                 c == 'RET 7 exc' .and. conn%exports(1)%refcount == r1 .and. &
                 conn%exports(1)%pins == 0 .and. conn%nkept == 0 .and. rpc_conn_alive(conn), &
                 'kept pipe proxy: got '//b//' / '//c)
      call close_peer(conn, fd)
   end subroutine t_kp_pipe_proxy

   !> A local call begun on a kept cap whose export the peer released,
   !> then kp_child2 exported into that call. The export moves the kept
   !> slot aside and takes its id, and the call still reaches kp_child.
   subroutine t_kp_local_call_move(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(capnp_message_t), target :: m
      type(payload_t) :: params
      type(capnp_ptr_t) :: s, content
      type(rpc_server_t), pointer :: srv
      character(len=:), allocatable :: a, b
      integer(int64) :: qid, n
      integer :: fd, e, e2, fe
      call kp_open(conn, fd)
      call kp_call(fd, 1_int64, 0_int64, 4, 200_int64)
      a = step(conn, fd, 1)
      call kp_call(fd, 2_int64, 0_int64, 1, 0_int64, 'rh', 1_int64)
      b = step(conn, fd, 1)
      call wrel(fd, 1_int64, 1_int64)
      call wfin(fd, 1_int64, .false.)
      b = b // step(conn, fd, 2)
      n = -1_int64
      call rpc_call_begin(conn, kp_kept(0), ECHO_IFACE, 0, m, params, qid, e)
      srv => kp_child2%rpc
      if (e == CAPNP_OK) call rpc_call_export_cap(conn, m, srv, e)
      e2 = e
      if (e == CAPNP_OK) s = capnp_new_struct(m, 1, 1, e)
      if (e == CAPNP_OK) call payload_content_set(params, s, e)
      if (e == CAPNP_OK) call rpc_call_send(conn, m, e)
      if (e == CAPNP_OK) call rpc_result_content(conn, qid, content, e)
      if (e == CAPNP_OK) n = capnp_get_i64(content, 0_int64)
      call rpc_finish_send(conn, qid, .true., fe)
      call rpc_release_send(conn, kp_kept(0), e)
      call check(error, e2 == CAPNP_OK .and. n == 200_int64, &
                 'kept local call across move: n='//itoa(n)//' export err '//itoa(int(e2, int64)))
      call kp_close(conn, fd)
   end subroutine t_kp_local_call_move

   !> Releasing a kept capability between rpc_call_begin and rpc_call_send
   !> must keep the target export pinned until send (or close/cancel), both
   !> without slot reuse (owned server) and with slot reuse.
   subroutine t_kp_release_before_send(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(capnp_message_t), target :: m, m2
      type(payload_t) :: params, params2
      type(capnp_ptr_t) :: s, content
      type(rpc_server_t), pointer :: srv
      character(len=:), allocatable :: a
      integer(int64) :: qid, qid2, n1, n2
      integer :: fd, e, e2, fe, f_before, f_after, f_ab_before, f_ab_close
      kp_freed = 0
      ! Part A: owned server released before send (no reuse) stays alive
      ! until send completes, and is freed immediately when send unpins it.
      call kp_open(conn, fd)
      call kp_call(fd, 1_int64, 0_int64, 4, 400_int64)
      a = step(conn, fd, 1)
      call kp_call(fd, 2_int64, 0_int64, 1, 0_int64, 'rh', 1_int64)
      a = a // step(conn, fd, 1)
      call wrel(fd, 1_int64, 1_int64)
      call wfin(fd, 1_int64, .false.)
      a = a // step(conn, fd, 2)
      n1 = -1_int64
      call rpc_call_begin(conn, kp_kept(0), ECHO_IFACE, 0, m, params, qid, e)
      call rpc_release_send(conn, kp_kept(0), fe)
      f_before = kp_freed
      if (e == CAPNP_OK) s = capnp_new_struct(m, 1, 1, e)
      if (e == CAPNP_OK) call payload_content_set(params, s, e)
      if (e == CAPNP_OK) call rpc_call_send(conn, m, e)
      if (e == CAPNP_OK) call rpc_result_content(conn, qid, content, e)
      if (e == CAPNP_OK) n1 = capnp_get_i64(content, 0_int64)
      call rpc_finish_send(conn, qid, .true., fe)
      f_after = kp_freed
      ! Abandoned begin on a second owned server is freed on rpc_conn_close.
      call kp_call(fd, 3_int64, 0_int64, 4, 400_int64)
      a = step(conn, fd, 1)
      call kp_call(fd, 4_int64, 0_int64, 1, 1_int64, 'rh', 1_int64)
      a = a // step(conn, fd, 1)
      call wrel(fd, 1_int64, 1_int64)
      call wfin(fd, 3_int64, .false.)
      a = a // step(conn, fd, 2)
      call rpc_call_begin(conn, kp_kept(1), ECHO_IFACE, 0, m2, params2, qid2, e2)
      call rpc_release_send(conn, kp_kept(1), fe)
      f_ab_before = kp_freed
      call capnp_message_free(m2)
      call kp_close(conn, fd)
      f_ab_close = kp_freed
      ! Part B: slot reuse between release and send must still dispatch to kp_child (200).
      call kp_open(conn, fd)
      call kp_call(fd, 1_int64, 0_int64, 4, 200_int64)
      a = step(conn, fd, 1)
      call kp_call(fd, 2_int64, 0_int64, 1, 0_int64, 'rh', 1_int64)
      a = a // step(conn, fd, 1)
      call wrel(fd, 1_int64, 1_int64)
      call wfin(fd, 1_int64, .false.)
      a = a // step(conn, fd, 2)
      n2 = -1_int64
      call rpc_call_begin(conn, kp_kept(0), ECHO_IFACE, 0, m, params, qid, e)
      call rpc_release_send(conn, kp_kept(0), fe)
      srv => kp_child2%rpc
      if (e == CAPNP_OK) call rpc_call_export_cap(conn, m, srv, e)
      if (e == CAPNP_OK) s = capnp_new_struct(m, 1, 1, e)
      if (e == CAPNP_OK) call payload_content_set(params, s, e)
      if (e == CAPNP_OK) call rpc_call_send(conn, m, e)
      if (e == CAPNP_OK) call rpc_result_content(conn, qid, content, e)
      if (e == CAPNP_OK) n2 = capnp_get_i64(content, 0_int64)
      call rpc_finish_send(conn, qid, .true., fe)
      call kp_close(conn, fd)
      call check(error, f_before == 0 .and. f_after == 1 .and. &
                 f_ab_before == 1 .and. f_ab_close == 2 .and. &
                 n1 == 400_int64 .and. n2 == 200_int64, &
                 'release before send: fb='//itoa(int(f_before, int64))// &
                 ' fa='//itoa(int(f_after, int64))// &
                 ' ab='//itoa(int(f_ab_before, int64))// &
                 ' ac='//itoa(int(f_ab_close, int64))// &
                 ' n1='//itoa(n1)//' n2='//itoa(n2))
   end subroutine t_kp_release_before_send

   !> A call begun on a kept capability that is then released and never
   !> sent drops its pin once, whether rpc_request_cancellation or
   !> rpc_finish_send ends it, and the owned server is freed then.
   subroutine t_kp_release_then_abandon(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(capnp_message_t), target :: m, m2
      type(payload_t) :: params, params2
      character(len=:), allocatable :: a
      integer(int64) :: qid, qid2
      integer :: fd, e, e2, ec, ef, fe, f0, f1, f2, f3, f4
      kp_freed = 0
      call kp_open(conn, fd)
      call kp_call(fd, 1_int64, 0_int64, 4, 400_int64)
      a = step(conn, fd, 1)
      call kp_call(fd, 2_int64, 0_int64, 1, 0_int64, 'rh', 1_int64)
      a = a // step(conn, fd, 1)
      call wrel(fd, 1_int64, 1_int64)
      call wfin(fd, 1_int64, .false.)
      a = a // step(conn, fd, 2)
      call rpc_call_begin(conn, kp_kept(0), ECHO_IFACE, 0, m, params, qid, e)
      call rpc_release_send(conn, kp_kept(0), fe)
      f0 = kp_freed
      call rpc_request_cancellation(conn, qid, ec)
      f1 = kp_freed
      call capnp_message_free(m)
      call kp_call(fd, 3_int64, 0_int64, 4, 400_int64)
      a = step(conn, fd, 1)
      call kp_call(fd, 4_int64, 0_int64, 1, 1_int64, 'rh', 1_int64)
      a = a // step(conn, fd, 1)
      call wrel(fd, 1_int64, 1_int64)
      call wfin(fd, 3_int64, .false.)
      a = a // step(conn, fd, 2)
      call rpc_call_begin(conn, kp_kept(1), ECHO_IFACE, 0, m2, params2, qid2, e2)
      call rpc_release_send(conn, kp_kept(1), fe)
      f2 = kp_freed
      call rpc_finish_send(conn, qid2, .true., ef)
      f3 = kp_freed
      call capnp_message_free(m2)
      call kp_close(conn, fd)
      f4 = kp_freed
      call check(error, e == CAPNP_OK .and. e2 == CAPNP_OK .and. ec == CAPNP_OK .and. &
                 ef == CAPNP_OK .and. f0 == 0 .and. f1 == 1 .and. f2 == 1 .and. &
                 f3 == 2 .and. f4 == 2, &
                 'release then abandon: f='//itoa(int(f0, int64))//itoa(int(f1, int64))// &
                 itoa(int(f2, int64))//itoa(int(f3, int64))//itoa(int(f4, int64)))
   end subroutine t_kp_release_then_abandon

   !> A kept capability from connection A, released on connection B,
   !> leaves B's kept capability alone: tokens are unique across
   !> connections.
   subroutine t_kp_token_cross_conn(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: ca, cb
      type(rpc_cap_t) :: capa
      character(len=:), allocatable :: a
      integer(int64) :: gb
      integer :: fa, fb, e, nkb
      call kp_open(ca, fa)
      call kp_call(fa, 1_int64, 0_int64, 4, 200_int64)
      a = step(ca, fa, 1)
      call kp_call(fa, 2_int64, 0_int64, 1, 0_int64, 'rh', 1_int64)
      a = step(ca, fa, 1)
      capa = kp_kept(0)
      call kp_open(cb, fb)
      call kp_call(fb, 1_int64, 0_int64, 4, 300_int64)
      a = step(cb, fb, 1)
      call kp_call(fb, 2_int64, 0_int64, 1, 0_int64, 'rh', 1_int64)
      a = step(cb, fb, 1)
      call rpc_release_send(cb, capa, e)
      nkb = cb%nkept
      gb = kp_get(cb, kp_kept(0))
      call check(error, nkb == 1 .and. gb == 300_int64, &
                 'cross conn: B nkept '//itoa(int(nkb, int64))//' B get '//itoa(gb))
      call rpc_release_send(cb, kp_kept(0), e)
      call rpc_release_send(ca, capa, e)
      call kp_close(cb, fb)
      kp_conn => ca
      call kp_close(ca, fa)
   end subroutine t_kp_token_cross_conn

   subroutine kp_redir_raw(raw, interface_id, method_id, server, cap)
      type(c_ptr), intent(in) :: raw
      integer(int64), intent(in) :: interface_id
      integer, intent(in) :: method_id
      type(rpc_held_t), intent(inout) :: server
      type(rpc_cap_t), intent(inout) :: cap
      associate (unused_raw => raw, unused_iface => interface_id, unused_method => method_id)
      end associate
      call held_clear(server)
      cap = kp_kept(0)
   end subroutine kp_redir_raw

   !> A membrane redirect to a kept cap whose export moved aside when
   !> kp_child2 took its id reaches kp_child (200), not kp_child2 (300).
   subroutine t_kp_mem_redirect(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(rpc_cap_t) :: wrapped
      character(len=:), allocatable :: a, d
      integer(int64) :: g
      integer :: fd, e
      call kp_open(conn, fd)
      call rpc_policy_bind(kp_rpol, inbound=kp_pol_in_raw, outbound=kp_pol_in_raw, &
                           in_redir=kp_redir_raw, out_redir=kp_redir_raw)
      call kp_call(fd, 1_int64, 0_int64, 4, 200_int64)
      a = step(conn, fd, 1)
      call kp_call(fd, 2_int64, 0_int64, 1, 0_int64, 'rh', 1_int64)
      a = a // step(conn, fd, 1)
      call wrel(fd, 1_int64, 1_int64)
      call wfin(fd, 1_int64, .false.)
      a = a // step(conn, fd, 2)
      call kp_call(fd, 4_int64, 0_int64, 4, 300_int64)
      d = step(conn, fd, 1)
      wrapped = rpc_membrane_cap(kp_kept(1), kp_rpol)
      wrapped%kind = RPC_CAP_IMPORT
      wrapped%id = 0_int64
      g = kp_get(conn, wrapped)
      call rpc_release_send(conn, kp_kept(0), e)
      call check(error, d == 'RET 4 res [sh1]' .and. g == 200_int64, &
                 'kept membrane redirect: '//d//' g '//itoa(g))
      call kp_close(conn, fd)
   end subroutine t_kp_mem_redirect

   !> A receiverHosted entry naming an export whose wire refcount already
   !> dropped to 0 (pinned only by a kept cap or an unfinished answer, or
   !> moved aside to an internal slot) is CAPNP_ERR_KIND, as C++ 1.6.1
   !> rejects it with "invalid 'receiverHosted' export ID".
   subroutine t_kp_rh_released_forged(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      character(len=:), allocatable :: a, b, c, d, f
      integer :: fd, e, e_rel, e_moved, e_ans, moved_id
      call kp_open(conn, fd)
      call kp_call(fd, 1_int64, 0_int64, 4, 200_int64)
      a = step(conn, fd, 1)
      call kp_call(fd, 2_int64, 0_int64, 1, 0_int64, 'rh', 1_int64)
      a = a // ' | ' // step(conn, fd, 1)
      call wrel(fd, 1_int64, 1_int64)
      call wfin(fd, 1_int64, .false.)
      b = step(conn, fd, 2)
      ! Before any move, slot 1 has refcount=0, kept_pins=1.
      call kp_call(fd, 3_int64, 0_int64, 1, 1_int64, 'rh', 1_int64)
      b = step(conn, fd, 1)
      e_rel = kp_keep_err
      ! Reusing id 1 moves kp_child aside to the highest free slot.
      call kp_call(fd, 4_int64, 0_int64, 4, 300_int64)
      c = step(conn, fd, 1)
      moved_id = size(conn%exports) - 1
      call kp_call(fd, 5_int64, 0_int64, 1, 2_int64, 'rh', int(moved_id, int64))
      d = step(conn, fd, 1)
      e_moved = kp_keep_err
      ! Answer 4 still pins id 1; Release(1, 1) leaves refcount=0, answer_pins=1.
      call wrel(fd, 1_int64, 1_int64)
      call rpc_pump_once(conn, e)
      call kp_call(fd, 6_int64, 0_int64, 1, 3_int64, 'rh', 1_int64)
      f = step(conn, fd, 1)
      e_ans = kp_keep_err
      call rpc_release_send(conn, kp_kept(0), e)
      call check(error, b == 'RET 3 exc' .and. e_rel == CAPNP_ERR_KIND .and. &
                 c == 'RET 4 res [sh1]' .and. d == 'RET 5 exc' .and. &
                 e_moved == CAPNP_ERR_KIND .and. f == 'RET 6 exc' .and. &
                 e_ans == CAPNP_ERR_KIND .and. conn%nkept == 0, &
                 'kept rh released/forged: got '//b//' / '//c//' / '//d//' / '//f)
      call kp_close(conn, fd)
   end subroutine t_kp_rh_released_forged

   subroutine kp_redir_same_raw(raw, interface_id, method_id, server, cap)
      type(c_ptr), intent(in) :: raw
      integer(int64), intent(in) :: interface_id
      integer, intent(in) :: method_id
      type(rpc_held_t), intent(inout) :: server
      type(rpc_cap_t), intent(inout) :: cap
      associate (unused_raw => raw, unused_iface => interface_id, unused_method => method_id)
      end associate
      call held_clear(server)
      cap = rpc_membrane_cap(kp_kept(1), kp_rpol)
   end subroutine kp_redir_same_raw

   !> Redirecting rpc_membrane_cap(kept_A, M) to rpc_membrane_cap(kept_B, M)
   !> when kept_A and kept_B share the same stale cap%id must follow the
   !> redirect to kept_B (300) rather than exiting early on kept_A (200).
   subroutine t_kp_mem_redirect_same_id(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(rpc_cap_t) :: wrapped
      character(len=:), allocatable :: a, d
      integer(int64) :: g
      integer :: fd, e
      call kp_open(conn, fd)
      call rpc_policy_bind(kp_rpol, inbound=kp_pol_in_raw, outbound=kp_pol_in_raw, &
                           in_redir=kp_redir_same_raw, out_redir=kp_redir_same_raw)
      ! Export kp_child (200) at id 1, keep as kp_kept(0), release id 1.
      call kp_call(fd, 1_int64, 0_int64, 4, 200_int64)
      a = step(conn, fd, 1)
      call kp_call(fd, 2_int64, 0_int64, 1, 0_int64, 'rh', 1_int64)
      a = a // step(conn, fd, 1)
      call wrel(fd, 1_int64, 1_int64)
      call wfin(fd, 1_int64, .false.)
      a = a // step(conn, fd, 2)
      ! Export kp_child2 (300) reusing id 1, keep as kp_kept(1).
      call kp_call(fd, 4_int64, 0_int64, 4, 300_int64)
      d = step(conn, fd, 1)
      call kp_call(fd, 5_int64, 0_int64, 1, 1_int64, 'rh', 1_int64)
      a = a // step(conn, fd, 1)
      ! Both kp_kept(0) and kp_kept(1) carry stale cap%id == 1.
      wrapped = rpc_membrane_cap(kp_kept(0), kp_rpol)
      g = kp_get(conn, wrapped)
      call rpc_release_send(conn, kp_kept(0), e)
      call rpc_release_send(conn, kp_kept(1), e)
      call check(error, d == 'RET 4 res [sh1]' .and. g == 300_int64, &
                 'same-id membrane redirect: '//d//' g '//itoa(g))
      call kp_close(conn, fd)
   end subroutine t_kp_mem_redirect_same_id

   !> A Resolve to receiverAnswer on our answer 1 reaches the cap that
   !> answer returned (rpc.c++ 1616-1636), even after the peer released
   !> that export and its id went to kp_child2 (300).
   subroutine t_kp_ra_resolve_moved(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      type(rpc_cap_t) :: cap
      character(len=:), allocatable :: a, b, c
      integer(int64) :: k, qb, g
      integer :: fd, e
      call kp_open(conn, fd)
      call kp_call(fd, 1_int64, 0_int64, 4, 200_int64)
      a = step(conn, fd, 1)
      call wrel(fd, 1_int64, 1_int64)
      call kp_call(fd, 2_int64, 0_int64, 4, 300_int64)
      b = step(conn, fd, 2)
      call rpc_bootstrap_send(conn, cap, e)
      qb = cap%id
      c = wtext(fd, k)
      call wret(fd, qb, .false., 9_int64, promise=.true.)
      call rpc_pump_once(conn, e)
      call rpc_result_cap(conn, qb, [0], cap, e)
      call wres(fd, 9_int64, 'ra', 1_int64)
      c = step(conn, fd, 1)
      g = kp_get(conn, cap)
      call check(error, a == 'RET 1 res [sh1]' .and. b == 'RET 2 res [sh1]' .and. &
                 c == 'REL 9 1' .and. g == 200_int64, &
                 'resolve ra after move: '//a//' / '//b//' / '//c//' g '//itoa(g))
      call kp_close(conn, fd)
   end subroutine t_kp_ra_resolve_moved

   !> The server pumps before it keeps receiverHosted 1, and meanwhile the
   !> peer Releases export 1 and kp_child2 takes id 1. C++ took the param
   !> cap when the Call arrived (rpc.c++ handleCall, receiveCap 1605), so
   !> the kept cap is kp_child (200).
   subroutine t_kp_rh_param_pump(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      character(len=:), allocatable :: a, b
      integer(int64) :: g
      integer :: fd
      call kp_open(conn, fd)
      call kp_call(fd, 1_int64, 0_int64, 4, 200_int64)
      a = step(conn, fd, 1)
      call wfin(fd, 1_int64, .false.)
      a = a // ' | ' // step(conn, fd, 1)
      call kp_call(fd, 2_int64, 0_int64, 5, 0_int64, 'rh', 1_int64)
      call wrel(fd, 1_int64, 1_int64)
      call kp_call(fd, 3_int64, 0_int64, 4, 300_int64)
      b = step(conn, fd, 1)
      g = kp_get(conn, kp_kept(0))
      call check(error, kp_keep_err == CAPNP_OK .and. g == 200_int64, &
                 'rh pump: '//a//' / '//b//' keep '//itoa(int(kp_keep_err, int64))//' g '//itoa(g))
      if (kp_keep_err == CAPNP_OK) call rpc_release_send(conn, kp_kept(0), kp_keep_err)
      call kp_close(conn, fd)
   end subroutine t_kp_rh_param_pump

   !> A pipelined call on deferred answer 2 carries receiverHosted 1 and
   !> queues. The peer then Releases export 1 and kp_child2 takes id 1.
   !> C++ took the param cap when the Call arrived, so the call keeps
   !> kp_child (200) once answer 2 returns.
   subroutine t_kp_rh_param_queued(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      character(len=:), allocatable :: a, b, c, d
      integer(int64) :: g
      integer :: fd, e
      logical :: handled
      call kp_open(conn, fd)
      call kp_call(fd, 1_int64, 0_int64, 4, 200_int64)
      a = step(conn, fd, 1)
      call wfin(fd, 1_int64, .false.)
      a = a // ' | ' // step(conn, fd, 1)
      call kp_call(fd, 2_int64, 0_int64, 6, 0_int64)
      b = step(conn, fd, 1)
      call kp_call_pa(fd, 3_int64, 2_int64, 1, 0_int64, 1_int64)
      b = b // ' | ' // step(conn, fd, 1)
      call wrel(fd, 1_int64, 1_int64)
      call kp_call(fd, 4_int64, 0_int64, 4, 300_int64)
      c = step(conn, fd, 2)
      call rpc_deferred_return(conn, 2_int64, e)
      call rpc_pump_poll(conn, 0, handled, e)
      d = drain(fd)
      g = kp_get(conn, kp_kept(0))
      call check(error, kp_keep_err == CAPNP_OK .and. g == 200_int64, &
                 'rh queued: '//a//' / '//b//' / '//c//' / '//d//' keep '// &
                 itoa(int(kp_keep_err, int64))//' g '//itoa(g))
      if (kp_keep_err == CAPNP_OK) call rpc_release_send(conn, kp_kept(0), kp_keep_err)
      call kp_close(conn, fd)
   end subroutine t_kp_rh_param_queued

   !> A deferred call's receiverHosted param holds an owned server the
   !> peer then Releases, as C++ params hold the server. The server goes
   !> when the call context does (Return and Finish), or on close for a
   !> call that never returns.
   subroutine t_rh_param_pin_lifetime(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      character(len=:), allocatable :: a
      integer :: fd, e, f0, f1, f2, f3
      kp_freed = 0
      call kp_open(conn, fd)
      call kp_call(fd, 1_int64, 0_int64, 4, 400_int64)
      a = step(conn, fd, 1)
      call wfin(fd, 1_int64, .false.)
      call kp_call(fd, 2_int64, 0_int64, 6, 0_int64, 'rh', 1_int64)
      call wrel(fd, 1_int64, 1_int64)
      a = step(conn, fd, 3)
      f0 = kp_freed
      call rpc_deferred_return(conn, 2_int64, e)
      call wfin(fd, 2_int64, .false.)
      a = step(conn, fd, 1)
      f1 = kp_freed
      call kp_call(fd, 3_int64, 0_int64, 4, 400_int64)
      a = step(conn, fd, 1)
      call wfin(fd, 3_int64, .false.)
      call kp_call(fd, 4_int64, 0_int64, 6, 0_int64, 'rh', 1_int64)
      call wrel(fd, 1_int64, 1_int64)
      a = step(conn, fd, 3)
      f2 = kp_freed
      call kp_close(conn, fd)
      f3 = kp_freed
      call check(error, f0 == 0 .and. f1 == 1 .and. f2 == 1 .and. f3 == 2, &
                 'rh param pin: f='//itoa(int(f0, int64))//itoa(int(f1, int64))// &
                 itoa(int(f2, int64))//itoa(int(f3, int64)))
   end subroutine t_rh_param_pin_lifetime

   !> kp_call with target promisedAnswer(aq, [0]) and cap 0 receiverHosted cid.
   subroutine kp_call_pa(fd, q, aq, method, n, cid)
      integer, intent(in) :: fd, method
      integer(int64), intent(in) :: q, aq, n, cid
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(call_t) :: c
      type(message_target_t) :: t
      type(payload_t) :: params
      type(promised_answer_t) :: pa
      type(capnp_ptr_t) :: s, ctab
      type(cap_descriptor_t) :: cd
      integer :: e
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      c = message_call_init(msg, e)
      call call_question_id_set(c, q, e)
      call call_interface_id_set(c, ECHO_IFACE, e)
      call call_method_id_set(c, int(method, int32), e)
      t = call_target_init(c, e)
      pa = message_target_promised_answer_init(t, e)
      call set_answer(pa, aq)
      params = call_params_init(c, e)
      s = capnp_new_struct(m, 1, 1, e)
      call capnp_set_i64(s, 0_int64, n, e)
      if (cid >= 0_int64) call capnp_setp(s, 0, rpc_make_cap_ptr(m, 0), e)
      call payload_content_set(params, s, e)
      if (cid >= 0_int64) then
         ctab = payload_cap_table_init(params, 1_int64, e)
         cd%p = capnp_list_get_struct(ctab, 0, e)
         call cap_descriptor_receiver_hosted_set(cd, cid, e)
      end if
      call rpc_send_message(fd, m, e)
      call capnp_message_free(m)
   end subroutine kp_call_pa

   !> 2 calls on the pipeline of deferred answer 2 queue. Answer 2 returns
   !> kp_child (200) at id 1; the first queued call pumps, which reads the
   !> peer's Release of id 1 and a call that exports kp_child2, so kp_child
   !> moves aside and kp_child2 takes id 1. The second queued call still
   !> reaches kp_child, as the C++ QueuedPipeline holds the answer's cap.
   subroutine t_queued_pipeline_moved(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: conn
      character(len=:), allocatable :: a, b
      integer(int64) :: n
      integer :: fd, e
      call kp_open(conn, fd)
      call kp_call(fd, 2_int64, 0_int64, 7, 0_int64)
      a = step(conn, fd, 1)
      call kp_call_pa(fd, 3_int64, 2_int64, 8, 0_int64, -1_int64)
      call kp_call_pa(fd, 4_int64, 2_int64, 0, 0_int64, -1_int64)
      a = a // step(conn, fd, 2)
      call wrel(fd, 1_int64, 1_int64)
      call kp_call(fd, 5_int64, 0_int64, 4, 300_int64)
      call rpc_deferred_return(conn, 2_int64, e)
      n = kp_ret_n(fd, 4_int64)
      b = drain(fd)
      call check(error, n == 200_int64, 'queued pipeline moved: '//a//' / n '//itoa(n)//' / '//b)
      call kp_close(conn, fd)
   end subroutine t_queued_pipeline_moved

   !> Read frames until the Return of `q`; its results' data word 0.
   function kp_ret_n(fd, q) result(n)
      integer, intent(in) :: fd
      integer(int64), intent(in) :: q
      integer(int64) :: n
      type(capnp_message_t), target :: reply
      type(message_t) :: msg
      type(return_t) :: r
      type(capnp_ptr_t) :: p
      logical :: ready
      integer :: i, e
      n = -1_int64
      do i = 1, 16
         call px_poll_in(fd, 200, ready, e)
         if (e /= CAPNP_OK .or. .not. ready) return
         call rpc_recv_message(fd, reply, e)
         if (e /= CAPNP_OK) return
         msg = message_read_root(reply, e)
         if (message_which(msg) == MESSAGE_RETURN_TAG) then
            r = message_return_get(msg, e)
            if (return_answer_id_get(r) == q) then
               if (return_which(r) == RETURN_RESULTS_TAG) then
                  p = payload_content_get(return_results_get(r, e), e)
                  if (e == CAPNP_OK) n = capnp_get_i64(p, 0_int64)
               else
                  n = -2_int64
               end if
               call capnp_message_free(reply)
               return
            end if
         end if
         call capnp_message_free(reply)
      end do
   end function kp_ret_n

   !> Open a connection whose bootstrap is kp_boot (base 100).
   subroutine kp_open(conn, fd)
      type(rpc_conn_t), intent(inout), target :: conn
      integer, intent(out) :: fd
      type(rpc_server_t), pointer :: srv
      call bind_echo_srv_t(made)
      call bind_kp_srv_t(kp_boot)
      call bind_kp_srv_t(kp_child)
      call bind_kp_srv_t(kp_child2)
      kp_boot%base = 100_int64
      kp_child%base = 200_int64
      kp_child2%base = 300_int64
      call rpc_policy_bind(kp_pol, inbound=kp_pol_in_raw, outbound=kp_pol_in_raw)
      srv => kp_child%rpc
      call rpc_membrane_server_init(kp_wrap, srv, kp_pol)
      kp_kept = rpc_cap_t()
      kp_keep_err = 0
      kp_conn => conn
      srv => kp_boot%rpc
      call open_peer(conn, fd, srv)
   end subroutine kp_open

   subroutine kp_close(conn, fd)
      type(rpc_conn_t), intent(inout), target :: conn
      integer, intent(in) :: fd
      call bind_echo_srv_t(made)
      call close_peer(conn, fd)
      kp_conn => null()
   end subroutine kp_close

   !> Call `method` on import `tgt` with params n and, for `ck` 'rh' or
   !> 'ra', capability 0 receiverHosted `cid` or receiverAnswer(`cid`,
   !> `ops`), where a negative op is a noop. `hint` is 'opp' or
   !> 'yourself'.
   subroutine kp_call(fd, q, tgt, method, n, ck, cid, ops, hint)
      integer, intent(in) :: fd, method
      integer(int64), intent(in) :: q, tgt, n
      character(len=*), intent(in), optional :: ck, hint
      integer(int64), intent(in), optional :: cid
      integer, intent(in), optional :: ops(:)
      type(capnp_message_t), target :: m
      type(message_t) :: msg
      type(call_t) :: c
      type(message_target_t) :: t
      type(payload_t) :: params
      type(promised_answer_t) :: pa
      type(promised_answer_op_t) :: op
      type(capnp_ptr_t) :: s, ctab, pops
      type(cap_descriptor_t) :: cd
      integer :: i, e
      call bind_echo_srv_t(made)
      call capnp_message_init_builder(m, e)
      msg = message_new_root(m, e)
      c = message_call_init(msg, e)
      call call_question_id_set(c, q, e)
      call call_interface_id_set(c, ECHO_IFACE, e)
      call call_method_id_set(c, int(method, int32), e)
      if (present(hint)) then
         if (hint == 'opp') call call_only_promise_pipeline_set(c, .true., e)
         if (hint == 'yourself') call call_send_results_to_yourself_set(c, e)
      end if
      t = call_target_init(c, e)
      call message_target_imported_cap_set(t, tgt, e)
      params = call_params_init(c, e)
      s = capnp_new_struct(m, 1, 1, e)
      call capnp_set_i64(s, 0_int64, n, e)
      if (present(ck)) call capnp_setp(s, 0, rpc_make_cap_ptr(m, 0), e)
      call payload_content_set(params, s, e)
      if (present(ck)) then
         ctab = payload_cap_table_init(params, 1_int64, e)
         cd%p = capnp_list_get_struct(ctab, 0, e)
         if (ck == 'rh') call cap_descriptor_receiver_hosted_set(cd, cid, e)
         if (ck == 'ra') then
            pa = cap_descriptor_receiver_answer_init(cd, e)
            call promised_answer_question_id_set(pa, cid, e)
            pops = promised_answer_transform_init(pa, int(size(ops), int64), e)
            do i = 1, size(ops)
               op%p = capnp_list_get_struct(pops, i - 1, e)
               if (ops(i) < 0) then
                  call promised_answer_op_noop_set(op, e)
               else
                  call promised_answer_op_get_pointer_field_set(op, int(ops(i), int32), e)
               end if
            end do
         end if
      end if
      call rpc_send_message(fd, m, e)
      call capnp_message_free(m)
   end subroutine kp_call

   !> Method 0 on `cap` as a local call: its n, or a negative step number
   !> when the call fails.
   function kp_get(conn, cap) result(n)
      type(rpc_conn_t), intent(inout), target :: conn
      type(rpc_cap_t), intent(in) :: cap
      integer(int64) :: n
      type(capnp_message_t), target :: m
      type(payload_t) :: params
      type(capnp_ptr_t) :: s, content
      integer(int64) :: qid
      integer :: e, fe
      call bind_echo_srv_t(made)
      n = -1_int64
      call rpc_call_begin(conn, cap, ECHO_IFACE, 0, m, params, qid, e)
      if (e /= CAPNP_OK) return
      s = capnp_new_struct(m, 1, 1, e)
      if (e == CAPNP_OK) call payload_content_set(params, s, e)
      n = -2_int64
      if (e == CAPNP_OK) call rpc_call_send(conn, m, e)
      if (e /= CAPNP_OK) return
      n = -3_int64
      call rpc_result_content(conn, qid, content, e)
      if (e == CAPNP_OK) n = capnp_get_i64(content, 0_int64)
      call rpc_finish_send(conn, qid, .true., fe)
   end function kp_get

   !> Call method 1 on `peer` with kp_child as param capability 0.
   function kp_pass_child(conn, peer) result(qid)
      type(rpc_conn_t), intent(inout), target :: conn
      type(rpc_cap_t), intent(in) :: peer
      integer(int64) :: qid
      type(capnp_message_t), target :: m
      type(payload_t) :: params
      type(capnp_ptr_t) :: s
      type(rpc_server_t), pointer :: srv
      integer :: e
      call bind_echo_srv_t(made)
      call rpc_call_begin(conn, peer, ECHO_IFACE, 1, m, params, qid, e)
      srv => kp_child%rpc
      if (e == CAPNP_OK) call rpc_call_export_cap(conn, m, srv, e)
      if (e == CAPNP_OK) s = capnp_new_struct(m, 1, 1, e)
      if (e == CAPNP_OK) call capnp_setp(s, 0, rpc_make_cap_ptr(m, 0), e)
      if (e == CAPNP_OK) call payload_content_set(params, s, e)
      if (e == CAPNP_OK) call rpc_call_send(conn, m, e)
   end function kp_pass_child

   recursive subroutine kp_dispatch(self, ctx, err)
      type(kp_srv_t), intent(inout), target :: self
      type(rpc_call_ctx_t), intent(inout) :: ctx
      integer, intent(out) :: err
      type(capnp_ptr_t) :: s, cp
      type(kp_srv_t), pointer :: fresh
      type(rpc_server_t), pointer :: srv
      integer(int64) :: n
      integer :: idx
      call bind_echo_srv_t(made)
      err = CAPNP_OK
      n = capnp_get_i64(ctx%params, 0_int64)
      s = capnp_new_struct(ctx%rmsg, 1, 1, err)
      if (err /= CAPNP_OK) return
      select case (ctx%method_id)
      case (0)
         call capnp_set_i64(s, 0_int64, self%base, err)
      case (1)
         cp = capnp_getp(ctx%params, 0, err)
         if (err == CAPNP_OK) &
            call rpc_ctx_keep_param_cap(kp_conn, ctx, cp%capidx, kp_kept(n), err)
         kp_keep_err = err
         if (err /= CAPNP_OK) then
            call rpc_ctx_fail(ctx, 'keep failed', err)
            return
         end if
         call capnp_set_i64(s, 0_int64, n, err)
      case (5)
         call rpc_pump_once(kp_conn, err)
         call rpc_pump_once(kp_conn, err)
         cp = capnp_getp(ctx%params, 0, err)
         if (err == CAPNP_OK) &
            call rpc_ctx_keep_param_cap(kp_conn, ctx, cp%capidx, kp_kept(n), err)
         kp_keep_err = err
         if (err /= CAPNP_OK) then
            call rpc_ctx_fail(ctx, 'keep failed', err)
            return
         end if
         call capnp_set_i64(s, 0_int64, n, err)
      case (6)
         srv => kp_boot%rpc
         idx = rpc_ctx_export_cap(ctx, srv, err)
         if (err == CAPNP_OK) call capnp_setp(s, 0, rpc_make_cap_ptr(ctx%rmsg, idx), err)
         if (err == CAPNP_OK) call payload_content_set(ctx%results, s, err)
         call rpc_ctx_defer(ctx)
         return
      case (7)
         srv => kp_child%rpc
         idx = rpc_ctx_export_cap(ctx, srv, err)
         if (err == CAPNP_OK) call capnp_setp(s, 0, rpc_make_cap_ptr(ctx%rmsg, idx), err)
         if (err == CAPNP_OK) call payload_content_set(ctx%results, s, err)
         call rpc_ctx_defer(ctx)
         return
      case (8)
         call rpc_pump_once(kp_conn, err)
         call rpc_pump_once(kp_conn, err)
         call capnp_set_i64(s, 0_int64, self%base, err)
      case (3)
         call rpc_release_send(kp_conn, kp_kept(n), err)
      case (4)
         select case (n)
         case (200)
            srv => kp_child%rpc
            idx = rpc_ctx_export_cap(ctx, srv, err)
         case (300)
            srv => kp_child2%rpc
            idx = rpc_ctx_export_cap(ctx, srv, err)
         case (400)
            allocate (fresh)
            call bind_kp_srv_t(fresh)
            fresh%base = 400_int64
            fresh%counted = .true.
            srv => fresh%rpc
            idx = rpc_ctx_export_cap(ctx, srv, err, owned=.true.)
         case (600)
            srv => kp_wrap%rpc_server_t
            idx = rpc_ctx_export_cap(ctx, srv, err)
         case default
            err = CAPNP_ERR_ARG
         end select
         if (err == CAPNP_OK) call capnp_setp(s, 0, rpc_make_cap_ptr(ctx%rmsg, idx), err)
      case default
         call rpc_ctx_unimplemented_method(ctx, 'test.capnp:Probe', ECHO_IFACE, err)
         return
      end select
      if (err == CAPNP_OK) call payload_content_set(ctx%results, s, err)
   end subroutine kp_dispatch

   recursive subroutine kp_srv_t_dispatch_raw(raw, ctx, err)
      type(c_ptr), intent(in) :: raw
      type(rpc_call_ctx_t), intent(inout) :: ctx
      integer, intent(out) :: err
      type(kp_srv_t), pointer :: self
      call c_f_pointer(raw, self)
      call kp_dispatch(self, ctx, err)
   end subroutine kp_srv_t_dispatch_raw

   subroutine kp_srv_t_free_raw(raw)
      type(c_ptr), intent(in) :: raw
      type(kp_srv_t), pointer :: self
      call c_f_pointer(raw, self)
      if (.not. associated(self)) return
      if (self%counted) kp_freed = kp_freed + 1
      deallocate (self)
   end subroutine kp_srv_t_free_raw

   subroutine bind_kp_srv_t(obj)
      type(kp_srv_t), intent(inout), target :: obj
      call rpc_server_bind(obj%rpc, kp_srv_t_dispatch_raw, kp_srv_t_free_raw)
   end subroutine bind_kp_srv_t

   subroutine kp_pol_in_raw(raw, interface_id, method_id, err)
      type(c_ptr), intent(in) :: raw
      integer(int64), intent(in) :: interface_id
      integer, intent(in) :: method_id
      integer, intent(out) :: err
      associate (unused_raw => raw, unused_iface => interface_id, unused_method => method_id)
      end associate
      kp_inbound = kp_inbound + 1
      err = CAPNP_OK
   end subroutine kp_pol_in_raw


   subroutine mix_srv_t_dispatch_raw(raw, ctx, err)
      type(c_ptr), intent(in) :: raw
      type(rpc_call_ctx_t), intent(inout) :: ctx
      integer, intent(out) :: err
      type(mix_srv_t), pointer :: self
      call c_f_pointer(raw, self)
      call mix_dispatch(self, ctx, err)
   end subroutine mix_srv_t_dispatch_raw

   subroutine mix_srv_t_free_raw(raw)
      type(c_ptr), intent(in) :: raw
      type(mix_srv_t), pointer :: self
      call c_f_pointer(raw, self)
      if (associated(self)) deallocate (self)
   end subroutine mix_srv_t_free_raw

   subroutine bind_mix_srv_t(obj)
      type(mix_srv_t), intent(inout), target :: obj
      call rpc_server_bind(obj%rpc, mix_srv_t_dispatch_raw, mix_srv_t_free_raw)
   end subroutine bind_mix_srv_t

end module test_rpc_peer

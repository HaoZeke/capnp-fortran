!> Typed generated-code RPC: the emitter's client helpers and abstract
!> server base carry an Adder call end to end over a socketpair.
module test_rpc_typed
   use testdrive, only: unittest_type, error_type, check, test_failed, skip_test
   use capnp
   use adder_capnp
   use rpc_capnp
   use capnp_posix
   use capnp_rpc
   use capnp_rpc_transport
   use rpc_adder_impl
   implicit none

   private
   public :: collect_rpc_typed

contains

   subroutine collect_rpc_typed(testsuite)
      type(unittest_type), allocatable, intent(out) :: testsuite(:)
      allocate (testsuite(3))
      testsuite(1)%name = "rpc-typed"
      testsuite(1)%test => run_rpc_typed
      testsuite(2)%name = "rpc-typed-unimplemented"
      testsuite(2)%test => run_rpc_typed_unimplemented
      testsuite(3)%name = "rpc-typed-persistent-save"
      testsuite(3)%test => run_rpc_typed_persistent_save
   end subroutine collect_rpc_typed

   subroutine check_(error, cond, name)
      type(error_type), allocatable, intent(inout) :: error
      logical, intent(in) :: cond
      character(len=*), intent(in) :: name
      if (allocated(error)) return
      call check(error, cond, name)
   end subroutine check_

   subroutine run_rpc_typed(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: cli, srv
      type(my_adder_t), target :: impl
      type(rpc_server_t), pointer :: boot
      type(adder_client_t) :: client
      type(capnp_message_t), target :: m
      type(adder_add_params_t) :: params
      type(adder_add_results_t) :: results
      integer(int64) :: qid
      integer :: fda, fdb, err

      call bind_my_adder_t(impl)
      call px_socketpair(fda, fdb, err)
      call check_(error, err == CAPNP_OK, 'typed: socketpair')
      boot => impl%rpc
      call rpc_conn_init(srv, fdb, boot)
      boot => null()
      call rpc_conn_init(cli, fda)

      ! Bootstrap resolves the typed client; the pipeline cap works as-is.
      call rpc_bootstrap_send(cli, client%cap, err)
      call check_(error, err == CAPNP_OK, 'typed: bootstrap sent')
      call rpc_pump_once(srv, err)

      call adder_add_begin(cli, client, m, params, qid, err)
      call check_(error, err == CAPNP_OK, 'typed: call begin')
      call adder_add_params_a_set(params, 19_int64, err)
      call adder_add_params_b_set(params, 23_int64, err)
      call rpc_call_send(cli, m, err)
      call check_(error, err == CAPNP_OK, 'typed: call sent')
      call rpc_pump_once(srv, err)
      call check_(error, err == CAPNP_OK, 'typed: dispatched')

      call adder_add_wait(cli, qid, results, err)
      call check_(error, err == CAPNP_OK, 'typed: returned')
      call check_(error, adder_add_results_sum_get(results) == 42_int64, 'typed: sum == 42')

      ! Settle the bootstrap and call again on the import.
      qid = client%cap%id
      call rpc_wait(cli, qid, err)
      call rpc_result_cap(cli, qid, [integer ::], client%cap, err)
      call check_(error, err == CAPNP_OK .and. client%cap%kind == RPC_CAP_IMPORT, 'typed: cap settles')
      call adder_add_begin(cli, client, m, params, qid, err)
      call adder_add_params_a_set(params, -1_int64, err)
      call adder_add_params_b_set(params, 1_int64, err)
      call rpc_call_send(cli, m, err)
      call rpc_pump_once(srv, err)
      call adder_add_wait(cli, qid, results, err)
      call check_(error, err == CAPNP_OK .and. adder_add_results_sum_get(results) == 0_int64, &
                  'typed: settled sum == 0')

      call rpc_conn_close(cli)
      call rpc_conn_close(srv)
   end subroutine run_rpc_typed

   !> Persistent.save on a capability whose server is not Persistent.
   !> Cap'n Proto C++ 1.6.1 answers it with type unimplemented and the
   !> requested id 14468694717054801553, as interop/run_persist.sh shows.
   subroutine run_rpc_typed_persistent_save(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: cli, srv
      type(my_adder_t), target :: impl
      type(rpc_server_t), pointer :: boot
      type(adder_client_t) :: client
      type(capnp_message_t), target :: m, owners
      type(capnp_ptr_t) :: holder, owner, sturdy_ref
      integer(int64) :: qid
      integer :: fda, fdb, err, etype

      call bind_my_adder_t(impl)
      call px_socketpair(fda, fdb, err)
      call check_(error, err == CAPNP_OK, 'save: socketpair')
      boot => impl%rpc
      call rpc_conn_init(srv, fdb, boot)
      boot => null()
      call rpc_conn_init(cli, fda)

      call capnp_message_init_builder(owners, err)
      holder = capnp_new_struct(owners, 0, 1, err)
      call capnp_set_root(owners, holder, err)
      call capnp_set_text(holder, 0, 'alice', err)
      owner = capnp_getp(holder, 0, err)

      call rpc_bootstrap_send(cli, client%cap, err)
      call rpc_pump_once(srv, err)
      call rpc_persistent_save_begin(cli, client%cap, m, owner, qid, err)
      call check_(error, err == CAPNP_OK, 'save: begun')
      call rpc_call_send(cli, m, err)
      call rpc_pump_once(srv, err)
      etype = -1
      call rpc_persistent_save_wait(cli, qid, sturdy_ref, err, etype)
      call check_(error, err == RPC_ERR_EXCEPTION, 'save: exception')
      call check_(error, etype == EXCEPTION_TYPE_UNIMPLEMENTED_E, 'save: type is unimplemented')
      call check_(error, sturdy_ref%kind == CAPNP_PK_NULL, 'save: no sturdy ref')
      call check_(error, cli%abort_reason == 'Requested interface not implemented.; ' // &
                  'actualInterfaceName = schema/adder.capnp:Adder; requestedTypeId = 14468694717054801553', &
                  'save: reason '//cli%abort_reason)
      call rpc_finish_send(cli, qid, .false., err)
      call rpc_pump_once(srv, err)
      call capnp_message_free(owners)

      call rpc_conn_close(cli)
      call rpc_conn_close(srv)
   end subroutine run_rpc_typed_persistent_save

   !> Unknown method and unknown interface on a generated server return
   !> exception type unimplemented with C++ 1.4.0's formatted text.
   subroutine run_rpc_typed_unimplemented(error)
      type(error_type), allocatable, intent(out) :: error
      type(rpc_conn_t), target :: srv
      type(my_adder_t), target :: impl
      type(rpc_server_t), pointer :: boot
      type(capnp_message_t), target :: m, reply
      type(message_t) :: msg
      type(bootstrap_t) :: b
      type(call_t) :: c
      type(message_target_t) :: tgt
      type(return_t) :: r
      type(exception_t) :: ex
      character(len=:), allocatable :: reason
      integer :: fda, fdb, err

      call bind_my_adder_t(impl)
      call px_socketpair(fda, fdb, err)
      call check_(error, err == CAPNP_OK, 'unimpl: socketpair')
      boot => impl%rpc
      call rpc_conn_init(srv, fdb, boot)

      call capnp_message_init_builder(m, err)
      msg = message_new_root(m, err)
      b = message_bootstrap_init(msg, err)
      call bootstrap_question_id_set(b, 0_int64, err)
      call rpc_send_message(fda, m, err)
      call capnp_message_free(m)
      call rpc_pump_once(srv, err)
      call rpc_recv_message(fda, reply, err)
      call capnp_message_free(reply)

      ! Unknown method id 99 on Adder.
      call capnp_message_init_builder(m, err)
      msg = message_new_root(m, err)
      c = message_call_init(msg, err)
      call call_question_id_set(c, 1_int64, err)
      tgt = call_target_init(c, err)
      call message_target_imported_cap_set(tgt, 0_int64, err)
      call call_interface_id_set(c, ADDER_INTERFACE_ID, err)
      call call_method_id_set(c, 99_int32, err)
      call rpc_send_message(fda, m, err)
      call capnp_message_free(m)
      call rpc_pump_once(srv, err)
      call rpc_recv_message(fda, reply, err)
      msg = message_read_root(reply, err)
      r = message_return_get(msg, err)
      call check_(error, return_which(r) == RETURN_EXCEPTION_TAG, 'unimpl method: exception return')
      ex = return_exception_get(r, err)
      call exception_reason_get(ex, reason, err)
      call check_(error, exception_type_get(ex) == EXCEPTION_TYPE_UNIMPLEMENTED_E, &
                  'unimpl method: type is unimplemented')
      call check_(error, reason == 'Method not implemented.; interfaceName = ' // &
                  'schema/adder.capnp:Adder; typeId = 16862005924666098705; methodId = 99', &
                  'unimpl method: reason '//reason)
      call capnp_message_free(reply)

      ! Unknown interface id 0xffffffffffffffff on Adder.
      call capnp_message_init_builder(m, err)
      msg = message_new_root(m, err)
      c = message_call_init(msg, err)
      call call_question_id_set(c, 2_int64, err)
      tgt = call_target_init(c, err)
      call message_target_imported_cap_set(tgt, 0_int64, err)
      call call_interface_id_set(c, -1_int64, err)
      call call_method_id_set(c, 0_int32, err)
      call rpc_send_message(fda, m, err)
      call capnp_message_free(m)
      call rpc_pump_once(srv, err)
      call rpc_recv_message(fda, reply, err)
      msg = message_read_root(reply, err)
      r = message_return_get(msg, err)
      call check_(error, return_which(r) == RETURN_EXCEPTION_TAG, 'unimpl iface: exception return')
      ex = return_exception_get(r, err)
      call exception_reason_get(ex, reason, err)
      call check_(error, exception_type_get(ex) == EXCEPTION_TYPE_UNIMPLEMENTED_E, &
                  'unimpl iface: type is unimplemented')
      call check_(error, reason == 'Requested interface not implemented.; actualInterfaceName = ' // &
                  'schema/adder.capnp:Adder; requestedTypeId = 18446744073709551615', &
                  'unimpl iface: reason '//reason)
      call capnp_message_free(reply)

      call rpc_conn_close(srv)
      call px_close(fda)
   end subroutine run_rpc_typed_unimplemented

end module test_rpc_typed

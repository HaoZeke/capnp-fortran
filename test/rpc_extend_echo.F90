#if defined(__GFORTRAN__) || defined(__LFORTRAN__) || (defined(__flang_major__) && __flang_major__ >= 20)
#define CAPNP_CLASS_SERVER 1
#endif
!> Socketpair echo. An extended server is the call own-slots61 answered
!> with RPC_ERR_EXCEPTION. flang 18.1.3 cannot lower that server.
module rpc_extend_echo_mod
   use, intrinsic :: iso_c_binding, only: c_ptr, c_f_pointer
   use capnp
   use capnp_rpc
   use rpc_capnp
   implicit none
   integer(int64), parameter :: echo_iface = int(z'E110', int64)

#ifdef CAPNP_CLASS_SERVER
   type, extends(rpc_server_t) :: ext_echo_t
      integer :: calls = 0
   contains
      procedure :: dispatch => ext_dispatch
   end type ext_echo_t
#endif

   type :: bind_echo_t
      type(rpc_server_t) :: rpc
      integer :: calls = 0
   end type bind_echo_t
contains
#ifdef CAPNP_CLASS_SERVER
   subroutine ext_dispatch(self, ctx, err)
      class(ext_echo_t), intent(inout) :: self
      type(rpc_call_ctx_t), intent(inout) :: ctx
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      integer(int32) :: n
      err = CAPNP_OK
      if (ctx%interface_id /= echo_iface .or. ctx%method_id /= 0) then
         err = CAPNP_ERR_ARG
         return
      end if
      n = capnp_get_i32(ctx%params, 0_int64)
      self%calls = self%calls + 1
      r = capnp_new_struct(ctx%rmsg, 1, 0, err)
      if (err == CAPNP_OK) call capnp_set_i32(r, 0_int64, n + 1_int32, err)
      if (err == CAPNP_OK) call payload_content_set(ctx%results, r, err)
   end subroutine ext_dispatch
#endif

   subroutine bind_dispatch(raw, ctx, err)
      type(c_ptr), intent(in) :: raw
      type(rpc_call_ctx_t), intent(inout) :: ctx
      integer, intent(out) :: err
      type(bind_echo_t), pointer :: self
      type(capnp_ptr_t) :: r
      integer(int32) :: n
      call c_f_pointer(raw, self)
      err = CAPNP_OK
      if (ctx%interface_id /= echo_iface .or. ctx%method_id /= 0) then
         err = CAPNP_ERR_ARG
         return
      end if
      n = capnp_get_i32(ctx%params, 0_int64)
      self%calls = self%calls + 1
      r = capnp_new_struct(ctx%rmsg, 1, 0, err)
      if (err == CAPNP_OK) call capnp_set_i32(r, 0_int64, n + 1_int32, err)
      if (err == CAPNP_OK) call payload_content_set(ctx%results, r, err)
   end subroutine bind_dispatch

   subroutine bind_free(raw)
      type(c_ptr), intent(in) :: raw
      type(bind_echo_t), pointer :: self
      call c_f_pointer(raw, self)
      if (associated(self)) deallocate (self)
   end subroutine bind_free
end module rpc_extend_echo_mod

program rpc_extend_echo
   use capnp
   use capnp_posix
   use capnp_rpc
   use rpc_extend_echo_mod
   implicit none
#ifdef CAPNP_CLASS_SERVER
   call check_extend()
#endif
   call check_bind()
contains
#ifdef CAPNP_CLASS_SERVER
   subroutine check_extend()
      type(ext_echo_t), target :: echo
      class(rpc_server_t), pointer :: boot
      type(rpc_conn_t), target :: cli, srv
      type(rpc_cap_t) :: cap
      integer :: fda, fdb, e, got
      boot => echo
      call px_socketpair(fda, fdb, e)
      if (e /= CAPNP_OK) error stop 'rpc extend echo: socketpair'
      call rpc_conn_init(srv, fdb, boot)
      boot => null()
      call rpc_conn_init(cli, fda)
      call one_echo(cli, srv, cap, got, e)
      if (e /= CAPNP_OK .or. got /= 42) error stop 'rpc extend echo'
      if (echo%calls /= 1) error stop 'rpc extend echo: calls'
      call rpc_conn_close(cli)
      call rpc_conn_close(srv)
   end subroutine check_extend
#endif

   subroutine check_bind()
      type(bind_echo_t), target :: echo
      type(rpc_conn_t), target :: cli, srv
      type(rpc_cap_t) :: cap
      integer :: fda, fdb, e, got
      call rpc_server_bind(echo%rpc, bind_dispatch, bind_free)
      call px_socketpair(fda, fdb, e)
      if (e /= CAPNP_OK) error stop 'rpc bind echo: socketpair'
      call rpc_conn_init(srv, fdb, echo%rpc)
      call rpc_conn_init(cli, fda)
      call one_echo(cli, srv, cap, got, e)
      if (e /= CAPNP_OK .or. got /= 42) error stop 'rpc bind echo'
      if (echo%calls /= 1) error stop 'rpc bind echo: calls'
      call rpc_conn_close(cli)
      call rpc_conn_close(srv)
   end subroutine check_bind

   subroutine one_echo(cli, srv, cap, got, e)
      type(rpc_conn_t), intent(inout), target :: cli, srv
      type(rpc_cap_t), intent(inout) :: cap
      integer, intent(out) :: got, e
      type(capnp_message_t), target :: m
      type(payload_t) :: params
      type(capnp_ptr_t) :: s, content
      integer :: i, ierr
      integer(int64) :: qid
      integer(int32) :: n
      call rpc_bootstrap_send(cli, cap, e)
      if (e /= CAPNP_OK) return
      call rpc_pump_once(srv, e)
      if (e /= CAPNP_OK) return
      call rpc_pump_once(cli, e)
      if (e /= CAPNP_OK) return
      call rpc_result_cap(cli, cap%id, [integer ::], cap, e)
      if (e /= CAPNP_OK) return
      call rpc_call_begin(cli, cap, echo_iface, 0, m, params, qid, e)
      if (e /= CAPNP_OK) return
      s = capnp_new_struct(m, 1, 0, e)
      if (e /= CAPNP_OK) return
      call capnp_set_i32(s, 0_int64, 41_int32, e)
      if (e /= CAPNP_OK) return
      call payload_content_set(params, s, e)
      if (e /= CAPNP_OK) return
      call rpc_call_send(cli, m, e)
      if (e /= CAPNP_OK) return
      do i = 1, 8
         call rpc_pump_once(srv, e)
         if (e /= CAPNP_OK) return
         call rpc_pump_once(cli, e)
         if (e /= CAPNP_OK) return
         if (rpc_question_returned(cli, qid)) exit
      end do
      call rpc_result_content(cli, qid, content, e)
      n = 0_int32
      if (e == CAPNP_OK) n = capnp_get_i32(content, 0_int64)
      got = int(n)
      call rpc_finish_send(cli, qid, .false., ierr)
      call rpc_pump_once(srv, ierr)
      call capnp_message_free(m)
   end subroutine one_echo
end program rpc_extend_echo

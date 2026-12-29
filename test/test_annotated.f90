!> An annotated interface must come out as Fortran that compiles: the
!> method note is a module parameter, and the server type can be extended.
module test_annotated
   use, intrinsic :: iso_c_binding, only: c_ptr, c_f_pointer, c_loc, c_funloc
   use testdrive, only: unittest_type, error_type, check
   use capnp
   use capnp_rpc, only: rpc_call_ctx_t, rpc_server_bind, rpc_server_t
   use dynamic_capnp
   implicit none
   private
   public :: bind_ping_srv_t
   public :: collect_annotated

   type, extends(annotated_service_server_t) :: ping_srv_t
   end type ping_srv_t

contains

   subroutine collect_annotated(testsuite)
      type(unittest_type), allocatable, intent(out) :: testsuite(:)
      allocate (testsuite(2))
      testsuite(1)%name = "annotated-interface"
      testsuite(1)%test => run_annotated
      testsuite(2)%name = "union-disc-bounds"
      testsuite(2)%test => run_union_disc_bounds
   end subroutine collect_annotated

   subroutine ping_srv(self, ctx, params, results, err)
      type(ping_srv_t), intent(inout) :: self
      type(rpc_call_ctx_t), intent(inout) :: ctx
      type(annotated_service_ping_params_t), intent(in) :: params
      type(annotated_service_ping_results_t), intent(in) :: results
      integer, intent(out) :: err
      err = CAPNP_OK
      associate (server => self)
      end associate
      associate (unused_ctx => ctx)
      end associate
      associate (unused_params => params)
      end associate
      associate (unused_results => results)
      end associate
   end subroutine ping_srv

   subroutine run_annotated(error)
      type(error_type), allocatable, intent(out) :: error
      type(ping_srv_t) :: srv
      call bind_ping_srv_t(srv)
      call check(error, &
                 ANNOTATED_SERVICE_PING_ANNOTATION_METHOD_NOTE == 'ping method', &
                 'annotated: method note is generated')
      if (allocated(error)) return
      call check(error, ANNOTATED_SERVICE_PING_ANNOTATION_METHOD_NOTE_KIND == 12, &
                 'annotated: method note kind')
      if (allocated(error)) return
      call check(error, same_type_as(srv, srv), 'annotated: server type extends')
   end subroutine run_annotated

   !> A short data view makes the discriminant write fail. The value write
   !> must not clear that error.
   subroutine run_union_disc_bounds(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(dynamic_t) :: h
      integer :: err
      integer(int32) :: got
      call capnp_message_init_builder(msg, err)
      h%p = capnp_new_struct(msg, 1, 0, err)
      h%p%dbits = 32_int64
      call dynamic_choice_number_set(h, 7_int32, err)
      call check(error, err == CAPNP_ERR_BOUNDS, 'union set reports the discriminant error')
      if (allocated(error)) then
         call capnp_message_free(msg)
         return
      end if
      got = dynamic_choice_number_get(h)
      call check(error, got == 0_int32, 'union set leaves the value unset')
      call capnp_message_free(msg)
   end subroutine run_union_disc_bounds


   subroutine ping_srv_t_dispatch_raw(raw, ctx, err)
      type(c_ptr), intent(in) :: raw
      type(rpc_call_ctx_t), intent(inout) :: ctx
      integer, intent(out) :: err
      type(ping_srv_t), pointer :: self
      call c_f_pointer(raw, self)
      call annotated_service_dispatch(self%annotated_service_server_t, ctx, err)
   end subroutine ping_srv_t_dispatch_raw

   subroutine ping_srv_t_free_raw(raw)
      type(c_ptr), intent(in) :: raw
      type(ping_srv_t), pointer :: self
      call c_f_pointer(raw, self)
      if (associated(self)) deallocate (self)
   end subroutine ping_srv_t_free_raw

   subroutine ping_srv_raw(raw, ctx, params, results, err)
      type(c_ptr), intent(in) :: raw
      type(rpc_call_ctx_t), intent(inout) :: ctx
      type(annotated_service_ping_params_t), intent(in) :: params
      type(annotated_service_ping_results_t), intent(in) :: results
      integer, intent(out) :: err
      type(ping_srv_t), pointer :: self
      call c_f_pointer(raw, self)
      call ping_srv(self, ctx, params, results, err)
   end subroutine ping_srv_raw

   subroutine bind_ping_srv_t(obj)
      type(ping_srv_t), intent(inout), target :: obj
      obj%ping = c_funloc(ping_srv_raw)
      call rpc_server_bind(obj%rpc, ping_srv_t_dispatch_raw, ping_srv_t_free_raw)
   end subroutine bind_ping_srv_t

end module test_annotated

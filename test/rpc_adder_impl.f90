!> Typed Adder implementation on the generated abstract server base:
!> the emitter's dispatch routes method ordinals here.
module rpc_adder_impl
   use, intrinsic :: iso_c_binding, only: c_ptr, c_f_pointer, c_loc, c_funloc
   use capnp
   use capnp_rpc, only: rpc_call_ctx_t, rpc_server_bind, rpc_server_t
   use adder_capnp
   implicit none
   private

   public :: bind_my_adder_t
   public :: my_adder_t

   type, extends(adder_server_t) :: my_adder_t
      integer :: canceled = 0
   end type my_adder_t

contains

   subroutine my_add(self, ctx, params, results, err)
      type(my_adder_t), intent(inout) :: self
      type(rpc_call_ctx_t), intent(inout) :: ctx
      type(adder_add_params_t), intent(in) :: params
      type(adder_add_results_t), intent(in) :: results
      integer, intent(out) :: err
      err = CAPNP_OK
      associate (server => self)
      end associate
      call adder_add_results_sum_set(results, &
                                     adder_add_params_a_get(params) + &
                                     adder_add_params_b_get(params), err)
   end subroutine my_add

   !> The reference peer waits until the caller cancels. This local
   !> server only has to answer so the generated base can be extended.
   subroutine my_wait_forever(self, ctx, params, results, err)
      type(my_adder_t), intent(inout) :: self
      type(rpc_call_ctx_t), intent(inout) :: ctx
      type(adder_wait_forever_params_t), intent(in) :: params
      type(adder_wait_forever_results_t), intent(in) :: results
      integer, intent(out) :: err
      err = CAPNP_OK
      associate (ignored => params, ignored2 => results, ignored3 => ctx)
      end associate
      self%canceled = self%canceled + 1
   end subroutine my_wait_forever

   subroutine my_cancellation_count(self, ctx, params, results, err)
      type(my_adder_t), intent(inout) :: self
      type(rpc_call_ctx_t), intent(inout) :: ctx
      type(adder_cancellation_count_params_t), intent(in) :: params
      type(adder_cancellation_count_results_t), intent(in) :: results
      integer, intent(out) :: err
      associate (ignored => params, ignored2 => ctx)
      end associate
      call adder_cancellation_count_results_count_set( &
         results, int(self%canceled, int64), err)
   end subroutine my_cancellation_count


   subroutine my_adder_t_dispatch_raw(raw, ctx, err)
      type(c_ptr), intent(in) :: raw
      type(rpc_call_ctx_t), intent(inout) :: ctx
      integer, intent(out) :: err
      type(my_adder_t), pointer :: self
      call c_f_pointer(raw, self)
      call adder_dispatch(self%adder_server_t, ctx, err)
   end subroutine my_adder_t_dispatch_raw

   subroutine my_adder_t_free_raw(raw)
      type(c_ptr), intent(in) :: raw
      type(my_adder_t), pointer :: self
      call c_f_pointer(raw, self)
      if (associated(self)) deallocate (self)
   end subroutine my_adder_t_free_raw

   subroutine my_add_raw(raw, ctx, params, results, err)
      type(c_ptr), intent(in) :: raw
      type(rpc_call_ctx_t), intent(inout) :: ctx
      type(adder_add_params_t), intent(in) :: params
      type(adder_add_results_t), intent(in) :: results
      integer, intent(out) :: err
      type(my_adder_t), pointer :: self
      call c_f_pointer(raw, self)
      call my_add(self, ctx, params, results, err)
   end subroutine my_add_raw

   subroutine my_wait_raw(raw, ctx, params, results, err)
      type(c_ptr), intent(in) :: raw
      type(rpc_call_ctx_t), intent(inout) :: ctx
      type(adder_wait_forever_params_t), intent(in) :: params
      type(adder_wait_forever_results_t), intent(in) :: results
      integer, intent(out) :: err
      type(my_adder_t), pointer :: self
      call c_f_pointer(raw, self)
      call my_wait_forever(self, ctx, params, results, err)
   end subroutine my_wait_raw

   subroutine my_count_raw(raw, ctx, params, results, err)
      type(c_ptr), intent(in) :: raw
      type(rpc_call_ctx_t), intent(inout) :: ctx
      type(adder_cancellation_count_params_t), intent(in) :: params
      type(adder_cancellation_count_results_t), intent(in) :: results
      integer, intent(out) :: err
      type(my_adder_t), pointer :: self
      call c_f_pointer(raw, self)
      call my_cancellation_count(self, ctx, params, results, err)
   end subroutine my_count_raw

   subroutine bind_my_adder_t(obj)
      type(my_adder_t), intent(inout), target :: obj
      obj%add = c_funloc(my_add_raw)
      obj%wait_forever = c_funloc(my_wait_raw)
      obj%cancellation_count = c_funloc(my_count_raw)
      call rpc_server_bind(obj%rpc, my_adder_t_dispatch_raw, my_adder_t_free_raw)
   end subroutine bind_my_adder_t

end module rpc_adder_impl

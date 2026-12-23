!> Writer implementation for the streaming tests: accumulates chunk
!> bytes across `write` stream calls, reports the total from `done`.
module rpc_writer_impl
   use, intrinsic :: iso_c_binding, only: c_ptr, c_f_pointer, c_loc, c_funloc
   use capnp
   use capnp_rpc, only: rpc_call_ctx_t, rpc_server_bind, rpc_server_t
   use streamer_capnp
   implicit none
   private

   public :: bind_my_writer_t
   public :: my_writer_t

   type, extends(writer_server_t) :: my_writer_t
      integer(int64) :: total = 0_int64
   end type my_writer_t

contains

   subroutine my_write(self, ctx, params, results, err)
      type(my_writer_t), intent(inout) :: self
      type(rpc_call_ctx_t), intent(inout) :: ctx
      type(writer_write_params_t), intent(in) :: params
      type(stream_result_t), intent(in) :: results
      integer, intent(out) :: err
      integer(int8), allocatable :: b(:)
      associate (unused_results => results)
      end associate
      call writer_write_params_chunk_get(params, b, err)
      if (err /= CAPNP_OK) return
      self%total = self%total + size(b, kind=int64)
   end subroutine my_write

   subroutine my_done(self, ctx, params, results, err)
      type(my_writer_t), intent(inout) :: self
      type(rpc_call_ctx_t), intent(inout) :: ctx
      type(writer_done_params_t), intent(in) :: params
      type(writer_done_results_t), intent(in) :: results
      integer, intent(out) :: err
      err = CAPNP_OK
      associate (unused_params => params)
      end associate
      call writer_done_results_total_set(results, self%total, err)
   end subroutine my_done


   subroutine my_writer_t_dispatch_raw(raw, ctx, err)
      type(c_ptr), intent(in) :: raw
      type(rpc_call_ctx_t), intent(inout) :: ctx
      integer, intent(out) :: err
      type(my_writer_t), pointer :: self
      call c_f_pointer(raw, self)
      call writer_dispatch(self%writer_server_t, ctx, err)
   end subroutine my_writer_t_dispatch_raw

   subroutine my_writer_t_free_raw(raw)
      type(c_ptr), intent(in) :: raw
      type(my_writer_t), pointer :: self
      call c_f_pointer(raw, self)
      if (associated(self)) deallocate (self)
   end subroutine my_writer_t_free_raw

   subroutine my_write_raw(raw, ctx, params, results, err)
      type(c_ptr), intent(in) :: raw
      type(rpc_call_ctx_t), intent(inout) :: ctx
      type(writer_write_params_t), intent(in) :: params
      type(stream_result_t), intent(in) :: results
      integer, intent(out) :: err
      type(my_writer_t), pointer :: self
      call c_f_pointer(raw, self)
      call my_write(self, ctx, params, results, err)
   end subroutine my_write_raw

   subroutine my_done_raw(raw, ctx, params, results, err)
      type(c_ptr), intent(in) :: raw
      type(rpc_call_ctx_t), intent(inout) :: ctx
      type(writer_done_params_t), intent(in) :: params
      type(writer_done_results_t), intent(in) :: results
      integer, intent(out) :: err
      type(my_writer_t), pointer :: self
      call c_f_pointer(raw, self)
      call my_done(self, ctx, params, results, err)
   end subroutine my_done_raw

   subroutine bind_my_writer_t(obj)
      type(my_writer_t), intent(inout), target :: obj
      obj%write = c_funloc(my_write_raw)
      obj%done = c_funloc(my_done_raw)
      call rpc_server_bind(obj%rpc, my_writer_t_dispatch_raw, my_writer_t_free_raw)
   end subroutine bind_my_writer_t

end module rpc_writer_impl

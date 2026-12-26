program bulk_list
   use capnp
   implicit none
   type(capnp_message_t), target :: msg
   type(capnp_ptr_t) :: lst
   integer(int32) :: src(0:3)
   integer(int32), allocatable :: dst(:)
   integer :: err

   src = [11_int32, 22_int32, 33_int32, 44_int32]
   call capnp_message_init_builder(msg, err)
   if (err /= CAPNP_OK) error stop 'capnp call failed'
   lst = capnp_new_list(msg, CAPNP_SZ_FOUR, 4_int64, err)
   if (err /= CAPNP_OK) error stop 'capnp call failed'
   call capnp_list_set_items_i32(lst, src, err)
   if (err /= CAPNP_OK) error stop 'capnp call failed'
   call capnp_list_get_all_i32(lst, dst, err)
   if (err /= CAPNP_OK) error stop 'capnp call failed'
   if (.not. allocated(dst)) error stop 'missing array'
   if (size(dst, kind=int64) /= 4_int64) error stop 'wrong length'
   if (any(dst /= src)) error stop 'wrong values'
   print '(i0)', dst(0)
   call capnp_message_free(msg)
end program bulk_list

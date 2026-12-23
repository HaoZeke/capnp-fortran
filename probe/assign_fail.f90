!> Assignment-failure aliasing probe.
!> Two unpooled blocks. The first capacity is raised to the size the
!> preload rejects, so the duplicate stops on that segment. The later
!> block must still be readable, and freeing the source must not
!> double-free it.
!> Exit 2 when the preload is not loaded. Exit 0 when the source survives.
program assign_fail
   use, intrinsic :: iso_c_binding, only: c_ptr, c_int, c_char, c_null_char, &
      c_null_ptr, c_funptr, c_f_procpointer, c_associated
   use capnp
   implicit none
   interface
      function c_dlsym(handle, name) bind(c, name="dlsym") result(p)
         import :: c_ptr, c_char
         type(c_ptr), value :: handle
         character(kind=c_char), intent(in) :: name(*)
         type(c_ptr) :: p
      end function c_dlsym
   end interface
   abstract interface
      function armed_fun() bind(c) result(n)
         import :: c_int
         integer(c_int) :: n
      end function armed_fun
   end interface
   type(capnp_message_t) :: src, dst
   type(capnp_segment_t), pointer :: segs(:)
   integer(int8), target :: storage(0:7)
   integer(int8), pointer :: view(:), bytes(:)
   integer :: err
   integer(int8) :: mark
   integer(int64) :: real_cap
   type(c_ptr) :: sym
   type(c_funptr) :: fp
   procedure(armed_fun), pointer :: armed
   character(kind=c_char, len=18) :: armed_name

   armed_name = "assign_fail_armed"//c_null_char
   ! RTLD_DEFAULT is a null handle on glibc.
   sym = c_dlsym(c_null_ptr, armed_name)
   if (.not. c_associated(sym)) error stop 2
   fp = transfer(sym, fp)
   call c_f_procpointer(fp, armed)
   if (.not. associated(armed)) error stop 2
   if (armed() /= 1) error stop 2

   storage = 7_int8
   view => storage
   call capnp_message_init_builder(src, err, first_words=1_int64)
   if (err /= 0) error stop 3
   call capnp_message_table(src, segs)
   if (.not. associated(segs)) error stop 3
   call capnp_segment_view(segs(1), view, 8_int64)
   call capnp_seg_reserve(segs(1), 32_int64, err)
   if (err /= 0) error stop 4
   call capnp_message_table(src, segs)
   if (.not. segs(1)%owned) error stop 4
   if (segs(1)%pool_at >= 0_int64) error stop 4
   call capnp_seg_view(segs(1), bytes, src)
   if (.not. associated(bytes)) error stop 4
   bytes(0) = 21_int8

   call capnp_message_table(src, segs)
   call capnp_seg_reserve(segs(2), 32_int64, err)
   if (err /= 0) error stop 5
   call capnp_message_table(src, segs)
   segs(2)%len = 1_int64
   if (.not. segs(2)%owned) error stop 5
   if (segs(2)%pool_at >= 0_int64) error stop 5
   call capnp_seg_view(segs(2), bytes, src)
   if (.not. associated(bytes)) error stop 5
   bytes(0) = 22_int8

   call capnp_message_table(src, segs)
   real_cap = segs(1)%cap
   segs(1)%cap = 123456789_int64
   dst = src
   call capnp_message_table(src, segs)
   segs(1)%cap = real_cap

   call capnp_seg_view(segs(2), bytes, src)
   if (.not. associated(bytes)) error stop 6
   mark = bytes(0)
   if (mark /= 22_int8) error stop 7
   call capnp_message_table(src, segs)
   call capnp_seg_view(segs(1), bytes, src)
   if (.not. associated(bytes)) error stop 8
   mark = bytes(0)
   if (mark /= 21_int8) error stop 9
   call capnp_message_free(dst)
   call capnp_message_free(src)
   write (*, '(a)') 'ASSIGN_FAIL_OK'
end program assign_fail

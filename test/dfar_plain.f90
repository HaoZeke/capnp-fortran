!> A double-far struct with a pointer section, at the default depth
!> and the default traversal budget. Success counts 4 words and leaves
!> 8388600 traversal words. The failure names the unknown segment and
!> leaves 8388601 traversal words. The first pointer slot is that
!> segment. The second slot is an out-of-bounds struct, so a reversed
!> walk would name that struct.
program dfar_plain
   use, intrinsic :: iso_fortran_env, only: int8, int32, int64
   use capnp
   implicit none
   integer(int64), parameter :: counted = 4_int64
   integer(int64), parameter :: spent = 8388600_int64
   integer(int64), parameter :: order_left = 8388601_int64
   character(len=*), parameter :: far_text = &
      "expected segment != nullptr [0 != nullptr]; " // &
      "Message contains far pointer to unknown segment."
   character(len=:), allocatable :: why
   integer(int8), allocatable :: bytes(:)
   type(capnp_message_t), target :: msg
   integer(int64) :: words
   integer :: err

   call frame_body(bytes)
   call capnp_deserialize_bytes(bytes, msg, err)
   if (err /= CAPNP_OK) error stop 1
   why = ""
   words = capnp_target_size(msg, err, why)
   if (err /= CAPNP_OK .or. words /= counted .or. why /= "" .or. &
       msg%traversal_words /= spent) error stop 1
   call capnp_message_free(msg)

   call frame_order(bytes)
   call capnp_deserialize_bytes(bytes, msg, err)
   if (err /= CAPNP_OK) error stop 1
   why = ""
   words = capnp_target_size(msg, err, why)
   if (err /= CAPNP_ERR_SEGMENT .or. words /= 0_int64 .or. &
       why /= far_text .or. msg%traversal_words /= order_left) error stop 1
   call capnp_message_free(msg)
   write (*, "(a)") "DFAR_PLAIN_OK"

contains

   subroutine frame_body(bytes)
      integer(int8), allocatable, intent(out) :: bytes(:)
      call frame_two([ &
         wp_make_struct(0_int32, 0_int32, 1_int32), &
         wp_make_far(.true., 0_int64, 1_int64)], &
         [wp_make_far(.false., 2_int64, 1_int64), &
          wp_make_struct(0_int32, 1_int32, 1_int32), &
          42_int64, &
          wp_make_struct(0_int32, 1_int32, 0_int32), &
          99_int64], bytes)
   end subroutine frame_body

   subroutine frame_order(bytes)
      integer(int8), allocatable, intent(out) :: bytes(:)
      call frame_two([ &
         wp_make_struct(0_int32, 0_int32, 1_int32), &
         wp_make_far(.true., 0_int64, 1_int64)], &
         [wp_make_far(.false., 2_int64, 1_int64), &
          wp_make_struct(0_int32, 0_int32, 2_int32), &
          wp_make_far(.false., 0_int64, 9_int64), &
          wp_make_struct(50_int32, 1_int32, 0_int32)], bytes)
   end subroutine frame_order

   subroutine frame_two(first, second, bytes)
      integer(int64), intent(in) :: first(:), second(:)
      integer(int8), allocatable, intent(out) :: bytes(:)
      integer :: i, stat
      integer(int64) :: pos
      allocate (bytes(0:16 + (size(first) + size(second))*8 - 1), stat=stat)
      if (stat /= 0) error stop 1
      bytes = 0_int8
      call put_i32(bytes, 0_int64, 1_int32)
      call put_i32(bytes, 4_int64, int(size(first), int32))
      call put_i32(bytes, 8_int64, int(size(second), int32))
      pos = 16_int64
      do i = 1, size(first)
         call put_i64(bytes, pos, first(i))
         pos = pos + 8_int64
      end do
      do i = 1, size(second)
         call put_i64(bytes, pos, second(i))
         pos = pos + 8_int64
      end do
   end subroutine frame_two

   subroutine put_i32(bytes, off, value)
      integer(int8), intent(inout) :: bytes(0:)
      integer(int64), intent(in) :: off
      integer(int32), intent(in) :: value
      ! SIZE, not a 0-based section mold. LFortran sizes that mold one short.
      bytes(off:off + 3) = transfer(value, 0_int8, 4)
   end subroutine put_i32

   subroutine put_i64(bytes, off, value)
      integer(int8), intent(inout) :: bytes(0:)
      integer(int64), intent(in) :: off, value
      bytes(off:off + 7) = transfer(value, 0_int8, 8)
   end subroutine put_i64

end program dfar_plain

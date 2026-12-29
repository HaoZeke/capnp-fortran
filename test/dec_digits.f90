!> Regression guard for decimal digits in a failure sentence.
!> gfortran 13.3 and 15.2 at -O0 pass this program on develop.
!> gfortran 12.4 at -O0 returns the kind error and an empty why.
!> The returned why is allocated and its length is 0.
!> That develop run stops with exit 1.
!> Its stderr is "ERROR STOP 1".
!> A double-far pad supplies the zero kind.
!> A composite list supplies a large element count.
!> Both sentences come from a library read.
!> The returned pointer is null on each failure.
program dec_digits
   use, intrinsic :: iso_fortran_env, only: int8, int32, int64
   use capnp
   implicit none
   integer(int32), parameter :: many = 536870911_int32
   character(len=*), parameter :: zero_text = &
      "expected pad->kind() == WirePointer::FAR [0 == 2]; " // &
      "Second word of double-far pad must be far pointer."
   character(len=*), parameter :: count_text = &
      "expected upgradeBound<uint64_t>(size) * wordsPerElement " // &
      "<= wordCount [536870911 <= 1]; " // &
      "INLINE_COMPOSITE list's elements overrun its word count."
   character(len=:), allocatable :: why
   integer(int8), allocatable :: bytes(:)
   type(capnp_message_t), target :: msg
   type(capnp_ptr_t) :: root, child
   integer :: err

   call frame_words([wp_make_struct(0_int32, 0_int32, 1_int32), &
                     wp_make_far(.true., 2_int64, 0_int64), &
                     0_int64, 0_int64], bytes)
   call capnp_deserialize_bytes(bytes, msg, err, depth_limit=2, &
                                traversal_words=32_int64)
   why = ""
   if (err == CAPNP_OK) root = capnp_root_why(msg, err, why)
   if (err == CAPNP_OK) child = capnp_getp_struct_why(root, 0, err, why)
   if (err /= CAPNP_ERR_KIND .or. child%kind /= CAPNP_PK_NULL .or. &
       why /= zero_text) error stop 1
   call capnp_message_free(msg)

   call frame_words([wp_make_list(0_int32, CAPNP_SZ_COMPOSITE, 1_int64), &
                     wp_make_struct(many, 1_int32, 0_int32), &
                     0_int64], bytes)
   call capnp_deserialize_bytes(bytes, msg, err)
   why = ""
   root = capnp_ptr_t()
   if (err == CAPNP_OK) root = capnp_root_list_why(msg, -1, err, why)
   if (err /= CAPNP_ERR_BOUNDS .or. root%kind /= CAPNP_PK_NULL .or. &
       why /= count_text) error stop 1
   call capnp_message_free(msg)
   write (*, "(a)") "DEC_DIGITS_OK"

contains

   subroutine frame_words(words, bytes)
      integer(int64), intent(in) :: words(:)
      integer(int8), allocatable, intent(out) :: bytes(:)
      integer :: i, n, stat
      n = size(words)
      allocate (bytes(0:(n + 1)*8 - 1), stat=stat)
      if (stat /= 0) error stop 1
      bytes = 0_int8
      call put_i32(bytes, 0_int64, 0_int32)
      call put_i32(bytes, 4_int64, int(n, int32))
      do i = 1, n
         call put_i64(bytes, int(i, int64)*8_int64, words(i))
      end do
   end subroutine frame_words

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

end program dec_digits

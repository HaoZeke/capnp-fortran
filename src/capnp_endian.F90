!> These helpers read and write integer and real wire values.
!> Each buffer stores bytes and starts at index 0.
!> Each offset counts bytes.
!> `cp_get_i64` assembles the value from bytes in source order.
!> Under `__OPTIMIZE__`, little-endian `cp_get_i64` has a path.
!> That path requires a contiguous buffer.
!> That path passes the eight bytes to `cp_oct_i64`, which transfers them.
!> Any other `cp_get_i64` walks the bytes in source order.
!> Under `__OPTIMIZE__`, `cp_get_f64` has a little-endian path.
!> That path also requires a contiguous buffer.
!> That branch also reads the bytes through `cp_oct_i64`.
!> Under `__OPTIMIZE__`, any other `cp_get_f64` assembles an integer.
!> That branch transfers the integer.
!> Without `__OPTIMIZE__`, `cp_get_f64` calls `cp_get_i64`.
!> Under `__OPTIMIZE__`, `cp_put_i64` has a little-endian path.
!> That path requires a contiguous buffer too.
!> That branch uses transfer and assigns the bytes to the buffer.
!>
!> Generated from `capnp_endian.fypp`.
!> Edit the template, then run `pixi run gen`.
module capnp_endian
   use capnp_kinds, only: int8, int16, int32, int64, real32, real64
   implicit none
   private

   public :: cp_u8, cp_i8b
   public :: cp_get_i8, cp_put_i8
   public :: cp_host_le
   public :: cp_get_i16, cp_put_i16
   public :: cp_get_i32, cp_put_i32
   public :: cp_get_i64, cp_put_i64
   public :: cp_get_f32, cp_get_f64, cp_put_f32, cp_put_f64
   public :: cp_f32_bits, cp_f64_bits, cp_bits_f32, cp_bits_f64

   !> True when the first byte of a transferred 1_int16 is 1.
   integer(int8), parameter :: le_probe(2) = transfer(1_int16, [0_int8, 0_int8])
   logical, parameter :: cp_host_le = le_probe(1) == 1_int8

contains

   !> Zero-extend a storage byte to 0..255.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   elemental function cp_u8(b) result(u)
      integer(int8), intent(in) :: b
      integer(int32) :: u
      u = iand(int(b, int32), 255_int32)
   end function cp_u8

   !> Wrap 0..255 into a storage byte without overflow.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   elemental function cp_i8b(u) result(b)
      integer(int32), intent(in) :: u
      integer(int8) :: b
      integer(int32) :: v
      v = iand(u, 255_int32)
      if (v > 127_int32) v = v - 256_int32
      b = int(v, int8)
   end function cp_i8b

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function cp_get_i8(buf, off) result(v)
      integer(int8), intent(in) :: buf(0:)
      integer(int64), intent(in) :: off
      integer(int8) :: v
      v = buf(off)
   end function cp_get_i8

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure subroutine cp_put_i8(buf, off, v)
      integer(int8), intent(inout) :: buf(0:)
      integer(int64), intent(in) :: off
      integer(int8), intent(in) :: v
      buf(off) = v
   end subroutine cp_put_i8

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function cp_get_i16 (buf, off) result(v)
      integer(int8), intent(in) :: buf(0:)
      integer(int64), intent(in) :: off
      integer(int16) :: v
      integer(int64) :: u
      integer :: i
#if defined(__OPTIMIZE__) || defined(__flang__)
      if (cp_host_le .and. is_contiguous(buf)) then
         v = cp_oct_i16(buf(off:off + 1_int64))
         return
      end if
#endif
      u = 0_int64
      do i = 1, 0, -1
         u = ior(shiftl(u, 8), int(cp_u8(buf(off + i)), int64))
      end do
      if (u > 32767_int64) u = u - 65536_int64
      v = int(u, int16)
   end function cp_get_i16

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure subroutine cp_put_i16 (buf, off, v)
      integer(int8), intent(inout) :: buf(0:)
      integer(int64), intent(in) :: off
      integer(int16), intent(in) :: v
      integer :: i
#if defined(__OPTIMIZE__) || defined(__flang__)
      if (cp_host_le .and. is_contiguous(buf)) then
         block
            type :: cp_w
               integer(int8) :: b(2)
            end type cp_w
            type(cp_w) :: word
            word = transfer(v, word)
            buf(off:off + 1_int64) = word%b
         end block
         return
      end if
#endif
      do i = 0, 1
         buf(off + i) = cp_i8b(int(iand(shiftr(int(v, int64), 8*i), 255_int64), int32))
      end do
   end subroutine cp_put_i16

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function cp_get_i32 (buf, off) result(v)
      integer(int8), intent(in) :: buf(0:)
      integer(int64), intent(in) :: off
      integer(int32) :: v
      integer(int64) :: u
      integer :: i
#if defined(__OPTIMIZE__) || defined(__flang__)
      if (cp_host_le .and. is_contiguous(buf)) then
         v = cp_oct_i32(buf(off:off + 3_int64))
         return
      end if
#endif
      u = 0_int64
      do i = 3, 0, -1
         u = ior(shiftl(u, 8), int(cp_u8(buf(off + i)), int64))
      end do
      if (u > 2147483647_int64) u = u - 4294967296_int64
      v = int(u, int32)
   end function cp_get_i32

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure subroutine cp_put_i32 (buf, off, v)
      integer(int8), intent(inout) :: buf(0:)
      integer(int64), intent(in) :: off
      integer(int32), intent(in) :: v
      integer :: i
#if defined(__OPTIMIZE__) || defined(__flang__)
      if (cp_host_le .and. is_contiguous(buf)) then
         block
            type :: cp_w
               integer(int8) :: b(4)
            end type cp_w
            type(cp_w) :: word
            word = transfer(v, word)
            buf(off:off + 3_int64) = word%b
         end block
         return
      end if
#endif
      do i = 0, 3
         buf(off + i) = cp_i8b(int(iand(shiftr(int(v, int64), 8*i), 255_int64), int32))
      end do
   end subroutine cp_put_i32

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function cp_get_i64 (buf, off) result(v)
      integer(int8), intent(in) :: buf(0:)
      integer(int64), intent(in) :: off
      integer(int64) :: v
      integer(int64) :: u
      integer :: i
#if defined(__OPTIMIZE__) || defined(__flang__)
      if (cp_host_le .and. is_contiguous(buf)) then
         v = cp_oct_i64(buf(off:off + 7_int64))
         return
      end if
#endif
      u = 0_int64
      do i = 7, 0, -1
         u = ior(shiftl(u, 8), int(cp_u8(buf(off + i)), int64))
      end do
      v = int(u, int64)
   end function cp_get_i64

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure subroutine cp_put_i64 (buf, off, v)
      integer(int8), intent(inout) :: buf(0:)
      integer(int64), intent(in) :: off
      integer(int64), intent(in) :: v
      integer :: i
#if defined(__OPTIMIZE__) || defined(__flang__)
      if (cp_host_le) then
         if (is_contiguous(buf)) then
            block
               type :: cp_oct
                  integer(int8) :: b(8)
               end type cp_oct
               type(cp_oct) :: oct
               oct = transfer(v, oct)
               buf(off:off + 7_int64) = oct%b
            end block
         else
            do i = 0, 7
               buf(off + i) = cp_i8b(int(iand(shiftr(int(v, int64), 8*i), 255_int64), int32))
            end do
         end if
         return
      end if
#else
      if (cp_host_le) then
         ! The arithmetic shift leaves -128..127, so the int8 result is representable.
         do i = 0, 7
            buf(off + i) = int(shifta(shiftl(int(v, int64), 56 - 8*i), 56), int8)
         end do
         return
      end if
#endif
      do i = 0, 7
         buf(off + i) = cp_i8b(int(iand(shiftr(int(v, int64), 8*i), 255_int64), int32))
      end do
   end subroutine cp_put_i64

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function cp_f32_bits(x) result(b)
      real(real32), intent(in) :: x
      integer(int32) :: b
      b = transfer(x, b)
   end function cp_f32_bits

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function cp_bits_f32 (b) result(x)
      integer(int32), intent(in) :: b
      real(real32) :: x
      x = transfer(b, x)
   end function cp_bits_f32

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function cp_get_f32 (buf, off) result(x)
      integer(int8), intent(in) :: buf(0:)
      integer(int64), intent(in) :: off
      real(real32) :: x
      x = cp_bits_f32 (cp_get_i32 (buf, off))
   end function cp_get_f32

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure subroutine cp_put_f32 (buf, off, x)
      integer(int8), intent(inout) :: buf(0:)
      integer(int64), intent(in) :: off
      real(real32), intent(in) :: x
      call cp_put_i32 (buf, off, cp_f32_bits(x))
   end subroutine cp_put_f32

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function cp_f64_bits(x) result(b)
      real(real64), intent(in) :: x
      integer(int64) :: b
      b = transfer(x, b)
   end function cp_f64_bits

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function cp_bits_f64 (b) result(x)
      integer(int64), intent(in) :: b
      real(real64) :: x
      x = transfer(b, x)
   end function cp_bits_f64

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function cp_get_f64 (buf, off) result(x)
      integer(int8), intent(in) :: buf(0:)
      integer(int64), intent(in) :: off
      real(real64) :: x
#if defined(__OPTIMIZE__) || defined(__flang__)
      if (cp_host_le) then
         if (is_contiguous(buf)) then
            x = transfer(cp_oct_i64(buf(off:off + 7_int64)), x)
            return
         end if
      end if
      block
         integer(int64) :: u
         integer :: i
         u = 0_int64
         do i = 7, 0, -1
            u = ior(shiftl(u, 8), int(iand(int(buf(off + i), int32), 255), int64))
         end do
         x = transfer(u, x)
      end block
#else
      x = cp_bits_f64 (cp_get_i64 (buf, off))
#endif
   end function cp_get_f64

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure subroutine cp_put_f64 (buf, off, x)
      integer(int8), intent(inout) :: buf(0:)
      integer(int64), intent(in) :: off
      real(real64), intent(in) :: x
#if defined(__OPTIMIZE__) || defined(__flang__)
      if (cp_host_le) then
         if (is_contiguous(buf)) then
            block
               type :: cp_oct
                  integer(int8) :: b(8)
               end type cp_oct
               type(cp_oct) :: oct
               oct = transfer(x, oct)
               buf(off:off + 7_int64) = oct%b
            end block
            return
         end if
      end if
      block
         integer(int64) :: bits
         integer :: i
         bits = transfer(x, bits)
         ! The arithmetic shift leaves -128..127, so the int8 result is representable.
         do i = 0, 7
            buf(off + i) = int(shifta(shiftl(bits, 56), 56), int8)
            bits = shiftr(bits, 8)
         end do
      end block
#else
      call cp_put_i64 (buf, off, cp_f64_bits(x))
#endif
   end subroutine cp_put_f64

#if defined(__OPTIMIZE__) || defined(__flang__)
   !> Reinterpret eight contiguous little-endian bytes as an int64.
   !> An explicit-shape dummy lets -O1 load the word at once; a copy
   !> into a local array stores single bytes and stalls the wide load.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function cp_oct_i64(b) result(v)
      integer(int8), intent(in) :: b(8)
      integer(int64) :: v
      v = transfer(b, v)
   end function cp_oct_i64

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function cp_oct_i32(b) result(v)
      integer(int8), intent(in) :: b(4)
      integer(int32) :: v
      v = transfer(b, v)
   end function cp_oct_i32

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function cp_oct_i16(b) result(v)
      integer(int8), intent(in) :: b(2)
      integer(int16) :: v
      v = transfer(b, v)
   end function cp_oct_i16

#endif
end module capnp_endian

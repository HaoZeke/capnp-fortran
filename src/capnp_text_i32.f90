!> Digit scan for a long text int32 list. It lives alone so the multiply
!> is not compiled inside the rest of the text decoder.
module capnp_text_i32
   use capnp_kinds, only: int32, int64
   implicit none
   private
   public :: text_i32_fill
contains
   logical function text_i32_fill(text, n, i, vals, count) result(ok)
      character(len=*), intent(in) :: text
      integer, intent(in) :: n
      integer, intent(inout) :: i
      integer(int32), intent(inout) :: vals(0:)
      integer, intent(out) :: count
      integer :: c, cap
      integer(int64) :: iv, d
      logical :: big
      ok = .false.
      count = 0
      cap = size(vals)
      do
         do while (i <= n)
            c = iachar(text(i:i))
            if (c /= 32 .and. c /= 9 .and. c /= 10 .and. c /= 13) exit
            i = i + 1
         end do
         iv = 0_int64
         big = .false.
         d = 0_int64
         if (i > n) return
         c = iachar(text(i:i))
         if (c < ichar('0') .or. c > ichar('9')) return
         if (c == ichar('0') .and. i < n) then
            if (iachar(text(i + 1:i + 1)) >= ichar('0') .and. &
                iachar(text(i + 1:i + 1)) <= ichar('9')) return
         end if
         do while (i <= n)
            c = iachar(text(i:i))
            if (c < ichar('0') .or. c > ichar('9')) exit
            d = int(c - ichar('0'), int64)
            i = i + 1
            if (iv > 922337203685477579_int64) then
               big = .true.
               exit
            end if
            iv = iv*10_int64 + d
         end do
         if (big) then
            if (.not. text_i32_wide(text, n, i, iv, d)) return
         end if
         if (iv < 0_int64 .or. iv > 2147483647_int64) return
         if (count >= cap) return
         vals(count) = int(iv, int32)
         count = count + 1
         do while (i <= n)
            c = iachar(text(i:i))
            if (c /= 32 .and. c /= 9 .and. c /= 10 .and. c /= 13) exit
            i = i + 1
         end do
         if (i > n) return
         if (iachar(text(i:i)) == ichar(',')) then
            i = i + 1
            cycle
         end if
         if (iachar(text(i:i)) == ichar(']')) then
            i = i + 1
            ok = .true.
            return
         end if
         return
      end do
   end function text_i32_fill

   !> One digit past the signed multiply. A further digit does not fit.
   logical function text_i32_wide(text, n, i, iv, d) result(ok)
      character(len=*), intent(in) :: text
      integer, intent(in) :: n
      integer, intent(in) :: i
      integer(int64), intent(inout) :: iv
      integer(int64), intent(in) :: d
      integer(int64) :: lo, hi
      integer :: c
      ok = .false.
      if (iv > 1844674407370955161_int64) return
      if (iv == 1844674407370955161_int64 .and. d > 5_int64) return
      lo = iand(iv, 4294967295_int64)*10_int64 + d
      hi = ishft(iv, -32)*10_int64 + ishft(lo, -32)
      iv = ior(ishft(hi, 32), iand(lo, 4294967295_int64))
      if (i <= n) then
         c = iachar(text(i:i))
         if (c >= ichar('0') .and. c <= ichar('9')) return
      end if
      ok = .true.
   end function text_i32_wide
end module capnp_text_i32

!> Integer-list scan for the plain JSON decode. It lives alone so the
!> digit loop is not compiled inside the rest of the decoder.
module capnp_json_i32
   use capnp_kinds, only: int32, int64, CAPNP_OK, CAPNP_ERR_ALLOC
   implicit none
   private
   public :: span_i32_list
contains
   logical function span_i32_list(text, n, i, count, smallv, bigv, use_big, &
                                   err) result(ok)
      character(len=*), intent(in) :: text
      integer, intent(in) :: n
      integer, intent(inout) :: i
      integer, intent(out) :: count
      integer(int32), intent(inout) :: smallv(0:31)
      integer(int32), allocatable, intent(inout) :: bigv(:)
      logical, intent(out) :: use_big
      integer, intent(out) :: err
      integer :: c, d, nd, cap, stat
      integer(int64) :: mag
      integer(int32) :: one
      logical :: neg
      err = CAPNP_OK
      ok = .false.
      count = 0
      use_big = .false.
      stat = 0
      if (i > n) return
      if (iachar(text(i:i)) /= ichar('[')) return
      if (n - i > 64) then
         cap = (n - i)/2 + 2
         if (.not. allocated(bigv)) then
            allocate (bigv(0:cap - 1), stat=stat)
         else if (ubound(bigv, 1) < cap - 1) then
            deallocate (bigv)
            allocate (bigv(0:cap - 1), stat=stat)
         end if
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            return
         end if
         use_big = .true.
      else
         cap = 32
      end if
      i = i + 1
      do
         do while (i <= n)
            c = iachar(text(i:i))
            if (c == 0 .or. c == 92) return
            if (c /= 32 .and. c /= 9 .and. c /= 10 .and. c /= 13) exit
            i = i + 1
         end do
         if (i > n) return
         c = iachar(text(i:i))
         if (c == ichar(']') .and. count == 0) then
            i = i + 1
            ok = .true.
            return
         end if
         neg = .false.
         mag = 0_int64
         if (c == ichar('-')) then
            neg = .true.
            i = i + 1
            if (i > n) return
            c = iachar(text(i:i))
         end if
         if (c < ichar('0') .or. c > ichar('9')) return
         nd = 0
         if (c == ichar('0')) then
            i = i + 1
            nd = 1
            if (i <= n) then
               c = iachar(text(i:i))
               if (c >= ichar('0') .and. c <= ichar('9')) return
            end if
         else
            do
               if (i > n) exit
               c = iachar(text(i:i))
               if (c < ichar('0') .or. c > ichar('9')) exit
               d = c - ichar('0')
               nd = nd + 1
               if (nd > 10) return
               if (mag > 214748364_int64) return
               mag = mag*10_int64 + int(d, int64)
               i = i + 1
            end do
         end if
         if (nd < 1) return
         if (i <= n) then
            c = iachar(text(i:i))
            if (c == ichar('.') .or. c == ichar('e') .or. c == ichar('E')) return
         end if
         if (neg) then
            if (mag > 2147483648_int64) return
            if (mag == 2147483648_int64) then
               one = -2147483647_int32 - 1_int32
            else
               one = -int(mag, int32)
            end if
         else
            if (mag > 2147483647_int64) return
            one = int(mag, int32)
         end if
         if (count >= cap) return
         if (use_big) then
            bigv(count) = one
         else
            smallv(count) = one
         end if
         count = count + 1
         do while (i <= n)
            c = iachar(text(i:i))
            if (c == 0 .or. c == 92) return
            if (c /= 32 .and. c /= 9 .and. c /= 10 .and. c /= 13) exit
            i = i + 1
         end do
         if (i > n) return
         c = iachar(text(i:i))
         if (c == ichar(',')) then
            i = i + 1
            cycle
         end if
         if (c == ichar(']')) then
            i = i + 1
            ok = .true.
            return
         end if
         return
      end do
   end function span_i32_list
end module capnp_json_i32

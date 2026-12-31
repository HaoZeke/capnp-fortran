!> Shared scalar formatting, escaping, schema defaults, builder allocation,
!> and generic brand resolution for the text and JSON codecs.
!>
!> Float text matches KJ's DoubleToBuffer / FloatToBuffer (snprintf %.*g,
!> then one extra retry, then the redundant exponent '+' stripped). Integer
!> text is plain decimal, hex, or (for Cap'n Proto text literals) octal.
!> Data and Text escapes match kj::encodeCEscape / kj::decodeCEscape.
module capnp_codec
   use, intrinsic :: ieee_arithmetic, only: ieee_is_nan, ieee_is_finite, &
      ieee_quiet_nan, ieee_value
   use, intrinsic :: iso_c_binding, only: c_char, c_double, c_float, c_int, c_ptr, &
      c_loc, c_associated, c_null_char, c_null_ptr
   use capnp
   use capnp_schema
   use capnp_dynamic, only: capnp_dyn_schema_t, capnp_dyn_brand_t, capnp_dyn_load_brand
   implicit none
   private

   public :: capnp_fmt_f64, capnp_fmt_f32
   public :: capnp_fmt_i64, capnp_fmt_u64
   public :: capnp_put_i64, capnp_put_u64, capnp_put_f64, capnp_put_f32
   public :: capnp_append_i32
   public :: capnp_plain_int_list, capnp_bracket_i32
   public :: capnp_parse_f64, capnp_parse_f32, capnp_parse_i64, capnp_parse_u64
   public :: capnp_cescape_text, capnp_cescape_data, capnp_cunescape
   public :: capnp_as_i8, capnp_as_i16, capnp_as_i32u
   public :: capnp_u_of_i8, capnp_u_of_i16, capnp_u_of_i32
   public :: capnp_u64_to_f64, capnp_f64_to_u64, capnp_f64_to_i64
   public :: capnp_quiet_nan
   public :: capnp_dec_digit, capnp_oct_digit, capnp_hex_digit
   public :: capnp_codec_find_id, capnp_codec_find_field, capnp_codec_field_present
   public :: capnp_codec_new_struct, capnp_codec_alloc_list, capnp_codec_elem_esize
   public :: capnp_list_fits
   public :: capnp_def_bool, capnp_def_i8, capnp_def_i16, capnp_def_i32, capnp_def_i64
   public :: capnp_def_u8, capnp_def_u16, capnp_def_u32, capnp_def_f32, capnp_def_f64
   public :: capnp_put_signed, capnp_put_unsigned
   public :: capnp_brand_env_t, capnp_brand_enter, capnp_brand_resolve

   character(len=*), parameter :: dig2s = &
      '00010203040506070809101112131415161718192021222324252627282930313233343536373839' // &
      '40414243444546474849505152535455565758596061626364656667686970717273747576777879' // &
      '8081828384858687888990919293949596979899'

   type :: brand_param_t
      logical :: bound = .false.
      type(capnp_ptr_t) :: typ
   end type brand_param_t

   type :: brand_scope_t
      integer(int64) :: id = 0_int64
      type(brand_param_t), allocatable :: params(:)
   end type brand_scope_t

   type :: capnp_brand_env_t
      type(brand_scope_t), allocatable :: scopes(:)
   end type capnp_brand_env_t

   integer, parameter :: FLT_BAD = 0, FLT_DEC = 1, FLT_HEX = 2, FLT_INF = 3, FLT_NAN = 4
   ! List element count is 29 bits. A composite tag stores its element count
   ! in the 30-bit struct offset. Tag plus body share the 29-bit word count.
   ! Struct data-word and pointer counts are 16 bits each.
   integer, parameter :: WIRE_LIST_MAX = 536870911
   integer, parameter :: WIRE_COMP_MAX = 1073741823
   integer, parameter :: WIRE_STRUCT_MAX = 65535

   !> IEEE binary64 and binary32 layouts for the hex and NaN paths.
   type :: float_fmt_t
      integer :: prec, emin, emax, mbits
   end type float_fmt_t
   type(float_fmt_t), parameter :: FMT64 = float_fmt_t(53, -1022, 1023, 52)
   type(float_fmt_t), parameter :: FMT32 = float_fmt_t(24, -126, 127, 23)
   !> glibc LC_NUMERIC_MASK. Decimal text is converted in the C locale.
   integer(c_int), parameter :: LC_NUMERIC_MASK = 2_c_int
   type(c_ptr), save :: c_num_locale = c_null_ptr
   logical, save :: c_num_locale_ready = .false.

   interface
      function c_newlocale(mask, locale, base) bind(c, name="newlocale") result(loc)
         import :: c_int, c_char, c_ptr
         integer(c_int), value :: mask
         character(kind=c_char), intent(in) :: locale(*)
         type(c_ptr), value :: base
         type(c_ptr) :: loc
      end function c_newlocale
      function c_strtod_l(nptr, endptr, loc) bind(c, name="strtod_l") result(v)
         import :: c_char, c_ptr, c_double
         character(kind=c_char), intent(in) :: nptr(*)
         type(c_ptr), intent(out) :: endptr
         type(c_ptr), value :: loc
         real(c_double) :: v
      end function c_strtod_l
      function c_strtof_l(nptr, endptr, loc) bind(c, name="strtof_l") result(v)
         import :: c_char, c_ptr, c_float
         character(kind=c_char), intent(in) :: nptr(*)
         type(c_ptr), intent(out) :: endptr
         type(c_ptr), value :: loc
         real(c_float) :: v
      end function c_strtof_l
   end interface

   integer, parameter :: SIG_LIMB = 36
   integer, parameter :: SIG_PMAX = 360
   integer(int64), parameter :: SIG_MASK = 4294967295_int64
   integer(int64), save :: sig_pow5(SIG_LIMB, 0:SIG_PMAX)
   logical, save :: sig_pow5_ready = .false.

contains

   function capnp_quiet_nan() result(x)
      real(real64) :: x
      x = ieee_value(0.0_real64, ieee_quiet_nan)
   end function capnp_quiet_nan

   subroutine capnp_fmt_f64(x, s)
      real(real64), intent(in) :: x
      character(len=:), allocatable, intent(out) :: s
      character(len=48) :: buf
      integer :: n
      call capnp_put_f64(x, buf, n)
      s = buf(1:n)
   end subroutine capnp_fmt_f64

   subroutine capnp_fmt_f32(x, s)
      real(real32), intent(in) :: x
      character(len=:), allocatable, intent(out) :: s
      character(len=48) :: buf
      integer :: n
      call capnp_put_f32(x, buf, n)
      s = buf(1:n)
   end subroutine capnp_fmt_f32

   subroutine capnp_put_f64(x, dst, n)
      real(real64), intent(in) :: x
      character(len=*), intent(out) :: dst
      integer, intent(out) :: n
      character(len=48) :: buf
      real(real64) :: y
      integer :: err
      n = 0
      if (len(dst) < 32) return
      if (ieee_is_nan(x)) then
         dst(1:3) = 'nan'
         n = 3
         return
      end if
      if (.not. ieee_is_finite(x)) then
         if (neg_bit64(x)) then
            dst(1:4) = '-inf'
            n = 4
         else
            dst(1:3) = 'inf'
            n = 3
         end if
         return
      end if
      call fmt_g_buf(x, 15, buf, n)
      call capnp_parse_f64(buf(1:n), y, err)
      if (err /= CAPNP_OK .or. .not. f64_same(y, x)) call fmt_g_buf(x, 17, buf, n)
      dst(1:n) = buf(1:n)
   end subroutine capnp_put_f64

   subroutine capnp_put_f32(x, dst, n)
      real(real32), intent(in) :: x
      character(len=*), intent(out) :: dst
      integer, intent(out) :: n
      character(len=48) :: buf
      real(real32) :: y
      integer :: err
      n = 0
      if (len(dst) < 32) return
      if (ieee_is_nan(x)) then
         dst(1:3) = 'nan'
         n = 3
         return
      end if
      if (.not. ieee_is_finite(x)) then
         if (neg_bit32(x)) then
            dst(1:4) = '-inf'
            n = 4
         else
            dst(1:3) = 'inf'
            n = 3
         end if
         return
      end if
      call fmt_g_buf(real(x, real64), 6, buf, n)
      call capnp_parse_f32(buf(1:n), y, err)
      ! glibc strtof sets ERANGE for every subnormal, so the C++ printer
      ! rejects the six-digit form and reprints with eight digits. A libc
      ! that does not set ERANGE can keep the shorter text.
      if (err /= CAPNP_OK .or. .not. f32_same(y, x) .or. f32_subnormal(x)) &
         call fmt_g_buf(real(x, real64), 8, buf, n)
      dst(1:n) = buf(1:n)
   end subroutine capnp_put_f32

   subroutine capnp_fmt_i64(v, s)
      integer(int64), intent(in) :: v
      character(len=:), allocatable, intent(out) :: s
      integer(int64) :: mag
      character(len=:), allocatable :: body
      if (v == int(z'8000000000000000', int64)) then
         s = '-9223372036854775808'
         return
      end if
      if (v < 0_int64) then
         mag = -v
         call capnp_fmt_u64(mag, body)
         s = '-'//body
      else
         call capnp_fmt_u64(v, s)
      end if
   end subroutine capnp_fmt_i64

   subroutine capnp_fmt_u64(bits, s)
      integer(int64), intent(in) :: bits
      character(len=:), allocatable, intent(out) :: s
      character(len=20) :: buf
      integer(int64) :: x, q
      integer :: n, r
      if (bits == 0_int64) then
         s = '0'
         return
      end if
      x = bits
      n = 20
      do
         call u64_divmod100(x, q, r)
         buf(n - 1:n) = dig2s(r*2 + 1:r*2 + 2)
         n = n - 2
         x = q
         if (x == 0_int64) exit
      end do
      if (buf(n + 1:n + 1) == '0') n = n + 1
      s = buf(n + 1:20)
   end subroutine capnp_fmt_u64

   subroutine append_i32(buf, pos, v)
      character(len=*), intent(inout) :: buf
      integer, intent(inout) :: pos
      integer(int32), intent(in) :: v
      integer(int64) :: mag
      character(len=16) :: tmp
      integer :: k, d, nch
      if (v < 0_int32) then
         buf(pos:pos) = '-'
         pos = pos + 1
         mag = -int(v, int64)
      else
         mag = int(v, int64)
      end if
      if (mag < 10_int64) then
         buf(pos:pos) = achar(iachar('0') + int(mag))
         pos = pos + 1
         return
      end if
      k = 16
      do while (mag >= 100_int64)
         d = int(mod(mag, 100_int64))
         tmp(k - 1:k) = dig2s(2*d + 1:2*d + 2)
         k = k - 2
         mag = mag/100_int64
      end do
      if (mag >= 10_int64) then
         tmp(k - 1:k) = dig2s(2*int(mag) + 1:2*int(mag) + 2)
         k = k - 2
      else
         tmp(k:k) = achar(iachar('0') + int(mag))
         k = k - 1
      end if
      nch = 16 - k
      buf(pos:pos + nch - 1) = tmp(k + 1:16)
      pos = pos + nch
   end subroutine append_i32

   !> Join n int32 values inside brackets. sep sits between elements.
   subroutine capnp_bracket_i32(vals, n, sep, out, err)
      integer(int32), intent(in) :: vals(0:)
      integer, intent(in) :: n
      character(len=*), intent(in) :: sep
      character(len=:), allocatable, intent(out) :: out
      integer, intent(out) :: err
      character(len=:), allocatable :: buf
      integer :: i, pos, cap, stat, seplen
      integer(int64) :: need
      err = CAPNP_OK
      out = ''
      if (n < 0) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (n == 0) then
         out = '[]'
         return
      end if
      seplen = len(sep)
      need = int(n, int64)*(11_int64 + int(seplen, int64)) + 2_int64
      if (need > int(huge(cap), int64)) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      cap = int(need)
      allocate (character(len=cap) :: buf, stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      buf(1:1) = '['
      pos = 2
      call append_i32(buf, pos, vals(0))
      do i = 1, n - 1
         buf(pos:pos + seplen - 1) = sep
         pos = pos + seplen
         call append_i32(buf, pos, vals(i))
      end do
      buf(pos:pos) = ']'
      out = buf(1:pos)
   end subroutine capnp_bracket_i32

   subroutine capnp_append_i32(buf, pos, v)
      character(len=*), intent(inout) :: buf
      integer, intent(inout) :: pos
      integer(int32), intent(in) :: v
      call append_i32(buf, pos, v)
   end subroutine capnp_append_i32

   subroutine capnp_put_i64(v, dst, n)
      integer(int64), intent(in) :: v
      character(len=*), intent(out) :: dst
      integer, intent(out) :: n
      character(len=20) :: body
      integer :: nb
      if (v == int(z'8000000000000000', int64)) then
         dst(1:20) = '-9223372036854775808'
         n = 20
         return
      end if
      if (v < 0_int64) then
         call capnp_put_u64(-v, body, nb)
         dst(1:1) = '-'
         dst(2:nb + 1) = body(1:nb)
         n = nb + 1
      else
         call capnp_put_u64(v, dst, n)
      end if
   end subroutine capnp_put_i64

   subroutine capnp_put_u64(bits, dst, n)
      integer(int64), intent(in) :: bits
      character(len=*), intent(out) :: dst
      integer, intent(out) :: n
      character(len=20) :: rev
      integer(int64) :: x, q
      integer :: r, k
      if (bits == 0_int64) then
         dst(1:1) = '0'
         n = 1
         return
      end if
      x = bits
      k = 0
      if (iand(bits, int(z'8000000000000000', int64)) == 0_int64) then
         do while (x >= 100_int64)
            r = int(mod(x, 100_int64))
            x = x/100_int64
            k = k + 2
            rev(k - 1:k - 1) = dig2s(r*2 + 2:r*2 + 2)
            rev(k:k) = dig2s(r*2 + 1:r*2 + 1)
         end do
         if (x >= 10_int64) then
            r = int(x)
            k = k + 2
            rev(k - 1:k - 1) = dig2s(r*2 + 2:r*2 + 2)
            rev(k:k) = dig2s(r*2 + 1:r*2 + 1)
         else
            k = k + 1
            rev(k:k) = achar(iachar('0') + int(x))
         end if
      else
         do
            call u64_divmod100(x, q, r)
            k = k + 2
            rev(k - 1:k - 1) = dig2s(r*2 + 2:r*2 + 2)
            rev(k:k) = dig2s(r*2 + 1:r*2 + 1)
            x = q
            if (iand(x, int(z'8000000000000000', int64)) == 0_int64) then
               if (x < 100_int64) exit
            end if
         end do
         if (x >= 10_int64) then
            r = int(x)
            k = k + 2
            rev(k - 1:k - 1) = dig2s(r*2 + 2:r*2 + 2)
            rev(k:k) = dig2s(r*2 + 1:r*2 + 1)
         else if (x > 0_int64) then
            k = k + 1
            rev(k:k) = achar(iachar('0') + int(x))
         end if
      end if
      do r = 1, k
         dst(r:r) = rev(k - r + 1:k - r + 1)
      end do
      n = k
   end subroutine capnp_put_u64


   !> The C numeric locale, created once. A null result means newlocale failed.
   function c_numeric_locale() result(loc)
      type(c_ptr) :: loc
      if (.not. c_num_locale_ready) then
         c_num_locale = c_newlocale(LC_NUMERIC_MASK, 'C'//c_null_char, c_null_ptr)
         c_num_locale_ready = .true.
      end if
      loc = c_num_locale
   end function c_numeric_locale

   !> True when tok is an integer in [-2^53, 2^53]. -0 keeps its sign bit.
   function dec_i53(tok, x) result(ok)
      character(len=*), intent(in) :: tok
      real(real64), intent(out) :: x
      logical :: ok
      integer :: i, n, nd, dig
      logical :: neg
      integer(int64) :: mag
      integer(int64), parameter :: lim = 9007199254740992_int64
      ok = .false.
      x = 0.0_real64
      n = len(tok)
      if (n < 1) return
      i = 1
      neg = .false.
      if (tok(1:1) == '+') then
         i = 2
      else if (tok(1:1) == '-') then
         neg = .true.
         i = 2
      end if
      if (i > n) return
      mag = 0_int64
      nd = 0
      do while (i <= n)
         if (tok(i:i) < '0' .or. tok(i:i) > '9') return
         dig = iachar(tok(i:i)) - iachar('0')
         if (mag > lim/10_int64) return
         mag = mag*10_int64 + int(dig, int64)
         if (mag > lim) return
         nd = nd + 1
         i = i + 1
      end do
      if (nd < 1) return
      if (mag == 0_int64 .and. neg) then
         x = transfer(ibset(0_int64, 63), x)
      else if (neg) then
         x = -real(mag, real64)
      else
         x = real(mag, real64)
      end if
      ok = .true.
   end function dec_i53

   !> One IEEE operation when the significand is at most 2^53 and the power
   !> of ten is from 10^-15 to 10^15. A longer decimal returns false.
   function clinger_f64(tok, x) result(ok)
      character(len=*), intent(in) :: tok
      real(real64), intent(out) :: x
      logical :: ok
      integer :: i, n, dig, exp, exp_sign, nd, frac
      logical :: neg, saw_dot
      integer(int64) :: mag
      integer(int64), parameter :: lim = 9007199254740992_int64
      integer(int64), parameter :: ten_i(0:15) = [ &
         1_int64, 10_int64, 100_int64, 1000_int64, 10000_int64, 100000_int64, &
         1000000_int64, 10000000_int64, 100000000_int64, 1000000000_int64, &
         10000000000_int64, 100000000000_int64, 1000000000000_int64, &
         10000000000000_int64, 100000000000000_int64, 1000000000000000_int64]
      real(real64) :: scale
      ok = .false.
      x = 0.0_real64
      n = len(tok)
      if (n < 1) return
      i = 1
      neg = .false.
      if (tok(1:1) == '+') then
         i = 2
      else if (tok(1:1) == '-') then
         neg = .true.
         i = 2
      end if
      if (i > n) return
      mag = 0_int64
      nd = 0
      frac = 0
      saw_dot = .false.
      do while (i <= n)
         if (tok(i:i) == '.') then
            if (saw_dot) return
            saw_dot = .true.
            i = i + 1
            cycle
         end if
         if (tok(i:i) < '0' .or. tok(i:i) > '9') exit
         dig = iachar(tok(i:i)) - iachar('0')
         if (mag > lim/10_int64) return
         mag = mag*10_int64 + int(dig, int64)
         if (mag > lim) return
         nd = nd + 1
         if (saw_dot) frac = frac + 1
         i = i + 1
      end do
      if (nd < 1) return
      exp = 0
      if (i <= n) then
         if (tok(i:i) /= 'e' .and. tok(i:i) /= 'E') return
         i = i + 1
         if (i > n) return
         exp_sign = 1
         if (tok(i:i) == '+') then
            i = i + 1
         else if (tok(i:i) == '-') then
            exp_sign = -1
            i = i + 1
         end if
         if (i > n) return
         if (tok(i:i) < '0' .or. tok(i:i) > '9') return
         do while (i <= n)
            if (tok(i:i) < '0' .or. tok(i:i) > '9') return
            dig = iachar(tok(i:i)) - iachar('0')
            if (exp > 100000) return
            exp = exp*10 + dig
            i = i + 1
         end do
         if (exp_sign < 0) exp = -exp
      else if (.not. saw_dot) then
         return
      end if
      exp = exp - frac
      if (exp > 15 .or. exp < -15) return
      scale = real(ten_i(abs(exp)), real64)
      if (exp >= 0) then
         x = real(mag, real64)*scale
      else
         x = real(mag, real64)/scale
      end if
      if (mag == 0_int64 .and. neg) then
         x = transfer(ibset(0_int64, 63), x)
      else if (neg) then
         x = -x
      end if
      ok = .true.
   end function clinger_f64

   !> Decimal text as strtod_l in the C locale. The whole slice is consumed.
   subroutine read_c_f64(tok, x, err)
      character(len=*), intent(in) :: tok
      real(real64), intent(out) :: x
      integer, intent(out) :: err
      character(kind=c_char), target :: stack(128)
      character(kind=c_char), allocatable, target :: big(:)
      type(c_ptr) :: endp, loc
      real(c_double) :: v
      integer :: n, i, ios
      err = CAPNP_OK
      x = 0.0_real64
      loc = c_numeric_locale()
      if (.not. c_associated(loc)) then
         read (tok, *, iostat=ios) x
         if (ios /= 0) then
            x = 0.0_real64
            err = CAPNP_ERR_ARG
         end if
         return
      end if
      n = len(tok)
      if (n < 128) then
         do i = 1, n
            stack(i) = tok(i:i)
         end do
         stack(n + 1) = c_null_char
         v = c_strtod_l(stack, endp, loc)
         if (.not. c_associated(endp, c_loc(stack(n + 1)))) err = CAPNP_ERR_ARG
      else
         allocate (big(n + 1))
         do i = 1, n
            big(i) = tok(i:i)
         end do
         big(n + 1) = c_null_char
         v = c_strtod_l(big, endp, loc)
         if (.not. c_associated(endp, c_loc(big(n + 1)))) err = CAPNP_ERR_ARG
      end if
      if (err /= CAPNP_OK) then
         x = 0.0_real64
         return
      end if
      x = real(v, real64)
   end subroutine read_c_f64

   !> Decimal text as strtof_l in the C locale. The whole slice is consumed.
   subroutine read_c_f32(tok, x, err)
      character(len=*), intent(in) :: tok
      real(real32), intent(out) :: x
      integer, intent(out) :: err
      character(kind=c_char), target :: stack(128)
      character(kind=c_char), allocatable, target :: big(:)
      type(c_ptr) :: endp, loc
      real(c_float) :: v
      integer :: n, i, ios
      err = CAPNP_OK
      x = 0.0_real32
      loc = c_numeric_locale()
      if (.not. c_associated(loc)) then
         read (tok, *, iostat=ios) x
         if (ios /= 0) then
            x = 0.0_real32
            err = CAPNP_ERR_ARG
         end if
         return
      end if
      n = len(tok)
      if (n < 128) then
         do i = 1, n
            stack(i) = tok(i:i)
         end do
         stack(n + 1) = c_null_char
         v = c_strtof_l(stack, endp, loc)
         if (.not. c_associated(endp, c_loc(stack(n + 1)))) err = CAPNP_ERR_ARG
      else
         allocate (big(n + 1))
         do i = 1, n
            big(i) = tok(i:i)
         end do
         big(n + 1) = c_null_char
         v = c_strtof_l(big, endp, loc)
         if (.not. c_associated(endp, c_loc(big(n + 1)))) err = CAPNP_ERR_ARG
      end if
      if (err /= CAPNP_OK) then
         x = 0.0_real32
         return
      end if
      x = real(v, real32)
   end subroutine read_c_f32

   !> The whole token as C-locale strtod reads it, which is what KJ's
   !> NoLocaleStrtod gives: the radix is '.' whatever the process locale.
   !> An integer from -2^53 to 2^53 is converted directly. A short decimal uses
   !> one IEEE operation. Any other decimal goes through strtod_l.
   subroutine capnp_parse_f64(tok, x, err)
      character(len=*), intent(in) :: tok
      real(real64), intent(out) :: x
      integer, intent(out) :: err
      integer :: form, a, c
      logical :: neg
      integer(int64) :: bits
      err = CAPNP_OK
      x = 0.0_real64
      call scan_c_float(tok, form, neg, a, c)
      select case (form)
      case (FLT_DEC)
         if (dec_i53(tok(a:), x)) return
         if (clinger_f64(tok(a:), x)) return
         call read_c_f64(tok(a:), x, err)
         return
      case (FLT_HEX)
         bits = hex_float_bits(tok(c:), FMT64)
      case (FLT_INF)
         bits = inf_bits(FMT64)
      case (FLT_NAN)
         bits = nan_bits(tok(c:), FMT64)
      case default
         err = CAPNP_ERR_ARG
         return
      end select
      if (neg) bits = ibset(bits, 63)
      x = transfer(bits, x)
   end subroutine capnp_parse_f64

   !> capnp_parse_f64 rounded once to binary32, as strtof does.
   subroutine capnp_parse_f32(tok, x, err)
      character(len=*), intent(in) :: tok
      real(real32), intent(out) :: x
      integer, intent(out) :: err
      integer :: form, a, c
      logical :: neg
      integer(int64) :: bits
      integer(int32) :: b32
      err = CAPNP_OK
      x = 0.0_real32
      call scan_c_float(tok, form, neg, a, c)
      select case (form)
      case (FLT_DEC)
         call read_c_f32(tok(a:), x, err)
         return
      case (FLT_HEX)
         bits = hex_float_bits(tok(c:), FMT32)
      case (FLT_INF)
         bits = inf_bits(FMT32)
      case (FLT_NAN)
         bits = nan_bits(tok(c:), FMT32)
      case default
         err = CAPNP_ERR_ARG
         return
      end select
      b32 = int(bits, int32)
      if (neg) b32 = ibset(b32, 31)
      x = transfer(b32, x)
   end subroutine capnp_parse_f32

   !> Classify tok by the C-locale strtod grammar. a is the first byte
   !> after leading C whitespace, c the first byte after the sign.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure subroutine scan_c_float(tok, form, neg, a, c)
      character(len=*), intent(in) :: tok
      integer, intent(out) :: form, a, c
      logical, intent(out) :: neg
      integer :: i, n
      form = FLT_BAD
      neg = .false.
      n = len(tok)
      i = 1
      do while (i <= n)
         if (index(' '//achar(9)//achar(10)//achar(11)//achar(12)//achar(13), tok(i:i)) == 0) exit
         i = i + 1
      end do
      a = i
      c = i
      if (i > n) return
      if (tok(i:i) == '+' .or. tok(i:i) == '-') then
         neg = tok(i:i) == '-'
         i = i + 1
      end if
      c = i
      if (i > n) return
      if (ascii_ieq(tok(i:), 'inf') .or. ascii_ieq(tok(i:), 'infinity')) then
         form = FLT_INF
      else if (n - i >= 2) then
         if (ascii_ieq(tok(i:i + 2), 'nan')) then
            if (nan_tail_ok(tok(i + 3:))) form = FLT_NAN
            return
         end if
      end if
      if (form /= FLT_BAD) return
      if (n - i >= 1) then
         if (tok(i:i) == '0') then
            if (tok(i + 1:i + 1) == 'x' .or. tok(i + 1:i + 1) == 'X') then
               if (digits_ok(tok(i + 2:), .true.)) form = FLT_HEX
               return
            end if
         end if
      end if
      if (digits_ok(tok(i:), .false.)) form = FLT_DEC
   end subroutine scan_c_float

   !> Empty, or "(" n-char-sequence ")" with the sequence in [0-9A-Za-z_].
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function nan_tail_ok(s) result(ok)
      character(len=*), intent(in) :: s
      logical :: ok
      integer :: i
      ok = len(s) == 0
      if (ok) return
      if (len(s) < 2) return
      if (s(1:1) /= '(' .or. s(len(s):len(s)) /= ')') return
      do i = 2, len(s) - 1
         if (.not. nchar(s(i:i))) return
      end do
      ok = .true.
   end function nan_tail_ok

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function nchar(ch) result(y)
      character(len=1), intent(in) :: ch
      logical :: y
      y = (ch >= '0' .and. ch <= '9') .or. (ch >= 'a' .and. ch <= 'z') .or. &
          (ch >= 'A' .and. ch <= 'Z') .or. ch == '_'
   end function nchar

   !> One or more digits with at most one '.', then an optional exponent
   !> with at least one decimal digit: e for decimal, p for hex.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function digits_ok(s, hex) result(ok)
      character(len=*), intent(in) :: s
      logical, intent(in) :: hex
      logical :: ok
      integer :: i, n, nd
      logical :: dot
      ok = .false.
      n = len(s)
      i = 1
      nd = 0
      dot = .false.
      do while (i <= n)
         if (s(i:i) == '.') then
            if (dot) return
            dot = .true.
         else if (hex .and. capnp_hex_digit(s(i:i)) >= 0) then
            nd = nd + 1
         else if (.not. hex .and. capnp_dec_digit(s(i:i)) >= 0) then
            nd = nd + 1
         else
            exit
         end if
         i = i + 1
      end do
      if (nd == 0) return
      if (i > n) then
         ok = .true.
         return
      end if
      if (hex) then
         if (s(i:i) /= 'p' .and. s(i:i) /= 'P') return
      else
         if (s(i:i) /= 'e' .and. s(i:i) /= 'E') return
      end if
      i = i + 1
      if (i > n) return
      if (s(i:i) == '+' .or. s(i:i) == '-') i = i + 1
      if (i > n) return
      do while (i <= n)
         if (capnp_dec_digit(s(i:i)) < 0) return
         i = i + 1
      end do
      ok = .true.
   end function digits_ok

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function ascii_ieq(s, lower) result(y)
      character(len=*), intent(in) :: s, lower
      logical :: y
      integer :: i, c
      y = .false.
      if (len(s) /= len(lower)) return
      do i = 1, len(s)
         c = iachar(s(i:i))
         if (c >= iachar('A') .and. c <= iachar('Z')) c = c + 32
         if (c /= iachar(lower(i:i))) return
      end do
      y = .true.
   end function ascii_ieq

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function inf_bits(f) result(bits)
      type(float_fmt_t), intent(in) :: f
      integer(int64) :: bits
      bits = shiftl(int(2*f%emax + 1, int64), f%mbits)
   end function inf_bits

   !> A quiet NaN. glibc puts the number in "nan(n)" into the low mantissa
   !> bits when the whole sequence reads as one strtoull base-0 integer.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function nan_bits(s, f) result(bits)
      character(len=*), intent(in) :: s
      type(float_fmt_t), intent(in) :: f
      integer(int64) :: bits, hi, lo, mant
      integer :: i, n, base, d
      bits = ibset(inf_bits(f), f%mbits - 1)
      n = len(s) - 1
      if (n < 4) return
      i = 5
      base = 10
      if (s(i:i) == '0') then
         base = 8
         if (i + 1 <= n) then
            if (s(i + 1:i + 1) == 'x' .or. s(i + 1:i + 1) == 'X') then
               if (i + 2 > n) return
               if (capnp_hex_digit(s(i + 2:i + 2)) < 0) return
               base = 16
               i = i + 2
            end if
         end if
      end if
      hi = 0_int64
      lo = 0_int64
      do while (i <= n)
         d = capnp_hex_digit(s(i:i))
         if (d < 0 .or. d >= base) return
         lo = lo*base + d
         hi = hi*base + shiftr(lo, 32)
         lo = iand(lo, 4294967295_int64)
         if (hi > 4294967295_int64) hi = 2_int64**40
         i = i + 1
      end do
      if (hi > 4294967295_int64) then
         mant = -1_int64
      else
         mant = ior(shiftl(hi, 32), lo)
      end if
      bits = ior(bits, iand(mant, shiftl(1_int64, f%mbits - 1) - 1_int64))
   end function nan_bits

   !> Magnitude bits of a hex float "0x..." already checked by digits_ok,
   !> rounded to nearest even. The first 15 significant hex digits are
   !> kept; the rest only decide a tie.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function hex_float_bits(s, f) result(bits)
      character(len=*), intent(in) :: s
      type(float_fmt_t), intent(in) :: f
      integer(int64) :: bits, mant, e2, pexp, shift, m, rem, half, eres, q
      integer :: i, n, d, nd, b
      logical :: frac, sticky, eneg
      n = len(s)
      mant = 0_int64
      e2 = 0_int64
      nd = 0
      frac = .false.
      sticky = .false.
      i = 3
      do while (i <= n)
         if (s(i:i) == '.') then
            frac = .true.
            i = i + 1
            cycle
         end if
         d = capnp_hex_digit(s(i:i))
         if (d < 0) exit
         if (nd == 0 .and. d == 0) then
            if (frac) e2 = e2 - 4_int64
         else if (nd < 15) then
            mant = mant*16_int64 + int(d, int64)
            nd = nd + 1
            if (frac) e2 = e2 - 4_int64
         else
            if (d /= 0) sticky = .true.
            if (.not. frac) e2 = e2 + 4_int64
         end if
         i = i + 1
      end do
      pexp = 0_int64
      eneg = .false.
      if (i <= n) then
         i = i + 1
         if (s(i:i) == '+' .or. s(i:i) == '-') then
            eneg = s(i:i) == '-'
            i = i + 1
         end if
         do while (i <= n)
            if (pexp < 1000000000000_int64) pexp = pexp*10_int64 + int(capnp_dec_digit(s(i:i)), int64)
            i = i + 1
         end do
         if (eneg) pexp = -pexp
      end if
      bits = 0_int64
      if (mant == 0_int64) return
      e2 = e2 + pexp
      b = 63 - leadz(mant)
      if (b + e2 > f%emax) then
         bits = inf_bits(f)
         return
      end if
      q = int(f%emin - (f%prec - 1), int64)
      shift = max(int(b - (f%prec - 1), int64), q - e2)
      if (shift <= 0_int64) then
         m = shiftl(mant, int(-shift))
      else if (shift > 62_int64) then
         return
      else
         m = shiftr(mant, int(shift))
         rem = mant - shiftl(m, int(shift))
         half = shiftl(1_int64, int(shift) - 1)
         if (rem > half .or. (rem == half .and. (sticky .or. btest(m, 0)))) m = m + 1_int64
      end if
      eres = e2 + shift
      if (m == shiftl(1_int64, f%prec)) then
         m = shiftr(m, 1)
         eres = eres + 1_int64
      end if
      if (m < shiftl(1_int64, f%prec - 1)) then
         bits = m
         return
      end if
      if (eres + f%prec - 1 > f%emax) then
         bits = inf_bits(f)
         return
      end if
      bits = ior(shiftl(eres + int(f%prec - 1 + f%emax, int64), f%mbits), &
                 m - shiftl(1_int64, f%prec - 1))
   end function hex_float_bits

   subroutine capnp_parse_i64(tok, v, err, allow_octal)
      character(len=*), intent(in) :: tok
      integer(int64), intent(out) :: v
      integer, intent(out) :: err
      logical, intent(in), optional :: allow_octal
      integer(int64) :: bits
      logical :: neg, oct
      character(len=:), allocatable :: body
      oct = .false.
      if (present(allow_octal)) oct = allow_octal
      call split_sign(tok, neg, body, err)
      if (err /= CAPNP_OK) return
      call parse_u64_body(body, bits, oct, err)
      if (err /= CAPNP_OK) return
      if (neg) then
         if (bits == int(z'8000000000000000', int64)) then
            v = bits
         else if (iand(bits, int(z'8000000000000000', int64)) /= 0_int64) then
            err = CAPNP_ERR_ARG
         else
            v = -bits
         end if
      else
         if (iand(bits, int(z'8000000000000000', int64)) /= 0_int64) then
            err = CAPNP_ERR_ARG
         else
            v = bits
         end if
      end if
   end subroutine capnp_parse_i64

   subroutine capnp_parse_u64(tok, v, err, allow_octal)
      character(len=*), intent(in) :: tok
      integer(int64), intent(out) :: v
      integer, intent(out) :: err
      logical, intent(in), optional :: allow_octal
      logical :: neg, oct
      character(len=:), allocatable :: body
      oct = .false.
      if (present(allow_octal)) oct = allow_octal
      call split_sign(tok, neg, body, err)
      if (err /= CAPNP_OK) return
      call parse_u64_body(body, v, oct, err)
      if (err /= CAPNP_OK) return
      if (neg .and. v /= 0_int64) err = CAPNP_ERR_ARG
   end subroutine capnp_parse_u64

   logical function capnp_plain_int_list(et, lst, sep, quote64, out, err) result(done)
      type(capnp_ptr_t), intent(in) :: et, lst
      character(len=*), intent(in) :: sep
      logical, intent(in) :: quote64
      character(len=:), allocatable, intent(out) :: out
      integer, intent(out) :: err
      integer :: tw, dmax, n, m, nd, stat, qextra, seplen, i
      integer(int64) :: nlen, need
      logical :: quoted
      character(len=:), allocatable :: buf
      character(len=20) :: tmp
      integer(int8), allocatable :: a8(:)
      integer(int16), allocatable :: a16(:)
      integer(int32), allocatable :: a32(:)
      integer(int64), allocatable :: a64(:)
      done = .false.
      err = CAPNP_OK
      out = ''
      tw = type_which(et)
      select case (tw)
      case (TYPE_INT8); dmax = 4
      case (TYPE_INT16); dmax = 6
      case (TYPE_INT32); dmax = 11
      case (TYPE_INT64); dmax = 20
      case (TYPE_UINT8); dmax = 3
      case (TYPE_UINT16); dmax = 5
      case (TYPE_UINT32); dmax = 10
      case (TYPE_UINT64); dmax = 20
      case default
         return
      end select
      nlen = capnp_list_len(lst)
      if (nlen < 0_int64 .or. nlen > int(huge(n), int64)) return
      n = int(nlen)
      if (n == 0) then
         out = '[]'
         done = .true.
         return
      end if
      quoted = quote64 .and. (tw == TYPE_INT64 .or. tw == TYPE_UINT64)
      qextra = 0
      if (quoted) qextra = 2
      seplen = len(sep)
      need = 2_int64 + int(n, int64)*int(dmax + qextra, int64)
      if (n > 1) need = need + int(n - 1, int64)*int(seplen, int64)
      if (need > int(huge(n), int64)) return
      allocate (character(len=int(need)) :: buf, stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         done = .true.
         return
      end if
      buf(1:1) = '['
      m = 1
      select case (tw)
      case (TYPE_INT8, TYPE_UINT8)
         allocate (a8(0:n - 1), stat=stat)
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            done = .true.
            return
         end if
         call capnp_list_get_items_i8(lst, a8, err)
         if (err /= CAPNP_OK) then
            err = CAPNP_OK
            return
         end if
         do i = 0, n - 1
            call app_sep(i)
            if (tw == TYPE_UINT8) then
               call app_u(int(capnp_u_of_i8(a8(i)), int64))
            else
               call app_s(int(a8(i), int64))
            end if
            if (err /= CAPNP_OK) then
               done = .true.
               return
            end if
         end do
      case (TYPE_INT16, TYPE_UINT16)
         allocate (a16(0:n - 1), stat=stat)
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            done = .true.
            return
         end if
         call capnp_list_get_items_i16(lst, a16, err)
         if (err /= CAPNP_OK) then
            err = CAPNP_OK
            return
         end if
         do i = 0, n - 1
            call app_sep(i)
            if (tw == TYPE_UINT16) then
               call app_u(int(capnp_u_of_i16(a16(i)), int64))
            else
               call app_s(int(a16(i), int64))
            end if
            if (err /= CAPNP_OK) then
               done = .true.
               return
            end if
         end do
      case (TYPE_INT32, TYPE_UINT32)
         allocate (a32(0:n - 1), stat=stat)
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            done = .true.
            return
         end if
         call capnp_list_get_items_i32(lst, a32, err)
         if (err /= CAPNP_OK) then
            err = CAPNP_OK
            return
         end if
         do i = 0, n - 1
            call app_sep(i)
            if (tw == TYPE_UINT32) then
               call app_u(capnp_u_of_i32(a32(i)))
            else
               call app_s(int(a32(i), int64))
            end if
            if (err /= CAPNP_OK) then
               done = .true.
               return
            end if
         end do
      case (TYPE_INT64, TYPE_UINT64)
         allocate (a64(0:n - 1), stat=stat)
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            done = .true.
            return
         end if
         call capnp_list_get_items_i64(lst, a64, err)
         if (err /= CAPNP_OK) then
            err = CAPNP_OK
            return
         end if
         do i = 0, n - 1
            call app_sep(i)
            if (tw == TYPE_UINT64) then
               call app_u(a64(i))
            else
               call app_s(a64(i))
            end if
            if (err /= CAPNP_OK) then
               done = .true.
               return
            end if
         end do
      end select
      if (m >= len(buf)) then
         err = CAPNP_ERR_ALLOC
         done = .true.
         return
      end if
      m = m + 1
      buf(m:m) = ']'
      out = buf(1:m)
      done = .true.
   contains
      subroutine app_sep(k)
         integer, intent(in) :: k
         if (k == 0 .or. err /= CAPNP_OK) return
         if (int(m, int64) + int(seplen, int64) > int(len(buf), int64)) then
            err = CAPNP_ERR_ALLOC
            return
         end if
         buf(m + 1:m + seplen) = sep
         m = m + seplen
      end subroutine app_sep

      subroutine app_u(bits)
         integer(int64), intent(in) :: bits
         integer :: extra
         if (err /= CAPNP_OK) return
         extra = 0
         if (quoted) extra = 2
         call capnp_put_u64(bits, tmp, nd)
         if (int(m, int64) + int(nd + extra, int64) > int(len(buf), int64)) then
            err = CAPNP_ERR_ALLOC
            return
         end if
         if (quoted) then
            m = m + 1
            buf(m:m) = '"'
         end if
         buf(m + 1:m + nd) = tmp(1:nd)
         m = m + nd
         if (quoted) then
            m = m + 1
            buf(m:m) = '"'
         end if
      end subroutine app_u

      subroutine app_s(v)
         integer(int64), intent(in) :: v
         integer :: extra
         if (err /= CAPNP_OK) return
         extra = 0
         if (quoted) extra = 2
         call capnp_put_i64(v, tmp, nd)
         if (int(m, int64) + int(nd + extra, int64) > int(len(buf), int64)) then
            err = CAPNP_ERR_ALLOC
            return
         end if
         if (quoted) then
            m = m + 1
            buf(m:m) = '"'
         end if
         buf(m + 1:m + nd) = tmp(1:nd)
         m = m + nd
         if (quoted) then
            m = m + 1
            buf(m:m) = '"'
         end if
      end subroutine app_s
   end function capnp_plain_int_list

   subroutine capnp_cescape_text(str, out, err)
      character(len=*), intent(in) :: str
      character(len=:), allocatable, intent(out) :: out
      integer, intent(out), optional :: err
      character(len=:), allocatable :: buf
      integer :: m, stat, local
      local = CAPNP_OK
      out = ''
      if (len(str) == 0) then
         if (present(err)) err = local
         return
      end if
      if (int(len(str), int64)*4_int64 > int(huge(m), int64)) then
         local = CAPNP_ERR_ALLOC
         if (present(err)) err = local
         return
      end if
      allocate (character(len=len(str)*4) :: buf, stat=stat)
      if (stat /= 0) then
         local = CAPNP_ERR_ALLOC
         if (present(err)) err = local
         return
      end if
      m = 0
      call escape_span(str, .false., buf, m)
      if (m == 0) then
         out = ''
      else
         out = buf(1:m)
      end if
      if (present(err)) err = local
   end subroutine capnp_cescape_text

   subroutine capnp_cescape_data(bytes, out, err)
      integer(int8), intent(in) :: bytes(:)
      character(len=:), allocatable, intent(out) :: out
      integer, intent(out), optional :: err
      character(len=:), allocatable :: buf
      integer :: n, m, lb, stat, local
      local = CAPNP_OK
      out = ''
      n = size(bytes)
      if (n == 0) then
         if (present(err)) err = local
         return
      end if
      if (int(n, int64)*4_int64 > int(huge(m), int64)) then
         local = CAPNP_ERR_ALLOC
         if (present(err)) err = local
         return
      end if
      allocate (character(len=n*4) :: buf, stat=stat)
      if (stat /= 0) then
         local = CAPNP_ERR_ALLOC
         if (present(err)) err = local
         return
      end if
      m = 0
      lb = lbound(bytes, 1)
      call escape_bytes(bytes, lb, n, buf, m)
      if (m == 0) then
         out = ''
      else
         out = buf(1:m)
      end if
      if (present(err)) err = local
   end subroutine capnp_cescape_data

   !> Decode C-style escapes (1-3 octal digits and \xHH) into a byte string.
   subroutine capnp_cunescape(src, out, err)
      character(len=*), intent(in) :: src
      character(len=:), allocatable, intent(out) :: out
      integer, intent(out) :: err
      character(len=:), allocatable :: buf
      integer :: i, n, m, d, d2, noct, v, stat
      err = CAPNP_OK
      n = len(src)
      if (n == 0) then
         out = ''
         return
      end if
      allocate (character(len=n) :: buf, stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         out = ''
         return
      end if
      m = 0
      i = 1
      do while (i <= n)
         if (src(i:i) /= '\') then
            m = m + 1
            buf(m:m) = src(i:i)
            i = i + 1
            cycle
         end if
         i = i + 1
         if (i > n) then
            err = CAPNP_ERR_ARG
            out = ''
            return
         end if
         select case (src(i:i))
         case ('a'); m = m + 1; buf(m:m) = achar(7)
         case ('b'); m = m + 1; buf(m:m) = achar(8)
         case ('f'); m = m + 1; buf(m:m) = achar(12)
         case ('n'); m = m + 1; buf(m:m) = achar(10)
         case ('r'); m = m + 1; buf(m:m) = achar(13)
         case ('t'); m = m + 1; buf(m:m) = achar(9)
         case ('v'); m = m + 1; buf(m:m) = achar(11)
         case ("'"); m = m + 1; buf(m:m) = "'"
         case ('"'); m = m + 1; buf(m:m) = '"'
         case ('?'); m = m + 1; buf(m:m) = '?'
         case ('\'); m = m + 1; buf(m:m) = '\'
         case ('0':'7')
            v = iachar(src(i:i)) - iachar('0')
            i = i + 1
            noct = 0
            do while (noct < 2 .and. i <= n)
               d = capnp_oct_digit(src(i:i))
               if (d < 0) exit
               v = v*8 + d
               i = i + 1
               noct = noct + 1
            end do
            v = iand(v, 255)
            m = m + 1
            buf(m:m) = achar(v)
            cycle
         case ('x')
            if (i + 2 > n) then
               err = CAPNP_ERR_ARG
               out = ''
               return
            end if
            d = capnp_hex_digit(src(i + 1:i + 1))
            d2 = capnp_hex_digit(src(i + 2:i + 2))
            if (d < 0 .or. d2 < 0) then
               err = CAPNP_ERR_ARG
               out = ''
               return
            end if
            m = m + 1
            buf(m:m) = achar(d*16 + d2)
            i = i + 3
            cycle
         case default
            err = CAPNP_ERR_ARG
            out = ''
            return
         end select
         i = i + 1
      end do
      out = buf(1:m)
   end subroutine capnp_cunescape

   ! --- Schema, brand, default, and builder helpers ---------------------

   function capnp_codec_find_id(schema, id) result(idx)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer(int64), intent(in) :: id
      integer :: idx, i
      idx = 0
      if (.not. schema%loaded) return
      do i = 1, size(schema%nodes)
         if (node_id(schema%nodes(i)) == id) then
            idx = i
            return
         end if
      end do
   end function capnp_codec_find_id

   subroutine capnp_codec_find_field(schema, idx, name, f, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      character(len=*), intent(in) :: name
      type(capnp_ptr_t), intent(out) :: f
      integer, intent(out) :: err
      type(capnp_ptr_t) :: fl
      character(len=:), allocatable :: nm
      integer :: i, n
      err = CAPNP_OK
      f%kind = CAPNP_PK_NULL
      if (.not. schema%loaded .or. .not. allocated(schema%nodes)) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (idx < 1) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (idx > size(schema%nodes)) then
         err = CAPNP_ERR_ARG
         return
      end if
      fl = node_struct_fields(schema%nodes(idx), err)
      if (err /= CAPNP_OK) return
      n = int(capnp_list_len(fl))
      do i = 0, n - 1
         f = capnp_list_get_struct(fl, i, err)
         if (err /= CAPNP_OK) return
         call field_name(f, nm, err)
         if (err /= CAPNP_OK) return
         if (len(nm) == len(name)) then
            if (nm == name) return
         end if
      end do
      err = CAPNP_ERR_ARG
      f%kind = CAPNP_PK_NULL
   end subroutine capnp_codec_find_field

   function capnp_codec_field_present(f, p, err) result(y)
      type(capnp_ptr_t), intent(in) :: f, p
      integer, intent(out) :: err
      logical :: y
      type(capnp_ptr_t) :: t, q
      integer :: tw
      err = CAPNP_OK
      y = .false.
      if (field_which(f) == FIELD_GROUP) then
         y = .true.
         return
      end if
      t = field_slot_type(f, err)
      if (err /= CAPNP_OK) return
      tw = type_which(t)
      select case (tw)
      case (TYPE_ANY_POINTER)
         y = capnp_hasp_checked(p, int(field_slot_offset(f)), err)
      case (TYPE_TEXT, TYPE_DATA, TYPE_LIST, TYPE_STRUCT, TYPE_INTERFACE)
         if (p%kind == CAPNP_PK_NULL) then
            y = .false.
         else
            q = capnp_getp(p, int(field_slot_offset(f)), err)
            y = err == CAPNP_OK .and. q%kind /= CAPNP_PK_NULL
         end if
      case default
         y = .true.
      end select
   end function capnp_codec_field_present

   function capnp_codec_new_struct(p, dw, pw, err) result(q)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: dw, pw
      integer, intent(out) :: err
      type(capnp_ptr_t) :: q
      type(capnp_message_t), pointer :: m
      q%kind = CAPNP_PK_NULL
      if (.not. associated(p%msg)) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (dw < 0 .or. pw < 0 .or. dw > WIRE_STRUCT_MAX .or. pw > WIRE_STRUCT_MAX) then
         err = CAPNP_ERR_ARG
         return
      end if
      call capnp_seg_live(p, err)
      if (err /= CAPNP_OK) return
      m => p%msg
      q = capnp_new_struct(m, dw, pw, err)
   end function capnp_codec_new_struct

   function capnp_codec_alloc_list(parent, et, n, schema, err, env) result(lst)
      type(capnp_ptr_t), intent(in) :: parent, et
      integer, intent(in) :: n
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(out) :: err
      type(capnp_brand_env_t), intent(in), optional :: env
      type(capnp_ptr_t) :: lst, rt
      integer :: tw, idx, dw, pw, es
      integer(int64) :: stride
      lst%kind = CAPNP_PK_NULL
      err = CAPNP_OK
      if (.not. associated(parent%msg)) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (n < 0) then
         err = CAPNP_ERR_ARG
         return
      end if
      rt = et
      if (present(env)) rt = capnp_brand_resolve(env, et)
      tw = type_which(rt)
      if (tw == TYPE_ANY_POINTER) then
         if (type_anyptr_which(rt) == ANYPTR_PARAMETER) then
            err = CAPNP_ERR_ARG
            return
         end if
      end if
      if (tw == TYPE_STRUCT) then
         idx = capnp_codec_find_id(schema, type_type_id(rt))
         if (idx == 0) then
            err = CAPNP_ERR_ARG
            return
         end if
         dw = node_struct_data_words(schema%nodes(idx))
         pw = node_struct_pointer_count(schema%nodes(idx))
         if (dw < 0 .or. pw < 0 .or. dw > WIRE_STRUCT_MAX .or. pw > WIRE_STRUCT_MAX) then
            err = CAPNP_ERR_ARG
            return
         end if
         stride = int(dw, int64) + int(pw, int64)
         if (int(n, int64) > int(WIRE_COMP_MAX, int64)) then
            err = CAPNP_ERR_ALLOC
            return
         end if
         if (stride > 0_int64) then
            if (int(n, int64) > (int(WIRE_LIST_MAX, int64) - 1_int64)/stride) then
               err = CAPNP_ERR_ALLOC
               return
            end if
         end if
         call capnp_seg_live(parent, err)
         if (err /= CAPNP_OK) return
         lst = capnp_new_composite_list(parent%msg, int(n, int64), dw, pw, err)
      else
         es = capnp_codec_elem_esize(tw)
         if (es < 0) then
            err = CAPNP_ERR_KIND
            return
         end if
         if (n > WIRE_LIST_MAX) then
            err = CAPNP_ERR_ALLOC
            return
         end if
         call capnp_seg_live(parent, err)
         if (err /= CAPNP_OK) return
         lst = capnp_new_list(parent%msg, es, int(n, int64), err)
      end if
   end function capnp_codec_alloc_list

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function capnp_codec_elem_esize(tw) result(es)
      integer, intent(in) :: tw
      integer :: es
      select case (tw)
      case (TYPE_VOID); es = CAPNP_SZ_VOID
      case (TYPE_BOOL); es = CAPNP_SZ_BIT
      case (TYPE_INT8, TYPE_UINT8); es = CAPNP_SZ_BYTE
      case (TYPE_INT16, TYPE_UINT16, TYPE_ENUM); es = CAPNP_SZ_TWO
      case (TYPE_INT32, TYPE_UINT32, TYPE_FLOAT32); es = CAPNP_SZ_FOUR
      case (TYPE_INT64, TYPE_UINT64, TYPE_FLOAT64); es = CAPNP_SZ_EIGHT
      case (TYPE_TEXT, TYPE_DATA, TYPE_LIST, TYPE_ANY_POINTER, TYPE_INTERFACE)
         es = CAPNP_SZ_PTR
      case default; es = -1
      end select
   end function capnp_codec_elem_esize

   !> True when a wire list can be read as expect (a CAPNP_SZ_* code).
   !> Composite is the code for a struct list. Matches the reader checks
   !> in layout.c++: a data element may be wider, a pointer list needs a
   !> pointer, and a bit list upgrades to nothing else.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function capnp_list_fits(p, expect) result(ok)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: expect
      logical :: ok
      integer :: wb, eb
      ok = .false.
      if (p%kind /= CAPNP_PK_LIST) return
      if (p%esize == CAPNP_SZ_COMPOSITE) then
         select case (expect)
         case (CAPNP_SZ_VOID, CAPNP_SZ_COMPOSITE)
            ok = .true.
         case (CAPNP_SZ_BYTE, CAPNP_SZ_TWO, CAPNP_SZ_FOUR, CAPNP_SZ_EIGHT)
            ok = p%dwords >= 1
         case (CAPNP_SZ_PTR)
            ok = p%pwords >= 1
         end select
         return
      end if
      ! capnp_list_get_bool reads packed bits from any data list. The
      ! reverse conversion would require more bits than each element owns.
      if (p%esize == CAPNP_SZ_BIT) then
         ok = expect == CAPNP_SZ_BIT
         return
      end if
      if (p%esize == CAPNP_SZ_PTR) then
         ok = expect == CAPNP_SZ_PTR .or. expect == CAPNP_SZ_COMPOSITE
         return
      end if
      if (expect == CAPNP_SZ_PTR) return
      if (expect == CAPNP_SZ_COMPOSITE .or. expect == CAPNP_SZ_VOID) then
         ok = p%esize == CAPNP_SZ_VOID .or. p%esize == CAPNP_SZ_BYTE .or. &
              p%esize == CAPNP_SZ_TWO .or. p%esize == CAPNP_SZ_FOUR .or. &
              p%esize == CAPNP_SZ_EIGHT
         return
      end if
      wb = fit_bits(p%esize)
      eb = fit_bits(expect)
      ok = eb > 0 .and. wb > 0 .and. eb <= wb
   end function capnp_list_fits

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function fit_bits(esize) result(bits)
      integer, intent(in) :: esize
      integer :: bits
      select case (esize)
      case (CAPNP_SZ_BIT); bits = 1
      case (CAPNP_SZ_BYTE); bits = 8
      case (CAPNP_SZ_TWO); bits = 16
      case (CAPNP_SZ_FOUR); bits = 32
      case (CAPNP_SZ_EIGHT); bits = 64
      case default; bits = 0
      end select
   end function fit_bits

   function capnp_brand_resolve(env, t) result(rt)
      type(capnp_brand_env_t), intent(in) :: env
      type(capnp_ptr_t), intent(in) :: t
      type(capnp_ptr_t) :: rt
      integer(int64) :: sid
      integer :: pidx, i, step
      logical :: hit
      rt = t
      if (.not. allocated(env%scopes)) return
      do step = 1, 16
         if (type_which(rt) /= TYPE_ANY_POINTER) return
         if (type_anyptr_which(rt) /= ANYPTR_PARAMETER) return
         sid = type_param_scope_id(rt)
         pidx = type_param_index(rt) + 1
         hit = .false.
         do i = 1, size(env%scopes)
            if (env%scopes(i)%id /= sid) cycle
            if (allocated(env%scopes(i)%params)) then
               if (pidx >= 1 .and. pidx <= size(env%scopes(i)%params)) then
                  if (env%scopes(i)%params(pidx)%bound) then
                     rt = env%scopes(i)%params(pidx)%typ
                     hit = .true.
                  end if
               end if
            end if
            exit
         end do
         if (.not. hit) return
      end do
   end function capnp_brand_resolve

   subroutine capnp_brand_enter(parent_env, t, child_env, err)
      type(capnp_brand_env_t), intent(in) :: parent_env
      type(capnp_ptr_t), intent(in) :: t
      type(capnp_brand_env_t), intent(out) :: child_env
      integer, intent(out) :: err
      type(capnp_dyn_brand_t) :: b
      type(brand_scope_t) :: entry
      type(brand_scope_t), allocatable :: grown(:)
      integer :: i, j, k, nb, nsc, pos
      err = CAPNP_OK
      if (allocated(parent_env%scopes)) then
         nsc = size(parent_env%scopes)
         allocate (child_env%scopes(nsc))
         do i = 1, nsc
            call copy_brand_scope(child_env%scopes(i), parent_env%scopes(i))
         end do
      else
         allocate (child_env%scopes(0))
      end if
      call capnp_dyn_load_brand(t, b, err)
      if (err /= CAPNP_OK) return
      if (.not. allocated(b%scopes)) return
      do i = 1, size(b%scopes)
         if (b%scopes(i)%inherited) cycle
         entry%id = b%scopes(i)%id
         if (allocated(entry%params)) deallocate (entry%params)
         if (allocated(b%scopes(i)%bindings)) then
            nb = size(b%scopes(i)%bindings)
         else
            nb = 0
         end if
         allocate (entry%params(nb))
         do j = 1, nb
            if (b%scopes(i)%bindings(j)%unbound) then
               entry%params(j)%bound = .false.
            else
               entry%params(j)%bound = .true.
               entry%params(j)%typ = capnp_brand_resolve(parent_env, b%scopes(i)%bindings(j)%type)
            end if
         end do
         pos = 0
         do k = 1, size(child_env%scopes)
            if (child_env%scopes(k)%id == entry%id) then
               pos = k
               exit
            end if
         end do
         if (pos > 0) then
            call copy_brand_scope(child_env%scopes(pos), entry)
         else
            nsc = size(child_env%scopes)
            allocate (grown(nsc + 1))
            do k = 1, nsc
               call copy_brand_scope(grown(k), child_env%scopes(k))
            end do
            call copy_brand_scope(grown(nsc + 1), entry)
            call move_alloc(grown, child_env%scopes)
         end if
      end do
   end subroutine capnp_brand_enter

   !> Copy one scope without intrinsic assignment. flang 18 follows the
   !> message pointer inside a nested handle and assigns that message again.
   subroutine copy_brand_scope(dst, src)
      type(brand_scope_t), intent(out) :: dst
      type(brand_scope_t), intent(in) :: src
      integer :: j
      dst%id = src%id
      if (.not. allocated(src%params)) return
      allocate (dst%params(size(src%params)))
      do j = 1, size(src%params)
         dst%params(j)%bound = src%params(j)%bound
         dst%params(j)%typ = src%params(j)%typ
      end do
   end subroutine copy_brand_scope

   function capnp_def_bool(dv) result(d)
      type(capnp_ptr_t), intent(in) :: dv
      logical :: d
      d = .false.
      if (dv%kind /= CAPNP_PK_NULL) d = value_bool(dv)
   end function capnp_def_bool

   function capnp_def_i8(dv) result(d)
      type(capnp_ptr_t), intent(in) :: dv
      integer(int8) :: d
      d = 0_int8
      if (dv%kind /= CAPNP_PK_NULL) d = value_i8(dv)
   end function capnp_def_i8

   function capnp_def_i16(dv) result(d)
      type(capnp_ptr_t), intent(in) :: dv
      integer(int16) :: d
      d = 0_int16
      if (dv%kind /= CAPNP_PK_NULL) d = value_i16(dv)
   end function capnp_def_i16

   function capnp_def_i32(dv) result(d)
      type(capnp_ptr_t), intent(in) :: dv
      integer(int32) :: d
      d = 0_int32
      if (dv%kind /= CAPNP_PK_NULL) d = value_i32(dv)
   end function capnp_def_i32

   function capnp_def_i64(dv) result(d)
      type(capnp_ptr_t), intent(in) :: dv
      integer(int64) :: d
      d = 0_int64
      if (dv%kind /= CAPNP_PK_NULL) d = value_i64(dv)
   end function capnp_def_i64

   function capnp_def_u8(dv) result(d)
      type(capnp_ptr_t), intent(in) :: dv
      integer(int16) :: d
      d = 0_int16
      if (dv%kind /= CAPNP_PK_NULL) d = value_u8(dv)
   end function capnp_def_u8

   function capnp_def_u16(dv) result(d)
      type(capnp_ptr_t), intent(in) :: dv
      integer(int32) :: d
      d = 0_int32
      if (dv%kind /= CAPNP_PK_NULL) d = value_u16(dv)
   end function capnp_def_u16

   function capnp_def_u32(dv) result(d)
      type(capnp_ptr_t), intent(in) :: dv
      integer(int64) :: d
      d = 0_int64
      if (dv%kind /= CAPNP_PK_NULL) d = value_u32(dv)
   end function capnp_def_u32

   function capnp_def_f32(dv) result(d)
      type(capnp_ptr_t), intent(in) :: dv
      real(real32) :: d
      d = 0.0_real32
      if (dv%kind /= CAPNP_PK_NULL) d = value_f32(dv)
   end function capnp_def_f32

   function capnp_def_f64(dv) result(d)
      type(capnp_ptr_t), intent(in) :: dv
      real(real64) :: d
      d = 0.0_real64
      if (dv%kind /= CAPNP_PK_NULL) d = value_f64(dv)
   end function capnp_def_f64

   subroutine capnp_put_signed(p, off, tw, iv, in_list, ix, dv, err)
      type(capnp_ptr_t), intent(in) :: p, dv
      integer(int64), intent(in) :: off, iv, ix
      integer, intent(in) :: tw
      logical, intent(in) :: in_list
      integer, intent(out) :: err
      integer(int64) :: stored
      logical :: clamped
      err = CAPNP_OK
      stored = iv
      clamped = .false.
      select case (tw)
      case (TYPE_INT8)
         if (iv > 127_int64) then
            stored = 127_int64
            clamped = .true.
         else if (iv < -128_int64) then
            stored = -128_int64
            clamped = .true.
         end if
         if (in_list) then
            call capnp_list_set_i8(p, ix, int(stored, int8), err)
         else
            call capnp_set_i8(p, off, int(stored, int8), err, default=capnp_def_i8(dv))
         end if
      case (TYPE_INT16)
         if (iv > 32767_int64) then
            stored = 32767_int64
            clamped = .true.
         else if (iv < -32768_int64) then
            stored = -32768_int64
            clamped = .true.
         end if
         if (in_list) then
            call capnp_list_set_i16(p, ix, int(stored, int16), err)
         else
            call capnp_set_i16(p, off*2_int64, int(stored, int16), err, default=capnp_def_i16(dv))
         end if
      case (TYPE_INT32)
         if (iv > 2147483647_int64) then
            stored = 2147483647_int64
            clamped = .true.
         else if (iv < -2147483648_int64) then
            stored = -2147483648_int64
            clamped = .true.
         end if
         if (in_list) then
            call capnp_list_set_i32(p, ix, int(stored, int32), err)
         else
            call capnp_set_i32(p, off*4_int64, int(stored, int32), err, default=capnp_def_i32(dv))
         end if
      case (TYPE_INT64)
         if (in_list) then
            call capnp_list_set_i64(p, ix, iv, err)
         else
            call capnp_set_i64(p, off*8_int64, iv, err, default=capnp_def_i64(dv))
         end if
      case default
         err = CAPNP_ERR_KIND
      end select
      if (err == CAPNP_OK .and. clamped) err = CAPNP_ERR_ARG
   end subroutine capnp_put_signed

   subroutine capnp_put_unsigned(p, off, tw, uv, in_list, ix, dv, err)
      type(capnp_ptr_t), intent(in) :: p, dv
      integer(int64), intent(in) :: off, uv, ix
      integer, intent(in) :: tw
      logical, intent(in) :: in_list
      integer, intent(out) :: err
      integer(int64) :: stored
      logical :: clamped
      err = CAPNP_OK
      stored = uv
      clamped = .false.
      ! uv is a uint64 bit pattern. The sign bit means at least 2^63.
      select case (tw)
      case (TYPE_UINT8)
         if (uv < 0_int64) then
            stored = 255_int64
            clamped = .true.
         else if (uv > 255_int64) then
            stored = 255_int64
            clamped = .true.
         end if
         if (in_list) then
            call capnp_list_set_i8(p, ix, capnp_as_i8(int(stored)), err)
         else
            call capnp_set_u8(p, off, int(stored, int16), err, default=capnp_def_u8(dv))
         end if
      case (TYPE_UINT16)
         if (uv < 0_int64) then
            stored = 65535_int64
            clamped = .true.
         else if (uv > 65535_int64) then
            stored = 65535_int64
            clamped = .true.
         end if
         if (in_list) then
            call capnp_list_set_i16(p, ix, capnp_as_i16(int(stored)), err)
         else
            call capnp_set_u16(p, off*2_int64, int(stored, int32), err, default=capnp_def_u16(dv))
         end if
      case (TYPE_UINT32)
         if (uv < 0_int64) then
            stored = 4294967295_int64
            clamped = .true.
         else if (uv > 4294967295_int64) then
            stored = 4294967295_int64
            clamped = .true.
         end if
         if (in_list) then
            call capnp_list_set_i32(p, ix, capnp_as_i32u(stored), err)
         else
            call capnp_set_u32(p, off*4_int64, stored, err, default=capnp_def_u32(dv))
         end if
      case (TYPE_UINT64)
         if (in_list) then
            call capnp_list_set_i64(p, ix, uv, err)
         else
            call capnp_set_i64(p, off*8_int64, uv, err, default=capnp_def_i64(dv))
         end if
      case default
         err = CAPNP_ERR_KIND
      end select
      if (err == CAPNP_OK .and. clamped) err = CAPNP_ERR_ARG
   end subroutine capnp_put_unsigned

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function capnp_as_i8(u) result(v)
      integer, intent(in) :: u
      integer(int8) :: v
      integer :: x
      x = iand(u, 255)
      if (x >= 128) then
         v = int(x - 256, int8)
      else
         v = int(x, int8)
      end if
   end function capnp_as_i8

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function capnp_as_i16(u) result(v)
      integer, intent(in) :: u
      integer(int16) :: v
      integer :: x
      x = iand(u, 65535)
      if (x >= 32768) then
         v = int(x - 65536, int16)
      else
         v = int(x, int16)
      end if
   end function capnp_as_i16

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function capnp_as_i32u(u) result(v)
      integer(int64), intent(in) :: u
      integer(int32) :: v
      integer(int64) :: x
      x = iand(u, 4294967295_int64)
      if (x > 2147483647_int64) then
         v = int(x - 4294967296_int64, int32)
      else
         v = int(x, int32)
      end if
   end function capnp_as_i32u

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function capnp_u_of_i8(s) result(u)
      integer(int8), intent(in) :: s
      integer :: u
      u = iand(int(s, int32), 255)
   end function capnp_u_of_i8

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function capnp_u_of_i16(s) result(u)
      integer(int16), intent(in) :: s
      integer :: u
      u = iand(int(s, int32), 65535)
   end function capnp_u_of_i16

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function capnp_u_of_i32(s) result(u)
      integer(int32), intent(in) :: s
      integer(int64) :: u
      u = iand(int(s, int64), 4294967295_int64)
   end function capnp_u_of_i32

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function capnp_u64_to_f64(bits) result(x)
      integer(int64), intent(in) :: bits
      real(real64) :: x
      integer(int64) :: half
      if (iand(bits, int(z'8000000000000000', int64)) == 0_int64) then
         x = real(bits, real64)
      else
         half = ior(iand(shiftr(bits, 1), int(z'7fffffffffffffff', int64)), iand(bits, 1_int64))
         x = real(half, real64)*2.0_real64
      end if
   end function capnp_u64_to_f64

   subroutine capnp_f64_to_u64(x, uv, err)
      real(real64), intent(in) :: x
      integer(int64), intent(out) :: uv
      integer, intent(out) :: err
      real(real64), parameter :: two63 = 9223372036854775808.0_real64
      real(real64), parameter :: max_u64_f64 = 18446744073709549568.0_real64
      err = CAPNP_OK
      uv = 0_int64
      if (.not. ieee_is_finite(x)) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (x < 0.0_real64 .or. x > max_u64_f64 .or. abs(x - aint(x)) > 0.0_real64) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (x < two63) then
         uv = int(x, int64)
      else
         uv = ieor(int(x - two63, int64), int(z'8000000000000000', int64))
      end if
   end subroutine capnp_f64_to_u64

   subroutine capnp_f64_to_i64(x, iv, err)
      real(real64), intent(in) :: x
      integer(int64), intent(out) :: iv
      integer, intent(out) :: err
      real(real64), parameter :: min_i64_f64 = -9223372036854775808.0_real64
      real(real64), parameter :: max_i64_f64 = 9223372036854774784.0_real64
      err = CAPNP_OK
      iv = 0_int64
      if (.not. ieee_is_finite(x)) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (x < min_i64_f64 .or. x > max_i64_f64 .or. abs(x - aint(x)) > 0.0_real64) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (.not. (x > min_i64_f64)) then
         iv = int(z'8000000000000000', int64)
      else
         iv = int(x, int64)
      end if
   end subroutine capnp_f64_to_i64


   subroutine sig_pow5_init()
      integer :: k, i
      integer(int64) :: acc, carry
      if (sig_pow5_ready) return
      sig_pow5 = 0_int64
      sig_pow5(1, 0) = 1_int64
      do k = 1, SIG_PMAX
         carry = 0_int64
         do i = 1, SIG_LIMB
            acc = sig_pow5(i, k - 1)*5_int64 + carry
            sig_pow5(i, k) = iand(acc, SIG_MASK)
            carry = shiftr(acc, 32)
         end do
      end do
      sig_pow5_ready = .true.
   end subroutine sig_pow5_init

   subroutine sig_shl(a, bits)
      integer(int64), intent(inout) :: a(SIG_LIMB)
      integer, intent(in) :: bits
      integer :: words, b, i
      integer(int64) :: carry, cur
      if (bits <= 0) return
      words = bits/32
      b = mod(bits, 32)
      if (words > 0) then
         if (words >= SIG_LIMB) then
            a = 0_int64
            return
         end if
         do i = SIG_LIMB, words + 1, -1
            a(i) = a(i - words)
         end do
         do i = 1, words
            a(i) = 0_int64
         end do
      end if
      if (b == 0) return
      carry = 0_int64
      do i = 1, SIG_LIMB
         cur = a(i)
         a(i) = ior(iand(shiftl(cur, b), SIG_MASK), carry)
         carry = shiftr(cur, 32 - b)
      end do
   end subroutine sig_shl

   subroutine sig_shift_copy(src, bits, dst, lost)
      integer(int64), intent(in) :: src(SIG_LIMB)
      integer, intent(in) :: bits
      integer(int64), intent(out) :: dst(SIG_LIMB)
      logical, intent(out) :: lost
      integer :: i, words, b
      integer(int64) :: carry, cur
      dst = src
      lost = .false.
      if (bits <= 0) return
      words = bits/32
      b = mod(bits, 32)
      if (words > 0) then
         if (words >= SIG_LIMB) then
            lost = any(src /= 0_int64)
            dst = 0_int64
            return
         end if
         do i = SIG_LIMB, SIG_LIMB - words + 1, -1
            if (src(i) /= 0_int64) lost = .true.
         end do
         do i = SIG_LIMB, words + 1, -1
            dst(i) = src(i - words)
         end do
         do i = 1, words
            dst(i) = 0_int64
         end do
      end if
      if (b == 0) return
      carry = 0_int64
      do i = 1, SIG_LIMB
         cur = dst(i)
         dst(i) = ior(iand(shiftl(cur, b), SIG_MASK), carry)
         carry = shiftr(cur, 32 - b)
      end do
      if (carry /= 0_int64) lost = .true.
   end subroutine sig_shift_copy

   function sig_ge(a, b) result(y)
      integer(int64), intent(in) :: a(SIG_LIMB), b(SIG_LIMB)
      logical :: y
      integer :: i
      y = .true.
      do i = SIG_LIMB, 1, -1
         if (a(i) /= b(i)) then
            y = a(i) > b(i)
            return
         end if
      end do
   end function sig_ge

   function sig_eq(a, b) result(y)
      integer(int64), intent(in) :: a(SIG_LIMB), b(SIG_LIMB)
      logical :: y
      y = all(a == b)
   end function sig_eq

   subroutine sig_sub(a, b)
      integer(int64), intent(inout) :: a(SIG_LIMB)
      integer(int64), intent(in) :: b(SIG_LIMB)
      integer(int64) :: d, borrow
      integer :: i
      borrow = 0_int64
      do i = 1, SIG_LIMB
         d = a(i) - b(i) - borrow
         if (d < 0_int64) then
            d = d + 4294967296_int64
            borrow = 1_int64
         else
            borrow = 0_int64
         end if
         a(i) = d
      end do
   end subroutine sig_sub

   subroutine sig_mul_mant(mant, k, out)
      integer(int64), intent(in) :: mant
      integer, intent(in) :: k
      integer(int64), intent(out) :: out(SIG_LIMB)
      integer(int64) :: lo, hi, acc, carry, pl, ph
      integer :: i
      ! Products stay below 2^48, so no sum overflows integer(int64).
      lo = iand(mant, SIG_MASK)
      hi = shiftr(mant, 32)
      carry = 0_int64
      do i = 1, SIG_LIMB
         pl = sig_pow5(i, k)*iand(lo, 65535_int64)
         ph = sig_pow5(i, k)*shiftr(lo, 16)
         acc = pl + shiftl(iand(ph, 65535_int64), 16) + carry
         out(i) = iand(acc, SIG_MASK)
         carry = shiftr(acc, 32) + shiftr(ph, 16)
      end do
      if (hi == 0_int64) return
      carry = 0_int64
      do i = 1, SIG_LIMB - 1
         pl = sig_pow5(i, k)*iand(hi, 65535_int64)
         ph = sig_pow5(i, k)*shiftr(hi, 16)
         acc = out(i + 1) + pl + shiftl(iand(ph, 65535_int64), 16) + carry
         out(i + 1) = iand(acc, SIG_MASK)
         carry = shiftr(acc, 32) + shiftr(ph, 16)
      end do
   end subroutine sig_mul_mant

   function sig_u64_ndig(v) result(n)
      integer(int64), intent(in) :: v
      integer :: n
      integer(int64) :: x
      x = v
      n = 1
      do while (x >= 10_int64)
         x = x/10_int64
         n = n + 1
      end do
   end function sig_u64_ndig

   subroutine sig_u64_digits(v, buf, n)
      integer(int64), intent(in) :: v
      character(len=*), intent(out) :: buf
      integer, intent(out) :: n
      integer(int64) :: x
      character(len=24) :: rev
      integer :: i
      x = v
      n = 0
      do
         n = n + 1
         rev(n:n) = achar(iachar('0') + int(mod(x, 10_int64)))
         x = x/10_int64
         if (x == 0_int64) exit
      end do
      do i = 1, n
         buf(i:i) = rev(n - i + 1:n - i + 1)
      end do
   end subroutine sig_u64_digits

   subroutine sig_div_round(num, den, q, ok)
      integer(int64), intent(in) :: num(SIG_LIMB), den(SIG_LIMB)
      integer(int64), intent(out) :: q
      logical, intent(out) :: ok
      integer(int64) :: rem(SIG_LIMB), sh(SIG_LIMB), twice(SIG_LIMB)
      integer :: bit
      logical :: lost
      q = 0_int64
      ok = .true.
      if (all(den == 0_int64)) then
         ok = .false.
         return
      end if
      rem = num
      do bit = 60, 0, -1
         call sig_shift_copy(den, bit, sh, lost)
         if (lost) cycle
         if (sig_ge(rem, sh)) then
            call sig_sub(rem, sh)
            q = ior(q, shiftl(1_int64, bit))
         end if
      end do
      call sig_shift_copy(rem, 1, twice, lost)
      if (lost) then
         q = q + 1_int64
      else if (sig_eq(twice, den)) then
         if (iand(q, 1_int64) == 1_int64) q = q + 1_int64
      else if (sig_ge(twice, den)) then
         q = q + 1_int64
      end if
   end subroutine sig_div_round

   subroutine sig_scaled(mant, e2, prec, est, iv, ok)
      integer(int64), intent(in) :: mant
      integer, intent(in) :: e2, prec, est
      integer(int64), intent(out) :: iv
      logical, intent(out) :: ok
      integer(int64) :: num(SIG_LIMB), den(SIG_LIMB)
      integer :: k, sh, ke
      iv = 0_int64
      ok = .false.
      call sig_pow5_init()
      k = prec - 1 - est
      if (k > SIG_PMAX .or. k < -SIG_PMAX) return
      if (k >= 0) then
         call sig_mul_mant(mant, k, num)
         sh = e2 + k
         if (sh >= 0) then
            if (sh >= SIG_LIMB*32) return
            call sig_shl(num, sh)
            if (any(num(3:) /= 0_int64)) return
            iv = ior(num(1), shiftl(num(2), 32))
            if (iv < 0_int64) return
            ok = .true.
            return
         end if
         if (-sh >= SIG_LIMB*32) return
         den = 0_int64
         den(1) = 1_int64
         call sig_shl(den, -sh)
         call sig_div_round(num, den, iv, ok)
         return
      end if
      ke = -k
      den = sig_pow5(:, ke)
      num = 0_int64
      num(1) = iand(mant, SIG_MASK)
      num(2) = shiftr(mant, 32)
      sh = e2 + k
      if (sh >= 0) then
         if (sh >= SIG_LIMB*32) return
         call sig_shl(num, sh)
      else
         if (-sh >= SIG_LIMB*32) return
         call sig_shl(den, -sh)
      end if
      call sig_div_round(num, den, iv, ok)
   end subroutine sig_scaled

   subroutine sig_digits(val, prec, digits, m, exp10)
      real(real64), intent(in) :: val
      integer, intent(in) :: prec
      character(len=*), intent(out) :: digits
      integer, intent(out) :: m, exp10
      integer(int64) :: bits, mant, mm, iv, p5
      integer :: expb, e2, ee, tz, ke, est, iter, i
      real(real64) :: lg
      logical :: ok
      m = 0
      exp10 = 0
      digits = ''
      bits = iand(transfer(val, 0_int64), int(z'7fffffffffffffff', int64))
      expb = int(iand(shiftr(bits, 52), 2047_int64))
      mant = iand(bits, 4503599627370495_int64)
      if (expb == 0) then
         if (mant == 0_int64) return
         e2 = -1074
      else
         mant = ior(mant, 4503599627370496_int64)
         e2 = expb - 1075
      end if
      mm = mant
      ee = e2
      tz = trailz(mm)
      mm = shiftr(mm, tz)
      ee = ee + tz
      if (ee >= 0 .and. ee < 62) then
         if (shiftr(mm, 62 - ee) == 0_int64) then
            iv = shiftl(mm, ee)
            call sig_u64_digits(iv, digits, m)
            if (m <= prec) then
               exp10 = m - 1
               return
            end if
         end if
      else if (ee < 0 .and. ee >= -22) then
         ke = -ee
         p5 = 1_int64
         do i = 1, ke
            p5 = p5*5_int64
         end do
         if (p5 > 0_int64 .and. mm <= huge(mm)/p5) then
            iv = mm*p5
            call sig_u64_digits(iv, digits, m)
            if (m <= prec) then
               exp10 = m - 1 - ke
               return
            end if
         end if
      end if
      lg = log10(val)
      est = int(lg)
      if (lg < 0.0_real64) then
         if (real(est, real64) /= lg) est = est - 1
      end if
      do iter = 1, 6
         call sig_scaled(mant, e2, prec, est, iv, ok)
         if (.not. ok .or. iv <= 0_int64) then
            est = est + 1
            cycle
         end if
         m = sig_u64_ndig(iv)
         if (m > prec) then
            est = est + 1
            cycle
         end if
         if (m < prec) then
            est = est - 1
            cycle
         end if
         call sig_u64_digits(iv, digits, m)
         exp10 = est
         return
      end do
      m = 0
   end subroutine sig_digits

   subroutine fmt_g_buf(val, prec, dst, n)
      real(real64), intent(in) :: val
      integer, intent(in) :: prec
      character(len=*), intent(out) :: dst
      integer, intent(out) :: n
      character(len=64) :: digits, epart
      integer :: m, exp10, aexp, p, ne, z
      logical :: neg
      n = 1
      dst(1:1) = '0'
      neg = neg_bit64(val)
      if (iand(transfer(val, 0_int64), int(z'7fffffffffffffff', int64)) == 0_int64) then
         if (neg) then
            dst(1:2) = '-0'
            n = 2
         end if
         return
      end if
      call sig_digits(abs(val), prec, digits, m, exp10)
      if (m < 1) return
      do while (m > 1)
         if (digits(m:m) /= '0') exit
         m = m - 1
      end do
      p = 1
      if (neg) then
         dst(1:1) = '-'
         p = 2
      end if
      if (exp10 >= -4 .and. exp10 < prec) then
         if (exp10 >= m - 1) then
            dst(p:p + m - 1) = digits(1:m)
            p = p + m
            z = exp10 - (m - 1)
            do ne = 1, z
               dst(p:p) = '0'
               p = p + 1
            end do
         else if (exp10 >= 0) then
            dst(p:p + exp10) = digits(1:exp10 + 1)
            p = p + exp10 + 1
            dst(p:p) = '.'
            p = p + 1
            z = m - exp10 - 1
            dst(p:p + z - 1) = digits(exp10 + 2:m)
            p = p + z
         else
            dst(p:p + 1) = '0.'
            p = p + 2
            z = -exp10 - 1
            do ne = 1, z
               dst(p:p) = '0'
               p = p + 1
            end do
            dst(p:p + m - 1) = digits(1:m)
            p = p + m
         end if
      else
         dst(p:p) = digits(1:1)
         p = p + 1
         if (m > 1) then
            dst(p:p) = '.'
            p = p + 1
            dst(p:p + m - 2) = digits(2:m)
            p = p + m - 1
         end if
         aexp = abs(exp10)
         if (exp10 < 0) then
            dst(p:p + 1) = 'e-'
            p = p + 2
         else
            dst(p:p) = 'e'
            p = p + 1
         end if
         if (aexp < 100) then
            dst(p:p) = achar(iachar('0') + aexp/10)
            dst(p + 1:p + 1) = achar(iachar('0') + mod(aexp, 10))
            p = p + 2
         else
            write (epart, '(i0)') aexp
            ne = len_trim(epart)
            dst(p:p + ne - 1) = epart(1:ne)
            p = p + ne
         end if
      end if
      n = p - 1
   end subroutine fmt_g_buf

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function neg_bit64(x) result(y)
      real(real64), intent(in) :: x
      logical :: y
      y = iand(transfer(x, 0_int64), int(z'8000000000000000', int64)) /= 0_int64
   end function neg_bit64

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function neg_bit32(x) result(y)
      real(real32), intent(in) :: x
      logical :: y
      y = iand(transfer(x, 0_int32), int(z'80000000', int32)) /= 0_int32
   end function neg_bit32

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function f64_same(a, b) result(y)
      real(real64), intent(in) :: a, b
      logical :: y
      integer(int64) :: ba, bb
      ba = transfer(a, 0_int64)
      bb = transfer(b, 0_int64)
      if (ba == bb) then
         y = .true.
      else
         y = iand(ba, int(z'7fffffffffffffff', int64)) == 0_int64 .and. &
             iand(bb, int(z'7fffffffffffffff', int64)) == 0_int64
      end if
   end function f64_same

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function f32_subnormal(x) result(y)
      real(real32), intent(in) :: x
      logical :: y
      integer(int32) :: bits
      bits = iand(transfer(x, 0_int32), int(z'7fffffff', int32))
      y = bits > 0_int32 .and. bits < int(z'00800000', int32)
   end function f32_subnormal

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function f32_same(a, b) result(y)
      real(real32), intent(in) :: a, b
      logical :: y
      integer(int32) :: ba, bb
      ba = transfer(a, 0_int32)
      bb = transfer(b, 0_int32)
      if (ba == bb) then
         y = .true.
      else
         y = iand(ba, int(z'7fffffff', int32)) == 0_int32 .and. &
             iand(bb, int(z'7fffffff', int32)) == 0_int32
      end if
   end function f32_same

   subroutine u64_divmod100(bits, q, r)
      integer(int64), intent(in) :: bits
      integer(int64), intent(out) :: q
      integer, intent(out) :: r
      integer(int64) :: hi, lo, rest, hi_div, lo_div
      hi = iand(shiftr(bits, 32), 4294967295_int64)
      lo = iand(bits, 4294967295_int64)
      hi_div = hi/100_int64
      rest = mod(hi, 100_int64)*4294967296_int64 + lo
      lo_div = rest/100_int64
      r = int(mod(rest, 100_int64))
      q = ior(shiftl(hi_div, 32), lo_div)
   end subroutine u64_divmod100

   function zero_byte(v) result(yes)
      integer(int64), intent(in) :: v
      integer(int64) :: x
      logical :: yes
      x = iand(iand(v - int(z'0101010101010101', int64), not(v)), &
               int(z'8080808080808080', int64))
      yes = x /= 0_int64
   end function zero_byte

   function word_needs_escape(w, binary) result(hit)
      integer(int64), intent(in) :: w
      logical, intent(in) :: binary
      logical :: hit
      integer(int64), parameter :: m_e0 = int(z'E0E0E0E0E0E0E0E0', int64)
      integer(int64), parameter :: m_22 = int(z'2222222222222222', int64)
      integer(int64), parameter :: m_27 = int(z'2727272727272727', int64)
      integer(int64), parameter :: m_5c = int(z'5C5C5C5C5C5C5C5C', int64)
      integer(int64), parameter :: m_7f = int(z'7F7F7F7F7F7F7F7F', int64)
      integer(int64), parameter :: m_80 = int(z'8080808080808080', int64)
      hit = zero_byte(iand(w, m_e0))
      if (hit) return
      hit = zero_byte(ieor(w, m_22))
      if (hit) return
      hit = zero_byte(ieor(w, m_5c))
      if (hit) return
      hit = zero_byte(ieor(w, m_27))
      if (hit) return
      hit = zero_byte(ieor(w, m_7f))
      if (hit) return
      if (binary) hit = iand(w, m_80) /= 0_int64
   end function word_needs_escape

   subroutine escape_span(str, binary, buf, m)
      character(len=*), intent(in) :: str
      logical, intent(in) :: binary
      character(len=*), intent(inout) :: buf
      integer, intent(inout) :: m
      integer :: i, j, n
      integer(int64) :: w
      n = len(str)
      i = 1
      do while (i + 7 <= n)
         w = transfer(str(i:i + 7), 0_int64)
         if (.not. word_needs_escape(w, binary)) then
            buf(m + 1:m + 8) = str(i:i + 7)
            m = m + 8
         else
            do j = 0, 7
               call escape_byte(iachar(str(i + j:i + j)), binary, buf, m)
            end do
         end if
         i = i + 8
      end do
      do while (i <= n)
         call escape_byte(iachar(str(i:i)), binary, buf, m)
         i = i + 1
      end do
   end subroutine escape_span

   subroutine escape_bytes(bytes, lb, n, buf, m)
      integer(int8), intent(in) :: bytes(:)
      integer, intent(in) :: lb, n
      character(len=*), intent(inout) :: buf
      integer, intent(inout) :: m
      integer :: i, j
      integer(int64) :: w
      character(len=8) :: chunk
      i = 0
      do while (i + 7 < n)
         chunk = transfer(bytes(lb + i:lb + i + 7), chunk)
         w = transfer(chunk, 0_int64)
         if (.not. word_needs_escape(w, .true.)) then
            buf(m + 1:m + 8) = chunk
            m = m + 8
         else
            do j = 0, 7
               call escape_byte(capnp_u_of_i8(bytes(lb + i + j)), .true., buf, m)
            end do
         end if
         i = i + 8
      end do
      do while (i < n)
         call escape_byte(capnp_u_of_i8(bytes(lb + i)), .true., buf, m)
         i = i + 1
      end do
   end subroutine escape_bytes

   subroutine u64_divmod10(bits, q, r)
      integer(int64), intent(in) :: bits
      integer(int64), intent(out) :: q
      integer, intent(out) :: r
      integer(int64) :: hi, lo, rest, hi_div, lo_div
      hi = iand(shiftr(bits, 32), 4294967295_int64)
      lo = iand(bits, 4294967295_int64)
      hi_div = hi/10_int64
      rest = mod(hi, 10_int64)*4294967296_int64 + lo
      lo_div = rest/10_int64
      r = int(mod(rest, 10_int64))
      q = ior(shiftl(hi_div, 32), lo_div)
   end subroutine u64_divmod10

   subroutine u64_mul_add(x, mul, d, err)
      integer(int64), intent(inout) :: x
      integer(int64), intent(in) :: mul
      integer, intent(in) :: d
      integer, intent(inout) :: err
      integer(int64) :: hi, lo, t, m
      if (err /= CAPNP_OK) return
      hi = iand(shiftr(x, 32), 4294967295_int64)
      lo = iand(x, 4294967295_int64)
      t = lo*mul + int(d, int64)
      ! Text integers wrap the magnitude mod 2^64, then the target type
      ! range-checks the result. A value past 2^64-1 keeps the low 64 bits.
      m = iand(hi*mul + shiftr(t, 32), 4294967295_int64)
      x = ior(shiftl(m, 32), iand(t, 4294967295_int64))
   end subroutine u64_mul_add

   subroutine split_sign(tok, neg, body, err)
      character(len=*), intent(in) :: tok
      logical, intent(out) :: neg
      character(len=:), allocatable, intent(out) :: body
      integer, intent(out) :: err
      err = CAPNP_OK
      neg = .false.
      if (len(tok) == 0) then
         err = CAPNP_ERR_ARG
         body = ''
         return
      end if
      if (tok(1:1) == '+') then
         body = tok(2:)
      else if (tok(1:1) == '-') then
         neg = .true.
         body = tok(2:)
      else
         body = tok
      end if
      if (len(body) == 0) err = CAPNP_ERR_ARG
   end subroutine split_sign

   subroutine parse_u64_body(body, bits, allow_octal, err)
      character(len=*), intent(in) :: body
      integer(int64), intent(out) :: bits
      logical, intent(in) :: allow_octal
      integer, intent(out) :: err
      integer :: i, d, base
      integer(int64) :: mul
      err = CAPNP_OK
      bits = 0_int64
      i = 1
      base = 10
      if (len(body) >= 2) then
         if (body(1:1) == '0' .and. (body(2:2) == 'x' .or. body(2:2) == 'X')) then
            base = 16
            i = 3
         else if (allow_octal .and. body(1:1) == '0') then
            base = 8
            i = 2
         end if
      end if
      if (i > len(body)) then
         err = CAPNP_ERR_ARG
         return
      end if
      mul = int(base, int64)
      do while (i <= len(body))
         select case (base)
         case (16); d = capnp_hex_digit(body(i:i))
         case (8); d = capnp_oct_digit(body(i:i))
         case default; d = capnp_dec_digit(body(i:i))
         end select
         if (d < 0) then
            err = CAPNP_ERR_ARG
            return
         end if
         call u64_mul_add(bits, mul, d, err)
         if (err /= CAPNP_OK) return
         i = i + 1
      end do
   end subroutine parse_u64_body

   subroutine escape_byte(ub0, binary, buf, m)
      integer, intent(in) :: ub0
      logical, intent(in) :: binary
      character(len=*), intent(inout) :: buf
      integer, intent(inout) :: m
      integer :: ub
      ub = iand(ub0, 255)
      select case (ub)
      case (7); buf(m + 1:m + 2) = '\a'; m = m + 2
      case (8); buf(m + 1:m + 2) = '\b'; m = m + 2
      case (12); buf(m + 1:m + 2) = '\f'; m = m + 2
      case (10); buf(m + 1:m + 2) = '\n'; m = m + 2
      case (13); buf(m + 1:m + 2) = '\r'; m = m + 2
      case (9); buf(m + 1:m + 2) = '\t'; m = m + 2
      case (11); buf(m + 1:m + 2) = '\v'; m = m + 2
      case (39); buf(m + 1:m + 2) = "\'"; m = m + 2
      case (34); buf(m + 1:m + 2) = '\"'; m = m + 2
      case (92); buf(m + 1:m + 2) = '\\'; m = m + 2
      case default
         if (ub < 32 .or. ub == 127 .or. (binary .and. ub > 127)) then
            buf(m + 1:m + 1) = '\'
            buf(m + 2:m + 2) = achar(iachar('0') + ub/64)
            buf(m + 3:m + 3) = achar(iachar('0') + mod(ub/8, 8))
            buf(m + 4:m + 4) = achar(iachar('0') + mod(ub, 8))
            m = m + 4
         else
            m = m + 1
            buf(m:m) = achar(ub)
         end if
      end select
   end subroutine escape_byte

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function capnp_dec_digit(c) result(d)
      character(len=1), intent(in) :: c
      integer :: d
      if (c >= '0' .and. c <= '9') then
         d = iachar(c) - iachar('0')
      else
         d = -1
      end if
   end function capnp_dec_digit

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function capnp_oct_digit(c) result(d)
      character(len=1), intent(in) :: c
      integer :: d
      if (c >= '0' .and. c <= '7') then
         d = iachar(c) - iachar('0')
      else
         d = -1
      end if
   end function capnp_oct_digit

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function capnp_hex_digit(c) result(d)
      character(len=1), intent(in) :: c
      integer :: d
      if (c >= '0' .and. c <= '9') then
         d = iachar(c) - iachar('0')
      else if (c >= 'a' .and. c <= 'f') then
         d = iachar(c) - iachar('a') + 10
      else if (c >= 'A' .and. c <= 'F') then
         d = iachar(c) - iachar('A') + 10
      else
         d = -1
      end if
   end function capnp_hex_digit

end module capnp_codec

!> Cap'n Proto text format, the struct literals `capnp decode` prints and
!> `capnp encode` reads. Pretty output follows the C++ TextCodec
!> (non-null pointers, every primitive, active union member).
module capnp_text
   use, intrinsic :: iso_c_binding, only: c_ptr, c_loc, c_int, c_size_t
   use capnp
   use capnp_schema
   use capnp_codec
   use capnp_dynamic, only: capnp_dyn_schema_t, capnp_plan_t, capnp_plan_field_t, &
      CAPNP_PLAN_FILLED, CAPNP_PLAN_NOT_STRUCT
   use capnp_text_i32, only: text_i32_fill
   implicit none
   private

   public :: capnp_text_encode, capnp_text_decode
   public :: capnp_plan_prepare
   public :: capnp_text_encode_value, capnp_text_encode_list, capnp_text_encode_enum
   public :: capnp_text_span, capnp_text_hard_failed, capnp_text_saw_capability
   public :: capnp_text_blind_end, capnp_text_paren_groups
   public :: capnp_text_lex_ok, capnp_text_depth_ok

   integer, parameter :: MODE_BARE = 1
   integer, parameter :: MODE_PREF = 2
   integer, parameter :: MAX_DEPTH = 64
   !> Mirrors of the last call's flags for the query functions only. The
   !> codec never reads them; pass saw_cap or hard_failed to stay reentrant.
   logical, save :: last_hard = .false.
   logical, save :: last_cap = .false.
   !$omp threadprivate(last_hard, last_cap)

   interface
      module function plain_u64_big(text, n, i, iv, d) result(ok)
         character(len=*), intent(in) :: text
         integer, intent(in) :: n
         integer, intent(inout) :: i
         integer(int64), intent(inout) :: iv
         integer(int64), intent(in) :: d
         logical :: ok
      end function plain_u64_big
      subroutine capnp_text_scratch_lock() bind(c)
      end subroutine capnp_text_scratch_lock
      subroutine capnp_text_scratch_unlock() bind(c)
      end subroutine capnp_text_scratch_unlock
      subroutine capnp_memset(dst, c, n) bind(c, name="memset")
         import c_ptr, c_int, c_size_t
         type(c_ptr), value :: dst
         integer(c_int), value :: c
         integer(c_size_t), value :: n
      end subroutine capnp_memset
      subroutine capnp_memcpy(dst, src, n) bind(c, name="memcpy")
         import c_ptr, c_size_t
         type(c_ptr), value :: dst, src
         integer(c_size_t), value :: n
      end subroutine capnp_memcpy
   end interface

   !> Local end of segment 1 while that segment is arena_a at byte 0.
   type, public :: prefix_t
      logical :: live = .false.
      integer(int64) :: len = 0
      integer(int64) :: cap = 0
   end type prefix_t

   public :: prefix_bind, prefix_struct, prefix_root
   public :: prefix_bool, prefix_i64, prefix_f64, prefix_f32, prefix_put_int
   public :: prefix_text, prefix_i32_list

   !> Included on the prefix fast path as one span check.
   !> FIT_LIVE checks the struct against the bump length.
   !> FIT_FIELD also requires the written bytes in the data section.
   !> FIT_ROOT also requires the 8-byte root word inside that length.
   integer, parameter :: FIT_LIVE = 0
   integer, parameter :: FIT_FIELD = 1
   integer, parameter :: FIT_ROOT = 2

   !> Flags one encode raises while it walks the message.
   type :: enc_flags_t
      !> A pointer has the wrong kind for its schema type.
      logical :: kind_bad = .false.
      !> Output contains `<external capability>`.
      logical :: cap = .false.
      !> Compact output (indent 0) appends here instead of building pieces.
      type(buf_t), pointer :: sink => null()
   end type enc_flags_t

   type :: piece_t
      character(len=:), allocatable :: s
   end type piece_t

   type :: buf_t
      character(len=:), allocatable :: s
      integer :: n = 0
   end type buf_t
   type(buf_t), save, target :: enc_scratch
   logical, save :: enc_scratch_live = .false.
   !$omp threadprivate(enc_scratch, enc_scratch_live)

   type :: scan_t
      character(len=:), pointer :: s => null()
      integer :: i = 1
      integer :: n = 0
      integer, allocatable :: list_at(:)
      integer, allocatable :: list_count(:)
      integer :: list_n = 0
      integer :: list_next = 1
      !> An unresolved name throws in capnp before a message is printed.
      logical :: hard = .false.
      !> This name is external only when the enclosing list is finished.
      !> Junk after that list still prints the message.
      logical :: defer = .false.
      !> A scalar store happened inside the current shorthand value.
      logical :: hit = .false.
      !> True after a value is stored. A union slot moves only then.
      !> A group arm is selected before a real value is stored.
      !> Junk after the group, or a shorthand that is not 1 value,
      !> does not select the arm.
      logical :: wrote = .false.
      !> True when this finished struct is not 1 failed item.
      logical :: struct_ok = .false.
      !> A finished literal of the wrong type still attaches the struct.
      !> A name that starts with a minus sign does not.
      !> A shorthand miss does not.
      logical :: shaped = .false.
   end type scan_t

contains

   subroutine capnp_text_encode(schema, idx, p, text, err, pretty, brand_env, &
                                 traversal_words, saw_cap)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      type(capnp_ptr_t), intent(in) :: p
      character(len=:), allocatable, intent(out) :: text
      integer, intent(out) :: err
      logical, intent(in), optional :: pretty
      type(capnp_brand_env_t), intent(in), optional :: brand_env
      integer(int64), intent(in), optional :: traversal_words
      !> True when the output contains `<external capability>`.
      logical, intent(out), optional :: saw_cap
      type(capnp_brand_env_t) :: env
      type(enc_flags_t) :: flags
      integer :: ind
      integer(int64) :: limit
      err = CAPNP_OK
      last_cap = .false.
      if (present(saw_cap)) saw_cap = .false.
      if (.not. schema%loaded) then
         err = CAPNP_ERR_ARG
         text = ''
         return
      end if
      if (idx < 1 .or. idx > size(schema%nodes)) then
         err = CAPNP_ERR_ARG
         text = ''
         return
      end if
      limit = CAPNP_DEFAULT_TRAVERSAL_WORDS
      if (present(traversal_words)) limit = traversal_words
      call guard_traversal(p, limit, err)
      if (err /= CAPNP_OK) then
         text = ''
         return
      end if
      if (.not. plan_is_struct(schema, idx)) then
         if (node_which(schema%nodes(idx)) /= NODE_STRUCT) then
            err = CAPNP_ERR_ARG
            text = ''
            return
         end if
      end if
      ind = 1
      if (present(pretty)) then
         if (.not. pretty) ind = 0
      end if
      if (present(brand_env)) env = brand_env
      if (ind == 0) then
         block
            type(buf_t), target :: local
            type(buf_t), pointer :: sink
            logical :: hold
            call capnp_text_scratch_lock()
            if (.not. enc_scratch_live) then
               enc_scratch_live = .true.
               hold = .true.
               sink => enc_scratch
            else
               hold = .false.
               sink => local
            end if
            call capnp_text_scratch_unlock()
            sink%n = 0
            flags%sink => sink
            call enc_struct(flags, schema, idx, p, env, ind, MODE_BARE, 0, 0, text, err)
            if (err == CAPNP_OK) then
               call buf_take(sink, text)
            else
               text = ''
            end if
            flags%sink => null()
            if (hold) then
               call capnp_text_scratch_lock()
               enc_scratch_live = .false.
               call capnp_text_scratch_unlock()
            end if
         end block
      else
         call enc_struct(flags, schema, idx, p, env, ind, MODE_BARE, 0, 0, text, err)
      end if
      if (err == CAPNP_OK .and. flags%kind_bad) err = CAPNP_ERR_KIND
      last_cap = flags%cap
      if (present(saw_cap)) saw_cap = flags%cap
   end subroutine capnp_text_encode

   subroutine capnp_text_encode_list(schema, et, lst, env, text, err, pretty, &
                                      traversal_words, saw_cap)
      type(capnp_dyn_schema_t), intent(in) :: schema
      type(capnp_ptr_t), intent(in) :: et, lst
      type(capnp_brand_env_t), intent(in) :: env
      character(len=:), allocatable, intent(out) :: text
      integer, intent(out) :: err
      logical, intent(in), optional :: pretty
      integer(int64), intent(in), optional :: traversal_words
      logical, intent(out), optional :: saw_cap
      type(enc_flags_t) :: flags
      integer :: ind
      integer(int64) :: limit
      err = CAPNP_OK
      text = ''
      last_cap = .false.
      if (present(saw_cap)) saw_cap = .false.
      if (.not. schema%loaded) then
         err = CAPNP_ERR_ARG
         return
      end if
      ind = 1
      if (present(pretty)) then
         if (.not. pretty) ind = 0
      end if
      limit = CAPNP_DEFAULT_TRAVERSAL_WORDS
      if (present(traversal_words)) limit = traversal_words
      call guard_traversal(lst, limit, err)
      if (err /= CAPNP_OK) return
      if (ind == 0) then
         block
            type(buf_t), target :: sink
            flags%sink => sink
            call enc_list(flags, schema, et, lst, env, ind, MODE_BARE, 0, text, err)
            if (err == CAPNP_OK) then
               call buf_take(sink, text)
            else
               text = ''
            end if
            flags%sink => null()
         end block
      else
         call enc_list(flags, schema, et, lst, env, ind, MODE_BARE, 0, text, err)
      end if
      if (err == CAPNP_OK .and. flags%kind_bad) err = CAPNP_ERR_KIND
      last_cap = flags%cap
      if (present(saw_cap)) saw_cap = flags%cap
   end subroutine capnp_text_encode_list

   subroutine capnp_text_encode_enum(schema, tid, ord, text, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer(int64), intent(in) :: tid
      integer, intent(in) :: ord
      character(len=:), allocatable, intent(out) :: text
      integer, intent(out) :: err
      err = CAPNP_OK
      text = ''
      if (.not. schema%loaded) then
         err = CAPNP_ERR_ARG
         return
      end if
      call enum_text(schema, tid, ord, text, err)
   end subroutine capnp_text_encode_enum

   !> 1 when every byte is a plain token, 0 when a plain token fails, -1 to use the full lexer.
   function lex_plain(text) result(k)
      character(len=*), intent(in) :: text
      integer :: k
      integer :: i, n, depth
      character(len=1) :: c, c2
      character(len=1) :: close_stk(4096)
      n = len(text)
      i = 1
      depth = 0
      k = 0
      do
         do while (i <= n)
            c = text(i:i)
            if (c /= ' ' .and. c /= achar(9) .and. c /= achar(10) .and. &
                c /= achar(13)) exit
            i = i + 1
         end do
         if (i <= n) then
            if (text(i:i) == '#') then
               i = i + 1
               do
                  if (i > n) exit
                  if (text(i:i) == achar(10)) exit
                  i = i + 1
               end do
               if (i <= n) i = i + 1
               cycle
            end if
         end if
         if (i > n) then
            if (depth == 0) k = 1
            return
         end if
         c = text(i:i)
         if (c == ',') then
            if (depth == 0) return
            i = i + 1
            cycle
         end if
         if (c == ')' .or. c == ']') then
            if (depth == 0) return
            if (c /= close_stk(depth)) return
            depth = depth - 1
            i = i + 1
            cycle
         end if
         if (c == '"') then
            i = i + 1
            do
               if (i > n) return
               c2 = text(i:i)
               if (c2 == '"') then
                  i = i + 1
                  exit
               end if
               if (c2 == achar(92) .or. c2 == achar(10)) then
                  k = -1
                  return
               end if
               i = i + 1
            end do
            cycle
         end if
         if (c == '`' .or. c == achar(92) .or. c == "'" .or. c == '{' .or. &
             c == '}' .or. c == ';') then
            k = -1
            return
         end if
         if (c == '0' .and. i < n) then
            c2 = text(i + 1:i + 1)
            if (c2 == 'x' .or. c2 == 'X') then
               k = -1
               return
            end if
         end if
         if (c >= '0' .and. c <= '9') then
            i = i + 1
            do while (i <= n)
               c2 = text(i:i)
               if (c2 < '0' .or. c2 > '9') exit
               i = i + 1
            end do
            if (i <= n) then
               if (text(i:i) == '.') then
                  i = i + 1
                  if (i > n) then
                     k = -1
                     return
                  end if
                  if (text(i:i) < '0' .or. text(i:i) > '9') then
                     k = -1
                     return
                  end if
                  do while (i <= n)
                     c2 = text(i:i)
                     if (c2 < '0' .or. c2 > '9') exit
                     i = i + 1
                  end do
               end if
            end if
            if (i <= n) then
               c2 = text(i:i)
               if (c2 == 'e' .or. c2 == 'E') then
                  i = i + 1
                  if (i <= n) then
                     if (text(i:i) == '+' .or. text(i:i) == '-') i = i + 1
                  end if
                  do while (i <= n)
                     c2 = text(i:i)
                     if (c2 < '0' .or. c2 > '9') exit
                     i = i + 1
                  end do
               end if
            end if
            if (i <= n) then
               c2 = text(i:i)
               if (c2 == '.' .or. (c2 >= 'A' .and. c2 <= 'Z') .or. &
                   (c2 >= 'a' .and. c2 <= 'z') .or. c2 == '_') return
            end if
            cycle
         end if
         if ((c >= 'A' .and. c <= 'Z') .or. (c >= 'a' .and. c <= 'z') .or. &
             c == '_') then
            i = i + 1
            do while (i <= n)
               c2 = text(i:i)
               if (.not. ((c2 >= 'A' .and. c2 <= 'Z') .or. &
                          (c2 >= 'a' .and. c2 <= 'z') .or. &
                          (c2 >= '0' .and. c2 <= '9') .or. c2 == '_')) exit
               i = i + 1
            end do
            cycle
         end if
         if (c == '.' .or. index('!$%&*+-/:<=>?@^|~', c) > 0) then
            i = i + 1
            do while (i <= n)
               if (index('!$%&*+-./:<=>?@^|~', text(i:i)) == 0) exit
               i = i + 1
            end do
            cycle
         end if
         if (c == '[') then
            i = i + 1
            do
               do while (i <= n)
                  c2 = text(i:i)
                  if (c2 /= ' ' .and. c2 /= achar(9) .and. c2 /= achar(10) .and. &
                      c2 /= achar(13)) exit
                  i = i + 1
               end do
               if (i > n) return
               c2 = text(i:i)
               if (c2 == ']') then
                  i = i + 1
                  exit
               end if
               if (c2 < '0' .or. c2 > '9') then
                  k = -1
                  return
               end if
               do while (i <= n)
                  c2 = text(i:i)
                  if (c2 < '0' .or. c2 > '9') exit
                  i = i + 1
               end do
               do while (i <= n)
                  c2 = text(i:i)
                  if (c2 /= ' ' .and. c2 /= achar(9)) exit
                  i = i + 1
               end do
               if (i > n) return
               c2 = text(i:i)
               if (c2 == ',') then
                  i = i + 1
               else if (c2 == ']') then
                  i = i + 1
                  exit
               else
                  k = -1
                  return
               end if
            end do
            cycle
         end if
         if (c == '(' .or. c == '[') then
            if (depth >= 4096) return
            depth = depth + 1
            if (c == '(') then
               close_stk(depth) = ')'
            else
               close_stk(depth) = ']'
            end if
            i = i + 1
            cycle
         end if
         if (c == achar(11) .or. c == achar(12) .or. c == achar(239)) then
            k = -1
            return
         end if
         return
      end do
   end function lex_plain

   !> True when the 1.4.0 lexer accepts every byte of this text.
   function text_lexes(text) result(ok)
      character(len=*), intent(in) :: text
      logical :: ok
      integer :: plain
      plain = lex_plain(text)
      if (plain == 1) then
         ok = .true.
      else if (plain == 0) then
         ok = .false.
      else
         ok = lex_full(text)
      end if
   end function text_lexes

   !> A letter, an underscore, or a dot means this number token is unfinished.
   function lex_looking(text, j) result(bad)
      character(len=*), intent(in) :: text
      integer, intent(in) :: j
      logical :: bad
      character(len=1) :: c
      bad = .false.
      if (j > len(text)) return
      c = text(j:j)
      bad = (c >= 'A' .and. c <= 'Z') .or. (c >= 'a' .and. c <= 'z') .or. &
            c == '_' .or. c == '.'
   end function lex_looking

   function lex_full(text) result(ok)
      character(len=*), intent(in) :: text
      logical :: ok
      integer :: i, n, depth, mark, j, nhex
      character(len=1) :: c, c2
      character(len=1) :: close_stk(4096)
      n = len(text)
      i = 1
      depth = 0
      ok = .false.
      do
         do
            do while (i <= n)
               c = text(i:i)
               if (c /= ' ' .and. c /= achar(9) .and. c /= achar(10) .and. &
                   c /= achar(11) .and. c /= achar(12) .and. c /= achar(13)) exit
               i = i + 1
            end do
            if (i + 2 <= n) then
               if (text(i:i) == achar(239) .and. text(i + 1:i + 1) == achar(187) .and. &
                   text(i + 2:i + 2) == achar(191)) then
                  i = i + 3
                  cycle
               end if
            end if
            if (i <= n) then
               if (text(i:i) == '#') then
                  i = i + 1
                  do
                     if (i > n) exit
                     if (text(i:i) == achar(10)) exit
                     i = i + 1
                  end do
                  if (i <= n) i = i + 1
                  cycle
               end if
            end if
            exit
         end do
         if (i > n) then
            ok = depth == 0
            return
         end if
         c = text(i:i)
         if (c == ',') then
            if (depth == 0) return
            i = i + 1
            cycle
         end if
         if (c == ')' .or. c == ']') then
            if (depth == 0) return
            if (c /= close_stk(depth)) return
            depth = depth - 1
            i = i + 1
            cycle
         end if
         ! A plain decimal between separators is one integer token.
         if (c >= '1' .and. c <= '9') then
            mark = i
            i = i + 1
            do while (i <= n)
               c2 = text(i:i)
               if (c2 < '0' .or. c2 > '9') exit
               i = i + 1
            end do
            if (i > n) cycle
            c2 = text(i:i)
            if (c2 == ',' .or. c2 == ')' .or. c2 == ']' .or. c2 == ' ' .or. &
                c2 == achar(9) .or. c2 == achar(10) .or. c2 == achar(13)) cycle
            i = mark
         end if
         if (is_ident_start(c)) then
            i = i + 1
            do while (i <= n)
               if (.not. is_ident_cont(text(i:i))) exit
               i = i + 1
            end do
            cycle
         end if
         if (c == '"') then
            j = i + 1
            do
               if (j > n) return
               c2 = text(j:j)
               if (c2 == '"') then
                  i = j + 1
                  exit
               end if
               if (c2 == achar(10)) return
               if (c2 /= achar(92)) then
                  j = j + 1
                  cycle
               end if
               if (j >= n) return
               c2 = text(j + 1:j + 1)
               if (index('abfnrtv''"\?', c2) > 0) then
                  j = j + 2
               else if (c2 == 'x') then
                  if (j + 3 > n) return
                  if (capnp_hex_digit(text(j + 2:j + 2)) < 0 .or. &
                      capnp_hex_digit(text(j + 3:j + 3)) < 0) return
                  j = j + 4
               else if (capnp_oct_digit(c2) < 0) then
                  return
               else
                  j = j + 2
                  if (j <= n) then
                     if (capnp_oct_digit(text(j:j)) >= 0) j = j + 1
                  end if
                  if (j <= n) then
                     if (capnp_oct_digit(text(j:j)) >= 0) j = j + 1
                  end if
               end if
            end do
            cycle
         end if
         if (c == '`') then
            i = i + 1
            do while (i <= n)
               if (text(i:i) == achar(10) .or. text(i:i) == achar(13)) exit
               i = i + 1
            end do
            cycle
         end if
         mark = i
         if (i + 2 <= n) then
            ! `0x"..."` is a blob. Uppercase `0X` is not a token.
            if (text(i:i + 2) == '0x"') then
               j = i + 3
               nhex = 0
               bad_hex: do
                  do while (j <= n)
                     c2 = text(j:j)
                     if (c2 /= ' ' .and. c2 /= achar(9) .and. c2 /= achar(10) .and. &
                         c2 /= achar(11) .and. c2 /= achar(12) .and. &
                         c2 /= achar(13)) exit
                     j = j + 1
                  end do
                  if (j <= n) then
                     if (text(j:j) == '"') then
                        if (nhex == 0) exit bad_hex
                        i = j + 1
                        nhex = -1
                        exit bad_hex
                     end if
                  end if
                  if (j + 1 > n) exit bad_hex
                  if (capnp_hex_digit(text(j:j)) < 0 .or. &
                      capnp_hex_digit(text(j + 1:j + 1)) < 0) exit bad_hex
                  nhex = nhex + 1
                  j = j + 2
               end do bad_hex
               if (nhex < 0) cycle
               i = mark
            end if
         end if
         if (i < n) then
            ! Uppercase `0X10` is not a token. The message is not printed.
            if (text(i:i + 1) == '0X') then
               ok = .false.
               return
            end if
            if (text(i:i + 1) == '0x') then
               j = i + 2
               if (j <= n) then
                  if (capnp_hex_digit(text(j:j)) >= 0) then
                     do while (j <= n)
                        if (capnp_hex_digit(text(j:j)) < 0) exit
                        j = j + 1
                     end do
                     if (.not. lex_looking(text, j)) then
                        i = j
                        cycle
                     end if
                  end if
               end if
            end if
         end if
         if (text(i:i) == '0') then
            j = i + 1
            do while (j <= n)
               if (capnp_oct_digit(text(j:j)) < 0) exit
               j = j + 1
            end do
            if (.not. lex_looking(text, j)) then
               i = j
               cycle
            end if
         end if
         if (text(i:i) >= '1' .and. text(i:i) <= '9') then
            j = i + 1
            do while (j <= n)
               if (capnp_dec_digit(text(j:j)) < 0) exit
               j = j + 1
            end do
            if (.not. lex_looking(text, j)) then
               i = j
               cycle
            end if
         end if
         if (capnp_dec_digit(text(i:i)) >= 0) then
            j = i
            do while (j <= n)
               if (capnp_dec_digit(text(j:j)) < 0) exit
               j = j + 1
            end do
            if (j <= n) then
               if (text(j:j) == '.') then
                  j = j + 1
                  do while (j <= n)
                     if (capnp_dec_digit(text(j:j)) < 0) exit
                     j = j + 1
                  end do
               end if
            end if
            if (j <= n) then
               c2 = text(j:j)
               if (c2 == 'e' .or. c2 == 'E') then
                  j = j + 1
                  if (j <= n) then
                     if (text(j:j) == '+' .or. text(j:j) == '-') j = j + 1
                  end if
                  do while (j <= n)
                     if (capnp_dec_digit(text(j:j)) < 0) exit
                     j = j + 1
                  end do
               end if
            end if
            if (.not. lex_looking(text, j)) then
               i = j
               cycle
            end if
         end if
         if (index('!$%&*+-./:<=>?@^|~', text(i:i)) > 0) then
            i = i + 1
            do while (i <= n)
               if (index('!$%&*+-./:<=>?@^|~', text(i:i)) == 0) exit
               i = i + 1
            end do
            cycle
         end if
         if (c == '(' .or. c == '[') then
            if (depth >= 4096) return
            depth = depth + 1
            if (c == '(') then
               close_stk(depth) = ')'
            else
               close_stk(depth) = ']'
            end if
            i = i + 1
            cycle
         end if
         return
      end do
   end function lex_full

   !> True when segment 1 is still the arena_a prefix after rewind.
   subroutine prefix_bind(msg, cur)
      type(capnp_message_t), intent(in) :: msg
      type(prefix_t), intent(out) :: cur
      integer(int64) :: n
      cur%live = .false.
      cur%len = 0_int64
      cur%cap = 0_int64
      if (.not. msg%is_builder .or. msg%table_slot /= 3) return
      if (msg%nsegs < 1 .or. msg%arena_slot /= 1) return
      if (.not. allocated(msg%arena_a)) return
      if (msg%bump_gen == 0_int64 .or. msg%bump_cap < 0_int64) return
      if (.not. msg%fix_a(1)%owned) return
      if (msg%fix_a(1)%pool_chunk /= 0) return
      if (msg%fix_a(1)%pool_at /= 0_int64) return
      if (msg%fix_a(1)%bump_at /= msg%bump_gen) return
      if (msg%bump_len < 0_int64 .or. msg%bump_len > msg%bump_cap) return
      if (msg%fix_a(1)%len /= msg%bump_len) return
      n = size(msg%arena_a, kind=int64)
      if (n < msg%bump_cap) return
      cur%live = .true.
      cur%len = msg%bump_len
      cur%cap = msg%bump_cap
   end subroutine prefix_bind

   logical function prefix_synced(msg, cur) result(ok)
      type(capnp_message_t), intent(in) :: msg
      type(prefix_t), intent(in) :: cur
      ! A view, a moved segment, or a rewind of that segment drops the
      ! prefix. The cursor may write arena_a only while it is segment 1.
      ok = msg%table_slot == 3 .and. msg%nsegs >= 1 .and. &
           msg%arena_slot == 1 .and. allocated(msg%arena_a) .and. &
           msg%fix_a(1)%owned .and. msg%fix_a(1)%pool_chunk == 0 .and. &
           msg%fix_a(1)%pool_at == 0_int64 .and. &
           msg%bump_gen /= 0_int64 .and. msg%fix_a(1)%bump_at == msg%bump_gen .and. &
           msg%bump_cap == cur%cap .and. &
           msg%bump_len == cur%len .and. msg%fix_a(1)%len == cur%len
   end function prefix_synced

   logical function prefix_take(msg, cur, nbytes, off, do_zero) result(ok)
      type(capnp_message_t), intent(inout), target :: msg
      type(prefix_t), intent(inout) :: cur
      integer(int64), intent(in) :: nbytes
      integer(int64), intent(out) :: off
      logical, intent(in) :: do_zero
      ok = .false.
      off = 0_int64
      if (.not. cur%live .or. nbytes < 0_int64) return
      if (.not. prefix_synced(msg, cur)) then
         cur%live = .false.
         return
      end if
      if (iand(cur%len, 7_int64) /= 0_int64) return
      if (cur%len > cur%cap .or. nbytes > cur%cap - cur%len) return
      off = cur%len
      if (do_zero .and. nbytes > 0_int64) &
         call capnp_memset(c_loc(msg%arena_a(off)), 0_c_int, int(nbytes, c_size_t))
      cur%len = cur%len + nbytes
      msg%bump_len = cur%len
      msg%fix_a(1)%len = cur%len
      ok = .true.
   end function prefix_take

   subroutine prefix_struct(msg, cur, root, dw, pw, err)
      type(capnp_message_t), intent(inout), target :: msg
      type(prefix_t), intent(inout) :: cur
      type(capnp_ptr_t), intent(out) :: root
      integer, intent(in) :: dw, pw
      integer, intent(out) :: err
      integer(int64) :: off, need
      logical :: hit
      err = CAPNP_OK
      if (dw < 0 .or. pw < 0 .or. dw > 65535 .or. pw > 65535) then
         err = CAPNP_ERR_ARG
         return
      end if
      hit = .false.
      off = 0_int64
      if (cur%live) then
         if (.not. prefix_synced(msg, cur)) then
            cur%live = .false.
         else if (dw == 0 .and. pw == 0) then
            off = cur%len
            hit = .true.
         else
            need = int(dw + pw, int64)*8_int64
            hit = prefix_take(msg, cur, need, off, .true.)
         end if
      end if
      if (.not. hit) then
         call capnp_place_struct(root, msg, dw, pw, err)
         call prefix_bind(msg, cur)
         return
      end if
      root%msg => msg
      root%live_gen = msg%live_gen
      root%kind = CAPNP_PK_STRUCT
      root%seg = 1
      root%off = off
      root%dwords = dw
      root%pwords = pw
   end subroutine prefix_struct

   subroutine prefix_root(msg, cur, root, err)
      type(capnp_message_t), intent(inout), target :: msg
      type(prefix_t), intent(in) :: cur
      type(capnp_ptr_t), intent(in) :: root
      integer, intent(out) :: err
      integer(int32) :: rel
      integer(int64) :: w
      logical :: pfx_fast
      include 'prefix_fast.inc'
      if (.not. pfx_fast) then
         call capnp_set_root(msg, root, err)
         return
      end if
      block
         integer :: pfit_mode
         integer(int64) :: pfit_byte, pfit_nbytes
         integer(int64) :: span, nlen, nbits, dend, send
         pfit_mode = FIT_ROOT
         pfit_byte = 0_int64
         pfit_nbytes = 0_int64
         include 'prefix_fit.inc'
      end block
      if (err /= CAPNP_OK) return
      if (cp_get_i64(msg%arena_a, 0_int64) /= 0_int64) then
         call capnp_set_root(msg, root, err)
         return
      end if
      if (root%dwords == 0 .and. root%pwords == 0) then
         w = wp_make_struct(-1_int32, 0_int32, 0_int32)
      else
         rel = int(root%off/8_int64 - 1_int64, int32)
         w = wp_make_struct(rel, int(root%dwords, int32), int(root%pwords, int32))
      end if
      call cp_put_i64(msg%arena_a, 0_int64, w)
      err = CAPNP_OK
   end subroutine prefix_root

   subroutine prefix_bool(msg, cur, root, bit_off, v, def, err)
      type(capnp_message_t), intent(inout), target :: msg
      type(prefix_t), intent(in) :: cur
      type(capnp_ptr_t), intent(in) :: root
      integer(int64), intent(in) :: bit_off
      logical, intent(in) :: v, def
      integer, intent(out) :: err
      integer(int64) :: byte
      logical :: pfx_fast
      include 'prefix_fast.inc'
      if (.not. pfx_fast) then
         call capnp_set_bool(root, bit_off, v, err, default=def)
         return
      end if
      if (bit_off < 0_int64) then
         byte = -1_int64
      else
         byte = root%off + bit_off/8_int64
      end if
      block
         integer :: pfit_mode
         integer(int64) :: pfit_byte, pfit_nbytes
         integer(int64) :: span, nlen, nbits, dend, send
         pfit_mode = FIT_FIELD
         pfit_byte = byte
         pfit_nbytes = 1_int64
         include 'prefix_fit.inc'
      end block
      if (err /= CAPNP_OK) return
      if (v .neqv. def) then
         msg%arena_a(byte) = ibset(msg%arena_a(byte), int(mod(bit_off, 8_int64)))
      else
         msg%arena_a(byte) = ibclr(msg%arena_a(byte), int(mod(bit_off, 8_int64)))
      end if
      err = CAPNP_OK
   end subroutine prefix_bool

   subroutine prefix_i64(msg, cur, root, off, iv, def, err)
      type(capnp_message_t), intent(inout), target :: msg
      type(prefix_t), intent(in) :: cur
      type(capnp_ptr_t), intent(in) :: root
      integer(int64), intent(in) :: off, iv, def
      integer, intent(out) :: err
      logical :: pfx_fast
      include 'prefix_fast.inc'
      if (.not. pfx_fast) then
         call capnp_set_i64(root, off, iv, err, default=def)
         return
      end if
      block
         integer :: pfit_mode
         integer(int64) :: pfit_byte, pfit_nbytes
         integer(int64) :: span, nlen, nbits, dend, send
         pfit_mode = FIT_FIELD
         pfit_byte = root%off + off
         pfit_nbytes = 8_int64
         include 'prefix_fit.inc'
      end block
      if (err /= CAPNP_OK) return
      call cp_put_i64(msg%arena_a, root%off + off, ieor(iv, def))
      err = CAPNP_OK
   end subroutine prefix_i64

   subroutine prefix_f64(msg, cur, root, off, fv, def, err)
      type(capnp_message_t), intent(inout), target :: msg
      type(prefix_t), intent(in) :: cur
      type(capnp_ptr_t), intent(in) :: root
      integer(int64), intent(in) :: off
      real(real64), intent(in) :: fv, def
      integer, intent(out) :: err
      integer(int64) :: bits
      logical :: pfx_fast
      include 'prefix_fast.inc'
      if (.not. pfx_fast) then
         call capnp_set_f64(root, off, fv, err, default=def)
         return
      end if
      block
         integer :: pfit_mode
         integer(int64) :: pfit_byte, pfit_nbytes
         integer(int64) :: span, nlen, nbits, dend, send
         pfit_mode = FIT_FIELD
         pfit_byte = root%off + off
         pfit_nbytes = 8_int64
         include 'prefix_fit.inc'
      end block
      if (err /= CAPNP_OK) return
      bits = ieor(cp_f64_bits(fv), cp_f64_bits(def))
      call cp_put_i64(msg%arena_a, root%off + off, bits)
      err = CAPNP_OK
   end subroutine prefix_f64

   subroutine prefix_f32(msg, cur, root, off, fv, def, err)
      type(capnp_message_t), intent(inout), target :: msg
      type(prefix_t), intent(in) :: cur
      type(capnp_ptr_t), intent(in) :: root
      integer(int64), intent(in) :: off
      real(real32), intent(in) :: fv, def
      integer, intent(out) :: err
      integer(int32) :: bits
      logical :: pfx_fast
      include 'prefix_fast.inc'
      if (.not. pfx_fast) then
         call capnp_set_f32(root, off, fv, err, default=def)
         return
      end if
      block
         integer :: pfit_mode
         integer(int64) :: pfit_byte, pfit_nbytes
         integer(int64) :: span, nlen, nbits, dend, send
         pfit_mode = FIT_FIELD
         pfit_byte = root%off + off
         pfit_nbytes = 4_int64
         include 'prefix_fit.inc'
      end block
      if (err /= CAPNP_OK) return
      bits = ieor(cp_f32_bits(fv), cp_f32_bits(def))
      call cp_put_i32(msg%arena_a, root%off + off, bits)
      err = CAPNP_OK
   end subroutine prefix_f32

   subroutine prefix_put_int(msg, cur, root, pf, iv, err)
      type(capnp_message_t), intent(inout), target :: msg
      type(prefix_t), intent(in) :: cur
      type(capnp_ptr_t), intent(in) :: root
      type(capnp_plan_field_t), intent(in) :: pf
      integer(int64), intent(in) :: iv
      integer, intent(out) :: err
      integer(int64) :: at, u
      integer(int32) :: x32
      integer(int16) :: x16
      integer(int8) :: b
      logical :: pfx_fast
      include 'prefix_fast.inc'
      if (.not. pfx_fast) then
         call plain_put_int(root, pf, iv, err)
         return
      end if
      at = 0_int64
      u = 0_int64
      select case (pf%tw)
      case (TYPE_INT8, TYPE_UINT8)
         at = root%off + pf%off
         u = 1_int64
      case (TYPE_INT16, TYPE_UINT16)
         at = root%off + pf%off*2_int64
         u = 2_int64
      case (TYPE_INT32, TYPE_UINT32)
         at = root%off + pf%off*4_int64
         u = 4_int64
      case (TYPE_INT64, TYPE_UINT64)
         at = root%off + pf%off*8_int64
         u = 8_int64
      case default
         err = CAPNP_ERR_KIND
         return
      end select
      block
         integer :: pfit_mode
         integer(int64) :: pfit_byte, pfit_nbytes
         integer(int64) :: span, nlen, nbits, dend, send
         pfit_mode = FIT_FIELD
         pfit_byte = at
         pfit_nbytes = u
         include 'prefix_fit.inc'
      end block
      if (err /= CAPNP_OK) return
      select case (pf%tw)
      case (TYPE_INT8)
         b = ieor(int(iv, int8), capnp_def_i8(pf%def))
         call cp_put_i8(msg%arena_a, at, b)
      case (TYPE_INT16)
         call cp_put_i16(msg%arena_a, at, ieor(int(iv, int16), capnp_def_i16(pf%def)))
      case (TYPE_INT32)
         call cp_put_i32(msg%arena_a, at, ieor(int(iv, int32), capnp_def_i32(pf%def)))
      case (TYPE_INT64)
         call cp_put_i64(msg%arena_a, at, ieor(iv, capnp_def_i64(pf%def)))
      case (TYPE_UINT8)
         x16 = iand(ieor(int(iv, int16), capnp_def_u8(pf%def)), 255_int16)
         u = int(x16, int64)
         if (u > 127_int64) u = u - 256_int64
         call cp_put_i8(msg%arena_a, at, int(u, int8))
      case (TYPE_UINT16)
         x32 = iand(ieor(int(iv, int32), capnp_def_u16(pf%def)), 65535_int32)
         u = int(x32, int64)
         if (u > 32767_int64) u = u - 65536_int64
         call cp_put_i16(msg%arena_a, at, int(u, int16))
      case (TYPE_UINT32)
         u = iand(ieor(iv, capnp_def_u32(pf%def)), 4294967295_int64)
         if (u > 2147483647_int64) u = u - 4294967296_int64
         call cp_put_i32(msg%arena_a, at, int(u, int32))
      case (TYPE_UINT64)
         call cp_put_i64(msg%arena_a, at, ieor(iv, capnp_def_i64(pf%def)))
      end select
      err = CAPNP_OK
   end subroutine prefix_put_int

   subroutine prefix_text(msg, cur, root, slot, str, err)
      type(capnp_message_t), intent(inout), target :: msg
      type(prefix_t), intent(inout) :: cur
      type(capnp_ptr_t), intent(in) :: root
      integer, intent(in) :: slot
      character(len=*), intent(in), target :: str
      integer, intent(out) :: err
      integer(int64) :: n, nwords, need, off, at, oldw
      integer(int32) :: rel
      logical :: pfx_fast
      n = len(str, kind=int64)
      include 'prefix_fast.inc'
      if (.not. pfx_fast .or. n >= 536870911_int64) then
         call capnp_set_text(root, slot, str, err)
         call prefix_bind(msg, cur)
         return
      end if
      if (slot < 0 .or. slot >= root%pwords) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      block
         integer :: pfit_mode
         integer(int64) :: pfit_byte, pfit_nbytes
         integer(int64) :: span, nlen, nbits, dend, send
         pfit_mode = FIT_LIVE
         pfit_byte = 0_int64
         pfit_nbytes = 0_int64
         include 'prefix_fit.inc'
      end block
      if (err /= CAPNP_OK) return
      nwords = (8_int64*(n + 1_int64) + 63_int64)/64_int64
      need = nwords*8_int64
      if (.not. prefix_take(msg, cur, need, off, .false.)) then
         call capnp_set_text(root, slot, str, err)
         call prefix_bind(msg, cur)
         return
      end if
      if (n > 0_int64) &
         call capnp_memcpy(c_loc(msg%arena_a(off)), c_loc(str), int(n, c_size_t))
      if (need > n) &
         call capnp_memset(c_loc(msg%arena_a(off + n)), 0_c_int, int(need - n, c_size_t))
      at = root%off + int(root%dwords, int64)*8_int64 + int(slot, int64)*8_int64
      oldw = cp_get_i64(msg%arena_a, at)
      if (oldw /= 0_int64) call capnp_clear_slot(msg, 1, at)
      rel = int(off/8_int64 - (at/8_int64 + 1_int64), int32)
      call cp_put_i64(msg%arena_a, at, wp_make_list(rel, int(CAPNP_SZ_BYTE, int32), &
                                                    n + 1_int64))
      err = CAPNP_OK
   end subroutine prefix_text

   subroutine prefix_i32_list(msg, cur, root, slot, count, vals, err, from_seg)
      type(capnp_message_t), intent(inout), target :: msg
      type(prefix_t), intent(inout) :: cur
      type(capnp_ptr_t), intent(in) :: root
      integer, intent(in) :: slot
      integer(int64), intent(in) :: count
      integer(int32), intent(in), target :: vals(0:)
      integer, intent(out) :: err
      integer, intent(in), optional :: from_seg
      type(capnp_ptr_t) :: lst
      integer(int64) :: nwords, need, elem, off, at, i, oldw
      integer(int32) :: rel
      logical :: hit, pfx_fast
      err = CAPNP_OK
      hit = .false.
      off = 0_int64
      include 'prefix_fast.inc'
      if (pfx_fast .and. count >= 0_int64 .and. count < 536870912_int64 .and. &
          slot >= 0 .and. slot < root%pwords) then
         block
            integer :: pfit_mode
            integer(int64) :: pfit_byte, pfit_nbytes
            integer(int64) :: span, nlen, nbits, dend, send
            pfit_mode = FIT_LIVE
            pfit_byte = 0_int64
            pfit_nbytes = 0_int64
            include 'prefix_fit.inc'
         end block
         if (err /= CAPNP_OK) return
         if (.not. prefix_synced(msg, cur)) then
            cur%live = .false.
         else
            nwords = (32_int64*count + 63_int64)/64_int64
            need = nwords*8_int64
            if (count == 0_int64) then
               off = cur%len
               hit = .true.
            else
               hit = prefix_take(msg, cur, need, off, .false.)
            end if
         end if
         if (hit .and. count > 0_int64) then
            elem = count*4_int64
            if (cp_host_le .and. is_contiguous(vals)) then
               call capnp_memcpy(c_loc(msg%arena_a(off)), c_loc(vals(0)), &
                                 int(elem, c_size_t))
            else
               do i = 0_int64, count - 1_int64
                  call cp_put_i32(msg%arena_a, off + i*4_int64, vals(i))
               end do
            end if
            if (need > elem) &
               call capnp_memset(c_loc(msg%arena_a(off + elem)), 0_c_int, &
                                 int(need - elem, c_size_t))
         end if
      end if
      if (.not. hit) then
         ! Same rejection order as capnp_setp, before any list allocation.
         ! esize -2 is opened inside that setter, so it is not judged here.
         if (associated(root%msg)) then
            if (root%live_gen /= root%msg%live_gen) then
               err = CAPNP_ERR_BOUNDS
               return
            end if
         end if
         if (root%frozen) then
            err = CAPNP_ERR_ARG
            return
         end if
         if (.not. associated(root%msg)) then
            err = CAPNP_ERR_ARG
            return
         end if
         if (root%esize /= -2) then
            if (root%kind /= CAPNP_PK_STRUCT) then
               err = CAPNP_ERR_KIND
               return
            end if
            if (slot < 0 .or. slot >= root%pwords) then
               err = CAPNP_ERR_BOUNDS
               return
            end if
            call capnp_seg_live(root, err)
            if (err /= CAPNP_OK) return
         end if
         if (present(from_seg)) then
            call capnp_place_list(lst, msg, CAPNP_SZ_FOUR, count, err, from_seg, &
                                  zero=.false.)
         else
            call capnp_place_list(lst, msg, CAPNP_SZ_FOUR, count, err, zero=.false.)
         end if
         if (err /= CAPNP_OK) return
         ! Fill before capnp_setp, which copies a list placed in another message.
         if (count > 0_int64) then
            call capnp_list_set_slice_i32(lst, 0_int64, count, vals, err)
            if (err /= CAPNP_OK) return
         end if
         call capnp_setp(root, slot, lst, err)
         call prefix_bind(msg, cur)
         return
      end if
      at = root%off + int(root%dwords, int64)*8_int64 + int(slot, int64)*8_int64
      oldw = cp_get_i64(msg%arena_a, at)
      if (oldw /= 0_int64) call capnp_clear_slot(msg, 1, at)
      rel = int(off/8_int64 - (at/8_int64 + 1_int64), int32)
      call cp_put_i64(msg%arena_a, at, &
                      wp_make_list(rel, int(CAPNP_SZ_FOUR, int32), count))
   end subroutine prefix_i32_list

   logical function plain_text_try(schema, idx, text, msg, brand_env, err) result(ok)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      character(len=*), intent(in) :: text
      type(capnp_message_t), intent(inout), target :: msg
      type(capnp_brand_env_t), intent(in), optional :: brand_env
      integer, intent(out) :: err
      type(capnp_ptr_t) :: root
      type(prefix_t) :: cur
      integer :: i, n, a, b, fi, dw, pw
      err = CAPNP_OK
      ok = .false.
      if (present(brand_env)) then
         if (allocated(brand_env%scopes)) then
            if (size(brand_env%scopes) > 0) return
         end if
      end if
      if (.not. associated(schema%field_plan)) return
      call capnp_plan_prepare(schema, idx, err)
      if (err /= CAPNP_OK) then
         err = CAPNP_OK
         return
      end if
      if (schema%field_plan%nodes(idx)%state /= CAPNP_PLAN_FILLED) return
      if (.not. schema%field_plan%nodes(idx)%json_plain) return
      n = len(text)
      i = 1
      call plain_skip(text, n, i)
      if (i > n) return
      if (iachar(text(i:i)) /= ichar('(')) return
      i = i + 1
      if (.not. capnp_builder_rewind(msg)) then
         call capnp_message_free(msg)
         call capnp_message_init_builder(msg, err)
         if (err /= CAPNP_OK) then
            err = CAPNP_OK
            return
         end if
      end if
      dw = node_struct_data_words(schema%nodes(idx))
      pw = node_struct_pointer_count(schema%nodes(idx))
      call prefix_bind(msg, cur)
      call prefix_struct(msg, cur, root, dw, pw, err)
      if (err /= CAPNP_OK) then
         err = CAPNP_OK
         return
      end if
      call prefix_root(msg, cur, root, err)
      if (err /= CAPNP_OK) then
         err = CAPNP_OK
         return
      end if
      do
         call plain_skip(text, n, i)
         if (i > n) return
         if (iachar(text(i:i)) == ichar(')')) then
            i = i + 1
            exit
         end if
         if (.not. plain_ident(text, n, i, a, b)) return
         call plain_skip(text, n, i)
         if (i > n) return
         if (iachar(text(i:i)) /= ichar('=')) return
         i = i + 1
         call plain_skip(text, n, i)
         fi = plain_find(schema, idx, text, a, b)
         if (fi < 1) return
         ! Copying the field record measured about 14 ns against 2 ns here.
         associate (pf => schema%field_plan%nodes(idx)%fields(fi))
            if (.not. plain_value(msg, cur, root, pf, text, n, i, err)) return
         end associate
         if (err /= CAPNP_OK) then
            err = CAPNP_OK
            return
         end if
         call plain_skip(text, n, i)
         if (i > n) return
         if (iachar(text(i:i)) == ichar(',')) then
            i = i + 1
            cycle
         end if
         if (iachar(text(i:i)) == ichar(')')) then
            i = i + 1
            exit
         end if
         return
      end do
      call plain_skip(text, n, i)
      if (i <= n) return
      ok = .true.
      err = CAPNP_OK
   end function plain_text_try

   subroutine plain_skip(text, n, i)
      character(len=*), intent(in) :: text
      integer, intent(in) :: n
      integer, intent(inout) :: i
      integer :: c
      do while (i <= n)
         c = iachar(text(i:i))
         if (c /= 32 .and. c /= 9 .and. c /= 10 .and. c /= 13) exit
         i = i + 1
      end do
   end subroutine plain_skip

   logical function plain_ident(text, n, i, a, b) result(ok)
      character(len=*), intent(in) :: text
      integer, intent(in) :: n
      integer, intent(inout) :: i
      integer, intent(out) :: a, b
      integer :: c
      ok = .false.
      a = i
      b = i - 1
      if (i > n) return
      c = iachar(text(i:i))
      if (.not. ((c >= ichar('A') .and. c <= ichar('Z')) .or. &
                 (c >= ichar('a') .and. c <= ichar('z')) .or. c == ichar('_'))) return
      i = i + 1
      do while (i <= n)
         c = iachar(text(i:i))
         if (.not. ((c >= ichar('A') .and. c <= ichar('Z')) .or. &
                    (c >= ichar('a') .and. c <= ichar('z')) .or. &
                    (c >= ichar('0') .and. c <= ichar('9')) .or. c == ichar('_'))) exit
         i = i + 1
      end do
      b = i - 1
      ok = .true.
   end function plain_ident

   integer function plain_find(schema, idx, text, a, b) result(k)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx, a, b
      character(len=*), intent(in) :: text
      integer :: i, nn, at, p
      logical :: match
      k = 0
      nn = b - a + 1
      if (nn < 1) return
      do i = 1, schema%field_plan%nodes(idx)%nf
         if (schema%field_plan%nodes(idx)%fields(i)%name_n /= nn) cycle
         at = schema%field_plan%nodes(idx)%fields(i)%name_at
         match = .true.
         do p = 1, nn
            if (iachar(text(a + p - 1:a + p - 1)) /= &
                iachar(schema%field_plan%nodes(idx)%names(at + p - 1:at + p - 1))) &
               match = .false.
         end do
         if (.not. match) cycle
         k = i
         return
      end do
   end function plain_find

   logical function plain_value(msg, cur, root, pf, text, n, i, err) result(ok)
      type(capnp_message_t), intent(inout), target :: msg
      type(prefix_t), intent(inout) :: cur
      type(capnp_ptr_t), intent(in) :: root
      type(capnp_plan_field_t), intent(in) :: pf
      character(len=*), intent(in) :: text
      integer, intent(in) :: n
      integer, intent(inout) :: i
      integer, intent(out) :: err
      integer(int64) :: iv
      real(real64) :: fv
      real(real32) :: f32
      integer :: a, c, fn
      character(len=64) :: ftok
      err = CAPNP_OK
      ok = .false.
      if (i > n) return
      select case (pf%tw)
      case (TYPE_VOID)
         if (plain_span(text, n, i, 'void')) then
            i = i + 4
            ok = .true.
         end if
      case (TYPE_BOOL)
         if (plain_span(text, n, i, 'true')) then
            call prefix_bool(msg, cur, root, pf%off, .true., capnp_def_bool(pf%def), err)
            i = i + 4
            ok = err == CAPNP_OK
         else if (plain_span(text, n, i, 'false')) then
            call prefix_bool(msg, cur, root, pf%off, .false., capnp_def_bool(pf%def), err)
            i = i + 5
            ok = err == CAPNP_OK
         end if
      case (TYPE_INT8, TYPE_INT16, TYPE_INT32, TYPE_INT64, &
            TYPE_UINT8, TYPE_UINT16, TYPE_UINT32, TYPE_UINT64)
         if (.not. plain_u64(text, n, i, iv)) return
         if (.not. plain_fits(pf%tw, iv)) return
         call prefix_put_int(msg, cur, root, pf, iv, err)
         ok = err == CAPNP_OK
      case (TYPE_FLOAT32, TYPE_FLOAT64)
         a = i
         if (.not. plain_float_span(text, n, i)) return
         fn = i - a
         if (fn < 1 .or. fn > len(ftok)) return
         ! parse_text_f32 and capnp_parse_f64 take this local buffer.
         ! Each consumes the whole argument, so the argument length is the token.
         ftok = ' '
         ftok(1:fn) = text(a:a + fn - 1)
         if (fn >= 20) then
            if (plain_wide_digits(ftok(1:fn))) return
         end if
         if (pf%tw == TYPE_FLOAT32) then
            call parse_text_f32(ftok(1:fn), f32, err)
            if (err /= CAPNP_OK) return
            call prefix_f32(msg, cur, root, pf%off*4_int64, f32, capnp_def_f32(pf%def), err)
         else
            call capnp_parse_f64(ftok(1:fn), fv, err)
            if (err /= CAPNP_OK) return
            call prefix_f64(msg, cur, root, pf%off*8_int64, fv, capnp_def_f64(pf%def), err)
         end if
         ok = err == CAPNP_OK
      case (TYPE_TEXT)
         if (iachar(text(i:i)) /= ichar('"')) return
         a = i + 1
         i = a
         do while (i <= n)
            c = iachar(text(i:i))
            if (c == ichar('"')) exit
            if (c == 92 .or. c == 10 .or. c == 13) return
            i = i + 1
         end do
         if (i > n) return
         if (a < i) then
            call prefix_text(msg, cur, root, int(pf%off), text(a:i - 1), err)
         else
            call prefix_text(msg, cur, root, int(pf%off), '', err)
         end if
         i = i + 1
         ok = err == CAPNP_OK
      case (TYPE_LIST)
         if (pf%etw /= TYPE_INT32) return
         ok = plain_i32_list(msg, cur, root, pf, text, n, i, err)
      end select
   end function plain_value

   logical function plain_span(text, n, i, w) result(y)
      character(len=*), intent(in) :: text, w
      integer, intent(in) :: n, i
      integer :: k, m
      y = .false.
      m = len(w)
      if (i + m - 1 > n) return
      do k = 1, m
         if (iachar(text(i + k - 1:i + k - 1)) /= iachar(w(k:k))) return
      end do
      y = .true.
   end function plain_span

   logical function plain_u64(text, n, i, iv) result(ok)
      character(len=*), intent(in) :: text
      integer, intent(in) :: n
      integer, intent(inout) :: i
      integer(int64), intent(out) :: iv
      integer(int64) :: d
      integer :: c
      ok = .false.
      iv = 0_int64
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
         ! 922337203685477579*10+9 stays inside int64. A wider value
         ! is the rare tail, kept out of this loop so the common multiply
         ! stays defined and the loop can inline.
         if (iv > 922337203685477579_int64) then
            ok = plain_u64_big(text, n, i, iv, d)
            return
         end if
         iv = iv*10_int64 + d
      end do
      ok = .true.
   end function plain_u64


   logical function plain_fits(tw, iv) result(ok)
      integer, intent(in) :: tw
      integer(int64), intent(in) :: iv
      ok = .false.
      ! iv keeps the low 64 bits. At or above 2^63 only UInt64 fits.
      if (iv < 0_int64) then
         if (tw /= TYPE_UINT64) return
      end if
      select case (tw)
      case (TYPE_INT8)
         ok = iv <= 127_int64
      case (TYPE_INT16)
         ok = iv <= 32767_int64
      case (TYPE_INT32)
         ok = iv <= 2147483647_int64
      case (TYPE_INT64)
         ok = iv <= 9223372036854775807_int64
      case (TYPE_UINT8)
         ok = iv <= 255_int64
      case (TYPE_UINT16)
         ok = iv <= 65535_int64
      case (TYPE_UINT32)
         ok = iv <= 4294967295_int64
      case (TYPE_UINT64)
         ok = .true.
      end select
   end function plain_fits

   subroutine plain_put_int(root, pf, iv, err)
      type(capnp_ptr_t), intent(in) :: root
      type(capnp_plan_field_t), intent(in) :: pf
      integer(int64), intent(in) :: iv
      integer, intent(out) :: err
      select case (pf%tw)
      case (TYPE_INT8)
         call capnp_set_i8(root, pf%off, int(iv, int8), err, default=capnp_def_i8(pf%def))
      case (TYPE_INT16)
         call capnp_set_i16(root, pf%off*2_int64, int(iv, int16), err, &
                            default=capnp_def_i16(pf%def))
      case (TYPE_INT32)
         call capnp_set_i32(root, pf%off*4_int64, int(iv, int32), err, &
                            default=capnp_def_i32(pf%def))
      case (TYPE_INT64)
         call capnp_set_i64(root, pf%off*8_int64, iv, err, default=capnp_def_i64(pf%def))
      case (TYPE_UINT8)
         call capnp_set_u8(root, pf%off, int(iv, int16), err, default=capnp_def_u8(pf%def))
      case (TYPE_UINT16)
         call capnp_set_u16(root, pf%off*2_int64, int(iv, int32), err, &
                            default=capnp_def_u16(pf%def))
      case (TYPE_UINT32)
         call capnp_set_u32(root, pf%off*4_int64, iv, err, default=capnp_def_u32(pf%def))
      case (TYPE_UINT64)
         call capnp_set_u64(root, pf%off*8_int64, iv, err, default=capnp_def_i64(pf%def))
      case default
         err = CAPNP_ERR_KIND
      end select
   end subroutine plain_put_int

   logical function plain_float_span(text, n, i) result(ok)
      character(len=*), intent(in) :: text
      integer, intent(in) :: n
      integer, intent(inout) :: i
      integer :: c
      logical :: dot
      ok = .false.
      dot = .false.
      if (i > n) return
      c = iachar(text(i:i))
      if (c < ichar('0') .or. c > ichar('9')) return
      if (c == ichar('0') .and. i < n) then
         if (iachar(text(i + 1:i + 1)) >= ichar('0') .and. &
             iachar(text(i + 1:i + 1)) <= ichar('9')) return
      end if
      do while (i <= n)
         c = iachar(text(i:i))
         if (c >= ichar('0') .and. c <= ichar('9')) then
            i = i + 1
         else if (c == ichar('.') .and. .not. dot) then
            dot = .true.
            i = i + 1
            if (i > n) return
            c = iachar(text(i:i))
            if (c < ichar('0') .or. c > ichar('9')) return
         else if (c == ichar('e') .or. c == ichar('E')) then
            i = i + 1
            if (i <= n) then
               c = iachar(text(i:i))
               if (c == ichar('+') .or. c == ichar('-')) i = i + 1
            end if
            if (i > n) return
            c = iachar(text(i:i))
            if (c < ichar('0') .or. c > ichar('9')) return
            do while (i <= n)
               c = iachar(text(i:i))
               if (c < ichar('0') .or. c > ichar('9')) exit
               i = i + 1
            end do
            exit
         else
            exit
         end if
      end do
      ok = .true.
   end function plain_float_span

   !> Pure digits of length 20 or more that do not fit in uint64.
   logical function plain_wide_digits(tok) result(y)
      character(len=*), intent(in) :: tok
      integer :: k, c, n
      y = .false.
      n = len(tok)
      if (n < 20) return
      do k = 1, n
         c = iachar(tok(k:k))
         if (c < ichar('0') .or. c > ichar('9')) return
      end do
      if (n > 20) then
         y = .true.
         return
      end if
      y = tok(1:20) > '18446744073709551615'
   end function plain_wide_digits

   logical function plain_i32_list(msg, cur, root, pf, text, n, i, err) result(ok)
      type(capnp_message_t), intent(inout), target :: msg
      type(prefix_t), intent(inout) :: cur
      type(capnp_ptr_t), intent(in) :: root
      type(capnp_plan_field_t), intent(in) :: pf
      character(len=*), intent(in) :: text
      integer, intent(in) :: n
      integer, intent(inout) :: i
      integer, intent(out) :: err
      integer(int32) :: smallv(0:15)
      integer(int32), allocatable :: bigv(:)
      integer(int64) :: iv
      integer :: count, pos, j, cap, stat
      err = CAPNP_OK
      ok = .false.
      if (i > n) return
      if (iachar(text(i:i)) /= ichar('[')) return
      i = i + 1
      count = 0
      pos = i
      call plain_skip(text, n, i)
      if (i <= n) then
         if (iachar(text(i:i)) == ichar(']')) then
            i = i + 1
            call prefix_i32_list(msg, cur, root, int(pf%off), 0_int64, smallv, err)
            ok = err == CAPNP_OK
            return
         end if
      end if
      i = pos
      if (n - pos > 48) then
         cap = (n - pos)/2 + 2
         allocate (bigv(0:cap - 1), stat=stat)
         if (stat /= 0) return
         if (.not. text_i32_fill(text, n, i, bigv, count)) return
         if (count < 1) return
         call prefix_i32_list(msg, cur, root, int(pf%off), int(count, int64), &
                              bigv, err)
         ok = err == CAPNP_OK
         return
      end if
      do
         call plain_skip(text, n, i)
         if (.not. plain_u64(text, n, i, iv)) return
         if (iv < 0_int64) return
         if (iv > 2147483647_int64) return
         if (count <= 15) smallv(count) = int(iv, int32)
         count = count + 1
         call plain_skip(text, n, i)
         if (i > n) return
         if (iachar(text(i:i)) == ichar(',')) then
            i = i + 1
            cycle
         end if
         if (iachar(text(i:i)) == ichar(']')) then
            i = i + 1
            exit
         end if
         return
      end do
      if (count > 16) then
         allocate (bigv(0:count - 1))
         i = pos
         do j = 0, count - 1
            call plain_skip(text, n, i)
            if (.not. plain_u64(text, n, i, iv)) return
            bigv(j) = int(iv, int32)
            call plain_skip(text, n, i)
            if (j < count - 1) i = i + 1
         end do
         if (iachar(text(i:i)) == ichar(']')) i = i + 1
      end if
      if (count == 0) then
         call prefix_i32_list(msg, cur, root, int(pf%off), 0_int64, smallv, err)
      else if (count <= 16) then
         call prefix_i32_list(msg, cur, root, int(pf%off), int(count, int64), &
                              smallv(0:count - 1), err)
      else
         call prefix_i32_list(msg, cur, root, int(pf%off), int(count, int64), &
                              bigv, err)
      end if
      ok = err == CAPNP_OK
   end function plain_i32_list

   subroutine capnp_text_decode(schema, idx, text, msg, err, brand_env, hard_failed)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      character(len=*), intent(in), target :: text
      type(capnp_message_t), intent(inout), target :: msg
      integer, intent(out) :: err
      type(capnp_brand_env_t), intent(in), optional :: brand_env
      !> True when capnp would throw before printing any message.
      logical, intent(out), optional :: hard_failed
      type(capnp_ptr_t) :: root
      type(capnp_brand_env_t) :: env
      type(scan_t) :: sc
      integer :: dw, pw, blind_to, aware_to
      logical :: cut
      err = CAPNP_OK
      last_hard = .false.
      if (present(hard_failed)) hard_failed = .false.
      if (.not. schema%loaded) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (idx < 1 .or. idx > size(schema%nodes)) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (node_which(schema%nodes(idx)) /= NODE_STRUCT) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (plain_text_try(schema, idx, text, msg, brand_env, err)) then
         last_hard = .false.
         if (present(hard_failed)) hard_failed = .false.
         return
      end if
      err = CAPNP_OK
      call capnp_message_free(msg)
      call capnp_message_init_builder(msg, err)
      if (err /= CAPNP_OK) return
      dw = node_struct_data_words(schema%nodes(idx))
      pw = node_struct_pointer_count(schema%nodes(idx))
      root = capnp_new_struct(msg, dw, pw, err)
      if (err /= CAPNP_OK) return
      call capnp_set_root(msg, root, err)
      if (err /= CAPNP_OK) return
      sc%s => text
      sc%n = len(text)
      sc%i = 1
      ! A token the 1.4.0 lexer cannot read writes 0 bytes.
      if (.not. text_lexes(text)) then
         sc%hard = .true.
         last_hard = .true.
         err = CAPNP_ERR_ARG
         if (present(hard_failed)) hard_failed = .true.
         return
      end if
      call index_lists(sc, err)
      if (err /= CAPNP_OK) then
         ! An unbalanced bracket is not a message. capnp 1.4.0 prints nothing.
         sc%hard = .true.
         last_hard = .true.
         if (present(hard_failed)) hard_failed = .true.
         return
      end if
      ! A parenthesis inside a string joins the next group for the message
      ! split. The joined text is not a struct. The default struct is printed.
      call span_paren_cut(text, 1, blind_to, cut)
      if (cut) then
         call match_close(text, 1, aware_to, err)
         if (err == CAPNP_OK .and. blind_to > aware_to) then
            err = CAPNP_ERR_ARG
            sc%hard = .false.
            last_hard = .false.
            if (present(hard_failed)) hard_failed = .false.
            return
         end if
         err = CAPNP_OK
      end if
      if (present(brand_env)) env = brand_env
      ! `(u16 = (foo)).bar` is one member expression, not a tuple.
      ! capnp 1.4.0 writes the empty struct and does not read the body.
      if (root_expr_member(text)) then
         err = CAPNP_ERR_ARG
         last_hard = .false.
         if (present(hard_failed)) hard_failed = .false.
         return
      end if
      call parse_struct(schema, idx, root, env, sc, 0, err, .false.)
      ! Bytes after a finished root are extra tokens. capnp 1.4.0 throws
      ! before it prints. An unfinished value is not that case.
      if (.not. sc%hard .and. sc%struct_ok) then
         call skip_ws(sc)
         if (sc%i <= sc%n) then
            ! `(tag = 1).foo` is one member expression, not a tuple.
            ! capnp 1.4.0 writes the empty struct and exits 1.
            ! Other trailing tokens throw before a message is printed.
            if (root_member_tail(sc)) then
               call capnp_message_free(msg)
               call capnp_message_init_builder(msg, err)
               if (err /= CAPNP_OK) return
               root = capnp_new_struct(msg, dw, pw, err)
               if (err /= CAPNP_OK) return
               call capnp_set_root(msg, root, err)
               if (err /= CAPNP_OK) return
               err = CAPNP_ERR_ARG
               sc%hard = .false.
               last_hard = .false.
               if (present(hard_failed)) hard_failed = .false.
               return
            end if
            sc%hard = .true.
            if (err == CAPNP_OK) err = CAPNP_ERR_ARG
         end if
      end if
      if (sc%hard .and. err == CAPNP_OK) err = CAPNP_ERR_ARG
      last_hard = sc%hard
      if (present(hard_failed)) hard_failed = sc%hard
      if (err /= CAPNP_OK) return
   end subroutine capnp_text_decode

   !> Render a schema Value (a const, or a field default) in text form.
   subroutine capnp_text_encode_value(schema, typ, val, text, err, pretty, saw_cap)
      type(capnp_dyn_schema_t), intent(in) :: schema
      type(capnp_ptr_t), intent(in) :: typ, val
      character(len=:), allocatable, intent(out) :: text
      integer, intent(out) :: err
      logical, intent(in), optional :: pretty
      logical, intent(out), optional :: saw_cap
      type(enc_flags_t) :: flags
      type(capnp_brand_env_t) :: env, cenv
      integer :: ind, tw, ord, idx
      type(capnp_ptr_t) :: q, et
      integer(int8), allocatable :: raw(:)
      character(len=:), allocatable :: body, esc
      err = CAPNP_OK
      text = ''
      last_cap = .false.
      if (present(saw_cap)) saw_cap = .false.
      if (.not. schema%loaded) then
         err = CAPNP_ERR_ARG
         return
      end if
      ind = 1
      if (present(pretty)) then
         if (.not. pretty) ind = 0
      end if
      tw = type_which(typ)
      select case (tw)
      case (TYPE_VOID)
         text = 'void'
      case (TYPE_BOOL)
         if (val%kind /= CAPNP_PK_NULL .and. value_bool(val)) then
            text = 'true'
         else
            text = 'false'
         end if
      case (TYPE_INT8)
         call capnp_fmt_i64(int(capnp_def_i8(val), int64), text)
      case (TYPE_INT16)
         call capnp_fmt_i64(int(capnp_def_i16(val), int64), text)
      case (TYPE_INT32)
         call capnp_fmt_i64(int(capnp_def_i32(val), int64), text)
      case (TYPE_INT64)
         call capnp_fmt_i64(capnp_def_i64(val), text)
      case (TYPE_UINT8)
         call capnp_fmt_u64(int(capnp_def_u8(val), int64), text)
      case (TYPE_UINT16)
         call capnp_fmt_u64(int(capnp_def_u16(val), int64), text)
      case (TYPE_UINT32)
         call capnp_fmt_u64(capnp_def_u32(val), text)
      case (TYPE_UINT64)
         call capnp_fmt_u64(capnp_def_i64(val), text)
      case (TYPE_FLOAT32)
         ! A bare Float32 constant is promoted and printed as a double.
         call capnp_fmt_f64(real(capnp_def_f32(val), real64), text)
      case (TYPE_FLOAT64)
         call capnp_fmt_f64(capnp_def_f64(val), text)
      case (TYPE_TEXT)
         if (val%kind == CAPNP_PK_NULL) then
            body = ''
         else
            call value_text(val, body, err)
            if (err /= CAPNP_OK) return
         end if
         call capnp_cescape_text(body, esc, err)
         if (err /= CAPNP_OK) return
         text = '"'//esc//'"'
      case (TYPE_DATA)
         if (val%kind == CAPNP_PK_NULL) then
            esc = ''
         else
            call value_data(val, raw, err)
            if (err /= CAPNP_OK) return
            call capnp_cescape_data(raw, esc, err)
            if (err /= CAPNP_OK) return
         end if
         text = '"'//esc//'"'
      case (TYPE_ENUM)
         ord = 0
         if (val%kind /= CAPNP_PK_NULL) ord = value_enum(val)
         call enum_text(schema, type_type_id(typ), ord, text, err)
      case (TYPE_LIST)
         q = capnp_ptr_t()
         if (val%kind /= CAPNP_PK_NULL) then
            q = value_pointer(val, err)
            if (err /= CAPNP_OK) return
         end if
         et = type_list_element(typ, err)
         if (err /= CAPNP_OK) return
         if (ind == 0) then
            block
               type(buf_t), target :: sink
               flags%sink => sink
               call enc_list(flags, schema, et, q, env, ind, MODE_BARE, 0, text, err)
               if (err == CAPNP_OK) then
                  call buf_take(sink, text)
               else
                  text = ''
               end if
               flags%sink => null()
            end block
         else
            call enc_list(flags, schema, et, q, env, ind, MODE_BARE, 0, text, err)
         end if
      case (TYPE_STRUCT)
         q = capnp_ptr_t()
         if (val%kind /= CAPNP_PK_NULL) then
            q = value_pointer(val, err)
            if (err /= CAPNP_OK) return
         end if
         idx = capnp_codec_find_id(schema, type_type_id(typ))
         if (idx == 0) then
            err = CAPNP_ERR_ARG
            return
         end if
         call capnp_brand_enter(env, typ, cenv, err)
         if (err /= CAPNP_OK) return
         if (ind == 0) then
            block
               type(buf_t), target :: sink
               flags%sink => sink
               call enc_struct(flags, schema, idx, q, cenv, ind, MODE_BARE, 0, 0, text, err)
               if (err == CAPNP_OK) then
                  call buf_take(sink, text)
               else
                  text = ''
               end if
               flags%sink => null()
            end block
         else
            call enc_struct(flags, schema, idx, q, cenv, ind, MODE_BARE, 0, 0, text, err)
         end if
      case (TYPE_ANY_POINTER)
         text = '<opaque pointer>'
      case (TYPE_INTERFACE)
         text = '<external capability>'
         flags%cap = .true.
      case default
         err = CAPNP_ERR_KIND
      end select
      if (err == CAPNP_OK .and. flags%kind_bad) err = CAPNP_ERR_KIND
      last_cap = flags%cap
      if (present(saw_cap)) saw_cap = flags%cap
   end subroutine capnp_text_encode_value

   !> Locate one top-level text value. beg = 0 and err = 0 means no more input.
   subroutine capnp_text_span(text, from, beg, to, err)
      character(len=*), intent(in), target :: text
      integer, intent(in) :: from
      integer, intent(out) :: beg, to
      integer, intent(out) :: err
      type(scan_t) :: sc
      character(len=:), allocatable :: junk
      character(len=1) :: c
      logical :: cut
      err = CAPNP_OK
      beg = 0
      to = 0
      sc%s => text
      sc%n = len(text)
      sc%i = max(from, 1)
      call skip_ws(sc)
      if (sc%i > sc%n) return
      beg = sc%i
      c = text(sc%i:sc%i)
      if (c == '(') then
         ! capnp 1.4.0 counts parentheses and comments. A quote does not
         ! hide a parenthesis, so `)(` inside a string starts the next message.
         ! A `#` that hides the closer stays on the string-aware match.
         call span_paren_cut(text, sc%i, to, cut, limit=.true.)
         if (cut) then
            call absorb_text_tail(text, to)
         else
            call match_close(text, sc%i, to, err)
            if (err == CAPNP_OK) call absorb_text_tail(text, to)
         end if
      else if (c == '[') then
         call match_close(text, sc%i, to, err)
         if (err == CAPNP_OK) call absorb_text_tail(text, to)
      else if (c == '"') then
         call read_string(sc, junk, err)
         to = sc%i - 1
      else
         call read_numeric(sc, junk, err)
         to = sc%i - 1
      end if
   end subroutine capnp_text_span

   !> True when a parenthesis count that ignores quotes finds a closer.
   !> Comments hide parentheses. The cut stops on that closer. The caller
   !> keeps the tail up to the next message.
   subroutine span_paren_cut(text, beg, to, found, limit)
      character(len=*), intent(in) :: text
      integer, intent(in) :: beg
      integer, intent(out) :: to
      logical, intent(out) :: found
      !> When set, a 65th parenthesis is not a finished group.
      logical, intent(in), optional :: limit
      integer :: i, n, depth
      logical :: in_cmt
      character(len=1) :: c
      n = len(text)
      i = beg
      depth = 0
      in_cmt = .false.
      found = .false.
      to = beg
      do while (i <= n)
         c = text(i:i)
         if (in_cmt) then
            if (c == achar(10)) in_cmt = .false.
            i = i + 1
            cycle
         end if
         if (c == '#') then
            in_cmt = .true.
         else if (c == '(') then
            if (present(limit)) then
               if (limit .and. depth >= MAX_DEPTH) then
                  found = .false.
                  return
               end if
            end if
            depth = depth + 1
         else if (c == ')') then
            if (depth > 0) then
               depth = depth - 1
               if (depth == 0) then
                  to = i
                  found = .true.
                  return
               end if
            end if
         end if
         i = i + 1
      end do
   end subroutine span_paren_cut

   !> Keep bytes that follow a finished value and precede the next `(`.
   !> capnp 1.4.0 decodes that tail with the value. A non-value tail throws
   !> before the value is printed. A later `(` is the next message.
   subroutine absorb_text_tail(text, to)
      character(len=*), intent(in) :: text
      integer, intent(inout) :: to
      integer :: j, n
      character(len=1) :: c
      logical :: junk
      n = len(text)
      j = to + 1
      junk = .false.
      do while (j <= n)
         c = text(j:j)
         if (c == ' ' .or. c == achar(9) .or. c == achar(10) .or. &
             c == achar(11) .or. c == achar(12) .or. c == achar(13)) then
            if (junk) to = j
            j = j + 1
         else if (c == '#') then
            do
               j = j + 1
               if (j > n) exit
               if (text(j:j) == achar(10)) exit
            end do
         else if (c == '(') then
            return
         else if (j + 2 <= n) then
            if (text(j:j + 2) == char(239)//char(187)//char(191)) then
               ! A BOM is whitespace. The next "(" stays the next message.
               if (junk) to = j + 2
               j = j + 3
            else
               junk = .true.
               to = j
               j = j + 1
            end if
         else
            junk = .true.
            to = j
            j = j + 1
         end if
      end do
   end subroutine absorb_text_tail

   !> True when the unread tail is only `.name` chains.
   !> Whitespace and comments are skipped. The cursor stays put on failure.
   function root_member_tail(sc) result(y)
      type(scan_t), intent(inout) :: sc
      logical :: y, saw
      integer :: mark
      y = .false.
      saw = .false.
      mark = sc%i
      do
         call skip_ws(sc)
         if (peek(sc) /= '.') exit
         if (.not. take_member(sc)) then
            sc%i = mark
            return
         end if
         saw = .true.
      end do
      call skip_ws(sc)
      if (saw .and. sc%i > sc%n) y = .true.
      if (.not. y) sc%i = mark
   end function root_member_tail

   !> The whole input is `(...)` followed only by `.name` chains.
   !> That expression is not a tuple. The body is not a field value.
   function root_expr_member(text) result(y)
      character(len=*), intent(in), target :: text
      logical :: y, saw
      type(scan_t) :: sc
      integer :: depth
      character(len=1) :: c
      y = .false.
      sc%s => text
      sc%n = len(text)
      sc%i = 1
      sc%hard = .false.
      call skip_ws(sc)
      if (peek(sc) /= '(') return
      depth = 0
      do
         if (sc%i > sc%n) return
         c = peek(sc)
         if (c == '#') then
            call skip_ws(sc)
            cycle
         end if
         if (c == '"') then
            call take_dquote(sc)
            if (sc%hard) return
            cycle
         end if
         if (c == '`') then
            call take_tick(sc)
            cycle
         end if
         sc%i = sc%i + 1
         if (c == '(') then
            depth = depth + 1
         else if (c == ')') then
            depth = depth - 1
            if (depth == 0) exit
         end if
      end do
      saw = .false.
      do
         call skip_ws(sc)
         if (peek(sc) /= '.') exit
         if (.not. take_member(sc)) return
         saw = .true.
      end do
      call skip_ws(sc)
      y = saw .and. sc%i > sc%n
   end function root_expr_member

   function plan_is_struct(schema, idx) result(y)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      logical :: y
      y = .false.
      if (.not. associated(schema%field_plan)) return
      if (.not. allocated(schema%field_plan%nodes)) return
      if (idx < 1 .or. idx > size(schema%field_plan%nodes)) return
      y = schema%field_plan%nodes(idx)%state == CAPNP_PLAN_FILLED
   end function plan_is_struct

   subroutine store_plan_default(pf)
      type(capnp_plan_field_t), intent(inout) :: pf
      pf%def_bool = .false.
      pf%def_i8 = 0_int8
      pf%def_i16 = 0_int16
      pf%def_i32 = 0_int32
      pf%def_i64 = 0_int64
      pf%def_u8 = 0_int16
      pf%def_u16 = 0_int32
      pf%def_u32 = 0_int64
      pf%def_f32 = 0.0_real32
      pf%def_f64 = 0.0_real64
      if (pf%def%kind == CAPNP_PK_NULL) return
      select case (pf%tw)
      case (TYPE_BOOL)
         pf%def_bool = value_bool(pf%def)
      case (TYPE_INT8)
         pf%def_i8 = value_i8(pf%def)
      case (TYPE_INT16)
         pf%def_i16 = value_i16(pf%def)
      case (TYPE_INT32)
         pf%def_i32 = value_i32(pf%def)
      case (TYPE_INT64, TYPE_UINT64)
         pf%def_i64 = value_i64(pf%def)
      case (TYPE_UINT8)
         pf%def_u8 = value_u8(pf%def)
      case (TYPE_UINT16, TYPE_ENUM)
         pf%def_u16 = value_u16(pf%def)
      case (TYPE_UINT32)
         pf%def_u32 = value_u32(pf%def)
      case (TYPE_FLOAT32)
         pf%def_f32 = value_f32(pf%def)
      case (TYPE_FLOAT64)
         pf%def_f64 = value_f64(pf%def)
      end select
   end subroutine store_plan_default

   subroutine plan_mark_brand(t, branded, err)
      type(capnp_ptr_t), intent(in) :: t
      logical, intent(out) :: branded
      integer, intent(out) :: err
      type(capnp_ptr_t) :: bptr, scopes
      branded = .false.
      err = CAPNP_OK
      if (type_which(t) /= TYPE_STRUCT) return
      bptr = type_brand(t, err)
      if (err /= CAPNP_OK) return
      if (bptr%kind == CAPNP_PK_NULL) return
      scopes = brand_scopes(bptr, err)
      if (err /= CAPNP_OK) return
      if (scopes%kind /= CAPNP_PK_LIST) return
      branded = capnp_list_len(scopes) > 0_int64
   end subroutine plan_mark_brand

   subroutine capnp_plan_prepare(schema, idx, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      integer, intent(out) :: err
      type(capnp_plan_t), pointer :: plan
      type(capnp_ptr_t) :: fl, f, t, et, al
      type(capnp_plan_field_t) :: pf
      integer(int8), pointer :: view(:)
      character(len=:), allocatable :: blob, piece
      integer :: i, nf, n, lb, stat, c
      logical :: plain, walk
      err = CAPNP_OK
      if (.not. associated(schema%field_plan)) return
      if (idx < 1 .or. idx > size(schema%nodes)) return
      plan => schema%field_plan
      if (.not. allocated(plan%nodes)) return
      if (idx > size(plan%nodes)) return
      if (plan%nodes(idx)%state == CAPNP_PLAN_FILLED) return
      if (allocated(plan%nodes(idx)%fields)) deallocate (plan%nodes(idx)%fields)
      if (node_which(schema%nodes(idx)) /= NODE_STRUCT) then
         plan%nodes(idx)%state = CAPNP_PLAN_NOT_STRUCT
         return
      end if
      plan%nodes(idx)%disc_count = node_struct_discriminant_count(schema%nodes(idx))
      plan%nodes(idx)%disc_off = int(node_struct_discriminant_offset(schema%nodes(idx)))
      plain = plan%nodes(idx)%disc_count == 0
      walk = plain
      fl = node_struct_fields(schema%nodes(idx), err)
      if (err /= CAPNP_OK) return
      nf = int(capnp_list_len(fl))
      plan%nodes(idx)%nf = nf
      blob = ''
      if (nf > 0) then
         allocate (plan%nodes(idx)%fields(nf), stat=stat)
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            return
         end if
      end if
      do i = 1, nf
         f = capnp_list_get_struct(fl, i - 1, err)
         if (err /= CAPNP_OK) return
         pf%node_idx = 0
         pf%etw = -1
         pf%tw = -1
         pf%ptr = .false.
         pf%json_num = .false.
         pf%json_str = .false.
         pf%branded = .false.
         pf%name_n = 0
         pf%field = f
         pf%disc = field_discriminant(f)
         pf%fwhich = field_which(f)
         view => null()
         call capnp_get_text_view(f, 0, view, err)
         if (err /= CAPNP_OK) return
         pf%name_at = len(blob) + 1
         if (associated(view)) then
            n = size(view)
            lb = lbound(view, 1)
            if (n > 0) then
               if (allocated(piece)) deallocate (piece)
               allocate (character(len=n) :: piece, stat=stat)
               if (stat /= 0) then
                  err = CAPNP_ERR_ALLOC
                  return
               end if
               do c = 1, n
                  piece(c:c) = achar(iand(int(view(lb + c - 1)), 255))
                  if (iachar(piece(c:c)) < 32 .or. piece(c:c) == '"') then
                     plain = .false.
                     walk = .false.
                  end if
                  if (piece(c:c) == '\') then
                     plain = .false.
                     walk = .false.
                  end if
               end do
               blob = blob//piece
               pf%name_n = n
            end if
         end if
         al = field_annotations(f, err)
         if (err /= CAPNP_OK) return
         if (capnp_list_len(al) > 0_int64) then
            plain = .false.
            walk = .false.
         end if
         if (pf%fwhich == FIELD_GROUP) then
            plain = .false.
            walk = .false.
            pf%node_idx = capnp_codec_find_id(schema, field_group_type_id(f))
         else if (pf%fwhich == FIELD_SLOT) then
            t = field_slot_type(f, err)
            if (err /= CAPNP_OK) return
            pf%def = field_slot_default(f, err)
            if (err /= CAPNP_OK) return
            pf%tw = type_which(t)
            pf%off = field_slot_offset(f)
            call store_plan_default(pf)
            pf%ptr = pf%tw == TYPE_TEXT .or. pf%tw == TYPE_DATA .or. pf%tw == TYPE_LIST .or. &
                     pf%tw == TYPE_STRUCT .or. pf%tw == TYPE_INTERFACE .or. pf%tw == TYPE_ANY_POINTER
            pf%json_num = pf%tw == TYPE_BOOL .or. pf%tw == TYPE_INT8 .or. pf%tw == TYPE_INT16 .or. &
                          pf%tw == TYPE_INT32 .or. pf%tw == TYPE_UINT8 .or. pf%tw == TYPE_UINT16 .or. &
                          pf%tw == TYPE_UINT32 .or. pf%tw == TYPE_FLOAT32 .or. pf%tw == TYPE_FLOAT64
            pf%json_str = pf%tw == TYPE_INT64 .or. pf%tw == TYPE_UINT64 .or. pf%tw == TYPE_TEXT
            if (pf%tw == TYPE_LIST) then
               et = type_list_element(t, err)
               if (err /= CAPNP_OK) return
               pf%etw = type_which(et)
               if (pf%etw == TYPE_STRUCT) &
                  pf%node_idx = capnp_codec_find_id(schema, type_type_id(et))
               if (pf%etw /= TYPE_INT32) plain = .false.
               if (pf%etw /= TYPE_VOID .and. pf%etw /= TYPE_BOOL .and. &
                   pf%etw /= TYPE_INT8 .and. pf%etw /= TYPE_INT16 .and. &
                   pf%etw /= TYPE_INT32 .and. pf%etw /= TYPE_INT64 .and. &
                   pf%etw /= TYPE_UINT8 .and. pf%etw /= TYPE_UINT16 .and. &
                   pf%etw /= TYPE_UINT32 .and. pf%etw /= TYPE_UINT64 .and. &
                   pf%etw /= TYPE_FLOAT32 .and. pf%etw /= TYPE_FLOAT64 .and. &
                   pf%etw /= TYPE_TEXT .and. pf%etw /= TYPE_STRUCT) walk = .false.
            else if (pf%tw == TYPE_STRUCT .or. pf%tw == TYPE_ENUM) then
               pf%node_idx = capnp_codec_find_id(schema, type_type_id(t))
               plain = .false.
               if (pf%tw == TYPE_STRUCT) then
                  call plan_mark_brand(t, pf%branded, err)
                  if (err /= CAPNP_OK) return
               else
                  walk = .false.
               end if
            else if (.not. (pf%json_num .or. pf%json_str .or. pf%tw == TYPE_VOID)) then
               plain = .false.
               walk = .false.
            end if
         else
            plain = .false.
            walk = .false.
         end if
         if (nf > 0) plan%nodes(idx)%fields(i) = pf
      end do
      plan%nodes(idx)%names = blob
      plan%nodes(idx)%json_plain = plain
      plan%nodes(idx)%json_walk = walk
      plan%nodes(idx)%state = CAPNP_PLAN_FILLED
   end subroutine capnp_plan_prepare

   recursive subroutine enc_from_plan(flags, schema, idx, p, env, depth, gdepth, handled, err)
      type(enc_flags_t), intent(inout) :: flags
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx, depth, gdepth
      type(capnp_ptr_t), intent(in) :: p
      type(capnp_brand_env_t), intent(in) :: env
      logical, intent(out) :: handled
      integer, intent(out) :: err
      type(capnp_plan_field_t), pointer :: pf
      type(capnp_ptr_t) :: slot
      integer :: i, nshow, active, at, nn
      logical :: have_slot
      err = CAPNP_OK
      handled = .false.
      if (allocated(env%scopes)) then
         if (size(env%scopes) > 0) return
      end if
      if (.not. associated(schema%field_plan)) return
      call capnp_plan_prepare(schema, idx, err)
      if (err /= CAPNP_OK) return
      if (schema%field_plan%nodes(idx)%state /= CAPNP_PLAN_FILLED) return
      handled = .true.
      active = -1
      if (schema%field_plan%nodes(idx)%disc_count > 0) then
         if (p%kind == CAPNP_PK_NULL) then
            active = 0
         else
            active = capnp_which(p, schema%field_plan%nodes(idx)%disc_off)
         end if
      end if
      call buf_add(flags%sink, '(', err)
      if (err /= CAPNP_OK) return
      nshow = 0
      do i = 1, schema%field_plan%nodes(idx)%nf
         pf => schema%field_plan%nodes(idx)%fields(i)
         have_slot = .false.
         if (.not. plan_show(pf, p, active, slot, have_slot, err)) then
            if (err /= CAPNP_OK) return
            cycle
         end if
         if (nshow > 0) then
            call buf_add(flags%sink, ', ', err)
            if (err /= CAPNP_OK) return
         end if
         at = pf%name_at
         nn = pf%name_n
         if (nn > 0) then
            call buf_add(flags%sink, schema%field_plan%nodes(idx)%names(at:at + nn - 1), err)
            if (err /= CAPNP_OK) return
         end if
         call buf_add(flags%sink, ' = ', err)
         if (err /= CAPNP_OK) return
         call emit_planned(flags, schema, pf, p, env, depth, gdepth, slot, have_slot, err)
         if (err /= CAPNP_OK) return
         nshow = nshow + 1
      end do
      call buf_add(flags%sink, ')', err)
   end subroutine enc_from_plan

   subroutine blank_handle(q)
      type(capnp_ptr_t), intent(out) :: q
      q%kind = CAPNP_PK_NULL
      q%seg = 0
      q%off = 0_int64
      q%dwords = 0
      q%pwords = 0
      q%esize = -1
      q%nelem = 0_int64
      q%capidx = 0_int64
      q%schema_id = 0_int64
      q%dbits = -1_int64
      q%depth = 0
      q%frozen = .false.
      q%msg => null()
      q%live_gen = 0
   end subroutine blank_handle

   subroutine copy_handle(dst, src)
      type(capnp_ptr_t), intent(out) :: dst
      type(capnp_ptr_t), intent(in) :: src
      dst%kind = src%kind
      dst%seg = src%seg
      dst%off = src%off
      dst%dwords = src%dwords
      dst%pwords = src%pwords
      dst%esize = src%esize
      dst%nelem = src%nelem
      dst%capidx = src%capidx
      dst%schema_id = src%schema_id
      dst%dbits = src%dbits
      dst%depth = src%depth
      dst%frozen = src%frozen
      dst%msg => src%msg
      dst%live_gen = src%live_gen
   end subroutine copy_handle

   !> Read one pointer field from the arena prefix. False means the caller
   !> uses the general resolver. A null or near word fills slot.
   logical function prefix_ptr_word(p, i, slot) result(yes)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: i
      type(capnp_ptr_t), intent(inout) :: slot
      integer(int64) :: at, w, base
      integer :: k
      yes = .false.
      if (.not. associated(p%msg) .or. p%kind /= CAPNP_PK_STRUCT) return
      if (p%seg /= 1 .or. p%msg%table_slot /= 3) return
      if (p%msg%bump_gen == 0_int64) return
      if (p%msg%fix_a(1)%bump_at /= p%msg%bump_gen) return
      if (p%msg%arena_slot /= 1 .or. .not. allocated(p%msg%arena_a)) return
      if (i < 0 .or. i >= p%pwords) return
      at = p%off + int(p%dwords, int64)*8_int64 + int(i, int64)*8_int64
      if (at < 0_int64 .or. at + 8_int64 > p%msg%bump_len) return
      w = cp_get_i64(p%msg%arena_a, at)
      if (w /= 0_int64) then
         k = wp_kind(w)
         if (k /= CAPNP_WK_STRUCT .and. k /= CAPNP_WK_LIST) return
         if (k == CAPNP_WK_LIST .and. wp_list_esize(w) == CAPNP_SZ_COMPOSITE) return
         if (.not. prefix_inside(p%msg%bump_len, at, w)) return
      end if
      yes = .true.
      slot%frozen = p%frozen
      if (w == 0_int64) return
      base = at + 8_int64 + int(wp_offset(w), int64)*8_int64
      slot%msg => p%msg
      slot%live_gen = p%live_gen
      slot%seg = 1
      slot%off = base
      slot%depth = p%depth + 1
      if (wp_kind(w) == CAPNP_WK_STRUCT) then
         slot%kind = CAPNP_PK_STRUCT
         slot%dwords = wp_struct_dwords(w)
         slot%pwords = wp_struct_pwords(w)
      else
         slot%kind = CAPNP_PK_LIST
         slot%esize = wp_list_esize(w)
         slot%nelem = wp_list_count(w)
      end if
   end function prefix_ptr_word

   !> True when the near object described by w, whose pointer sits at at,
   !> fits in a segment of len bytes.
   logical function prefix_inside(len, at, w) result(yes)
      integer(int64), intent(in) :: len, at, w
      integer(int64) :: base, need, cnt
      integer :: es
      yes = .false.
      base = at + 8_int64 + int(wp_offset(w), int64)*8_int64
      if (base < 0_int64 .or. base > len) return
      if (wp_kind(w) == CAPNP_WK_STRUCT) then
         need = int(wp_struct_dwords(w) + wp_struct_pwords(w), int64)*8_int64
      else
         es = wp_list_esize(w)
         cnt = wp_list_count(w)
         select case (es)
         case (CAPNP_SZ_VOID)
            need = 0_int64
         case (CAPNP_SZ_BIT)
            need = (cnt + 7_int64)/8_int64
         case (CAPNP_SZ_BYTE)
            need = cnt
         case (CAPNP_SZ_TWO)
            need = cnt*2_int64
         case (CAPNP_SZ_FOUR)
            need = cnt*4_int64
         case (CAPNP_SZ_EIGHT, CAPNP_SZ_PTR)
            need = cnt*8_int64
         case default
            return
         end select
      end if
      if (need < 0_int64 .or. need > len - base) return
      yes = .true.
   end function prefix_inside

   function plan_show(pf, p, active, slot, have_slot, err) result(y)
      type(capnp_plan_field_t), intent(in) :: pf
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: active
      type(capnp_ptr_t), intent(out) :: slot
      logical, intent(out) :: have_slot
      integer, intent(out) :: err
      logical :: y
      err = CAPNP_OK
      y = .false.
      have_slot = .false.
      call blank_handle(slot)
      if (pf%disc /= NO_DISCRIMINANT .and. pf%disc /= active) return
      if (pf%fwhich == FIELD_GROUP) then
         y = .true.
         return
      end if
      if (.not. pf%ptr) then
         y = .true.
         return
      end if
      if (p%kind == CAPNP_PK_NULL) then
         if (pf%disc /= NO_DISCRIMINANT .and. pf%disc /= 0) y = .true.
         return
      end if
      if (pf%tw == TYPE_ANY_POINTER) then
         if (pf%disc /= NO_DISCRIMINANT .and. pf%disc /= 0) then
            y = .true.
            return
         end if
         y = capnp_hasp_checked(p, int(pf%off), err)
         if (err /= CAPNP_OK) then
            y = .false.
            return
         end if
         if (.not. y .and. pf%disc /= NO_DISCRIMINANT .and. pf%disc /= 0) y = .true.
         return
      end if
      if (prefix_ptr_word(p, int(pf%off), slot)) then
         if (slot%kind == CAPNP_PK_NULL) then
            if (pf%disc /= NO_DISCRIMINANT .and. pf%disc /= 0) y = .true.
            return
         end if
         have_slot = .true.
         y = .true.
         return
      end if
      call capnp_read_ptr(p, int(pf%off), slot, err)
      if (err /= CAPNP_OK) return
      if (slot%kind == CAPNP_PK_NULL) then
         if (pf%disc /= NO_DISCRIMINANT .and. pf%disc /= 0) y = .true.
         return
      end if
      have_slot = .true.
      y = .true.
   end function plan_show

   !> True when enc_from_plan would encode this group. A nonempty brand,
   !> a missing plan, or a node that stays unfilled stays on enc_struct.
   logical function group_sink_ok(schema, env, idx, err) result(y)
      type(capnp_dyn_schema_t), intent(in) :: schema
      type(capnp_brand_env_t), intent(in) :: env
      integer, intent(in) :: idx
      integer, intent(out) :: err
      y = .false.
      err = CAPNP_OK
      if (allocated(env%scopes)) then
         if (size(env%scopes) > 0) return
      end if
      if (.not. associated(schema%field_plan)) return
      call capnp_plan_prepare(schema, idx, err)
      if (err /= CAPNP_OK) return
      if (.not. allocated(schema%field_plan%nodes)) return
      if (idx < 1 .or. idx > size(schema%field_plan%nodes)) return
      y = schema%field_plan%nodes(idx)%state == CAPNP_PLAN_FILLED
   end function group_sink_ok

   !> Group frames live on the heap. A repeated group returns CAPNP_ERR_DEPTH.
   !> A chain of groups does not add one call frame per group.
   recursive subroutine enc_group_sink(flags, schema, idx, p, env, depth, gdepth, err)
      type(enc_flags_t), intent(inout) :: flags
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx, depth, gdepth
      type(capnp_ptr_t), intent(in) :: p
      type(capnp_brand_env_t), intent(in) :: env
      integer, intent(out) :: err
      type :: gsframe
         integer :: idx
         integer :: gdepth
         integer :: i
         integer :: nshow
         integer :: active
         integer :: phase
      end type gsframe
      type(gsframe), allocatable :: stk(:), tmp(:)
      type(capnp_ptr_t) :: slot
      logical, allocatable :: seen(:)
      logical :: down, have_slot
      integer :: sp, cap, stat, nf, at, nn, ncap, k, node
      err = CAPNP_OK
      if (.not. associated(flags%sink)) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (.not. allocated(schema%nodes) .or. .not. associated(schema%field_plan)) then
         err = CAPNP_ERR_ARG
         return
      end if
      allocate (seen(size(schema%nodes)), stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      seen = .false.
      allocate (stk(8), stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      cap = 8
      sp = 1
      stk(1)%idx = idx
      stk(1)%gdepth = gdepth
      stk(1)%phase = 0
      stk(1)%i = 1
      stk(1)%nshow = 0
      stk(1)%active = -1
      walk: do
         down = .false.
         if (stk(sp)%phase == 0) then
            if (depth > depth_cap(p) .or. stk(sp)%gdepth > size(seen)) then
               err = CAPNP_ERR_DEPTH
               exit walk
            end if
            if (stk(sp)%idx < 1 .or. stk(sp)%idx > size(seen)) then
               err = CAPNP_ERR_ARG
               exit walk
            end if
            if (seen(stk(sp)%idx)) then
               err = CAPNP_ERR_DEPTH
               exit walk
            end if
            seen(stk(sp)%idx) = .true.
            call capnp_plan_prepare(schema, stk(sp)%idx, err)
            if (err /= CAPNP_OK) exit walk
            if (schema%field_plan%nodes(stk(sp)%idx)%state /= CAPNP_PLAN_FILLED) then
               err = CAPNP_ERR_ARG
               exit walk
            end if
            stk(sp)%active = -1
            if (schema%field_plan%nodes(stk(sp)%idx)%disc_count > 0) then
               if (p%kind == CAPNP_PK_NULL) then
                  stk(sp)%active = 0
               else
                  stk(sp)%active = capnp_which(p, &
                     schema%field_plan%nodes(stk(sp)%idx)%disc_off)
               end if
            end if
            call buf_add(flags%sink, '(', err)
            if (err /= CAPNP_OK) exit walk
            stk(sp)%i = 1
            stk(sp)%nshow = 0
            stk(sp)%phase = 1
         end if
         node = stk(sp)%idx
         nf = schema%field_plan%nodes(node)%nf
         do while (stk(sp)%i <= nf)
            k = stk(sp)%i
            stk(sp)%i = k + 1
            if (.not. plan_show(schema%field_plan%nodes(node)%fields(k), p, &
                                stk(sp)%active, slot, have_slot, err)) then
               if (err /= CAPNP_OK) exit walk
               cycle
            end if
            if (stk(sp)%nshow > 0) then
               call buf_add(flags%sink, ', ', err)
               if (err /= CAPNP_OK) exit walk
            end if
            at = schema%field_plan%nodes(node)%fields(k)%name_at
            nn = schema%field_plan%nodes(node)%fields(k)%name_n
            if (nn > 0) then
               call buf_add(flags%sink, schema%field_plan%nodes(node)%names(at:at + nn - 1), err)
               if (err /= CAPNP_OK) exit walk
            end if
            call buf_add(flags%sink, ' = ', err)
            if (err /= CAPNP_OK) exit walk
            stk(sp)%nshow = stk(sp)%nshow + 1
            if (schema%field_plan%nodes(node)%fields(k)%fwhich == FIELD_GROUP) then
               if (schema%field_plan%nodes(node)%fields(k)%node_idx < 1) then
                  err = CAPNP_ERR_ARG
                  exit walk
               end if
               if (sp >= cap) then
                  ncap = cap*2
                  allocate (tmp(ncap), stat=stat)
                  if (stat /= 0) then
                     err = CAPNP_ERR_ALLOC
                     exit walk
                  end if
                  tmp(1:cap) = stk(1:cap)
                  call move_alloc(tmp, stk)
                  cap = ncap
               end if
               stk(sp + 1)%idx = schema%field_plan%nodes(node)%fields(k)%node_idx
               stk(sp + 1)%gdepth = stk(sp)%gdepth + 1
               stk(sp + 1)%phase = 0
               stk(sp + 1)%i = 1
               stk(sp + 1)%nshow = 0
               stk(sp + 1)%active = -1
               sp = sp + 1
               down = .true.
               exit
            end if
            call emit_planned(flags, schema, schema%field_plan%nodes(node)%fields(k), p, env, &
                              depth, stk(sp)%gdepth, slot, have_slot, err)
            if (err /= CAPNP_OK) exit walk
         end do
         if (err /= CAPNP_OK) exit walk
         if (down) cycle walk
         call buf_add(flags%sink, ')', err)
         if (err /= CAPNP_OK) exit walk
         seen(stk(sp)%idx) = .false.
         sp = sp - 1
         if (sp < 1) exit walk
      end do walk
   end subroutine enc_group_sink

   recursive subroutine emit_planned(flags, schema, pf, p, env, depth, gdepth, slot, have_slot, err)
      type(enc_flags_t), intent(inout) :: flags
      type(capnp_dyn_schema_t), intent(in) :: schema
      type(capnp_plan_field_t), intent(in) :: pf
      type(capnp_ptr_t), intent(in) :: p
      type(capnp_brand_env_t), intent(in) :: env
      integer, intent(in) :: depth, gdepth
      type(capnp_ptr_t), intent(in) :: slot
      logical, intent(in) :: have_slot
      integer, intent(out) :: err
      type(capnp_ptr_t) :: q
      character(len=:), allocatable :: text
      integer(int8), allocatable :: raw(:)
      err = CAPNP_OK
      if (pf%fwhich == FIELD_GROUP) then
         call enc_group_sink(flags, schema, pf%node_idx, p, env, depth, gdepth + 1, err)
         return
      end if
      if (pf%ptr .and. .not. have_slot) then
         call enc_field_value(flags, schema, pf%field, p, env, 0, MODE_PREF, depth, gdepth, text, err)
         return
      end if
      select case (pf%tw)
      case (TYPE_VOID)
         call emit_lit(flags, .true., 'void', text, err)
      case (TYPE_BOOL)
         if (capnp_get_bool(p, pf%off, default=pf%def_bool)) then
            call emit_lit(flags, .true., 'true', text, err)
         else
            call emit_lit(flags, .true., 'false', text, err)
         end if
      case (TYPE_INT8)
         call emit_i64(flags, .true., int(capnp_get_i8(p, pf%off, default=pf%def_i8), &
                                          int64), text, err)
      case (TYPE_INT16)
         call emit_i64(flags, .true., int(capnp_get_i16(p, pf%off*2_int64, &
                                                       default=pf%def_i16), int64), text, err)
      case (TYPE_INT32)
         call emit_i64(flags, .true., int(capnp_get_i32(p, pf%off*4_int64, &
                                                       default=pf%def_i32), int64), text, err)
      case (TYPE_INT64)
         call emit_i64(flags, .true., capnp_get_i64(p, pf%off*8_int64, default=pf%def_i64), &
                       text, err)
      case (TYPE_UINT8)
         call emit_u64(flags, .true., int(capnp_get_u8(p, pf%off, default=pf%def_u8), &
                                          int64), text, err)
      case (TYPE_UINT16)
         call emit_u64(flags, .true., int(capnp_get_u16(p, pf%off*2_int64, &
                                                       default=pf%def_u16), int64), text, err)
      case (TYPE_UINT32)
         call emit_u64(flags, .true., capnp_get_u32(p, pf%off*4_int64, default=pf%def_u32), &
                       text, err)
      case (TYPE_UINT64)
         call emit_u64(flags, .true., capnp_get_i64(p, pf%off*8_int64, default=pf%def_i64), &
                       text, err)
      case (TYPE_FLOAT32)
         call emit_f32(flags, .true., capnp_get_f32(p, pf%off*4_int64, default=pf%def_f32), &
                       text, err)
      case (TYPE_FLOAT64)
         call emit_f64(flags, .true., capnp_get_f64(p, pf%off*8_int64, default=pf%def_f64), &
                       text, err)
      case (TYPE_TEXT)
         if (have_slot) then
            call copy_handle(q, slot)
         else
            call blank_handle(q)
            if (p%kind /= CAPNP_PK_NULL) then
               call capnp_read_ptr(p, int(pf%off), q, err)
               if (err == CAPNP_ERR_KIND .or. err == CAPNP_ERR_BOUNDS) then
                  flags%kind_bad = .true.
                  err = CAPNP_OK
                  call blank_handle(q)
               end if
               if (err /= CAPNP_OK) return
            end if
         end if
         call sink_quote_text_ptr(flags%sink, q, err)
         if (err == CAPNP_ERR_KIND) then
            flags%kind_bad = .true.
            err = CAPNP_OK
            call sink_quote_text(flags%sink, '', err)
         end if
      case (TYPE_LIST)
         if (have_slot) then
            call copy_handle(q, slot)
         else
            call blank_handle(q)
            if (p%kind /= CAPNP_PK_NULL) then
               call capnp_read_ptr(p, int(pf%off), q, err)
               if (err == CAPNP_ERR_KIND .or. err == CAPNP_ERR_BOUNDS) then
                  flags%kind_bad = .true.
                  err = CAPNP_OK
                  call blank_handle(q)
               end if
               if (err /= CAPNP_OK) return
            end if
         end if
         if (pf%etw == TYPE_INT32 .and. q%kind == CAPNP_PK_LIST) then
            if (.not. sink_i32_list(flags%sink, q, err)) then
               call enc_field_value(flags, schema, pf%field, p, env, 0, MODE_PREF, depth, gdepth, &
                                    text, err)
            end if
         else if (q%kind == CAPNP_PK_NULL) then
            call emit_lit(flags, .true., '[]', text, err)
         else
            call enc_field_value(flags, schema, pf%field, p, env, 0, MODE_PREF, depth, gdepth, &
                                 text, err)
         end if
      case (TYPE_STRUCT)
         if (have_slot) then
            call copy_handle(q, slot)
         else
            call blank_handle(q)
            if (p%kind /= CAPNP_PK_NULL) then
               call capnp_read_ptr(p, int(pf%off), q, err)
               if (err /= CAPNP_OK) return
            end if
         end if
         if (q%kind /= CAPNP_PK_NULL .and. q%kind /= CAPNP_PK_STRUCT) then
            flags%kind_bad = .true.
            call blank_handle(q)
         end if
         if (pf%node_idx < 1) then
            err = CAPNP_ERR_ARG
            return
         end if
         if (pf%branded) then
            call emit_branded_struct(flags, schema, pf, q, env, depth, text, err)
         else
            call enc_struct(flags, schema, pf%node_idx, q, env, 0, MODE_BARE, depth + 1, 0, text, err)
         end if
      case (TYPE_DATA)
         call capnp_get_data(p, int(pf%off), raw, err)
         if (err == CAPNP_ERR_KIND) then
            flags%kind_bad = .true.
            err = CAPNP_OK
            raw = [integer(int8) ::]
         end if
         if (err /= CAPNP_OK) return
         call sink_quote_data(flags%sink, raw, err)
      case (TYPE_ANY_POINTER)
         call emit_lit(flags, .true., '<opaque pointer>', text, err)
      case (TYPE_INTERFACE)
         flags%cap = .true.
         call emit_lit(flags, .true., '<external capability>', text, err)
      case default
         call enc_field_value(flags, schema, pf%field, p, env, 0, MODE_PREF, depth, gdepth, text, err)
      end select
   end subroutine emit_planned

   recursive subroutine emit_branded_struct(flags, schema, pf, q, env, depth, text, err)
      type(enc_flags_t), intent(inout) :: flags
      type(capnp_dyn_schema_t), intent(in) :: schema
      type(capnp_plan_field_t), intent(in) :: pf
      type(capnp_ptr_t), intent(in) :: q
      type(capnp_brand_env_t), intent(in) :: env
      integer, intent(in) :: depth
      character(len=:), allocatable, intent(out) :: text
      integer, intent(out) :: err
      type(capnp_ptr_t) :: raw_t, t
      type(capnp_brand_env_t) :: cenv
      integer :: bidx
      raw_t = field_slot_type(pf%field, err)
      if (err /= CAPNP_OK) return
      t = capnp_brand_resolve(env, raw_t)
      call capnp_brand_enter(env, t, cenv, err)
      if (err /= CAPNP_OK) return
      bidx = pf%node_idx
      if (type_which(t) == TYPE_STRUCT) then
         bidx = capnp_codec_find_id(schema, type_type_id(t))
         if (bidx < 1) bidx = pf%node_idx
      end if
      call enc_struct(flags, schema, bidx, q, cenv, 0, MODE_BARE, depth + 1, 0, text, err)
   end subroutine emit_branded_struct

   recursive subroutine enc_struct(flags, schema, idx, p, env, indent, mode, depth, gdepth, out, err)
      type(enc_flags_t), intent(inout) :: flags
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx, indent, mode, depth, gdepth
      type(capnp_ptr_t), intent(in) :: p
      type(capnp_brand_env_t), intent(in) :: env
      character(len=:), allocatable, intent(out) :: out
      integer, intent(out) :: err
      type(piece_t), allocatable :: items(:)
      type(capnp_ptr_t) :: fl, f
      character(len=:), allocatable :: nm, val, body
      integer(int8), pointer :: name_view(:)
      integer :: i, n, nf, active, fd
      logical :: show, direct
      err = CAPNP_OK
      direct = associated(flags%sink) .and. indent == 0
      if (.not. direct) out = ''
      if (depth > depth_cap(p) .or. gdepth > size(schema%nodes)) then
         err = CAPNP_ERR_DEPTH
         return
      end if
      if (idx < 1 .or. idx > size(schema%nodes)) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (direct) then
         call enc_from_plan(flags, schema, idx, p, env, depth, gdepth, direct, err)
         if (direct) return
         if (err /= CAPNP_OK) return
         direct = associated(flags%sink) .and. indent == 0
      end if
      active = -1
      if (node_struct_discriminant_count(schema%nodes(idx)) > 0) then
         if (p%kind == CAPNP_PK_NULL) then
            active = 0
         else
            active = capnp_which(p, int(node_struct_discriminant_offset(schema%nodes(idx))))
         end if
      end if
      fl = node_struct_fields(schema%nodes(idx), err)
      if (err /= CAPNP_OK) return
      nf = int(capnp_list_len(fl))
      n = 0
      if (direct) then
         call buf_add(flags%sink, '(', err)
         if (err /= CAPNP_OK) return
      end if
      do i = 0, nf - 1
         f = capnp_list_get_struct(fl, i, err)
         if (err /= CAPNP_OK) return
         fd = field_discriminant(f)
         if (fd /= NO_DISCRIMINANT) then
            if (fd /= active) cycle
            if (fd == 0 .or. .not. slot_is_anyptr(f)) then
               show = capnp_codec_field_present(f, p, err)
               if (err /= CAPNP_OK) return
               if (fd == 0 .and. .not. show) cycle
            end if
         else
            show = capnp_codec_field_present(f, p, err)
            if (err /= CAPNP_OK) return
            if (.not. show) cycle
         end if
         if (direct) then
            if (n > 0) then
               call buf_add(flags%sink, ', ', err)
               if (err /= CAPNP_OK) return
            end if
            name_view => null()
            call capnp_get_text_view(f, 0, name_view, err)
            if (err /= CAPNP_OK) return
            call buf_add_view(flags%sink, name_view, err)
            if (err /= CAPNP_OK) return
            call buf_add(flags%sink, ' = ', err)
            if (err /= CAPNP_OK) return
            call enc_field_value(flags, schema, f, p, env, 0, MODE_PREF, depth, gdepth, val, err)
            if (err /= CAPNP_OK) return
            n = n + 1
         else
            call field_name(f, nm, err)
            if (err /= CAPNP_OK) return
            call enc_field_value(flags, schema, f, p, env, next_ind(indent), MODE_PREF, depth, &
                                 gdepth, val, err)
            if (err /= CAPNP_OK) return
            call push(items, n, nm//' = '//val, err)
            if (err /= CAPNP_OK) return
         end if
      end do
      if (direct) then
         call buf_add(flags%sink, ')', err)
         return
      end if
      call join_items(items, n, indent, mode, .true., body, err)
      if (err /= CAPNP_OK) return
      out = '('//body//')'
   end subroutine enc_struct

   !> True for a slot field whose schema type is AnyPointer.
   function slot_is_anyptr(f) result(y)
      type(capnp_ptr_t), intent(in) :: f
      logical :: y
      type(capnp_ptr_t) :: t
      integer :: err
      y = .false.
      if (field_which(f) /= FIELD_SLOT) return
      t = field_slot_type(f, err)
      if (err /= CAPNP_OK) return
      y = type_which(t) == TYPE_ANY_POINTER
   end function slot_is_anyptr

   recursive subroutine enc_field_value(flags, schema, f, p, env, indent, mode, depth, gdepth, out, err)
      type(enc_flags_t), intent(inout) :: flags
      type(capnp_dyn_schema_t), intent(in) :: schema
      type(capnp_ptr_t), intent(in) :: f, p
      type(capnp_brand_env_t), intent(in) :: env
      integer, intent(in) :: indent, mode, depth, gdepth
      character(len=:), allocatable, intent(out) :: out
      integer, intent(out) :: err
      type(capnp_ptr_t) :: raw_t, t, q, et, dv
      type(capnp_brand_env_t) :: cenv
      character(len=:), allocatable :: s, esc
      integer(int8), allocatable :: raw(:)
      integer :: tw, idx, ord
      integer(int64) :: off, bits
      logical :: direct
      err = CAPNP_OK
      direct = associated(flags%sink) .and. indent == 0
      if (.not. direct) out = ''
      if (field_which(f) == FIELD_GROUP) then
         idx = capnp_codec_find_id(schema, field_group_type_id(f))
         if (idx == 0) then
            err = CAPNP_ERR_ARG
            return
         end if
         if (direct .and. group_sink_ok(schema, env, idx, err)) then
            call enc_group_sink(flags, schema, idx, p, env, depth, gdepth + 1, err)
         else if (err == CAPNP_OK) then
            call enc_struct(flags, schema, idx, p, env, indent, mode, depth, &
                            gdepth + 1, out, err)
         end if
         return
      end if
      raw_t = field_slot_type(f, err)
      if (err /= CAPNP_OK) return
      t = capnp_brand_resolve(env, raw_t)
      dv = field_slot_default(f, err)
      if (err /= CAPNP_OK) return
      tw = type_which(t)
      off = field_slot_offset(f)
      select case (tw)
      case (TYPE_VOID)
         call emit_lit(flags, direct, 'void', out, err)
      case (TYPE_BOOL)
         if (capnp_get_bool(p, off, default=capnp_def_bool(dv))) then
            call emit_lit(flags, direct, 'true', out, err)
         else
            call emit_lit(flags, direct, 'false', out, err)
         end if
      case (TYPE_INT8)
         call emit_i64(flags, direct, int(capnp_get_i8(p, off, default=capnp_def_i8(dv)), int64), out, err)
      case (TYPE_INT16)
         call emit_i64(flags, direct, &
            int(capnp_get_i16(p, off*2_int64, default=capnp_def_i16(dv)), int64), out, err)
      case (TYPE_INT32)
         call emit_i64(flags, direct, &
            int(capnp_get_i32(p, off*4_int64, default=capnp_def_i32(dv)), int64), out, err)
      case (TYPE_INT64)
         call emit_i64(flags, direct, capnp_get_i64(p, off*8_int64, default=capnp_def_i64(dv)), out, err)
      case (TYPE_UINT8)
         call emit_u64(flags, direct, int(capnp_get_u8(p, off, default=capnp_def_u8(dv)), int64), out, err)
      case (TYPE_UINT16, TYPE_ENUM)
         ord = int(capnp_get_u16(p, off*2_int64, default=capnp_def_u16(dv)))
         if (tw == TYPE_ENUM) then
            call enum_text(schema, type_type_id(t), ord, out, err)
            if (err == CAPNP_OK .and. direct) call buf_add(flags%sink, out, err)
         else
            call emit_u64(flags, direct, int(ord, int64), out, err)
         end if
      case (TYPE_UINT32)
         call emit_u64(flags, direct, capnp_get_u32(p, off*4_int64, default=capnp_def_u32(dv)), out, err)
      case (TYPE_UINT64)
         bits = capnp_get_i64(p, off*8_int64, default=capnp_def_i64(dv))
         call emit_u64(flags, direct, bits, out, err)
      case (TYPE_FLOAT32)
         call emit_f32(flags, direct, capnp_get_f32(p, off*4_int64, default=capnp_def_f32(dv)), out, err)
      case (TYPE_FLOAT64)
         call emit_f64(flags, direct, capnp_get_f64(p, off*8_int64, default=capnp_def_f64(dv)), out, err)
      case (TYPE_TEXT)
         q = capnp_ptr_t()
         if (p%kind /= CAPNP_PK_NULL) then
            q = capnp_getp(p, int(off), err)
            if (err /= CAPNP_OK) return
         end if
         if (q%kind == CAPNP_PK_NULL) then
            if (dv%kind /= CAPNP_PK_NULL) then
               call value_text(dv, s, err)
               if (err /= CAPNP_OK) return
            else
               s = ''
            end if
         else
            call capnp_get_text(p, int(off), s, err)
            if (err == CAPNP_ERR_KIND) then
               flags%kind_bad = .true.
               err = CAPNP_OK
               s = ''
            end if
            if (err /= CAPNP_OK) return
         end if
         if (direct) then
            call sink_quote_text(flags%sink, s, err)
         else
            call capnp_cescape_text(s, esc, err)
            if (err /= CAPNP_OK) return
            out = '"'//esc//'"'
         end if
      case (TYPE_DATA)
         q = capnp_ptr_t()
         if (p%kind /= CAPNP_PK_NULL) then
            q = capnp_getp(p, int(off), err)
            if (err /= CAPNP_OK) return
         end if
         if (q%kind == CAPNP_PK_NULL) then
            if (dv%kind /= CAPNP_PK_NULL) then
               call value_data(dv, raw, err)
               if (err /= CAPNP_OK) return
            else
               raw = [integer(int8) ::]
            end if
         else
            call capnp_get_data(p, int(off), raw, err)
            if (err == CAPNP_ERR_KIND) then
               flags%kind_bad = .true.
               err = CAPNP_OK
               raw = [integer(int8) ::]
            end if
            if (err /= CAPNP_OK) return
         end if
         if (direct) then
            call sink_quote_data(flags%sink, raw, err)
         else
            call capnp_cescape_data(raw, esc, err)
            if (err /= CAPNP_OK) return
            out = '"'//esc//'"'
         end if
      case (TYPE_LIST)
         q = capnp_ptr_t()
         if (p%kind /= CAPNP_PK_NULL) then
            q = capnp_getp(p, int(off), err)
            if (err == CAPNP_ERR_KIND .or. err == CAPNP_ERR_BOUNDS) then
               flags%kind_bad = .true.
               err = CAPNP_OK
               q = capnp_ptr_t()
            end if
            if (err /= CAPNP_OK) return
         end if
         if (q%kind == CAPNP_PK_NULL .and. dv%kind /= CAPNP_PK_NULL) then
            q = value_pointer(dv, err)
            if (err /= CAPNP_OK) return
         end if
         et = type_list_element(t, err)
         if (err /= CAPNP_OK) return
         call enc_list(flags, schema, et, q, env, indent, mode, depth + 1, out, err)
      case (TYPE_STRUCT)
         q = capnp_ptr_t()
         if (p%kind /= CAPNP_PK_NULL) then
            q = capnp_getp(p, int(off), err)
            if (err /= CAPNP_OK) return
         end if
         if (q%kind == CAPNP_PK_NULL .and. dv%kind /= CAPNP_PK_NULL) then
            q = value_pointer(dv, err)
            if (err /= CAPNP_OK) return
         end if
         if (q%kind /= CAPNP_PK_NULL .and. q%kind /= CAPNP_PK_STRUCT) then
            flags%kind_bad = .true.
            q = capnp_ptr_t()
         end if
         idx = capnp_codec_find_id(schema, type_type_id(t))
         if (idx == 0) then
            err = CAPNP_ERR_ARG
            return
         end if
         call capnp_brand_enter(env, t, cenv, err)
         if (err /= CAPNP_OK) return
         call enc_struct(flags, schema, idx, q, cenv, indent, mode, depth + 1, 0, out, err)
      case (TYPE_ANY_POINTER)
         call emit_lit(flags, direct, '<opaque pointer>', out, err)
      case (TYPE_INTERFACE)
         call emit_lit(flags, direct, '<external capability>', out, err)
         flags%cap = .true.
      case default
         err = CAPNP_ERR_KIND
      end select
   end subroutine enc_field_value

   recursive subroutine enc_list(flags, schema, raw_et, lst, env, indent, mode, depth, out, err)
      type(enc_flags_t), intent(inout) :: flags
      type(capnp_dyn_schema_t), intent(in) :: schema
      type(capnp_ptr_t), intent(in) :: raw_et, lst
      type(capnp_brand_env_t), intent(in) :: env
      integer, intent(in) :: indent, mode, depth
      character(len=:), allocatable, intent(out) :: out
      integer, intent(out) :: err
      type(piece_t), allocatable :: items(:)
      type(capnp_ptr_t) :: et
      character(len=:), allocatable :: el, body
      integer(int64) :: i, nlen
      integer :: n, stat
      logical :: direct
      err = CAPNP_OK
      direct = associated(flags%sink) .and. indent == 0
      if (.not. direct) out = ''
      if (depth > depth_cap(lst)) then
         err = CAPNP_ERR_DEPTH
         return
      end if
      if (lst%kind /= CAPNP_PK_LIST) then
         if (lst%kind /= CAPNP_PK_NULL) flags%kind_bad = .true.
         call emit_lit(flags, direct, '[]', out, err)
         return
      end if
      et = capnp_brand_resolve(env, raw_et)
      if (.not. list_readable(et, lst)) then
         flags%kind_bad = .true.
         call emit_lit(flags, direct, '[]', out, err)
         return
      end if
      nlen = capnp_list_len(lst)
      if (direct) then
         if (type_which(et) == TYPE_INT32) then
            if (sink_i32_list(flags%sink, lst, err)) return
            if (err /= CAPNP_OK) return
         else if (nlen > 64_int64) then
            if (capnp_plain_int_list(et, lst, ', ', .false., out, err)) then
               if (err == CAPNP_OK) call buf_add(flags%sink, out, err)
               return
            end if
            if (err /= CAPNP_OK) return
         else if (sink_plain_ints(flags%sink, et, lst, err)) then
            return
         end if
         if (err /= CAPNP_OK) return
         call buf_add(flags%sink, '[', err)
         if (err /= CAPNP_OK) return
         n = 0
         do i = 0_int64, nlen - 1_int64
            if (n > 0) then
               call buf_add(flags%sink, ', ', err)
               if (err /= CAPNP_OK) return
            end if
            call enc_element(flags, schema, et, lst, i, env, 0, MODE_BARE, depth + 1, el, err)
            if (err /= CAPNP_OK) return
            n = n + 1
         end do
         call buf_add(flags%sink, ']', err)
         return
      end if
      if (indent == 0 .and. type_which(et) == TYPE_INT32 .and. nlen > 0_int64 .and. &
          nlen <= int(huge(n), int64)) then
         block
            integer(int32), allocatable :: vals(:)
            allocate (vals(0:int(nlen) - 1), stat=stat)
            if (stat == 0) then
               call capnp_list_get_items_i32(lst, vals, err)
               if (err == CAPNP_OK) then
                  call capnp_bracket_i32(vals, int(nlen), ', ', out, err)
                  return
               end if
               if (err /= CAPNP_ERR_KIND) return
               err = CAPNP_OK
            end if
         end block
      end if
      if (indent == 0) then
         if (capnp_plain_int_list(et, lst, ', ', .false., out, err)) return
         if (err /= CAPNP_OK) return
      end if
      n = 0
      do i = 0_int64, nlen - 1_int64
         call enc_element(flags, schema, et, lst, i, env, next_ind(indent), MODE_BARE, depth + 1, el, err)
         if (err /= CAPNP_OK) return
         call push(items, n, el, err)
         if (err /= CAPNP_OK) return
      end do
      call join_items(items, n, indent, mode, .false., body, err)
      if (err /= CAPNP_OK) return
      out = '['//body//']'
   end subroutine enc_list

   recursive subroutine enc_element(flags, schema, et, lst, i, env, indent, mode, depth, out, err)
      type(enc_flags_t), intent(inout) :: flags
      type(capnp_dyn_schema_t), intent(in) :: schema
      type(capnp_ptr_t), intent(in) :: et, lst
      integer(int64), intent(in) :: i
      type(capnp_brand_env_t), intent(in) :: env
      integer, intent(in) :: indent, mode, depth
      character(len=:), allocatable, intent(out) :: out
      integer, intent(out) :: err
      type(capnp_ptr_t) :: q, inner, el
      type(capnp_brand_env_t) :: cenv
      character(len=:), allocatable :: s, esc
      integer(int8), allocatable :: raw(:)
      integer :: tw, idx, ord
      integer(int64) :: bits
      integer(int8) :: i8
      integer(int16) :: i16
      integer(int32) :: i32
      real(real32) :: f32
      real(real64) :: f64
      logical :: direct, bit
      err = CAPNP_OK
      direct = associated(flags%sink) .and. indent == 0
      if (.not. direct) out = ''
      tw = type_which(et)
      select case (tw)
      case (TYPE_VOID)
         call emit_lit(flags, direct, 'void', out, err)
      case (TYPE_BOOL)
         bit = capnp_list_get_bool(lst, i, err)
         if (err /= CAPNP_OK) return
         if (bit) then
            call emit_lit(flags, direct, 'true', out, err)
         else
            call emit_lit(flags, direct, 'false', out, err)
         end if
      case (TYPE_INT8)
         i8 = capnp_list_get_i8(lst, i, err)
         if (err /= CAPNP_OK) return
         call emit_i64(flags, direct, int(i8, int64), out, err)
      case (TYPE_INT16)
         i16 = capnp_list_get_i16(lst, i, err)
         if (err /= CAPNP_OK) return
         call emit_i64(flags, direct, int(i16, int64), out, err)
      case (TYPE_INT32)
         i32 = capnp_list_get_i32(lst, i, err)
         if (err /= CAPNP_OK) return
         call emit_i64(flags, direct, int(i32, int64), out, err)
      case (TYPE_INT64)
         bits = capnp_list_get_i64(lst, i, err)
         if (err /= CAPNP_OK) return
         call emit_i64(flags, direct, bits, out, err)
      case (TYPE_UINT8)
         i8 = capnp_list_get_i8(lst, i, err)
         if (err /= CAPNP_OK) return
         call emit_u64(flags, direct, int(capnp_u_of_i8(i8), int64), out, err)
      case (TYPE_UINT16)
         i16 = capnp_list_get_i16(lst, i, err)
         if (err /= CAPNP_OK) return
         call emit_u64(flags, direct, int(capnp_u_of_i16(i16), int64), out, err)
      case (TYPE_UINT32)
         i32 = capnp_list_get_i32(lst, i, err)
         if (err /= CAPNP_OK) return
         call emit_u64(flags, direct, capnp_u_of_i32(i32), out, err)
      case (TYPE_UINT64)
         bits = capnp_list_get_i64(lst, i, err)
         if (err /= CAPNP_OK) return
         call emit_u64(flags, direct, bits, out, err)
      case (TYPE_FLOAT32)
         f32 = capnp_list_get_f32(lst, i, err)
         if (err /= CAPNP_OK) return
         call emit_f32(flags, direct, f32, out, err)
      case (TYPE_FLOAT64)
         f64 = capnp_list_get_f64(lst, i, err)
         if (err /= CAPNP_OK) return
         call emit_f64(flags, direct, f64, out, err)
      case (TYPE_ENUM)
         ord = capnp_u_of_i16(capnp_list_get_i16(lst, i, err))
         if (err /= CAPNP_OK) return
         call enum_text(schema, type_type_id(et), ord, out, err)
         if (err == CAPNP_OK .and. direct) call buf_add(flags%sink, out, err)
      case (TYPE_TEXT)
         call capnp_list_get_text(lst, int(i), s, err)
         if (err /= CAPNP_OK) return
         if (direct) then
            call sink_quote_text(flags%sink, s, err)
         else
            call capnp_cescape_text(s, esc, err)
            if (err /= CAPNP_OK) return
            out = '"'//esc//'"'
         end if
      case (TYPE_DATA)
         call capnp_get_data(lst, int(i), raw, err)
         if (err /= CAPNP_OK) return
         if (direct) then
            call sink_quote_data(flags%sink, raw, err)
         else
            call capnp_cescape_data(raw, esc, err)
            if (err /= CAPNP_OK) return
            out = '"'//esc//'"'
         end if
      case (TYPE_LIST)
         q = capnp_list_getp(lst, int(i), err)
         if (err /= CAPNP_OK) return
         inner = type_list_element(et, err)
         if (err /= CAPNP_OK) return
         call enc_list(flags, schema, inner, q, env, indent, mode, depth, out, err)
      case (TYPE_STRUCT)
         el = capnp_list_get_struct(lst, int(i), err)
         if (err /= CAPNP_OK) return
         idx = capnp_codec_find_id(schema, type_type_id(et))
         if (idx == 0) then
            err = CAPNP_ERR_ARG
            return
         end if
         call capnp_brand_enter(env, et, cenv, err)
         if (err /= CAPNP_OK) return
         call enc_struct(flags, schema, idx, el, cenv, indent, mode, depth, 0, out, err)
      case (TYPE_ANY_POINTER)
         call emit_lit(flags, direct, '<opaque pointer>', out, err)
      case (TYPE_INTERFACE)
         call emit_lit(flags, direct, '<external capability>', out, err)
         flags%cap = .true.
      case default
         err = CAPNP_ERR_KIND
      end select
   end subroutine enc_element

   !> Zero one inline group so a later assignment replaces it. A union
   !> clears discriminant 0 and the non-union fields. Other arms stay.
   !> all_arms is the junk path: every arm goes, including the text pointer.
   !> Frames live on the heap. A repeated group returns CAPNP_ERR_DEPTH.
   subroutine clear_inline_group(schema, idx, p, env, err, all_arms)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      type(capnp_ptr_t), intent(in) :: p
      type(capnp_brand_env_t), intent(in) :: env
      integer, intent(out) :: err
      logical, intent(in), optional :: all_arms
      type :: cframe
         integer :: idx
         integer :: i
         integer :: nf
         integer :: phase
         type(capnp_ptr_t) :: fl
      end type cframe
      type(cframe), allocatable :: stk(:), tmp(:)
      type(capnp_ptr_t) :: f, t
      logical, allocatable :: seen(:)
      integer :: sp, cap, stat, tw, gidx, fd, ncap
      integer(int64) :: off
      logical :: union_group, every, down
      err = CAPNP_OK
      every = .false.
      if (present(all_arms)) every = all_arms
      if (.not. allocated(schema%nodes)) then
         err = CAPNP_ERR_ARG
         return
      end if
      allocate (seen(size(schema%nodes)), stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      seen = .false.
      allocate (stk(8), stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      cap = 8
      sp = 1
      stk(1)%idx = idx
      stk(1)%phase = 0
      stk(1)%i = 0
      stk(1)%nf = 0
      walk: do
         down = .false.
         if (stk(sp)%phase == 0) then
            if (stk(sp)%idx < 1 .or. stk(sp)%idx > size(seen)) then
               err = CAPNP_ERR_ARG
               exit walk
            end if
            if (seen(stk(sp)%idx)) then
               err = CAPNP_ERR_DEPTH
               exit walk
            end if
            seen(stk(sp)%idx) = .true.
            stk(sp)%fl = node_struct_fields(schema%nodes(stk(sp)%idx), err)
            if (err /= CAPNP_OK) exit walk
            stk(sp)%nf = int(capnp_list_len(stk(sp)%fl))
            stk(sp)%i = 0
            stk(sp)%phase = 1
            union_group = node_struct_discriminant_count(schema%nodes(stk(sp)%idx)) > 0
            if (union_group .and. every) then
               call capnp_set_which(p, int(node_struct_discriminant_offset( &
                  schema%nodes(stk(sp)%idx))), 0, err)
               if (err /= CAPNP_OK) exit walk
            end if
         end if
         do while (stk(sp)%i < stk(sp)%nf)
            f = capnp_list_get_struct(stk(sp)%fl, stk(sp)%i, err)
            stk(sp)%i = stk(sp)%i + 1
            if (err /= CAPNP_OK) exit walk
            fd = field_discriminant(f)
            union_group = node_struct_discriminant_count(schema%nodes(stk(sp)%idx)) > 0
            if (union_group .and. .not. every .and. fd /= NO_DISCRIMINANT .and. fd /= 0) cycle
            if (union_group .and. fd == 0) then
               call capnp_set_which(p, int(node_struct_discriminant_offset( &
                  schema%nodes(stk(sp)%idx))), 0, err)
               if (err /= CAPNP_OK) exit walk
            end if
            if (field_which(f) == FIELD_GROUP) then
               gidx = capnp_codec_find_id(schema, field_group_type_id(f))
               if (gidx == 0) then
                  err = CAPNP_ERR_ARG
                  exit walk
               end if
               if (sp >= cap) then
                  ncap = cap*2
                  allocate (tmp(ncap), stat=stat)
                  if (stat /= 0) then
                     err = CAPNP_ERR_ALLOC
                     exit walk
                  end if
                  tmp(1:cap) = stk(1:cap)
                  call move_alloc(tmp, stk)
                  cap = ncap
               end if
               stk(sp + 1)%idx = gidx
               stk(sp + 1)%phase = 0
               stk(sp + 1)%i = 0
               stk(sp + 1)%nf = 0
               sp = sp + 1
               down = .true.
               exit
            end if
            if (field_which(f) /= FIELD_SLOT) cycle
            t = field_slot_type(f, err)
            if (err /= CAPNP_OK) exit walk
            t = capnp_brand_resolve(env, t)
            tw = type_which(t)
            off = field_slot_offset(f)
            select case (tw)
            case (TYPE_VOID)
            case (TYPE_BOOL)
               call capnp_set_bool(p, off, .false., err)
            case (TYPE_INT8)
               call capnp_set_i8(p, off, 0_int8, err)
            case (TYPE_INT16)
               call capnp_set_i16(p, off*2_int64, 0_int16, err)
            case (TYPE_INT32)
               call capnp_set_i32(p, off*4_int64, 0_int32, err)
            case (TYPE_INT64)
               call capnp_set_i64(p, off*8_int64, 0_int64, err)
            case (TYPE_UINT8)
               call capnp_set_u8(p, off, 0_int16, err)
            case (TYPE_UINT16)
               call capnp_set_u16(p, off*2_int64, 0_int32, err)
            case (TYPE_UINT32)
               call capnp_set_u32(p, off*4_int64, 0_int64, err)
            case (TYPE_UINT64)
               call capnp_set_u64(p, off*8_int64, 0_int64, err)
            case (TYPE_FLOAT32)
               call capnp_set_f32(p, off*4_int64, 0.0_real32, err)
            case (TYPE_FLOAT64)
               call capnp_set_f64(p, off*8_int64, 0.0_real64, err)
            case (TYPE_ENUM)
               call capnp_set_u16(p, off*2_int64, 0_int32, err)
            case (TYPE_TEXT, TYPE_DATA, TYPE_LIST, TYPE_STRUCT, TYPE_INTERFACE, &
                  TYPE_ANY_POINTER)
               call capnp_setp(p, int(off), capnp_ptr_t(), err)
            case default
               err = CAPNP_ERR_KIND
            end select
            if (err /= CAPNP_OK) exit walk
         end do
         if (err /= CAPNP_OK) exit walk
         if (down) cycle walk
         seen(stk(sp)%idx) = .false.
         sp = sp - 1
         if (sp < 1) exit walk
      end do walk
   end subroutine clear_inline_group

   !> Parse a field. A stored scalar union value sets the discriminant
   !> and leaves the previous arm's bits. A group arm does the same
   !> unless junk follows the group or the shorthand is not 1 value.
   !> An unstored scalar leaves the discriminant where it was.
   recursive subroutine parse_assigned(schema, idx, f, p, env, sc, depth, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx, depth
      type(capnp_ptr_t), intent(in) :: f, p
      type(capnp_brand_env_t), intent(in) :: env
      type(scan_t), intent(inout) :: sc
      integer, intent(out) :: err
      integer :: fd, perr
      logical :: saved, mine, group_arm, arm_kept
      err = CAPNP_OK
      saved = sc%wrote
      sc%wrote = .false.
      arm_kept = .false.
      fd = field_discriminant(f)
      group_arm = fd /= NO_DISCRIMINANT .and. field_which(f) == FIELD_GROUP
      ! setInUnion writes the discriminant and leaves the previous arm.
      ! Junk after the group does not select that arm. A shorthand that is
      ! not 1 value does not select it either.
      if (group_arm) then
         if (paren_not_stored(sc, err)) then
            sc%wrote = saved
            sc%hit = .false.
            return
         end if
         ! `+1`, `.5`, `08`, and a bare `-` are not expressions.
         ! `0x"ab"` and `-inf` are one value, so that arm is selected.
         call skip_ws(sc)
         if ((peek(sc) == '(' .or. blob_at(sc) .or. &
              .not. shorthand_rejected(sc)) .and. &
             .not. group_arm_skipped(sc)) then
            call capnp_set_which(p, &
               int(node_struct_discriminant_offset(schema%nodes(idx))), fd, err)
            if (err /= CAPNP_OK) then
               sc%wrote = saved
               sc%hit = .false.
               return
            end if
            arm_kept = .true.
         end if
      end if
      call parse_field_value(schema, f, p, env, sc, depth, err)
      ! `(,,1)` clears the group bits and would drop the arm. 1.4.0 keeps it.
      perr = err
      if (arm_kept) then
         call capnp_set_which(p, &
            int(node_struct_discriminant_offset(schema%nodes(idx))), fd, err)
         if (err == CAPNP_OK) err = perr
      end if
      mine = sc%wrote
      perr = err
      sc%wrote = saved
      sc%hit = mine
      if (group_arm .or. fd == NO_DISCRIMINANT .or. .not. mine) return
      if (node_struct_discriminant_count(schema%nodes(idx)) <= 0) return
      call capnp_set_which(p, int(node_struct_discriminant_offset(schema%nodes(idx))), fd, err)
      if (err == CAPNP_OK) err = perr
   end subroutine parse_assigned

   !> Assign the struct or group's first field from one un-named value.
   recursive subroutine parse_first_field(schema, idx, p, env, sc, depth, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx, depth
      type(capnp_ptr_t), intent(in) :: p
      type(capnp_brand_env_t), intent(in) :: env
      type(scan_t), intent(inout) :: sc
      integer, intent(out) :: err
      type(capnp_ptr_t) :: fl, f, slot
      character(len=:), allocatable :: tok
      integer :: tw, mark
      err = CAPNP_OK
      fl = node_struct_fields(schema%nodes(idx), err)
      if (err /= CAPNP_OK) return
      if (capnp_list_len(fl) < 1) then
         err = CAPNP_ERR_ARG
         return
      end if
      f = capnp_list_get_struct(fl, 0, err)
      if (err /= CAPNP_OK) return
      ! One level only. The value must match the first field, and only a
      ! scalar or text field accepts a bare value. A struct, list, data,
      ! or enum needs its own literal. A bare name is an external constant.
      if (field_which(f) == FIELD_GROUP) then
         err = CAPNP_ERR_ARG
         return
      end if
      slot = field_slot_type(f, err)
      if (err /= CAPNP_OK) return
      slot = capnp_brand_resolve(env, slot)
      tw = type_which(slot)
      select case (tw)
      case (TYPE_VOID, TYPE_BOOL, TYPE_INT8, TYPE_INT16, TYPE_INT32, TYPE_INT64, &
            TYPE_UINT8, TYPE_UINT16, TYPE_UINT32, TYPE_UINT64, TYPE_FLOAT32, &
            TYPE_FLOAT64, TYPE_TEXT)
      case (TYPE_ENUM)
         ! A bare name is an external constant. Nothing is printed.
         ! true, false, void, nan, and inf are literals, so the message stays.
         if (ident_start(sc)) then
            mark = sc%i
            call read_ident(sc, tok, err)
            if (err == CAPNP_OK) then
               if (.not. literal_name(tok)) sc%hard = .true.
            end if
            sc%i = mark
            err = CAPNP_ERR_ARG
         else
            err = CAPNP_ERR_ARG
         end if
         return
      case default
         err = CAPNP_ERR_ARG
         return
      end select
      call parse_assigned(schema, idx, f, p, env, sc, depth, err)
   end subroutine parse_first_field

   recursive subroutine parse_struct(schema, idx, p, env, sc, depth, err, allow_short)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx, depth
      type(capnp_ptr_t), intent(in) :: p
      type(capnp_brand_env_t), intent(in) :: env
      type(scan_t), intent(inout) :: sc
      integer, intent(out) :: err
      logical, intent(in) :: allow_short
      type(capnp_ptr_t) :: f
      character(len=:), allocatable :: name
      integer :: parens, mark, slots, parsed, vmark, kept, at
      logical :: saw_named, held, dirty, slot_ok, shaped_saved, was_hard
      err = CAPNP_OK
      held = .false.
      dirty = .false.
      slots = 0
      parsed = 0
      shaped_saved = sc%shaped
      sc%shaped = .false.
      sc%struct_ok = .false.
      if (depth > depth_cap(p)) then
         err = CAPNP_ERR_DEPTH
         return
      end if
      call expect_ch(sc, '(', err)
      if (err /= CAPNP_OK) return
      parens = 0
      saw_named = .false.
      call skip_ws(sc)
      do while (peek(sc) == '(')
         ! `((n = 4))` and `((u8 = 1),)` wrap the body.
         ! `((u8 = 1), i8 = 2)` is one tuple slot, then a named field.
         if (.not. paren_wraps_rest(sc) .and. .not. paren_trailing_body(sc)) exit
         sc%i = sc%i + 1
         parens = parens + 1
         call skip_ws(sc)
      end do
      do
         call skip_ws(sc)
         if (peek(sc) == '[') then
            ! `[1]` is not a struct. The root reads the next field too.
            ! `([1], b = 2)` keeps b. `([1])` alone stays a parse error.
            call skip_to_delim(sc)
            if (sc%hard) then
               err = CAPNP_ERR_ARG
               sc%struct_ok = .false.
               return
            end if
            if (peek(sc) == ')') then
               sc%i = sc%i + 1
               ! `(([1]))` is the list `[1]`. Close the wrapper, then the next field.
               ! `(v = 1, [2])` keeps v. The bracket is not the next list.
               if (parens > 0) call close_parens(sc, parens, err)
               if (err /= CAPNP_OK) then
                  sc%struct_ok = .false.
                  return
               end if
               call drop_lists_through(sc)
               err = CAPNP_ERR_ARG
               sc%struct_ok = saw_named
               return
            end if
            if (peek(sc) == ',') then
               ! The bracket is 1 missed slot. A later field is still stored,
               ! and the message stays an error.
               slots = slots + 1
               slot_ok = .false.
               dirty = .true.
               held = .true.
               err = CAPNP_OK
               sc%i = sc%i + 1
               cycle
            end if
            err = CAPNP_ERR_ARG
            sc%struct_ok = .false.
            return
         end if
         if (peek(sc) == '(') then
            was_hard = sc%hard
            call take_paren_group(sc)
            if (sc%hard .and. .not. was_hard) then
               err = CAPNP_ERR_ARG
               sc%struct_ok = .false.
               return
            end if
            ! `(([1]), scores = [2])` keeps scores. The inner list is not that field.
            call drop_lists_through(sc)
            slots = slots + 1
            slot_ok = .false.
            held = .true.
            dirty = .true.
            sc%shaped = .true.
            err = CAPNP_OK
            call skip_ws(sc)
            if (peek(sc) /= ',' .and. peek(sc) /= ')') then
               ! `( (1) junk, b = 2 )` keeps b.
               call skip_to_delim(sc)
               if (sc%hard) then
                  err = CAPNP_ERR_ARG
                  sc%struct_ok = .false.
                  return
               end if
            end if
            if (peek(sc) == ',') then
               sc%i = sc%i + 1
               cycle
            else if (peek(sc) == ')') then
               sc%i = sc%i + 1
               exit
            else
               err = CAPNP_ERR_ARG
               sc%struct_ok = .false.
               return
            end if
         end if
         if (peek(sc) == ')') then
            sc%i = sc%i + 1
            exit
         end if
         if (peek(sc) == achar(0)) then
            err = CAPNP_ERR_ARG
            sc%struct_ok = .false.
            return
         end if
         mark = sc%i
         call read_ident(sc, name, err)
         if (err == CAPNP_OK) then
            call skip_ws(sc)
            if (peek(sc) /= '=') then
               err = CAPNP_ERR_ARG
            else
               sc%i = sc%i + 1
            end if
         end if
         if (err /= CAPNP_OK) then
            call skip_ws(sc)
            ! An empty slot has no name. capnp 1.4.0 reads the next field.
            if (name == '' .and. (peek(sc) == ',' .or. peek(sc) == ')')) then
               slots = slots + 1
               slot_ok = .false.
               held = .true.
               err = CAPNP_OK
            else if (lex_hard(sc)) then
               ! An apostrophe, an open quote, `{`, `}`, `;`, `\`, or a broken
               ! `0x` writes 0 bytes. A finished `"..."` still reads the next field.
               sc%hard = .true.
               err = CAPNP_ERR_ARG
               sc%struct_ok = .false.
               return
            else if ((.not. allow_short .or. saw_named) .and. peek(sc) == ')') then
               ! `(v = 1,, true)` keeps v. The bare word is not a field.
               ! `((foo))` is not a struct. 1.4.0 prints the empty message.
               if (saw_named .and. name /= '') then
                  slots = slots + 1
                  slot_ok = .false.
                  held = .true.
                  dirty = .true.
                  err = CAPNP_OK
                  sc%i = sc%i + 1
                  exit
               end if
               ! The wrapper closers are not trailing tokens.
               err = CAPNP_ERR_ARG
               sc%struct_ok = .false.
               sc%i = sc%i + 1
               if (parens > 0) then
                  call close_parens(sc, parens, err)
                  err = CAPNP_ERR_ARG
               end if
               call skip_ws(sc)
               if (depth == 0 .and. sc%i <= sc%n .and. parens == 0) sc%hard = .true.
               return
            else if (allow_short .and. .not. saw_named) then
               sc%i = mark
               ! `(,1)` already has an empty slot. The later number is not stored.
               if (slots > 0 .or. .not. value_slot(sc)) then
                  call skip_bad_slot(sc)
                  if (sc%hard) then
                     err = CAPNP_ERR_ARG
                     sc%struct_ok = .false.
                     return
                  end if
                  slots = slots + 1
                  slot_ok = .false.
                  dirty = .true.
                  held = .true.
                  err = CAPNP_OK
               else
               ! One positional value. Junk or a later name does not keep it.
               sc%i = mark
               err = CAPNP_OK
               sc%hit = .false.
               call parse_first_field(schema, idx, p, env, sc, depth + 1, err)
               if (sc%hard) then
                  ! `(foo, 1)` is a tuple. The name is not one external constant.
                  ! `1 .foo, tag = 3` keeps tag. `(1 .foo)` still writes 0 bytes.
                  call skip_ws(sc)
                  if (sc%defer .and. peek(sc) == ',') then
                     sc%hard = .false.
                     sc%defer = .false.
                     err = CAPNP_ERR_ARG
                  else if (sc%defer) then
                     at = sc%i
                     sc%hard = .false.
                     call skip_to_delim(sc)
                     if (.not. sc%hard .and. peek(sc) == ',') then
                        sc%i = sc%i + 1
                        call skip_ws(sc)
                        if (name_assign(sc)) then
                           sc%hard = .false.
                           sc%defer = .false.
                           err = CAPNP_ERR_ARG
                           sc%i = at
                           call skip_to_delim(sc)
                        else
                           sc%hard = .true.
                           sc%i = at
                           sc%struct_ok = .false.
                           return
                        end if
                     else
                        sc%hard = .true.
                        sc%i = at
                        sc%struct_ok = .false.
                        return
                     end if
                  else
                     sc%struct_ok = .false.
                     return
                  end if
               end if
               if (err /= CAPNP_OK) then
                  call skip_to_delim(sc)
                  if (sc%hard) then
                     sc%struct_ok = .false.
                     return
                  end if
               end if
               call skip_ws(sc)
               if (peek(sc) == ',') then
                  sc%i = sc%i + 1
                  call skip_ws(sc)
                  if (peek(sc) == ')') then
                     sc%i = sc%i + 1
                     ! `(-1,)` stores 0 and still attaches. A bare miss does not.
                     if (err /= CAPNP_OK) then
                        if (sc%hit) then
                           sc%struct_ok = .true.
                           exit
                        end if
                        if (parens > 0) then
                           kept = err
                           call close_parens(sc, parens, err)
                           err = kept
                        end if
                        sc%struct_ok = .false.
                        return
                     end if
                     exit
                  end if
                  ! `(1,, tag = 3)` keeps tag. The hole is not the next value.
                  if (peek(sc) == ',') then
                     if (sc%hit) then
                        call clear_inline_group(schema, idx, p, env, err, &
                           all_arms=.true.)
                        if (err /= CAPNP_OK) return
                     end if
                     slots = slots + 1
                     held = .true.
                     dirty = .true.
                     err = CAPNP_OK
                     cycle
                  end if
                  ! `(1, 2)` is not two fields. The struct stays empty.
                  if (.not. name_assign(sc)) then
                     if (sc%hit) then
                        call clear_inline_group(schema, idx, p, env, err, &
                           all_arms=.true.)
                        if (err /= CAPNP_OK) return
                     end if
                     ! `(1,, 2)` is one missed group. The inner comma stays here.
                     do
                        call skip_to_delim(sc)
                        if (sc%hard) then
                           sc%struct_ok = .false.
                           return
                        end if
                        if (peek(sc) /= ',') exit
                        sc%i = sc%i + 1
                     end do
                     call skip_ws(sc)
                     if (peek(sc) == ')') sc%i = sc%i + 1
                     sc%shaped = .true.
                     held = .true.
                     dirty = .true.
                     if (slots < 1) slots = 1
                     err = CAPNP_OK
                     exit
                  end if
                  ! A named field follows. The positional value is not kept.
                  if (sc%hit) then
                     call clear_inline_group(schema, idx, p, env, err, &
                        all_arms=.true.)
                     if (err /= CAPNP_OK) return
                  end if
                  held = .true.
                  dirty = .true.
                  err = CAPNP_OK
                  cycle
               end if
               ! A stored unsigned value still attaches, including `(-1)`.
               if (err /= CAPNP_OK .and. peek(sc) == ')' .and. sc%hit) then
                  sc%i = sc%i + 1
                  sc%struct_ok = .true.
                  exit
               end if
               if (peek(sc) /= ')' .or. err /= CAPNP_OK) then
                  err = CAPNP_ERR_ARG
                  sc%struct_ok = .false.
                  if (peek(sc) == ')') sc%i = sc%i + 1
                  ! `((1))` still has the outer group closer. The next field stays.
                  if (parens > 0) then
                     call close_parens(sc, parens, err)
                     err = CAPNP_ERR_ARG
                  end if
                  return
               end if
               sc%i = sc%i + 1
               exit
               end if
            else
               ! `$4` and `@4` are not names. `(1 junk, b = 2)` keeps b.
               ! The comma stays, so `(1,, b = 2)` still reads b.
               if (value_slot(sc)) then
                  ! `0X10` is not a token. capnp 1.4.0 prints nothing.
                  if (broken_prefix(sc)) then
                     sc%hard = .true.
                     err = CAPNP_ERR_ARG
                     sc%struct_ok = .false.
                     return
                  end if
                  call skip_to_delim(sc)
                  if (sc%hard) then
                     err = CAPNP_ERR_ARG
                     sc%struct_ok = .false.
                     return
                  end if
                  slots = slots + 1
                  slot_ok = .false.
                  dirty = .true.
                  held = .true.
                  err = CAPNP_OK
               else
                  call skip_bad_slot(sc)
                  if (sc%hard) then
                     err = CAPNP_ERR_ARG
                     sc%struct_ok = .false.
                     return
                  end if
                  slots = slots + 1
                  slot_ok = .false.
                  dirty = .true.
                  held = .true.
                  err = CAPNP_OK
               end if
            end if
         else
         saw_named = .true.
         slots = slots + 1
         slot_ok = .true.
         ! `=-1` is one operator. The field stays unset and the next field is read.
         if (is_op_char(peek(sc))) then
            slot_ok = .false.
            dirty = .true.
            held = .true.
            call skip_to_delim(sc)
            if (sc%hard) then
               sc%struct_ok = .false.
               return
            end if
         else
               call capnp_codec_find_field(schema, idx, name, f, err)
            if (err /= CAPNP_OK) then
               ! An unknown name is not evaluated, so `foo` here is not fatal.
               ! `. foo` and import still adopt this struct.
               at = sc%i
               call skip_field_value(sc, slot_ok)
               if (.not. slot_ok) then
                  dirty = .true.
                  if (unknown_adopts(sc%s, at)) sc%shaped = .true.
               end if
               held = .true.
               err = CAPNP_OK
               if (sc%hard) then
                  sc%struct_ok = .false.
                  return
               end if
            else
               vmark = sc%i
               call parse_assigned(schema, idx, f, p, env, sc, depth + 1, err)
               if (err /= CAPNP_OK) then
                  ! A recovered value still leaves the comma or the close paren.
                  ! Trailing junk leaves that field unset. A member suffix throws.
                  ! `-(1).junk` is a parse error, so the next field stays.
                  if (sc%hard .or. err /= CAPNP_ERR_ARG) then
                     sc%struct_ok = .false.
                     return
                  end if
                  call skip_ws(sc)
                  if (.not. sign_group_at(sc, vmark) .and. &
                      .not. minus_name_at(sc, vmark) .and. &
                      .not. dash_dot_at(sc, vmark) .and. &
                      .not. sigil_value_at(sc, vmark)) then
                     if ((peek(sc) == '.' .or. peek(sc) == '(') .and. closed_suffix(sc)) then
                        sc%hard = .true.
                        sc%defer = .true.
                        sc%struct_ok = .false.
                        return
                     end if
                  end if
                  if (peek(sc) /= ',' .and. peek(sc) /= ')') then
                     call skip_to_delim(sc)
                     if (sc%hard) then
                        sc%struct_ok = .false.
                        return
                     end if
                     slot_ok = .false.
                     dirty = .true.
                     call skip_ws(sc)
                     if (peek(sc) /= ',' .and. peek(sc) /= ')') then
                        sc%struct_ok = .false.
                        return
                     end if
                  end if
                  ! An unstored value is not a parsed item. 1 such item
                  ! leaves the struct unattached.
                  ! `(inner = (.5(x)))` still adopts the outer struct.
                  ! `(v = (1+) junk)` does not. Junk after the group stays out.
                  if (.not. sc%hit) then
                     slot_ok = .false.
                     if (.not. dirty .and. .not. sc%hard .and. &
                         value_opens_paren(sc, vmark, at)) then
                        kept = sc%i
                        was_hard = sc%hard
                        sc%i = at
                        if (parse_expr(sc, mark, 0)) then
                           call skip_ws(sc)
                           if (peek(sc) == ',' .or. peek(sc) == ')' .or. &
                               peek(sc) == ']' .or. peek(sc) == achar(0)) &
                              sc%shaped = .true.
                        else if (allow_short) then
                           ! `(inner = (,))` keeps this struct. `(,) junk` does not.
                           sc%i = at
                           if (single_empty_slot(sc)) then
                              call take_paren_group(sc)
                              if (.not. sc%hard) then
                                 call skip_ws(sc)
                                 if (peek(sc) == ',' .or. peek(sc) == ')' .or. &
                                     peek(sc) == ']' .or. peek(sc) == achar(0)) &
                                    sc%shaped = .true.
                              end if
                           end if
                        end if
                        sc%hard = was_hard
                        sc%i = kept
                     end if
                     dirty = .true.
                  end if
                  held = .true.
                  err = CAPNP_OK
               end if
            end if
         end if
         end if
         if (slot_ok) parsed = parsed + 1
         call skip_ws(sc)
         if (peek(sc) == ',') then
            sc%i = sc%i + 1
            cycle
         else if (peek(sc) == ')') then
            sc%i = sc%i + 1
            exit
         else
            err = CAPNP_ERR_ARG
            sc%struct_ok = .false.
            return
         end if
      end do
      if (parens > 0) then
         ! `((-1))` stored 0. Closing the outer group keeps that error.
         kept = err
         call close_parens(sc, parens, err)
         if (kept /= CAPNP_OK) err = kept
      end if
      ! 1 unshaped miss stays unattached. A finished literal of the wrong
      ! type still leaves the struct in place. A name that starts with a
      ! minus sign does not. A shorthand miss does not.
      ! `(-1)` stores 0 in an unsigned field and still attaches the struct.
      if (err == CAPNP_ERR_ARG .and. sc%hit) sc%struct_ok = .true.
      if (err == CAPNP_OK) sc%struct_ok = .not. (slots == 1 .and. parsed == 0 &
         .and. .not. sc%shaped)
      sc%shaped = shaped_saved
      if (err == CAPNP_OK .and. (held .or. dirty)) err = CAPNP_ERR_ARG
   end subroutine parse_struct

   recursive subroutine parse_field_value(schema, f, p, env, sc, depth, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      type(capnp_ptr_t), intent(in) :: f, p
      type(capnp_brand_env_t), intent(in) :: env
      type(scan_t), intent(inout) :: sc
      integer, intent(in) :: depth
      integer, intent(out) :: err
      type(capnp_ptr_t) :: raw_t, t, q, et, dv
      type(capnp_brand_env_t) :: cenv
      integer :: tw, idx, dw, pw, fate, at
      integer(int64) :: off
      logical :: soft, closed, grouped, dotf, kept_group
      character(len=1) :: ch
      err = CAPNP_OK
      if (field_which(f) == FIELD_GROUP) then
         idx = capnp_codec_find_id(schema, field_group_type_id(f))
         if (idx == 0) then
            err = CAPNP_ERR_ARG
            return
         end if
         ! init() replaces the previous group, restoring defaults.
         ! `b = 1` is not a value, so the previous group stays.
         call skip_ws(sc)
         ! `+1(x)` is a parse error. `-1(x)` is a call.
         if (peek(sc) == '+') then
            ! Unary plus does not parse, so the previous group stays.
            call skip_to_delim(sc)
            err = CAPNP_ERR_ARG
            return
         end if
         ! `1 .foo` is a member. capnp 1.4.0 throws before it prints.
         if (number_member(sc)) then
            sc%hard = .true.
            err = CAPNP_ERR_ARG
            return
         end if
         fate = 0
         dotf = .false.
         if (peek(sc) == '(') fate = paren_fate(sc)
         if (fate == 4) then
            ! Junk after the group is a parse error. The previous group stays.
            call take_paren_group(sc)
            err = CAPNP_ERR_ARG
            return
         end if
         if (fate /= 0 .and. .not. (fate == 2 .and. &
             node_struct_discriminant_count(schema%nodes(idx)) > 0)) then
            ! A positional tuple stores nothing. A member or a bare name throws.
            ! A parse error still leaves the cleared group in place.
            ! `(g = (,,1))` is fate 2 on a union. Parse that arm below.
            ! `(v = 1,, 2)` still has a named field. Parse that field.
            if (.not. (fate == 2 .and. paren_names_field(sc))) then
               call clear_inline_group(schema, idx, p, env, err)
               if (err /= CAPNP_OK) return
               if (fate == 1) sc%hard = .true.
               call take_paren_group(sc)
               call drop_lists_through(sc)
               err = CAPNP_ERR_ARG
               ! The cleared group is the struct. A pointer to it stays set.
               if (.not. sc%hard) sc%wrote = .true.
               return
            end if
         end if
         ! `[1]` is a list. `(.5, v = 1)` still reads v.
         if (peek(sc) == '(' .and. paren_odd(sc)) then
            at = sc%i
            sc%i = sc%i + 1
            call skip_ws(sc)
            do while (peek(sc) == '(')
               sc%i = sc%i + 1
               call skip_ws(sc)
            end do
            ch = peek(sc)
            sc%i = at
            dotf = ch == '.'
            if (ch == '[') then
               call clear_inline_group(schema, idx, p, env, err)
               if (err /= CAPNP_OK) return
               call take_paren_group(sc)
               ! The bracket inside the group is not the next list field.
               call drop_lists_through(sc)
               err = CAPNP_ERR_ARG
               if (.not. sc%hard) sc%wrote = .true.
               return
            end if
         end if
         if (composite_hard(sc) .and. .not. dotf) then
            sc%hard = .true.
            err = CAPNP_ERR_ARG
            return
         end if
         if (peek(sc) /= '(' .and. shorthand_rejected(sc)) then
            ! `"a".foo` is a member. capnp 1.4.0 throws before it prints.
            if (external_primary(sc)) sc%hard = .true.
            err = CAPNP_ERR_ARG
            return
         end if
         ! Junk after a finished plain group does not adopt it.
         ! The previous value, including its pointer bytes, stays.
         ! A union arm still inits, then clears when the junk is outside.
         if (field_discriminant(f) == NO_DISCRIMINANT .and. peek(sc) == '(' .and. &
             .not. group_kept(sc)) then
            call take_paren_group(sc)
            if (sc%hard) then
               err = CAPNP_ERR_ARG
               return
            end if
            err = CAPNP_ERR_ARG
            return
         end if
         ! `@4`, `.5`, and a bare `-` are not a new group.
         ! `(g = (n = 8), g = @4)` keeps n. `.foo` still writes 0 bytes.
         if (soft_skipped_group(sc)) then
            call skip_to_delim(sc)
            err = CAPNP_ERR_ARG
            return
         end if
         call clear_inline_group(schema, idx, p, env, err)
         if (err /= CAPNP_OK) return
         if (peek(sc) == '(') then
            call parse_struct(schema, idx, p, env, sc, depth, err, .true.)
         else
            call parse_first_field(schema, idx, p, env, sc, depth + 1, err)
         end if
         kept_group = .true.
         if (.not. sc%hard .and. (err == CAPNP_OK .or. err == CAPNP_ERR_ARG)) then
            call skip_ws(sc)
            ch = peek(sc)
            ! `"a".foo` is a member. capnp 1.4.0 throws before it prints.
            if ((ch == '(' .and. closed_suffix(sc)) .or. &
                (ch == '.' .and. member_closed(sc))) then
               sc%hard = .true.
               err = CAPNP_ERR_ARG
               return
            end if
            if (ch /= ',' .and. ch /= ')' .and. ch /= ']' .and. ch /= achar(0)) then
               ! Junk after the group drops it. The struct pointer stays unset.
               call clear_inline_group(schema, idx, p, env, err, all_arms=.true.)
               if (err == CAPNP_OK) err = CAPNP_ERR_ARG
               kept_group = .false.
            end if
         end if
         if (.not. sc%hard .and. kept_group) sc%wrote = .true.
         return
      end if
      raw_t = field_slot_type(f, err)
      if (err /= CAPNP_OK) return
      t = capnp_brand_resolve(env, raw_t)
      tw = type_which(t)
      off = field_slot_offset(f)
      select case (tw)
      case (TYPE_LIST)
         et = type_list_element(t, err)
         if (err /= CAPNP_OK) return
         call parse_list(schema, et, p, int(off), env, sc, depth, err)
         if (.not. sc%hard .and. (err == CAPNP_OK .or. err == CAPNP_ERR_ARG)) then
            soft = err /= CAPNP_OK
            ! A member after the value is still fatal when the list was not kept.
            ! Only a published list is cleared.
            call drop_trailing(sc, p, int(off), err, clear=sc%wrote)
            if (err == CAPNP_OK .and. soft) err = CAPNP_ERR_ARG
         end if
      case (TYPE_STRUCT)
         idx = capnp_codec_find_id(schema, type_type_id(t))
         if (idx == 0) then
            err = CAPNP_ERR_ARG
            return
         end if
         call capnp_brand_enter(env, t, cenv, err)
         if (err /= CAPNP_OK) return
         dw = node_struct_data_words(schema%nodes(idx))
         pw = node_struct_pointer_count(schema%nodes(idx))
         q = capnp_codec_new_struct(p, dw, pw, err)
         if (err /= CAPNP_OK) return
         call skip_ws(sc)
         soft = .false.
         closed = .false.
         grouped = .false.
         fate = 0
         dotf = .false.
         if (peek(sc) == '+') then
            ! Unary plus is a parse error. The previous struct stays.
            call skip_to_delim(sc)
            err = CAPNP_ERR_ARG
            return
         end if
         if (peek(sc) == '(') fate = paren_fate(sc)
         if (peek(sc) == '(' .and. fate == 0 .and. paren_odd(sc)) then
            ! `[1]` is a list. `(.5, tag = 3)` still reads the later field.
            ! `(( [1] ))` is the same list, with one extra pair of parentheses.
            at = sc%i
            sc%i = sc%i + 1
            call skip_ws(sc)
            do while (peek(sc) == '(')
               sc%i = sc%i + 1
               call skip_ws(sc)
            end do
            ch = peek(sc)
            sc%i = at
            ! `.5` is a positional miss. A finished call is not.
            dotf = ch == '.'
            if (ch == '[') then
               call take_paren_group(sc)
               ! The bracket inside the group is not the next list field.
               call drop_lists_through(sc)
               err = CAPNP_ERR_ARG
               return
            end if
         end if
         if (fate == 4) then
            ! Junk after the group keeps the previous struct.
            call take_paren_group(sc)
            err = CAPNP_ERR_ARG
            return
         else if (fate == 1) then
            ! One member, call, import, or bare name. capnp 1.4.0 prints nothing.
            sc%hard = .true.
            err = CAPNP_ERR_ARG
            return
         else if (fate == 3) then
            ! The element did not parse. The struct pointer stays unset.
            ! `([1] junk)` is not the next list. scores stays on this struct.
            call take_paren_group(sc)
            call drop_lists_through(sc)
            err = CAPNP_ERR_ARG
            return
         else if (fate == 2 .and. .not. paren_names_field(sc)) then
            ! `([1,, 2])` is a list, not a tuple. The pointer stays unset.
            ! `(1, 2)` is an unnamed tuple, so the pointer is set.
            ! `(,)` is one empty slot, so that pointer stays unset.
            ! `(,,)` still adopts the struct. `(v = 1,, 2)` is parsed below.
            if (paren_odd(sc) .or. single_empty_slot(sc)) then
               call take_paren_group(sc)
               call drop_lists_through(sc)
               err = CAPNP_ERR_ARG
               return
            end if
            call take_paren_group(sc)
            if (sc%hard) then
               err = CAPNP_ERR_ARG
               return
            end if
            ! `(1, [2])` adopts the struct. That bracket is not the next list.
            call drop_lists_through(sc)
            grouped = .true.
            closed = .true.
            err = CAPNP_ERR_ARG
         else
         if (composite_hard(sc) .and. .not. dotf) then
            sc%hard = .true.
            err = CAPNP_ERR_ARG
            return
         end if
         if (peek(sc) == '(') then
            grouped = .true.
            call parse_struct(schema, idx, q, cenv, sc, depth, err, .true.)
            closed = sc%struct_ok
         else
            sc%hit = .false.
            call parse_first_field(schema, idx, q, cenv, sc, depth + 1, err)
            if (.not. sc%hard) then
               call skip_ws(sc)
               ch = peek(sc)
               closed = ch == ',' .or. ch == ')' .or. ch == ']'
            end if
         end if
         end if
         ! A recovered integer still attaches the struct. A shorthand value
         ! of the wrong type does not. 1 failed item leaves the pointer unset.
         ! Junk after a finished struct does not adopt it, so the previous
         ! pointer stays. A member suffix writes 0 bytes.
         if (err /= CAPNP_OK) then
            if (sc%hard .or. err /= CAPNP_ERR_ARG .or. .not. closed) return
            if (.not. grouped .and. .not. sc%hit) return
            soft = .true.
         end if
         call skip_ws(sc)
         if (peek(sc) == '.' .and. member_closed(sc)) then
            sc%hard = .true.
            err = CAPNP_ERR_ARG
            return
         end if
         if (.not. value_closed(sc)) then
            call unfinished_value(sc, err)
            return
         end if
         call capnp_setp(p, int(off), q, err)
         if (err == CAPNP_OK) sc%wrote = .true.
         if (soft .and. err == CAPNP_OK) err = CAPNP_ERR_ARG
      case default
         dv = field_slot_default(f, err)
         if (err /= CAPNP_OK) return
         call store_scalar(schema, t, p, off, sc, .false., 0_int64, dv, err)
      end select
   end subroutine parse_field_value

   recursive subroutine parse_list(schema, raw_et, parent, slot, env, sc, depth, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      type(capnp_ptr_t), intent(in) :: raw_et, parent
      integer, intent(in) :: slot, depth
      type(capnp_brand_env_t), intent(in) :: env
      type(scan_t), intent(inout) :: sc
      integer, intent(out) :: err
      type(capnp_ptr_t) :: lst, et
      integer :: n, i, at, parens
      logical :: held, name_hard
      character(len=1) :: ch
      err = CAPNP_OK
      held = .false.
      name_hard = .false.
      if (depth > depth_cap(parent)) then
         err = CAPNP_ERR_DEPTH
         return
      end if
      parens = 0
      call skip_ws(sc)
      ! `([1])` is a list. `(1)`, `foo`, and `0x` are not.
      if (peek(sc) /= '[') then
         if (peek(sc) == '(' .and. .not. opens_list(sc)) then
            ! `(red (x))` and `(import "...")` write 0 bytes.
            ! `(foo() junk)` and `(0x"ab")` keep the message.
            n = paren_fate(sc)
            if (n == 1) then
               sc%hard = .true.
               err = CAPNP_ERR_ARG
               return
            else if (n /= 0) then
               call take_paren_group(sc)
               err = CAPNP_ERR_ARG
               return
            end if
         end if
         if (import_closed(sc)) then
            sc%hard = .true.
            err = CAPNP_ERR_ARG
            return
         end if
         if (.not. opens_list(sc)) then
            ! `-(1)` is a soft miss. `1 (x)`, `foo`, and `0x` are not.
            if (peek(sc) == '-' .or. peek(sc) == '+') then
               at = sc%i
               sc%i = sc%i + 1
               call skip_ws(sc)
               if (peek(sc) == '(') then
                  call take_paren_group(sc)
                  if (sc%hard) then
                     err = CAPNP_ERR_ARG
                     return
                  end if
                  call skip_ws(sc)
                  if (peek(sc) == '.') then
                     sc%i = sc%i + 1
                     call skip_ws(sc)
                     if (is_ident_start(peek(sc))) then
                        sc%i = sc%i + 1
                        do while (is_ident_cont(peek(sc)))
                           sc%i = sc%i + 1
                        end do
                     end if
                  end if
                  ! Junk after the group still reads the next field.
                  ! A list stored earlier in this slot stays.
                  call skip_ws(sc)
                  if (peek(sc) /= ',' .and. peek(sc) /= ')' .and. &
                      peek(sc) /= ']' .and. peek(sc) /= achar(0)) then
                     call skip_to_delim(sc)
                  end if
                  err = CAPNP_ERR_ARG
                  return
               end if
               sc%i = at
            end if
            call note_list_miss(sc)
            if (.not. sc%hard) call skip_field_value(sc, held)
            err = CAPNP_ERR_ARG
            return
         end if
      end if
      do while (peek(sc) == '(')
         sc%i = sc%i + 1
         parens = parens + 1
         call skip_ws(sc)
      end do
      if (peek(sc) /= '[') then
         err = CAPNP_ERR_ARG
         return
      end if
      call next_list_count(sc, n, err)
      if (err /= CAPNP_OK) return
      et = capnp_brand_resolve(env, raw_et)
      lst = capnp_codec_alloc_list(parent, et, n, schema, err, env=env)
      if (err /= CAPNP_OK) return
      ! The pointer stays put until the list is kept. Junk after `]`
      ! leaves a list stored earlier in this slot.
      sc%i = sc%i + 1
      if (n == 0) then
         call expect_ch(sc, ']', err)
         if (err /= CAPNP_OK) return
         if (parens > 0) call close_parens(sc, parens, err)
         if (err /= CAPNP_OK) then
            call release_failed_list(sc, parens)
            err = CAPNP_ERR_ARG
            return
         end if
         ! An element store must not count as this list being published.
         sc%wrote = .false.
         call publish_list(sc, parent, slot, lst, err)
         return
      end if
      do i = 0, n - 1
         at = sc%i
         call parse_element(schema, et, lst, int(i, int64), env, sc, depth + 1, err)
         if (err /= CAPNP_OK) then
            ! A finished name is fatal only when this list itself is finished.
            if (sc%hard) then
               if (.not. sc%defer) return
               sc%hard = .false.
               sc%defer = .false.
               name_hard = .true.
               err = CAPNP_ERR_ARG
            end if
            if (err /= CAPNP_ERR_ARG) return
            call skip_ws(sc)
            ! `.foo` in a list is external only when the list is finished.
            if (peek(sc) == '.' .and. member_closed(sc) .and. &
                .not. minus_name_at(sc, at)) name_hard = .true.
            if (peek(sc) /= ',' .and. peek(sc) /= ']') then
               call skip_to_delim(sc)
               if (sc%hard) return
               call skip_ws(sc)
               if (peek(sc) /= ',' .and. peek(sc) /= ']') then
                  ! The list did not finish, so the deferred name is fatal.
                  if (name_hard) then
                     sc%hard = .true.
                     sc%defer = .true.
                  end if
                  return
               end if
            end if
            held = .true.
            err = CAPNP_OK
         end if
         call skip_ws(sc)
         if (i < n - 1) then
            if (peek(sc) /= ',') then
               err = CAPNP_ERR_ARG
               return
            end if
            sc%i = sc%i + 1
         else if (peek(sc) == ',') then
            sc%i = sc%i + 1
         end if
      end do
      at = sc%i
      call expect_ch(sc, ']', err)
      if (err /= CAPNP_OK) then
         sc%i = at
         return
      end if
      if (parens > 0) call close_parens(sc, parens, err)
      if (err /= CAPNP_OK) then
         call release_failed_list(sc, parens)
         err = CAPNP_ERR_ARG
         return
      end if
      if (name_hard) then
         call skip_ws(sc)
         ch = peek(sc)
         if (ch == ',' .or. ch == ')' .or. ch == ']' .or. ch == achar(0)) then
            sc%hard = .true.
            sc%defer = .true.
            err = CAPNP_ERR_ARG
            return
         end if
      end if
      ! An element store must not count as this list being published.
      sc%wrote = .false.
      call publish_list(sc, parent, slot, lst, err)
      if (err == CAPNP_OK .and. held) err = CAPNP_ERR_ARG
   end subroutine parse_list

   !> The list inside parentheses did not close.
   !> `([1] junk)` keeps the later field. `([1] (x))` and `([1].foo)` write
   !> 0 bytes. `([],,)` and `([2],, [3])` stay unpublished, and tag stays.
   subroutine release_failed_list(sc, parens)
      type(scan_t), intent(inout) :: sc
      integer, intent(in) :: parens
      integer :: k
      call skip_ws(sc)
      if ((peek(sc) == '(' .and. closed_suffix(sc)) .or. &
          (peek(sc) == '.' .and. member_closed(sc))) then
         sc%hard = .true.
         return
      end if
      if (.not. sc%hard .and. peek(sc) == ',' .and. hole_closes(sc)) then
         do while (peek(sc) == ',')
            sc%i = sc%i + 1
            call skip_ws(sc)
         end do
         do k = 1, parens
            call skip_ws(sc)
            if (peek(sc) == ')') sc%i = sc%i + 1
         end do
      else if (.not. sc%hard .and. parens > 0 .and. peek(sc) == ',') then
         call finish_open_parens(sc, parens)
      else if (.not. sc%hard) then
         call skip_to_delim(sc)
         if (.not. sc%hard) then
            do k = 1, parens
               call skip_ws(sc)
               if (peek(sc) == ')') sc%i = sc%i + 1
            end do
         end if
      end if
   end subroutine release_failed_list

   !> True when a struct element may be a member, not `name =`.
   !> The cursor stays put. A named element is not scanned.
   function elem_external_shape(sc) result(y)
      type(scan_t), intent(inout) :: sc
      logical :: y
      integer :: mark
      character(len=1) :: c
      y = .false.
      mark = sc%i
      if (peek(sc) /= '(') return
      sc%i = sc%i + 1
      call skip_ws(sc)
      c = peek(sc)
      y = c == '(' .or. c == '.' .or. c == '['
      sc%i = mark
   end function elem_external_shape

   recursive subroutine parse_element(schema, et, lst, i, env, sc, depth, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      type(capnp_ptr_t), intent(in) :: et, lst
      integer(int64), intent(in) :: i
      type(capnp_brand_env_t), intent(in) :: env
      type(scan_t), intent(inout) :: sc
      integer, intent(in) :: depth
      integer, intent(out) :: err
      type(capnp_ptr_t) :: inner, el, dummy
      type(capnp_brand_env_t) :: cenv
      character(len=:), allocatable :: ident
      integer :: tw, idx, at, mark
      err = CAPNP_OK
      tw = type_which(et)
      select case (tw)
      case (TYPE_LIST)
         inner = type_list_element(et, err)
         if (err /= CAPNP_OK) return
         at = sc%i
         call parse_list(schema, inner, lst, int(i), env, sc, depth, err)
         ! A blob where a list is expected is a type mismatch. The slot
         ! stays null, which canonical form records as a zero pointer.
         if (.not. sc%hard .and. (err == CAPNP_OK .or. err == CAPNP_ERR_ARG)) then
            call skip_ws(sc)
            if (peek(sc) /= ',' .and. peek(sc) /= ']') then
               ! `( [1] (x) )` is a closed call. capnp 1.4.0 prints nothing.
               ! `-foo(x)` is a signed name, so the call stays soft.
               if (peek(sc) == '(' .and. closed_suffix(sc) .and. &
                   .not. minus_name_at(sc, at)) sc%hard = .true.
               call capnp_setp(lst, int(i), capnp_ptr_t(), err)
               if (.not. sc%hard) err = CAPNP_ERR_ARG
            end if
         end if
      case (TYPE_STRUCT)
         el = capnp_list_get_struct(lst, int(i), err)
         if (err /= CAPNP_OK) return
         idx = capnp_codec_find_id(schema, type_type_id(et))
         if (idx == 0) then
            err = CAPNP_ERR_ARG
            return
         end if
         call capnp_brand_enter(env, et, cenv, err)
         if (err /= CAPNP_OK) return
         call skip_ws(sc)
         ! A finished name in a struct list writes 0 bytes.
         ! true, false, void, nan, and inf stay in the list.
         if (peek(sc) /= '(') then
            if (ident_start(sc)) then
               mark = sc%i
               call read_ident(sc, ident, err)
               if (err == CAPNP_OK) then
                  if (.not. literal_name(ident)) then
                     sc%hard = .true.
                     sc%defer = .true.
                     sc%i = mark
                     err = CAPNP_ERR_ARG
                     return
                  end if
               end if
               sc%i = mark
               err = CAPNP_OK
            end if
         end if
         ! A union group has no scalar shorthand. A finished name in the
         ! list still writes 0 bytes. The same text at the root keeps the
         ! message. true, false, void, nan, and inf stay in the list.
         if (opens_on_group(schema, idx)) then
            if (peek(sc) == '(') then
               if (paren_fate(sc) == 1) then
                  sc%hard = .true.
                  sc%defer = .true.
                  err = CAPNP_ERR_ARG
                  return
               end if
            else if (external_primary(sc) .or. union_list_name(sc)) then
               sc%hard = .true.
               sc%defer = .true.
               err = CAPNP_ERR_ARG
               return
            end if
         end if
         if (peek(sc) == '(') then
            ! `(foo,)` is the name `foo`. A trailing comma is not a second slot.
            ! `name =` is a struct. Do not scan that element to its end.
            ! Junk after the group still keeps the element.
            if (.not. element_is_named(sc) .and. paren_closed_miss(sc)) then
               call take_paren_group(sc)
               sc%hard = .true.
               sc%defer = .true.
               err = CAPNP_ERR_ARG
               return
            end if
            ! `((foo).bar)`, `(.foo)`, and `([1].foo)` are external.
            if (elem_external_shape(sc)) then
               if (paren_closed_miss(sc)) then
                  sc%hard = .true.
                  sc%defer = .true.
                  err = CAPNP_ERR_ARG
                  return
               end if
            end if
            mark = sc%i
            call parse_struct(schema, idx, el, cenv, sc, depth, err, .true.)
            if (sc%hard .and. sc%defer) then
               ! `(v = foo) junk` keeps the list. A finished call or member
               ! after the group writes 0 bytes. Junk after that member stays.
               at = sc%i
               sc%hard = .false.
               sc%i = mark
               call take_paren_group(sc)
               call skip_ws(sc)
               if (peek(sc) /= ',' .and. peek(sc) /= ']' .and. &
                   peek(sc) /= ')' .and. peek(sc) /= achar(0) .and. &
                   .not. (peek(sc) == '(' .and. closed_suffix(sc)) .and. &
                   .not. (peek(sc) == '.' .and. member_closed(sc))) then
                  sc%defer = .false.
                  call skip_to_delim(sc)
                  err = CAPNP_ERR_ARG
               else
                  sc%i = at
                  sc%hard = .true.
                  sc%defer = .true.
               end if
            end if
            if (.not. sc%hard) then
               call skip_ws(sc)
               if (peek(sc) /= ',' .and. peek(sc) /= ']') then
                  ! `(v = 1) (x)` is a closed call. capnp 1.4.0 prints nothing.
                  ! The element was not kept. Every union arm goes, not only
                  ! discriminant 0. A group init still passes all_arms false.
                  if (peek(sc) == '(' .and. closed_suffix(sc)) sc%hard = .true.
                  call clear_inline_group(schema, idx, el, cenv, err, &
                     all_arms=.true.)
                  if (.not. sc%hard) err = CAPNP_ERR_ARG
               end if
            end if
         else
            call parse_first_field(schema, idx, el, cenv, sc, depth + 1, err)
         end if
      case (TYPE_INT8, TYPE_INT16, TYPE_INT32, TYPE_INT64)
         if (plain_dec_ahead(sc)) then
            call store_plain_int(et, lst, sc, i, err)
         else
            dummy = capnp_ptr_t()
            call store_scalar(schema, et, lst, 0_int64, sc, .true., i, dummy, err)
         end if
      case (TYPE_TEXT, TYPE_DATA, TYPE_VOID, TYPE_BOOL, TYPE_ENUM, &
            TYPE_UINT8, TYPE_UINT16, TYPE_UINT32, TYPE_UINT64, &
            TYPE_FLOAT32, TYPE_FLOAT64)
         dummy = capnp_ptr_t()
         call store_scalar(schema, et, lst, 0_int64, sc, .true., i, dummy, err)
      case default
         err = CAPNP_ERR_KIND
      end select
   end subroutine parse_element

   !> A list element whose token is a short plain decimal.
   !> At most 18 digits, so the value fits in Int64 before the width clamp.
   subroutine store_plain_int(t, p, sc, ix, err)
      type(capnp_ptr_t), intent(in) :: t, p
      type(scan_t), intent(inout) :: sc
      integer(int64), intent(in) :: ix
      integer, intent(out) :: err
      integer(int64) :: iv
      integer :: n, nread, mark
      type(capnp_ptr_t) :: dv
      character(len=1) :: c
      err = CAPNP_OK
      n = sc%n
      do while (sc%i <= n)
         c = sc%s(sc%i:sc%i)
         if (c /= ' ' .and. c /= achar(9) .and. c /= achar(10) .and. &
             c /= achar(13)) exit
         sc%i = sc%i + 1
      end do
      mark = sc%i
      if (sc%i > n) then
         err = CAPNP_ERR_ARG
         return
      end if
      c = sc%s(sc%i:sc%i)
      if (c < '1' .or. c > '9') then
         err = CAPNP_ERR_ARG
         return
      end if
      iv = ichar(c) - ichar('0')
      sc%i = sc%i + 1
      nread = 1
      do while (sc%i <= n)
         c = sc%s(sc%i:sc%i)
         if (c < '0' .or. c > '9') exit
         nread = nread + 1
         if (nread > 18) then
            sc%i = mark
            err = CAPNP_ERR_ARG
            return
         end if
         iv = iv*10_int64 + int(ichar(c) - ichar('0'), int64)
         sc%i = sc%i + 1
      end do
      if (sc%i <= n) then
         c = sc%s(sc%i:sc%i)
         if (c /= ',' .and. c /= ')' .and. c /= ']' .and. c /= ' ' .and. &
             c /= achar(9) .and. c /= achar(10) .and. c /= achar(13)) then
            sc%i = mark
            err = CAPNP_ERR_ARG
            return
         end if
      end if
      dv = capnp_ptr_t()
      call capnp_put_signed(p, 0_int64, type_which(t), iv, .true., ix, dv, err)
      if (err == CAPNP_OK .or. err == CAPNP_ERR_ARG) then
         sc%wrote = .true.
         sc%hit = .true.
      end if
   end subroutine store_plain_int

   subroutine store_scalar(schema, t, p, off, sc, in_list, ix, dv, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      type(capnp_ptr_t), intent(in) :: t, p, dv
      integer(int64), intent(in) :: off, ix
      type(scan_t), intent(inout) :: sc
      logical, intent(in) :: in_list
      integer, intent(out) :: err
      character(len=:), allocatable :: tok, s
      integer(int8), allocatable :: raw(:)
      integer(int64) :: iv, uv
      real(real64) :: fv
      real(real32) :: f32v
      integer :: tw, ord, parens, perr
      logical :: bv, neg_min, attaches
      character(len=1) :: ch
      err = CAPNP_OK
      parens = 0
      call skip_ws(sc)
      ch = peek(sc)
      ! `1 (x)` and `1.5 (x)` are calls. capnp 1.4.0 prints nothing.
      ! `+(1)` and `-(1)` are parse errors, so the message stays.
      ! A comma, a closer, or the end skips the call check. A space keeps it.
      if (.not. plain_dec_ahead(sc)) then
         if (external_primary(sc)) then
            sc%hard = .true.
            sc%defer = .true.
            err = CAPNP_ERR_ARG
            return
         end if
      end if
      if (ch == "'" .or. ch == '{' .or. ch == '}' .or. ch == ';' .or. ch == achar(92)) then
         sc%hard = .true.
         err = CAPNP_ERR_ARG
         return
      end if
      do while (peek(sc) == '(')
         sc%i = sc%i + 1
         parens = parens + 1
         call skip_ws(sc)
      end do
      tw = type_which(t)
      ! A broken string is not a token on any field. A finished string on
      ! the wrong field is a soft miss, and the next field stays.
      if (peek(sc) == '[') then
         ! `[1]` is a list. The struct still attaches and the field stays 0.
         call skip_to_delim(sc)
         if (parens > 0) call release_parens(sc, parens)
         if (.not. sc%hard) sc%shaped = .true.
         err = CAPNP_ERR_ARG
         return
      end if
      if (tw /= TYPE_TEXT .and. tw /= TYPE_DATA) then
         if (peek(sc) == '"' .or. peek(sc) == '`') then
            call read_string(sc, s, err)
            if (sc%hard) then
               err = CAPNP_ERR_ARG
               return
            end if
            if (parens > 0) call release_parens(sc, parens)
            sc%shaped = .true.
            err = CAPNP_ERR_ARG
            return
         end if
      end if
      if (tw /= TYPE_DATA .and. sc%i + 2 <= sc%n) then
         if (sc%s(sc%i:sc%i + 2) == '0x"') then
            call read_data(sc, raw, err)
            if (sc%hard) then
               err = CAPNP_ERR_ARG
               return
            end if
            if (parens > 0) call release_parens(sc, parens)
            sc%shaped = .true.
            err = CAPNP_ERR_ARG
            return
         end if
      end if
      select case (tw)
      case (TYPE_VOID)
         call read_ident(sc, tok, err)
         if (err /= CAPNP_OK) then
            call miss_other(sc, parens)
            return
         end if
         if (tok /= 'void') then
            ! A finished name other than a literal is hard, unless it starts with `-`.
            ! Junk after that name is soft.
            call miss_name(sc, tok, parens)
            err = CAPNP_ERR_ARG
            return
         end if
         if (parens == 0) then
            if (.not. value_closed(sc)) then
               call unfinished_value(sc, err)
               return
            end if
         else if (.not. scalar_ready(sc, parens)) then
            err = CAPNP_ERR_ARG
            return
         end if
      case (TYPE_BOOL)
         call read_ident(sc, tok, err)
         if (err /= CAPNP_OK) then
            call miss_other(sc, parens)
            return
         end if
         if (tok == 'true') then
            bv = .true.
         else if (tok == 'false') then
            bv = .false.
         else
            ! void, nan, and inf are literals of another type.
            call miss_name(sc, tok, parens)
            err = CAPNP_ERR_ARG
            return
         end if
         if (parens == 0) then
            if (.not. value_closed(sc)) then
               call unfinished_value(sc, err)
               return
            end if
         else if (.not. scalar_ready(sc, parens)) then
            err = CAPNP_ERR_ARG
            return
         end if
         if (in_list) then
            call capnp_list_set_bool(p, ix, bv, err)
         else
            call capnp_set_bool(p, off, bv, err, default=capnp_def_bool(dv))
         end if
      case (TYPE_INT8, TYPE_INT16, TYPE_INT32, TYPE_INT64)
         if (.not. take_plain_dec(sc, tok)) then
         call read_numeric(sc, tok, err)
         if (err /= CAPNP_OK) then
            call reject_dot_group(sc, parens)
            ! `(+)` and `(+ junk)` close on a separator, so the struct stays.
            if (.not. sc%hard .and. group_attaches(sc, parens)) sc%shaped = .true.
            if (.not. sc%hard) call release_parens(sc, parens)
            return
         end if
         if (has_alpha_non_hex(tok)) then
            if (bare_exponent(tok)) then
               err = CAPNP_ERR_ARG
               call release_parens(sc, parens)
               return
            end if
            if (external_name(tok)) then
               call miss_name(sc, tok, parens)
               err = CAPNP_ERR_ARG
               return
            end if
         end if
         end if
         if (parens == 0) then
            if (.not. value_closed(sc)) then
               call unfinished_value(sc, err)
               return
            end if
         else
            ! `(08(x))` is not one token. The closed group still attaches.
            ! Junk after the group leaves the pointer unset.
            attaches = group_attaches(sc, parens)
            if (.not. scalar_ready(sc, parens)) then
               if (.not. sc%hard .and. attaches) sc%shaped = .true.
               err = CAPNP_ERR_ARG
               return
            end if
         end if
         call capnp_parse_i64(tok, iv, err, allow_octal=.true.)
         if (err /= CAPNP_OK) then
            ! A magnitude past Int64 saturates. Anything else stays zero.
            ! A parenthesized group still closes, so the next field stays.
            call capnp_parse_u64(tok, iv, err, allow_octal=.true.)
            if (err /= CAPNP_OK) then
               sc%shaped = .true.
               call close_open(sc, parens)
               return
            end if
            if (tok(1:1) == '-') then
               err = CAPNP_ERR_ARG
               sc%shaped = .true.
               call close_open(sc, parens)
               return
            end if
            iv = 9223372036854775807_int64
            call capnp_put_signed(p, off, tw, iv, in_list, ix, dv, err)
            if (err == CAPNP_OK .or. err == CAPNP_ERR_ARG) then
               sc%wrote = .true.
               sc%hit = .true.
            end if
            if (err == CAPNP_OK) err = CAPNP_ERR_ARG
            call close_open(sc, parens)
            return
         end if
         call capnp_put_signed(p, off, tw, iv, in_list, ix, dv, err)
         if (err == CAPNP_OK .or. err == CAPNP_ERR_ARG) then
            sc%wrote = .true.
            sc%hit = .true.
         end if
      case (TYPE_UINT8, TYPE_UINT16, TYPE_UINT32, TYPE_UINT64)
         call read_numeric(sc, tok, err)
         if (err /= CAPNP_OK) then
            call reject_dot_group(sc, parens)
            ! `(+)` and `(+ junk)` close on a separator, so the struct stays.
            if (.not. sc%hard .and. group_attaches(sc, parens)) sc%shaped = .true.
            if (.not. sc%hard) call release_parens(sc, parens)
            return
         end if
         if (has_alpha_non_hex(tok)) then
            if (bare_exponent(tok)) then
               err = CAPNP_ERR_ARG
               if (.not. sc%hard) sc%shaped = .true.
               call release_parens(sc, parens)
               return
            end if
            if (external_name(tok)) then
               call miss_name(sc, tok, parens)
               err = CAPNP_ERR_ARG
               return
            end if
         end if
         if (parens == 0) then
            if (.not. value_closed(sc)) then
               call unfinished_value(sc, err)
               return
            end if
         else
            attaches = group_attaches(sc, parens)
            if (.not. scalar_ready(sc, parens)) then
               if (.not. sc%hard .and. attaches) sc%shaped = .true.
               err = CAPNP_ERR_ARG
               return
            end if
         end if
         ! A minus sign keeps the wrapped magnitude. 1..2^63 becomes 0.
         ! A magnitude above 2^63 is too big to be negative and is unset.
         ! The parenthesized group still closes, so the next field stays.
         call capnp_parse_u64(tok, uv, err, allow_octal=.true.)
         neg_min = .false.
         if (err /= CAPNP_OK) then
            if (.not. neg_magnitude_ok(tok, uv)) then
               ! A finished float still attaches the struct.
               if (.not. sc%hard) sc%shaped = .true.
               if (parens > 0 .and. .not. sc%hard) call close_parens(sc, parens, perr)
               return
            end if
            uv = 0_int64
            neg_min = .true.
            err = CAPNP_OK
         end if
         call capnp_put_unsigned(p, off, tw, uv, in_list, ix, dv, err)
         if (err == CAPNP_OK .or. err == CAPNP_ERR_ARG) then
            sc%wrote = .true.
            sc%hit = .true.
         end if
         if (err == CAPNP_OK .and. neg_min) err = CAPNP_ERR_ARG
      case (TYPE_FLOAT32)
         call read_numeric(sc, tok, err)
         if (err /= CAPNP_OK) then
            call reject_dot_group(sc, parens)
            if (.not. sc%hard .and. group_attaches(sc, parens)) sc%shaped = .true.
            if (.not. sc%hard) call release_parens(sc, parens)
            return
         end if
         if (soft_signed_name(tok)) then
            ! Junk after the group does not attach the struct.
            if (.not. sc%hard .and. group_attaches(sc, parens)) sc%shaped = .true.
            if (parens > 0 .and. .not. sc%hard) call finish_open_parens(sc, parens)
            err = CAPNP_ERR_ARG
            return
         end if
         if (parens == 0) then
            if (.not. value_closed(sc)) then
               call unfinished_value(sc, err)
               return
            end if
         else
            attaches = group_attaches(sc, parens)
            if (.not. scalar_ready(sc, parens)) then
               if (.not. sc%hard .and. attaches) sc%shaped = .true.
               err = CAPNP_ERR_ARG
               return
            end if
         end if
         if (neg_rejected(tok)) then
            if (.not. sc%hard) sc%shaped = .true.
            call close_open(sc, parens)
            err = CAPNP_ERR_ARG
            return
         end if
         call parse_text_f32(tok, f32v, err)
         if (err /= CAPNP_OK) then
            if (bare_exponent(tok)) then
               f32v = bare_zero32(tok)
               err = CAPNP_OK
            else
               if (external_name(tok)) call miss_name(sc, tok, parens)
               if (.not. sc%hard) then
                  if (parens > 0 .or. len(tok) < 1) then
                     sc%shaped = .true.
                  else if (tok(1:1) /= '-') then
                     sc%shaped = .true.
                  end if
                  call close_open(sc, parens)
               end if
               err = CAPNP_ERR_ARG
               return
            end if
         end if
         if (in_list) then
            call capnp_list_set_f32(p, ix, f32v, err)
         else
            call capnp_set_f32(p, off*4_int64, f32v, err, default=capnp_def_f32(dv))
         end if
         if (err == CAPNP_OK .and. bare_exponent(tok)) then
            sc%wrote = .true.
            sc%hit = .true.
            err = CAPNP_ERR_ARG
         end if
      case (TYPE_FLOAT64)
         call read_numeric(sc, tok, err)
         if (err /= CAPNP_OK) then
            call reject_dot_group(sc, parens)
            if (.not. sc%hard .and. group_attaches(sc, parens)) sc%shaped = .true.
            if (.not. sc%hard) call release_parens(sc, parens)
            return
         end if
         if (soft_signed_name(tok)) then
            ! Junk after the group does not attach the struct.
            if (.not. sc%hard .and. group_attaches(sc, parens)) sc%shaped = .true.
            if (parens > 0 .and. .not. sc%hard) call finish_open_parens(sc, parens)
            err = CAPNP_ERR_ARG
            return
         end if
         if (parens == 0) then
            if (.not. value_closed(sc)) then
               call unfinished_value(sc, err)
               return
            end if
         else
            attaches = group_attaches(sc, parens)
            if (.not. scalar_ready(sc, parens)) then
               if (.not. sc%hard .and. attaches) sc%shaped = .true.
               err = CAPNP_ERR_ARG
               return
            end if
         end if
         if (neg_rejected(tok)) then
            if (.not. sc%hard) sc%shaped = .true.
            call close_open(sc, parens)
            err = CAPNP_ERR_ARG
            return
         end if
         call parse_text_f64(tok, fv, err)
         if (err /= CAPNP_OK) then
            if (bare_exponent(tok)) then
               fv = bare_zero64(tok)
               err = CAPNP_OK
            else
               if (external_name(tok)) call miss_name(sc, tok, parens)
               if (.not. sc%hard) then
                  if (parens > 0 .or. len(tok) < 1) then
                     sc%shaped = .true.
                  else if (tok(1:1) /= '-') then
                     sc%shaped = .true.
                  end if
                  call close_open(sc, parens)
               end if
               err = CAPNP_ERR_ARG
               return
            end if
         end if
         if (in_list) then
            call capnp_list_set_f64(p, ix, fv, err)
         else
            call capnp_set_f64(p, off*8_int64, fv, err, default=capnp_def_f64(dv))
         end if
         if (err == CAPNP_OK .and. bare_exponent(tok)) then
            sc%wrote = .true.
            sc%hit = .true.
            err = CAPNP_ERR_ARG
         end if
      case (TYPE_TEXT)
         call read_string(sc, s, err)
         if (err /= CAPNP_OK) then
            call miss_other(sc, parens)
            return
         end if
         if (parens == 0) then
            if (.not. value_closed(sc)) then
               call unfinished_value(sc, err)
               return
            end if
         else if (.not. scalar_ready(sc, parens)) then
            err = CAPNP_ERR_ARG
            return
         end if
         if (in_list) then
            call capnp_list_set_text(p, int(ix), s, err)
         else
            call capnp_set_text(p, int(off), s, err)
         end if
      case (TYPE_DATA)
         call read_data(sc, raw, err)
         if (err /= CAPNP_OK) then
            call miss_other(sc, parens)
            return
         end if
         if (parens == 0) then
            if (.not. value_closed(sc)) then
               call unfinished_value(sc, err)
               return
            end if
         else if (.not. scalar_ready(sc, parens)) then
            err = CAPNP_ERR_ARG
            return
         end if
         if (in_list) then
            call capnp_set_data(p, int(ix), raw, err)
         else
            call capnp_set_data(p, int(off), raw, err)
         end if
      case (TYPE_ENUM)
         call parse_enum(schema, t, sc, ord, tok, err)
         if (err /= CAPNP_OK) then
            if (len(tok) > 0) then
               ! A finished name that is not an enumerant is an external constant.
               ! A comma inside `(true, false)` is a tuple, so the message stays.
               if (parens > 0) then
                  ! `(true,)` is the literal true. Close it, then throw.
                  if (external_group(sc, parens)) then
                     call release_parens(sc, parens)
                     call mark_external(sc)
                  end if
               else if (name_finished(sc)) then
                  call mark_external(sc)
               end if
               if (parens > 0 .and. .not. sc%hard) call release_parens(sc, parens)
            else
               call miss_other(sc, parens)
            end if
            return
         end if
         if (parens == 0) then
            if (.not. value_closed(sc)) then
               call unfinished_value(sc, err)
               return
            end if
         else if (.not. scalar_ready(sc, parens)) then
            err = CAPNP_ERR_ARG
            return
         end if
         if (in_list) then
            call capnp_list_set_i16(p, ix, capnp_as_i16(ord), err)
         else
            call capnp_set_u16(p, off*2_int64, int(ord, int32), err, default=capnp_def_u16(dv))
         end if
      case default
         err = CAPNP_ERR_KIND
      end select
      if (err == CAPNP_OK) then
         sc%wrote = .true.
         sc%hit = .true.
      end if
      if (parens > 0 .and. .not. sc%hard) then
         call close_parens(sc, parens, perr)
         if (err == CAPNP_OK) err = perr
      end if
   end subroutine store_scalar

   subroutine parse_text_f64(tok, fv, err)
      character(len=*), intent(in) :: tok
      real(real64), intent(out) :: fv
      integer, intent(out) :: err
      integer(int64) :: iv, uv
      err = CAPNP_OK
      fv = 0.0_real64
      if (has_alpha_non_hex(tok)) then
         if (tok == 'nan') then
            fv = capnp_quiet_nan()
         else if (tok == 'inf' .or. tok == '-inf') then
            call capnp_parse_f64(tok, fv, err)
         else
            err = CAPNP_ERR_ARG
         end if
         return
      end if
      if (float_from_int(tok)) then
         if (tok(1:1) == '-') then
            call capnp_parse_i64(tok, iv, err, allow_octal=.true.)
            if (err == CAPNP_OK) fv = real(iv, real64)
         else
            call capnp_parse_u64(tok, uv, err, allow_octal=.true.)
            if (err == CAPNP_OK) fv = capnp_u64_to_f64(uv)
         end if
      else
         call capnp_parse_f64(tok, fv, err)
      end if
   end subroutine parse_text_f64

   subroutine parse_text_f32(tok, fv, err)
      character(len=*), intent(in) :: tok
      real(real32), intent(out) :: fv
      integer, intent(out) :: err
      integer(int64) :: iv, uv
      real(real64) :: d
      err = CAPNP_OK
      fv = 0.0_real32
      if (has_alpha_non_hex(tok)) then
         if (tok == 'nan') then
            fv = real(capnp_quiet_nan(), real32)
         else if (tok == 'inf' .or. tok == '-inf') then
            call capnp_parse_f32(tok, fv, err)
         else
            err = CAPNP_ERR_ARG
         end if
         return
      end if
      if (float_from_int(tok)) then
         ! Integer tokens are int64 or uint64, then narrowed. -0 is +0.
         if (tok(1:1) == '-') then
            call capnp_parse_i64(tok, iv, err, allow_octal=.true.)
            if (err /= CAPNP_OK) return
            fv = real(iv, real32)
         else
            call capnp_parse_u64(tok, uv, err, allow_octal=.true.)
            if (err /= CAPNP_OK) return
            ! One rounding to float32. A value with the high bit set is
            ! shifted, keeping a sticky low bit, and then doubled.
            if (uv >= 0_int64) then
               fv = real(uv, real32)
            else
               fv = real(ior(ishft(uv, -1), iand(uv, 1_int64)), real32)*2.0_real32
            end if
         end if
      else
         ! A decimal literal is parsed as double, then cast to float32.
         call capnp_parse_f64(tok, d, err)
         if (err /= CAPNP_OK) return
         fv = real(d, real32)
      end if
   end subroutine parse_text_f32

   subroutine parse_enum(schema, t, sc, ord, name, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      type(capnp_ptr_t), intent(in) :: t
      type(scan_t), intent(inout) :: sc
      integer, intent(out) :: ord
      character(len=:), allocatable, intent(out) :: name
      integer, intent(out) :: err
      err = CAPNP_OK
      ord = 0
      name = ''
      call skip_ws(sc)
      if (is_num_start(peek(sc))) then
         err = CAPNP_ERR_ARG
         return
      end if
      call read_ident(sc, name, err)
      if (err /= CAPNP_OK) then
         name = ''
         return
      end if
      ord = enum_by_name(schema, type_type_id(t), name, err)
   end subroutine parse_enum

   subroutine enum_text(schema, tid, ord, out, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer(int64), intent(in) :: tid
      integer, intent(in) :: ord
      character(len=:), allocatable, intent(out) :: out
      integer, intent(out) :: err
      type(capnp_ptr_t) :: el, e
      character(len=:), allocatable :: num
      integer :: idx, n
      err = CAPNP_OK
      out = ''
      idx = capnp_codec_find_id(schema, tid)
      if (idx /= 0) then
         el = node_enumerants(schema%nodes(idx), err)
         if (err /= CAPNP_OK) return
         n = int(capnp_list_len(el))
         if (ord >= 0 .and. ord < n) then
            e = capnp_list_get_struct(el, ord, err)
            if (err /= CAPNP_OK) return
            call enumerant_name(e, out, err)
            return
         end if
      end if
      call capnp_fmt_i64(int(ord, int64), num)
      out = '('//num//')'
   end subroutine enum_text

   function enum_by_name(schema, tid, name, err) result(ord)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer(int64), intent(in) :: tid
      character(len=*), intent(in) :: name
      integer, intent(out) :: err
      integer :: ord
      type(capnp_ptr_t) :: el, e
      character(len=:), allocatable :: nm
      integer :: idx, i, n
      err = CAPNP_OK
      ord = -1
      idx = capnp_codec_find_id(schema, tid)
      if (idx == 0) then
         err = CAPNP_ERR_ARG
         return
      end if
      el = node_enumerants(schema%nodes(idx), err)
      if (err /= CAPNP_OK) return
      n = int(capnp_list_len(el))
      do i = 0, n - 1
         e = capnp_list_get_struct(el, i, err)
         if (err /= CAPNP_OK) return
         call enumerant_name(e, nm, err)
         if (err /= CAPNP_OK) return
         if (len(nm) == len(name)) then
            if (nm == name) then
               ord = i
               return
            end if
         end if
      end do
      err = CAPNP_ERR_ARG
   end function enum_by_name

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function next_ind(indent) result(n)
      integer, intent(in) :: indent
      integer :: n
      if (indent == 0) then
         n = 0
      else
         n = indent + 1
      end if
   end function next_ind

   subroutine push(items, n, s, err)
      type(piece_t), allocatable, intent(inout) :: items(:)
      integer, intent(inout) :: n
      character(len=*), intent(in) :: s
      integer, intent(out) :: err
      type(piece_t), allocatable :: tmp(:)
      integer :: cap, stat
      err = CAPNP_OK
      if (.not. allocated(items)) then
         allocate (items(8), stat=stat)
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            return
         end if
      end if
      if (n >= size(items)) then
         cap = size(items)*2
         allocate (tmp(cap), stat=stat)
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            return
         end if
         if (n > 0) tmp(1:n) = items(1:n)
         call move_alloc(tmp, items)
      end if
      n = n + 1
      items(n)%s = s
   end subroutine push

   subroutine join_items(items, n, indent, mode, is_record, out, err)
      type(piece_t), allocatable, intent(in) :: items(:)
      integer, intent(in) :: n, indent, mode
      logical, intent(in) :: is_record
      character(len=:), allocatable, intent(out) :: out
      integer, intent(out) :: err
      integer :: i, total
      logical :: inline
      character(len=:), allocatable :: sp, delim
      type(buf_t) :: buf
      err = CAPNP_OK
      out = ''
      if (n <= 0) return
      inline = indent == 0
      if (.not. inline) then
         inline = .true.
         total = 0
         do i = 1, n
            if (len(items(i)%s) > 24) inline = .false.
            if (index(items(i)%s, achar(10)) > 0) inline = .false.
            if (is_record) total = total + len(items(i)%s)
         end do
         if (is_record .and. total > 64) inline = .false.
      end if
      if (inline) then
         call buf_add(buf, items(1)%s, err)
         if (err /= CAPNP_OK) return
         do i = 2, n
            call buf_add(buf, ', '//items(i)%s, err)
            if (err /= CAPNP_OK) return
         end do
         call buf_take(buf, out)
         return
      end if
      sp = repeat(' ', indent*2)
      delim = ','//achar(10)//sp
      if (mode == MODE_BARE) then
         call buf_add(buf, ' ', err)
      else
         call buf_add(buf, achar(10)//sp, err)
      end if
      if (err /= CAPNP_OK) return
      call buf_add(buf, items(1)%s, err)
      if (err /= CAPNP_OK) return
      do i = 2, n
         call buf_add(buf, delim//items(i)%s, err)
         if (err /= CAPNP_OK) return
      end do
      call buf_add(buf, ' ', err)
      if (err /= CAPNP_OK) return
      call buf_take(buf, out)
   end subroutine join_items

   subroutine buf_fit(buf, need, err)
      type(buf_t), intent(inout) :: buf
      integer, intent(in) :: need
      integer, intent(out) :: err
      integer :: cap, stat
      character(len=:), allocatable :: tmp
      err = CAPNP_OK
      if (buf%n < 0 .or. need < 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      if (.not. allocated(buf%s)) then
         cap = max(need, 64)
         allocate (character(len=cap) :: buf%s, stat=stat)
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            return
         end if
      else if (need > len(buf%s)) then
         cap = len(buf%s)
         do while (cap < need)
            if (cap > ishft(huge(cap), -1)) then
               cap = need
               exit
            end if
            cap = cap*2
         end do
         allocate (character(len=cap) :: tmp, stat=stat)
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            return
         end if
         if (buf%n > 0) tmp(1:buf%n) = buf%s(1:buf%n)
         call move_alloc(tmp, buf%s)
      end if
   end subroutine buf_fit

   subroutine buf_add(buf, piece, err)
      type(buf_t), intent(inout) :: buf
      character(len=*), intent(in) :: piece
      integer, intent(out) :: err
      integer :: need
      err = CAPNP_OK
      if (buf%n < 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      if (len(piece) > huge(need) - buf%n) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      need = buf%n + len(piece)
      call buf_fit(buf, need, err)
      if (err /= CAPNP_OK) return
      if (len(piece) > 0) buf%s(buf%n + 1:need) = piece
      buf%n = need
   end subroutine buf_add

   subroutine buf_add_view(buf, view, err)
      type(buf_t), intent(inout) :: buf
      integer(int8), pointer, intent(in) :: view(:)
      integer, intent(out) :: err
      character(len=256) :: tmp
      character(len=:), allocatable :: big
      integer :: i, n, lb, stat
      err = CAPNP_OK
      if (.not. associated(view)) return
      n = size(view)
      if (n <= 0) return
      lb = lbound(view, 1)
      if (n <= len(tmp)) then
         do i = 1, n
            tmp(i:i) = achar(iand(int(view(lb + i - 1)), 255))
         end do
         call buf_add(buf, tmp(1:n), err)
         return
      end if
      allocate (character(len=n) :: big, stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      do i = 1, n
         big(i:i) = achar(iand(int(view(lb + i - 1)), 255))
      end do
      call buf_add(buf, big, err)
   end subroutine buf_add_view

   subroutine emit_lit(flags, direct, lit, out, err)
      type(enc_flags_t), intent(inout) :: flags
      logical, intent(in) :: direct
      character(len=*), intent(in) :: lit
      character(len=:), allocatable, intent(inout) :: out
      integer, intent(out) :: err
      err = CAPNP_OK
      if (direct) then
         call buf_add(flags%sink, lit, err)
      else
         out = lit
      end if
   end subroutine emit_lit

   subroutine emit_i64(flags, direct, v, out, err)
      type(enc_flags_t), intent(inout) :: flags
      logical, intent(in) :: direct
      integer(int64), intent(in) :: v
      character(len=:), allocatable, intent(inout) :: out
      integer, intent(out) :: err
      character(len=24) :: tmp
      integer :: n
      err = CAPNP_OK
      if (direct) then
         call capnp_put_i64(v, tmp, n)
         call buf_add(flags%sink, tmp(1:n), err)
      else
         call capnp_fmt_i64(v, out)
      end if
   end subroutine emit_i64

   subroutine emit_u64(flags, direct, bits, out, err)
      type(enc_flags_t), intent(inout) :: flags
      logical, intent(in) :: direct
      integer(int64), intent(in) :: bits
      character(len=:), allocatable, intent(inout) :: out
      integer, intent(out) :: err
      character(len=24) :: tmp
      integer :: n
      err = CAPNP_OK
      if (direct) then
         call capnp_put_u64(bits, tmp, n)
         call buf_add(flags%sink, tmp(1:n), err)
      else
         call capnp_fmt_u64(bits, out)
      end if
   end subroutine emit_u64

   subroutine emit_f64(flags, direct, v, out, err)
      type(enc_flags_t), intent(inout) :: flags
      logical, intent(in) :: direct
      real(real64), intent(in) :: v
      character(len=:), allocatable, intent(inout) :: out
      integer, intent(out) :: err
      character(len=48) :: tmp
      integer :: n
      err = CAPNP_OK
      if (direct) then
         call capnp_put_f64(v, tmp, n)
         call buf_add(flags%sink, tmp(1:n), err)
      else
         call capnp_fmt_f64(v, out)
      end if
   end subroutine emit_f64

   subroutine emit_f32(flags, direct, v, out, err)
      type(enc_flags_t), intent(inout) :: flags
      logical, intent(in) :: direct
      real(real32), intent(in) :: v
      character(len=:), allocatable, intent(inout) :: out
      integer, intent(out) :: err
      character(len=48) :: tmp
      integer :: n
      err = CAPNP_OK
      if (direct) then
         call capnp_put_f32(v, tmp, n)
         call buf_add(flags%sink, tmp(1:n), err)
      else
         call capnp_fmt_f32(v, out)
      end if
   end subroutine emit_f32

   logical function text_is_plain(s) result(ok)
      character(len=*), intent(in) :: s
      integer :: i, c
      ok = .true.
      do i = 1, len(s)
         c = iachar(s(i:i))
         if (c < 32 .or. c == 34 .or. c == 39 .or. c == 92 .or. c == 127) then
            ok = .false.
            return
         end if
      end do
   end function text_is_plain

   logical function data_is_plain(raw) result(ok)
      integer(int8), intent(in) :: raw(:)
      integer :: i, c, lb
      ok = .true.
      lb = lbound(raw, 1)
      do i = 0, size(raw) - 1
         c = iand(int(raw(lb + i)), 255)
         if (c < 32 .or. c == 34 .or. c == 39 .or. c == 92 .or. c >= 127) then
            ok = .false.
            return
         end if
      end do
   end function data_is_plain

   subroutine sink_wrap(buf, s, err)
      type(buf_t), intent(inout) :: buf
      character(len=*), intent(in) :: s
      integer, intent(out) :: err
      integer :: n, pos, extra
      err = CAPNP_OK
      n = len(s)
      if (n > huge(extra) - 2) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      extra = n + 2
      if (buf%n > huge(extra) - extra) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      call buf_fit(buf, buf%n + extra, err)
      if (err /= CAPNP_OK) return
      pos = buf%n
      buf%s(pos + 1:pos + 1) = '"'
      if (n > 0) buf%s(pos + 2:pos + 1 + n) = s
      buf%s(pos + n + 2:pos + n + 2) = '"'
      buf%n = pos + n + 2
   end subroutine sink_wrap

   subroutine sink_quote_text(buf, s, err)
      type(buf_t), intent(inout) :: buf
      character(len=*), intent(in) :: s
      integer, intent(out) :: err
      character(len=:), allocatable :: esc
      if (text_is_plain(s)) then
         call sink_wrap(buf, s, err)
         return
      end if
      call capnp_cescape_text(s, esc, err)
      if (err /= CAPNP_OK) return
      call sink_wrap(buf, esc, err)
   end subroutine sink_quote_text

   !> Quote a text pointer already in hand. A plain value is copied into the
   !> sink. No second string is allocated for that value.
   subroutine sink_quote_text_ptr(buf, q, err)
      type(buf_t), intent(inout) :: buf
      type(capnp_ptr_t), intent(in) :: q
      integer, intent(out) :: err
      type(capnp_segment_t), pointer :: segs(:)
      integer(int8), pointer :: bytes(:)
      integer(int64) :: n, i, last
      integer :: c, pos, stat
      logical :: plain
      character(len=:), allocatable :: tmp, esc
      err = CAPNP_OK
      if (q%kind == CAPNP_PK_NULL) then
         call sink_wrap(buf, '', err)
         return
      end if
      if (q%kind /= CAPNP_PK_LIST .or. q%esize /= CAPNP_SZ_BYTE .or. q%nelem < 1_int64) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (q%seg == 1 .and. associated(q%msg)) then
         if (q%msg%table_slot == 3 .and. q%msg%bump_gen /= 0_int64 .and. &
             q%msg%fix_a(1)%bump_at == q%msg%bump_gen .and. &
             allocated(q%msg%arena_a)) then
            call sink_quote_arena(buf, q%msg%arena_a, q%off, q%nelem, err)
            return
         end if
      end if
      if (.not. associated(q%msg)) then
         err = CAPNP_ERR_KIND
         return
      end if
      call capnp_message_table(q%msg, segs)
      if (.not. associated(segs)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (q%seg < 1 .or. q%seg > size(segs)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      call capnp_seg_view(segs(q%seg), bytes, q%msg)
      if (.not. associated(bytes)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      last = q%off + q%nelem - 1_int64
      if (q%off < 0_int64 .or. last < q%off .or. last >= size(bytes, kind=int64)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (bytes(last) /= 0_int8) then
         err = CAPNP_ERR_KIND
         return
      end if
      n = q%nelem - 1_int64
      plain = .true.
      do i = 0_int64, n - 1_int64
         c = iand(int(bytes(q%off + i)), 255)
         if (c < 32 .or. c == 34 .or. c == 39 .or. c == 92 .or. c == 127) then
            plain = .false.
            exit
         end if
      end do
      if (n > int(huge(pos), int64)) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      if (.not. plain .or. n > 64_int64) then
         allocate (character(len=int(n)) :: tmp, stat=stat)
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            return
         end if
         do i = 1_int64, n
            tmp(int(i):int(i)) = achar(iand(int(bytes(q%off + i - 1_int64)), 255))
         end do
         if (.not. plain) then
            call capnp_cescape_text(tmp, esc, err)
            if (err /= CAPNP_OK) return
            call sink_wrap(buf, esc, err)
         else
            call sink_wrap(buf, tmp, err)
         end if
         return
      end if
      if (buf%n > huge(pos) - int(n + 2_int64)) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      call buf_fit(buf, buf%n + int(n) + 2, err)
      if (err /= CAPNP_OK) return
      pos = buf%n
      buf%s(pos + 1:pos + 1) = '"'
      do i = 1_int64, n
         buf%s(pos + 1 + int(i):pos + 1 + int(i)) = &
            achar(iand(int(bytes(q%off + i - 1_int64)), 255))
      end do
      buf%s(pos + int(n) + 2:pos + int(n) + 2) = '"'
      buf%n = pos + int(n) + 2
   end subroutine sink_quote_text_ptr

   subroutine sink_quote_arena(buf, bytes, off, nelem, err)
      type(buf_t), intent(inout) :: buf
      integer(int8), intent(in) :: bytes(0:)
      integer(int64), intent(in) :: off, nelem
      integer, intent(out) :: err
      integer(int64) :: n, i, last
      integer :: c, pos
      err = CAPNP_OK
      if (nelem < 1_int64) then
         err = CAPNP_ERR_KIND
         return
      end if
      last = off + nelem - 1_int64
      if (off < 0_int64 .or. last < off .or. last >= size(bytes, kind=int64)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (bytes(last) /= 0_int8) then
         err = CAPNP_ERR_KIND
         return
      end if
      n = nelem - 1_int64
      if (n > 64_int64 .or. buf%n > huge(pos) - int(n + 2_int64)) then
         call sink_quote_text_slow(buf, bytes, off, n, err)
         return
      end if
      do i = 0_int64, n - 1_int64
         c = iand(int(bytes(off + i)), 255)
         if (c < 32 .or. c == 34 .or. c == 39 .or. c == 92 .or. c == 127) then
            call sink_quote_text_slow(buf, bytes, off, n, err)
            return
         end if
      end do
      call buf_fit(buf, buf%n + int(n) + 2, err)
      if (err /= CAPNP_OK) return
      pos = buf%n
      buf%s(pos + 1:pos + 1) = '"'
      do i = 1_int64, n
         buf%s(pos + 1 + int(i):pos + 1 + int(i)) = &
            achar(iand(int(bytes(off + i - 1_int64)), 255))
      end do
      buf%s(pos + int(n) + 2:pos + int(n) + 2) = '"'
      buf%n = pos + int(n) + 2
   end subroutine sink_quote_arena

   subroutine sink_quote_text_slow(buf, bytes, off, n, err)
      type(buf_t), intent(inout) :: buf
      integer(int8), intent(in) :: bytes(0:)
      integer(int64), intent(in) :: off, n
      integer, intent(out) :: err
      character(len=:), allocatable :: tmp, esc
      integer(int64) :: i
      integer :: stat
      logical :: plain
      integer :: c
      err = CAPNP_OK
      allocate (character(len=int(n)) :: tmp, stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      plain = .true.
      do i = 1_int64, n
         c = iand(int(bytes(off + i - 1_int64)), 255)
         tmp(int(i):int(i)) = achar(c)
         if (c < 32 .or. c == 34 .or. c == 39 .or. c == 92 .or. c == 127) plain = .false.
      end do
      if (.not. plain) then
         call capnp_cescape_text(tmp, esc, err)
         if (err /= CAPNP_OK) return
         call sink_wrap(buf, esc, err)
      else
         call sink_wrap(buf, tmp, err)
      end if
   end subroutine sink_quote_text_slow

   subroutine sink_quote_data(buf, raw, err)
      type(buf_t), intent(inout) :: buf
      integer(int8), intent(in) :: raw(:)
      integer, intent(out) :: err
      character(len=:), allocatable :: esc
      if (data_is_plain(raw)) then
         call quote_data_plain(buf, raw, err)
         return
      end if
      call capnp_cescape_data(raw, esc, err)
      if (err /= CAPNP_OK) return
      call sink_wrap(buf, esc, err)
   end subroutine sink_quote_data

   subroutine quote_data_plain(buf, raw, err)
      type(buf_t), intent(inout) :: buf
      integer(int8), intent(in) :: raw(:)
      integer, intent(out) :: err
      integer :: n, i, lb, pos
      err = CAPNP_OK
      n = size(raw)
      if (n > huge(pos) - 2) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      if (buf%n > huge(pos) - (n + 2)) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      call buf_fit(buf, buf%n + n + 2, err)
      if (err /= CAPNP_OK) return
      pos = buf%n
      buf%s(pos + 1:pos + 1) = '"'
      lb = lbound(raw, 1)
      do i = 1, n
         buf%s(pos + 1 + i:pos + 1 + i) = achar(iand(int(raw(lb + i - 1)), 255))
      end do
      buf%s(pos + n + 2:pos + n + 2) = '"'
      buf%n = pos + n + 2
   end subroutine quote_data_plain

   subroutine place_i64(s, pos, v)
      character(len=*), intent(inout) :: s
      integer, intent(inout) :: pos
      integer(int64), intent(in) :: v
      character(len=24) :: tmp
      integer :: n
      call capnp_put_i64(v, tmp, n)
      s(pos:pos + n - 1) = tmp(1:n)
      pos = pos + n
   end subroutine place_i64

   subroutine place_u64(s, pos, bits)
      character(len=*), intent(inout) :: s
      integer, intent(inout) :: pos
      integer(int64), intent(in) :: bits
      character(len=24) :: tmp
      integer :: n
      call capnp_put_u64(bits, tmp, n)
      s(pos:pos + n - 1) = tmp(1:n)
      pos = pos + n
   end subroutine place_u64

   logical function sink_i32_arena(sink, bytes, off, nelem, err) result(done)
      type(buf_t), intent(inout) :: sink
      integer(int8), intent(in) :: bytes(0:)
      integer(int64), intent(in) :: off, nelem
      integer, intent(out) :: err
      integer :: n, i, pos, need
      integer(int32) :: one
      done = .false.
      err = CAPNP_OK
      if (nelem < 0_int64 .or. nelem > int(huge(n), int64)) return
      n = int(nelem)
      if (n == 0) then
         call buf_add(sink, '[]', err)
         done = .true.
         return
      end if
      if (off < 0_int64 .or. nelem > (huge(off) - off)/4_int64) return
      if (off + nelem*4_int64 > size(bytes, kind=int64)) return
      if (n > (huge(need) - 2)/13) then
         err = CAPNP_ERR_ALLOC
         done = .true.
         return
      end if
      need = 2 + n*13
      if (sink%n > huge(need) - need) then
         err = CAPNP_ERR_ALLOC
         done = .true.
         return
      end if
      call buf_fit(sink, sink%n + need, err)
      if (err /= CAPNP_OK) then
         done = .true.
         return
      end if
      pos = sink%n + 1
      sink%s(pos:pos) = '['
      pos = pos + 1
      do i = 0, n - 1
         if (i > 0) then
            sink%s(pos:pos + 1) = ', '
            pos = pos + 2
         end if
         one = cp_get_i32(bytes, off + int(i, int64)*4_int64)
         call capnp_append_i32(sink%s, pos, one)
      end do
      sink%s(pos:pos) = ']'
      sink%n = pos
      done = .true.
   end function sink_i32_arena

   logical function sink_i32_list(sink, lst, err) result(done)
      type(buf_t), intent(inout) :: sink
      type(capnp_ptr_t), intent(in) :: lst
      integer, intent(out) :: err
      integer :: n, i, pos, need, stat
      integer(int64) :: nlen
      integer(int32) :: one
      integer(int32), allocatable :: vals(:)
      done = .false.
      err = CAPNP_OK
      if (lst%kind /= CAPNP_PK_LIST) return
      if (.not. capnp_list_fits(lst, CAPNP_SZ_FOUR)) return
      if (lst%nelem <= 16_int64 .and. lst%seg == 1 .and. associated(lst%msg)) then
         if (lst%msg%table_slot == 3 .and. lst%msg%bump_gen /= 0_int64 .and. &
             lst%msg%fix_a(1)%bump_at == lst%msg%bump_gen .and. &
             allocated(lst%msg%arena_a)) then
            done = sink_i32_arena(sink, lst%msg%arena_a, lst%off, lst%nelem, err)
            return
         end if
      end if
      nlen = capnp_list_len(lst)
      if (nlen < 0_int64 .or. nlen > int(huge(n), int64)) return
      n = int(nlen)
      if (n == 0) then
         call buf_add(sink, '[]', err)
         done = .true.
         return
      end if
      if (n > (huge(need) - 2)/13) then
         err = CAPNP_ERR_ALLOC
         done = .true.
         return
      end if
      need = 2 + n*13
      if (n > 16) then
         allocate (vals(0:n - 1), stat=stat)
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            done = .true.
            return
         end if
         call capnp_list_get_items_i32(lst, vals, err)
         if (err /= CAPNP_OK) then
            if (err /= CAPNP_ERR_KIND) done = .true.
            if (err == CAPNP_ERR_KIND) err = CAPNP_OK
            return
         end if
      end if
      if (sink%n > huge(need) - need) then
         err = CAPNP_ERR_ALLOC
         done = .true.
         return
      end if
      call buf_fit(sink, sink%n + need, err)
      if (err /= CAPNP_OK) then
         done = .true.
         return
      end if
      pos = sink%n + 1
      sink%s(pos:pos) = '['
      pos = pos + 1
      do i = 0, n - 1
         if (i > 0) then
            sink%s(pos:pos + 1) = ', '
            pos = pos + 2
         end if
         if (n > 16) then
            call capnp_append_i32(sink%s, pos, vals(i))
         else
            one = capnp_list_get_i32(lst, int(i, int64), err)
            if (err /= CAPNP_OK) then
               done = .true.
               return
            end if
            call capnp_append_i32(sink%s, pos, one)
         end if
      end do
      sink%s(pos:pos) = ']'
      sink%n = pos
      done = .true.
   end function sink_i32_list

   logical function sink_plain_ints(sink, et, lst, err) result(done)
      type(buf_t), intent(inout) :: sink
      type(capnp_ptr_t), intent(in) :: et, lst
      integer, intent(out) :: err
      integer :: tw, dmax, n, pos, need, stat, i
      integer(int64) :: nlen, need64
      logical :: uns
      integer(int64) :: smallv(0:63)
      integer(int64), allocatable :: words(:)
      integer(int8), allocatable :: a8(:)
      integer(int16), allocatable :: a16(:)
      integer(int32), allocatable :: a32(:)
      integer(int64), allocatable :: a64(:)
      done = .false.
      err = CAPNP_OK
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
      uns = tw == TYPE_UINT8 .or. tw == TYPE_UINT16 .or. tw == TYPE_UINT32 .or. &
            tw == TYPE_UINT64
      nlen = capnp_list_len(lst)
      if (nlen < 0_int64 .or. nlen > int(huge(n), int64)) return
      n = int(nlen)
      if (n == 0) then
         call buf_add(sink, '[]', err)
         done = .true.
         return
      end if
      if (n <= 64) then
         call fill_small()
      else
         call fill_bulk()
      end if
      if (err /= CAPNP_OK) then
         if (err /= CAPNP_ERR_KIND) done = .true.
         if (err == CAPNP_ERR_KIND) err = CAPNP_OK
         return
      end if
      need64 = 2_int64 + int(n, int64)*int(dmax + 2, int64)
      if (need64 > int(huge(need), int64)) return
      need = int(need64)
      if (sink%n > huge(need) - need) then
         err = CAPNP_ERR_ALLOC
         done = .true.
         return
      end if
      call buf_fit(sink, sink%n + need, err)
      if (err /= CAPNP_OK) then
         done = .true.
         return
      end if
      pos = sink%n + 1
      sink%s(pos:pos) = '['
      pos = pos + 1
      do i = 0, n - 1
         if (i > 0) then
            sink%s(pos:pos + 1) = ', '
            pos = pos + 2
         end if
         if (n <= 64) then
            if (uns) then
               call place_u64(sink%s, pos, smallv(i))
            else
               call place_i64(sink%s, pos, smallv(i))
            end if
         else
            if (uns) then
               call place_u64(sink%s, pos, words(i))
            else
               call place_i64(sink%s, pos, words(i))
            end if
         end if
      end do
      sink%s(pos:pos) = ']'
      sink%n = pos
      done = .true.
   contains
      subroutine fill_small()
         integer :: j
         integer(int64) :: ix
         ix = 0
         do j = 0, n - 1
            ix = int(j, int64)
            select case (tw)
            case (TYPE_INT8)
               smallv(j) = int(capnp_list_get_i8(lst, ix, err), int64)
            case (TYPE_UINT8)
               smallv(j) = int(capnp_u_of_i8(capnp_list_get_i8(lst, ix, err)), int64)
            case (TYPE_INT16)
               smallv(j) = int(capnp_list_get_i16(lst, ix, err), int64)
            case (TYPE_UINT16)
               smallv(j) = int(capnp_u_of_i16(capnp_list_get_i16(lst, ix, err)), int64)
            case (TYPE_INT32)
               smallv(j) = int(capnp_list_get_i32(lst, ix, err), int64)
            case (TYPE_UINT32)
               smallv(j) = capnp_u_of_i32(capnp_list_get_i32(lst, ix, err))
            case (TYPE_INT64)
               smallv(j) = capnp_list_get_i64(lst, ix, err)
            case (TYPE_UINT64)
               smallv(j) = capnp_list_get_i64(lst, ix, err)
            end select
            if (err /= CAPNP_OK) return
         end do
      end subroutine fill_small
      subroutine fill_bulk()
         integer :: j
         allocate (words(0:n - 1), stat=stat)
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            return
         end if
         select case (tw)
         case (TYPE_INT8, TYPE_UINT8)
            allocate (a8(0:n - 1), stat=stat)
            if (stat /= 0) then
               err = CAPNP_ERR_ALLOC
               return
            end if
            call capnp_list_get_items_i8(lst, a8, err)
            if (err /= CAPNP_OK) return
            do j = 0, n - 1
               if (tw == TYPE_UINT8) then
                  words(j) = int(capnp_u_of_i8(a8(j)), int64)
               else
                  words(j) = int(a8(j), int64)
               end if
            end do
         case (TYPE_INT16, TYPE_UINT16)
            allocate (a16(0:n - 1), stat=stat)
            if (stat /= 0) then
               err = CAPNP_ERR_ALLOC
               return
            end if
            call capnp_list_get_items_i16(lst, a16, err)
            if (err /= CAPNP_OK) return
            do j = 0, n - 1
               if (tw == TYPE_UINT16) then
                  words(j) = int(capnp_u_of_i16(a16(j)), int64)
               else
                  words(j) = int(a16(j), int64)
               end if
            end do
         case (TYPE_INT32, TYPE_UINT32)
            allocate (a32(0:n - 1), stat=stat)
            if (stat /= 0) then
               err = CAPNP_ERR_ALLOC
               return
            end if
            call capnp_list_get_items_i32(lst, a32, err)
            if (err /= CAPNP_OK) return
            do j = 0, n - 1
               if (tw == TYPE_UINT32) then
                  words(j) = capnp_u_of_i32(a32(j))
               else
                  words(j) = int(a32(j), int64)
               end if
            end do
         case (TYPE_INT64, TYPE_UINT64)
            allocate (a64(0:n - 1), stat=stat)
            if (stat /= 0) then
               err = CAPNP_ERR_ALLOC
               return
            end if
            call capnp_list_get_items_i64(lst, a64, err)
            if (err /= CAPNP_OK) return
            do j = 0, n - 1
               words(j) = a64(j)
            end do
         end select
      end subroutine fill_bulk
   end function sink_plain_ints

   subroutine buf_take(buf, out)
      type(buf_t), intent(in) :: buf
      character(len=:), allocatable, intent(out) :: out
      if (.not. allocated(buf%s) .or. buf%n <= 0) then
         out = ''
      else
         out = buf%s(1:buf%n)
      end if
   end subroutine buf_take

   !> Builders are exempt from the reader charge, so the encoder applies
   !> the same default word budget before it walks the tree.
   subroutine guard_traversal(p, limit, err)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: limit
      integer, intent(out) :: err
      integer(int64) :: words
      err = CAPNP_OK
      if (limit < 0_int64) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (.not. associated(p%msg)) return
      if (.not. p%msg%is_builder) return
      ! Used segment words bound the reachable size. A builder under the
      ! limit needs no second walk. A larger builder still uses totalSize,
      ! so CAPNP_ERR_TRAVERSAL stays the same result.
      if (builder_word_bound(p%msg) <= limit) return
      words = capnp_total_size(p, err)
      if (err /= CAPNP_OK) return
      if (words > limit) err = CAPNP_ERR_TRAVERSAL
   end subroutine guard_traversal

   function builder_word_bound(msg) result(words)
      type(capnp_message_t), intent(in) :: msg
      integer(int64) :: words
      integer :: i
      integer(int64) :: n
      words = 0_int64
      if (msg%nsegs < 1) return
      do i = 1, msg%nsegs
         n = capnp_seg_len(msg, i)
         if (n > 0_int64) words = words + (n + 7_int64)/8_int64
      end do
   end function builder_word_bound

   subroutine skip_ws(sc)
      type(scan_t), intent(inout) :: sc
      character(len=1) :: c
      do
         if (sc%i > sc%n) return
         c = sc%s(sc%i:sc%i)
         if (c == ' ' .or. c == achar(9) .or. c == achar(10) .or. c == achar(11) .or. &
             c == achar(12) .or. c == achar(13)) then
            sc%i = sc%i + 1
         else if (c == '#') then
            do
               sc%i = sc%i + 1
               if (sc%i > sc%n) return
               if (sc%s(sc%i:sc%i) == achar(10)) exit
            end do
         else if (sc%i + 2 <= sc%n) then
            if (sc%s(sc%i:sc%i + 2) == char(239)//char(187)//char(191)) then
               sc%i = sc%i + 3
            else
               return
            end if
         else
            return
         end if
      end do
   end subroutine skip_ws

   function peek(sc) result(c)
      type(scan_t), intent(in) :: sc
      character(len=1) :: c
      if (sc%i > sc%n) then
         c = achar(0)
      else
         c = sc%s(sc%i:sc%i)
      end if
   end function peek

   subroutine expect_ch(sc, ch, err)
      type(scan_t), intent(inout) :: sc
      character(len=1), intent(in) :: ch
      integer, intent(out) :: err
      err = CAPNP_OK
      call skip_ws(sc)
      if (peek(sc) /= ch) then
         err = CAPNP_ERR_ARG
         return
      end if
      sc%i = sc%i + 1
   end subroutine expect_ch

   subroutine close_parens(sc, parens, err)
      type(scan_t), intent(inout) :: sc
      integer, intent(in) :: parens
      integer, intent(out) :: err
      integer :: k
      err = CAPNP_OK
      do k = 1, parens
         call skip_ws(sc)
         if (peek(sc) == ',') sc%i = sc%i + 1
         call expect_ch(sc, ')', err)
         if (err /= CAPNP_OK) return
      end do
   end subroutine close_parens

   subroutine read_ident(sc, name, err)
      type(scan_t), intent(inout) :: sc
      character(len=:), allocatable, intent(out) :: name
      integer, intent(out) :: err
      integer :: a
      err = CAPNP_OK
      name = ''
      call skip_ws(sc)
      if (.not. is_ident_start(peek(sc))) then
         err = CAPNP_ERR_ARG
         return
      end if
      a = sc%i
      sc%i = sc%i + 1
      do while (is_ident_cont(peek(sc)))
         sc%i = sc%i + 1
      end do
      name = sc%s(a:sc%i - 1)
   end subroutine read_ident

   !> Encode follows the message limit. A builder has none; a reader keeps
   !> the limit it was opened with. A handle with no message uses 64.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function depth_cap(p) result(lim)
      type(capnp_ptr_t), intent(in) :: p
      integer :: lim
      lim = MAX_DEPTH
      if (associated(p%msg)) lim = p%msg%depth_limit
   end function depth_cap

   !> Characters that form one operator token when they sit next to `=`.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function is_op_char(ch) result(y)
      character(len=1), intent(in) :: ch
      logical :: y
      y = index('!$%&*+-./:<=>?@^|~', ch) > 0
   end function is_op_char

   !> True when the next token is a plain decimal and a comma, a closer, or the end follows.
   !> A space does not count: `1 (x)` is a call. The cursor stays put.
   function plain_dec_ahead(sc) result(y)
      type(scan_t), intent(in) :: sc
      logical :: y
      integer :: j, n, nread
      character(len=1) :: c
      y = .false.
      n = sc%n
      j = sc%i
      do while (j <= n)
         c = sc%s(j:j)
         if (c /= ' ' .and. c /= achar(9) .and. c /= achar(10) .and. &
             c /= achar(13)) exit
         j = j + 1
      end do
      if (j > n) return
      c = sc%s(j:j)
      if (c < '1' .or. c > '9') return
      j = j + 1
      nread = 1
      do while (j <= n)
         c = sc%s(j:j)
         if (c < '0' .or. c > '9') exit
         j = j + 1
         nread = nread + 1
         if (nread > 18) return
      end do
      if (j > n) then
         y = .true.
         return
      end if
      c = sc%s(j:j)
      y = c == ',' .or. c == ')' .or. c == ']'
   end function plain_dec_ahead

   !> A decimal with no sign and a separator after it.
   function take_plain_dec(sc, tok) result(y)
      type(scan_t), intent(inout) :: sc
      character(len=:), allocatable, intent(out) :: tok
      logical :: y
      integer :: a, n
      character(len=1) :: c
      y = .false.
      n = sc%n
      do while (sc%i <= n)
         c = sc%s(sc%i:sc%i)
         if (c /= ' ' .and. c /= achar(9) .and. c /= achar(10) .and. &
             c /= achar(13)) exit
         sc%i = sc%i + 1
      end do
      if (sc%i > n) return
      c = sc%s(sc%i:sc%i)
      if (c < '1' .or. c > '9') return
      a = sc%i
      sc%i = sc%i + 1
      do while (sc%i <= n)
         c = sc%s(sc%i:sc%i)
         if (c < '0' .or. c > '9') exit
         sc%i = sc%i + 1
      end do
      if (sc%i <= n) then
         c = sc%s(sc%i:sc%i)
         if (c /= ',' .and. c /= ')' .and. c /= ']' .and. c /= ' ' .and. &
             c /= achar(9) .and. c /= achar(10) .and. c /= achar(13)) then
            sc%i = a
            return
         end if
         tok = sc%s(a:sc%i - 1)
      else
         tok = sc%s(a:n)
      end if
      y = .true.
   end function take_plain_dec

   subroutine read_numeric(sc, tok, err)
      type(scan_t), intent(inout) :: sc
      character(len=:), allocatable, intent(out) :: tok
      integer, intent(out) :: err
      integer :: a, sign_at
      logical :: neg
      character(len=1) :: c
      err = CAPNP_OK
      tok = ''
      neg = .false.
      sign_at = 0
      call skip_ws(sc)
      c = peek(sc)
      if (c >= '1' .and. c <= '9') then
         a = sc%i
         sc%i = sc%i + 1
         do while (sc%i <= sc%n)
            c = sc%s(sc%i:sc%i)
            if (c < '0' .or. c > '9') exit
            sc%i = sc%i + 1
         end do
         if (sc%i > sc%n) then
            tok = sc%s(a:sc%n)
            return
         end if
         c = sc%s(sc%i:sc%i)
         if (c == ',' .or. c == ')' .or. c == ']' .or. c == ' ' .or. &
             c == achar(9) .or. c == achar(10) .or. c == achar(13)) then
            tok = sc%s(a:sc%i - 1)
            return
         end if
         sc%i = a
      end if
      if (peek(sc) == '+') then
         err = CAPNP_ERR_ARG
         return
      end if
      if (peek(sc) == '-') then
         sign_at = sc%i
         neg = .true.
         sc%i = sc%i + 1
         call skip_ws(sc)
      end if
      a = sc%i
      ! `-(1)` is not an integer token. Leave the sign so a following call stays soft.
      if (neg .and. peek(sc) == '(') then
         sc%i = sign_at
         err = CAPNP_ERR_ARG
         return
      end if
      if (is_ident_start(peek(sc))) then
         sc%i = sc%i + 1
         do while (is_ident_cont(peek(sc)))
            sc%i = sc%i + 1
         end do
         tok = sc%s(a:sc%i - 1)
      else
         call scan_number(sc, err)
         if (err /= CAPNP_OK) return
         ! `1x` is not a token. capnp 1.4.0 fails before it prints.
         if (is_ident_start(peek(sc))) then
            sc%hard = .true.
            err = CAPNP_ERR_ARG
            return
         end if
         if (sc%i <= a) then
            err = CAPNP_ERR_ARG
            return
         end if
         tok = sc%s(a:sc%i - 1)
      end if
      if (neg) tok = '-'//tok
   end subroutine read_numeric

   subroutine scan_number(sc, err)
      type(scan_t), intent(inout) :: sc
      integer, intent(out) :: err
      integer :: nd
      character(len=1) :: c
      err = CAPNP_OK
      nd = 0
      if (peek(sc) == '.') then
         err = CAPNP_ERR_ARG
         return
      end if
      if (sc%i < sc%n) then
         if (sc%s(sc%i:sc%i) == '0' .and. sc%s(sc%i + 1:sc%i + 1) == 'x') then
            if (sc%i + 2 <= sc%n) then
               if (sc%s(sc%i + 2:sc%i + 2) == '"') then
                  err = CAPNP_ERR_ARG
                  return
               end if
            end if
            sc%i = sc%i + 2
            if (capnp_hex_digit(peek(sc)) < 0) then
               ! `0x` with no digit fails before capnp 1.4.0 prints.
               sc%hard = .true.
               err = CAPNP_ERR_ARG
               return
            end if
            do while (capnp_hex_digit(peek(sc)) >= 0)
               sc%i = sc%i + 1
            end do
            ! `0x1.0p1` is not a token. The lexer stops before it prints.
            if (peek(sc) == '.' .or. peek(sc) == '_' .or. is_ident_start(peek(sc))) then
               sc%hard = .true.
               err = CAPNP_ERR_ARG
               return
            end if
            return
         end if
      end if
      ! `08.5` is the integer token `0` followed by `8.5`. A float token keeps the dot.
      if (take_integer_token(sc)) return
      do while (capnp_dec_digit(peek(sc)) >= 0)
         sc%i = sc%i + 1
         nd = nd + 1
      end do
      if (peek(sc) == '.') then
         sc%i = sc%i + 1
         do while (capnp_dec_digit(peek(sc)) >= 0)
            sc%i = sc%i + 1
            nd = nd + 1
         end do
      end if
      c = peek(sc)
      if (c == 'e' .or. c == 'E') then
         sc%i = sc%i + 1
         c = peek(sc)
         if (c == '+' .or. c == '-') sc%i = sc%i + 1
         ! `1e` and `1e+` are float tokens. The converted value is 0.
         do while (capnp_dec_digit(peek(sc)) >= 0)
            sc%i = sc%i + 1
         end do
      end if
      ! `1.2.3` is not a token. The lexer stops before it prints.
      if (peek(sc) == '.') then
         sc%hard = .true.
         err = CAPNP_ERR_ARG
         return
      end if
      if (nd == 0) err = CAPNP_ERR_ARG
   end subroutine scan_number

   subroutine read_string(sc, out, err)
      type(scan_t), intent(inout) :: sc
      character(len=:), allocatable, intent(out) :: out
      integer, intent(out) :: err
      character(len=:), allocatable :: piece, raw
      type(buf_t) :: acc
      character(len=1) :: quote
      integer :: a
      err = CAPNP_OK
      out = ''
      call skip_ws(sc)
      quote = peek(sc)
      if (quote /= '"' .and. quote /= '`') then
         err = CAPNP_ERR_ARG
         return
      end if
      do
         sc%i = sc%i + 1
         a = sc%i
         do
            if (sc%i > sc%n) then
               err = CAPNP_ERR_ARG
               return
            end if
            if (quote == '`') then
               if (sc%s(sc%i:sc%i) == achar(10) .or. sc%s(sc%i:sc%i) == achar(13)) exit
            end if
            if (quote == '"' .and. sc%s(sc%i:sc%i) == achar(10)) then
               err = CAPNP_ERR_ARG
               return
            end if
            if (quote == '"' .and. sc%s(sc%i:sc%i) == '\') then
               if (sc%i + 1 > sc%n) then
                  err = CAPNP_ERR_ARG
                  return
               end if
               if (sc%s(sc%i + 1:sc%i + 1) == achar(10)) then
                  err = CAPNP_ERR_ARG
                  return
               end if
               sc%i = sc%i + 2
               cycle
            end if
            if (quote == '"') then
               if (sc%s(sc%i:sc%i) == '"') exit
            end if
            sc%i = sc%i + 1
         end do
         if (sc%i > a) then
            raw = sc%s(a:sc%i - 1)
         else
            raw = ''
         end if
         if (quote == '`') then
            if (sc%s(sc%i:sc%i) == achar(13)) then
               if (sc%i < sc%n) then
                  if (sc%s(sc%i + 1:sc%i + 1) == achar(10)) sc%i = sc%i + 1
               end if
            end if
            sc%i = sc%i + 1
            piece = raw//achar(10)
         else
            sc%i = sc%i + 1
            call capnp_cunescape(raw, piece, err)
            if (err /= CAPNP_OK) then
               ! A bad escape is not a token. capnp 1.4.0 prints nothing.
               sc%hard = .true.
               return
            end if
         end if
         call buf_add(acc, piece, err)
         if (err /= CAPNP_OK) return
         call skip_ws(sc)
         quote = peek(sc)
         if (quote /= '"' .and. quote /= '`') then
            call buf_take(acc, out)
            return
         end if
      end do
   end subroutine read_string

   subroutine read_data(sc, raw, err)
      type(scan_t), intent(inout) :: sc
      integer(int8), allocatable, intent(out) :: raw(:)
      integer, intent(out) :: err
      character(len=:), allocatable :: s
      integer :: i, n, d1, d2, cap, stat
      integer(int8), allocatable :: tmp(:)
      err = CAPNP_OK
      call skip_ws(sc)
      if (sc%i + 2 <= sc%n) then
         if (sc%s(sc%i:sc%i + 2) == '0x"') then
            sc%i = sc%i + 3
            cap = 8
            allocate (tmp(0:cap - 1), stat=stat)
            if (stat /= 0) then
               err = CAPNP_ERR_ALLOC
               return
            end if
            n = 0
            do
               do while (peek(sc) == ' ' .or. peek(sc) == achar(9) .or. &
                         peek(sc) == achar(10) .or. peek(sc) == achar(11) .or. &
                         peek(sc) == achar(12) .or. peek(sc) == achar(13))
                  sc%i = sc%i + 1
               end do
               if (peek(sc) == '"') then
                  sc%i = sc%i + 1
                  exit
               end if
               d1 = capnp_hex_digit(peek(sc))
               sc%i = sc%i + 1
               d2 = capnp_hex_digit(peek(sc))
               if (d1 < 0 .or. d2 < 0) then
                  ! `0x"zz"` never becomes a token. capnp 1.4.0 prints nothing.
                  sc%hard = .true.
                  err = CAPNP_ERR_ARG
                  return
               end if
               sc%i = sc%i + 1
               if (n >= cap) then
                  if (cap > ishft(huge(cap), -1)) then
                     err = CAPNP_ERR_ALLOC
                     return
                  end if
                  allocate (raw(0:cap*2 - 1), stat=stat)
                  if (stat /= 0) then
                     err = CAPNP_ERR_ALLOC
                     return
                  end if
                  if (n > 0) raw(0:n - 1) = tmp(0:n - 1)
                  call move_alloc(raw, tmp)
                  cap = cap*2
               end if
               tmp(n) = capnp_as_i8(d1*16 + d2)
               n = n + 1
            end do
            if (n == 0) then
               sc%hard = .true.
               err = CAPNP_ERR_ARG
               return
            end if
            allocate (raw(0:n - 1), stat=stat)
            if (stat /= 0) then
               err = CAPNP_ERR_ALLOC
               return
            end if
            if (n > 0) raw(0:n - 1) = tmp(0:n - 1)
            return
         end if
      end if
      call read_string(sc, s, err)
      if (err /= CAPNP_OK) return
      n = len(s)
      if (n == 0) then
         allocate (raw(0), stat=stat)
         if (stat /= 0) err = CAPNP_ERR_ALLOC
         return
      end if
      allocate (raw(0:n - 1), stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      do i = 1, n
         raw(i - 1) = capnp_as_i8(iachar(s(i:i)))
      end do
   end subroutine read_data

   !> Grow the bracket stack. The 1.6.1 lexer allows 64 openers and rejects
   !> the next one.
   subroutine push_bracket(stk, depth, ch, err)
      character(len=1), allocatable, intent(inout) :: stk(:)
      integer, intent(inout) :: depth
      character(len=1), intent(in) :: ch
      integer, intent(out) :: err
      character(len=1), allocatable :: grown(:)
      integer :: n, stat
      err = CAPNP_OK
      if (depth >= MAX_DEPTH) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (.not. allocated(stk)) then
         allocate (stk(16), stat=stat)
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            return
         end if
      end if
      if (depth >= size(stk)) then
         n = size(stk)*2
         if (n < depth + 1) n = depth + 1
         allocate (grown(n), stat=stat)
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            return
         end if
         grown(1:size(stk)) = stk
         call move_alloc(grown, stk)
      end if
      depth = depth + 1
      stk(depth) = ch
   end subroutine push_bracket

   !> Count every list once. Later parses consume those counts in order.
   subroutine index_lists(sc, err)
      type(scan_t), intent(inout) :: sc
      integer, intent(out) :: err
      character(len=1), allocatable :: stk(:)
      integer, allocatable :: counts(:), slots(:)
      logical, allocatable :: item(:)
      character(len=1) :: c
      integer :: i, depth, cap, stat, slot, paren_depth
      logical :: in_cmt, in_str, in_raw, in_hex
      err = CAPNP_OK
      sc%list_n = 0
      sc%list_next = 1
      cap = 16
      depth = 0
      paren_depth = 0
      allocate (stk(cap), counts(cap), slots(cap), item(cap), stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      in_cmt = .false.
      in_str = .false.
      in_raw = .false.
      in_hex = .false.
      i = 1
      do while (i <= sc%n)
         c = sc%s(i:i)
         if (in_cmt) then
            if (c == achar(10)) in_cmt = .false.
            i = i + 1
            cycle
         end if
         if (in_str) then
            if (in_hex) then
               if (c == ' ' .or. c == achar(9) .or. c == achar(10) .or. &
                   c == achar(11) .or. c == achar(12) .or. c == achar(13)) then
                  i = i + 1
                  cycle
               else if (c == '"') then
                  in_str = .false.
                  in_hex = .false.
               else if (capnp_hex_digit(c) < 0) then
                  err = CAPNP_ERR_ARG
                  return
               end if
               if (depth > 0) item(depth) = .true.
               i = i + 1
               cycle
            end if
            if (in_raw) then
               if (c == achar(13)) then
                  if (i < sc%n) then
                     if (sc%s(i + 1:i + 1) == achar(10)) i = i + 1
                  end if
               end if
               if (c == achar(10) .or. c == achar(13)) in_str = .false.
               i = i + 1
               cycle
            end if
            if (c == achar(10)) then
               err = CAPNP_ERR_ARG
               return
            else if (c == '\') then
               i = i + 2
               cycle
            else if (c == '"') then
               in_str = .false.
            end if
            if (depth > 0) item(depth) = .true.
            i = i + 1
            cycle
         end if
         if (i + 2 <= sc%n) then
            if (sc%s(i:i + 2) == char(239)//char(187)//char(191)) then
               i = i + 3
               cycle
            end if
         end if
         if (c == '#') then
            in_cmt = .true.
         else if (c == '"' .or. c == '`') then
            ! A string is a token. Depth 64 is the 1.6.1 lexer cap.
            if (depth >= MAX_DEPTH) then
               sc%hard = .true.
               err = CAPNP_ERR_ARG
               return
            end if
            in_str = .true.
            in_raw = c == '`'
            in_hex = c == '"' .and. hex_open(sc%s, i)
            if (depth > 0) item(depth) = .true.
         else if (c == '(' .or. c == '[') then
            ! A ) inside a string, then a group at depth 1, is not a token list.
            ! The 65th opener is past the 1.6.1 lexer cap.
            if (depth >= MAX_DEPTH) then
               sc%hard = .true.
               err = CAPNP_ERR_ARG
               return
            end if
            if (c == '(') paren_depth = paren_depth + 1
            if (depth > 0) item(depth) = .true.
            if (depth >= cap) then
               call grow_list_stacks(stk, counts, slots, item, cap, err)
               if (err /= CAPNP_OK) return
            end if
            depth = depth + 1
            stk(depth) = c
            counts(depth) = 0
            item(depth) = .false.
            slots(depth) = 0
            if (c == '[') then
               call record_list_open(sc, i, slot, err)
               if (err /= CAPNP_OK) return
               slots(depth) = slot
            end if
         else if (c == ')' .or. c == ']') then
            if (c == ')' .and. paren_depth > 0) paren_depth = paren_depth - 1
            if (depth <= 0) then
               err = CAPNP_ERR_ARG
               return
            end if
            if ((c == ')' .and. stk(depth) /= '(') .or. (c == ']' .and. stk(depth) /= '[')) then
               err = CAPNP_ERR_ARG
               return
            end if
            if (stk(depth) == '[') then
               if (item(depth)) counts(depth) = counts(depth) + 1
               sc%list_count(slots(depth)) = counts(depth)
            end if
            depth = depth - 1
            if (depth > 0) item(depth) = .true.
         else if (c == ',' .and. depth > 0) then
            if (stk(depth) == '[') then
               ! An empty item still occupies a slot. A trailing comma does not.
               counts(depth) = counts(depth) + 1
               item(depth) = .false.
            end if
         else if (.not. is_lex_ws(c)) then
            ! A token inside 64 parentheses or brackets writes 0 bytes.
            if (depth >= MAX_DEPTH) then
               sc%hard = .true.
               err = CAPNP_ERR_ARG
               return
            end if
            if (depth > 0) item(depth) = .true.
         end if
         i = i + 1
      end do
      if (depth /= 0) err = CAPNP_ERR_ARG
   end subroutine index_lists

   subroutine grow_list_stacks(stk, counts, slots, item, cap, err)
      character(len=1), allocatable, intent(inout) :: stk(:)
      integer, allocatable, intent(inout) :: counts(:), slots(:)
      logical, allocatable, intent(inout) :: item(:)
      integer, intent(inout) :: cap
      integer, intent(out) :: err
      character(len=1), allocatable :: nstk(:)
      integer, allocatable :: ncounts(:), nslots(:)
      logical, allocatable :: nitem(:)
      integer :: stat, n
      err = CAPNP_OK
      n = cap
      cap = cap*2
      allocate (nstk(cap), ncounts(cap), nslots(cap), nitem(cap), stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      nstk(1:n) = stk(1:n)
      ncounts(1:n) = counts(1:n)
      nslots(1:n) = slots(1:n)
      nitem(1:n) = item(1:n)
      call move_alloc(nstk, stk)
      call move_alloc(ncounts, counts)
      call move_alloc(nslots, slots)
      call move_alloc(nitem, item)
   end subroutine grow_list_stacks

   subroutine record_list_open(sc, at, slot, err)
      type(scan_t), intent(inout) :: sc
      integer, intent(in) :: at
      integer, intent(out) :: slot
      integer, intent(out) :: err
      integer, allocatable :: grown(:)
      integer :: cap, stat
      err = CAPNP_OK
      if (.not. allocated(sc%list_at)) then
         allocate (sc%list_at(16), sc%list_count(16), stat=stat)
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            return
         end if
      else if (sc%list_n >= size(sc%list_at)) then
         cap = size(sc%list_at)*2
         allocate (grown(cap), stat=stat)
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            return
         end if
         grown(1:sc%list_n) = sc%list_at(1:sc%list_n)
         call move_alloc(grown, sc%list_at)
         allocate (grown(cap), stat=stat)
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            return
         end if
         grown(1:sc%list_n) = sc%list_count(1:sc%list_n)
         call move_alloc(grown, sc%list_count)
      end if
      sc%list_n = sc%list_n + 1
      slot = sc%list_n
      sc%list_at(slot) = at
      sc%list_count(slot) = 0
   end subroutine record_list_open

   subroutine next_list_count(sc, n, err)
      type(scan_t), intent(inout) :: sc
      integer, intent(out) :: n
      integer, intent(out) :: err
      err = CAPNP_OK
      n = 0
      do while (sc%list_next <= sc%list_n)
         if (sc%list_at(sc%list_next) >= sc%i) exit
         sc%list_next = sc%list_next + 1
      end do
      if (sc%list_next > sc%list_n) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (sc%list_at(sc%list_next) /= sc%i) then
         err = CAPNP_ERR_ARG
         return
      end if
      n = sc%list_count(sc%list_next)
      sc%list_next = sc%list_next + 1
   end subroutine next_list_count

   subroutine match_close(text, beg, to, err)
      character(len=*), intent(in) :: text
      integer, intent(in) :: beg
      integer, intent(out) :: to
      integer, intent(out) :: err
      integer :: i, depth
      logical :: in_str, in_raw, in_cmt, in_hex
      character(len=1) :: c
      character(len=1), allocatable :: stk(:)
      err = CAPNP_OK
      to = beg
      i = beg
      depth = 0
      in_str = .false.
      in_raw = .false.
      in_cmt = .false.
      in_hex = .false.
      do while (i <= len(text))
         c = text(i:i)
         if (in_cmt) then
            if (c == achar(10)) in_cmt = .false.
            i = i + 1
            cycle
         end if
         if (in_str) then
            if (in_hex) then
               if (c == ' ' .or. c == achar(9) .or. c == achar(10) .or. &
                   c == achar(11) .or. c == achar(12) .or. c == achar(13)) then
                  i = i + 1
                  cycle
               else if (c == '"') then
                  in_str = .false.
                  in_hex = .false.
               else if (capnp_hex_digit(c) < 0) then
                  err = CAPNP_ERR_ARG
                  return
               end if
               i = i + 1
               cycle
            end if
            if (in_raw) then
               if (c == achar(13)) then
                  if (i < len(text)) then
                     if (text(i + 1:i + 1) == achar(10)) i = i + 1
                  end if
               end if
               if (c == achar(10) .or. c == achar(13)) in_str = .false.
               i = i + 1
               cycle
            end if
            if (c == achar(10)) then
               err = CAPNP_ERR_ARG
               return
            else if (c == '\') then
               i = i + 2
               cycle
            else if (c == '"') then
               in_str = .false.
            end if
            i = i + 1
            cycle
         end if
         if (c == '#') then
            in_cmt = .true.
         else if (c == '"' .or. c == '`') then
            in_str = .true.
            in_raw = c == '`'
            in_hex = c == '"' .and. hex_open(text, i)
         else if (c == '(' .or. c == '[') then
            call push_bracket(stk, depth, c, err)
            if (err /= CAPNP_OK) return
         else if (c == ')' .or. c == ']') then
            if (depth <= 0) then
               err = CAPNP_ERR_ARG
               return
            end if
            if ((c == ')' .and. stk(depth) /= '(') .or. (c == ']' .and. stk(depth) /= '[')) then
               err = CAPNP_ERR_ARG
               return
            end if
            depth = depth - 1
            if (depth == 0) then
               to = i
               return
            end if
         end if
         i = i + 1
      end do
      err = CAPNP_ERR_ARG
   end subroutine match_close

   !> `-foo` and `-nan` are names. `-inf` and `-1` are not.
   function soft_signed_name(tok) result(y)
      character(len=*), intent(in) :: tok
      logical :: y
      integer :: i
      y = .false.
      if (len(tok) < 2) return
      if (tok(1:1) /= '-') return
      if (tok == '-inf') return
      if (.not. is_ident_start(tok(2:2))) return
      do i = 3, len(tok)
         if (.not. is_ident_cont(tok(i:i))) return
      end do
      y = .true.
   end function soft_signed_name

   !> true, false, void, nan, inf, and -inf are literals.
   function literal_name(tok) result(y)
      character(len=*), intent(in) :: tok
      logical :: y
      y = tok == 'true' .or. tok == 'false' .or. tok == 'void' .or. &
          tok == 'nan' .or. tok == 'inf' .or. tok == '-inf'
   end function literal_name

   !> A name other than a literal. A finished name is an external constant
   !> unless it starts with `-`. capnp 1.4.0 throws before printing that
   !> name. Junk after a name still prints the message.
   function external_name(tok) result(y)
      character(len=*), intent(in) :: tok
      logical :: y
      y = has_alpha_non_hex(tok)
      if (literal_name(tok)) y = .false.
   end function external_name

   !> Close a scalar's parentheses after an early return.
   subroutine close_open(sc, parens)
      type(scan_t), intent(inout) :: sc
      integer, intent(in) :: parens
      integer :: perr
      if (parens > 0 .and. .not. sc%hard) call close_parens(sc, parens, perr)
   end subroutine close_open

   !> A negative integer whose magnitude does not fit in Int64.
   function neg_rejected(tok) result(y)
      character(len=*), intent(in) :: tok
      logical :: y
      integer(int64) :: mag
      integer :: e
      y = .false.
      if (len(tok) < 2) return
      if (tok(1:1) /= '-') return
      if (.not. text_int_body(tok(2:))) return
      mag = 0_int64
      call capnp_parse_u64(tok(2:), mag, e, allow_octal=.true.)
      if (e /= CAPNP_OK) then
         y = .true.
         return
      end if
      y = .not. neg_magnitude_ok('-'//tok(2:), mag)
   end function neg_rejected

   !> The identifier under the cursor is a literal.
   function soft_literal_at(sc) result(y)
      type(scan_t), intent(in) :: sc
      logical :: y
      integer :: j, a
      y = .false.
      j = sc%i
      if (j > sc%n) return
      if (.not. is_ident_start(sc%s(j:j))) return
      a = j
      j = j + 1
      do while (j <= sc%n)
         if (.not. is_ident_cont(sc%s(j:j))) exit
         j = j + 1
      end do
      y = literal_name(sc%s(a:j - 1))
   end function soft_literal_at

   !> True when parentheses wrap a list, as in `([1])`.
   function opens_list(sc) result(y)
      type(scan_t), intent(in) :: sc
      logical :: y
      integer :: j, depth
      character(len=1) :: c
      y = .false.
      j = sc%i
      depth = 0
      c = achar(0)
      do
         if (j > sc%n) return
         c = sc%s(j:j)
         if (c == ' ' .or. c == achar(9) .or. c == achar(10) .or. c == achar(13)) then
            j = j + 1
         else if (c == '#') then
            do
               j = j + 1
               if (j > sc%n) return
               if (sc%s(j:j) == achar(10)) exit
            end do
         else if (c == '(') then
            depth = depth + 1
            j = j + 1
         else
            exit
         end if
      end do
      y = depth > 0 .and. c == '['
   end function opens_list

   !> `0x"` opens a hex blob. A newline inside it is whitespace.
   function hex_open(text, i) result(y)
      character(len=*), intent(in) :: text
      integer, intent(in) :: i
      logical :: y
      y = .false.
      if (i < 3) return
      if (text(i:i) /= '"') return
      if (text(i - 2:i - 1) /= '0x' .and. text(i - 2:i - 1) /= '0X') return
      if (i > 3) then
         if (is_ident_cont(text(i - 3:i - 3))) return
      end if
      y = .true.
   end function hex_open

   !> `(1(x))`, `(1).foo`, `1(x)`, and `"a".foo` throw before a message.
   !> `+(1)` and `-(1)` are parse errors, so this stays false.
   !> `import "path"` or `embed "path"` at a separator is an external constant.
   function import_closed(sc) result(y)
      type(scan_t), intent(inout) :: sc
      logical :: y, was
      integer :: mark, err
      character(len=:), allocatable :: name
      character(len=1) :: c
      y = .false.
      mark = sc%i
      was = sc%hard
      call skip_ws(sc)
      if (.not. is_ident_start(peek(sc))) then
         sc%hard = was
         sc%i = mark
         return
      end if
      call read_ident(sc, name, err)
      if (err /= CAPNP_OK .or. (name /= 'import' .and. name /= 'embed')) then
         sc%hard = was
         sc%i = mark
         return
      end if
      call skip_ws(sc)
      c = peek(sc)
      if (c /= '"' .and. c /= '`') then
         sc%hard = was
         sc%i = mark
         return
      end if
      if (.not. take_text(sc)) then
         sc%hard = was
         sc%i = mark
         return
      end if
      call skip_ws(sc)
      c = peek(sc)
      if (c == '(' .or. c == '.') then
         ! `import "..."(x)` and `import "...".foo` are external.
         y = closed_suffix(sc)
      else
         y = c == ',' .or. c == ')' .or. c == ']' .or. c == achar(0)
      end if
      sc%hard = was
      sc%i = mark
   end function import_closed

   !> True when c starts `inf` and the next character is not an identifier.
   function inf_word(sc, c) result(y)
      type(scan_t), intent(in) :: sc
      character(len=1), intent(in) :: c
      logical :: y
      y = .false.
      if (c /= 'i') return
      if (sc%i + 2 > sc%n) return
      if (sc%s(sc%i:sc%i + 2) /= 'inf') return
      if (sc%i + 3 <= sc%n) then
         if (is_ident_cont(sc%s(sc%i + 3:sc%i + 3))) return
      end if
      y = .true.
   end function inf_word

   function external_primary(sc) result(y)
      type(scan_t), intent(inout) :: sc
      logical :: y, was
      integer :: mark, err
      character(len=1) :: c
      character(len=:), allocatable :: tok
      y = .false.
      mark = sc%i
      was = sc%hard
      call skip_ws(sc)
      c = peek(sc)
      ! `@4 (x)` is not an application. The next field stays.
      if (sigil_char(c)) then
         sc%hard = was
         sc%i = mark
         return
      end if
      if (c == '+') then
         ! `+1(x)` is not an application.
         sc%i = mark
         return
      end if
      if (c == '-') then
         ! `-1(x)` and `-inf(x)` are applications. `-(1)` and `-foo(x)` are not.
         sc%i = sc%i + 1
         call skip_ws(sc)
         c = peek(sc)
         if (inf_word(sc, c)) then
            sc%i = sc%i + 3
            call skip_ws(sc)
            c = peek(sc)
            if (c == '(' .or. c == '.') y = closed_suffix(sc)
         else if (capnp_dec_digit(c) >= 0) then
            call scan_number(sc, err)
            if (.not. sc%hard) then
               call skip_ws(sc)
               c = peek(sc)
               if (c == '(' .or. c == '.') y = closed_suffix(sc)
            end if
         end if
         sc%hard = was
         sc%i = mark
         return
      end if
      if (capnp_dec_digit(c) >= 0 .and. .not. blob_at(sc)) then
         call read_numeric(sc, tok, err)
         if (.not. sc%hard) then
            call skip_ws(sc)
            c = peek(sc)
            if (c == '(' .or. c == '.') y = closed_suffix(sc)
         end if
         sc%hard = was
         sc%i = mark
         return
      end if
      if (c == '(') then
         ! One name, member, or call. Junk and a second element stay soft.
         y = paren_value_external(sc)
         sc%hard = was
         sc%i = mark
         return
      end if
      ! `import "file"` is an external constant. capnp 1.4.0 prints nothing.
      if (import_closed(sc)) y = .true.
      if (y) then
         sc%hard = was
         sc%i = mark
         return
      end if
      if (c == '.') then
         ! `.5.foo` is a member. `..foo`, `.(x)`, and `.5(x)` are not.
         y = float_dot_member(sc)
         sc%hard = was
         sc%i = mark
         return
      end if
      call consume_primary(sc)
      call skip_ws(sc)
      c = peek(sc)
      if (c == '(' .or. c == '.') y = closed_suffix(sc)
      sc%hard = was
      sc%i = mark
   end function external_primary

   !> True when this value reduces to one external constant and a separator follows.
   function paren_value_external(sc) result(y)
      type(scan_t), intent(inout) :: sc
      logical :: y
      integer :: mark, kind
      logical :: was
      character(len=1) :: c
      y = .false.
      mark = sc%i
      was = sc%hard
      if (parse_expr(sc, kind, 0)) then
         call skip_ws(sc)
         c = peek(sc)
         ! A bare name can be an enumerant. A member, a call, or an import cannot.
         y = kind == 4 .and. (c == ',' .or. c == ')' .or. c == ']' .or. c == achar(0))
      end if
      sc%hard = was
      sc%i = mark
   end function paren_value_external

   recursive function parse_expr(sc, kind, depth) result(ok)
      type(scan_t), intent(inout) :: sc
      integer, intent(out) :: kind
      integer, intent(in) :: depth
      logical :: ok
      integer :: k
      integer :: base_at, saved
      logical :: member
      kind = 1
      ok = .false.
      if (depth > 128) return
      call skip_ws(sc)
      base_at = sc%i
      if (.not. parse_base(sc, kind, depth)) return
      ok = .true.
      do
         call skip_ws(sc)
         if (peek(sc) == '.') then
            ! `.5.e2` and `-.5.e2` are parse errors. `.5.foo` is a member.
            ! `(.5).e2` already closed the float, so that dot is a member.
            if (kind == 5 .and. base_at >= 1 .and. base_at <= sc%n) then
               if (sc%s(base_at:base_at) == '.' .or. &
                   sc%s(base_at:base_at) == '-') then
                  saved = sc%i
                  sc%i = base_at
                  member = float_dot_member(sc)
                  sc%i = saved
                  if (.not. member) then
                     ok = .false.
                     return
                  end if
               end if
            end if
            sc%i = sc%i + 1
            call skip_ws(sc)
            if (.not. is_ident_start(peek(sc))) then
               ok = .false.
               return
            end if
            call eat_ident(sc)
            kind = 4
         else if (peek(sc) == '(') then
            if (.not. read_group(sc, k, depth + 1)) then
               ok = .false.
               return
            end if
            ! `.5(x)` is a float and a list. `foo(x)` and `1(x)` are calls.
            if (kind /= 5) kind = 4
         else
            exit
         end if
      end do
   end function parse_expr

   recursive function parse_base(sc, kind, depth) result(ok)
      type(scan_t), intent(inout) :: sc
      integer, intent(out) :: kind
      integer, intent(in) :: depth
      logical :: ok
      integer :: a, b
      character(len=1) :: c
      kind = 1
      ok = .false.
      call skip_ws(sc)
      c = peek(sc)
      if (c == '(') then
         ok = read_group(sc, kind, depth + 1)
         return
      end if
      if (c == '[') then
         ok = read_bracket(sc, depth + 1)
         return
      end if
      if (c == '"' .or. c == '`') then
         ok = take_text(sc)
         return
      end if
      if (blob_at(sc)) then
         ok = take_blob(sc)
         return
      end if
      if (c == '.') then
         if (sc%i < sc%n) then
            if (capnp_dec_digit(sc%s(sc%i + 1:sc%i + 1)) >= 0) then
               sc%i = sc%i + 1
               ok = consume_frac(sc)
               ! Kind 5 is a leading-dot float. `.5(x)` is not a call.
               if (ok) kind = 5
               return
            end if
         end if
         sc%i = sc%i + 1
         call skip_ws(sc)
         if (.not. is_ident_start(peek(sc))) return
         call eat_ident(sc)
         kind = 4
         ok = .true.
         return
      end if
      if (c == '-') then
         sc%i = sc%i + 1
         call skip_ws(sc)
         if (is_ident_start(peek(sc))) then
            a = sc%i
            call eat_ident(sc)
            b = sc%i - 1
            ok = span_is(sc, a, b, 'inf')
            return
         end if
         if (peek(sc) == '.' .and. sc%i < sc%n .and. &
             capnp_dec_digit(sc%s(sc%i + 1:sc%i + 1)) >= 0) then
            sc%i = sc%i + 1
            ok = consume_frac(sc)
            ! `-.5(x)` is a parse error. `-.5.e2` is too. `-.5.foo` is a member.
            if (ok) then
               kind = 5
               call skip_ws(sc)
               if (peek(sc) == '(') ok = .false.
            end if
            return
         end if
         ok = consume_number(sc)
         return
      end if
      if (is_ident_start(c)) then
         a = sc%i
         call eat_ident(sc)
         b = sc%i - 1
         if (span_is(sc, a, b, 'import') .or. span_is(sc, a, b, 'embed')) then
            call skip_ws(sc)
            if (peek(sc) == '"' .or. peek(sc) == '`') then
               ok = take_text(sc)
               kind = 4
               return
            end if
         end if
         if (span_is(sc, a, b, 'true') .or. span_is(sc, a, b, 'false') .or. &
             span_is(sc, a, b, 'void') .or. span_is(sc, a, b, 'nan') .or. &
             span_is(sc, a, b, 'inf')) then
            kind = 1
         else
            kind = 2
         end if
         ok = .true.
         return
      end if
      if (capnp_dec_digit(c) >= 0) ok = consume_number(sc)
   end function parse_base

   !> True when an empty slot is followed by `name =` in this group.
   !> The cursor stays put. A name inside a nested group does not count.
   function name_after_hole(sc) result(y)
      type(scan_t), intent(inout) :: sc
      logical :: y
      integer :: saved, depth, brackets
      logical :: esc
      character(len=1) :: c, q
      y = .false.
      saved = sc%i
      depth = 0
      brackets = 0
      q = achar(0)
      esc = .false.
      do
         if (sc%i > sc%n) exit
         c = sc%s(sc%i:sc%i)
         if (q /= achar(0)) then
            if (esc) then
               esc = .false.
            else if (c == achar(92)) then
               esc = .true.
            else if (c == q) then
               q = achar(0)
            end if
            sc%i = sc%i + 1
            cycle
         end if
         if (c == '#') then
            call skip_ws(sc)
            cycle
         end if
         if (c == '`') then
            call take_tick(sc)
            cycle
         end if
         if (c == '"') then
            q = c
            sc%i = sc%i + 1
            cycle
         end if
         if (depth == 0 .and. brackets == 0 .and. is_ident_start(c)) then
            call eat_ident(sc)
            call skip_ws(sc)
            if (peek(sc) == '=') then
               y = .true.
               exit
            end if
            cycle
         end if
         if (c == '(') then
            depth = depth + 1
         else if (c == ')') then
            if (depth == 0) exit
            depth = depth - 1
         else if (c == '[') then
            brackets = brackets + 1
         else if (c == ']' .and. brackets > 0) then
            brackets = brackets - 1
         end if
         sc%i = sc%i + 1
      end do
      sc%i = saved
   end function name_after_hole

   !> True when only commas remain before this group's ')'.
   !> The cursor stays put. `(n = 7,,)` is true. `(n = 7,, 1)` is not.
   function hole_closes(sc) result(y)
      type(scan_t), intent(in) :: sc
      logical :: y
      integer :: j
      character(len=1) :: c
      y = .false.
      j = sc%i
      do
         if (j > sc%n) return
         c = sc%s(j:j)
         if (c == ' ' .or. c == achar(9) .or. c == achar(10) .or. &
               c == achar(13) .or. c == achar(11) .or. c == achar(12)) then
            j = j + 1
         else if (c == '#') then
            do
               j = j + 1
               if (j > sc%n) return
               if (sc%s(j:j) == achar(10)) exit
            end do
         else if (c == ',') then
            j = j + 1
         else
            y = c == ')'
            return
         end if
      end do
   end function hole_closes

   recursive function read_group(sc, kind, depth, n_out, failed_out, &
         named_out) result(ok)
      type(scan_t), intent(inout) :: sc
      integer, intent(out) :: kind
      integer, intent(in) :: depth
      integer, intent(out), optional :: n_out
      logical, intent(out), optional :: failed_out, named_out
      logical :: ok
      integer :: n, one, k, at, open_at
      logical :: named, failed, item_ok, opened
      kind = 1
      ok = .false.
      if (present(n_out)) n_out = 0
      if (present(failed_out)) failed_out = .false.
      if (present(named_out)) named_out = .false.
      if (depth > 128 .or. peek(sc) /= '(') return
      open_at = sc%i
      sc%i = sc%i + 1
      call skip_ws(sc)
      if (peek(sc) == ')') then
         sc%i = sc%i + 1
         ok = .true.
         return
      end if
      n = 0
      one = 1
      named = .false.
      failed = .false.
      do
         at = sc%i
         item_ok = .true.
         ! `((,), z = 1)` is one missed slot, then z. The inner `(,)`
         ! stops on its comma, so skip that group from its '('.
         opened = peek(sc) == '('
         if (named_ahead(sc)) then
            call eat_name_eq(sc)
            named = .true.
         end if
         if (.not. parse_expr(sc, k, depth + 1)) then
            item_ok = .false.
            if (opened) sc%i = at
            if (.not. skip_item(sc)) then
               sc%i = open_at
               return
            end if
         else
            call skip_ws(sc)
            if (peek(sc) /= ',' .and. peek(sc) /= ')') then
               item_ok = .false.
               if (.not. skip_item(sc)) then
                  sc%i = open_at
                  return
               end if
            end if
         end if
         if (sc%i == at) then
            ! `(,, n = 7)` has an empty slot. A later name is still read.
            ! `(n = 7,,)` already named this group, so `((n = 7,,))` does too.
            ! `(v = 1,, [2])` keeps v. The list is not a later name.
            ! `(,)` and `(,,1)` stay one missed group.
            if (peek(sc) /= ',') then
               sc%i = open_at
               return
            end if
            if (.not. (name_after_hole(sc) .or. &
                  (named .and. hole_closes(sc)))) then
               ! `([2],,)` already has a slot, and only commas remain.
               if (.not. named) then
                  if (n == 0) then
                     sc%i = open_at
                     return
                  end if
               else
                  do
                     if (peek(sc) == ',') then
                        sc%i = sc%i + 1
                        call skip_ws(sc)
                     else if (peek(sc) == ')') then
                        exit
                     else
                        k = sc%i
                        if (.not. skip_item(sc) .or. sc%i == k) then
                           sc%i = open_at
                           return
                        end if
                     end if
                  end do
               end if
            end if
         end if
         n = n + 1
         if (n == 1 .and. item_ok) one = k
         if (.not. item_ok) failed = .true.
         call skip_ws(sc)
         if (peek(sc) == ',') then
            sc%i = sc%i + 1
            call skip_ws(sc)
            if (peek(sc) == ')') exit
            cycle
         end if
         exit
      end do
      if (peek(sc) /= ')') then
         sc%i = open_at
         return
      end if
      sc%i = sc%i + 1
      ok = .true.
      if (n == 1 .and. .not. named .and. .not. failed) then
         kind = one
      else if (n == 1 .and. .not. named) then
         kind = 3
      end if
      if (present(n_out)) n_out = n
      if (present(failed_out)) failed_out = failed
      if (present(named_out)) named_out = named
   end function read_group

   !> True when one unnamed element is itself a parenthesized value.
   !> `((v = 1,,))` unwraps to `(v = 1,,)`. `(A,,)` does not.
   !> A bracket, a quote, or a backtick deeper than 1 stays in that element.
   function sole_inner(s, open_at, n, inner) result(y)
      character(len=*), intent(in) :: s
      integer, intent(in) :: open_at, n
      integer, intent(out) :: inner
      logical :: y
      integer :: i, depth, brackets, seen, nest, k, first_at
      logical :: blank, item_paren, first_paren, esc
      character(len=1) :: c, q
      y = .false.
      inner = 0
      if (open_at < 1 .or. open_at > n) return
      if (s(open_at:open_at) /= '(') return
      i = open_at + 1
      depth = 1
      brackets = 0
      seen = 0
      blank = .true.
      item_paren = .false.
      first_paren = .false.
      first_at = 0
      q = achar(0)
      esc = .false.
      do while (i <= n .and. depth > 0)
         c = s(i:i)
         if (q /= achar(0)) then
            if (esc) then
               esc = .false.
            else if (c == achar(92) .and. q == '"') then
               esc = .true.
            else if (c == q) then
               q = achar(0)
            end if
            i = i + 1
            cycle
         end if
         if (c == '#') then
            do
               if (i > n) exit
               if (s(i:i) == achar(10)) exit
               i = i + 1
            end do
            if (i <= n) i = i + 1
            cycle
         end if
         if (c == '`') then
            i = i + 1
            do
               if (i > n) exit
               if (s(i:i) == achar(10)) exit
               if (s(i:i) == achar(13)) exit
               i = i + 1
            end do
            blank = .false.
            if (depth == 1) item_paren = .false.
            cycle
         end if
         if (c == '"') then
            q = '"'
            blank = .false.
            if (depth == 1) item_paren = .false.
            i = i + 1
            cycle
         end if
         if (depth == 1 .and. brackets == 0 .and. c == ',') then
            if (.not. blank) then
               seen = seen + 1
               if (seen == 1) first_paren = item_paren
            end if
            blank = .true.
            item_paren = .false.
            i = i + 1
            cycle
         end if
         if (c == '(') then
            if (depth == 1 .and. brackets == 0 .and. blank) then
               item_paren = .true.
               if (seen == 0) first_at = i
            end if
            depth = depth + 1
            blank = .false.
         else if (c == ')') then
            depth = depth - 1
            if (depth == 0) exit
         else if (c == '[') then
            ! `[2]` inside `(v = 1,, [2])` is still that one parenthesized item.
            brackets = brackets + 1
            blank = .false.
            if (depth == 1) item_paren = .false.
         else if (c == ']' .and. brackets > 0) then
            brackets = brackets - 1
         else if (depth == 1 .and. brackets == 0 .and. .not. span_ws(c)) then
            blank = .false.
            item_paren = .false.
         end if
         i = i + 1
      end do
      if (depth /= 0) return
      if (.not. blank) then
         seen = seen + 1
         if (seen == 1) first_paren = item_paren
      end if
      if (seen /= 1 .or. .not. first_paren .or. first_at < 1) return
      nest = 0
      k = first_at
      q = achar(0)
      esc = .false.
      do while (k <= n)
         c = s(k:k)
         if (q /= achar(0)) then
            if (esc) then
               esc = .false.
            else if (c == achar(92) .and. q == '"') then
               esc = .true.
            else if (c == q) then
               q = achar(0)
            end if
            k = k + 1
            cycle
         end if
         if (c == '#') then
            do
               if (k > n) exit
               if (s(k:k) == achar(10)) exit
               k = k + 1
            end do
            if (k <= n) k = k + 1
            cycle
         end if
         if (c == '"') then
            q = '"'
            k = k + 1
            cycle
         end if
         if (c == '`') then
            k = k + 1
            do
               if (k > n) exit
               if (s(k:k) == achar(10)) exit
               if (s(k:k) == achar(13)) exit
               k = k + 1
            end do
            cycle
         end if
         if (c == '(') then
            nest = nest + 1
         else if (c == ')') then
            nest = nest - 1
            if (nest == 0) exit
         end if
         k = k + 1
      end do
      if (nest /= 0) return
      k = k + 1
      do while (k <= i)
         c = s(k:k)
         if (c == ',' .or. c == ')') exit
         if (c == '#') then
            do
               if (k > i) exit
               if (s(k:k) == achar(10)) exit
               k = k + 1
            end do
            if (k <= i) k = k + 1
            cycle
         end if
         if (.not. span_ws(c)) return
         k = k + 1
      end do
      inner = first_at
      y = .true.
   end function sole_inner

   !> True when `name =` sits in this group, outside nested groups and lists.
   !> The cursor stays put. `(,,1, n = 8)` is true. `(,,1)` is false.
   function paren_names_field(sc) result(y)
      type(scan_t), intent(in) :: sc
      logical :: y
      integer :: j, depth, brackets, inner
      character(len=1) :: c, q
      logical :: esc
      y = .false.
      if (sc%i > sc%n) return
      if (sc%s(sc%i:sc%i) /= '(') return
      j = sc%i
      do while (sole_inner(sc%s, j, sc%n, inner))
         j = inner
      end do
      depth = 0
      brackets = 0
      q = achar(0)
      esc = .false.
      do while (j <= sc%n)
         c = sc%s(j:j)
         j = j + 1
         if (q /= achar(0)) then
            if (esc) then
               esc = .false.
            else if (c == achar(92) .and. q == '"') then
               esc = .true.
            else if (c == q) then
               q = achar(0)
            end if
            cycle
         end if
         if (c == '#') then
            do
               if (j > sc%n) exit
               if (sc%s(j:j) == achar(10)) exit
               j = j + 1
            end do
            cycle
         end if
         if (c == '"' .or. c == '`') then
            q = c
            cycle
         end if
         if (c == '[') then
            brackets = brackets + 1
            cycle
         end if
         if (c == ']' .and. brackets > 0) then
            brackets = brackets - 1
            cycle
         end if
         if (brackets > 0) cycle
         if (c == '(') then
            depth = depth + 1
            cycle
         end if
         if (c == ')') then
            depth = depth - 1
            if (depth == 0) return
            cycle
         end if
         if (depth /= 1 .or. .not. is_ident_start(c)) cycle
         do
            if (.not. (j <= sc%n)) exit
            if (.not. (is_ident_cont(sc%s(j:j)))) exit
            j = j + 1
         end do
         do while (j <= sc%n)
            c = sc%s(j:j)
            if (c /= ' ' .and. c /= achar(9) .and. c /= achar(10) .and. &
                c /= achar(13)) exit
            j = j + 1
         end do
         if (j <= sc%n) then
            if (sc%s(j:j) == '=') then
               y = .true.
               return
            end if
         end if
      end do
   end function paren_names_field

   !> 0 reads the value. 1 is 1 external constant.
   !> 2 is an unnamed tuple, or a group that did not close.
   !> 3 is a parse error. 4 is junk after an unnamed group.
   !> The cursor stays put.
   recursive function paren_fate(sc) result(fate)
      type(scan_t), intent(inout) :: sc
      integer :: fate
      integer :: mark, n, kind, inner
      logical :: was, ok, failed, named, trailed
      character(len=1) :: c
      fate = 0
      ! `((v = 1,,))` is `(v = 1,,)`. One unnamed element unwraps.
      if (sole_inner(sc%s, sc%i, sc%n, inner)) then
         mark = sc%i
         sc%i = inner
         fate = paren_fate(sc)
         sc%i = mark
         return
      end if
      mark = sc%i
      was = sc%hard
      n = 0
      kind = 1
      failed = .false.
      named = .false.
      trailed = .false.
      ok = read_group(sc, kind, 0, n, failed, named)
      if (ok) then
         call skip_ws(sc)
         c = peek(sc)
         trailed = c /= ',' .and. c /= ')' .and. c /= ']' .and. c /= achar(0)
      end if
      sc%hard = was
      sc%i = mark
      ! `(foo) junk` keeps the previous value. A named body still parses.
      if (trailed) then
         if (.not. named) fate = 4
         return
      end if
      if (.not. ok) then
         fate = 2
         return
      end if
      if (named .or. n == 0) return
      if (n > 1) then
         fate = 2
         return
      end if
      if (failed) then
         fate = 3
         return
      end if
      ! `(((foo()) junk))` is the same miss as `((foo()) junk)`.
      if (kind == 3) then
         fate = 3
         return
      end if
      if (kind == 2 .or. kind == 4) fate = 1
   end function paren_fate

   !> True when `(...)` opens on a list or on `.` and a digit.
   !> A comma outside that list means a later field, so `([1], n = 2)` is
   !> a struct. The cursor stays put.
   function paren_odd(sc) result(y)
      type(scan_t), intent(inout) :: sc
      logical :: y
      integer :: mark, opened
      character(len=1) :: c
      y = .false.
      mark = sc%i
      if (peek(sc) /= '(') return
      opened = sc%i
      sc%i = sc%i + 1
      call skip_ws(sc)
      do while (peek(sc) == '(')
         opened = sc%i
         sc%i = sc%i + 1
         call skip_ws(sc)
      end do
      c = peek(sc)
      ! `(([2], v = 1))` is a struct. The comma belongs to the inner group.
      if (c == '[') y = .not. paren_slot_comma(sc, opened)
      if (c == '.' .and. sc%i < sc%n) then
         if (sc%s(sc%i + 1:sc%i + 1) >= '0' .and. sc%s(sc%i + 1:sc%i + 1) <= '9') &
            y = .true.
      end if
      sc%i = mark
   end function paren_odd

   !> `(,)` and `((,))` are one empty slot. `(,,)` and `(, v = 1)` are not.
   !> The cursor stays put.
   function single_empty_slot(sc) result(y)
      type(scan_t), intent(in) :: sc
      logical :: y
      y = .false.
      if (peek(sc) /= '(') return
      y = lone_comma(sc%s, sc%i, sc%n)
   end function single_empty_slot

   recursive function lone_comma(s, open_at, n) result(y)
      character(len=*), intent(in) :: s
      integer, intent(in) :: open_at, n
      logical :: y
      integer :: j, depth, i, commas, count, fa, fb, item_a
      logical :: cur_blank, last_blank
      character(len=1) :: c
      y = .false.
      if (open_at < 1 .or. open_at > n) return
      if (s(open_at:open_at) /= '(') return
      depth = 0
      j = open_at
      do while (j <= n)
         c = s(j:j)
         if (c == '#') then
            do
               if (j > n) exit
               if (s(j:j) == achar(10)) exit
               j = j + 1
            end do
            cycle
         end if
         if (c == '"' .or. c == '`') return
         if (c == '(') then
            depth = depth + 1
         else if (c == ')') then
            depth = depth - 1
            if (depth == 0) exit
         end if
         j = j + 1
      end do
      if (depth /= 0) return
      commas = 0
      count = 0
      fa = open_at + 1
      fb = j - 1
      item_a = open_at + 1
      cur_blank = .true.
      last_blank = .true.
      depth = 0
      i = open_at + 1
      do while (i < j)
         c = s(i:i)
         if (c == '#') then
            do
               if (i >= j) exit
               if (s(i:i) == achar(10)) exit
               i = i + 1
            end do
            cycle
         end if
         if (c == '(') then
            depth = depth + 1
            if (depth == 1) cur_blank = .false.
         else if (c == ')') then
            if (depth > 0) depth = depth - 1
         else if (depth == 0 .and. c == ',') then
            commas = commas + 1
            count = count + 1
            if (count == 1) then
               fa = item_a
               fb = i - 1
            end if
            last_blank = cur_blank
            cur_blank = .true.
            item_a = i + 1
         else if (depth == 0 .and. .not. span_ws(c)) then
            cur_blank = .false.
         end if
         i = i + 1
      end do
      count = count + 1
      if (count == 1) then
         fa = item_a
         fb = j - 1
      end if
      last_blank = cur_blank
      if (count > 1 .and. last_blank .and. commas > 0) count = count - 1
      if (count /= 1) return
      if (span_blank(s, fa, fb)) then
         y = commas > 0
         return
      end if
      y = wrapped_lone(s, fa, fb, n)
   end function lone_comma

   recursive function wrapped_lone(s, a, b, n) result(y)
      character(len=*), intent(in) :: s
      integer, intent(in) :: a, b, n
      logical :: y
      integer :: i, j, depth, k
      character(len=1) :: c
      y = .false.
      i = a
      j = b
      call trim_span(s, i, j)
      if (i > j) return
      if (s(i:i) /= '(') return
      depth = 0
      k = i
      do while (k <= j)
         c = s(k:k)
         if (c == '#') then
            do
               if (k > j) exit
               if (s(k:k) == achar(10)) exit
               k = k + 1
            end do
            cycle
         end if
         if (c == '"' .or. c == '`') return
         if (c == '(') then
            depth = depth + 1
         else if (c == ')') then
            depth = depth - 1
            if (depth == 0) exit
         end if
         k = k + 1
      end do
      if (k /= j) return
      y = lone_comma(s, i, n)
   end function wrapped_lone

   subroutine trim_span(s, a, b)
      character(len=*), intent(in) :: s
      integer, intent(inout) :: a, b
      do while (a <= b)
         if (s(a:a) == '#') then
            do
               if (a > b) exit
               if (s(a:a) == achar(10)) exit
               a = a + 1
            end do
         else if (.not. span_ws(s(a:a))) then
            exit
         end if
         if (a <= b) a = a + 1
      end do
      do while (b >= a)
         if (.not. span_ws(s(b:b))) exit
         b = b - 1
      end do
   end subroutine trim_span

   function span_blank(s, a, b) result(y)
      character(len=*), intent(in) :: s
      integer, intent(in) :: a, b
      logical :: y
      integer :: i, j
      i = a
      j = b
      call trim_span(s, i, j)
      y = i > j
   end function span_blank

   function span_ws(c) result(y)
      character(len=1), intent(in) :: c
      logical :: y
      y = c == ' ' .or. c == achar(9) .or. c == achar(10) .or. &
         c == achar(13) .or. c == achar(11) .or. c == achar(12)
   end function span_ws

   !> True when the group at mark has a comma outside brackets.
   !> `([1, 2])` is 1 list. `([1], n = 2)` has a later field.
   function paren_slot_comma(sc, mark) result(y)
      type(scan_t), intent(inout) :: sc
      integer, intent(in) :: mark
      logical :: y
      integer :: depth, brackets, saved
      logical :: esc
      character(len=1) :: c, q
      y = .false.
      saved = sc%i
      sc%i = mark
      depth = 0
      brackets = 0
      q = achar(0)
      esc = .false.
      do
         if (sc%i > sc%n) exit
         c = sc%s(sc%i:sc%i)
         if (q /= achar(0)) then
            if (esc) then
               esc = .false.
            else if (c == achar(92)) then
               esc = .true.
            else if (c == q) then
               q = achar(0)
            end if
            sc%i = sc%i + 1
            cycle
         end if
         if (c == '#') then
            call skip_ws(sc)
            cycle
         end if
         if (c == '`') then
            call take_tick(sc)
            cycle
         end if
         if (c == '"') then
            q = c
            sc%i = sc%i + 1
            cycle
         end if
         if (c == '(') then
            depth = depth + 1
         else if (c == ')') then
            depth = depth - 1
            if (depth == 0) exit
         else if (c == '[') then
            brackets = brackets + 1
         else if (c == ']' .and. brackets > 0) then
            brackets = brackets - 1
         else if (c == ',' .and. depth == 1 .and. brackets == 0) then
            y = .true.
            exit
         end if
         sc%i = sc%i + 1
      end do
      sc%i = saved
   end function paren_slot_comma

   !> `.e2` at the cursor is the exponent of one float. `.ex` is a member.
   function bare_dot_exp(sc) result(y)
      type(scan_t), intent(in) :: sc
      logical :: y
      integer :: j
      character(len=1) :: c
      y = .false.
      j = sc%i + 1
      if (j > sc%n) return
      c = sc%s(j:j)
      if (c /= 'e' .and. c /= 'E') return
      j = j + 1
      if (j <= sc%n) then
         c = sc%s(j:j)
         if (c == '+' .or. c == '-') j = j + 1
      end if
      do while (j <= sc%n)
         c = sc%s(j:j)
         if (c < '0' .or. c > '9') exit
         j = j + 1
      end do
      if (j > sc%n) then
         y = .true.
         return
      end if
      c = sc%s(j:j)
      y = .not. (is_ident_start(c) .or. c == '.')
   end function bare_dot_exp

   !> True when a decimal is followed by `.name` and a separator.
   !> `1.5` is a float. The cursor stays put.
   function number_member(sc) result(y)
      type(scan_t), intent(inout) :: sc
      logical :: y
      integer :: mark, a, digits_end
      character(len=1) :: c
      y = .false.
      mark = sc%i
      call skip_ws(sc)
      c = peek(sc)
      if (c < '0' .or. c > '9') then
         sc%i = mark
         return
      end if
      a = sc%i
      do while (capnp_dec_digit(peek(sc)) >= 0)
         sc%i = sc%i + 1
      end do
      digits_end = sc%i
      ! `08` is the token 0. `.foo` is not a member of that token.
      if (sc%i > a + 1) then
         if (sc%s(a:a) == '0' .and. (sc%s(a + 1:a + 1) == '8' .or. &
             sc%s(a + 1:a + 1) == '9')) then
            sc%i = mark
            return
         end if
      end if
      call skip_ws(sc)
      if (peek(sc) /= '.') then
         sc%i = mark
         return
      end if
      if (sc%i < sc%n) then
         c = sc%s(sc%i + 1:sc%i + 1)
         ! `1.5` and `1.e2` are floats. `1.foo` is a member.
         if ((c >= '0' .and. c <= '9') .or. c == 'e' .or. c == 'E') then
            sc%i = mark
            return
         end if
         ! `1.e2` is one float. A space before the dot is still a member.
         if (sc%i == digits_end .and. bare_dot_exp(sc)) then
            sc%i = mark
            return
         end if
      end if
      sc%i = sc%i + 1
      call skip_ws(sc)
      if (.not. is_ident_start(peek(sc))) then
         sc%i = mark
         return
      end if
      call eat_ident(sc)
      call skip_ws(sc)
      c = peek(sc)
      y = c == ',' .or. c == ')' .or. c == ']' .or. c == achar(0)
      sc%i = mark
   end function number_member

   recursive function read_bracket(sc, depth) result(ok)
      type(scan_t), intent(inout) :: sc
      integer, intent(in) :: depth
      logical :: ok
      integer :: k, at
      ok = .false.
      if (depth > 128 .or. peek(sc) /= '[') return
      sc%i = sc%i + 1
      call skip_ws(sc)
      if (peek(sc) == ']') then
         sc%i = sc%i + 1
         ok = .true.
         return
      end if
      do
         at = sc%i
         if (.not. parse_expr(sc, k, depth + 1)) then
            if (.not. skip_item(sc)) return
         else
            call skip_ws(sc)
            if (peek(sc) /= ',' .and. peek(sc) /= ']') then
               if (.not. skip_item(sc)) return
            end if
         end if
         if (sc%i == at) return
         call skip_ws(sc)
         if (peek(sc) == ',') then
            sc%i = sc%i + 1
            call skip_ws(sc)
            if (peek(sc) == ']') exit
            cycle
         end if
         exit
      end do
      if (peek(sc) /= ']') return
      sc%i = sc%i + 1
      ok = .true.
   end function read_bracket

   function named_ahead(sc) result(y)
      type(scan_t), intent(inout) :: sc
      logical :: y
      integer :: mark
      y = .false.
      mark = sc%i
      call skip_ws(sc)
      if (.not. is_ident_start(peek(sc))) then
         sc%i = mark
         return
      end if
      call eat_ident(sc)
      call skip_ws(sc)
      y = peek(sc) == '='
      sc%i = mark
   end function named_ahead

   subroutine eat_name_eq(sc)
      type(scan_t), intent(inout) :: sc
      call skip_ws(sc)
      call eat_ident(sc)
      call skip_ws(sc)
      if (peek(sc) == '=') sc%i = sc%i + 1
   end subroutine eat_name_eq

   subroutine eat_ident(sc)
      type(scan_t), intent(inout) :: sc
      sc%i = sc%i + 1
      do while (is_ident_cont(peek(sc)))
         sc%i = sc%i + 1
      end do
   end subroutine eat_ident

   function span_is(sc, a, b, word) result(y)
      type(scan_t), intent(in) :: sc
      integer, intent(in) :: a, b
      character(len=*), intent(in) :: word
      logical :: y
      y = b >= a .and. b - a + 1 == len(word)
      if (y) y = sc%s(a:b) == word
   end function span_is

   function consume_number(sc) result(ok)
      type(scan_t), intent(inout) :: sc
      logical :: ok
      ok = .false.
      if (sc%i < sc%n) then
         if (sc%s(sc%i:sc%i) == '0' .and. (sc%s(sc%i + 1:sc%i + 1) == 'x' .or. &
             sc%s(sc%i + 1:sc%i + 1) == 'X')) then
            if (sc%i + 2 <= sc%n) then
               if (sc%s(sc%i + 2:sc%i + 2) == '"') return
            end if
            sc%i = sc%i + 2
            if (capnp_hex_digit(peek(sc)) < 0) return
            do while (capnp_hex_digit(peek(sc)) >= 0)
               sc%i = sc%i + 1
            end do
            ok = .true.
            return
         end if
      end if
      if (capnp_dec_digit(peek(sc)) < 0) return
      ! `08` is the integer token 0. The 8 is a second token, not part of a call.
      if (peek(sc) == '0') then
         sc%i = sc%i + 1
         do while (capnp_oct_digit(peek(sc)) >= 0)
            sc%i = sc%i + 1
         end do
         if (capnp_dec_digit(peek(sc)) >= 0) then
            ok = .true.
            return
         end if
      else
         do while (capnp_dec_digit(peek(sc)) >= 0)
            sc%i = sc%i + 1
         end do
      end if
      if (peek(sc) == '.') then
         ! `1.e2` is one float. The exponent may follow the dot directly.
         ! `1.` is one float. `1.foo` is not that token.
         if (sc%i < sc%n) then
            if (capnp_dec_digit(sc%s(sc%i + 1:sc%i + 1)) >= 0 .or. &
                sc%s(sc%i + 1:sc%i + 1) == 'e' .or. &
                sc%s(sc%i + 1:sc%i + 1) == 'E') then
               sc%i = sc%i + 1
               do while (capnp_dec_digit(peek(sc)) >= 0)
                  sc%i = sc%i + 1
               end do
            else if (.not. is_ident_start(sc%s(sc%i + 1:sc%i + 1)) .and. &
                     sc%s(sc%i + 1:sc%i + 1) /= '.') then
               sc%i = sc%i + 1
            end if
         else
            sc%i = sc%i + 1
         end if
      end if
      if (peek(sc) == 'e' .or. peek(sc) == 'E') call consume_exp(sc)
      ok = .true.
   end function consume_number

   function consume_frac(sc) result(ok)
      type(scan_t), intent(inout) :: sc
      logical :: ok
      ok = .false.
      if (capnp_dec_digit(peek(sc)) < 0) return
      do while (capnp_dec_digit(peek(sc)) >= 0)
         sc%i = sc%i + 1
      end do
      if (peek(sc) == 'e' .or. peek(sc) == 'E') call consume_exp(sc)
      ok = .true.
   end function consume_frac

   subroutine consume_exp(sc)
      type(scan_t), intent(inout) :: sc
      sc%i = sc%i + 1
      if (peek(sc) == '+' .or. peek(sc) == '-') sc%i = sc%i + 1
      do while (capnp_dec_digit(peek(sc)) >= 0)
         sc%i = sc%i + 1
      end do
   end subroutine consume_exp

   function take_text(sc) result(ok)
      type(scan_t), intent(inout) :: sc
      logical :: ok
      character(len=1) :: q, c
      ok = .false.
      q = peek(sc)
      if (q /= '"' .and. q /= '`') return
      sc%i = sc%i + 1
      if (q == '`') then
         do
            if (sc%i > sc%n) then
               ok = .true.
               return
            end if
            c = peek(sc)
            if (c == achar(10) .or. c == achar(13)) then
               ok = .true.
               return
            end if
            sc%i = sc%i + 1
         end do
      end if
      do
         if (sc%i > sc%n) return
         c = peek(sc)
         sc%i = sc%i + 1
         if (c == '"') then
            ok = .true.
            return
         end if
         if (c == achar(10)) return
         if (c == achar(92)) then
            if (sc%i > sc%n) return
            sc%i = sc%i + 1
         end if
      end do
   end function take_text

   function take_blob(sc) result(ok)
      type(scan_t), intent(inout) :: sc
      logical :: ok
      ok = .false.
      if (.not. blob_at(sc)) return
      sc%i = sc%i + 3
      do
         if (sc%i > sc%n) return
         if (peek(sc) == '"') then
            sc%i = sc%i + 1
            ok = .true.
            return
         end if
         sc%i = sc%i + 1
      end do
   end function take_blob

   function skip_item(sc) result(ok)
      type(scan_t), intent(inout) :: sc
      logical :: ok
      integer :: nest
      character(len=1) :: c
      ok = .false.
      nest = 0
      do
         if (sc%i > sc%n) return
         c = peek(sc)
         if (c == ' ' .or. c == achar(9) .or. c == achar(10) .or. c == achar(13) .or. &
             c == '#' .or. c == achar(11) .or. c == achar(12)) then
            call skip_ws(sc)
            cycle
         end if
         if (nest == 0 .and. (c == ',' .or. c == ')' .or. c == ']')) then
            ok = .true.
            return
         end if
         if (c == '"') then
            if (.not. take_text(sc)) return
         else if (c == '`') then
            if (.not. take_text(sc)) return
         else if (c == '(' .or. c == '[') then
            nest = nest + 1
            sc%i = sc%i + 1
         else if (c == ')' .or. c == ']') then
            if (nest == 0) then
               ok = .true.
               return
            end if
            nest = nest - 1
            sc%i = sc%i + 1
         else
            sc%i = sc%i + 1
         end if
      end do
   end function skip_item

   function blob_at(sc) result(y)
      type(scan_t), intent(in) :: sc
      logical :: y
      y = .false.
      if (sc%i + 2 > sc%n) return
      y = sc%s(sc%i:sc%i + 2) == '0x"'
   end function blob_at

   !> A primary followed by `(` or `.` is an external application.
   !> `+(1)` and `-(1)` are parse errors, not applications.
   function applied_value(sc) result(y)
      type(scan_t), intent(inout) :: sc
      logical :: y, was
      integer :: mark, err
      character(len=1) :: c
      character(len=:), allocatable :: tok
      y = .false.
      mark = sc%i
      was = sc%hard
      call skip_ws(sc)
      c = peek(sc)
      ! `@4 (x)` is not an application. The next field stays.
      if (sigil_char(c)) then
         sc%i = mark
         return
      end if
      ! `+1(x)` is not an application. `+(1)` is not one either.
      if (c == '+') then
         sc%i = mark
         return
      end if
      if (c == '-') then
         ! `-1(x)` and `-inf(x)` are applications. `-(1)` and `-08(x)` are not.
         sc%i = sc%i + 1
         call skip_ws(sc)
         c = peek(sc)
         if (inf_word(sc, c)) then
            sc%i = sc%i + 3
            call skip_ws(sc)
            if (peek(sc) == '(' .or. peek(sc) == '.') y = closed_suffix(sc)
         else if (c == '(') then
            y = .false.
         else if (capnp_dec_digit(c) >= 0) then
            call scan_number(sc, err)
            if (.not. sc%hard) then
               call skip_ws(sc)
               c = peek(sc)
               if (c == '(' .or. c == '.') y = closed_suffix(sc)
            end if
         end if
         sc%hard = was
         sc%i = mark
         return
      end if
      if (capnp_dec_digit(peek(sc)) >= 0 .and. .not. blob_at(sc)) then
         call read_numeric(sc, tok, err)
         if (.not. sc%hard) then
            call skip_ws(sc)
            c = peek(sc)
            if (c == '(' .or. c == '.') y = closed_suffix(sc)
         end if
         sc%hard = was
         sc%i = mark
         return
      end if
      if (c == '.') then
         ! `.5.foo` is a member. `..foo`, `.(x)`, and `.5(x)` are not.
         y = float_dot_member(sc)
         sc%hard = was
         sc%i = mark
         return
      end if
      call consume_primary(sc)
      call skip_ws(sc)
      c = peek(sc)
      if (c == '.' .or. c == '(') y = closed_suffix(sc)
      sc%hard = was
      sc%i = mark
   end function applied_value

   !> `.5.foo` is a member. `.5.e2`, `..foo`, `.(x)`, and `.5(x)` are not.
   function float_dot_member(sc) result(y)
      type(scan_t), intent(in) :: sc
      logical :: y
      integer :: j, k
      character(len=1) :: c
      y = .false.
      j = sc%i
      ! `-.5.foo` is a member. `-.5.e2` is the exponent of that float.
      if (j <= sc%n) then
         if (sc%s(j:j) == '-') then
            j = j + 1
            do while (j <= sc%n)
               c = sc%s(j:j)
               if (c /= ' ' .and. c /= achar(9) .and. c /= achar(10) .and. &
                   c /= achar(13)) exit
               j = j + 1
            end do
         end if
      end if
      if (j > sc%n) return
      if (sc%s(j:j) /= '.') return
      j = j + 1
      if (j > sc%n) return
      if (sc%s(j:j) < '0' .or. sc%s(j:j) > '9') return
      do while (j <= sc%n)
         c = sc%s(j:j)
         if (c < '0' .or. c > '9') exit
         j = j + 1
      end do
      if (j <= sc%n) then
         if (sc%s(j:j) == 'e' .or. sc%s(j:j) == 'E') then
            j = j + 1
            if (j <= sc%n) then
               if (sc%s(j:j) == '+' .or. sc%s(j:j) == '-') j = j + 1
            end if
            do while (j <= sc%n)
               c = sc%s(j:j)
               if (c < '0' .or. c > '9') exit
               j = j + 1
            end do
         end if
      end if
      if (j > sc%n) return
      if (sc%s(j:j) /= '.') return
      k = j + 1
      if (k <= sc%n) then
         if (sc%s(k:k) == 'e' .or. sc%s(k:k) == 'E') then
            k = k + 1
            if (k <= sc%n) then
               if (sc%s(k:k) == '+' .or. sc%s(k:k) == '-') k = k + 1
            end if
            do while (k <= sc%n)
               c = sc%s(k:k)
               if (c < '0' .or. c > '9') exit
               k = k + 1
            end do
            if (k > sc%n) return
            c = sc%s(k:k)
            if (.not. (is_ident_start(c) .or. c == '.')) return
         end if
      end if
      j = j + 1
      if (j <= sc%n) y = is_ident_start(sc%s(j:j))
   end function float_dot_member

   !> A value token that capnp 1.4.0 rejects before it prints.
   function hard_value(sc) result(y)
      type(scan_t), intent(in) :: sc
      logical :: y
      integer :: j, a
      character(len=1) :: c
      y = .false.
      j = sc%i
      do while (j <= sc%n)
         c = sc%s(j:j)
         if (c /= ' ' .and. c /= achar(9) .and. c /= achar(10) .and. c /= achar(13)) exit
         j = j + 1
      end do
      if (j > sc%n) return
      c = sc%s(j:j)
      if (c == "'" .or. c == '{' .or. c == '}' .or. c == ';' .or. c == achar(92)) then
         y = .true.
         return
      end if
      if (j < sc%n) then
         if (sc%s(j:j + 1) == '0x' .or. sc%s(j:j + 1) == '0X') then
            ! `0x"..."` is a blob. `0x` and `0xG` are not tokens.
            if (j + 2 > sc%n) then
               y = .true.
               return
            end if
            if (sc%s(j + 2:j + 2) /= '"') then
               if (capnp_hex_digit(sc%s(j + 2:j + 2)) < 0) then
                  y = .true.
                  return
               end if
            end if
         end if
      end if
      if (.not. is_ident_start(c)) return
      a = j
      j = j + 1
      do while (j <= sc%n)
         if (.not. is_ident_cont(sc%s(j:j))) exit
         j = j + 1
      end do
      if (literal_name(sc%s(a:j - 1))) return
      ! `foo junk` is a parse error. A finished `foo` is an external name.
      do while (j <= sc%n)
         c = sc%s(j:j)
         if (c /= ' ' .and. c /= achar(9) .and. c /= achar(10) .and. c /= achar(13)) exit
         j = j + 1
      end do
      if (j > sc%n) then
         y = .true.
         return
      end if
      c = sc%s(j:j)
      y = c == ',' .or. c == ')' .or. c == ']'
   end function hard_value

   !> True when `(` ... `)` is followed by a comma, a closer, or the end.
   !> The cursor is put back. A union arm is not asked.
   function group_kept(sc) result(y)
      type(scan_t), intent(inout) :: sc
      logical :: y
      integer :: mark
      logical :: was
      character(len=1) :: c
      y = .true.
      mark = sc%i
      was = sc%hard
      call take_paren_group(sc)
      if (sc%hard) then
         sc%hard = was
         sc%i = mark
         return
      end if
      call skip_ws(sc)
      c = peek(sc)
      y = c == ',' .or. c == ')' .or. c == ']' .or. c == achar(0)
      sc%hard = was
      sc%i = mark
   end function group_kept

   !> Store a finished list. Junk after `]` leaves the previous pointer.
   subroutine publish_list(sc, parent, slot, lst, err)
      type(scan_t), intent(inout) :: sc
      type(capnp_ptr_t), intent(in) :: parent, lst
      integer, intent(in) :: slot
      integer, intent(out) :: err
      err = CAPNP_OK
      call skip_ws(sc)
      if (peek(sc) == '.' .and. member_closed(sc)) then
         sc%hard = .true.
         err = CAPNP_ERR_ARG
         return
      end if
      if (.not. value_closed(sc)) then
         err = CAPNP_ERR_ARG
         return
      end if
      call capnp_setp(parent, slot, lst, err)
      if (err == CAPNP_OK) sc%wrote = .true.
   end subroutine publish_list

   !> Junk after a finished pointer value unsets that pointer.
   !> clear is false when this list was not published, so the previous
   !> pointer stays. A member is still fatal.
   subroutine drop_trailing(sc, p, slot, err, clear)
      type(scan_t), intent(inout) :: sc
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: slot
      integer, intent(out) :: err
      logical, intent(in), optional :: clear
      logical :: do_clear
      err = CAPNP_OK
      do_clear = .true.
      if (present(clear)) do_clear = clear
      call skip_ws(sc)
      if (peek(sc) == '.' .and. member_closed(sc)) then
         sc%hard = .true.
         err = CAPNP_ERR_ARG
         return
      end if
      if (value_closed(sc)) return
      if (do_clear) then
         call capnp_setp(p, slot, capnp_ptr_t(), err)
         sc%wrote = .false.
      end if
      if (err == CAPNP_OK) err = CAPNP_ERR_ARG
   end subroutine drop_trailing

   !> One parenthesized token. A ) inside a " string, a ` line, or a
   !> # comment stays in the group. capnp 1.4.0 lexes that group as 1 token.
   subroutine take_paren_group(sc)
      type(scan_t), intent(inout) :: sc
      integer :: nest
      character(len=1) :: c
      nest = 0
      do
         if (sc%i > sc%n) then
            sc%hard = .true.
            return
         end if
         c = sc%s(sc%i:sc%i)
         if (c == ' ' .or. c == achar(9) .or. c == achar(10) .or. &
             c == achar(11) .or. c == achar(12) .or. c == achar(13) .or. &
             c == '#') then
            call skip_ws(sc)
            cycle
         end if
         if (c == '"') then
            call take_dquote(sc)
            if (sc%hard) return
            cycle
         end if
         if (c == '`') then
            call take_tick(sc)
            cycle
         end if
         ! A byte that is not a Cap'n Proto token. capnp 1.4.0 prints nothing.
         if (.not. token_byte(c)) then
            sc%hard = .true.
            return
         end if
         sc%i = sc%i + 1
         if (c == '(') then
            nest = nest + 1
         else if (c == ')') then
            nest = nest - 1
            if (nest == 0) return
         end if
      end do
   end subroutine take_paren_group

   !> A double-quoted token. A raw newline is not a string. capnp 1.4.0
   !> rejects that token before it prints.
   subroutine take_dquote(sc)
      type(scan_t), intent(inout) :: sc
      character(len=1) :: c
      sc%i = sc%i + 1
      do
         if (sc%i > sc%n) then
            sc%hard = .true.
            return
         end if
         c = sc%s(sc%i:sc%i)
         if (c == achar(10)) then
            sc%hard = .true.
            return
         end if
         sc%i = sc%i + 1
         if (c == '"') return
         if (c == achar(92)) then
            if (sc%i > sc%n) then
               sc%hard = .true.
               return
            end if
            if (sc%s(sc%i:sc%i) == achar(10)) then
               sc%hard = .true.
               return
            end if
            sc%i = sc%i + 1
         end if
      end do
   end subroutine take_dquote

   !> A backtick token runs to the end of the line. A ) on that line stays
   !> inside the token.
   subroutine take_tick(sc)
      type(scan_t), intent(inout) :: sc
      character(len=1) :: c
      sc%i = sc%i + 1
      do
         if (sc%i > sc%n) return
         c = sc%s(sc%i:sc%i)
         if (c == achar(10) .or. c == achar(13)) return
         sc%i = sc%i + 1
      end do
   end subroutine take_tick

   !> A parenthesized group here is a parse error, so the next field stays.
   !> An external call is rejected earlier.
   subroutine skip_to_delim(sc)
      type(scan_t), intent(inout) :: sc
      integer :: depth, mark
      character(len=1) :: c, q
      logical :: esc
      depth = 0
      esc = .false.
      q = achar(0)
      mark = sc%i
      do
         if (sc%i > sc%n) then
            ! An open quote is not a token. capnp 1.4.0 prints nothing.
            if (q /= achar(0)) sc%hard = .true.
            call drop_skipped_lists(sc, mark)
            return
         end if
         c = sc%s(sc%i:sc%i)
         if (q /= achar(0)) then
            if (esc) then
               esc = .false.
            else if (c == achar(92)) then
               esc = .true.
            else if (c == q) then
               q = achar(0)
            end if
            sc%i = sc%i + 1
            cycle
         end if
         ! A comment or a backtick hides brackets the way the 1.4.0 lexer does.
         if (c == '#') then
            call skip_ws(sc)
            cycle
         end if
         if (c == '`') then
            call take_tick(sc)
            cycle
         end if
         if (depth == 0 .and. (c == ',' .or. c == ')' .or. c == ']')) then
            call drop_skipped_lists(sc, mark)
            return
         end if
         ! `{`, `}`, `;`, `\`, and `'` are not expression tokens.
         if (c == '{' .or. c == '}' .or. c == ';' .or. c == achar(92) .or. &
             c == "'") then
            sc%hard = .true.
            call drop_skipped_lists(sc, mark)
            return
         end if
         if (depth == 0 .and. c == '(') then
            call take_paren_group(sc)
            if (sc%hard) then
               call drop_skipped_lists(sc, mark)
               return
            end if
            call skip_ws(sc)
            ! `-(1) (x)` is a parse error. The next field stays.
            cycle
         end if
         if (c == '"') then
            q = c
         else if (c == '[') then
            depth = depth + 1
         else if (c == ']' .and. depth > 0) then
            depth = depth - 1
         else if (c == '(') then
            depth = depth + 1
         else if (c == ')' .and. depth > 0) then
            depth = depth - 1
         end if
         sc%i = sc%i + 1
      end do
   end subroutine skip_to_delim

   !> A bracket inside skipped junk is not a list value.
   subroutine drop_skipped_lists(sc, mark)
      type(scan_t), intent(inout) :: sc
      integer, intent(in) :: mark
      do while (sc%list_next <= sc%list_n)
         if (sc%list_at(sc%list_next) < mark) return
         if (sc%list_at(sc%list_next) >= sc%i) return
         sc%list_next = sc%list_next + 1
      end do
   end subroutine drop_skipped_lists

   !> Integer alternative from the 1.4.0 lexer. A following dot, underscore, or name is not this token.
   function take_integer_token(sc) result(y)
      type(scan_t), intent(inout) :: sc
      logical :: y
      integer :: a
      character(len=1) :: c
      y = .false.
      a = sc%i
      c = peek(sc)
      if (c == '0') then
         sc%i = sc%i + 1
         do while (capnp_oct_digit(peek(sc)) >= 0)
            sc%i = sc%i + 1
         end do
      else if (c >= '1' .and. c <= '9') then
         do while (capnp_dec_digit(peek(sc)) >= 0)
            sc%i = sc%i + 1
         end do
      else
         return
      end if
      c = peek(sc)
      if (c == '.' .or. c == '_' .or. is_ident_start(c)) then
         sc%i = a
         return
      end if
      y = .true.
   end function take_integer_token

   !> `.name` with only a separator after it is an external constant.
   function member_closed(sc) result(y)
      type(scan_t), intent(inout) :: sc
      logical :: y
      integer :: mark
      character(len=1) :: c
      mark = sc%i
      y = .false.
      if (peek(sc) /= '.') return
      sc%i = sc%i + 1
      call skip_ws(sc)
      if (.not. is_ident_start(peek(sc))) then
         sc%i = mark
         return
      end if
      sc%i = sc%i + 1
      do while (is_ident_cont(peek(sc)))
         sc%i = sc%i + 1
      end do
      call skip_ws(sc)
      c = peek(sc)
      y = c == ',' .or. c == ')' .or. c == ']' .or. c == achar(0)
      sc%i = mark
   end function member_closed

   !> True when a scalar can be stored. 1 trailing comma closes that value.
   !> Junk after the closing parenthesis leaves the scalar unset.
   function scalar_ready(sc, parens) result(y)
      type(scan_t), intent(inout) :: sc
      integer, intent(in) :: parens
      logical :: y
      y = .false.
      call skip_ws(sc)
      if (parens <= 0) then
         y = value_closed(sc)
         return
      end if
      y = paren_stores(sc, parens)
   end function scalar_ready

   !> True when `.name` is the next suffix.
   function take_member(sc) result(y)
      type(scan_t), intent(inout) :: sc
      logical :: y
      y = .false.
      if (peek(sc) /= '.') return
      sc%i = sc%i + 1
      call skip_ws(sc)
      if (.not. is_ident_start(peek(sc))) return
      sc%i = sc%i + 1
      do while (is_ident_cont(peek(sc)))
         sc%i = sc%i + 1
      end do
      y = .true.
   end function take_member

   !> True when the parenthesized scalar is stored.
   !> A finished `.name` or call sets hard. Junk stays unset.
   function paren_stores(sc, parens) result(y)
      type(scan_t), intent(inout) :: sc
      integer, intent(in) :: parens
      logical :: y
      integer :: mark, nest, after
      logical :: suffix, closed
      character(len=1) :: c
      y = .false.
      mark = sc%i
      nest = parens
      suffix = .false.
      closed = .true.
      do
         call skip_ws(sc)
         c = peek(sc)
         if (c == '.') then
            if (.not. take_member(sc)) then
               closed = .false.
               exit
            end if
            suffix = .true.
         else if (c == '(') then
            call take_paren_group(sc)
            if (sc%hard) return
            suffix = .true.
         else if (c == ',' .and. nest > 0) then
            sc%i = sc%i + 1
            call skip_ws(sc)
            if (peek(sc) /= ')') then
               closed = .false.
               exit
            end if
         else if (c == ')' .and. nest > 0) then
            sc%i = sc%i + 1
            nest = nest - 1
         else
            exit
         end if
      end do
      if (sc%hard) return
      if (.not. closed .or. nest /= 0) then
         sc%i = mark
         call release_parens(sc, parens)
         return
      end if
      after = sc%i
      call skip_ws(sc)
      c = peek(sc)
      if (c == ',' .or. c == ')' .or. c == ']' .or. c == achar(0)) then
         if (suffix) then
            sc%hard = .true.
            return
         end if
         sc%i = mark
         y = .true.
         return
      end if
      sc%i = after
      call skip_to_delim(sc)
   end function paren_stores

   !> True when each open parenthesis has an optional trailing comma and a ).
   function match_paren_tail(sc, parens) result(y)
      type(scan_t), intent(inout) :: sc
      integer, intent(in) :: parens
      logical :: y
      integer :: mark, k
      mark = sc%i
      y = .true.
      do k = 1, parens
         call skip_ws(sc)
         if (peek(sc) == ',') then
            sc%i = sc%i + 1
            call skip_ws(sc)
            if (peek(sc) /= ')') then
               y = .false.
               sc%i = mark
               return
            end if
         end if
         if (peek(sc) /= ')') then
            y = .false.
            sc%i = mark
            return
         end if
         sc%i = sc%i + 1
      end do
   end function match_paren_tail

   !> A failed parenthesized token still ends at its close.
   subroutine release_parens(sc, parens)
      type(scan_t), intent(inout) :: sc
      integer, intent(in) :: parens
      integer :: mark
      character(len=1) :: c
      if (parens <= 0 .or. sc%hard) return
      call finish_open_parens(sc, parens)
      if (sc%hard) return
      call skip_ws(sc)
      c = peek(sc)
      ! `(1) (x)` is an application when a separator follows the group.
      if (c == '(') then
         mark = sc%i
         if (closed_suffix(sc)) then
            sc%hard = .true.
            return
         end if
         sc%i = mark
         c = '('
      end if
      if (c /= ',' .and. c /= ')' .and. c /= ']' .and. c /= achar(0)) then
         call skip_to_delim(sc)
      end if
   end subroutine release_parens

   !> Consume `parens` closes. A ) inside a string or a comment stays put.
   subroutine finish_open_parens(sc, parens)
      type(scan_t), intent(inout) :: sc
      integer, intent(in) :: parens
      integer :: nest
      character(len=1) :: c
      nest = parens
      do
         if (sc%i > sc%n) then
            sc%hard = .true.
            return
         end if
         c = peek(sc)
         if (c == ' ' .or. c == achar(9) .or. c == achar(10) .or. &
             c == achar(11) .or. c == achar(12) .or. c == achar(13) .or. &
             c == '#') then
            call skip_ws(sc)
            cycle
         end if
         if (c == '"') then
            call take_dquote(sc)
            if (sc%hard) return
            cycle
         end if
         if (c == '`') then
            call take_tick(sc)
            cycle
         end if
         ! A byte that is not a Cap'n Proto token. capnp 1.4.0 prints nothing.
         if (.not. token_byte(c)) then
            sc%hard = .true.
            return
         end if
         sc%i = sc%i + 1
         if (c == '(') then
            nest = nest + 1
         else if (c == ')') then
            nest = nest - 1
            if (nest == 0) return
         end if
      end do
   end subroutine finish_open_parens

   !> A separator or the end of the input follows this name.
   function name_finished(sc) result(y)
      type(scan_t), intent(inout) :: sc
      logical :: y
      character(len=1) :: c
      call skip_ws(sc)
      c = peek(sc)
      y = c == ',' .or. c == ')' .or. c == ']' .or. c == achar(0)
   end function name_finished

   !> `1e`, `1.5e+`, and `-1e-` have an exponent and no exponent digit.
   function bare_exponent(tok) result(y)
      character(len=*), intent(in) :: tok
      logical :: y
      integer :: i, n
      character(len=1) :: c
      y = .false.
      n = len(tok)
      i = 1
      if (n >= 1) then
         if (tok(1:1) == '-') i = 2
      end if
      if (i > n) return
      if (capnp_dec_digit(tok(i:i)) < 0) return
      do while (i <= n)
         if (capnp_dec_digit(tok(i:i)) < 0) exit
         i = i + 1
      end do
      if (i <= n) then
         if (tok(i:i) == '.') then
            i = i + 1
            do while (i <= n)
               if (capnp_dec_digit(tok(i:i)) < 0) exit
               i = i + 1
            end do
         end if
      end if
      if (i > n) return
      c = tok(i:i)
      if (c /= 'e' .and. c /= 'E') return
      i = i + 1
      if (i <= n) then
         if (tok(i:i) == '+' .or. tok(i:i) == '-') i = i + 1
      end if
      y = i > n
   end function bare_exponent

   function bare_zero32(tok) result(z)
      character(len=*), intent(in) :: tok
      real(real32) :: z
      z = 0.0_real32
      if (tok(1:1) == '-') z = -z
   end function bare_zero32

   function bare_zero64(tok) result(z)
      character(len=*), intent(in) :: tok
      real(real64) :: z
      z = 0.0_real64
      if (tok(1:1) == '-') z = -z
   end function bare_zero64

   !> An apostrophe, a brace, or a broken hex prefix. A name is not this case.
   function lex_hard(sc) result(y)
      type(scan_t), intent(in) :: sc
      logical :: y
      integer :: j
      character(len=1) :: c
      y = .false.
      j = sc%i
      if (j > sc%n) return
      c = sc%s(j:j)
      if (c == "'" .or. c == '{' .or. c == '}' .or. c == ';' .or. &
          c == achar(92)) then
         y = .true.
         return
      end if
      if (j >= sc%n) return
      if (sc%s(j:j + 1) == '0X') then
         ! Uppercase 0X is not a token. 0X10 still writes 0 bytes.
         y = .true.
         return
      end if
      if (sc%s(j:j + 1) /= '0x') return
      j = j + 2
      if (j > sc%n) then
         y = .true.
         return
      end if
      if (capnp_hex_digit(sc%s(j:j)) < 0) then
         if (sc%s(j:j) == '"') then
            if (empty_blob(sc, j)) then
               y = .true.
            else if (sc%s(j - 2:j - 1) == '0X') then
               y = .true.
            end if
            return
         end if
         y = .true.
         return
      end if
      do while (j <= sc%n)
         if (capnp_hex_digit(sc%s(j:j)) < 0) exit
         j = j + 1
      end do
      if (j > sc%n) return
      c = sc%s(j:j)
      y = c == '.' .or. c == '_' .or. is_ident_start(c)
   end function lex_hard

   !> `0b`, `0o`, and `0X` are not numbers. `0x10` and `0x"..."` are.
   function broken_prefix(sc) result(y)
      type(scan_t), intent(in) :: sc
      logical :: y
      integer :: j
      character(len=1) :: c
      y = .false.
      j = sc%i
      do while (j <= sc%n)
         c = sc%s(j:j)
         if (c /= ' ' .and. c /= achar(9) .and. c /= achar(10) .and. c /= achar(13)) exit
         j = j + 1
      end do
      if (j >= sc%n) return
      if (sc%s(j:j) /= '0') return
      c = sc%s(j + 1:j + 1)
      if (c == 'x') then
         if (j + 2 > sc%n) then
            y = .true.
            return
         end if
         if (sc%s(j + 2:j + 2) == '"') then
            y = empty_blob(sc, j + 2)
            return
         end if
         y = capnp_hex_digit(sc%s(j + 2:j + 2)) < 0
         return
      end if
      ! `0e0` is a float. `0b` and `0foo` are not tokens.
      if (c == 'e' .or. c == 'E') return
      y = is_ident_start(c)
   end function broken_prefix

   !> True when `0x"` at quote index q is empty or not hex.
   function empty_blob(sc, q) result(y)
      type(scan_t), intent(in) :: sc
      integer, intent(in) :: q
      logical :: y
      integer :: j, nhex
      character(len=1) :: c
      y = .true.
      j = q + 1
      nhex = 0
      do
         if (j > sc%n) return
         c = sc%s(j:j)
         if (c == ' ' .or. c == achar(9) .or. c == achar(10) .or. &
             c == achar(13)) then
            j = j + 1
         else if (c == '"') then
            y = nhex == 0
            return
         else
            if (j >= sc%n) return
            if (capnp_hex_digit(c) < 0) return
            if (capnp_hex_digit(sc%s(j + 1:j + 1)) < 0) return
            nhex = nhex + 1
            j = j + 2
         end if
      end do
   end function empty_blob

   !> `0X"..."` and an empty `0x""` are not tokens.
   function rejected_blob(sc) result(y)
      type(scan_t), intent(in) :: sc
      logical :: y
      y = .false.
      if (sc%i + 2 > sc%n) return
      if (sc%s(sc%i:sc%i + 2) == '0X"') then
         y = .true.
         return
      end if
      if (sc%s(sc%i:sc%i + 2) == '0x"') y = empty_blob(sc, sc%i + 2)
   end function rejected_blob

   !> `(foo)`, `(.foo)`, `(foo.bar)`, and `(1(x))` finished at a separator.
   function paren_closed_miss(sc) result(y)
      type(scan_t), intent(inout) :: sc
      logical :: y, was, closed
      integer :: mark, a, b
      character(len=1) :: c
      y = .false.
      call skip_ws(sc)
      if (peek(sc) /= '(') return
      mark = sc%i
      was = sc%hard
      a = sc%i + 1
      call take_paren_group(sc)
      if (sc%hard .and. .not. was) then
         sc%hard = was
         sc%i = mark
         return
      end if
      b = sc%i - 2
      call skip_ws(sc)
      c = peek(sc)
      closed = c == ',' .or. c == ')' .or. c == ']' .or. c == achar(0)
      sc%hard = was
      sc%i = mark
      if (.not. closed .or. b < a) return
      y = external_body(sc%s(a:b))
   end function paren_closed_miss

   !> True when the whole group is one external name, member, or call.
   recursive function external_body(body) result(y)
      character(len=*), intent(in) :: body
      logical :: y
      integer :: i, n, a, b
      character(len=1) :: c
      y = .false.
      n = len(body)
      i = 1
      b = n
      do while (i <= b)
         c = body(i:i)
         if (c == '#') then
            do
               if (i > b) exit
               if (body(i:i) == achar(10)) exit
               i = i + 1
            end do
         else if (c /= ' ' .and. c /= achar(9) .and. c /= achar(10) .and. &
                  c /= achar(13)) then
            exit
         else
            i = i + 1
         end if
      end do
      do while (b >= i)
         c = body(b:b)
         if (c == ' ' .or. c == achar(9) .or. c == achar(10) .or. c == achar(13) .or. &
             c == ',') then
            b = b - 1
         else
            exit
         end if
      end do
      if (i > b) return
      c = body(i:i)
      ! `((v = 1).foo)` is one member. The `=` stays inside the group.
      if (c == '(') then
         y = wrapped_external_body(body(i:b))
         return
      end if
      if (index(body(i:b), '=') > 0) return
      if (c == '+' ) return
      if (c == '-') then
         i = i + 1
         if (i > b) return
         c = body(i:i)
         if (c == '(') return
         if (c >= '0' .and. c <= '9') then
            y = number_suffix_body(body(i:b))
            return
         end if
         if (is_ident_start(c)) then
            a = i
            i = i + 1
            do
               if (.not. (i <= b)) exit
               if (.not. (is_ident_cont(body(i:i)))) exit
               i = i + 1
            end do
            if (body(a:i - 1) == 'inf') y = application_tail(body(i:b))
         end if
         return
      end if
      if (c == '"' .or. c == '`') then
         y = quote_member_body(body(i:b))
         return
      end if
      if (c == '.') then
         y = dot_body_external(body(i:b))
         return
      end if
      if (c == '[') then
         y = bracket_member_body(body(i:b))
         return
      end if
      if (is_ident_start(c)) then
         a = i
         i = i + 1
         do
            if (.not. (i <= b)) exit
            if (.not. (is_ident_cont(body(i:i)))) exit
            i = i + 1
         end do
         if (i > b) then
            y = .not. literal_name(body(a:i - 1))
            return
         end if
         ! `foo() junk` is a parse error. `foo.bar.baz` and `foo().bar` are one value.
         y = application_tail(body(i:b))
         return
      end if
      if (c >= '0' .and. c <= '9') y = number_suffix_body(body(i:b))
   end function external_body

   !> One parenthesized external constant, with only whitespace after it.
   recursive function wrapped_external_body(body) result(y)
      character(len=*), intent(in) :: body
      logical :: y
      integer :: j, n, depth, close_at
      character(len=1) :: c, q
      logical :: esc
      y = .false.
      n = len(body)
      if (n < 2) return
      if (body(1:1) /= '(') return
      depth = 0
      q = achar(0)
      esc = .false.
      j = 1
      do
         if (j > n) return
         c = body(j:j)
         j = j + 1
         if (q /= achar(0)) then
            if (esc) then
               esc = .false.
            else if (c == achar(92) .and. q == '"') then
               esc = .true.
            else if (c == q) then
               q = achar(0)
            end if
            cycle
         end if
         if (c == '"') then
            q = c
         else if (c == '`') then
            do
               if (j > n) exit
               if (body(j:j) == achar(10)) exit
               if (body(j:j) == achar(13)) exit
               j = j + 1
            end do
         else if (c == '(') then
            depth = depth + 1
         else if (c == ')') then
            depth = depth - 1
            if (depth == 0) exit
         end if
      end do
      close_at = j - 1
      if (close_at < 2) return
      ! `((foo).bar)` is one member. Junk after that member stays soft.
      if (member_chain_closed(body(j:n))) then
         y = .true.
         return
      end if
      do while (j <= n)
         c = body(j:j)
         if (c /= ' ' .and. c /= achar(9) .and. c /= achar(10) .and. &
             c /= achar(13)) return
         j = j + 1
      end do
      y = external_body(body(2:close_at - 1))
   end function wrapped_external_body

   !> `.name` and `(...)` through the end of the text. Junk stays false.
   function member_chain_closed(body) result(y)
      character(len=*), intent(in) :: body
      logical :: y
      integer :: j, n, close_at
      character(len=1) :: c
      y = .false.
      n = len(body)
      j = 1
      do
         do while (j <= n)
            c = body(j:j)
            if (c /= ' ' .and. c /= achar(9) .and. c /= achar(10) .and. &
                c /= achar(13)) exit
            j = j + 1
         end do
         if (j <= n) then
            if (body(j:j) == '#') then
               do
                  if (j > n) exit
                  if (body(j:j) == achar(10)) exit
                  j = j + 1
               end do
               cycle
            end if
         end if
         if (j > n) return
         c = body(j:j)
         if (c == '.') then
            j = j + 1
            do while (j <= n)
               c = body(j:j)
               if (c /= ' ' .and. c /= achar(9) .and. c /= achar(10) .and. &
                   c /= achar(13)) exit
               j = j + 1
            end do
            if (j > n) then
               y = .false.
               return
            end if
            if (.not. is_ident_start(body(j:j))) then
               y = .false.
               return
            end if
            j = j + 1
            do
               if (j > n) exit
               if (.not. is_ident_cont(body(j:j))) exit
               j = j + 1
            end do
            y = .true.
         else if (c == '(') then
            close_at = match_body_paren(body, j)
            if (close_at == 0) then
               y = .false.
               return
            end if
            j = close_at + 1
            y = .true.
         else
            y = .false.
            return
         end if
      end do
   end function member_chain_closed

   !> `.foo` is a member. `.5`, `.5(x)`, and `.foo junk` leave the message.
   !> `.5.foo` is a member on that float.
   function dot_body_external(body) result(y)
      character(len=*), intent(in) :: body
      logical :: y
      integer :: i, n
      character(len=1) :: c
      y = .false.
      n = len(body)
      if (n < 2) return
      if (body(1:1) /= '.') return
      i = 2
      do while (i <= n)
         c = body(i:i)
         if (c /= ' ' .and. c /= achar(9) .and. c /= achar(10) .and. &
             c /= achar(13)) exit
         i = i + 1
      end do
      if (i > n) return
      c = body(i:i)
      if (is_ident_start(c)) then
         i = i + 1
         do
            if (.not. (i <= n)) exit
            if (.not. (is_ident_cont(body(i:i)))) exit
            i = i + 1
         end do
         if (i > n) then
            y = .true.
            return
         end if
         y = member_chain_closed(body(i:n))
         return
      end if
      if (c < '0' .or. c > '9') return
      do while (i <= n)
         c = body(i:i)
         if (c < '0' .or. c > '9') exit
         i = i + 1
      end do
      if (i <= n) then
         if (body(i:i) == 'e' .or. body(i:i) == 'E') then
            i = i + 1
            if (i <= n) then
               if (body(i:i) == '+' .or. body(i:i) == '-') i = i + 1
            end if
            do while (i <= n)
               c = body(i:i)
               if (c < '0' .or. c > '9') exit
               i = i + 1
            end do
         end if
      end if
      if (i > n) return
      if (body(i:i) /= '.') return
      y = member_chain_closed(body(i:n))
   end function dot_body_external

   !> `[1].foo` is a member. `[1]` is a list, so the message stays.
   function bracket_member_body(body) result(y)
      character(len=*), intent(in) :: body
      logical :: y
      integer :: j, n, depth, close_at
      character(len=1) :: c, q
      logical :: esc
      y = .false.
      n = len(body)
      if (n < 2) return
      if (body(1:1) /= '[') return
      depth = 0
      q = achar(0)
      esc = .false.
      j = 1
      close_at = 0
      do
         if (j > n) return
         c = body(j:j)
         j = j + 1
         if (q /= achar(0)) then
            if (esc) then
               esc = .false.
            else if (c == achar(92) .and. q == '"') then
               esc = .true.
            else if (c == q) then
               q = achar(0)
            end if
            cycle
         end if
         if (c == '"') then
            q = c
         else if (c == '`') then
            do
               if (j > n) exit
               if (body(j:j) == achar(10)) exit
               if (body(j:j) == achar(13)) exit
               j = j + 1
            end do
         else if (c == '[') then
            depth = depth + 1
         else if (c == ']') then
            depth = depth - 1
            if (depth == 0) then
               close_at = j - 1
               exit
            end if
         end if
      end do
      if (close_at < 1 .or. close_at >= n) return
      y = member_chain_closed(body(close_at + 1:n))
   end function bracket_member_body

   !> A finished call or member after one 1.4.0 number token.
   !> `1 .foo` and `1 (x)` are external. `08(x)` is the token 0, then 8.
   function number_suffix_body(body) result(y)
      character(len=*), intent(in) :: body
      logical :: y
      integer :: i, n, a
      character(len=1) :: c
      y = .false.
      n = len(body)
      i = 1
      if (n < 1) return
      if (.not. take_body_number(body, i)) then
         y = body_number_rejected(body)
         return
      end if
      do while (i <= n)
         c = body(i:i)
         if (c /= ' ' .and. c /= achar(9) .and. c /= achar(10) .and. &
             c /= achar(13)) exit
         i = i + 1
      end do
      if (i > n) return
      if (body(i:i) == '(') then
         a = match_body_paren(body, i)
         if (a == 0) return
         i = a + 1
      else if (body(i:i) == '.') then
         i = i + 1
         do while (i <= n)
            c = body(i:i)
            if (c /= ' ' .and. c /= achar(9) .and. c /= achar(10) .and. &
                c /= achar(13)) exit
            i = i + 1
         end do
         if (i > n) return
         if (.not. is_ident_start(body(i:i))) return
         i = i + 1
         do
            if (.not. (i <= n)) exit
            if (.not. (is_ident_cont(body(i:i)))) exit
            i = i + 1
         end do
      else
         return
      end if
      do while (i <= n)
         c = body(i:i)
         if (c /= ' ' .and. c /= achar(9) .and. c /= achar(10) .and. &
             c /= achar(13)) return
         i = i + 1
      end do
      y = .true.
   end function number_suffix_body

   !> True when the text starts with a number the 1.4.0 lexer rejects.
   function body_number_rejected(body) result(y)
      character(len=*), intent(in) :: body
      logical :: y
      integer :: i
      y = .false.
      if (len(body) < 1) return
      ! `0x"ab"` is a blob, not a rejected number. `0X"ab"` is not a token.
      if (len(body) >= 3) then
         if (body(1:3) == '0x"') return
      end if
      if (body(1:1) < '0' .or. body(1:1) > '9') return
      i = 1
      y = .not. take_body_number(body, i) .and. .not. take_body_float(body, i)
   end function body_number_rejected

   !> Advance past one integer or float token. `08` stops after the 0.
   function take_body_number(body, i) result(ok)
      character(len=*), intent(in) :: body
      integer, intent(inout) :: i
      logical :: ok
      integer :: n, a
      character(len=1) :: c
      ok = .false.
      n = len(body)
      if (i > n) return
      a = i
      c = body(i:i)
      if (c == '0' .and. i + 1 <= n) then
         if (body(i + 1:i + 1) == 'x' .or. body(i + 1:i + 1) == 'X') then
         if (i + 2 <= n) then
            if (body(i + 2:i + 2) == '"') return
         end if
         i = i + 2
         if (i > n) then
            i = a
            return
         end if
         if (capnp_hex_digit(body(i:i)) < 0) then
            i = a
            return
         end if
         do
            if (.not. (i <= n)) exit
            if (.not. (capnp_hex_digit(body(i:i)) >= 0)) exit
            i = i + 1
         end do
         if (i <= n) then
            c = body(i:i)
            if (c == '.' .or. c == '_' .or. is_ident_start(c)) then
               i = a
               return
            end if
         end if
         ok = .true.
         return
         end if
      end if
      if (c == '0') then
         i = i + 1
         do
            if (.not. (i <= n)) exit
            if (.not. (capnp_oct_digit(body(i:i)) >= 0)) exit
            i = i + 1
         end do
         if (i <= n) then
            c = body(i:i)
            if (c == '_' .or. is_ident_start(c)) then
               i = a
               return
            end if
            if (c == '.') then
               i = a
               ok = take_body_float(body, i)
               return
            end if
         end if
         ok = .true.
         return
      end if
      if (c < '1' .or. c > '9') return
      i = i + 1
      do
         if (.not. (i <= n)) exit
         if (.not. (body(i:i) >= '0')) exit
         if (.not. (body(i:i) <= '9')) exit
         i = i + 1
      end do
      if (i <= n) then
         c = body(i:i)
         if (c == '.' .or. c == '_' .or. is_ident_start(c)) then
            i = a
            if (c /= '_') ok = take_body_float(body, i)
            return
         end if
      end if
      ok = .true.
   end function take_body_number

   !> Advance past one float token. The cursor starts on a digit.
   function take_body_float(body, i) result(ok)
      character(len=*), intent(in) :: body
      integer, intent(inout) :: i
      logical :: ok
      integer :: n, a
      character(len=1) :: c
      ok = .false.
      n = len(body)
      a = i
      if (i > n) return
      if (body(i:i) < '0' .or. body(i:i) > '9') return
      do
         if (.not. (i <= n)) exit
         if (.not. (body(i:i) >= '0')) exit
         if (.not. (body(i:i) <= '9')) exit
         i = i + 1
      end do
      if (i <= n) then
         if (body(i:i) == '.') then
         i = i + 1
         do
            if (.not. (i <= n)) exit
            if (.not. (body(i:i) >= '0')) exit
            if (.not. (body(i:i) <= '9')) exit
            i = i + 1
         end do
         end if
      end if
      if (i <= n) then
         if (body(i:i) == 'e' .or. body(i:i) == 'E') then
            i = i + 1
            if (i <= n) then
               if (body(i:i) == '+' .or. body(i:i) == '-') i = i + 1
            end if
            do
               if (.not. (i <= n)) exit
               if (.not. (body(i:i) >= '0')) exit
               if (.not. (body(i:i) <= '9')) exit
               i = i + 1
            end do
         end if
      end if
      if (i <= n) then
         c = body(i:i)
         if (c == '.' .or. c == '_' .or. is_ident_start(c)) then
            i = a
            return
         end if
      end if
      ok = .true.
   end function take_body_float

   !> Index of the `)` that closes the `(` at i, or 0.
   function match_body_paren(body, i) result(close_at)
      character(len=*), intent(in) :: body
      integer, intent(in) :: i
      integer :: close_at
      integer :: j, n, depth
      character(len=1) :: c, q
      logical :: esc
      close_at = 0
      n = len(body)
      if (i > n) return
      if (body(i:i) /= '(') return
      depth = 0
      q = achar(0)
      esc = .false.
      j = i
      do
         if (j > n) return
         c = body(j:j)
         j = j + 1
         if (q /= achar(0)) then
            if (esc) then
               esc = .false.
            else if (c == achar(92) .and. q == '"') then
               esc = .true.
            else if (c == q) then
               q = achar(0)
            end if
            cycle
         end if
         if (c == '"') then
            q = c
         else if (c == '`') then
            do
               if (j > n) exit
               if (body(j:j) == achar(10)) exit
               if (body(j:j) == achar(13)) exit
               j = j + 1
            end do
         else if (c == '(') then
            depth = depth + 1
         else if (c == ')') then
            depth = depth - 1
            if (depth == 0) then
               close_at = j - 1
               return
            end if
         end if
      end do
   end function match_body_paren

   !> `foo`, `0X10`, `(foo)`, and `1 (x)` where a list was required.
   subroutine note_list_miss(sc)
      type(scan_t), intent(inout) :: sc
      if (lex_hard(sc) .or. broken_prefix(sc)) then
         sc%hard = .true.
         return
      end if
      if (hard_value(sc) .or. applied_value(sc) .or. paren_closed_miss(sc) .or. &
          finished_member_value(sc)) then
         sc%hard = .true.
         sc%defer = .true.
      end if
   end subroutine note_list_miss

   !> `.name` or `"text".name` finished at a separator. Junk stays soft.
   function finished_member_value(sc) result(y)
      type(scan_t), intent(inout) :: sc
      logical :: y
      integer :: mark
      character(len=1) :: c
      y = .false.
      mark = sc%i
      call skip_ws(sc)
      c = peek(sc)
      if (c == '.') then
         if (.not. take_member(sc)) then
            sc%i = mark
            return
         end if
      else if (c == '"' .or. c == '`') then
         if (.not. take_text(sc)) then
            sc%i = mark
            return
         end if
         call skip_ws(sc)
         if (peek(sc) /= '.') then
            sc%i = mark
            return
         end if
         if (.not. take_member(sc)) then
            sc%i = mark
            return
         end if
      else
         sc%i = mark
         return
      end if
      do while (peek(sc) == '.')
         if (.not. take_member(sc)) then
            sc%i = mark
            return
         end if
      end do
      call skip_ws(sc)
      c = peek(sc)
      y = c == ',' .or. c == ')' .or. c == ']' .or. c == achar(0)
      sc%i = mark
   end function finished_member_value

   !> `"text".name` fills the whole body.
   function quote_member_body(body) result(y)
      character(len=*), intent(in) :: body
      logical :: y
      integer :: i, n
      character(len=1) :: q, c
      y = .false.
      n = len(body)
      if (n < 1) return
      q = body(1:1)
      if (q /= '"' .and. q /= '`') return
      i = 2
      if (q == '`') then
         do while (i <= n)
            c = body(i:i)
            if (c == achar(10) .or. c == achar(13)) return
            i = i + 1
         end do
         return
      end if
      do
         if (i > n) return
         c = body(i:i)
         i = i + 1
         if (c == '"') exit
         if (c == achar(10)) return
         if (c == achar(92)) then
            if (i > n) return
            i = i + 1
         end if
      end do
      if (i > n) return
      if (body(i:i) /= '.') return
      do
         i = i + 1
         if (i > n) return
         if (.not. is_ident_start(body(i:i))) return
         i = i + 1
         do
            if (.not. (i <= n)) exit
            if (.not. (is_ident_cont(body(i:i)))) exit
            i = i + 1
         end do
         if (i > n) then
            y = .true.
            return
         end if
         if (body(i:i) /= '.') return
      end do
   end function quote_member_body

   !> True when this '(' group is the whole remaining struct body.
   function paren_wraps_rest(sc) result(y)
      type(scan_t), intent(inout) :: sc
      logical :: y, was
      integer :: mark
      character(len=1) :: c
      y = .false.
      mark = sc%i
      was = sc%hard
      if (peek(sc) /= '(') return
      call take_paren_group(sc)
      if (sc%hard .and. .not. was) then
         sc%hard = was
         sc%i = mark
         return
      end if
      call skip_ws(sc)
      c = peek(sc)
      y = c == ')' .or. c == achar(0)
      sc%hard = was
      sc%i = mark
   end function paren_wraps_rest

   !> `((u8 = 1),)` is the body plus a trailing comma.
   function paren_trailing_body(sc) result(y)
      type(scan_t), intent(inout) :: sc
      logical :: y, was
      integer :: mark
      character(len=1) :: c
      y = .false.
      mark = sc%i
      was = sc%hard
      if (peek(sc) /= '(') return
      call take_paren_group(sc)
      if (sc%hard .and. .not. was) then
         sc%hard = was
         sc%i = mark
         return
      end if
      call skip_ws(sc)
      if (peek(sc) == ',') then
         sc%i = sc%i + 1
         call skip_ws(sc)
         c = peek(sc)
         y = c == ')' .or. c == achar(0)
      end if
      sc%hard = was
      sc%i = mark
   end function paren_trailing_body

   !> A finished name, member, or call where a struct or a group was required.
   function composite_hard(sc) result(y)
      type(scan_t), intent(inout) :: sc
      logical :: y
      y = lex_hard(sc) .or. broken_prefix(sc) .or. hard_value(sc) .or. &
          applied_value(sc) .or. paren_closed_miss(sc)
   end function composite_hard

   !> `$ @ * % & ^ ! ~ ? :` open an ordinal slot, not a name.
   function sigil_char(c) result(y)
      character(len=1), intent(in) :: c
      logical :: y
      y = c == '$' .or. c == '@' .or. c == '*' .or. c == '%' .or. c == '&' .or. &
          c == '^' .or. c == '!' .or. c == '~' .or. c == '?' .or. c == ':'
   end function sigil_char

   !> True when `(name = ...)` is this element. The cursor stays put.
   function element_is_named(sc) result(y)
      type(scan_t), intent(inout) :: sc
      logical :: y
      integer :: mark, err
      character(len=:), allocatable :: name
      y = .false.
      mark = sc%i
      if (peek(sc) /= '(') return
      sc%i = sc%i + 1
      call skip_ws(sc)
      if (is_ident_start(peek(sc))) then
         call read_ident(sc, name, err)
         if (err == CAPNP_OK) then
            call skip_ws(sc)
            y = peek(sc) == '='
         end if
      end if
      sc%i = mark
   end function element_is_named

   !> True when `name =` is the next slot.
   function name_assign(sc) result(y)
      type(scan_t), intent(inout) :: sc
      logical :: y
      integer :: mark, err
      character(len=:), allocatable :: name
      y = .false.
      mark = sc%i
      call skip_ws(sc)
      if (.not. is_ident_start(peek(sc))) then
         sc%i = mark
         return
      end if
      call read_ident(sc, name, err)
      if (err == CAPNP_OK) then
         call skip_ws(sc)
         y = peek(sc) == '='
      end if
      sc%i = mark
   end function name_assign

   !> One `0x"..."` token, including spaces inside the quotes.
   subroutine consume_blob(sc)
      type(scan_t), intent(inout) :: sc
      integer :: d1, d2
      if (rejected_blob(sc)) then
         sc%hard = .true.
         return
      end if
      sc%i = sc%i + 3
      do
         do while (peek(sc) == ' ' .or. peek(sc) == achar(9) .or. &
                   peek(sc) == achar(10) .or. peek(sc) == achar(11) .or. &
                   peek(sc) == achar(12) .or. peek(sc) == achar(13))
            sc%i = sc%i + 1
         end do
         if (peek(sc) == '"') then
            sc%i = sc%i + 1
            return
         end if
         d1 = capnp_hex_digit(peek(sc))
         sc%i = sc%i + 1
         d2 = capnp_hex_digit(peek(sc))
         if (d1 < 0 .or. d2 < 0) then
            sc%hard = .true.
            return
         end if
         sc%i = sc%i + 1
      end do
   end subroutine consume_blob

   !> `+1`, `.5`, `08`, and a bare `-` leave a union group arm unset.
   !> `-1`, `-0x10`, `-inf`, and `0x"ab"` still select that arm.
   !> `-info` and `-nan` do not.
   function group_arm_skipped(sc) result(y)
      type(scan_t), intent(inout) :: sc
      logical :: y
      integer :: mark
      character(len=1) :: c
      y = .false.
      mark = sc%i
      call skip_ws(sc)
      c = peek(sc)
      if (sigil_char(c)) then
         ! `@4` and `$4` are not a group value. The union arm stays unset.
         y = .true.
      else if (c == '+' .or. c == '.') then
         y = .true.
      else if (c == '-') then
         sc%i = sc%i + 1
         call skip_ws(sc)
         c = peek(sc)
         if (c == '0' .and. sc%i < sc%n .and. &
             sc%s(sc%i + 1:sc%i + 1) == 'x') then
            sc%i = sc%i + 2
            y = capnp_hex_digit(peek(sc)) < 0
         else if (c == '.') then
            y = .true.
         else if (inf_at(sc)) then
            ! `-inf` is a float. `-info` is a name, so the arm stays unset.
            y = .false.
         else
            y = capnp_dec_digit(c) < 0
         end if
      else if (c == '0' .and. sc%i < sc%n) then
         c = sc%s(sc%i + 1:sc%i + 1)
         if (c == '8' .or. c == '9') y = .true.
      end if
      sc%i = mark
   end function group_arm_skipped

   !> `@4`, `.5`, `..foo`, and a bare `-` are not a new group value.
   !> `.foo` and `.5.foo` still throw, so those stay false.
   function soft_skipped_group(sc) result(y)
      type(scan_t), intent(inout) :: sc
      logical :: y
      integer :: j
      character(len=1) :: c
      y = .false.
      if (.not. group_arm_skipped(sc)) return
      if (peek(sc) /= '.') then
         y = .true.
         return
      end if
      if (float_dot_member(sc)) return
      j = sc%i + 1
      do while (j <= sc%n)
         c = sc%s(j:j)
         if (c /= ' ' .and. c /= achar(9) .and. c /= achar(10) .and. &
             c /= achar(13)) exit
         j = j + 1
      end do
      if (j <= sc%n) then
         if (is_ident_start(sc%s(j:j))) return
      end if
      y = .true.
   end function soft_skipped_group

   !> True when `inf` is the next token. `-info` stays false.
   function inf_at(sc) result(y)
      type(scan_t), intent(in) :: sc
      logical :: y
      y = .false.
      if (sc%i + 2 > sc%n) return
      if (sc%s(sc%i:sc%i + 2) /= 'inf') return
      if (sc%i + 3 <= sc%n) then
         if (is_ident_cont(sc%s(sc%i + 3:sc%i + 3))) return
      end if
      y = .true.
   end function inf_at

   !> True when a group shorthand is not 1 value. The previous group stays.
   function shorthand_rejected(sc) result(y)
      type(scan_t), intent(inout) :: sc
      logical :: y
      integer :: mark
      logical :: was
      character(len=1) :: c
      y = .false.
      mark = sc%i
      was = sc%hard
      call skip_ws(sc)
      c = peek(sc)
      if (c == '(' .or. c == achar(0)) then
         sc%i = mark
         return
      end if
      if (c == '"') then
         call take_dquote(sc)
      else if (c == '`') then
         call take_tick(sc)
      else if (c == '-' .or. c == '+') then
         sc%i = sc%i + 1
         ! `- 1` is the integer -1. `-(1)` is not that integer.
         ! `-1.e2` is one float. The exponent stays with that number.
         ! `-inf` is one float. `-info` is a name.
         call skip_ws(sc)
         if (inf_at(sc)) then
            sc%i = sc%i + 3
         else if (capnp_dec_digit(peek(sc)) >= 0) then
            if (.not. consume_number(sc)) then
               do while (capnp_dec_digit(peek(sc)) >= 0 .or. peek(sc) == '.')
                  sc%i = sc%i + 1
               end do
            end if
         end if
      else if (capnp_dec_digit(c) >= 0) then
         ! `1e+2` and `1.e+2` are one float. The sign is part of the exponent.
         if (.not. consume_number(sc)) then
            do while (is_ident_cont(peek(sc)) .or. peek(sc) == '.')
               sc%i = sc%i + 1
            end do
         end if
      else if (is_ident_start(c)) then
         sc%i = sc%i + 1
         do while (is_ident_cont(peek(sc)) .or. peek(sc) == '.')
            sc%i = sc%i + 1
         end do
      else
         sc%hard = was
         sc%i = mark
         return
      end if
      call skip_ws(sc)
      c = peek(sc)
      if (c /= ',' .and. c /= ')' .and. c /= ']' .and. c /= achar(0)) y = .true.
      sc%hard = was
      sc%i = mark
   end function shorthand_rejected

   !> True when this token can be one positional value, not `$4` or `4 = 9`.
   !> `.5` is that value. Junk after it still leaves the next field.
   function value_slot(sc) result(y)
      type(scan_t), intent(inout) :: sc
      logical :: y
      integer :: mark
      character(len=1) :: c
      y = .false.
      mark = sc%i
      call skip_ws(sc)
      c = peek(sc)
      if (c == '$' .or. c == '@') then
         sc%i = mark
         return
      end if
      if (capnp_dec_digit(c) >= 0) then
         do while (capnp_dec_digit(peek(sc)) >= 0)
            sc%i = sc%i + 1
         end do
         call skip_ws(sc)
         y = peek(sc) /= '='
         sc%i = mark
         return
      end if
      if (c == '.' .and. sc%i < sc%n) then
         if (sc%s(sc%i + 1:sc%i + 1) >= '0' .and. &
             sc%s(sc%i + 1:sc%i + 1) <= '9') y = .true.
      end if
      if (.not. y) then
         y = is_ident_start(c) .or. c == '-' .or. c == '+' .or. c == '"' .or. &
             c == '(' .or. c == '`'
      end if
      sc%i = mark
   end function value_slot

   !> `.5.foo` is a positional member. `.5 junk` and `.foo junk` are not.
   function dot_pos_hard(sc) result(y)
      type(scan_t), intent(in) :: sc
      logical :: y
      integer :: j
      character(len=1) :: c
      y = .false.
      j = sc%i
      if (j > sc%n) return
      if (sc%s(j:j) /= '.') return
      j = j + 1
      do while (j <= sc%n)
         c = sc%s(j:j)
         if (c /= ' ' .and. c /= achar(9) .and. c /= achar(10) .and. &
             c /= achar(13)) exit
         j = j + 1
      end do
      if (j > sc%n) return
      if (sc%s(j:j) < '0' .or. sc%s(j:j) > '9') return
      do while (j <= sc%n)
         c = sc%s(j:j)
         if (c < '0' .or. c > '9') exit
         j = j + 1
      end do
      if (j <= sc%n) then
         if (sc%s(j:j) == 'e' .or. sc%s(j:j) == 'E') then
         j = j + 1
         if (j <= sc%n) then
            if (sc%s(j:j) == '+' .or. sc%s(j:j) == '-') j = j + 1
         end if
         do while (j <= sc%n)
            c = sc%s(j:j)
            if (c < '0' .or. c > '9') exit
            j = j + 1
         end do
         end if
      end if
      if (j > sc%n) return
      if (sc%s(j:j) /= '.') return
      j = j + 1
      do while (j <= sc%n)
         c = sc%s(j:j)
         if (c /= ' ' .and. c /= achar(9) .and. c /= achar(10) .and. &
             c /= achar(13)) exit
         j = j + 1
      end do
      if (j <= sc%n) y = is_ident_start(sc%s(j:j))
   end function dot_pos_hard

   !> Skip a field whose name is not an identifier, and the value after `=`.
   subroutine skip_bad_slot(sc)
      type(scan_t), intent(inout) :: sc
      character(len=1) :: c
      logical :: clean
      call skip_ws(sc)
      if (peek(sc) == '.') then
         ! `.5 junk` and `.foo junk` still read the next name.
         ! `.5.foo` is a member, so the message stays empty.
         if (dot_pos_hard(sc)) then
            sc%hard = .true.
            return
         end if
         call skip_to_delim(sc)
         return
      end if
      do
         c = peek(sc)
         if (c == '=' .or. c == ',' .or. c == ')' .or. c == ']' .or. &
             c == achar(0) .or. c == ' ' .or. c == achar(9) .or. &
             c == achar(10) .or. c == achar(13)) exit
         if (c == '{' .or. c == '}' .or. c == ';' .or. c == "'" .or. &
             c == achar(92)) then
            sc%hard = .true.
            return
         end if
         ! `$4(x)` and `$4.foo` are the same missed slot as `$4 (x)`.
         if (c == '(' .or. c == '.') exit
         sc%i = sc%i + 1
      end do
      call skip_ws(sc)
      if (peek(sc) == '=') then
         sc%i = sc%i + 1
         call skip_field_value(sc, clean)
         return
      end if
      ! `$4 junk`, `$4 .foo`, and `$4 (x)` are one missed slot.
      ! The next field stays. A `{` or a quote still writes 0 bytes.
      if (peek(sc) /= ',' .and. peek(sc) /= ')' .and. peek(sc) /= ']' .and. &
          peek(sc) /= achar(0)) then
         call skip_to_delim(sc)
      end if
   end subroutine skip_bad_slot

   !> True when the first field is a group, so a bare value is not shorthand.
   function opens_on_group(schema, idx) result(y)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      logical :: y
      type(capnp_ptr_t) :: fl, f
      integer :: err
      y = .false.
      if (idx < 1 .or. idx > size(schema%nodes)) return
      fl = node_struct_fields(schema%nodes(idx), err)
      if (err /= CAPNP_OK) return
      if (capnp_list_len(fl) < 1) return
      f = capnp_list_get_struct(fl, 0, err)
      if (err /= CAPNP_OK) return
      y = field_which(f) == FIELD_GROUP
   end function opens_on_group

   !> A bare name at a list separator. true, false, void, nan, and inf stay.
   function union_list_name(sc) result(y)
      type(scan_t), intent(inout) :: sc
      logical :: y
      integer :: mark, err
      character(len=:), allocatable :: name
      character(len=1) :: c
      y = .false.
      mark = sc%i
      call skip_ws(sc)
      if (.not. is_ident_start(peek(sc))) then
         sc%i = mark
         return
      end if
      call read_ident(sc, name, err)
      if (err /= CAPNP_OK) then
         sc%i = mark
         return
      end if
      if (name == 'true' .or. name == 'false' .or. name == 'void' .or. &
          name == 'nan' .or. name == 'inf') then
         sc%i = mark
         return
      end if
      call skip_ws(sc)
      c = peek(sc)
      y = c == ',' .or. c == ']' .or. c == ')' .or. c == achar(0)
      sc%i = mark
   end function union_list_name

   !> An external name throws only when the enclosing list is finished.
   subroutine mark_external(sc)
      type(scan_t), intent(inout) :: sc
      sc%hard = .true.
      sc%defer = .true.
   end subroutine mark_external

   !> `.name` or `()` after a value that did not parse.
   subroutine pull_suffixes(sc, broken)
      type(scan_t), intent(inout) :: sc
      logical, intent(out) :: broken
      character(len=1) :: c
      broken = .false.
      do
         call skip_ws(sc)
         c = peek(sc)
         if (c == '.') then
            sc%i = sc%i + 1
            call skip_ws(sc)
            if (.not. is_ident_start(peek(sc))) then
               broken = .true.
               return
            end if
            sc%i = sc%i + 1
            do while (is_ident_cont(peek(sc)))
               sc%i = sc%i + 1
            end do
         else if (c == '(') then
            call take_paren_group(sc)
            if (sc%hard) return
         else
            return
         end if
      end do
   end subroutine pull_suffixes

   !> True when this parenthesized group is one external constant.
   !> A member or a call after the close counts. Junk and a second element do not.
   function external_group(sc, parens) result(y)
      type(scan_t), intent(inout) :: sc
      integer, intent(in) :: parens
      logical :: y, was, broken
      integer :: mark, k
      character(len=1) :: c
      y = .false.
      mark = sc%i
      was = sc%hard
      call pull_suffixes(sc, broken)
      if (sc%hard) then
         y = .true.
         sc%i = mark
         return
      end if
      if (broken) then
         sc%i = mark
         return
      end if
      do k = 1, parens
         call skip_ws(sc)
         if (peek(sc) == ',') then
            sc%i = sc%i + 1
            call skip_ws(sc)
            if (peek(sc) /= ')') then
               sc%i = mark
               return
            end if
         end if
         if (peek(sc) /= ')') then
            sc%i = mark
            return
         end if
         sc%i = sc%i + 1
      end do
      call pull_suffixes(sc, broken)
      if (sc%hard) then
         y = .true.
         sc%i = mark
         return
      end if
      if (.not. broken) then
         call skip_ws(sc)
         c = peek(sc)
         y = c == ',' .or. c == ')' .or. c == ']' .or. c == achar(0)
      end if
      if (.not. was) sc%hard = .false.
      sc%i = mark
   end function external_group

   !> A parenthesized miss that closes on a separator still attaches the struct.
   !> The cursor stays put, and a hard flag from the scan is put back.
   function group_attaches(sc, parens) result(y)
      type(scan_t), intent(inout) :: sc
      integer, intent(in) :: parens
      logical :: y, was
      integer :: mark
      character(len=1) :: c
      y = .false.
      if (parens <= 0 .or. sc%hard) return
      mark = sc%i
      was = sc%hard
      call finish_open_parens(sc, parens)
      if (.not. sc%hard) then
         call skip_ws(sc)
         c = peek(sc)
         y = c == ',' .or. c == ')' .or. c == ']' .or. c == achar(0)
      end if
      sc%i = mark
      sc%hard = was
   end function group_attaches

   !> `.foo` inside parentheses is an external constant when the group is finished.
   subroutine reject_dot_group(sc, parens)
      type(scan_t), intent(inout) :: sc
      integer, intent(in) :: parens
      if (parens > 0 .and. .not. sc%hard .and. peek(sc) == '.') then
         ! `(-.foo)` is the same miss as `-.foo`. The message stays.
         if (minus_before_dot(sc)) return
         if (external_group(sc, parens)) call mark_external(sc)
      end if
   end subroutine reject_dot_group

   !> True when the cursor is on `.name` and a unary minus precedes that dot.
   function minus_before_dot(sc) result(y)
      type(scan_t), intent(in) :: sc
      logical :: y
      integer :: j
      character(len=1) :: c
      y = .false.
      j = sc%i - 1
      do while (j >= 1)
         c = sc%s(j:j)
         if (c /= ' ' .and. c /= achar(9) .and. c /= achar(10) .and. &
             c /= achar(13)) exit
         j = j - 1
      end do
      if (j < 1) return
      if (sc%s(j:j) /= '-') return
      j = sc%i + 1
      do while (j <= sc%n)
         c = sc%s(j:j)
         if (c /= ' ' .and. c /= achar(9) .and. c /= achar(10) .and. &
             c /= achar(13)) exit
         j = j + 1
      end do
      if (j <= sc%n) y = is_ident_start(sc%s(j:j))
   end function minus_before_dot

   !> A finished other name is hard, unless that name starts with `-`.
   !> A literal, or junk after a name, is soft.
   subroutine miss_name(sc, tok, parens)
      type(scan_t), intent(inout) :: sc
      character(len=*), intent(in) :: tok
      integer, intent(in) :: parens
      if (.not. literal_name(tok) .and. .not. sc%hard) then
         if (len(tok) == 0) then
            if (parens > 0) then
               ! `(red,)` on a bool is the name red. Close it, then throw.
               if (external_group(sc, parens)) then
                  call release_parens(sc, parens)
                  call mark_external(sc)
               end if
            else if (name_finished(sc)) then
               call mark_external(sc)
            end if
         else if (tok(1:1) /= '-') then
            if (parens > 0) then
               if (external_group(sc, parens)) then
                  call release_parens(sc, parens)
                  call mark_external(sc)
               end if
            else if (name_finished(sc)) then
               call mark_external(sc)
            end if
         end if
      end if
      if (.not. sc%hard .and. name_finished(sc)) then
         if (literal_name(tok) .or. len(tok) < 1) then
            sc%shaped = .true.
         else if (tok(1:1) /= '-') then
            sc%shaped = .true.
         end if
      end if
      if (parens > 0 .and. .not. sc%hard .and. len(tok) > 0) then
         if (tok(1:1) == '-' .and. tok /= '-inf') then
            if (group_attaches(sc, parens)) sc%shaped = .true.
         end if
      end if
      if (parens > 0 .and. .not. sc%hard) call release_parens(sc, parens)
   end subroutine miss_name

   !> A value of the wrong shape. The next field stays unless the token is hard.
   subroutine miss_other(sc, parens)
      type(scan_t), intent(inout) :: sc
      integer, intent(in) :: parens
      character(len=:), allocatable :: tok
      character(len=1) :: c
      integer :: err, mark
      if (sc%hard) return
      if (parens > 0) then
         c = peek(sc)
         if (c == '.' .or. is_ident_start(c)) then
            if (external_group(sc, parens)) then
               call mark_external(sc)
               return
            end if
         end if
      end if
      if (lex_hard(sc) .or. broken_prefix(sc)) then
         sc%hard = .true.
         return
      end if
      ! `1.2.3`, `1.foo`, and `1x` are not tokens on a non-number either.
      if (capnp_dec_digit(peek(sc)) >= 0) then
         mark = sc%i
         call read_numeric(sc, tok, err)
         if (sc%hard) return
         if (is_ident_start(peek(sc))) then
            sc%hard = .true.
            return
         end if
         call skip_ws(sc)
         c = peek(sc)
         if (err == CAPNP_OK) then
            if (c == ',' .or. c == ')' .or. c == ']' .or. c == achar(0)) &
               sc%shaped = .true.
         end if
         sc%i = mark
      end if
      if (peek(sc) == '-' .or. peek(sc) == '+') then
         mark = sc%i
         sc%i = sc%i + 1
         call skip_ws(sc)
         if (peek(sc) == '(') then
            call take_paren_group(sc)
            call skip_ws(sc)
            if (peek(sc) == '.') then
               sc%i = sc%i + 1
               call skip_ws(sc)
               if (is_ident_start(peek(sc))) then
                  sc%i = sc%i + 1
                  do while (is_ident_cont(peek(sc)))
                     sc%i = sc%i + 1
                  end do
               end if
            end if
            if (parens > 0 .and. .not. sc%hard) call release_parens(sc, parens)
            return
         end if
         sc%i = mark
      end if
      c = peek(sc)
      if (parens > 0 .and. (c == '"' .or. c == '`' .or. c == ')')) then
         call release_parens(sc, parens)
         return
      end if
      if (is_ident_start(c)) then
         call read_ident(sc, tok, err)
         if (err == CAPNP_OK) call miss_name(sc, tok, parens)
         return
      end if
      if (parens > 0) call release_parens(sc, parens)
   end subroutine miss_other

   !> True when a parenthesized value is not stored. Junk stays under the cursor.
   function paren_not_stored(sc, err) result(stop)
      type(scan_t), intent(inout) :: sc
      integer, intent(out) :: err
      logical :: stop
      integer :: mark, at
      logical :: was
      character(len=1) :: c
      stop = .false.
      err = CAPNP_OK
      mark = sc%i
      call skip_ws(sc)
      if (peek(sc) /= '(') then
         sc%i = mark
         return
      end if
      was = sc%hard
      call take_paren_group(sc)
      if (sc%hard .and. .not. was) then
         sc%hard = was
         sc%i = mark
         return
      end if
      call skip_ws(sc)
      c = peek(sc)
      if (c == ',' .or. c == ')' .or. c == ']' .or. c == achar(0)) then
         sc%i = mark
         return
      end if
      at = sc%i
      if (tail_is_hard(sc)) then
         sc%hard = .true.
         sc%i = mark
         err = CAPNP_ERR_ARG
         stop = .true.
         return
      end if
      sc%i = at
      call drop_lists_through(sc)
      err = CAPNP_ERR_ARG
      stop = .true.
   end function paren_not_stored

   !> A suffix or a lexer rejection after a finished group prints nothing.
   function tail_is_hard(sc) result(y)
      type(scan_t), intent(inout) :: sc
      logical :: y
      character(len=1) :: c
      y = .false.
      c = peek(sc)
      if (c == '(' .or. c == '`' .or. c == "'" .or. c == '{' .or. c == '}' .or. &
          c == ';' .or. c == achar(92)) then
         y = .true.
         return
      end if
      if (c /= '.') return
      sc%i = sc%i + 1
      call skip_ws(sc)
      if (is_ident_start(peek(sc))) then
         y = .true.
         return
      end if
      do while (capnp_dec_digit(peek(sc)) >= 0)
         sc%i = sc%i + 1
      end do
      if (is_ident_start(peek(sc))) y = .true.
   end function tail_is_hard

   !> Lists inside a skipped group are not the next value.
   subroutine drop_lists_through(sc)
      type(scan_t), intent(inout) :: sc
      do while (sc%list_next <= sc%list_n)
         if (sc%list_at(sc%list_next) >= sc%i) return
         sc%list_next = sc%list_next + 1
      end do
   end subroutine drop_lists_through

   !> `. name` and import on an unknown field still adopt the struct.
   function unknown_adopts(text, at) result(y)
      character(len=*), intent(in) :: text
      integer, intent(in) :: at
      logical :: y
      integer :: i, n
      character(len=1) :: c
      y = .false.
      n = len(text)
      i = at
      do while (i <= n)
         c = text(i:i)
         if (c /= ' ' .and. c /= achar(9) .and. c /= achar(10) .and. &
             c /= achar(13)) exit
         i = i + 1
      end do
      if (i > n) return
      c = text(i:i)
      if (c == '.') then
         i = i + 1
         if (i > n) return
         c = text(i:i)
         if (c /= ' ' .and. c /= achar(9) .and. c /= achar(10) .and. &
             c /= achar(13)) return
         do while (i <= n)
            c = text(i:i)
            if (c /= ' ' .and. c /= achar(9) .and. c /= achar(10) .and. &
                c /= achar(13)) exit
            i = i + 1
         end do
         if (i > n) return
         y = is_ident_start(text(i:i))
         return
      end if
      if (i + 5 <= n) then
         if (text(i:i + 5) == 'import') y = .true.
      end if
   end function unknown_adopts

   !> Skip the value of an unknown field. `clean` is false when junk follows it.
   subroutine skip_field_value(sc, clean)
      type(scan_t), intent(inout) :: sc
      logical, intent(out) :: clean
      integer :: depth, mark
      character(len=1) :: c, q
      logical :: esc
      clean = .true.
      mark = sc%i
      call skip_ws(sc)
      if (rejected_blob(sc) .or. lex_hard(sc) .or. broken_prefix(sc)) then
         sc%hard = .true.
         clean = .false.
         return
      end if
      c = peek(sc)
      if (c == ',' .or. c == ')' .or. c == ']' .or. c == achar(0)) then
         clean = .false.
         return
      end if
      if (c == '0') then
         if (sc%i < sc%n) then
            q = sc%s(sc%i + 1:sc%i + 1)
            if (q == '8' .or. q == '9') then
               ! `08` is the token 0. The next digit is a second token.
               clean = .false.
               call skip_to_delim(sc)
               call drop_skipped_lists(sc, mark)
               return
            end if
         end if
      end if
      call consume_primary(sc)
      if (sc%hard) then
         call drop_skipped_lists(sc, mark)
         return
      end if
      do
         call skip_ws(sc)
         c = peek(sc)
         if (c == '.') then
            sc%i = sc%i + 1
            if (is_ident_start(peek(sc))) then
               sc%i = sc%i + 1
               do while (is_ident_cont(peek(sc)))
                  sc%i = sc%i + 1
               end do
            end if
            cycle
         else if (c == '(') then
            depth = 0
            q = achar(0)
            esc = .false.
            do
               if (sc%i > sc%n) exit
               c = peek(sc)
               sc%i = sc%i + 1
               if (q /= achar(0)) then
                  if (esc) then
                     esc = .false.
                  else if (c == achar(92)) then
                     esc = .true.
                  else if (c == q) then
                     q = achar(0)
                  end if
                  cycle
               end if
               if (c == "'") then
                  sc%hard = .true.
                  return
               else if (c == '"') then
                  q = c
               else if (c == '(') then
                  depth = depth + 1
               else if (c == ')') then
                  depth = depth - 1
                  if (depth == 0) exit
               end if
            end do
            cycle
         end if
         exit
      end do
      call skip_ws(sc)
      c = peek(sc)
      if (c == ',' .or. c == ')' .or. c == ']' .or. c == achar(0)) then
         call drop_skipped_lists(sc, mark)
         return
      end if
      clean = .false.
      call skip_to_delim(sc)
      call drop_skipped_lists(sc, mark)
   end subroutine skip_field_value

   subroutine consume_primary(sc)
      type(scan_t), intent(inout) :: sc
      integer :: depth
      character(len=1) :: c, q
      logical :: esc
      call skip_ws(sc)
      c = peek(sc)
      if (blob_at(sc)) then
         call consume_blob(sc)
         return
      end if
      if (c == '(' .or. c == '[') then
         depth = 0
         q = achar(0)
         esc = .false.
         do
            if (sc%i > sc%n) return
            c = peek(sc)
            sc%i = sc%i + 1
            if (q /= achar(0)) then
               if (esc) then
                  esc = .false.
               else if (c == achar(92)) then
                  esc = .true.
               else if (c == q) then
                  q = achar(0)
               end if
               cycle
            end if
            if (c == "'") then
               sc%hard = .true.
               return
            else if (c == '#') then
               do while (sc%i <= sc%n .and. peek(sc) /= achar(10))
                  sc%i = sc%i + 1
               end do
            else if (c == '`') then
               do while (sc%i <= sc%n)
                  if (peek(sc) == achar(10) .or. peek(sc) == achar(13)) exit
                  sc%i = sc%i + 1
               end do
            else if (c == '"') then
               q = c
            else if (c == '(' .or. c == '[') then
               depth = depth + 1
            else if (c == ')' .or. c == ']') then
               depth = depth - 1
               if (depth == 0) return
            end if
         end do
      else if (c == "'") then
         sc%hard = .true.
         return
      else if (c == '"' .or. c == '`') then
         q = c
         sc%i = sc%i + 1
         do while (sc%i <= sc%n .and. peek(sc) /= q)
            if (q == '"' .and. peek(sc) == achar(92)) sc%i = sc%i + 1
            sc%i = sc%i + 1
         end do
         if (sc%i <= sc%n) sc%i = sc%i + 1
      else
         sc%i = sc%i + 1
         do
            c = peek(sc)
            if (c == ',' .or. c == ')' .or. c == ']' .or. c == '(' .or. c == '.' .or. &
                c == '#' .or. c == '`' .or. c == ' ' .or. c == achar(9) .or. &
                c == achar(10) .or. c == achar(0)) return
            sc%i = sc%i + 1
         end do
      end if
   end subroutine consume_primary

   !> True when `.name` and `(...)` suffixes end at a separator.
   !> `foo.bar.baz` and `foo() (x)` are one value. `foo() junk` is not.
   function closed_suffix(sc) result(y)
      type(scan_t), intent(inout) :: sc
      logical :: y, got, was
      integer :: mark
      character(len=1) :: c
      y = .false.
      got = .false.
      mark = sc%i
      was = sc%hard
      do
         call skip_ws(sc)
         c = peek(sc)
         if (c == '.') then
            sc%i = sc%i + 1
            call skip_ws(sc)
            if (.not. is_ident_start(peek(sc))) then
               sc%hard = was
               sc%i = mark
               return
            end if
            sc%i = sc%i + 1
            do while (is_ident_cont(peek(sc)))
               sc%i = sc%i + 1
            end do
            got = .true.
         else if (c == '(') then
            call take_paren_group(sc)
            if (sc%hard .and. .not. was) then
               sc%i = mark
               return
            end if
            got = .true.
         else
            exit
         end if
      end do
      if (got) then
         call skip_ws(sc)
         c = peek(sc)
         y = c == ',' .or. c == ')' .or. c == ']' .or. c == achar(0)
      end if
      sc%hard = was
      sc%i = mark
   end function closed_suffix

   !> A finished value followed by a closed `(` is an application.
   !> More tokens after that group are a parse error, so the message stays.
   subroutine unfinished_value(sc, err)
      type(scan_t), intent(inout) :: sc
      integer, intent(out) :: err
      integer :: mark
      logical :: was
      character(len=1) :: c
      err = CAPNP_ERR_ARG
      if (peek(sc) /= '(') return
      mark = sc%i
      was = sc%hard
      if (closed_suffix(sc)) then
         sc%hard = .true.
         return
      end if
      sc%hard = was
      sc%i = mark
   end subroutine unfinished_value

   !> True when the value at `at` is `-.name`. That is not a member.
   function dash_dot_at(sc, at) result(y)
      type(scan_t), intent(in) :: sc
      integer, intent(in) :: at
      logical :: y
      integer :: j
      character(len=1) :: c
      y = .false.
      j = at
      do while (j <= sc%n)
         c = sc%s(j:j)
         if (c /= ' ' .and. c /= achar(9) .and. c /= achar(10) .and. &
             c /= achar(13)) exit
         j = j + 1
      end do
      if (j > sc%n) return
      if (sc%s(j:j) /= '-') return
      j = j + 1
      do while (j <= sc%n)
         c = sc%s(j:j)
         if (c /= ' ' .and. c /= achar(9) .and. c /= achar(10) .and. &
             c /= achar(13)) exit
         j = j + 1
      end do
      if (j <= sc%n) y = sc%s(j:j) == '.'
   end function dash_dot_at

   !> `-foo` is a signed name. `-inf` and `-(1)` are not.
   function minus_name_at(sc, at) result(y)
      type(scan_t), intent(in) :: sc
      integer, intent(in) :: at
      logical :: y
      integer :: j
      character(len=1) :: c
      y = .false.
      j = at
      do while (j <= sc%n)
         c = sc%s(j:j)
         if (c /= ' ' .and. c /= achar(9) .and. c /= achar(10) .and. &
             c /= achar(13)) exit
         j = j + 1
      end do
      if (j > sc%n) return
      if (sc%s(j:j) /= '-') return
      j = j + 1
      do while (j <= sc%n)
         c = sc%s(j:j)
         if (c /= ' ' .and. c /= achar(9) .and. c /= achar(10) .and. &
             c /= achar(13)) exit
         j = j + 1
      end do
      if (j > sc%n) return
      if (.not. is_ident_start(sc%s(j:j))) return
      if (j + 2 <= sc%n) then
         if (sc%s(j:j + 2) == 'inf') then
            if (j + 3 > sc%n) return
            if (.not. is_ident_cont(sc%s(j + 3:j + 3))) return
         end if
      end if
      y = .true.
   end function minus_name_at

   !> A chain of `.name` and `(...)`, then only whitespace.
   !> `foo() junk` stays false. `foo.bar.baz` and `foo().bar` are true.
   function application_tail(body) result(y)
      character(len=*), intent(in) :: body
      logical :: y
      y = member_chain_closed(body)
   end function application_tail

   !> True when the value at `at` is `+(` or `-(`.
   function sign_group_at(sc, at) result(y)
      type(scan_t), intent(in) :: sc
      integer, intent(in) :: at
      logical :: y
      integer :: j
      character(len=1) :: c
      y = .false.
      j = at
      do while (j <= sc%n)
         c = sc%s(j:j)
         if (c /= ' ' .and. c /= achar(9) .and. c /= achar(10) .and. &
             c /= achar(13)) exit
         j = j + 1
      end do
      if (j > sc%n) return
      c = sc%s(j:j)
      if (c /= '+' .and. c /= '-') return
      j = j + 1
      do while (j <= sc%n)
         c = sc%s(j:j)
         if (c /= ' ' .and. c /= achar(9) .and. c /= achar(10) .and. &
             c /= achar(13)) exit
         j = j + 1
      end do
      if (j > sc%n) return
      y = sc%s(j:j) == '('
   end function sign_group_at

   !> True when the value at `at` opens with a sigil.
   !> `@4 (x)` keeps the message. The union group arm stays unset.
   function sigil_value_at(sc, at) result(y)
      type(scan_t), intent(in) :: sc
      integer, intent(in) :: at
      logical :: y
      integer :: j
      character(len=1) :: c
      y = .false.
      j = at
      do while (j <= sc%n)
         c = sc%s(j:j)
         if (c /= ' ' .and. c /= achar(9) .and. c /= achar(10) .and. &
             c /= achar(13)) exit
         j = j + 1
      end do
      if (j > sc%n) return
      y = sigil_char(sc%s(j:j))
   end function sigil_value_at

   !> True when the value at `at` opens with `(`. The cursor stays put.
   function value_opens_paren(sc, at, open_at) result(y)
      type(scan_t), intent(in) :: sc
      integer, intent(in) :: at
      integer, intent(out), optional :: open_at
      logical :: y
      integer :: j
      character(len=1) :: c
      y = .false.
      if (present(open_at)) open_at = at
      j = at
      do while (j <= sc%n)
         c = sc%s(j:j)
         if (c /= ' ' .and. c /= achar(9) .and. c /= achar(10) .and. &
             c /= achar(13)) exit
         j = j + 1
      end do
      if (j > sc%n) return
      y = sc%s(j:j) == '('
      if (y .and. present(open_at)) open_at = j
   end function value_opens_paren

   function value_closed(sc) result(y)
      type(scan_t), intent(inout) :: sc
      logical :: y
      character(len=1) :: c
      c = peek(sc)
      if (c /= ',' .and. c /= ')' .and. c /= ']') call skip_ws(sc)
      c = peek(sc)
      y = c == ',' .or. c == ')' .or. c == ']'
   end function value_closed

   !> Magnitude 0..2^63 of a negative integer literal. The lexer wraps mod 2^64.
   function neg_magnitude_ok(tok, mag) result(y)
      character(len=*), intent(in) :: tok
      integer(int64), intent(in) :: mag
      logical :: y
      integer(int64), parameter :: sign = int(z'8000000000000000', int64)
      y = .false.
      if (len(tok) < 2) return
      if (tok(1:1) /= '-') return
      if (.not. text_int_body(tok(2:))) return
      if (iand(mag, sign) /= 0_int64 .and. mag /= sign) return
      y = .true.
   end function neg_magnitude_ok

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function text_int_body(body) result(y)
      character(len=*), intent(in) :: body
      logical :: y
      integer :: i
      y = .false.
      if (len(body) == 0) return
      if (len(body) >= 2) then
         if (body(1:1) == '0' .and. &
             (body(2:2) == 'x' .or. body(2:2) == 'X')) then
         if (len(body) < 3) return
         do i = 3, len(body)
            if (capnp_hex_digit(body(i:i)) < 0) return
         end do
         y = .true.
         return
         end if
      end if
      if (body(1:1) == '0' .and. len(body) >= 2) then
         do i = 2, len(body)
            if (capnp_oct_digit(body(i:i)) < 0) return
         end do
         y = .true.
         return
      end if
      do i = 1, len(body)
         if (body(i:i) < '0' .or. body(i:i) > '9') return
      end do
      y = .true.
   end function text_int_body

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function is_lex_ws(c) result(y)
      character(len=1), intent(in) :: c
      logical :: y
      y = c == ' ' .or. c == achar(9) .or. c == achar(10) .or. c == achar(11) .or. &
          c == achar(12) .or. c == achar(13)
   end function is_lex_ws

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function is_ident_start(c) result(y)
      character(len=1), intent(in) :: c
      logical :: y
      y = (c >= 'A' .and. c <= 'Z') .or. (c >= 'a' .and. c <= 'z') .or. c == '_'
   end function is_ident_start

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function is_ident_cont(c) result(y)
      character(len=1), intent(in) :: c
      logical :: y
      y = is_ident_start(c) .or. (c >= '0' .and. c <= '9')
   end function is_ident_cont

   !> A byte the Cap'n Proto 1.4.0 lexer can put inside a parenthesized token.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function token_byte(c) result(y)
      character(len=1), intent(in) :: c
      logical :: y
      y = is_ident_cont(c) .or. index('!$%&*+-./:<=>?@^|~()[],', c) > 0
   end function token_byte

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function has_alpha_non_hex(tok) result(y)
      character(len=*), intent(in) :: tok
      logical :: y
      integer :: k
      y = .false.
      if (len(tok) == 0) return
      k = 1
      if (tok(1:1) == '+' .or. tok(1:1) == '-') k = 2
      if (k > len(tok)) return
      if (is_ident_start(tok(k:k))) y = .true.
   end function has_alpha_non_hex

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function float_from_int(tok) result(y)
      character(len=*), intent(in) :: tok
      logical :: y
      integer :: i, k
      character(len=1) :: c
      y = .false.
      if (len(tok) == 0) return
      k = 1
      if (tok(1:1) == '+' .or. tok(1:1) == '-') k = 2
      if (k > len(tok)) return
      if (k + 1 <= len(tok)) then
         if (tok(k:k) == '0' .and. (tok(k + 1:k + 1) == 'x' .or. tok(k + 1:k + 1) == 'X')) then
            y = .true.
            return
         end if
      end if
      do i = k, len(tok)
         c = tok(i:i)
         if (c < '0' .or. c > '9') return
      end do
      y = .true.
   end function float_from_int

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function is_num_start(c) result(y)
      character(len=1), intent(in) :: c
      logical :: y
      y = (c >= '0' .and. c <= '9') .or. c == '+' .or. c == '-' .or. c == '.'
   end function is_num_start

   !> True when the next token is a name. Cap'n Proto treats that as an
   !> external constant and throws before printing the message.
   function ident_start(sc) result(y)
      type(scan_t), intent(in) :: sc
      logical :: y
      character(len=1) :: c
      integer :: i
      y = .false.
      i = sc%i
      do while (i <= sc%n)
         c = sc%s(i:i)
         if (c /= ' ' .and. c /= achar(9) .and. c /= achar(10) .and. c /= achar(13)) exit
         i = i + 1
      end do
      if (i > sc%n) return
      c = sc%s(i:i)
      y = (c >= 'A' .and. c <= 'Z') .or. (c >= 'a' .and. c <= 'z') .or. c == '_'
   end function ident_start

   !> True when the last encode met an interface value. The capnp tool
   !> cannot read one without a capability table.
   function capnp_text_saw_capability() result(y)
      logical :: y
      y = last_cap
   end function capnp_text_saw_capability

   function capnp_text_hard_failed() result(y)
      logical :: y
      y = last_hard
   end function capnp_text_hard_failed

   !> False when the wire list cannot be read as this element type.
   function list_readable(et, lst) result(ok)
      type(capnp_ptr_t), intent(in) :: et, lst
      logical :: ok
      integer :: tw, expect
      tw = type_which(et)
      select case (tw)
      case (TYPE_STRUCT)
         expect = CAPNP_SZ_COMPOSITE
      case (TYPE_LIST, TYPE_TEXT, TYPE_DATA, TYPE_ANY_POINTER, TYPE_INTERFACE)
         expect = CAPNP_SZ_PTR
      case default
         expect = capnp_codec_elem_esize(tw)
      end select
      if (expect < 0) then
         ok = .false.
      else
         ok = capnp_list_fits(lst, expect)
      end if
   end function list_readable

   !> 1.4.0 message scan. '(' and ')' count, and '#' starts a comment,
   !> including inside a string. endpos is the next top-level '(' or len+1.
   subroutine capnp_text_blind_end(text, from, endpos)
      character(len=*), intent(in) :: text
      integer, intent(in) :: from
      integer, intent(out) :: endpos
      integer :: i, n, depth
      logical :: saw, in_cmt
      character(len=1) :: c
      n = len(text)
      endpos = n + 1
      i = max(from, 1)
      depth = 0
      saw = .false.
      in_cmt = .false.
      do while (i <= n)
         c = text(i:i)
         if (in_cmt) then
            if (c == achar(10)) in_cmt = .false.
            i = i + 1
            cycle
         end if
         if (c == '#') then
            in_cmt = .true.
            i = i + 1
         else if (c == '(') then
            if (depth == 0 .and. saw) then
               endpos = i
               return
            end if
            depth = depth + 1
            i = i + 1
         else if (c == ')') then
            if (depth > 0) then
               depth = depth - 1
               if (depth == 0) saw = .true.
            end if
            i = i + 1
         else
            i = i + 1
         end if
      end do
   end subroutine capnp_text_blind_end

   !> True when [from, to] is 1 or more parenthesized groups.
   !> A '.' name chain may follow a group, and another group may follow
   !> that chain. A missing name after '.' leaves ok false.
   !> A string hides a parenthesis. Whitespace, a BOM, and a comment are
   !> skipped. Any other token leaves ok false.
   subroutine capnp_text_paren_groups(text, from, to, ok)
      character(len=*), intent(in) :: text
      integer, intent(in) :: from, to
      logical, intent(out) :: ok
      integer :: i, n, close_at, err
      logical :: any, named
      character(len=1) :: c
      ok = .false.
      any = .false.
      n = len(text)
      i = max(from, 1)
      do while (i <= to .and. i <= n)
         call skip_group_gap(text, i, to)
         if (i > to .or. i > n) exit
         c = text(i:i)
         if (c == '(') then
            call match_close(text, i, close_at, err)
            if (err /= CAPNP_OK .or. close_at > to) return
            any = .true.
            i = close_at + 1
         else if (c == '.' .and. any) then
            call take_group_name(text, i, to, named)
            if (.not. named) return
         else
            return
         end if
      end do
      ok = any
   end subroutine capnp_text_paren_groups

   !> Advance past whitespace, a '#' comment, and a UTF-8 BOM.
   !> i stays at the next token or at to + 1.
   subroutine skip_group_gap(text, i, to)
      character(len=*), intent(in) :: text
      integer, intent(inout) :: i
      integer, intent(in) :: to
      integer :: n
      n = len(text)
      do
         if (i > to .or. i > n) return
         if (is_lex_ws(text(i:i))) then
            i = i + 1
         else if (text(i:i) == '#') then
            i = i + 1
            do while (i <= to .and. i <= n)
               if (text(i:i) == achar(10)) exit
               i = i + 1
            end do
            if (i <= to .and. i <= n) i = i + 1
         else if (i + 2 <= to .and. i + 2 <= n) then
            if (text(i:i + 2) == char(239)//char(187)//char(191)) then
               i = i + 3
            else
               return
            end if
         else
            return
         end if
      end do
   end subroutine skip_group_gap

   !> Consume 1 or more '.' name pieces. A missing name leaves ok false.
   !> i moves past the chain when ok is true.
   subroutine take_group_name(text, i, to, ok)
      character(len=*), intent(in) :: text
      integer, intent(inout) :: i
      integer, intent(in) :: to
      logical, intent(out) :: ok
      integer :: n
      character(len=1) :: c
      ok = .false.
      n = len(text)
      if (i > to .or. i > n) return
      if (text(i:i) /= '.') return
      do
         if (i > to .or. i > n) exit
         if (text(i:i) /= '.') exit
         i = i + 1
         call skip_group_gap(text, i, to)
         if (i > to .or. i > n) then
            ok = .false.
            return
         end if
         c = text(i:i)
         if (.not. is_ident_start(c)) then
            ok = .false.
            return
         end if
         ok = .true.
         i = i + 1
         do while (i <= to .and. i <= n)
            if (.not. is_ident_cont(text(i:i))) exit
            i = i + 1
         end do
         call skip_group_gap(text, i, to)
      end do
   end subroutine take_group_name

   !> True when the 1.4.0 lexer accepts every token in text.
   subroutine capnp_text_lex_ok(text, ok)
      character(len=*), intent(in) :: text
      logical, intent(out) :: ok
      ok = text_lexes(text)
   end subroutine capnp_text_lex_ok

   !> True when no token sits inside 64 parentheses or brackets.
   !> index_lists sets the hard flag for that token and for a 65th opener.
   subroutine capnp_text_depth_ok(text, ok)
      character(len=*), intent(in), target :: text
      logical, intent(out) :: ok
      type(scan_t) :: sc
      integer :: err
      ok = .false.
      sc%s => text
      sc%n = len(text)
      sc%i = 1
      call index_lists(sc, err)
      if (err == CAPNP_ERR_ALLOC) return
      ok = .not. sc%hard
   end subroutine capnp_text_depth_ok

end module capnp_text

submodule (capnp_text) capnp_text_u64
   implicit none
contains
   module function plain_u64_big(text, n, i, iv, d) result(ok)
      character(len=*), intent(in) :: text
      integer, intent(in) :: n
      integer, intent(inout) :: i
      integer(int64), intent(inout) :: iv
      integer(int64), intent(in) :: d
      integer(int64) :: lo, hi
      integer :: c
      logical :: ok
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
   end function plain_u64_big
end submodule capnp_text_u64

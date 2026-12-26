!> Cap'n Proto text format, the struct literals `capnp decode` prints and
!> `capnp encode` reads. Pretty output follows the C++ TextCodec
!> (non-null pointers, every primitive, active union member).
module capnp_text
   use capnp
   use capnp_schema
   use capnp_codec
   use capnp_dynamic, only: capnp_dyn_schema_t
   implicit none
   private

   public :: capnp_text_encode, capnp_text_decode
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

   !> Flags one encode raises while it walks the message.
   type :: enc_flags_t
      !> A pointer has the wrong kind for its schema type.
      logical :: kind_bad = .false.
      !> Output contains `<external capability>`.
      logical :: cap = .false.
   end type enc_flags_t

   type :: piece_t
      character(len=:), allocatable :: s
   end type piece_t

   !> One inline group. The chain keeps these on the heap.
   type :: gwalk_t
      integer :: idx = 0
      integer :: gdepth = 0
      integer :: indent = 0
      integer :: mode = 0
      integer :: i = 0
      integer :: n = 0
      integer :: nf = 0
      integer :: active = -1
      integer :: phase = 0
      type(capnp_ptr_t) :: fl
      type(piece_t), allocatable :: items(:)
      character(len=:), allocatable :: nm
      character(len=:), allocatable :: body
   end type gwalk_t

   !> One inline group on the clear walk. The chain keeps these on the heap.
   type :: cwalk_t
      integer :: idx = 0
      integer :: i = 0
      integer :: nf = 0
      integer :: phase = 0
      type(capnp_ptr_t) :: fl
   end type cwalk_t

   type :: buf_t
      character(len=:), allocatable :: s
      integer :: n = 0
   end type buf_t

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
      !> A bare soft token failed, or the value is not 1 expression that
      !> ends at a comma, a closer, or the end.
      !> parse_struct sets this when its 1 item had no counted name and
      !> stored nothing, and clears it otherwise.
      logical :: syntax = .false.
      !> The current item stored a value.
      logical :: wrote = .false.
      !> 0 is CAPNP_OK. The first soft error stays here while later items run.
      integer :: fault = 0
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
      text = ''
      last_cap = .false.
      if (present(saw_cap)) saw_cap = .false.
      if (.not. schema%loaded) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (idx < 1 .or. idx > size(schema%nodes)) then
         err = CAPNP_ERR_ARG
         return
      end if
      limit = CAPNP_DEFAULT_TRAVERSAL_WORDS
      if (present(traversal_words)) limit = traversal_words
      call guard_traversal(p, limit, err)
      if (err /= CAPNP_OK) return
      if (node_which(schema%nodes(idx)) /= NODE_STRUCT) then
         err = CAPNP_ERR_ARG
         return
      end if
      ind = 1
      if (present(pretty)) then
         if (.not. pretty) ind = 0
      end if
      if (present(brand_env)) env = brand_env
      call enc_struct(flags, schema, idx, p, env, ind, MODE_BARE, 0, 0, text, err)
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
      call enc_list(flags, schema, et, lst, env, ind, MODE_BARE, 0, text, err)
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
      integer :: dw, pw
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
      ! 1.4.0 rejects a character that cannot start a token.
      call lex_token_chars(sc, err)
      if (err /= CAPNP_OK) then
         last_hard = sc%hard
         if (present(hard_failed)) hard_failed = sc%hard
         return
      end if
      ! The 1.6.1 lexer rejects a glued number before it resolves a field.
      call lex_glued_numbers(sc, err)
      if (err /= CAPNP_OK) then
         last_hard = sc%hard
         if (present(hard_failed)) hard_failed = sc%hard
         return
      end if
      call index_lists(sc, err)
      if (err /= CAPNP_OK) then
         last_hard = sc%hard
         if (present(hard_failed)) hard_failed = sc%hard
         return
      end if
      if (present(brand_env)) env = brand_env
      call parse_struct(schema, idx, root, env, sc, 0, err, .false.)
      if (err == CAPNP_OK .and. sc%fault /= CAPNP_OK) err = sc%fault
      last_hard = sc%hard
      if (present(hard_failed)) hard_failed = sc%hard
      if (err /= CAPNP_OK) return
      call skip_ws(sc)
      if (sc%i <= sc%n) err = CAPNP_ERR_ARG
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
         call enc_list(flags, schema, et, q, env, ind, MODE_BARE, 0, text, err)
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
         call enc_struct(flags, schema, idx, q, cenv, ind, MODE_BARE, 0, 0, text, err)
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
      character(len=*), intent(in), target :: text
      logical, intent(out) :: ok
      type(scan_t) :: sc
      integer :: err
      ok = .false.
      sc%s => text
      sc%n = len(text)
      sc%i = 1
      call lex_token_chars(sc, err)
      if (err /= CAPNP_OK) return
      call lex_glued_numbers(sc, err)
      ok = err == CAPNP_OK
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

   subroutine capnp_text_span(text, from, beg, to, err)
      character(len=*), intent(in), target :: text
      integer, intent(in) :: from
      integer, intent(out) :: beg, to
      integer, intent(out) :: err
      type(scan_t) :: sc
      character(len=:), allocatable :: junk
      character(len=1) :: c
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
      if (c == '(' .or. c == '[') then
         call match_close(text, sc%i, to, err)
      else if (c == '"') then
         call read_string(sc, junk, err)
         to = sc%i - 1
      else
         call read_numeric(sc, junk, err)
         to = sc%i - 1
      end if
   end subroutine capnp_text_span

   recursive subroutine enc_struct(flags, schema, idx, p, env, indent, mode, depth, gdepth, out, err)
      type(enc_flags_t), intent(inout) :: flags
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx, indent, mode, depth, gdepth
      type(capnp_ptr_t), intent(in) :: p
      type(capnp_brand_env_t), intent(in) :: env
      character(len=:), allocatable, intent(out) :: out
      integer, intent(out) :: err
      logical, allocatable :: seen(:)
      integer :: stat
      err = CAPNP_OK
      out = ''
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
      call enc_group(flags, schema, idx, p, env, indent, mode, depth, gdepth, seen, out, err)
   end subroutine enc_struct

   !> Double the heap frames of one group walk. The old frames stay put
   !> until the copy has succeeded.
   subroutine grow_gwalk(stk, cap, err)
      type(gwalk_t), pointer, intent(inout) :: stk(:)
      integer, intent(inout) :: cap
      integer, intent(out) :: err
      type(gwalk_t), pointer :: tmp(:)
      integer :: n, stat
      err = CAPNP_OK
      n = cap*2
      allocate (tmp(n), stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      tmp(1:cap) = stk(1:cap)
      deallocate (stk)
      stk => tmp
      cap = n
   end subroutine grow_gwalk

   !> Frames of this walk live on the heap, so a long chain of groups does
   !> not add one call frame per group. seen marks group nodes already
   !> entered. The walk returns CAPNP_ERR_DEPTH at a repeated node.
   recursive subroutine enc_group(flags, schema, idx, p, env, indent, mode, depth, gdepth, seen, &
                                  out, err)
      type(enc_flags_t), intent(inout) :: flags
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx, indent, mode, depth, gdepth
      type(capnp_ptr_t), intent(in) :: p
      type(capnp_brand_env_t), intent(in) :: env
      !> Group nodes already on this walk. The walk returns CAPNP_ERR_DEPTH at a repeated node.
      logical, intent(inout) :: seen(:)
      character(len=:), allocatable, intent(out) :: out
      integer, intent(out) :: err
      type(gwalk_t), pointer :: stk(:)
      type(capnp_ptr_t) :: f
      character(len=:), allocatable :: brought, val
      integer :: sp, cap, stat, fd, gidx, k
      logical :: show, down, done
      err = CAPNP_OK
      out = ''
      done = .false.
      nullify (stk)
      allocate (stk(8), stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      cap = 8
      sp = 1
      stk(1)%idx = idx
      stk(1)%gdepth = gdepth
      stk(1)%indent = indent
      stk(1)%mode = mode
      stk(1)%phase = 0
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
            stk(sp)%phase = 1
            stk(sp)%active = -1
            if (node_struct_discriminant_count(schema%nodes(stk(sp)%idx)) > 0) then
               if (p%kind == CAPNP_PK_NULL) then
                  stk(sp)%active = 0
               else
                  stk(sp)%active = capnp_which(p, int(node_struct_discriminant_offset( &
                                                     schema%nodes(stk(sp)%idx))))
               end if
            end if
            stk(sp)%fl = node_struct_fields(schema%nodes(stk(sp)%idx), err)
            if (err /= CAPNP_OK) exit walk
            stk(sp)%nf = int(capnp_list_len(stk(sp)%fl))
            stk(sp)%i = 0
            stk(sp)%n = 0
            if (allocated(stk(sp)%items)) deallocate (stk(sp)%items)
         end if
         fields: do while (stk(sp)%i < stk(sp)%nf)
            f = capnp_list_get_struct(stk(sp)%fl, stk(sp)%i, err)
            stk(sp)%i = stk(sp)%i + 1
            if (err /= CAPNP_OK) exit walk
            fd = field_discriminant(f)
            if (fd /= NO_DISCRIMINANT) then
               if (fd /= stk(sp)%active) cycle fields
               show = capnp_codec_field_present(f, p, err)
               if (err /= CAPNP_OK) exit walk
               if (fd == 0 .and. .not. show) cycle fields
            else
               show = capnp_codec_field_present(f, p, err)
               if (err /= CAPNP_OK) exit walk
               if (.not. show) cycle fields
            end if
            call field_name(f, stk(sp)%nm, err)
            if (err /= CAPNP_OK) exit walk
            if (field_which(f) == FIELD_GROUP) then
               gidx = capnp_codec_find_id(schema, field_group_type_id(f))
               if (gidx == 0) then
                  err = CAPNP_ERR_ARG
                  exit walk
               end if
               if (sp == cap) then
                  call grow_gwalk(stk, cap, err)
                  if (err /= CAPNP_OK) exit walk
               end if
               stk(sp + 1)%idx = gidx
               stk(sp + 1)%gdepth = stk(sp)%gdepth + 1
               stk(sp + 1)%indent = next_ind(stk(sp)%indent)
               stk(sp + 1)%mode = MODE_PREF
               stk(sp + 1)%phase = 0
               stk(sp + 1)%n = 0
               stk(sp + 1)%i = 0
               if (allocated(stk(sp + 1)%items)) deallocate (stk(sp + 1)%items)
               if (allocated(stk(sp + 1)%nm)) deallocate (stk(sp + 1)%nm)
               if (allocated(stk(sp + 1)%body)) deallocate (stk(sp + 1)%body)
               sp = sp + 1
               down = .true.
               exit fields
            end if
            call enc_field_value(flags, schema, f, p, env, next_ind(stk(sp)%indent), &
                                 MODE_PREF, depth, stk(sp)%gdepth, seen, val, err)
            if (err /= CAPNP_OK) exit walk
            call push(stk(sp)%items, stk(sp)%n, stk(sp)%nm//' = '//val, err)
            if (err /= CAPNP_OK) exit walk
         end do fields
         if (down) cycle walk
         call join_items(stk(sp)%items, stk(sp)%n, stk(sp)%indent, stk(sp)%mode, .true., &
                         stk(sp)%body, err)
         if (err /= CAPNP_OK) exit walk
         brought = '('//stk(sp)%body//')'
         seen(stk(sp)%idx) = .false.
         if (allocated(stk(sp)%items)) deallocate (stk(sp)%items)
         if (allocated(stk(sp)%body)) deallocate (stk(sp)%body)
         if (sp == 1) then
            out = brought
            done = .true.
            exit walk
         end if
         sp = sp - 1
         call push(stk(sp)%items, stk(sp)%n, stk(sp)%nm//' = '//brought, err)
         if (err /= CAPNP_OK) exit walk
      end do walk
      if (.not. done) then
         do k = sp, 1, -1
            if (stk(k)%phase /= 0) seen(stk(k)%idx) = .false.
         end do
      end if
      if (associated(stk)) deallocate (stk)
   end subroutine enc_group

   recursive subroutine enc_field_value(flags, schema, f, p, env, indent, mode, depth, gdepth, &
                                        seen, out, err)
      type(enc_flags_t), intent(inout) :: flags
      type(capnp_dyn_schema_t), intent(in) :: schema
      type(capnp_ptr_t), intent(in) :: f, p
      type(capnp_brand_env_t), intent(in) :: env
      integer, intent(in) :: indent, mode, depth, gdepth
      logical, intent(inout) :: seen(:)
      character(len=:), allocatable, intent(out) :: out
      integer, intent(out) :: err
      type(capnp_ptr_t) :: raw_t, t, q, et, dv
      type(capnp_brand_env_t) :: cenv
      character(len=:), allocatable :: s, esc
      integer(int8), allocatable :: raw(:)
      integer :: tw, idx, ord
      integer(int64) :: off, bits
      err = CAPNP_OK
      out = ''
      if (field_which(f) == FIELD_GROUP) then
         idx = capnp_codec_find_id(schema, field_group_type_id(f))
         if (idx == 0) then
            err = CAPNP_ERR_ARG
            return
         end if
         call enc_group(flags, schema, idx, p, env, indent, mode, depth, gdepth + 1, seen, out, err)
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
         out = 'void'
      case (TYPE_BOOL)
         if (capnp_get_bool(p, off, default=capnp_def_bool(dv))) then
            out = 'true'
         else
            out = 'false'
         end if
      case (TYPE_INT8)
         call capnp_fmt_i64(int(capnp_get_i8(p, off, default=capnp_def_i8(dv)), int64), out)
      case (TYPE_INT16)
         call capnp_fmt_i64(int(capnp_get_i16(p, off*2_int64, default=capnp_def_i16(dv)), int64), out)
      case (TYPE_INT32)
         call capnp_fmt_i64(int(capnp_get_i32(p, off*4_int64, default=capnp_def_i32(dv)), int64), out)
      case (TYPE_INT64)
         call capnp_fmt_i64(capnp_get_i64(p, off*8_int64, default=capnp_def_i64(dv)), out)
      case (TYPE_UINT8)
         call capnp_fmt_u64(int(capnp_get_u8(p, off, default=capnp_def_u8(dv)), int64), out)
      case (TYPE_UINT16, TYPE_ENUM)
         ord = int(capnp_get_u16(p, off*2_int64, default=capnp_def_u16(dv)))
         if (tw == TYPE_ENUM) then
            call enum_text(schema, type_type_id(t), ord, out, err)
         else
            call capnp_fmt_u64(int(ord, int64), out)
         end if
      case (TYPE_UINT32)
         call capnp_fmt_u64(capnp_get_u32(p, off*4_int64, default=capnp_def_u32(dv)), out)
      case (TYPE_UINT64)
         bits = capnp_get_i64(p, off*8_int64, default=capnp_def_i64(dv))
         call capnp_fmt_u64(bits, out)
      case (TYPE_FLOAT32)
         call capnp_fmt_f32(capnp_get_f32(p, off*4_int64, default=capnp_def_f32(dv)), out)
      case (TYPE_FLOAT64)
         call capnp_fmt_f64(capnp_get_f64(p, off*8_int64, default=capnp_def_f64(dv)), out)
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
         call capnp_cescape_text(s, esc, err)
         if (err /= CAPNP_OK) return
         out = '"'//esc//'"'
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
               call capnp_cescape_data(raw, esc, err)
               if (err /= CAPNP_OK) return
            else
               esc = ''
            end if
         else
            call capnp_get_data(p, int(off), raw, err)
            if (err == CAPNP_ERR_KIND) then
               flags%kind_bad = .true.
               err = CAPNP_OK
               raw = [integer(int8) ::]
            end if
            if (err /= CAPNP_OK) return
            call capnp_cescape_data(raw, esc, err)
            if (err /= CAPNP_OK) return
         end if
         out = '"'//esc//'"'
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
         out = '<opaque pointer>'
      case (TYPE_INTERFACE)
         out = '<external capability>'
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
      integer :: n
      err = CAPNP_OK
      out = ''
      if (depth > depth_cap(lst)) then
         err = CAPNP_ERR_DEPTH
         return
      end if
      if (lst%kind /= CAPNP_PK_LIST) then
         if (lst%kind /= CAPNP_PK_NULL) flags%kind_bad = .true.
         out = '[]'
         return
      end if
      et = capnp_brand_resolve(env, raw_et)
      if (.not. list_readable(et, lst)) then
         flags%kind_bad = .true.
         out = '[]'
         return
      end if
      nlen = capnp_list_len(lst)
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
      err = CAPNP_OK
      out = ''
      tw = type_which(et)
      select case (tw)
      case (TYPE_VOID)
         out = 'void'
      case (TYPE_BOOL)
         if (capnp_list_get_bool(lst, i, err)) then
            out = 'true'
         else
            out = 'false'
         end if
      case (TYPE_INT8)
         call capnp_fmt_i64(int(capnp_list_get_i8(lst, i, err), int64), out)
      case (TYPE_INT16)
         call capnp_fmt_i64(int(capnp_list_get_i16(lst, i, err), int64), out)
      case (TYPE_INT32)
         call capnp_fmt_i64(int(capnp_list_get_i32(lst, i, err), int64), out)
      case (TYPE_INT64)
         call capnp_fmt_i64(capnp_list_get_i64(lst, i, err), out)
      case (TYPE_UINT8)
         call capnp_fmt_u64(int(capnp_u_of_i8(capnp_list_get_i8(lst, i, err)), int64), out)
      case (TYPE_UINT16)
         call capnp_fmt_u64(int(capnp_u_of_i16(capnp_list_get_i16(lst, i, err)), int64), out)
      case (TYPE_UINT32)
         bits = capnp_u_of_i32(capnp_list_get_i32(lst, i, err))
         call capnp_fmt_u64(bits, out)
      case (TYPE_UINT64)
         call capnp_fmt_u64(capnp_list_get_i64(lst, i, err), out)
      case (TYPE_FLOAT32)
         call capnp_fmt_f32(capnp_list_get_f32(lst, i, err), out)
      case (TYPE_FLOAT64)
         call capnp_fmt_f64(capnp_list_get_f64(lst, i, err), out)
      case (TYPE_ENUM)
         ord = capnp_u_of_i16(capnp_list_get_i16(lst, i, err))
         if (err /= CAPNP_OK) return
         call enum_text(schema, type_type_id(et), ord, out, err)
      case (TYPE_TEXT)
         call capnp_list_get_text(lst, int(i), s, err)
         if (err /= CAPNP_OK) return
         call capnp_cescape_text(s, esc, err)
         if (err /= CAPNP_OK) return
         out = '"'//esc//'"'
      case (TYPE_DATA)
         call capnp_get_data(lst, int(i), raw, err)
         if (err /= CAPNP_OK) return
         call capnp_cescape_data(raw, esc, err)
         if (err /= CAPNP_OK) return
         out = '"'//esc//'"'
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
         out = '<opaque pointer>'
      case (TYPE_INTERFACE)
         out = '<external capability>'
         flags%cap = .true.
      case default
         err = CAPNP_ERR_KIND
      end select
   end subroutine enc_element

   !> Zero one inline group so a later assignment replaces it. Wire zeros
   !> read back as schema defaults. seen marks group nodes already on this
   !> walk. The walk returns CAPNP_ERR_DEPTH at a repeated node. Nodes the
   !> walk does not enter do not extend it.
   subroutine clear_inline_group(schema, idx, p, env, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      type(capnp_ptr_t), intent(in) :: p
      type(capnp_brand_env_t), intent(in) :: env
      integer, intent(out) :: err
      logical, allocatable :: seen(:)
      integer :: stat
      err = CAPNP_OK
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
      call clear_inline_group_in(schema, idx, p, env, seen, err)
   end subroutine clear_inline_group

   !> Double the heap frames of one clear walk. The old frames stay put
   !> until the copy has succeeded.
   subroutine grow_cwalk(stk, cap, err)
      type(cwalk_t), pointer, intent(inout) :: stk(:)
      integer, intent(inout) :: cap
      integer, intent(out) :: err
      type(cwalk_t), pointer :: tmp(:)
      integer :: n, stat
      err = CAPNP_OK
      n = cap*2
      allocate (tmp(n), stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      tmp(1:cap) = stk(1:cap)
      deallocate (stk)
      stk => tmp
      cap = n
   end subroutine grow_cwalk

   !> Frames of this walk live on the heap, so a chain of groups does not
   !> add 1 call frame per group. seen marks group nodes already entered.
   !> The walk returns CAPNP_ERR_DEPTH at a repeated node.
   subroutine clear_inline_group_in(schema, idx, p, env, seen, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      type(capnp_ptr_t), intent(in) :: p
      type(capnp_brand_env_t), intent(in) :: env
      logical, intent(inout) :: seen(:)
      integer, intent(out) :: err
      type(cwalk_t), pointer :: stk(:)
      type(capnp_ptr_t) :: f, t
      integer :: sp, cap, stat, tw, gidx, k, fd
      integer(int64) :: off
      logical :: down
      err = CAPNP_OK
      nullify (stk)
      allocate (stk(8), stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      cap = 8
      sp = 1
      stk(1)%idx = idx
      stk(1)%phase = 0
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
            stk(sp)%phase = 1
            stk(sp)%fl = node_struct_fields(schema%nodes(stk(sp)%idx), err)
            if (err /= CAPNP_OK) exit walk
            stk(sp)%nf = int(capnp_list_len(stk(sp)%fl))
            stk(sp)%i = 0
            if (node_struct_discriminant_count(schema%nodes(stk(sp)%idx)) > 0) then
               call capnp_set_which(p, int(node_struct_discriminant_offset( &
                                           schema%nodes(stk(sp)%idx))), 0, err)
               if (err /= CAPNP_OK) exit walk
            end if
         end if
         do while (stk(sp)%i < stk(sp)%nf)
            f = capnp_list_get_struct(stk(sp)%fl, stk(sp)%i, err)
            stk(sp)%i = stk(sp)%i + 1
            if (err /= CAPNP_OK) exit
            ! 1.4.0 init() clears discriminant 0 and the fields that are
            ! not in the union. Another arm keeps its bits and its pointer.
            fd = field_discriminant(f)
            if (node_struct_discriminant_count(schema%nodes(stk(sp)%idx)) > 0) then
               if (fd /= 0 .and. fd /= NO_DISCRIMINANT) cycle
            end if
            if (field_which(f) == FIELD_GROUP) then
               gidx = capnp_codec_find_id(schema, field_group_type_id(f))
               if (gidx == 0) then
                  err = CAPNP_ERR_ARG
                  exit
               end if
               if (sp >= cap) then
                  call grow_cwalk(stk, cap, err)
                  if (err /= CAPNP_OK) exit
               end if
               sp = sp + 1
               stk(sp)%idx = gidx
               stk(sp)%phase = 0
               stk(sp)%i = 0
               stk(sp)%nf = 0
               down = .true.
               exit
            end if
            if (field_which(f) /= FIELD_SLOT) cycle
            t = field_slot_type(f, err)
            if (err /= CAPNP_OK) exit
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
            if (err /= CAPNP_OK) exit
         end do
         if (err /= CAPNP_OK) exit walk
         if (down) cycle walk
         seen(stk(sp)%idx) = .false.
         sp = sp - 1
         if (sp < 1) exit walk
      end do walk
      if (err /= CAPNP_OK) then
         do k = sp, 1, -1
            if (stk(k)%phase >= 1) seen(stk(k)%idx) = .false.
         end do
      end if
      if (associated(stk)) deallocate (stk)
   end subroutine clear_inline_group_in

   !> A non-literal name sets hard when that name ends the item.
   !> A later token is a parse error, so that name is not resolved.
   !> A finished member, application, import, embed, or absolute name sets hard.
   !> true, false, void, nan, and inf stay a type mismatch.
   subroutine shorthand_name(sc)
      type(scan_t), intent(inout) :: sc
      if (sc%hard) return
      if (unresolved_value(sc)) then
         sc%hard = .true.
         return
      end if
      if (.not. ident_start(sc)) return
      if (literal_here(sc)) return
      if (ident_closed(sc)) sc%hard = .true.
   end subroutine shorthand_name

   !> Assign the struct or group's first field from one un-named value.
   recursive subroutine parse_first_field(schema, idx, p, env, sc, depth, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx, depth
      type(capnp_ptr_t), intent(in) :: p
      type(capnp_brand_env_t), intent(in) :: env
      type(scan_t), intent(inout) :: sc
      integer, intent(out) :: err
      type(capnp_ptr_t) :: fl, f, slot
      integer :: fd, tw, value_err
      err = CAPNP_OK
      fl = node_struct_fields(schema%nodes(idx), err)
      if (err /= CAPNP_OK) return
      if (capnp_list_len(fl) < 1) then
         err = CAPNP_ERR_ARG
         return
      end if
      f = capnp_list_get_struct(fl, 0, err)
      if (err /= CAPNP_OK) return
      ! 1 level only. A scalar or text field accepts a bare value.
      ! A group, a struct, a list, data, or an enum rejects a bare value.
      ! A non-literal name is an external constant. A literal name stays
      ! unset, and the message is still printed.
      if (field_which(f) == FIELD_GROUP) then
         call shorthand_name(sc)
         err = CAPNP_ERR_ARG
         return
      end if
      slot = field_slot_type(f, err)
      if (err /= CAPNP_OK) return
      ! A generic parameter uses the binding. Text shorthand then stores.
      slot = capnp_brand_resolve(env, slot)
      tw = type_which(slot)
      select case (tw)
      case (TYPE_VOID, TYPE_BOOL, TYPE_INT8, TYPE_INT16, TYPE_INT32, TYPE_INT64, &
            TYPE_UINT8, TYPE_UINT16, TYPE_UINT32, TYPE_UINT64, TYPE_FLOAT32, &
            TYPE_FLOAT64, TYPE_TEXT)
      case (TYPE_ENUM, TYPE_STRUCT, TYPE_LIST, TYPE_DATA)
         call shorthand_name(sc)
         err = CAPNP_ERR_ARG
         return
      case default
         err = CAPNP_ERR_ARG
         return
      end select
      fd = field_discriminant(f)
      call parse_field_value(schema, idx, f, p, env, sc, depth, err)
      value_err = err
      ! setInUnion writes the discriminant after the value is stored.
      ! The previous arm's bits stay.
      if (fd /= NO_DISCRIMINANT .and. sc%wrote) then
         call capnp_set_which(p, int(node_struct_discriminant_offset( &
            schema%nodes(idx))), fd, err)
         if (err /= CAPNP_OK) return
      end if
      err = value_err
   end subroutine parse_first_field

   !> Items inside the current parentheses. A trailing comma is not an item.
   !> (,) is 1 empty item. () is 0 items.
   subroutine paren_item_count(sc, n_item, sole_empty)
      type(scan_t), intent(in) :: sc
      integer, intent(out) :: n_item
      logical, intent(out) :: sole_empty
      integer :: i, depth, nseg
      logical :: in_str, in_raw, in_cmt, last_tok, prev_tok, saw_comma
      character(len=1) :: c
      i = sc%i
      depth = 0
      nseg = 1
      in_str = .false.
      in_raw = .false.
      in_cmt = .false.
      last_tok = .false.
      prev_tok = .false.
      saw_comma = .false.
      do while (i <= sc%n)
         c = sc%s(i:i)
         if (in_cmt) then
            i = i + 1
            if (c == achar(10)) in_cmt = .false.
            cycle
         end if
         if (in_str) then
            if (in_raw) then
               i = i + 1
               if (c == achar(10) .or. c == achar(13)) in_str = .false.
               cycle
            end if
            if (c == '\') then
               i = i + 2
               cycle
            end if
            i = i + 1
            if (c == '"') in_str = .false.
            cycle
         end if
         if (c == '#') then
            in_cmt = .true.
            i = i + 1
            cycle
         else if (c == '"' .or. c == '`') then
            in_str = .true.
            in_raw = c == '`'
            last_tok = .true.
            i = i + 1
            cycle
         end if
         if (depth == 0 .and. c == ')') exit
         if (depth == 0 .and. c == ',') then
            prev_tok = last_tok
            last_tok = .false.
            saw_comma = .true.
            nseg = nseg + 1
            i = i + 1
            cycle
         end if
         if (c == '(' .or. c == '[') then
            depth = depth + 1
            last_tok = .true.
         else if ((c == ')' .or. c == ']') .and. depth > 0) then
            depth = depth - 1
            last_tok = .true.
         else if (.not. is_lex_ws(c)) then
            last_tok = .true.
         end if
         i = i + 1
      end do
      if (nseg > 1 .and. .not. last_tok) then
         nseg = nseg - 1
         last_tok = prev_tok
      end if
      if (nseg == 1 .and. .not. last_tok .and. .not. saw_comma) nseg = 0
      n_item = nseg
      sole_empty = saw_comma .and. n_item == 1 .and. .not. last_tok
   end subroutine paren_item_count

   !> True when the parenthesis at the scanner is the whole item.
   !> A later token means the inner value stays unset.
   function paren_covers_item(sc) result(y)
      type(scan_t), intent(in) :: sc
      logical :: y
      integer :: j
      character(len=1) :: c
      y = .false.
      if (peek(sc) /= '(') return
      j = sc%i
      if (.not. skip_balanced(sc%s, sc%n, j)) return
      call adv_gap(sc%s, j)
      if (j > sc%n) then
         y = .true.
         return
      end if
      c = sc%s(j:j)
      y = c == ')' .or. c == ',' .or. c == ']'
   end function paren_covers_item

   !> True when 1 or more covering parentheses contain 2 or more items.
   !> A parenthesis with a later token does not cover, and the result stays false.
   function buried_tuple(sc) result(y)
      type(scan_t), intent(inout) :: sc
      logical :: y
      integer :: saved, n_item
      logical :: sole_empty
      y = .false.
      saved = sc%i
      do
         call skip_ws(sc)
         if (peek(sc) /= '(') exit
         if (.not. paren_covers_item(sc)) exit
         sc%i = sc%i + 1
         call skip_ws(sc)
         call paren_item_count(sc, n_item, sole_empty)
         if (.not. sole_empty .and. n_item >= 2) then
            y = .true.
            exit
         end if
      end do
      sc%i = saved
   end function buried_tuple

   recursive subroutine parse_struct(schema, idx, p, env, sc, depth, err, allow_short)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx, depth
      type(capnp_ptr_t), intent(in) :: p
      type(capnp_brand_env_t), intent(in) :: env
      type(scan_t), intent(inout) :: sc
      integer, intent(out) :: err
      logical, intent(in) :: allow_short
      type(capnp_ptr_t) :: f, slot_t
      character(len=:), allocatable :: name
      integer :: fd, parens, mark, n_items, n_named, tw, n_item, open_at
      logical :: saw_named, positional_ok, named_ok, defer, sole_empty
      err = CAPNP_OK
      n_items = 0
      n_named = 0
      positional_ok = .false.
      if (depth > depth_cap(p)) then
         err = CAPNP_ERR_DEPTH
         return
      end if
      call expect_ch(sc, '(', err)
      if (err /= CAPNP_OK) return
      parens = 0
      saw_named = .false.
      open_at = sc%i - 1
      call skip_ws(sc)
      ! Unwrap a parenthesis only when it is the whole item.
      ! A later token stays outside, so the inner value is not stored.
      ! (,) is 1 empty item and is not a wrapper.
      ! 1 parenthesis around a tuple is opened before the member test.
      do
         call paren_item_count(sc, n_item, sole_empty)
         if (sole_empty) exit
         if (.not. (n_item == 1 .and. paren_covers_item(sc))) exit
         sc%i = sc%i + 1
         parens = parens + 1
         call skip_ws(sc)
      end do
      ! (value).name and (value)(params) are 1 member, and so is either
      ! plus a later token. The root prints the default struct.
      ! A finished member inside a field sets hard. A later token stays soft.
      ! 2 items are a tuple. An unnamed member in that tuple is not resolved.
      if (member_present(sc)) then
         if (.not. (n_item >= 2 .and. .not. sole_empty .and. &
                    .not. suffix_after_open(sc, open_at)) .and. &
             .not. buried_tuple(sc)) then
            if (depth > 0 .and. wrapped_member(sc)) sc%hard = .true.
            err = CAPNP_ERR_ARG
            return
         end if
      end if
      do
         call skip_ws(sc)
         if (peek(sc) == ')') then
            sc%i = sc%i + 1
            exit
         end if
         if (peek(sc) == achar(0)) then
            err = CAPNP_ERR_ARG
            return
         end if
         ! An empty slot is 1 failed item. A trailing comma is not an item.
         if (peek(sc) == ',') then
            if (sc%fault == CAPNP_OK) sc%fault = CAPNP_ERR_ARG
            sc%i = sc%i + 1
            n_items = n_items + 1
            cycle
         end if
         n_items = n_items + 1
         sc%wrote = .false.
         mark = sc%i
         named_ok = .false.
         call read_ident(sc, name, err)
         if (err == CAPNP_OK) then
            call skip_ws(sc)
            if (peek(sc) == '=') then
               sc%i = sc%i + 1
               named_ok = .true.
            else
               sc%i = mark
            end if
         else
            sc%i = mark
            err = CAPNP_OK
         end if
         if (.not. named_ok) then
            ! 1 unnamed value sets the first field only when that value is the sole item.
            if (allow_short .and. .not. saw_named .and. n_items == 1 .and. sole_item(sc)) then
               sc%syntax = .false.
               call parse_first_field(schema, idx, p, env, sc, depth + 1, err)
               call keep_soft(sc, err)
               if (err /= CAPNP_OK) return
               positional_ok = sc%wrote
            else
               call skip_to_delim(sc, err)
               if (err /= CAPNP_OK) return
               if (sc%fault == CAPNP_OK) sc%fault = CAPNP_ERR_ARG
            end if
         else
            saw_named = .true.
            ! `=-1` is one operator, not an equals sign and a unary minus.
            if (is_op_char(peek(sc))) then
               err = CAPNP_ERR_ARG
               return
            end if
            call capnp_codec_find_field(schema, idx, name, f, err)
            if (err /= CAPNP_OK) then
               if (err /= CAPNP_ERR_ARG .or. sc%hard) return
               ! An unknown name leaves this field unset. The value must be
               ! 1 expression, or this item did not parse.
               call unknown_expr(sc, named_ok, err)
               if (err /= CAPNP_OK) return
               if (named_ok) n_named = n_named + 1
               if (sc%fault == CAPNP_OK) sc%fault = CAPNP_ERR_ARG
            else
               defer = .false.
               if (field_which(f) /= FIELD_GROUP) then
                  slot_t = field_slot_type(f, err)
                  if (err /= CAPNP_OK) return
                  tw = type_which(slot_t)
                  defer = tw == TYPE_STRUCT
               end if
               fd = field_discriminant(f)
               sc%syntax = .false.
               sc%wrote = .false.
               call parse_field_value(schema, idx, f, p, env, sc, depth + 1, err)
               call keep_soft(sc, err)
               if (err /= CAPNP_OK) return
               ! A set syntax flag means this item did not parse.
               if (.not. sc%syntax) n_named = n_named + 1
               ! setInUnion writes the discriminant and leaves the previous bits.
               ! A struct arm is selected in parse_field_value, when it is stored.
               if (fd /= NO_DISCRIMINANT .and. .not. defer .and. sc%wrote) then
                  call capnp_set_which(p, int(node_struct_discriminant_offset( &
                     schema%nodes(idx))), fd, err)
                  if (err /= CAPNP_OK) return
               end if
            end if
         end if
         call skip_ws(sc)
         if (peek(sc) == ',') then
            sc%i = sc%i + 1
            cycle
         else if (peek(sc) == ')') then
            sc%i = sc%i + 1
            exit
         else
            err = CAPNP_ERR_ARG
            return
         end if
      end do
      if (parens > 0) call close_parens(sc, parens, err)
      ! 1 item with no counted name and no stored shorthand is not a struct value.
      if (err == CAPNP_OK .and. n_items == 1 .and. n_named == 0 .and. &
          .not. positional_ok) then
         sc%syntax = .true.
      else if (err == CAPNP_OK) then
         sc%syntax = .false.
      end if
   end subroutine parse_struct

   recursive subroutine parse_field_value(schema, owner, f, p, env, sc, depth, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: owner
      type(capnp_ptr_t), intent(in) :: f, p
      type(capnp_brand_env_t), intent(in) :: env
      type(scan_t), intent(inout) :: sc
      integer, intent(in) :: depth
      integer, intent(out) :: err
      type(capnp_ptr_t) :: raw_t, t, q, et, dv
      type(capnp_brand_env_t) :: cenv
      integer :: tw, idx, dw, pw, fd, value_err, at
      integer(int64) :: off
      logical :: closed, clamped
      err = CAPNP_OK
      ! 1.4.0 parses the whole item before it stores a field. A value that
      ! is not 1 expression ending at ',' ')' ']' or the end stays unset,
      ! and a group arm is not selected.
      call value_closed(sc, closed)
      if (sc%hard .or. .not. closed) then
         ! 1 failed item must not keep its struct.
         sc%syntax = .true.
         err = CAPNP_ERR_ARG
         return
      end if
      ! A member, an application, an import, an embed, or an absolute name
      ! does not resolve.
      if (unresolved_value(sc)) then
         sc%hard = .true.
         err = CAPNP_ERR_ARG
         return
      end if
      if (field_which(f) == FIELD_GROUP) then
         idx = capnp_codec_find_id(schema, field_group_type_id(f))
         if (idx == 0) then
            err = CAPNP_ERR_ARG
            return
         end if
         ! The value is 1 expression, so init clears discriminant 0 and
         ! the fields that are not in the union. Another arm keeps its bits.
         call clear_inline_group(schema, idx, p, env, err)
         if (err /= CAPNP_OK) return
         fd = field_discriminant(f)
         if (fd /= NO_DISCRIMINANT) then
            call capnp_set_which(p, int(node_struct_discriminant_offset( &
               schema%nodes(owner))), fd, err)
            if (err /= CAPNP_OK) return
         end if
         call skip_ws(sc)
         at = sc%i
         if (peek(sc) == '(') then
            call parse_struct(schema, idx, p, env, sc, depth, err, .true.)
            ! A later token did not parse. The init stands, and the partial
            ! store does not. A union returns to its default arm.
            if (.not. sc%hard .and. err /= CAPNP_OK) then
               call clear_inline_group(schema, idx, p, env, err)
               if (err /= CAPNP_OK) return
               if (fd /= NO_DISCRIMINANT) then
                  call capnp_set_which(p, int(node_struct_discriminant_offset( &
                     schema%nodes(owner))), 0, err)
                  if (err /= CAPNP_OK) return
               end if
               sc%i = at
               sc%wrote = .true.
               sc%syntax = .false.
               err = CAPNP_ERR_ARG
               return
            end if
         else
            call parse_first_field(schema, idx, p, env, sc, depth + 1, err)
         end if
         value_err = err
         if ((value_err == CAPNP_OK .or. value_err == CAPNP_ERR_ARG) .and. &
             .not. sc%hard) then
            sc%wrote = .true.
            sc%syntax = .false.
         end if
         err = value_err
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
         if (err == CAPNP_OK) sc%wrote = .true.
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
         if (peek(sc) == '(') then
            at = sc%i
            call parse_struct(schema, idx, q, cenv, sc, depth, err, .true.)
            ! A later token inside the parentheses is a parse error.
            ! An inner field that was stored does not adopt this struct.
            if (sc%hard) return
            if (err /= CAPNP_OK) then
               sc%i = at
               return
            end if
            clamped = .false.
         else
            call parse_first_field(schema, idx, q, cenv, sc, depth + 1, err)
            ! A clamped number or a bare exponent is stored. The exit stays 1.
            clamped = err == CAPNP_ERR_ARG .and. sc%wrote .and. .not. sc%hard
            if (err /= CAPNP_OK .and. .not. clamped) return
         end if
         ! 1 failed item leaves the struct unset.
         if (sc%syntax) then
            sc%syntax = .false.
            if (clamped) err = CAPNP_ERR_ARG
            return
         end if
         ! A shorthand that does not match leaves the field at its default.
         if (field_discriminant(f) /= NO_DISCRIMINANT) then
            ! setInUnion writes the discriminant and leaves the previous bits.
            call capnp_set_which(p, int(node_struct_discriminant_offset( &
               schema%nodes(owner))), field_discriminant(f), err)
            if (err /= CAPNP_OK) return
         end if
         call capnp_setp(p, int(off), q, err)
         if (err == CAPNP_OK) sc%wrote = .true.
         if (clamped) err = CAPNP_ERR_ARG
      case default
         dv = field_slot_default(f, err)
         if (err /= CAPNP_OK) return
         call store_scalar(schema, t, p, off, sc, .false., 0_int64, dv, err)
      end select
   end subroutine parse_field_value

   !> True when parentheses around a list hold that 1 list and nothing else.
   subroutine list_wrap_ok(sc, parens, ok)
      type(scan_t), intent(in) :: sc
      integer, intent(in) :: parens
      logical, intent(out) :: ok
      integer :: i, depth, k
      logical :: in_str, in_raw, in_cmt
      character(len=1) :: c
      ok = .false.
      i = sc%i
      if (i > sc%n) return
      if (sc%s(i:i) /= '[') return
      depth = 0
      in_str = .false.
      in_raw = .false.
      in_cmt = .false.
      do
         if (i > sc%n) return
         c = sc%s(i:i)
         if (in_cmt) then
            i = i + 1
            if (c == achar(10)) in_cmt = .false.
            cycle
         end if
         if (in_str) then
            if (in_raw) then
               i = i + 1
               if (c == achar(10) .or. c == achar(13)) in_str = .false.
               cycle
            end if
            if (c == '\') then
               i = i + 2
               cycle
            end if
            i = i + 1
            if (c == '"') in_str = .false.
            cycle
         end if
         if (c == '#') then
            in_cmt = .true.
            i = i + 1
            cycle
         else if (c == '"' .or. c == '`') then
            in_str = .true.
            in_raw = c == '`'
            i = i + 1
            cycle
         end if
         if (c == '(' .or. c == '[') then
            depth = depth + 1
         else if (c == ')' .or. c == ']') then
            if (depth <= 0) return
            depth = depth - 1
            if (depth == 0 .and. c == ']') then
               i = i + 1
               exit
            end if
         end if
         i = i + 1
      end do
      do k = 1, parens
         do
            if (i > sc%n) return
            c = sc%s(i:i)
            if (is_lex_ws(c)) then
               i = i + 1
            else if (c == '#') then
               do
                  i = i + 1
                  if (i > sc%n) return
                  if (sc%s(i:i) == achar(10)) exit
               end do
            else
               exit
            end if
         end do
         if (i <= sc%n) then
            if (sc%s(i:i) == ',') i = i + 1
         end if
         do
            if (i > sc%n) return
            c = sc%s(i:i)
            if (is_lex_ws(c)) then
               i = i + 1
            else if (c == '#') then
               do
                  i = i + 1
                  if (i > sc%n) return
                  if (sc%s(i:i) == achar(10)) exit
               end do
            else
               exit
            end if
         end do
         if (i > sc%n) return
         if (sc%s(i:i) /= ')') return
         i = i + 1
      end do
      ok = .true.
   end subroutine list_wrap_ok

   recursive subroutine parse_list(schema, raw_et, parent, slot, env, sc, depth, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      type(capnp_ptr_t), intent(in) :: raw_et, parent
      integer, intent(in) :: slot, depth
      type(capnp_brand_env_t), intent(in) :: env
      type(scan_t), intent(inout) :: sc
      integer, intent(out) :: err
      type(capnp_ptr_t) :: lst, et
      integer :: n, i, at, parens, open_at
      logical :: wrap_ok, sole_empty
      err = CAPNP_OK
      if (depth > depth_cap(parent)) then
         err = CAPNP_ERR_DEPTH
         return
      end if
      parens = 0
      open_at = sc%i
      call skip_ws(sc)
      ! Unwrap a parenthesis only when it holds 1 item. A tuple stays soft.
      do while (peek(sc) == '(')
         sc%i = sc%i + 1
         call paren_item_count(sc, n, sole_empty)
         if (sole_empty .or. n /= 1) then
            sc%i = sc%i - 1
            exit
         end if
         parens = parens + 1
         call skip_ws(sc)
      end do
      call mark_dot_name(sc)
      if (sc%hard) then
         ! 1 owed ')' is still open, so clear hard and leave this list unset.
         if (parens > 0 .and. .not. dot_finishes_item(sc, parens)) then
            sc%hard = .false.
            sc%i = open_at
         end if
         err = CAPNP_ERR_ARG
         return
      end if
      if (peek(sc) /= '[') then
         ! 1 name that is not true, false, void, nan, or inf is an
         ! external constant. 1.4.0 writes 0 bytes.
         if (lone_external_name(sc, parens)) sc%hard = .true.
         if (parens > 0) sc%i = open_at
         err = CAPNP_ERR_ARG
         return
      end if
      if (parens > 0) then
         call list_wrap_ok(sc, parens, wrap_ok)
         if (.not. wrap_ok) then
            sc%i = open_at
            err = CAPNP_ERR_ARG
            return
         end if
      end if
      call next_list_count(sc, n, err)
      if (err /= CAPNP_OK) return
      et = capnp_brand_resolve(env, raw_et)
      lst = capnp_codec_alloc_list(parent, et, n, schema, err, env=env)
      if (err /= CAPNP_OK) return
      call capnp_setp(parent, slot, lst, err)
      if (err /= CAPNP_OK) return
      sc%i = sc%i + 1
      if (n == 0) then
         call expect_ch(sc, ']', err)
         if (err == CAPNP_OK .and. parens > 0) call close_parens(sc, parens, err)
         return
      end if
      do i = 0, n - 1
         call parse_element(schema, et, lst, int(i, int64), env, sc, depth + 1, err)
         call keep_soft(sc, err)
         if (err /= CAPNP_OK) return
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
      if (err == CAPNP_OK) sc%syntax = .false.
   end subroutine parse_list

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
      integer :: tw, idx, at
      logical :: closed
      err = CAPNP_OK
      call value_closed(sc, closed)
      if (sc%hard .or. .not. closed) then
         sc%syntax = .true.
         err = CAPNP_ERR_ARG
         return
      end if
      if (unresolved_value(sc)) then
         sc%hard = .true.
         err = CAPNP_ERR_ARG
         return
      end if
      tw = type_which(et)
      select case (tw)
      case (TYPE_LIST)
         inner = type_list_element(et, err)
         if (err /= CAPNP_OK) return
         call parse_list(schema, inner, lst, int(i), env, sc, depth, err)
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
         at = sc%i
         call mark_dot_name(sc)
         if (sc%hard) then
            err = CAPNP_ERR_ARG
            return
         end if
         if (peek(sc) == '(') then
            call parse_struct(schema, idx, el, cenv, sc, depth, err, .true.)
         else
            call parse_first_field(schema, idx, el, cenv, sc, depth + 1, err)
         end if
         ! 1 later token leaves this element unset. The next element stays.
         if (.not. sc%hard .and. err /= CAPNP_OK) sc%i = at
      case (TYPE_TEXT, TYPE_DATA, TYPE_VOID, TYPE_BOOL, TYPE_ENUM, &
            TYPE_INT8, TYPE_INT16, TYPE_INT32, TYPE_INT64, &
            TYPE_UINT8, TYPE_UINT16, TYPE_UINT32, TYPE_UINT64, &
            TYPE_FLOAT32, TYPE_FLOAT64)
         dummy = capnp_ptr_t()
         call store_scalar(schema, et, lst, 0_int64, sc, .true., i, dummy, err)
      case default
         err = CAPNP_ERR_KIND
      end select
   end subroutine parse_element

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
      integer :: tw, ord, parens, mark, n_item
      logical :: bv, sole_empty, had_paren
      err = CAPNP_OK
      parens = 0
      call skip_ws(sc)
      mark = sc%i
      ! Unwrap a parenthesis only when it holds 1 item.
      ! 0 items, (,), and 2 or more items stay soft unless a suffix follows.
      do
         if (peek(sc) /= '(') exit
         sc%i = sc%i + 1
         call paren_item_count(sc, n_item, sole_empty)
         if (sole_empty .or. n_item /= 1) then
            ! (tuple).name and (tuple)(params) stay external constants.
            if (suffix_after_items(sc, parens + 1)) then
               sc%hard = .true.
               err = CAPNP_ERR_ARG
               return
            end if
            sc%i = mark
            sc%syntax = .false.
            err = CAPNP_ERR_ARG
            return
         end if
         parens = parens + 1
         call skip_ws(sc)
      end do
      had_paren = parens > 0
      call mark_dot_name(sc)
      if (sc%hard) then
         ! 2 or more items inside () are a soft type mismatch. The name is not resolved.
         ! 1 owed ')' after that suffix is that same soft failure.
         if (outer_tuple(sc, mark)) then
            sc%hard = .false.
            sc%i = mark
         else if (parens > 0 .and. .not. dot_finishes_item(sc, parens)) then
            sc%hard = .false.
            sc%i = mark
         end if
         err = CAPNP_ERR_ARG
         return
      end if
      tw = type_which(t)
      select case (tw)
      case (TYPE_VOID)
         call reject_glued_number(sc, err)
         if (err /= CAPNP_OK) then
            call note_or_expr(sc, parens, mark)
            return
         end if
         call read_ident(sc, tok, err)
         if (err /= CAPNP_OK) then
            call note_or_expr(sc, parens, mark)
            return
         end if
         if (tok /= 'void') then
            ! A suffix on the name sets hard.
            ! A bare true, false, nan, or inf stays soft.
            ! Any other closed name is an external constant.
            ! A second value with no suffix is a soft type mismatch.
            call name_suffix_or_tuple(sc, parens, mark, tok, .true., err)
         else
            call accept_scalar(sc, parens, mark, err)
         end if
      case (TYPE_BOOL)
         call reject_glued_number(sc, err)
         if (err /= CAPNP_OK) then
            call note_or_expr(sc, parens, mark)
            return
         end if
         call read_ident(sc, tok, err)
         if (err /= CAPNP_OK) then
            call note_or_expr(sc, parens, mark)
            return
         end if
         if (tok == 'true') then
            bv = .true.
         else if (tok == 'false') then
            bv = .false.
         else
            call name_suffix_or_tuple(sc, parens, mark, tok, .true., err)
            return
         end if
         call accept_scalar(sc, parens, mark, err)
         if (err /= CAPNP_OK) return
         if (in_list) then
            call capnp_list_set_bool(p, ix, bv, err)
         else
            call capnp_set_bool(p, off, bv, err, default=capnp_def_bool(dv))
         end if
      case (TYPE_INT8, TYPE_INT16, TYPE_INT32, TYPE_INT64)
         call read_one_number(sc, tok, err)
         if (err /= CAPNP_OK) then
            call note_number_fault(sc, parens, mark)
            return
         end if
         call accept_scalar(sc, parens, mark, err)
         if (err /= CAPNP_OK) return
         call capnp_parse_i64(tok, iv, err, allow_octal=.true.)
         if (err /= CAPNP_OK) then
            ! A magnitude past Int64 saturates. Anything else stays zero.
            call capnp_parse_u64(tok, iv, err, allow_octal=.true.)
            if (err /= CAPNP_OK) then
               call mark_unrecognized(sc, tok)
               if (minus_word(tok) .and. .not. had_paren) sc%syntax = .true.
               return
            end if
            if (tok(1:1) == '-') then
               err = CAPNP_ERR_ARG
               return
            end if
            iv = 9223372036854775807_int64
            call capnp_put_signed(p, off, tw, iv, in_list, ix, dv, err)
            if (err == CAPNP_OK .or. err == CAPNP_ERR_ARG) then
               sc%wrote = .true.
               err = CAPNP_ERR_ARG
            end if
            return
         end if
         call capnp_put_signed(p, off, tw, iv, in_list, ix, dv, err)
         if (err == CAPNP_ERR_ARG) sc%wrote = .true.
      case (TYPE_UINT8, TYPE_UINT16, TYPE_UINT32, TYPE_UINT64)
         call read_one_number(sc, tok, err)
         if (err /= CAPNP_OK) then
            call note_number_fault(sc, parens, mark)
            return
         end if
         call accept_scalar(sc, parens, mark, err)
         if (err /= CAPNP_OK) return
         call capnp_parse_u64(tok, uv, err, allow_octal=.true.)
         if (err /= CAPNP_OK) then
            ! A negative token stores 0 when its low 64 bits are at most 2^63.
            ! Any other low 64 bits stay at the field default.
            if (len(tok) > 1) then
               if (tok(1:1) == '-') then
                  call capnp_parse_u64(tok(2:), uv, err, allow_octal=.true.)
                  if (err == CAPNP_OK) then
                     ! Low 64 bits from 1 through 2^63 store 0 and return CAPNP_ERR_ARG.
                     ! Low 64 bits of 0 store 0. Any other pattern is not stored.
                     if (uv > 0_int64 .or. &
                         uv == (-9223372036854775807_int64 - 1_int64)) then
                        uv = 0_int64
                        call capnp_put_unsigned(p, off, tw, uv, in_list, ix, dv, err)
                        if (err == CAPNP_OK) then
                           sc%wrote = .true.
                           err = CAPNP_ERR_ARG
                        end if
                        return
                     end if
                     if (uv == 0_int64) then
                        call capnp_put_unsigned(p, off, tw, uv, in_list, ix, dv, err)
                        if (err == CAPNP_OK) sc%wrote = .true.
                        return
                     end if
                  end if
                  err = CAPNP_ERR_ARG
               end if
            end if
            call mark_unrecognized(sc, tok)
            if (minus_word(tok) .and. .not. had_paren) sc%syntax = .true.
            return
         end if
         ! [2^63, 2^64) is above every narrower unsigned maximum.
         if (uv < 0_int64 .and. tw /= TYPE_UINT64) then
            if (tw == TYPE_UINT8) then
               uv = 255_int64
            else if (tw == TYPE_UINT16) then
               uv = 65535_int64
            else
               uv = 4294967295_int64
            end if
            call capnp_put_unsigned(p, off, tw, uv, in_list, ix, dv, err)
            if (err == CAPNP_OK) then
               sc%wrote = .true.
               err = CAPNP_ERR_ARG
            end if
            return
         end if
         call capnp_put_unsigned(p, off, tw, uv, in_list, ix, dv, err)
         if (err == CAPNP_ERR_ARG) sc%wrote = .true.
      case (TYPE_FLOAT32)
         call read_one_number(sc, tok, err)
         if (err /= CAPNP_OK) then
            call note_number_fault(sc, parens, mark)
            return
         end if
         call accept_scalar(sc, parens, mark, err)
         if (err /= CAPNP_OK) return
         call parse_text_f32(tok, f32v, err)
         if (err /= CAPNP_OK) then
            call mark_unrecognized(sc, tok)
            if (.not. sc%hard .and. bare_exponent(tok)) then
               f32v = 0.0_real32
               if (tok(1:1) == '-') f32v = transfer(ibset(0_int32, 31), f32v)
               if (in_list) then
                  call capnp_list_set_f32(p, ix, f32v, err)
               else
                  call capnp_set_f32(p, off*4_int64, f32v, err, &
                                     default=capnp_def_f32(dv))
               end if
               if (err == CAPNP_OK) then
                  sc%wrote = .true.
                  err = CAPNP_ERR_ARG
               end if
            end if
            if (minus_word(tok) .and. .not. had_paren) sc%syntax = .true.
            return
         end if
         if (in_list) then
            call capnp_list_set_f32(p, ix, f32v, err)
         else
            call capnp_set_f32(p, off*4_int64, f32v, err, default=capnp_def_f32(dv))
         end if
      case (TYPE_FLOAT64)
         call read_one_number(sc, tok, err)
         if (err /= CAPNP_OK) then
            call note_number_fault(sc, parens, mark)
            return
         end if
         call accept_scalar(sc, parens, mark, err)
         if (err /= CAPNP_OK) return
         call parse_text_f64(tok, fv, err)
         if (err /= CAPNP_OK) then
            call mark_unrecognized(sc, tok)
            if (.not. sc%hard .and. bare_exponent(tok)) then
               fv = 0.0_real64
               if (tok(1:1) == '-') fv = transfer(ibset(0_int64, 63), fv)
               if (in_list) then
                  call capnp_list_set_f64(p, ix, fv, err)
               else
                  call capnp_set_f64(p, off*8_int64, fv, err, &
                                     default=capnp_def_f64(dv))
               end if
               if (err == CAPNP_OK) then
                  sc%wrote = .true.
                  err = CAPNP_ERR_ARG
               end if
            end if
            if (minus_word(tok) .and. .not. had_paren) sc%syntax = .true.
            return
         end if
         if (in_list) then
            call capnp_list_set_f64(p, ix, fv, err)
         else
            call capnp_set_f64(p, off*8_int64, fv, err, default=capnp_def_f64(dv))
         end if
      case (TYPE_TEXT)
         if (parens > 0 .and. is_ident_start(peek(sc))) then
            call read_ident(sc, tok, err)
            if (err /= CAPNP_OK) then
               call note_or_expr(sc, parens, mark)
               return
            end if
            call name_suffix_or_tuple(sc, parens, mark, tok, .true., err)
            return
         end if
         call read_string(sc, s, err)
         if (err /= CAPNP_OK) then
            call note_or_expr(sc, parens, mark)
            return
         end if
         call accept_scalar(sc, parens, mark, err)
         if (err /= CAPNP_OK) return
         if (in_list) then
            call capnp_list_set_text(p, int(ix), s, err)
         else
            call capnp_set_text(p, int(off), s, err)
         end if
      case (TYPE_DATA)
         if (parens > 0 .and. is_ident_start(peek(sc))) then
            call read_ident(sc, tok, err)
            if (err /= CAPNP_OK) then
               call note_or_expr(sc, parens, mark)
               return
            end if
            call name_suffix_or_tuple(sc, parens, mark, tok, .true., err)
            return
         end if
         call read_data(sc, raw, err)
         if (err /= CAPNP_OK) then
            call note_or_expr(sc, parens, mark)
            return
         end if
         call accept_scalar(sc, parens, mark, err)
         if (err /= CAPNP_OK) return
         if (in_list) then
            call capnp_set_data(p, int(ix), raw, err)
         else
            call capnp_set_data(p, int(off), raw, err)
         end if
      case (TYPE_ENUM)
         if (parens > 0 .and. is_ident_start(peek(sc))) then
            call read_ident(sc, tok, err)
            if (err /= CAPNP_OK) then
               call note_or_expr(sc, parens, mark)
               return
            end if
            ord = enum_by_name(schema, type_type_id(t), tok, err)
            if (err /= CAPNP_OK) then
               ! An enum does not treat true, false, void, nan, or inf as
               ! literals, so 1 of those names inside () stays external.
               call name_suffix_or_tuple(sc, parens, mark, tok, .false., err)
               return
            end if
         else
            call parse_enum(schema, t, sc, ord, err)
            if (err /= CAPNP_OK) then
               call note_or_expr(sc, parens, mark)
               return
            end if
         end if
         call accept_scalar(sc, parens, mark, err)
         if (err /= CAPNP_OK) return
         if (in_list) then
            call capnp_list_set_i16(p, ix, capnp_as_i16(ord), err)
         else
            call capnp_set_u16(p, off*2_int64, int(ord, int32), err, default=capnp_def_u16(dv))
         end if
      case default
         err = CAPNP_ERR_KIND
      end select
      if (err == CAPNP_OK) sc%wrote = .true.
   end subroutine store_scalar

   !> True when .name or (params) follows index j.
   function suffix_at(s, j) result(y)
      character(len=*), intent(in) :: s
      integer, intent(in) :: j
      logical :: y
      integer :: k
      y = .false.
      k = j
      call adv_gap(s, k)
      if (k > len(s)) return
      if (s(k:k) == '(') then
         y = .true.
         return
      end if
      if (s(k:k) /= '.') return
      k = k + 1
      call adv_gap(s, k)
      if (k > len(s)) return
      y = is_ident_start(s(k:k))
   end function suffix_at

   !> True when a suffix sits after nclose closing parentheses.
   function suffix_after_items(sc, nclose) result(y)
      type(scan_t), intent(in) :: sc
      integer, intent(in) :: nclose
      logical :: y
      integer :: j, depth, left
      logical :: in_str, in_raw, in_cmt
      character(len=1) :: c
      y = .false.
      if (nclose <= 0) return
      j = sc%i
      left = nclose
      depth = 0
      in_str = .false.
      in_raw = .false.
      in_cmt = .false.
      do while (j <= sc%n .and. left > 0)
         c = sc%s(j:j)
         if (in_cmt) then
            j = j + 1
            if (c == achar(10)) in_cmt = .false.
            cycle
         end if
         if (in_str) then
            if (in_raw) then
               j = j + 1
               if (c == achar(10) .or. c == achar(13)) in_str = .false.
               cycle
            end if
            if (c == '\') then
               j = j + 2
               cycle
            end if
            j = j + 1
            if (c == '"') in_str = .false.
            cycle
         end if
         if (c == '#') then
            in_cmt = .true.
            j = j + 1
            cycle
         else if (c == '"' .or. c == '`') then
            in_str = .true.
            in_raw = c == '`'
            j = j + 1
            cycle
         else if (depth == 0 .and. c == ')') then
            j = j + 1
            left = left - 1
            ! A suffix is external only when it finishes the item.
            ! A later token is a parse error.
            if (suffix_at(sc%s, j)) then
               y = suffix_ends(sc%s, sc%n, j)
               return
            end if
            cycle
         end if
         if (c == '(' .or. c == '[') then
            depth = depth + 1
         else if ((c == ')' .or. c == ']') .and. depth > 0) then
            depth = depth - 1
         end if
         j = j + 1
      end do
   end function suffix_after_items

   !> .name or (params) is an external constant only when it finishes the item.
   !> A later token is a parse error, so the field stays unset.
   function external_suffix(sc) result(y)
      type(scan_t), intent(in) :: sc
      logical :: y
      y = suffix_ends(sc%s, sc%n, sc%i)
   end function external_suffix

   !> True when a suffix chain at start ends at a comma, ']', the end,
   !> or a ')' run with no later token.
   function suffix_ends(s, n, start) result(y)
      character(len=*), intent(in) :: s
      integer, intent(in) :: n, start
      logical :: y
      integer :: j
      logical :: any
      character(len=1) :: c
      y = .false.
      j = start
      any = .false.
      do
         call adv_gap(s, j)
         if (j > n) return
         c = s(j:j)
         if (c == '.') then
            j = j + 1
            call adv_gap(s, j)
            if (j > n) return
            if (.not. is_ident_start(s(j:j))) return
            j = j + 1
            do while (j <= n)
               if (.not. is_ident_cont(s(j:j))) exit
               j = j + 1
            end do
            any = .true.
         else if (c == '(') then
            if (.not. skip_balanced(s, n, j)) return
            any = .true.
         else
            exit
         end if
      end do
      if (.not. any) return
      call adv_gap(s, j)
      if (j > n) then
         y = .true.
         return
      end if
      c = s(j:j)
      if (c == ',' .or. c == ']') then
         y = .true.
         return
      end if
      ! A ')' ends the suffix only when no later token sits in the same item.
      y = closer_finishes(s, n, j)
   end function suffix_ends

   !> True when the ')' at start closes this item.
   !> A later token after that closing run keeps the suffix unfinished.
   function closer_finishes(s, n, start) result(y)
      character(len=*), intent(in) :: s
      integer, intent(in) :: n, start
      logical :: y
      integer :: j
      character(len=1) :: c
      y = .false.
      j = start
      if (j > n) return
      c = s(j:j)
      if (c /= ')') return
      do while (c == ')')
         j = j + 1
         call adv_gap(s, j)
         if (j > n) then
            y = .true.
            return
         end if
         c = s(j:j)
         if (c == ',' .or. c == ']') then
            y = .true.
            return
         end if
      end do
   end function closer_finishes

   !> Advance j past 1 balanced () or [] group. j starts on the opener.
   function skip_balanced(s, n, j) result(y)
      character(len=*), intent(in) :: s
      integer, intent(in) :: n
      integer, intent(inout) :: j
      logical :: y
      integer :: depth
      logical :: in_str, in_raw, in_cmt
      character(len=1) :: c
      y = .false.
      if (j > n) return
      c = s(j:j)
      if (c /= '(' .and. c /= '[') return
      depth = 1
      in_str = .false.
      in_raw = .false.
      in_cmt = .false.
      j = j + 1
      do while (j <= n .and. depth > 0)
         c = s(j:j)
         if (in_cmt) then
            j = j + 1
            if (c == achar(10)) in_cmt = .false.
            cycle
         end if
         if (in_str) then
            if (in_raw) then
               j = j + 1
               if (c == achar(10) .or. c == achar(13)) in_str = .false.
               cycle
            end if
            if (c == '\') then
               j = j + 2
               cycle
            end if
            j = j + 1
            if (c == '"') in_str = .false.
            cycle
         end if
         if (c == '#') then
            in_cmt = .true.
            j = j + 1
            cycle
         else if (c == '"' .or. c == '`') then
            in_str = .true.
            in_raw = c == '`'
            j = j + 1
            cycle
         end if
         if (c == '(' .or. c == '[') then
            depth = depth + 1
         else if ((c == ')' .or. c == ']') .and. depth > 0) then
            depth = depth - 1
         end if
         j = j + 1
      end do
      y = depth == 0
   end function skip_balanced

   !> True when the body is 1 parenthesized value and then a finished suffix.
   function wrapped_member(sc) result(y)
      type(scan_t), intent(in) :: sc
      logical :: y
      y = member_body(sc%s, sc%n, sc%i)
   end function wrapped_member

   !> True when .name or (params) follows the parenthesis at open_at.
   function suffix_after_open(sc, open_at) result(y)
      type(scan_t), intent(in) :: sc
      integer, intent(in) :: open_at
      logical :: y
      integer :: j
      y = .false.
      if (open_at < 1 .or. open_at > sc%n) return
      if (sc%s(open_at:open_at) /= '(') return
      j = open_at
      if (.not. skip_balanced(sc%s, sc%n, j)) return
      y = suffix_starts(sc%s, sc%n, j)
   end function suffix_after_open

   !> True when a parenthesized value is followed by .name or (params).
   !> A later token does not erase the suffix.
   function member_present(sc) result(y)
      type(scan_t), intent(in) :: sc
      logical :: y
      y = member_mark(sc%s, sc%n, sc%i)
   end function member_present

   recursive function member_mark(s, n, start) result(y)
      character(len=*), intent(in) :: s
      integer, intent(in) :: n, start
      logical :: y
      integer :: j, inner
      character(len=1) :: c
      y = .false.
      j = start
      call adv_gap(s, j)
      if (j > n) return
      if (s(j:j) /= '(') return
      inner = j + 1
      if (.not. skip_balanced(s, n, j)) return
      if (suffix_starts(s, n, j)) then
         y = .true.
         return
      end if
      call adv_gap(s, j)
      if (j > n) then
         y = member_mark(s, n, inner)
         return
      end if
      c = s(j:j)
      if (c == ')' .or. c == ']' .or. c == ',') then
         y = member_mark(s, n, inner)
      end if
   end function member_mark

   !> True when j is at .name or at an opening parenthesis.
   function suffix_starts(s, n, start) result(y)
      character(len=*), intent(in) :: s
      integer, intent(in) :: n, start
      logical :: y
      integer :: j
      character(len=1) :: c
      y = .false.
      j = start
      call adv_gap(s, j)
      if (j > n) return
      c = s(j:j)
      if (c == '(') then
         y = .true.
         return
      end if
      if (c /= '.') return
      j = j + 1
      call adv_gap(s, j)
      if (j > n) return
      y = is_ident_start(s(j:j))
   end function suffix_starts

   recursive function member_body(s, n, start) result(y)
      character(len=*), intent(in) :: s
      integer, intent(in) :: n, start
      logical :: y
      integer :: j, inner
      character(len=1) :: c
      y = .false.
      j = start
      call adv_gap(s, j)
      if (j > n) return
      if (s(j:j) /= '(') return
      inner = j + 1
      if (.not. skip_balanced(s, n, j)) return
      if (suffix_ends(s, n, j)) then
         y = .true.
         return
      end if
      call adv_gap(s, j)
      if (j > n) then
         y = member_body(s, n, inner)
         return
      end if
      c = s(j:j)
      if (c == ')' .or. c == ']') then
         y = member_body(s, n, inner)
         return
      end if
      if (c == ',') then
         j = j + 1
         call adv_gap(s, j)
         if (j > n .or. s(j:j) == ')' .or. s(j:j) == ']') then
            y = member_body(s, n, inner)
         end if
      end if
   end function member_body

   !> Close 1 parenthesis.
   subroutine close_one_scalar(sc, err)
      type(scan_t), intent(inout) :: sc
      integer, intent(out) :: err
      integer :: n
      n = 1
      call close_parens(sc, n, err)
   end subroutine close_one_scalar

   !> A finished suffix before a close, after a failed close, or after
   !> the last close, is external. 1 extra token after the closes is rejected.
   subroutine accept_scalar(sc, parens, mark, err)
      type(scan_t), intent(inout) :: sc
      integer, intent(inout) :: parens
      integer, intent(in) :: mark
      integer, intent(out) :: err
      err = CAPNP_OK
      do while (parens > 0)
         if (external_suffix(sc)) then
            sc%hard = .true.
            err = CAPNP_ERR_ARG
            return
         end if
         call close_one_scalar(sc, err)
         if (err /= CAPNP_OK) then
            if (suffix_after_items(sc, parens)) sc%hard = .true.
            if (.not. sc%hard) sc%i = mark
            err = CAPNP_ERR_ARG
            return
         end if
         parens = parens - 1
      end do
      if (external_suffix(sc)) then
         sc%hard = .true.
         err = CAPNP_ERR_ARG
         return
      end if
      call stop_second_token(sc, err)
   end subroutine accept_scalar

   !> A finished suffix on a name is an external constant. A bare literal name is not.
   !> An enum passes soften false, so true, false, void, nan, and inf stay hard.
   subroutine name_suffix_or_tuple(sc, parens, mark, tok, soften, err)
      type(scan_t), intent(inout) :: sc
      integer, intent(inout) :: parens
      integer, intent(in) :: mark
      character(len=*), intent(in) :: tok
      logical, intent(in) :: soften
      integer, intent(out) :: err
      err = CAPNP_OK
      do while (parens > 0)
         if (external_suffix(sc)) then
            sc%hard = .true.
            err = CAPNP_ERR_ARG
            return
         end if
         call close_one_scalar(sc, err)
         if (err /= CAPNP_OK) then
            if (suffix_after_items(sc, parens)) sc%hard = .true.
            if (.not. sc%hard) then
               sc%i = mark
               sc%hard = .false.
            end if
            err = CAPNP_ERR_ARG
            return
         end if
         parens = parens - 1
         if (external_suffix(sc)) then
            sc%hard = .true.
            err = CAPNP_ERR_ARG
            return
         end if
      end do
      sc%hard = .true.
      err = CAPNP_ERR_ARG
      if (soften .and. literal_name(tok)) sc%hard = .false.
   end subroutine name_suffix_or_tuple

   !> 1 well-formed expression of the wrong type is still 1 item.
   !> A broken token uses note_token_fault.
   subroutine note_or_expr(sc, parens, mark)
      type(scan_t), intent(inout) :: sc
      integer, intent(in) :: parens, mark
      integer :: at, err
      logical :: ok
      character(len=1) :: c
      if (sc%hard) return
      if (parens > 0) then
         call note_token_fault(sc, parens, mark)
         return
      end if
      at = sc%i
      call take_expr(sc, ok, err)
      if (err == CAPNP_OK .and. ok .and. .not. sc%hard) then
         call skip_ws(sc)
         c = peek(sc)
         if (c == achar(0) .or. c == ',' .or. c == ')' .or. c == ']') then
            sc%syntax = .false.
            return
         end if
      end if
      sc%i = at
      call note_token_fault(sc, parens, mark)
   end subroutine note_or_expr

   !> read_one_number may keep a partial token, so a bare value returns to mark.
   !> Inside (), the scan stays on that token until the suffix check.
   !> 1 expression of the wrong type, such as "a" or [1], is still 1 item.
   subroutine note_number_fault(sc, parens, mark)
      type(scan_t), intent(inout) :: sc
      integer, intent(in) :: parens, mark
      if (parens <= 0) sc%i = mark
      call note_or_expr(sc, parens, mark)
   end subroutine note_number_fault

   !> A hard error leaves the scan where it is.
   !> A suffix after a soft failure inside () sets hard and leaves the scan.
   !> Any other soft failure inside () returns the scan to '(' and sets syntax false.
   !> A bare soft failure sets syntax true.
   subroutine note_token_fault(sc, parens, mark)
      type(scan_t), intent(inout) :: sc
      integer, intent(in) :: parens, mark
      if (sc%hard) return
      if (parens > 0) then
         if (suffix_after_items(sc, parens)) then
            sc%hard = .true.
            return
         end if
         sc%i = mark
         sc%syntax = .false.
      else
         sc%syntax = .true.
      end if
   end subroutine note_token_fault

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

   subroutine parse_enum(schema, t, sc, ord, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      type(capnp_ptr_t), intent(in) :: t
      type(scan_t), intent(inout) :: sc
      integer, intent(out) :: ord
      integer, intent(out) :: err
      character(len=:), allocatable :: tok
      err = CAPNP_OK
      ord = 0
      call skip_ws(sc)
      call reject_glued_number(sc, err)
      if (err /= CAPNP_OK) return
      if (is_num_start(peek(sc))) then
         err = CAPNP_ERR_ARG
         return
      end if
      call read_ident(sc, tok, err)
      if (err /= CAPNP_OK) return
      ord = enum_by_name(schema, type_type_id(t), tok, err)
      if (err /= CAPNP_OK) sc%hard = .true.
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

   subroutine buf_add(buf, piece, err)
      type(buf_t), intent(inout) :: buf
      character(len=*), intent(in) :: piece
      integer, intent(out) :: err
      integer :: need, cap, stat
      character(len=:), allocatable :: tmp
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
      if (len(piece) > 0) buf%s(buf%n + 1:need) = piece
      buf%n = need
   end subroutine buf_add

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
      words = capnp_total_size(p, err)
      if (err /= CAPNP_OK) return
      if (words > limit) err = CAPNP_ERR_TRAVERSAL
   end subroutine guard_traversal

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
   pure function depth_cap(p) result(lim)
      type(capnp_ptr_t), intent(in) :: p
      integer :: lim
      lim = MAX_DEPTH
      if (associated(p%msg)) lim = p%msg%depth_limit
   end function depth_cap

   !> Characters that form one operator token when they sit next to `=`.
   pure function is_op_char(ch) result(y)
      character(len=1), intent(in) :: ch
      logical :: y
      y = index('!$%&*+-./:<=>?@^|~', ch) > 0
   end function is_op_char

   !> True when the value opened at mark holds 2 or more items.
   function outer_tuple(sc, mark) result(y)
      type(scan_t), intent(inout) :: sc
      integer, intent(in) :: mark
      logical :: y
      integer :: saved, n_item
      logical :: sole_empty
      y = .false.
      if (mark < 1 .or. mark > sc%n) return
      if (sc%s(mark:mark) /= '(') return
      saved = sc%i
      sc%i = mark + 1
      call paren_item_count(sc, n_item, sole_empty)
      sc%i = saved
      if (sole_empty) return
      y = n_item >= 2
   end function outer_tuple

   !> True when the .name or (params) at the scanner finishes this item.
   !> owed counts the ')' still wrapped around that chain.
   function dot_finishes_item(sc, owed) result(y)
      type(scan_t), intent(in) :: sc
      integer, intent(in) :: owed
      logical :: y
      integer :: j, left
      character(len=1) :: c
      logical :: saw
      y = .false.
      j = sc%i
      left = owed
      saw = .false.
      do
         call adv_gap(sc%s, j)
         if (j > sc%n) then
            y = saw .and. left == 0
            return
         end if
         c = sc%s(j:j)
         if (c == '.' .or. c == '(') then
            if (.not. consume_suffix_atom(sc%s, sc%n, j)) return
            saw = .true.
            cycle
         end if
         if (c == ')' .and. left > 0) then
            left = left - 1
            j = j + 1
            cycle
         end if
         if (saw .and. left == 0 .and. &
             (c == ',' .or. c == ')' .or. c == ']')) y = .true.
         return
      end do
   end function dot_finishes_item

   !> Consume 1 .name or 1 parenthesized group. j advances past that atom.
   function consume_suffix_atom(s, n, j) result(y)
      character(len=*), intent(in) :: s
      integer, intent(in) :: n
      integer, intent(inout) :: j
      logical :: y
      character(len=1) :: c
      y = .false.
      call adv_gap(s, j)
      if (j > n) return
      c = s(j:j)
      if (c == '.') then
         j = j + 1
         call adv_gap(s, j)
         if (j > n) return
         if (.not. is_ident_start(s(j:j))) return
         j = j + 1
         do while (j <= n)
            if (.not. is_ident_cont(s(j:j))) exit
            j = j + 1
         end do
         y = .true.
      else if (c == '(') then
         y = skip_balanced(s, n, j)
      end if
   end function consume_suffix_atom

   !> .name is an absolute name. .name(params) is that same constant.
   !> .5 and .e+ stay soft. A later token is not this name.
   subroutine mark_dot_name(sc)
      type(scan_t), intent(inout) :: sc
      if (sc%i > sc%n) return
      if (sc%s(sc%i:sc%i) /= '.') return
      if (suffix_ends(sc%s, sc%n, sc%i)) sc%hard = .true.
   end subroutine mark_dot_name

   subroutine adv_gap(s, j)
      character(len=*), intent(in) :: s
      integer, intent(inout) :: j
      do
         if (j > len(s)) return
         if (s(j:j) == ' ' .or. s(j:j) == achar(9) .or. s(j:j) == achar(10) .or. &
             s(j:j) == achar(11) .or. s(j:j) == achar(12) .or. s(j:j) == achar(13)) then
            j = j + 1
         else if (s(j:j) == '#') then
            do
               j = j + 1
               if (j > len(s)) return
               if (s(j:j) == achar(10)) exit
            end do
         else
            return
         end if
      end do
   end subroutine adv_gap

   subroutine read_numeric(sc, tok, err)
      type(scan_t), intent(inout) :: sc
      character(len=:), allocatable, intent(out) :: tok
      integer, intent(out) :: err
      integer :: a
      logical :: neg
      err = CAPNP_OK
      tok = ''
      neg = .false.
      call skip_ws(sc)
      if (peek(sc) == '+') then
         err = CAPNP_ERR_ARG
         return
      end if
      if (peek(sc) == '-') then
         neg = .true.
         sc%i = sc%i + 1
         call skip_ws(sc)
      end if
      if (.not. neg .and. peek(sc) == '.') then
         call mark_dot_name(sc)
         if (sc%hard) then
            err = CAPNP_ERR_ARG
            return
         end if
      end if
      a = sc%i
      if (is_ident_start(peek(sc))) then
         sc%i = sc%i + 1
         do while (is_ident_cont(peek(sc)))
            sc%i = sc%i + 1
         end do
         tok = sc%s(a:sc%i - 1)
      else
         call scan_number(sc, err)
         if (err /= CAPNP_OK) return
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
      integer :: nd, at
      character(len=1) :: c
      err = CAPNP_OK
      nd = 0
      if (peek(sc) == '.') then
         err = CAPNP_ERR_ARG
         return
      end if
      if (sc%i < sc%n) then
         if (sc%s(sc%i:sc%i) == '0' .and. sc%s(sc%i + 1:sc%i + 1) == 'x') then
            sc%i = sc%i + 2
            if (capnp_hex_digit(peek(sc)) < 0) then
               ! 0x" starts a data literal. Any other follower is a lex error.
               c = peek(sc)
               if (c /= '"') sc%hard = .true.
               err = CAPNP_ERR_ARG
               return
            end if
            do while (capnp_hex_digit(peek(sc)) >= 0)
               sc%i = sc%i + 1
            end do
            call mark_number_end(sc, err)
            return
         end if
      end if
      ! 0x digits stay 1 token above. A leading 0 is octal and ends
      ! before 8 or 9. 1.6.1 then reads that digit as another token.
      at = sc%i
      if (capnp_dec_digit(peek(sc)) >= 0) then
         if (peek(sc) == '0') then
            sc%i = sc%i + 1
            do while (is_oct_digit(peek(sc)))
               sc%i = sc%i + 1
            end do
         else
            do while (capnp_dec_digit(peek(sc)) >= 0)
               sc%i = sc%i + 1
            end do
         end if
         c = peek(sc)
         if (.not. (is_ident_start(c) .or. c == '.')) return
         sc%i = at
      end if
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
         if (c == '+' .or. c == '-') then
            sc%i = sc%i + 1
            c = peek(sc)
         end if
         if (capnp_dec_digit(c) < 0) then
            ! 1ea and 1e. are lex errors. 1e, 1e+, and 1E- stay 1 token.
            if (is_ident_start(c) .or. c == '.') then
               sc%hard = .true.
               err = CAPNP_ERR_ARG
               return
            end if
         else
            do while (capnp_dec_digit(peek(sc)) >= 0)
               sc%i = sc%i + 1
            end do
         end if
      end if
      if (nd == 0) then
         err = CAPNP_ERR_ARG
         return
      end if
      call mark_number_end(sc, err)
   end subroutine scan_number

   !> 1e, 1.2E+, and -10e. Digits are present, and no digit follows e.
   pure function bare_exponent(tok) result(y)
      character(len=*), intent(in) :: tok
      logical :: y
      integer :: i, n
      y = .false.
      n = len(tok)
      i = 1
      if (n == 0) return
      if (tok(1:1) == '+' .or. tok(1:1) == '-') i = 2
      if (i > n) return
      if (tok(i:i) < '0' .or. tok(i:i) > '9') return
      do while (i <= n)
         if (tok(i:i) < '0' .or. tok(i:i) > '9') exit
         i = i + 1
      end do
      if (i <= n) then
         if (tok(i:i) == '.') then
            i = i + 1
            do while (i <= n)
               if (tok(i:i) < '0' .or. tok(i:i) > '9') exit
               i = i + 1
            end do
         end if
      end if
      if (i > n) return
      if (tok(i:i) /= 'e' .and. tok(i:i) /= 'E') return
      i = i + 1
      if (i <= n) then
         if (tok(i:i) == '+' .or. tok(i:i) == '-') i = i + 1
      end if
      y = i > n
   end function bare_exponent

   !> 1 numeric token. A second token leaves the value unset.
   subroutine read_one_number(sc, tok, err)
      type(scan_t), intent(inout) :: sc
      character(len=:), allocatable, intent(out) :: tok
      integer, intent(out) :: err
      call read_numeric(sc, tok, err)
      if (err /= CAPNP_OK) return
      call stop_second_token(sc, err)
   end subroutine read_one_number

   !> 1.6.1 reads 1 value from 1 token. ')' ',' and ']' may follow.
   subroutine stop_second_token(sc, err)
      type(scan_t), intent(inout) :: sc
      integer, intent(out) :: err
      character(len=1) :: c
      err = CAPNP_OK
      call skip_ws(sc)
      c = peek(sc)
      if (c == achar(0) .or. c == ')' .or. c == ',' .or. c == ']') return
      ! .name and (params) are a member and an application. Both are external.
      if (external_suffix(sc)) sc%hard = .true.
      err = CAPNP_ERR_ARG
   end subroutine stop_second_token

   !> True when the item at the scanner is the only item left in this struct.
   !> A trailing comma does not add an item.
   function sole_item(sc) result(y)
      type(scan_t), intent(in) :: sc
      logical :: y
      integer :: i, depth, commas, last
      character(len=1) :: c
      logical :: in_str, in_raw, in_cmt
      y = .false.
      i = sc%i
      depth = 0
      commas = 0
      last = 0
      in_str = .false.
      in_raw = .false.
      in_cmt = .false.
      do
         if (i > sc%n) return
         c = sc%s(i:i)
         if (in_cmt) then
            i = i + 1
            if (c == achar(10)) in_cmt = .false.
            cycle
         end if
         if (in_str) then
            if (in_raw) then
               i = i + 1
               if (c == achar(10) .or. c == achar(13)) in_str = .false.
               cycle
            end if
            if (c == '\') then
               i = i + 2
               cycle
            end if
            i = i + 1
            if (c == '"') in_str = .false.
            cycle
         end if
         if (depth == 0 .and. c == ')') exit
         if (depth == 0 .and. c == ',') then
            commas = commas + 1
            last = i
         else if (c == '#') then
            in_cmt = .true.
         else if (c == '"' .or. c == '`') then
            in_str = .true.
            in_raw = c == '`'
         else if (c == '(' .or. c == '[') then
            depth = depth + 1
         else if ((c == ')' .or. c == ']') .and. depth > 0) then
            depth = depth - 1
         end if
         i = i + 1
      end do
      if (commas == 0) then
         y = .true.
      else if (commas == 1) then
         y = gap_only(sc%s, last + 1, i - 1)
      end if
   end function sole_item

   pure function gap_only(s, a, b) result(y)
      character(len=*), intent(in) :: s
      integer, intent(in) :: a, b
      logical :: y
      integer :: j
      character(len=1) :: c
      y = .true.
      j = a
      do while (j <= b)
         c = s(j:j)
         if (c == ' ' .or. c == achar(9) .or. c == achar(10) .or. &
             c == achar(11) .or. c == achar(12) .or. c == achar(13)) then
            j = j + 1
         else if (c == '#') then
            do
               j = j + 1
               if (j > b) return
               if (s(j:j) == achar(10)) exit
            end do
            j = j + 1
         else
            y = .false.
            return
         end if
      end do
   end function gap_only

   !> An unknown name is 1 item when its value is 1 expression.
   !> Otherwise the item failed, and the scan stops on the next delimiter.
   subroutine unknown_expr(sc, ok, err)
      type(scan_t), intent(inout) :: sc
      logical, intent(out) :: ok
      integer, intent(out) :: err
      integer :: mark
      character(len=1) :: c
      err = CAPNP_OK
      ok = .false.
      mark = sc%i
      call take_expr(sc, ok, err)
      if (err /= CAPNP_OK) return
      if (ok) then
         call skip_ws(sc)
         c = peek(sc)
         if (c == achar(0) .or. c == ',' .or. c == ')' .or. c == ']') return
         ok = .false.
      end if
      sc%i = mark
      call skip_to_delim(sc, err)
   end subroutine unknown_expr

   subroutine take_expr(sc, ok, err, external)
      type(scan_t), intent(inout) :: sc
      logical, intent(out) :: ok
      integer, intent(out) :: err
      !> True when the expression is a member, an application, an import,
      !> an embed, or an absolute name.
      logical, intent(out), optional :: external
      character(len=:), allocatable :: tok
      character(len=1) :: c
      logical :: ext
      err = CAPNP_OK
      ok = .false.
      ext = .false.
      call skip_ws(sc)
      c = peek(sc)
      if (c == '(' .or. c == '[') then
         call take_wrapped(sc, err)
         if (err /= CAPNP_OK) then
            if (present(external)) external = ext
            return
         end if
         ok = .true.
      else if (c == '"' .or. c == '`') then
         call read_string(sc, tok, err)
         if (err /= CAPNP_OK) then
            if (present(external)) external = ext
            return
         end if
         ok = .true.
      else if (c == '.') then
         call take_dot(sc, ok, err)
         if (err /= CAPNP_OK .or. .not. ok) then
            if (present(external)) external = ext
            return
         end if
         ext = .true.
      else if (c == '-') then
         ! '-' applies to a number or to inf. A name or a string is not an expression.
         call take_minus(sc, ok, err)
         if (err /= CAPNP_OK .or. .not. ok) then
            if (present(external)) external = ext
            return
         end if
      else if ((c >= '0' .and. c <= '9') .or. is_ident_start(c)) then
         call read_numeric(sc, tok, err)
         if (err /= CAPNP_OK) then
            ! 0x"..." is 1 binary literal. The number scan stops on the quote.
            if (.not. sc%hard .and. peek(sc) == '"') then
               err = CAPNP_OK
               call read_string(sc, tok, err)
               if (err /= CAPNP_OK) then
                  if (present(external)) external = ext
                  return
               end if
               ok = .true.
            else
               if (present(external)) external = ext
               return
            end if
         else
            ok = .true.
            ! import and embed take 1 string. A second string is another token.
            if (tok == 'import' .or. tok == 'embed') then
               call skip_ws(sc)
               c = peek(sc)
               if (c == '"' .or. c == '`') then
                  call consume_one_string(sc, err)
                  if (err /= CAPNP_OK) then
                     if (present(external)) external = ext
                     return
                  end if
                  ext = .true.
               end if
            end if
         end if
      else
         if (present(external)) external = ext
         return
      end if
      do
         call skip_ws(sc)
         c = peek(sc)
         if (c == '.') then
            ext = .true.
            sc%i = sc%i + 1
            call read_ident(sc, tok, err)
            if (err /= CAPNP_OK) then
               if (present(external)) external = ext
               return
            end if
         else if (c == '(') then
            ext = .true.
            call take_wrapped(sc, err)
            if (err /= CAPNP_OK) then
               if (present(external)) external = ext
               return
            end if
         else
            exit
         end if
      end do
      if (present(external)) external = ext
   end subroutine take_expr

   !> '-' applies to a number or to inf.
   subroutine take_minus(sc, ok, err)
      type(scan_t), intent(inout) :: sc
      logical, intent(out) :: ok
      integer, intent(out) :: err
      character(len=:), allocatable :: tok
      integer :: at
      err = CAPNP_OK
      ok = .false.
      if (peek(sc) /= '-') return
      at = sc%i
      sc%i = sc%i + 1
      call skip_ws(sc)
      if (is_ident_start(peek(sc))) then
         call read_ident(sc, tok, err)
         if (err /= CAPNP_OK) return
         ok = tok == 'inf'
         return
      end if
      call scan_number(sc, err)
      if (sc%hard) return
      if (err == CAPNP_OK .and. sc%i > at + 1) ok = .true.
      err = CAPNP_OK
   end subroutine take_minus

   !> '-' followed by a name other than inf is not an expression.
   pure function minus_word(tok) result(y)
      character(len=*), intent(in) :: tok
      logical :: y
      integer :: i
      y = .false.
      if (len(tok) < 2) return
      if (tok(1:1) /= '-') return
      if (.not. is_ident_start(tok(2:2))) return
      i = 3
      do while (i <= len(tok))
         if (.not. is_ident_cont(tok(i:i))) return
         i = i + 1
      end do
      if (tok(2:) == 'inf') return
      y = .true.
   end function minus_word

   !> True when 1 expression ends at a comma, a closer, or the end.
   !> A hard error raised while looking stays set.
   subroutine value_closed(sc, ok)
      type(scan_t), intent(inout) :: sc
      logical, intent(out) :: ok
      integer :: saved, err
      logical :: expr_ok
      character(len=1) :: c
      integer :: j
      ok = .false.
      saved = sc%i
      call skip_ws(sc)
      call take_expr(sc, expr_ok, err)
      if (sc%hard) then
         sc%i = saved
         return
      end if
      if (err == CAPNP_OK .and. expr_ok) then
         call skip_ws(sc)
         c = peek(sc)
         ok = c == achar(0) .or. c == ',' .or. c == ')' .or. c == ']'
      end if
      if (ok) then
         sc%i = saved
         return
      end if
      ! A data literal take_expr did not accept. A suffix is not this fallback.
      sc%i = saved
      call skip_ws(sc)
      if (sc%i + 2 <= sc%n) then
         if (sc%s(sc%i:sc%i + 2) == '0x"') then
            j = sc%i
            call skip_hex_literal(sc%s, j, err)
            if (err == CAPNP_OK) then
               do while (j <= sc%n)
                  if (.not. is_lex_ws(sc%s(j:j))) exit
                  j = j + 1
               end do
               if (j > sc%n) then
                  ok = .true.
               else
                  c = sc%s(j:j)
                  ok = c == ',' .or. c == ')' .or. c == ']'
               end if
            end if
         end if
      end if
      sc%i = saved
   end subroutine value_closed

   !> True when the () group at start ends at a delimiter or a finished suffix.
   function group_finishes(s, n, start) result(y)
      character(len=*), intent(in) :: s
      integer, intent(in) :: n, start
      logical :: y
      integer :: j
      character(len=1) :: c
      y = .false.
      j = start
      if (.not. skip_balanced(s, n, j)) return
      if (suffix_ends(s, n, j)) then
         y = .true.
         return
      end if
      call adv_gap(s, j)
      if (j > n) then
         y = .true.
         return
      end if
      c = s(j:j)
      y = c == ',' .or. c == ')' .or. c == ']'
   end function group_finishes

   !> True when the value is 1 expression 1.4.0 does not resolve.
   !> A 1-item parenthesis is opened when that group finishes the item.
   !> 0 items, (,), and 2 or more items are not opened.
   recursive function unresolved_value(sc) result(y)
      type(scan_t), intent(inout) :: sc
      logical :: y
      integer :: saved, err, n_item
      logical :: ok, ext, sole_empty, was_hard
      character(len=1) :: c
      y = .false.
      saved = sc%i
      was_hard = sc%hard
      call take_expr(sc, ok, err, ext)
      if (.not. sc%hard .and. err == CAPNP_OK .and. ok .and. ext) then
         call skip_ws(sc)
         c = peek(sc)
         ! A field comma ends the value. ')' ends it when no token follows.
         y = c == achar(0) .or. c == ',' .or. c == ']'
         if (.not. y .and. c == ')') y = closer_finishes(sc%s, sc%n, sc%i)
      end if
      if (.not. y) then
         sc%hard = was_hard
         sc%i = saved
         call skip_ws(sc)
         if (peek(sc) == '(' .and. group_finishes(sc%s, sc%n, sc%i)) then
            sc%i = sc%i + 1
            call paren_item_count(sc, n_item, sole_empty)
            if (.not. sole_empty .and. n_item == 1) y = unresolved_value(sc)
         end if
      end if
      sc%hard = was_hard
      sc%i = saved
   end function unresolved_value

   !> 1 string token. The next string stays put.
   subroutine consume_one_string(sc, err)
      type(scan_t), intent(inout) :: sc
      integer, intent(out) :: err
      character(len=1) :: quote
      err = CAPNP_OK
      call skip_ws(sc)
      quote = peek(sc)
      if (quote /= '"' .and. quote /= '`') then
         err = CAPNP_ERR_ARG
         return
      end if
      sc%i = sc%i + 1
      do
         if (sc%i > sc%n) then
            err = CAPNP_ERR_ARG
            return
         end if
         if (quote == '`') then
            if (sc%s(sc%i:sc%i) == achar(10) .or. sc%s(sc%i:sc%i) == achar(13)) exit
            sc%i = sc%i + 1
            cycle
         end if
         if (sc%s(sc%i:sc%i) == achar(10)) then
            err = CAPNP_ERR_ARG
            return
         end if
         if (sc%s(sc%i:sc%i) == '\') then
            if (sc%i + 1 > sc%n) then
               err = CAPNP_ERR_ARG
               return
            end if
            sc%i = sc%i + 2
            cycle
         end if
         if (sc%s(sc%i:sc%i) == '"') exit
         sc%i = sc%i + 1
      end do
      if (quote == '`') then
         if (sc%s(sc%i:sc%i) == achar(13)) then
            if (sc%i < sc%n) then
               if (sc%s(sc%i + 1:sc%i + 1) == achar(10)) sc%i = sc%i + 1
            end if
         end if
      end if
      sc%i = sc%i + 1
   end subroutine consume_one_string

   !> True when the ident at the scanner ends at a comma, a closer, or the end.
   function ident_closed(sc) result(y)
      type(scan_t), intent(in) :: sc
      logical :: y
      integer :: j
      character(len=1) :: c
      y = .false.
      j = sc%i
      if (j > sc%n) return
      if (.not. is_ident_start(sc%s(j:j))) return
      j = j + 1
      do while (j <= sc%n)
         if (.not. is_ident_cont(sc%s(j:j))) exit
         j = j + 1
      end do
      call adv_gap(sc%s, j)
      if (j > sc%n) then
         y = .true.
         return
      end if
      c = sc%s(j:j)
      y = c == ',' .or. c == ')' .or. c == ']'
   end function ident_closed

   !> True when the ident at the scanner is true, false, void, nan, or inf.
   function literal_here(sc) result(y)
      type(scan_t), intent(in) :: sc
      logical :: y
      integer :: j, a
      character(len=:), allocatable :: tok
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
      tok = sc%s(a:j - 1)
      y = literal_name(tok)
   end function literal_here

   !> True when parens wrap 1 non-literal name and nothing else.
   !> A trailing comma adds no item. A comment is a gap.
   function lone_external_name(sc, parens) result(y)
      type(scan_t), intent(in) :: sc
      integer, intent(in) :: parens
      logical :: y
      integer :: j, a, k, n
      character(len=:), allocatable :: tok
      character(len=1) :: c
      y = .false.
      j = sc%i
      n = sc%n
      if (j > n) return
      if (.not. is_ident_start(sc%s(j:j))) return
      a = j
      j = j + 1
      do while (j <= n)
         if (.not. is_ident_cont(sc%s(j:j))) exit
         j = j + 1
      end do
      tok = sc%s(a:j - 1)
      if (literal_name(tok)) return
      do k = 1, parens
         call adv_gap(sc%s, j)
         if (j <= n) then
            if (sc%s(j:j) == ',') then
               j = j + 1
               call adv_gap(sc%s, j)
            end if
         end if
         if (j > n) return
         if (sc%s(j:j) /= ')') return
         j = j + 1
      end do
      call adv_gap(sc%s, j)
      if (j > n) then
         y = .true.
         return
      end if
      c = sc%s(j:j)
      y = c == ',' .or. c == ')' .or. c == ']'
   end function lone_external_name

   subroutine take_dot(sc, ok, err)
      type(scan_t), intent(inout) :: sc
      logical, intent(out) :: ok
      integer, intent(out) :: err
      character(len=1) :: c
      err = CAPNP_OK
      ok = .false.
      if (peek(sc) /= '.') return
      sc%i = sc%i + 1
      ! A gap may sit between '.' and the name. .5 stays a broken number.
      call skip_ws(sc)
      c = peek(sc)
      if (is_ident_start(c)) then
         sc%i = sc%i + 1
         do while (is_ident_cont(peek(sc)))
            sc%i = sc%i + 1
         end do
         ok = .true.
      end if
   end subroutine take_dot

   subroutine take_wrapped(sc, err)
      type(scan_t), intent(inout) :: sc
      integer, intent(out) :: err
      integer :: depth
      character(len=1) :: c
      logical :: in_str, in_raw, in_cmt
      err = CAPNP_OK
      c = peek(sc)
      if (c /= '(' .and. c /= '[') then
         err = CAPNP_ERR_ARG
         return
      end if
      sc%i = sc%i + 1
      depth = 1
      in_str = .false.
      in_raw = .false.
      in_cmt = .false.
      do
         if (sc%i > sc%n) then
            err = CAPNP_ERR_ARG
            return
         end if
         c = sc%s(sc%i:sc%i)
         if (in_cmt) then
            sc%i = sc%i + 1
            if (c == achar(10)) in_cmt = .false.
            cycle
         end if
         if (in_str) then
            if (in_raw) then
               sc%i = sc%i + 1
               if (c == achar(10) .or. c == achar(13)) in_str = .false.
               cycle
            end if
            if (c == '\') then
               sc%i = sc%i + 2
               cycle
            end if
            sc%i = sc%i + 1
            if (c == '"') in_str = .false.
            cycle
         end if
         if (c == '#') then
            in_cmt = .true.
            sc%i = sc%i + 1
         else if (c == '"' .or. c == '`') then
            in_str = .true.
            in_raw = c == '`'
            sc%i = sc%i + 1
         else if (c == '(' .or. c == '[') then
            depth = depth + 1
            sc%i = sc%i + 1
         else if (c == ')' .or. c == ']') then
            depth = depth - 1
            sc%i = sc%i + 1
            if (depth == 0) return
         else
            sc%i = sc%i + 1
         end if
      end do
   end subroutine take_wrapped

   !> Record the first soft error and parse the next item. A value the
   !> caller stored stays. A bare exponent is signed 0, and a second
   !> token stays unset. Later list elements and later fields stay.
   !> 1.6.1 parses each comma-separated item on its own.
   subroutine keep_soft(sc, err)
      type(scan_t), intent(inout) :: sc
      integer, intent(inout) :: err
      integer :: saved
      if (err /= CAPNP_ERR_ARG .or. sc%hard) return
      saved = err
      call skip_to_delim(sc, err)
      if (err /= CAPNP_OK) return
      if (sc%fault == CAPNP_OK) sc%fault = saved
      err = CAPNP_OK
   end subroutine keep_soft

   !> Leave the scanner on a comma, ')' or ']' at depth 0.
   !> An opener read here raises depth, and the scan continues inside it.
   subroutine skip_to_delim(sc, err)
      type(scan_t), intent(inout) :: sc
      integer, intent(out) :: err
      integer :: depth
      character(len=1) :: c
      logical :: in_str, in_raw, in_cmt
      err = CAPNP_OK
      depth = 0
      in_str = .false.
      in_raw = .false.
      in_cmt = .false.
      do
         if (sc%i > sc%n) then
            err = CAPNP_ERR_ARG
            return
         end if
         c = sc%s(sc%i:sc%i)
         if (in_cmt) then
            sc%i = sc%i + 1
            if (c == achar(10)) in_cmt = .false.
            cycle
         end if
         if (in_str) then
            if (in_raw) then
               sc%i = sc%i + 1
               if (c == achar(10) .or. c == achar(13)) in_str = .false.
               cycle
            end if
            if (c == '\') then
               sc%i = sc%i + 2
               cycle
            end if
            sc%i = sc%i + 1
            if (c == '"') in_str = .false.
            cycle
         end if
         if (depth == 0 .and. (c == ',' .or. c == ')' .or. c == ']')) return
         if (c == '#') then
            in_cmt = .true.
         else if (c == '"' .or. c == '`') then
            in_str = .true.
            in_raw = c == '`'
         else if (c == '(' .or. c == '[') then
            depth = depth + 1
         else if ((c == ')' .or. c == ']') .and. depth > 0) then
            depth = depth - 1
         end if
         sc%i = sc%i + 1
      end do
   end subroutine skip_to_delim

   !> 1.6.1 integer and number tokens end before a letter, '_', or '.'.
   subroutine mark_number_end(sc, err)
      type(scan_t), intent(inout) :: sc
      integer, intent(out) :: err
      character(len=1) :: c
      err = CAPNP_OK
      c = peek(sc)
      if (is_ident_start(c) .or. c == '.') then
         sc%hard = .true.
         err = CAPNP_ERR_ARG
      end if
   end subroutine mark_number_end

   !> A glued number is a lex error in a bool, void, enum, or text slot.
   subroutine reject_glued_number(sc, err)
      type(scan_t), intent(inout) :: sc
      integer, intent(out) :: err
      integer :: at
      character(len=1) :: c
      err = CAPNP_OK
      c = peek(sc)
      if (c < '0' .or. c > '9') return
      at = sc%i
      call scan_number(sc, err)
      if (sc%hard) then
         err = CAPNP_ERR_ARG
         return
      end if
      sc%i = at
      err = CAPNP_OK
   end subroutine reject_glued_number

   !> 1.4.0 fails the message when a code character cannot start a token.
   !> A raw string and a comment may hold that character.
   !> A double-quoted string the 1.4.0 lexer cannot read fails the message.
   subroutine lex_token_chars(sc, err)
      type(scan_t), intent(inout) :: sc
      integer, intent(out) :: err
      integer :: i
      character(len=1) :: c
      logical :: in_cmt, in_str, in_raw, bad
      err = CAPNP_OK
      in_cmt = .false.
      in_str = .false.
      in_raw = .false.
      i = 1
      do while (i <= sc%n)
         c = sc%s(i:i)
         if (in_cmt) then
            if (c == achar(10)) in_cmt = .false.
            i = i + 1
            cycle
         end if
         if (in_str) then
            if (in_raw) then
               if (c == achar(10) .or. c == achar(13)) in_str = .false.
               i = i + 1
               cycle
            end if
            if (c == '\') then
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
            i = i + 1
         else if (c == '"') then
            ! 0x"..." is 1 data literal. A newline here does not fail this scan.
            if (i >= 3) then
               if (sc%s(i - 2:i) == '0x"') then
                  in_str = .true.
                  in_raw = .false.
                  i = i + 1
                  cycle
               end if
            end if
            call lex_check_string(sc%s, i, bad)
            if (bad) then
               sc%hard = .true.
               err = CAPNP_ERR_ARG
               return
            end if
         else if (c == '`') then
            in_str = .true.
            in_raw = .true.
            i = i + 1
         else if (is_lex_ws(c) .or. is_ident_start(c) .or. is_op_char(c) .or. &
                  (c >= '0' .and. c <= '9') .or. c == '(' .or. c == ')' .or. &
                  c == '[' .or. c == ']' .or. c == ',') then
            i = i + 1
         else if (i + 2 <= sc%n) then
            if (sc%s(i:i + 2) == char(239)//char(187)//char(191)) then
               i = i + 3
            else
               sc%hard = .true.
               err = CAPNP_ERR_ARG
               return
            end if
         else
            sc%hard = .true.
            err = CAPNP_ERR_ARG
            return
         end if
      end do
   end subroutine lex_token_chars

   !> Walk 1 double-quoted string. i starts on the opening quote and ends
   !> after the closer when the string is valid. A raw newline, an unknown
   !> escape, a \x escape that is not 2 hex digits, or no closer leaves
   !> bad true.
   subroutine lex_check_string(s, i, bad)
      character(len=*), intent(in) :: s
      integer, intent(inout) :: i
      logical, intent(out) :: bad
      character(len=1) :: e
      integer :: k, n
      bad = .true.
      n = len(s)
      i = i + 1
      do while (i <= n)
         if (s(i:i) == achar(10)) return
         if (s(i:i) == '"') then
            i = i + 1
            bad = .false.
            return
         end if
         if (s(i:i) /= '\') then
            i = i + 1
            cycle
         end if
         if (i + 1 > n) return
         e = s(i + 1:i + 1)
         select case (e)
         case ('a', 'b', 'f', 'n', 'r', 't', 'v', "'", '"', '\', '?')
            i = i + 2
         case ('x')
            if (i + 3 > n) return
            if (capnp_hex_digit(s(i + 2:i + 2)) < 0) return
            if (capnp_hex_digit(s(i + 3:i + 3)) < 0) return
            i = i + 4
         case ('0':'7')
            i = i + 2
            k = 0
            do while (k < 2 .and. i <= n)
               if (s(i:i) < '0' .or. s(i:i) > '7') exit
               i = i + 1
               k = k + 1
            end do
         case default
            return
         end select
      end do
   end subroutine lex_check_string

   !> A glued number anywhere in the text is a lex error, including after
   !> an unknown field. Strings and comments do not contain tokens.
   subroutine lex_glued_numbers(sc, err)
      type(scan_t), intent(inout) :: sc
      integer, intent(out) :: err
      integer :: i, start
      character(len=1) :: c
      logical :: in_cmt, in_str, in_raw
      err = CAPNP_OK
      in_cmt = .false.
      in_str = .false.
      in_raw = .false.
      i = 1
      do while (i <= sc%n)
         c = sc%s(i:i)
         if (in_cmt) then
            if (c == achar(10)) in_cmt = .false.
            i = i + 1
            cycle
         end if
         if (in_str) then
            if (in_raw) then
               if (c == achar(10) .or. c == achar(13)) in_str = .false.
               i = i + 1
               cycle
            end if
            if (c == '\') then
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
            i = i + 1
            cycle
         else if (c == '"' .or. c == '`') then
            in_str = .true.
            in_raw = c == '`'
            i = i + 1
            cycle
         else if (is_ident_start(c)) then
            i = i + 1
            do while (i <= sc%n)
               if (.not. is_ident_cont(sc%s(i:i))) exit
               i = i + 1
            end do
            cycle
         else if (c >= '0' .and. c <= '9') then
            start = i
            sc%i = i
            call scan_number(sc, err)
            if (sc%hard) then
               err = CAPNP_ERR_ARG
               return
            end if
            if (sc%i > start) then
               i = sc%i
            else
               i = start + 1
            end if
            err = CAPNP_OK
            cycle
         end if
         i = i + 1
      end do
      sc%i = 1
      err = CAPNP_OK
   end subroutine lex_glued_numbers

   !> A bare name is an external constant. A leading '-' stays a soft error.
   subroutine mark_unrecognized(sc, tok)
      type(scan_t), intent(inout) :: sc
      character(len=*), intent(in) :: tok
      if (len(tok) == 0) return
      if (is_ident_start(tok(1:1))) then
         if (.not. literal_name(tok)) sc%hard = .true.
      end if
   end subroutine mark_unrecognized

   !> true, false, void, nan, and inf are literals, not external constants.
   pure function literal_name(tok) result(y)
      character(len=*), intent(in) :: tok
      logical :: y
      y = tok == 'true' .or. tok == 'false' .or. tok == 'void' .or. &
          tok == 'nan' .or. tok == 'inf'
   end function literal_name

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
      if (is_ident_start(peek(sc))) then
         ! true, false, void, nan, and inf are type mismatches. Any other
         ! name is an external constant and writes 0 bytes.
         if (.not. literal_here(sc)) sc%hard = .true.
         err = CAPNP_ERR_ARG
         return
      end if
      call reject_glued_number(sc, err)
      if (err /= CAPNP_OK) return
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
            if (quote == '`' .and. (sc%s(sc%i:sc%i) == achar(10) .or. &
                                     sc%s(sc%i:sc%i) == achar(13))) exit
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
            if (quote == '"' .and. sc%s(sc%i:sc%i) == '"') exit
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
            if (err /= CAPNP_OK) return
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
               ! 1.6.1 doubleQuotedHexBinary discards space, tab, LF, VT,
               ! FF, and CR between byte pairs. The 2 digits stay adjacent.
               do while (is_lex_ws(peek(sc)))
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

   !> Space, tab, LF, VT, FF, and CR. The 1.6.1 lexer discards these and
   !> does not count them as tokens.
   pure function is_lex_ws(c) result(y)
      character(len=1), intent(in) :: c
      logical :: y
      y = c == ' ' .or. c == achar(9) .or. c == achar(10) .or. c == achar(11) .or. &
          c == achar(12) .or. c == achar(13)
   end function is_lex_ws

   !> Consume one 0x"..." token. i starts on the 0 of 0x" and ends after
   !> the closing quote. 1.6.1 discards space, tab, LF, VT, FF, and CR
   !> between byte pairs. A gap inside 1 pair is an error. An empty
   !> literal is an error.
   subroutine skip_hex_literal(s, i, err)
      character(len=*), intent(in) :: s
      integer, intent(inout) :: i
      integer, intent(out) :: err
      integer :: n, d1, d2
      logical :: any
      err = CAPNP_OK
      n = len(s)
      if (i < 1 .or. i + 2 > n) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (s(i:i + 2) /= '0x"') then
         err = CAPNP_ERR_ARG
         return
      end if
      i = i + 3
      any = .false.
      do
         do while (i <= n)
            if (.not. is_lex_ws(s(i:i))) exit
            i = i + 1
         end do
         if (i > n) then
            err = CAPNP_ERR_ARG
            return
         end if
         if (s(i:i) == '"') then
            i = i + 1
            if (.not. any) err = CAPNP_ERR_ARG
            return
         end if
         if (i + 1 > n) then
            err = CAPNP_ERR_ARG
            return
         end if
         d1 = capnp_hex_digit(s(i:i))
         d2 = capnp_hex_digit(s(i + 1:i + 1))
         if (d1 < 0 .or. d2 < 0) then
            err = CAPNP_ERR_ARG
            return
         end if
         i = i + 2
         any = .true.
      end do
   end subroutine skip_hex_literal

   !> One more parenthesis or bracket. The 1.6.1 lexer allows 64 and
   !> rejects the next opener.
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
      integer :: i, depth, cap, stat, slot
      logical :: in_cmt, in_str, in_raw
      err = CAPNP_OK
      sc%list_n = 0
      sc%list_next = 1
      cap = 16
      depth = 0
      allocate (stk(cap), counts(cap), slots(cap), item(cap), stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      in_cmt = .false.
      in_str = .false.
      in_raw = .false.
      i = 1
      do while (i <= sc%n)
         c = sc%s(i:i)
         if (in_cmt) then
            if (c == achar(10)) in_cmt = .false.
            i = i + 1
            cycle
         end if
         if (in_str) then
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
            if (sc%s(i:i + 2) == '0x"') then
               ! 1.6.1 reads this as 1 token and discards lexer whitespace
               ! inside it, including a newline.
               if (depth >= MAX_DEPTH) then
                  sc%hard = .true.
                  err = CAPNP_ERR_ARG
                  return
               end if
               call skip_hex_literal(sc%s, i, err)
               if (err /= CAPNP_OK) return
               if (depth > 0) item(depth) = .true.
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
            if (depth > 0) item(depth) = .true.
         else if (c == '(' .or. c == '[') then
            if (depth >= MAX_DEPTH) then
               sc%hard = .true.
               err = CAPNP_ERR_ARG
               return
            end if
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
               ! An empty slot counts as 1 element. The value is 0. The tail stays.
               counts(depth) = counts(depth) + 1
               item(depth) = .false.
            end if
         else if (.not. is_lex_ws(c)) then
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
      ! A list on a field that is not a list is skipped without a count.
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
      logical :: in_str, in_raw, in_cmt
      character(len=1) :: c
      character(len=1), allocatable :: stk(:)
      err = CAPNP_OK
      to = beg
      i = beg
      depth = 0
      in_str = .false.
      in_raw = .false.
      in_cmt = .false.
      do while (i <= len(text))
         c = text(i:i)
         if (in_cmt) then
            if (c == achar(10)) in_cmt = .false.
            i = i + 1
            cycle
         end if
         if (in_str) then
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
         if (i + 2 <= len(text)) then
            if (text(i:i + 2) == '0x"') then
               call skip_hex_literal(text, i, err)
               if (err /= CAPNP_OK) return
               cycle
            end if
         end if
         if (c == '#') then
            in_cmt = .true.
         else if (c == '"' .or. c == '`') then
            in_str = .true.
            in_raw = c == '`'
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

   pure function is_oct_digit(c) result(y)
      character(len=1), intent(in) :: c
      logical :: y
      y = c >= '0' .and. c <= '7'
   end function is_oct_digit

   pure function is_ident_start(c) result(y)
      character(len=1), intent(in) :: c
      logical :: y
      y = (c >= 'A' .and. c <= 'Z') .or. (c >= 'a' .and. c <= 'z') .or. c == '_'
   end function is_ident_start

   pure function is_ident_cont(c) result(y)
      character(len=1), intent(in) :: c
      logical :: y
      y = is_ident_start(c) .or. (c >= '0' .and. c <= '9')
   end function is_ident_cont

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

end module capnp_text

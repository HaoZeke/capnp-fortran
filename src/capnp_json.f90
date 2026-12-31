!> JSON codec with the defaults and annotations of capnp/compat/json.h.
!>
!> Primitives are always encoded. A null pointer outside a union is
!> omitted. The active union arm is still written when its pointer is
!> null, using the schema default for text and data, or empty when the
!> arm has none. Int64 and UInt64 are decimal strings. Data is an array
!> of byte values unless the field carries $Json.base64 or $Json.hex.
!> Enums are names, or the raw number when the ordinal is unknown.
!> $Json.name renames fields, groups, unions, and enumerants.
!> $Json.flatten inlines sub-structs, groups, and discriminated union
!> variants with an optional prefix. $Json.discriminator tags unions
!> with an explicit variant field and optional valueName. An unknown
!> discriminator string does not select an arm. A known tag clears
!> the arm it selects, so a member written earlier does not survive.
!> Plain member keys in that object are still applied in document
!> order. A repeated known tag is rejected, and a void arm accepts
!> any payload. A non-string
!> discriminator is rejected. NaN and infinities are the strings
!> "NaN", "Infinity", and "-Infinity". Each \u escape is one UTF-16
!> code unit, stored as WTF-8, including surrogates. A high surrogate
!> followed by a low surrogate stays two units, matching capnp 1.4.0.
!> An unquoted integer is rounded through a double, as capnp
!> 1.4.0 does. 9007199254740993 becomes 9007199254740992. A rounded
!> value that is not an integer, or that does not fit the field, is
!> an argument error. A Uint64 field stores 0 and the decode reports
!> a recoverable failure when the double equals 2^64. An integer or
!> float value stores 0 when an unquoted exponent has no digits, and
!> the decode reports a recoverable failure.
!> A quoted 64-bit integer keeps every digit. A field narrower
!> than 64 bits stores the low bits of a quoted integer, and the
!> decode reports a recoverable failure when those bits differ.
!> {"i8":"128"} stores -128 and {"u8":"256"} stores 0.
module capnp_json
   use capnp
   use capnp_schema
   use capnp_codec
   use capnp_dynamic, only: capnp_dyn_schema_t, capnp_plan_field_t, CAPNP_PLAN_FILLED
   use capnp_text, only: capnp_plan_prepare, prefix_t, prefix_bind, prefix_struct, &
      prefix_root, prefix_bool, prefix_i64, prefix_f64, prefix_text, prefix_i32_list
   use capnp_json_i32, only: span_i32_list
   use, intrinsic :: ieee_arithmetic, only: ieee_is_nan, ieee_is_finite
   use, intrinsic :: iso_c_binding, only: c_loc, c_f_pointer
   implicit none
   private

   public :: capnp_json_encode, capnp_json_decode, capnp_json_span
   public :: capnp_json_number_failed

   integer(int64), parameter :: ANN_NAME = int(z'FA5B1FD61C2E7C3D', int64)
   integer(int64), parameter :: ANN_FLATTEN = int(z'82D3E852AF0336BF', int64)
   integer(int64), parameter :: ANN_DISCRIMINATOR = int(z'CFA794E8D19A0162', int64)
   integer(int64), parameter :: ANN_B64 = int(z'D7D879450A253E4B', int64)
   integer(int64), parameter :: ANN_HEX = int(z'F061E22F0AE5C7B5', int64)
   integer, parameter :: MAX_DEPTH = 64
   integer, parameter :: UNION_SEEN_START = 16
   !> Mirror of the last decode's soft failure for capnp_json_number_failed
   !> only. Pass number_failed to capnp_json_decode to stay reentrant.
   logical, save :: last_number_failed = .false.
   !$omp threadprivate(last_number_failed)

   interface
      subroutine capnp_json_pool_lock() bind(c)
      end subroutine capnp_json_pool_lock
      subroutine capnp_json_pool_unlock() bind(c)
      end subroutine capnp_json_pool_unlock
      subroutine capnp_json_scratch_lock() bind(c)
      end subroutine capnp_json_scratch_lock
      subroutine capnp_json_scratch_unlock() bind(c)
      end subroutine capnp_json_scratch_unlock
   end interface
   integer, parameter :: JN_TAG = 1, JN_VALUE = 2, JN_NORMAL = 3
   integer, parameter :: JN_FLAT = 4, JN_FLAT_U = 5
   integer, parameter :: JK_NULL = 0, JK_BOOL = 1, JK_NUM = 2, JK_STR = 3
   integer, parameter :: JK_ARR = 4, JK_OBJ = 5, JK_RAW = 6, JK_CALL = 7
   !> capnp/compat/json.capnp Value. The file id is 0x8ef99297a43a5e34;
   !> this is the struct's own id. A field of this type is raw JSON.
   integer(int64), parameter :: JSON_VALUE_ID = int(z'A3FA7845F919DD83', int64)
   character(len=*), parameter :: B64 = &
      'ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/'

   type :: buf_t
      character(len=:), allocatable :: s
      integer :: n = 0
   end type buf_t
   type(buf_t), save, target :: json_scratch
   logical, save :: json_scratch_live = .false.
   !$omp threadprivate(json_scratch, json_scratch_live)

   type :: jname_t
      character(len=:), allocatable :: key
      integer :: kind = 0
   end type jname_t

   type :: disc_opts_t
      logical :: active = .false.
      logical :: has_name = .false.
      character(len=:), allocatable :: name
      logical :: has_val = .false.
      character(len=:), allocatable :: val_name
   end type disc_opts_t

   type :: jnode
      integer :: k = JK_NULL
      logical :: b = .false.
      real(real64) :: num = 0.0_real64
      integer :: child0 = 0
      integer :: nchild = 0
      integer :: str_a = 0
      integer :: str_n = 0
      integer :: key_a = 0
      integer :: key_n = 0
   end type jnode

   !> One decode owns this pool. Children of a value occupy one contiguous range.
   type :: jpool
      type(jnode), allocatable :: buf_a(:)
      type(jnode), allocatable :: buf_b(:)
      type(jnode), pointer :: node(:) => null()
      integer :: n = 0
      integer :: side = 0
      character(len=:), allocatable :: arena
      character(len=:), allocatable :: arena_b
      integer :: an = 0
      integer :: arena_side = 0
   end type jpool

   !> Reused across decodes. n and an reset to 0. The arrays stay.
   type(jpool), target, save :: json_pool
   logical, save :: json_pool_live = .false.
   !$omp threadprivate(json_pool, json_pool_live)

   type :: jval
      integer :: k = JK_NULL
      logical :: b = .false.
      real(real64) :: num = 0.0_real64
      character(len=:), allocatable :: str
      character(len=:), allocatable :: key
      type(jval), allocatable :: kids(:)
      integer :: slot = 0
      type(jpool), pointer :: pool => null()
      !> When this array is `nrepeat` copies of null, `kids` is unused.
      !> A void list is that shape, and storing one value per element
      !> doubles the memory of a long list.
      integer(int64) :: nrepeat = 0
      integer :: rend_n = 0
      logical :: rend_multi = .false.
   end type jval

   type :: scan_t
      character(len=:), pointer :: s => null()
      !> Bytes of the text being parsed. Aliased for this call, not copied.
      integer(int8), pointer :: raw(:) => null()
      integer :: i = 1
      integer :: n = 0
      !> Number tokens recovered as 0.
      integer :: nbad = 0
      type(jpool), pointer :: pool => null()
   end type scan_t

   !> Flags one encode raises while it walks the message.
   type :: json_enc_t
      !> A pointer has the wrong kind for its schema type.
      logical :: kind_bad = .false.
      !> Compact output writes an integer list in 1 pass.
      logical :: compact = .false.
   end type json_enc_t

   !> State of one decode.
   type :: json_dec_t
      !> A string that is not a number was stored as zero.
      logical :: number_bad = .false.
      !> A numeric value was truncated or saturated. The message is kept.
      logical :: value_bad = .false.
      !> Union members already set, by struct address and discriminant.
      integer :: n = 0
      integer, allocatable :: seg(:)
      integer(int64), allocatable :: off(:)
      integer, allocatable :: disc(:)
   end type json_dec_t

contains

   recursive subroutine clone_jval(dst, src, err)
      type(jval), intent(out) :: dst
      type(jval), intent(in) :: src
      integer, intent(out) :: err
      integer :: i, stat
      err = CAPNP_OK
      dst%k = src%k
      dst%b = src%b
      dst%num = src%num
      dst%nrepeat = src%nrepeat
      dst%rend_n = src%rend_n
      dst%rend_multi = src%rend_multi
      dst%slot = src%slot
      dst%pool => src%pool
      if (allocated(src%str)) dst%str = src%str
      if (allocated(src%key)) dst%key = src%key
      if (src%slot > 0) return
      if (.not. allocated(src%kids)) return
      allocate (dst%kids(size(src%kids)), stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      do i = 1, size(src%kids)
         call clone_jval(dst%kids(i), src%kids(i), err)
         if (err /= CAPNP_OK) return
      end do
   end subroutine clone_jval

   subroutine capnp_json_encode(schema, idx, p, text, err, pretty, brand_env, &
                                 traversal_words)
      type(capnp_dyn_schema_t), intent(inout) :: schema
      integer, intent(in) :: idx
      type(capnp_ptr_t), intent(in) :: p
      character(len=:), allocatable, intent(out) :: text
      integer, intent(out) :: err
      logical, intent(in), optional :: pretty
      type(capnp_brand_env_t), intent(in), optional :: brand_env
      integer(int64), intent(in), optional :: traversal_words
      type(capnp_brand_env_t) :: env
      type(disc_opts_t) :: no_disc
      type(jval) :: root
      type(buf_t) :: buf
      type(json_enc_t) :: cx
      logical :: do_pretty
      integer(int64) :: limit
      err = CAPNP_OK
      text = ''
      if (.not. schema%loaded) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (idx < 1 .or. idx > size(schema%nodes)) then
         err = CAPNP_ERR_ARG
         return
      end if
      call audit_json(schema, idx, err)
      if (err /= CAPNP_OK) return
      limit = CAPNP_DEFAULT_TRAVERSAL_WORDS
      if (present(traversal_words)) limit = traversal_words
      call guard_traversal(p, limit, err)
      if (err /= CAPNP_OK) return
      if (node_which(schema%nodes(idx)) /= NODE_STRUCT) then
         err = CAPNP_ERR_ARG
         return
      end if
      do_pretty = .true.
      if (present(pretty)) do_pretty = pretty
      cx%compact = .not. do_pretty
      if (present(brand_env)) env = brand_env
      if (cx%compact .and. json_plan_ok(schema, idx, env)) then
         call json_from_plan(schema, idx, p, text, err)
         return
      end if
      call build_struct(cx, schema, idx, p, env, no_disc, 0, 0, root, err)
      if (err /= CAPNP_OK) return
      call plan_jval(root, 0, .false., do_pretty, err)
      if (err /= CAPNP_OK) return
      call write_jval(root, buf, 0, .false., do_pretty, err)
      if (err /= CAPNP_OK) return
      call buf_take(buf, text)
      if (cx%kind_bad) err = CAPNP_ERR_KIND
   end subroutine capnp_json_encode

   !> number_failed is true when err is CAPNP_ERR_ARG only because a
   !> number was stored as zero, truncated, or saturated. The message is
   !> complete. capnp 1.4.0 reports that failure and still writes it.
   subroutine capnp_json_decode(schema, idx, text, msg, err, brand_env, number_failed)
      type(capnp_dyn_schema_t), intent(inout) :: schema
      integer, intent(in) :: idx
      character(len=*), intent(in), target :: text
      type(capnp_message_t), intent(inout), target :: msg
      integer, intent(out) :: err
      type(capnp_brand_env_t), intent(in), optional :: brand_env
      logical, intent(out), optional :: number_failed
      type(capnp_brand_env_t) :: env
      type(disc_opts_t) :: no_disc
      type(jval) :: root
      type(capnp_ptr_t) :: obj
      type(scan_t), target :: sc
      type(json_dec_t) :: cx
      type(jpool), target :: local_pool
      integer :: dw, pw, nul
      logical :: token_bad, hold_pool
      err = CAPNP_OK
      token_bad = .false.
      last_number_failed = .false.
      if (present(number_failed)) number_failed = .false.
      if (.not. schema%loaded) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (idx < 1 .or. idx > size(schema%nodes)) then
         err = CAPNP_ERR_ARG
         return
      end if
      call audit_json(schema, idx, err)
      if (err /= CAPNP_OK) return
      if (node_which(schema%nodes(idx)) /= NODE_STRUCT) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (present(brand_env)) env = brand_env
      if (plain_span_try(schema, idx, text, msg, env, err)) return
      if (err /= CAPNP_OK) return
      err = CAPNP_OK
      sc%s => text
      nul = index(text, achar(0))
      if (nul > 0) then
         sc%n = nul - 1
      else
         sc%n = len(text)
      end if
      sc%i = 1
      call scan_bind(sc, local_pool, hold_pool)
      call scan_load(sc, text)
      sc%i = 1
      sc%nbad = 0
      call parse_value(sc, root, 0, err)
      if (err /= CAPNP_OK) then
         call scan_unbind(hold_pool)
         return
      end if
      call jskip(sc)
      if (sc%i <= sc%n) then
         err = CAPNP_ERR_ARG
         call scan_unbind(hold_pool)
         return
      end if
      token_bad = sc%nbad > 0
      if (.not. capnp_builder_rewind(msg)) then
         call capnp_message_free(msg)
         call capnp_message_init_builder(msg, err)
         if (err /= CAPNP_OK) then
            call scan_unbind(hold_pool)
            return
         end if
      end if
      dw = node_struct_data_words(schema%nodes(idx))
      pw = node_struct_pointer_count(schema%nodes(idx))
      obj = capnp_new_struct(msg, dw, pw, err)
      if (err /= CAPNP_OK) then
         call scan_unbind(hold_pool)
         return
      end if
      call capnp_set_root(msg, obj, err)
      if (err /= CAPNP_OK) then
         call scan_unbind(hold_pool)
         return
      end if
      call capnp_plan_prepare(schema, idx, err)
      if (err /= CAPNP_OK) then
         call scan_unbind(hold_pool)
         return
      end if
      call fill_struct(cx, schema, idx, obj, env, no_disc, root, 0, .false., err)
      call scan_unbind(hold_pool)
      ! A later type error drops the recoverable number flag, so the
      ! caller prints nothing for this message.
      if (err /= CAPNP_OK) return
      if (token_bad .or. cx%number_bad .or. cx%value_bad) then
         err = CAPNP_ERR_ARG
         last_number_failed = .true.
         if (present(number_failed)) number_failed = .true.
      end if
   end subroutine capnp_json_decode

   !> number_failed of the last capnp_json_decode on this thread (in an
   !> OpenMP build). Prefer the number_failed argument.
   logical function capnp_json_number_failed() result(y)
      y = last_number_failed
   end function capnp_json_number_failed

   !> Locate one top-level JSON value. beg = 0 and err = 0 means no more input.
   subroutine capnp_json_span(text, from, beg, to, err)
      character(len=*), intent(in), target :: text
      integer, intent(in) :: from
      integer, intent(out) :: beg, to
      integer, intent(out) :: err
      type(scan_t), target :: sc
      type(jval) :: dummy
      type(jpool), target :: local_pool
      logical :: hold_pool
      err = CAPNP_OK
      beg = 0
      to = 0
      sc%s => text
      sc%i = max(from, 1)
      sc%n = len(text)
      call scan_load(sc, text)
      call jskip(sc)
      ! A NUL ends a message that already finished. Bytes from that NUL up to
      ! the next object are discarded, including brackets and quotes. A NUL
      ! before any value has been read stays put and the parse rejects it.
      if (from > 1 .and. sc%i <= sc%n) then
         if (sc%s(sc%i:sc%i) == achar(0)) then
            do while (sc%i <= sc%n)
               if (sc%s(sc%i:sc%i) == '{') exit
               sc%i = sc%i + 1
            end do
         end if
      end if
      call jskip(sc)
      if (sc%i > sc%n) return
      beg = sc%i
      call scan_bind(sc, local_pool, hold_pool)
      call parse_value(sc, dummy, 0, err)
      call scan_unbind(hold_pool)
      if (err /= CAPNP_OK) return
      to = sc%i - 1
      ! Bytes after the value belong to this message until the next object.
      ! A NUL ends the parser's view, so junk between the NUL and that
      ! object is discarded by the next span. Other trailing junk is the
      ! "input remains" failure and must not be reported as a later message.
      call jskip(sc)
      if (sc%i > sc%n) return
      if (sc%s(sc%i:sc%i) == achar(0)) return
      if (sc%s(sc%i:sc%i) == '{') return
      err = CAPNP_ERR_ARG
      beg = 0
      to = 0
   end subroutine capnp_json_span

   recursive subroutine build_struct(cx, schema, idx, p, env, parent_disc, depth, gdepth, jv, err)
      type(json_enc_t), intent(inout) :: cx
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx, depth, gdepth
      type(capnp_ptr_t), intent(in) :: p
      type(capnp_brand_env_t), intent(in) :: env
      type(disc_opts_t), intent(in) :: parent_disc
      type(jval), intent(out) :: jv
      integer, intent(out) :: err
      integer :: n
      err = CAPNP_OK
      if (node_id(schema%nodes(idx)) == JSON_VALUE_ID) then
         call json_value_to_jval(cx, schema, idx, p, env, depth, gdepth, jv, err)
         return
      end if
      jv%k = JK_OBJ
      n = 0
      call append_struct_fields(cx, schema, idx, p, env, '', parent_disc, '', depth, gdepth, jv%kids, n, err)
      if (err /= CAPNP_OK) return
      call trim_kids(jv%kids, n, err)
      if (err /= CAPNP_OK) return
   end subroutine build_struct

   recursive subroutine append_struct_fields(cx, schema, idx, p, env, pfx, parent_disc, union_decl, &
                                             depth, gdepth, kids, n, err)
      type(json_enc_t), intent(inout) :: cx
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx, depth, gdepth
      type(capnp_ptr_t), intent(in) :: p
      type(capnp_brand_env_t), intent(in) :: env
      character(len=*), intent(in) :: pfx, union_decl
      type(disc_opts_t), intent(in) :: parent_disc
      type(jval), allocatable, intent(inout) :: kids(:)
      integer, intent(inout) :: n
      integer, intent(out) :: err
      type(capnp_ptr_t) :: fl, f, al, raw_t, t, q, dv
      type(capnp_brand_env_t) :: cenv
      type(disc_opts_t) :: opts, gdisc, no_disc
      type(jval) :: one, dtag
      character(len=:), allocatable :: nm, raw_nm, fpfx, dkey, vkey
      integer :: i, nf, active, fd, gidx, sidx
      logical :: show, is_flat
      err = CAPNP_OK
      if (depth > depth_cap(p) .or. gdepth > size(schema%nodes)) then
         err = CAPNP_ERR_DEPTH
         return
      end if
      if (idx < 1 .or. idx > size(schema%nodes)) then
         err = CAPNP_ERR_ARG
         return
      end if
      fl = node_struct_fields(schema%nodes(idx), err)
      if (err /= CAPNP_OK) return
      nf = int(capnp_list_len(fl))
      do i = 0, nf - 1
         f = capnp_list_get_struct(fl, i, err)
         if (err /= CAPNP_OK) return
         if (field_discriminant(f) /= NO_DISCRIMINANT) cycle
         call flatten_opts(f, is_flat, fpfx, err)
         if (err /= CAPNP_OK) return
         if (is_flat) then
            if (field_which(f) == FIELD_GROUP) then
               gidx = capnp_codec_find_id(schema, field_group_type_id(f))
               if (gidx == 0) then
                  err = CAPNP_ERR_ARG
                  return
               end if
               call field_name(f, raw_nm, err)
               if (err /= CAPNP_OK) return
               al = field_annotations(f, err)
               if (err /= CAPNP_OK) return
               call read_disc_opts(al, gdisc, err)
               if (err /= CAPNP_OK) return
               call append_struct_fields(cx, schema, gidx, p, env, pfx//fpfx, gdisc, raw_nm, &
                                         depth, gdepth + 1, kids, n, err)
               if (err /= CAPNP_OK) return
            else
               show = capnp_codec_field_present(f, p, err)
               if (err /= CAPNP_OK) return
               if (.not. show) cycle
               raw_t = field_slot_type(f, err)
               if (err /= CAPNP_OK) return
               t = capnp_brand_resolve(env, raw_t)
               if (type_which(t) /= TYPE_STRUCT) then
                  err = CAPNP_ERR_KIND
                  return
               end if
               q = capnp_getp(p, int(field_slot_offset(f)), err)
               if (err /= CAPNP_OK) return
               sidx = capnp_codec_find_id(schema, type_type_id(t))
               if (sidx == 0) then
                  err = CAPNP_ERR_ARG
                  return
               end if
               call capnp_brand_enter(env, t, cenv, err)
               if (err /= CAPNP_OK) return
               call append_struct_fields(cx, schema, sidx, q, cenv, pfx//fpfx, no_disc, '', &
                                         depth + 1, 0, kids, n, err)
               if (err /= CAPNP_OK) return
            end if
         else
            show = capnp_codec_field_present(f, p, err)
            if (err /= CAPNP_OK) return
            if (.not. show) cycle
            call json_field_name(f, nm, err)
            if (err /= CAPNP_OK) return
            call build_field_value(cx, schema, f, p, env, depth, gdepth, one, err)
            if (err /= CAPNP_OK) return
            one%key = pfx//nm
            call append_kid(kids, n, one, err)
            if (err /= CAPNP_OK) return
         end if
      end do

      if (node_struct_discriminant_count(schema%nodes(idx)) <= 0) return
      if (parent_disc%active) then
         opts = parent_disc
      else
         al = node_annotations(schema%nodes(idx), err)
         if (err /= CAPNP_OK) return
         call read_disc_opts(al, opts, err)
         if (err /= CAPNP_OK) return
      end if
      if (p%kind == CAPNP_PK_NULL) then
         active = 0
      else
         active = capnp_which(p, int(node_struct_discriminant_offset(schema%nodes(idx))))
      end if
      do i = 0, nf - 1
         f = capnp_list_get_struct(fl, i, err)
         if (err /= CAPNP_OK) return
         fd = field_discriminant(f)
         if (fd /= active) cycle
         call json_field_name(f, nm, err)
         if (err /= CAPNP_OK) return
         call flatten_opts(f, is_flat, fpfx, err)
         if (err /= CAPNP_OK) return
         if (opts%active .and. opts%has_val .and. is_flat) then
            err = CAPNP_ERR_ARG
            return
         end if
         dkey = ''
         if (opts%active) then
            if (opts%has_name) then
               dkey = pfx//opts%name
            else if (len(union_decl) > 0) then
               dkey = pfx//union_decl
            end if
            if (len(dkey) > 0) then
               dtag%k = JK_STR
               dtag%str = nm
               dtag%key = dkey
               call append_kid(kids, n, dtag, err)
               if (err /= CAPNP_OK) return
            end if
            if (field_which(f) == FIELD_SLOT) then
               raw_t = field_slot_type(f, err)
               if (err /= CAPNP_OK) return
               t = capnp_brand_resolve(env, raw_t)
               if (type_which(t) == TYPE_VOID .and. len(dkey) > 0) exit
            end if
         end if
         if (is_flat) then
            if (field_which(f) == FIELD_GROUP) then
               gidx = capnp_codec_find_id(schema, field_group_type_id(f))
               if (gidx == 0) then
                  err = CAPNP_ERR_ARG
                  return
               end if
               call field_name(f, raw_nm, err)
               if (err /= CAPNP_OK) return
               al = field_annotations(f, err)
               if (err /= CAPNP_OK) return
               call read_disc_opts(al, gdisc, err)
               if (err /= CAPNP_OK) return
               call append_struct_fields(cx, schema, gidx, p, env, pfx//fpfx, gdisc, raw_nm, &
                                         depth, gdepth + 1, kids, n, err)
               if (err /= CAPNP_OK) return
            else
               raw_t = field_slot_type(f, err)
               if (err /= CAPNP_OK) return
               t = capnp_brand_resolve(env, raw_t)
               if (type_which(t) /= TYPE_STRUCT) then
                  err = CAPNP_ERR_KIND
                  return
               end if
               q = capnp_ptr_t()
               if (p%kind /= CAPNP_PK_NULL) then
                  q = capnp_getp(p, int(field_slot_offset(f)), err)
                  if (err /= CAPNP_OK) return
               end if
               call expect_struct_ptr(cx, q)
               if (q%kind == CAPNP_PK_NULL) then
                  dv = field_slot_default(f, err)
                  if (err /= CAPNP_OK) return
                  if (dv%kind /= CAPNP_PK_NULL) then
                     q = value_pointer(dv, err)
                     if (err /= CAPNP_OK) return
                  end if
               end if
               sidx = capnp_codec_find_id(schema, type_type_id(t))
               if (sidx == 0) then
                  err = CAPNP_ERR_ARG
                  return
               end if
               call capnp_brand_enter(env, t, cenv, err)
               if (err /= CAPNP_OK) return
               call append_struct_fields(cx, schema, sidx, q, cenv, pfx//fpfx, no_disc, '', &
                                         depth + 1, 0, kids, n, err)
               if (err /= CAPNP_OK) return
            end if
         else
            if (opts%active .and. opts%has_val) then
               vkey = pfx//opts%val_name
            else
               vkey = pfx//nm
            end if
            call build_field_value(cx, schema, f, p, env, depth, gdepth, one, err)
            if (err /= CAPNP_OK) return
            one%key = vkey
            call append_kid(kids, n, one, err)
            if (err /= CAPNP_OK) return
         end if
         exit
      end do
   end subroutine append_struct_fields

   recursive subroutine build_field_value(cx, schema, f, p, env, depth, gdepth, jv, err)
      type(json_enc_t), intent(inout) :: cx
      type(capnp_dyn_schema_t), intent(in) :: schema
      type(capnp_ptr_t), intent(in) :: f, p
      type(capnp_brand_env_t), intent(in) :: env
      integer, intent(in) :: depth, gdepth
      type(jval), intent(out) :: jv
      integer, intent(out) :: err
      type(capnp_ptr_t) :: raw_t, t, q, et, dv, al
      type(capnp_brand_env_t) :: cenv
      type(disc_opts_t) :: gdisc, no_disc
      integer(int8), allocatable :: raw(:)
      integer :: tw, idx, mode, stat
      integer(int64) :: off
      err = CAPNP_OK
      if (field_which(f) == FIELD_GROUP) then
         idx = capnp_codec_find_id(schema, field_group_type_id(f))
         if (idx == 0) then
            err = CAPNP_ERR_ARG
            return
         end if
         al = field_annotations(f, err)
         if (err /= CAPNP_OK) return
         call read_disc_opts(al, gdisc, err)
         if (err /= CAPNP_OK) return
         call build_struct(cx, schema, idx, p, env, gdisc, depth, gdepth + 1, jv, err)
         return
      end if
      raw_t = field_slot_type(f, err)
      if (err /= CAPNP_OK) return
      t = capnp_brand_resolve(env, raw_t)
      dv = field_slot_default(f, err)
      if (err /= CAPNP_OK) return
      tw = type_which(t)
      off = field_slot_offset(f)
      mode = data_mode(f, err)
      if (err /= CAPNP_OK) return
      select case (tw)
      case (TYPE_VOID)
         jv%k = JK_NULL
      case (TYPE_BOOL)
         jv%k = JK_BOOL
         jv%b = capnp_get_bool(p, off, default=capnp_def_bool(dv))
      case (TYPE_INT8)
         jv%k = JK_NUM
         call capnp_fmt_i64(int(capnp_get_i8(p, off, default=capnp_def_i8(dv)), int64), jv%str)
      case (TYPE_INT16)
         jv%k = JK_NUM
         call capnp_fmt_i64(int(capnp_get_i16(p, off*2_int64, default=capnp_def_i16(dv)), int64), jv%str)
      case (TYPE_INT32)
         jv%k = JK_NUM
         call capnp_fmt_i64(int(capnp_get_i32(p, off*4_int64, default=capnp_def_i32(dv)), int64), jv%str)
      case (TYPE_INT64)
         jv%k = JK_STR
         call capnp_fmt_i64(capnp_get_i64(p, off*8_int64, default=capnp_def_i64(dv)), jv%str)
      case (TYPE_UINT8)
         jv%k = JK_NUM
         call capnp_fmt_u64(int(capnp_get_u8(p, off, default=capnp_def_u8(dv)), int64), jv%str)
      case (TYPE_UINT16)
         jv%k = JK_NUM
         call capnp_fmt_u64(int(capnp_get_u16(p, off*2_int64, default=capnp_def_u16(dv)), int64), jv%str)
      case (TYPE_UINT32)
         jv%k = JK_NUM
         call capnp_fmt_u64(capnp_get_u32(p, off*4_int64, default=capnp_def_u32(dv)), jv%str)
      case (TYPE_UINT64)
         jv%k = JK_STR
         call capnp_fmt_u64(capnp_get_i64(p, off*8_int64, default=capnp_def_i64(dv)), jv%str)
      case (TYPE_FLOAT32)
         call put_float_jval(real(capnp_get_f32(p, off*4_int64, default=capnp_def_f32(dv)), real64), jv)
      case (TYPE_FLOAT64)
         call put_float_jval(capnp_get_f64(p, off*8_int64, default=capnp_def_f64(dv)), jv)
      case (TYPE_TEXT)
         jv%k = JK_STR
         q = capnp_ptr_t()
         if (p%kind /= CAPNP_PK_NULL) then
            q = capnp_getp(p, int(off), err)
            if (err == CAPNP_ERR_KIND .or. err == CAPNP_ERR_BOUNDS) then
               cx%kind_bad = .true.
               err = CAPNP_OK
               q = capnp_ptr_t()
            end if
            if (err /= CAPNP_OK) return
         end if
         if (q%kind == CAPNP_PK_NULL) then
            if (dv%kind /= CAPNP_PK_NULL) then
               call value_text(dv, jv%str, err)
            else
               jv%str = ''
            end if
         else
            call capnp_get_text(p, int(off), jv%str, err)
            if (err == CAPNP_ERR_KIND) then
               cx%kind_bad = .true.
               err = CAPNP_OK
               jv%str = ''
            end if
         end if
      case (TYPE_DATA)
         q = capnp_ptr_t()
         if (p%kind /= CAPNP_PK_NULL) then
            q = capnp_getp(p, int(off), err)
            if (err == CAPNP_ERR_KIND .or. err == CAPNP_ERR_BOUNDS) then
               cx%kind_bad = .true.
               err = CAPNP_OK
               q = capnp_ptr_t()
            end if
            if (err /= CAPNP_OK) return
         end if
         if (q%kind == CAPNP_PK_NULL) then
            if (dv%kind /= CAPNP_PK_NULL) then
               call value_data(dv, raw, err)
               if (err /= CAPNP_OK) return
            else
               allocate (raw(0), stat=stat)
               if (stat /= 0) then
                  err = CAPNP_ERR_ALLOC
                  return
               end if
            end if
         else
            call capnp_get_data(p, int(off), raw, err)
            if (err == CAPNP_ERR_KIND) then
               ! get_data already left an empty buffer allocated.
               cx%kind_bad = .true.
               err = CAPNP_OK
               if (.not. allocated(raw)) then
                  allocate (raw(0), stat=stat)
                  if (stat /= 0) then
                     err = CAPNP_ERR_ALLOC
                     return
                  end if
               end if
            end if
            if (err /= CAPNP_OK) return
         end if
         call build_data_jval(raw, mode, jv, err)
         if (err /= CAPNP_OK) return
      case (TYPE_ENUM)
         call build_enum_jval(schema, t, int(capnp_get_u16(p, off*2_int64, default=capnp_def_u16(dv))), jv, err)
      case (TYPE_LIST)
         q = capnp_ptr_t()
         if (p%kind /= CAPNP_PK_NULL) then
            q = capnp_getp(p, int(off), err)
            if (err == CAPNP_ERR_KIND .or. err == CAPNP_ERR_BOUNDS) then
               cx%kind_bad = .true.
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
         call build_list(cx, schema, et, q, env, depth + 1, jv, err)
      case (TYPE_STRUCT)
         q = capnp_ptr_t()
         if (p%kind /= CAPNP_PK_NULL) then
            q = capnp_getp(p, int(off), err)
            if (err /= CAPNP_OK) return
         end if
         call expect_struct_ptr(cx, q)
         if (q%kind == CAPNP_PK_NULL .and. dv%kind /= CAPNP_PK_NULL) then
            q = value_pointer(dv, err)
            if (err /= CAPNP_OK) return
         end if
         idx = capnp_codec_find_id(schema, type_type_id(t))
         if (idx == 0) then
            err = CAPNP_ERR_ARG
            return
         end if
         call capnp_brand_enter(env, t, cenv, err)
         if (err /= CAPNP_OK) return
         call build_struct(cx, schema, idx, q, cenv, no_disc, depth + 1, 0, jv, err)
      case default
         err = CAPNP_ERR_KIND
      end select
   end subroutine build_field_value

   recursive subroutine build_list(cx, schema, raw_et, lst, env, depth, jv, err)
      type(json_enc_t), intent(inout) :: cx
      type(capnp_dyn_schema_t), intent(in) :: schema
      type(capnp_ptr_t), intent(in) :: raw_et, lst
      type(capnp_brand_env_t), intent(in) :: env
      integer, intent(in) :: depth
      type(jval), intent(out) :: jv
      integer, intent(out) :: err
      type(capnp_ptr_t) :: et
      type(jval) :: one
      integer(int64) :: i, nlen
      integer :: n, stat
      err = CAPNP_OK
      jv%k = JK_ARR
      if (depth > depth_cap(lst)) then
         err = CAPNP_ERR_DEPTH
         return
      end if
      if (lst%kind /= CAPNP_PK_LIST) then
         if (lst%kind /= CAPNP_PK_NULL) cx%kind_bad = .true.
         return
      end if
      et = capnp_brand_resolve(env, raw_et)
      if (.not. json_list_ok(et, lst)) then
         cx%kind_bad = .true.
         return
      end if
      nlen = capnp_list_len(lst)
      ! Void elements are null. One repeat count stands in for the list
      ! so a long list does not allocate a value per element.
      if (type_which(et) == TYPE_VOID) then
         if (nlen > 0_int64) jv%nrepeat = nlen
         return
      end if
      if (cx%compact .and. type_which(et) == TYPE_INT32 .and. nlen > 0_int64 .and. &
          nlen <= int(huge(n), int64)) then
         block
            integer(int32), allocatable :: vals(:)
            allocate (vals(0:int(nlen) - 1), stat=stat)
            if (stat == 0) then
               call capnp_list_get_items_i32(lst, vals, err)
               if (err == CAPNP_OK) then
                  jv%k = JK_RAW
                  call capnp_bracket_i32(vals, int(nlen), ',', jv%str, err)
                  return
               end if
               if (err /= CAPNP_ERR_KIND) return
               err = CAPNP_OK
            end if
         end block
      end if
      if (cx%compact) then
         if (capnp_plain_int_list(et, lst, ',', .true., jv%str, err)) then
            if (err /= CAPNP_OK) return
            jv%k = JK_RAW
            return
         end if
         if (err /= CAPNP_OK) return
      end if
      n = 0
      do i = 0_int64, nlen - 1_int64
         call build_element(cx, schema, et, lst, i, env, depth + 1, one, err)
         if (err /= CAPNP_OK) return
         call append_kid(jv%kids, n, one, err)
         if (err /= CAPNP_OK) return
      end do
      call trim_kids(jv%kids, n, err)
      if (err /= CAPNP_OK) return
   end subroutine build_list

   recursive subroutine build_element(cx, schema, et, lst, i, env, depth, jv, err)
      type(json_enc_t), intent(inout) :: cx
      type(capnp_dyn_schema_t), intent(in) :: schema
      type(capnp_ptr_t), intent(in) :: et, lst
      integer(int64), intent(in) :: i
      type(capnp_brand_env_t), intent(in) :: env
      integer, intent(in) :: depth
      type(jval), intent(out) :: jv
      integer, intent(out) :: err
      type(capnp_ptr_t) :: q, inner, el
      type(capnp_brand_env_t) :: cenv
      type(disc_opts_t) :: no_disc
      integer(int8), allocatable :: raw(:)
      integer :: tw, idx, ord
      err = CAPNP_OK
      tw = type_which(et)
      select case (tw)
      case (TYPE_VOID)
         jv%k = JK_NULL
      case (TYPE_BOOL)
         jv%k = JK_BOOL
         jv%b = capnp_list_get_bool(lst, i, err)
      case (TYPE_INT8)
         jv%k = JK_NUM
         call capnp_fmt_i64(int(capnp_list_get_i8(lst, i, err), int64), jv%str)
      case (TYPE_INT16)
         jv%k = JK_NUM
         call capnp_fmt_i64(int(capnp_list_get_i16(lst, i, err), int64), jv%str)
      case (TYPE_INT32)
         jv%k = JK_NUM
         call capnp_fmt_i64(int(capnp_list_get_i32(lst, i, err), int64), jv%str)
      case (TYPE_INT64)
         jv%k = JK_STR
         call capnp_fmt_i64(capnp_list_get_i64(lst, i, err), jv%str)
      case (TYPE_UINT8)
         jv%k = JK_NUM
         call capnp_fmt_u64(int(capnp_u_of_i8(capnp_list_get_i8(lst, i, err)), int64), jv%str)
      case (TYPE_UINT16)
         jv%k = JK_NUM
         call capnp_fmt_u64(int(capnp_u_of_i16(capnp_list_get_i16(lst, i, err)), int64), jv%str)
      case (TYPE_UINT32)
         jv%k = JK_NUM
         call capnp_fmt_u64(capnp_u_of_i32(capnp_list_get_i32(lst, i, err)), jv%str)
      case (TYPE_UINT64)
         jv%k = JK_STR
         call capnp_fmt_u64(capnp_list_get_i64(lst, i, err), jv%str)
      case (TYPE_FLOAT32)
         call put_float_jval(real(capnp_list_get_f32(lst, i, err), real64), jv)
      case (TYPE_FLOAT64)
         call put_float_jval(capnp_list_get_f64(lst, i, err), jv)
      case (TYPE_ENUM)
         ord = capnp_u_of_i16(capnp_list_get_i16(lst, i, err))
         if (err /= CAPNP_OK) return
         call build_enum_jval(schema, et, ord, jv, err)
      case (TYPE_TEXT)
         jv%k = JK_STR
         call capnp_list_get_text(lst, int(i), jv%str, err)
      case (TYPE_DATA)
         call capnp_get_data(lst, int(i), raw, err)
         if (err /= CAPNP_OK) return
         call build_data_jval(raw, 0, jv, err)
         if (err /= CAPNP_OK) return
      case (TYPE_LIST)
         q = capnp_list_getp(lst, int(i), err)
         if (err /= CAPNP_OK) return
         inner = type_list_element(et, err)
         if (err /= CAPNP_OK) return
         call build_list(cx, schema, inner, q, env, depth, jv, err)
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
         call build_struct(cx, schema, idx, el, cenv, no_disc, depth, 0, jv, err)
      case default
         err = CAPNP_ERR_KIND
      end select
   end subroutine build_element

   subroutine put_float_jval(x, jv)
      real(real64), intent(in) :: x
      type(jval), intent(out) :: jv
      integer(int64) :: bits
      if (ieee_nan(x)) then
         jv%k = JK_STR
         jv%str = 'NaN'
      else if (.not. ieee_finite(x)) then
         jv%k = JK_STR
         bits = transfer(x, 0_int64)
         if (iand(bits, int(z'8000000000000000', int64)) /= 0_int64) then
            jv%str = '-Infinity'
         else
            jv%str = 'Infinity'
         end if
      else
         jv%k = JK_NUM
         call capnp_fmt_f64(x, jv%str)
      end if
   end subroutine put_float_jval

   subroutine build_data_jval(raw, mode, jv, err)
      integer(int8), intent(in) :: raw(:)
      integer, intent(in) :: mode
      type(jval), intent(out) :: jv
      integer, intent(out) :: err
      type(jval) :: one
      integer :: i, n, stat, lb
      err = CAPNP_OK
      if (mode == 1) then
         jv%k = JK_STR
         call b64_encode(raw, jv%str, err)
         return
      else if (mode == 2) then
         jv%k = JK_STR
         call hex_encode(raw, jv%str, err)
         return
      end if
      jv%k = JK_ARR
      n = size(raw)
      if (n <= 0) return
      allocate (jv%kids(n), stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      lb = lbound(raw, 1)
      do i = 0, n - 1
         one%k = JK_NUM
         call capnp_fmt_u64(int(capnp_u_of_i8(raw(lb + i)), int64), one%str)
         call take_jval(jv%kids(i + 1), one)
      end do
   end subroutine build_data_jval

   subroutine build_enum_jval(schema, t, ord, jv, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      type(capnp_ptr_t), intent(in) :: t
      integer, intent(in) :: ord
      type(jval), intent(out) :: jv
      integer, intent(out) :: err
      type(capnp_ptr_t) :: el, e, al
      character(len=:), allocatable :: nm
      integer :: idx, n
      err = CAPNP_OK
      idx = capnp_codec_find_id(schema, type_type_id(t))
      if (idx /= 0) then
         el = node_enumerants(schema%nodes(idx), err)
         if (err /= CAPNP_OK) return
         n = int(capnp_list_len(el))
         if (ord >= 0 .and. ord < n) then
            e = capnp_list_get_struct(el, ord, err)
            if (err /= CAPNP_OK) return
            call enumerant_name(e, nm, err)
            if (err /= CAPNP_OK) return
            al = enumerant_annotations(e, err)
            if (err == CAPNP_OK) call name_override(al, nm, err)
            if (err /= CAPNP_OK) return
            jv%k = JK_STR
            jv%str = nm
            return
         end if
      end if
      jv%k = JK_NUM
      call capnp_fmt_i64(int(ord, int64), jv%str)
   end subroutine build_enum_jval

   recursive subroutine plan_jval(jv, indent, has_prefix, pretty, err)
      type(jval), intent(inout) :: jv
      integer, intent(in) :: indent
      logical, intent(in) :: has_prefix, pretty
      integer, intent(out) :: err
      integer, allocatable :: lens(:)
      logical, allocatable :: multis(:)
      character(len=:), allocatable :: prefix, delim, suffix, key
      integer :: i, n, sub, mx, colon_n, piece_n, body_n, stat
      logical :: any_multi, multi
      err = CAPNP_OK
      jv%rend_multi = .false.
      select case (jv%k)
      case (JK_NULL)
         jv%rend_n = 4
      case (JK_BOOL)
         if (jv%b) then
            jv%rend_n = 4
         else
            jv%rend_n = 5
         end if
      case (JK_NUM, JK_RAW)
         jv%rend_n = 0
         if (allocated(jv%str)) jv%rend_n = len(jv%str)
      case (JK_STR)
         if (allocated(jv%str)) then
            jv%rend_n = quote_len(jv%str)
         else
            jv%rend_n = quote_len('')
         end if
      case (JK_ARR)
         if (jv%nrepeat > 0_int64) then
            call null_list_len(jv%nrepeat, pretty, jv%rend_n, err)
            return
         end if
         n = 0
         if (allocated(jv%kids)) n = size(jv%kids)
         sub = indent
         if (n > 1) sub = indent + 1
         do i = 1, n
            call plan_jval(jv%kids(i), sub, .false., pretty, err)
            if (err /= CAPNP_OK) return
         end do
         call plan_pieces(n, .false., 0, lens, multis, mx, any_multi, jv, err)
         if (err /= CAPNP_OK) return
         call finish_group(jv, n, lens, mx, any_multi, indent, has_prefix, pretty)
      case (JK_OBJ)
         n = 0
         if (allocated(jv%kids)) n = size(jv%kids)
         sub = indent
         if (n > 1) sub = indent + 1
         if (pretty) then
            colon_n = 2
         else
            colon_n = 1
         end if
         do i = 1, n
            call plan_jval(jv%kids(i), sub, .true., pretty, err)
            if (err /= CAPNP_OK) return
         end do
         allocate (lens(max(n, 1)), multis(max(n, 1)), stat=stat)
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            return
         end if
         mx = 0
         any_multi = .false.
         do i = 1, n
            if (allocated(jv%kids(i)%key)) then
               key = jv%kids(i)%key
            else
               key = ''
            end if
            piece_n = quote_len(key) + colon_n + jv%kids(i)%rend_n
            lens(i) = piece_n
            multis(i) = jv%kids(i)%rend_multi
            if (multis(i)) any_multi = .true.
            mx = max(mx, piece_n)
         end do
         call finish_group(jv, n, lens, mx, any_multi, indent, has_prefix, pretty)
      case (JK_CALL)
         n = 0
         if (allocated(jv%kids)) n = size(jv%kids)
         sub = indent
         if (n > 1) sub = indent + 1
         do i = 1, n
            call plan_jval(jv%kids(i), sub, .false., pretty, err)
            if (err /= CAPNP_OK) return
         end do
         call plan_pieces(n, .false., 0, lens, multis, mx, any_multi, jv, err)
         if (err /= CAPNP_OK) return
         call join_shape(n, mx, any_multi, indent, .true., pretty, multi, prefix, delim, suffix)
         body_n = len(prefix) + len(suffix)
         if (n > 0) body_n = body_n + sum(lens(1:n)) + len(delim)*(n - 1)
         jv%rend_multi = multi
         jv%rend_n = body_n + 2
         if (allocated(jv%str)) jv%rend_n = jv%rend_n + len(jv%str)
      case default
         jv%rend_n = 4
      end select
   end subroutine plan_jval

   recursive subroutine write_jval(jv, buf, indent, has_prefix, pretty, err)
      type(jval), intent(in) :: jv
      type(buf_t), intent(inout) :: buf
      integer, intent(in) :: indent
      logical, intent(in) :: has_prefix, pretty
      integer, intent(out) :: err
      integer, allocatable :: lens(:)
      logical, allocatable :: multis(:)
      character(len=:), allocatable :: prefix, delim, suffix, quoted, colon, key
      integer :: i, n, sub, mx, colon_n, piece_n
      logical :: any_multi, multi
      err = CAPNP_OK
      select case (jv%k)
      case (JK_NULL)
         call buf_add(buf, 'null', err)
      case (JK_BOOL)
         if (jv%b) then
            call buf_add(buf, 'true', err)
         else
            call buf_add(buf, 'false', err)
         end if
      case (JK_NUM, JK_RAW)
         if (allocated(jv%str)) call buf_add(buf, jv%str, err)
      case (JK_STR)
         if (allocated(jv%str)) then
            call json_quote(jv%str, quoted, err)
         else
            call json_quote('', quoted, err)
         end if
         if (err /= CAPNP_OK) return
         call buf_add(buf, quoted, err)
      case (JK_ARR)
         if (jv%nrepeat > 0_int64) then
            call write_null_list(buf, jv%nrepeat, pretty, err)
            return
         end if
         n = 0
         if (allocated(jv%kids)) n = size(jv%kids)
         sub = indent
         if (n > 1) sub = indent + 1
         call plan_pieces(n, .false., 0, lens, multis, mx, any_multi, jv, err)
         if (err /= CAPNP_OK) return
         call join_shape(n, mx, any_multi, indent, has_prefix, pretty, multi, prefix, delim, suffix)
         call buf_add(buf, '[', err)
         if (err /= CAPNP_OK) return
         call buf_add(buf, prefix, err)
         if (err /= CAPNP_OK) return
         do i = 1, n
            if (i > 1) then
               call buf_add(buf, delim, err)
               if (err /= CAPNP_OK) return
            end if
            call write_jval(jv%kids(i), buf, sub, .false., pretty, err)
            if (err /= CAPNP_OK) return
         end do
         call buf_add(buf, suffix, err)
         if (err /= CAPNP_OK) return
         call buf_add(buf, ']', err)
      case (JK_OBJ)
         n = 0
         if (allocated(jv%kids)) n = size(jv%kids)
         sub = indent
         if (n > 1) sub = indent + 1
         if (pretty) then
            colon = ': '
            colon_n = 2
         else
            colon = ':'
            colon_n = 1
         end if
         allocate (lens(max(n, 1)), multis(max(n, 1)))
         mx = 0
         any_multi = .false.
         do i = 1, n
            if (allocated(jv%kids(i)%key)) then
               key = jv%kids(i)%key
            else
               key = ''
            end if
            piece_n = quote_len(key) + colon_n + jv%kids(i)%rend_n
            lens(i) = piece_n
            multis(i) = jv%kids(i)%rend_multi
            if (multis(i)) any_multi = .true.
            mx = max(mx, piece_n)
         end do
         call join_shape(n, mx, any_multi, indent, has_prefix, pretty, multi, prefix, delim, suffix)
         call buf_add(buf, '{', err)
         if (err /= CAPNP_OK) return
         call buf_add(buf, prefix, err)
         if (err /= CAPNP_OK) return
         do i = 1, n
            if (i > 1) then
               call buf_add(buf, delim, err)
               if (err /= CAPNP_OK) return
            end if
            if (allocated(jv%kids(i)%key)) then
               call json_quote(jv%kids(i)%key, quoted, err)
            else
               call json_quote('', quoted, err)
            end if
            if (err /= CAPNP_OK) return
            call buf_add(buf, quoted//colon, err)
            if (err /= CAPNP_OK) return
            call write_jval(jv%kids(i), buf, sub, .true., pretty, err)
            if (err /= CAPNP_OK) return
         end do
         call buf_add(buf, suffix, err)
         if (err /= CAPNP_OK) return
         call buf_add(buf, '}', err)
      case (JK_CALL)
         n = 0
         if (allocated(jv%kids)) n = size(jv%kids)
         sub = indent
         if (n > 1) sub = indent + 1
         call plan_pieces(n, .false., 0, lens, multis, mx, any_multi, jv, err)
         if (err /= CAPNP_OK) return
         call join_shape(n, mx, any_multi, indent, .true., pretty, multi, prefix, delim, suffix)
         if (allocated(jv%str)) then
            call buf_add(buf, jv%str, err)
            if (err /= CAPNP_OK) return
         end if
         call buf_add(buf, '(', err)
         if (err /= CAPNP_OK) return
         call buf_add(buf, prefix, err)
         if (err /= CAPNP_OK) return
         do i = 1, n
            if (i > 1) then
               call buf_add(buf, delim, err)
               if (err /= CAPNP_OK) return
            end if
            call write_jval(jv%kids(i), buf, sub, .false., pretty, err)
            if (err /= CAPNP_OK) return
         end do
         call buf_add(buf, suffix, err)
         if (err /= CAPNP_OK) return
         call buf_add(buf, ')', err)
      case default
         call buf_add(buf, 'null', err)
      end select
   end subroutine write_jval

   subroutine plan_pieces(n, objects, colon_n, lens, multis, mx, any_multi, jv, err)
      integer, intent(in) :: n, colon_n
      logical, intent(in) :: objects
      integer, allocatable, intent(out) :: lens(:)
      logical, allocatable, intent(out) :: multis(:)
      integer, intent(out) :: mx
      logical, intent(out) :: any_multi
      type(jval), intent(in) :: jv
      integer, intent(out) :: err
      integer :: i, stat
      err = CAPNP_OK
      mx = 0
      any_multi = .false.
      allocate (lens(max(n, 1)), multis(max(n, 1)), stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      do i = 1, n
         lens(i) = jv%kids(i)%rend_n
         multis(i) = jv%kids(i)%rend_multi
         if (objects) lens(i) = lens(i) + colon_n
         if (multis(i)) any_multi = .true.
         mx = max(mx, lens(i))
      end do
   end subroutine plan_pieces

   subroutine finish_group(jv, n, lens, mx, any_multi, indent, has_prefix, pretty)
      type(jval), intent(inout) :: jv
      integer, intent(in) :: n, mx, indent
      integer, intent(in) :: lens(:)
      logical, intent(in) :: any_multi, has_prefix, pretty
      character(len=:), allocatable :: prefix, delim, suffix
      logical :: multi
      integer :: body_n
      call join_shape(n, mx, any_multi, indent, has_prefix, pretty, multi, prefix, delim, suffix)
      body_n = len(prefix) + len(suffix)
      if (n > 0) body_n = body_n + sum(lens(1:n)) + len(delim)*(n - 1)
      jv%rend_multi = multi
      jv%rend_n = body_n + 2
   end subroutine finish_group

   subroutine null_list_len(n, pretty, out_n, err)
      integer(int64), intent(in) :: n
      logical, intent(in) :: pretty
      integer, intent(out) :: out_n
      integer, intent(out) :: err
      integer(int64) :: dlen, total
      err = CAPNP_OK
      out_n = 2
      if (n <= 0_int64) return
      if (pretty) then
         dlen = 2_int64
      else
         dlen = 1_int64
      end if
      total = 2_int64 + 4_int64*n + dlen*(n - 1_int64)
      if (total > int(huge(out_n), int64)) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      out_n = int(total)
   end subroutine null_list_len

   subroutine write_null_list(buf, n, pretty, err)
      type(buf_t), intent(inout) :: buf
      integer(int64), intent(in) :: n
      logical, intent(in) :: pretty
      integer, intent(out) :: err
      character(len=:), allocatable :: token
      integer(int64) :: i
      err = CAPNP_OK
      if (n <= 0_int64) then
         call buf_add(buf, '[]', err)
         return
      end if
      if (pretty) then
         token = ', '
      else
         token = ','
      end if
      call buf_add(buf, '[null', err)
      if (err /= CAPNP_OK) return
      do i = 2_int64, n
         call buf_add(buf, token//'null', err)
         if (err /= CAPNP_OK) return
      end do
      call buf_add(buf, ']', err)
   end subroutine write_null_list

   subroutine join_shape(n, mx, any_multi, indent, has_prefix, pretty, multi, prefix, delim, suffix)
      integer, intent(in) :: n, mx, indent
      logical, intent(in) :: any_multi, has_prefix, pretty
      logical, intent(out) :: multi
      character(len=:), allocatable, intent(out) :: prefix, delim, suffix
      character(len=:), allocatable :: sp
      multi = .false.
      if (.not. pretty) then
         delim = ','
         prefix = ''
         suffix = ''
      else if (n > 1 .and. (any_multi .or. mx > 50)) then
         sp = repeat(' ', (indent + 1)*2)
         delim = ','//achar(10)//sp
         multi = .true.
         if (has_prefix) then
            prefix = achar(10)//sp
         else
            prefix = ' '
         end if
         suffix = ' '
      else
         delim = ', '
         prefix = ''
         suffix = ''
      end if
   end subroutine join_shape

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function quote_len(s) result(n)
      character(len=*), intent(in) :: s
      integer :: n
      integer :: i, ub
      n = 2
      do i = 1, len(s)
         ub = iachar(s(i:i))
         select case (ub)
         case (34, 92, 8, 12, 10, 13, 9)
            n = n + 2
         case default
            if (ub < 32) then
               n = n + 6
            else
               n = n + 1
            end if
         end select
      end do
   end function quote_len

   !> Forget union tags recorded for the decode that is about to start.
   !> True when this struct's union discriminant was already selected
   !> while decoding the same object. Flattened keys arrive one at a
   !> time, so the mark has to outlive a single call.
   function union_was_seen(cx, p, disc) result(yes)
      type(json_dec_t), intent(inout) :: cx
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: disc
      logical :: yes
      integer :: i
      yes = .false.
      do i = 1, cx%n
         if (cx%seg(i) == p%seg .and. cx%off(i) == p%off .and. &
             cx%disc(i) == disc) then
            yes = .true.
            return
         end if
      end do
   end function union_was_seen

   !> Make room for one more note. Every object that is still open keeps
   !> its notes, so the record grows with nesting, not with a fixed cap.
   subroutine union_seen_room(cx, err)
      type(json_dec_t), intent(inout) :: cx
      integer, intent(out) :: err
      integer, allocatable :: seg(:), disc(:)
      integer(int64), allocatable :: off(:)
      integer :: stat, cap
      err = CAPNP_OK
      if (.not. allocated(cx%seg)) then
         allocate (cx%seg(UNION_SEEN_START), cx%off(UNION_SEEN_START), &
                   cx%disc(UNION_SEEN_START), stat=stat)
         if (stat /= 0) err = CAPNP_ERR_ALLOC
         return
      end if
      cap = size(cx%seg)
      if (cx%n < cap) return
      allocate (seg(2*cap), off(2*cap), disc(2*cap), stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      seg(1:cap) = cx%seg
      off(1:cap) = cx%off
      disc(1:cap) = cx%disc
      call move_alloc(seg, cx%seg)
      call move_alloc(off, cx%off)
      call move_alloc(disc, cx%disc)
   end subroutine union_seen_room

   subroutine union_note(cx, p, disc, err)
      type(json_dec_t), intent(inout) :: cx
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: disc
      integer, intent(out) :: err
      integer :: i
      err = CAPNP_OK
      do i = 1, cx%n
         if (cx%seg(i) == p%seg .and. cx%off(i) == p%off .and. &
             cx%disc(i) == disc) return
      end do
      call union_seen_room(cx, err)
      if (err /= CAPNP_OK) return
      cx%n = cx%n + 1
      cx%seg(cx%n) = p%seg
      cx%off(cx%n) = p%off
      cx%disc(cx%n) = disc
   end subroutine union_note

   recursive subroutine fill_struct(cx, schema, idx, p, env, parent_disc, jv, depth, clear_prev, err)
      type(json_dec_t), intent(inout) :: cx
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx, depth
      type(capnp_ptr_t), intent(in) :: p
      type(capnp_brand_env_t), intent(in) :: env
      type(disc_opts_t), intent(in) :: parent_disc
      type(jval), intent(in) :: jv
      logical, intent(in) :: clear_prev
      integer, intent(out) :: err
      integer :: mark
      err = CAPNP_OK
      if (node_id(schema%nodes(idx)) == JSON_VALUE_ID) then
         call fill_json_value(cx, schema, idx, p, env, jv, depth, err)
         return
      end if
      if (decode_plan_plain(schema, idx, parent_disc)) then
         mark = cx%n
         if (jv%k /= JK_OBJ) then
            err = CAPNP_ERR_ARG
            return
         end if
         call fill_from_plan(cx, schema, idx, p, env, jv, depth, err)
         cx%n = mark
         return
      end if
      mark = cx%n
      if (jv%k /= JK_OBJ) then
         err = CAPNP_ERR_ARG
         return
      end if
      call fill_struct_pfx(cx, schema, idx, p, env, '', parent_disc, '', jv, depth, clear_prev, err)
      ! Drop notes made for this object. Nested objects save their own
      ! mark, so a long list does not fill the 64-slot record.
      cx%n = mark
   end subroutine fill_struct

   recursive subroutine fill_struct_pfx(cx, schema, idx, p, env, pfx, parent_disc, union_decl, jv, &
                                        depth, clear_prev, err, unresolved)
      type(json_dec_t), intent(inout) :: cx
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx, depth
      type(capnp_ptr_t), intent(in) :: p
      type(capnp_brand_env_t), intent(in) :: env
      character(len=*), intent(in) :: pfx, union_decl
      type(disc_opts_t), intent(in) :: parent_disc
      type(jval), intent(in) :: jv
      logical, intent(in) :: clear_prev
      integer, intent(out) :: err
      logical, intent(out), optional :: unresolved
      type(capnp_ptr_t) :: fl, f, al, raw_t, t, q
      type(capnp_brand_env_t) :: cenv
      type(disc_opts_t) :: opts, gdisc, no_disc
      character(len=:), allocatable :: nm, raw_nm, fpfx, dkey
      integer :: i, nf, gidx, sidx, dw, pw
      logical :: is_flat, hit
      err = CAPNP_OK
      if (present(unresolved)) unresolved = .false.
      if (depth > MAX_DEPTH) then
         err = CAPNP_ERR_DEPTH
         return
      end if
      if (j_nkid(jv) == 0) return
      fl = node_struct_fields(schema%nodes(idx), err)
      if (err /= CAPNP_OK) return
      nf = int(capnp_list_len(fl))

      do i = 0, nf - 1
         f = capnp_list_get_struct(fl, i, err)
         if (err /= CAPNP_OK) return
         if (field_discriminant(f) /= NO_DISCRIMINANT) cycle
         call flatten_opts(f, is_flat, fpfx, err)
         if (err /= CAPNP_OK) return
         if (is_flat) then
            if (field_which(f) == FIELD_GROUP) then
               gidx = capnp_codec_find_id(schema, field_group_type_id(f))
               if (gidx == 0) then
                  err = CAPNP_ERR_ARG
                  return
               end if
               call field_name(f, raw_nm, err)
               if (err /= CAPNP_OK) return
               al = field_annotations(f, err)
               if (err /= CAPNP_OK) return
               call read_disc_opts(al, gdisc, err)
               if (err /= CAPNP_OK) return
               call fill_struct_pfx(cx, schema, gidx, p, env, pfx//fpfx, gdisc, raw_nm, jv, &
                                    depth, clear_prev, err)
               if (err /= CAPNP_OK) return
            else
               raw_t = field_slot_type(f, err)
               if (err /= CAPNP_OK) return
               t = capnp_brand_resolve(env, raw_t)
               if (type_which(t) /= TYPE_STRUCT) then
                  err = CAPNP_ERR_KIND
                  return
               end if
               sidx = capnp_codec_find_id(schema, type_type_id(t))
               if (sidx == 0) then
                  err = CAPNP_ERR_ARG
                  return
               end if
               call capnp_brand_enter(env, t, cenv, err)
               if (err /= CAPNP_OK) return
               call struct_matches_any(schema, sidx, cenv, pfx//fpfx, no_disc, '', jv, depth, hit, err)
               if (err /= CAPNP_OK) return
               if (.not. hit) cycle
               q = capnp_getp(p, int(field_slot_offset(f)), err)
               if (err /= CAPNP_OK) return
               if (q%kind /= CAPNP_PK_STRUCT) then
                  dw = node_struct_data_words(schema%nodes(sidx))
                  pw = node_struct_pointer_count(schema%nodes(sidx))
                  q = capnp_codec_new_struct(p, dw, pw, err)
                  if (err /= CAPNP_OK) return
                  call capnp_setp(p, int(field_slot_offset(f)), q, err)
                  if (err /= CAPNP_OK) return
               end if
               call fill_struct_pfx(cx, schema, sidx, q, cenv, pfx//fpfx, no_disc, '', jv, &
                                    depth, .false., err)
               if (err /= CAPNP_OK) return
            end if
         else
            call json_field_name(f, nm, err)
            if (err /= CAPNP_OK) return
            call fill_each_key(cx, schema, f, p, env, jv, pfx//nm, depth + 1, &
               clear_prev, err)
            if (err /= CAPNP_OK) return
         end if
      end do

      if (node_struct_discriminant_count(schema%nodes(idx)) <= 0) return
      if (parent_disc%active) then
         opts = parent_disc
      else
         al = node_annotations(schema%nodes(idx), err)
         if (err /= CAPNP_OK) return
         call read_disc_opts(al, opts, err)
         if (err /= CAPNP_OK) return
      end if
      dkey = ''
      if (opts%active) then
         if (opts%has_name) then
            dkey = pfx//opts%name
         else if (len(union_decl) > 0) then
            dkey = pfx//union_decl
         end if
      end if

      call decode_union_keys(cx, schema, idx, p, env, pfx, opts, dkey, jv, depth, clear_prev, err, &
                             unresolved)
   end subroutine fill_struct_pfx

   !> Zero the storage of one field. A known union tag does this after
   !> selecting the arm, which drops a member written earlier in the
   !> object. A void arm has no storage. Assigning a group again clears
   !> every nested arm and the non-union fields. A nested arm stays when
   !> that group is left. A non-union field stays when the new arm does
   !> not overwrite it.
   recursive subroutine clear_field(schema, f, p, env, err, all_arms)
      type(capnp_dyn_schema_t), intent(in) :: schema
      type(capnp_ptr_t), intent(in) :: f, p
      type(capnp_brand_env_t), intent(in) :: env
      integer, intent(out) :: err
      logical, intent(in), optional :: all_arms
      type(capnp_ptr_t) :: t, fl, child
      integer(int64) :: off
      integer :: tw, gidx, i, nf, fd
      logical :: every
      err = CAPNP_OK
      every = .false.
      if (present(all_arms)) every = all_arms
      if (field_which(f) == FIELD_GROUP) then
         gidx = capnp_codec_find_id(schema, field_group_type_id(f))
         if (gidx == 0) then
            err = CAPNP_ERR_ARG
            return
         end if
         fl = node_struct_fields(schema%nodes(gidx), err)
         if (err /= CAPNP_OK) return
         nf = int(capnp_list_len(fl))
         ! all_arms false clears discriminant 0 and the non-union fields.
         ! Another union arm stays. all_arms true clears every nested arm.
         ! Leaving the group keeps a nested arm. A non-union field stays
         ! when the new arm does not overwrite it.
         if (node_struct_discriminant_count(schema%nodes(gidx)) > 0) then
            if (every) then
               call capnp_set_which(p, &
                  int(node_struct_discriminant_offset(schema%nodes(gidx))), 0, err)
               if (err /= CAPNP_OK) return
            end if
            do i = 0, nf - 1
               child = capnp_list_get_struct(fl, i, err)
               if (err /= CAPNP_OK) return
               fd = field_discriminant(child)
               if (fd == NO_DISCRIMINANT) cycle
               if (.not. every .and. fd /= 0) cycle
               if (.not. every) then
                  call capnp_set_which(p, &
                     int(node_struct_discriminant_offset(schema%nodes(gidx))), 0, err)
                  if (err /= CAPNP_OK) return
               end if
               call clear_field(schema, child, p, env, err, all_arms=every)
               if (err /= CAPNP_OK) return
               if (.not. every) exit
            end do
         end if
         do i = 0, nf - 1
            child = capnp_list_get_struct(fl, i, err)
            if (err /= CAPNP_OK) return
            if (field_discriminant(child) /= NO_DISCRIMINANT) cycle
            call clear_field(schema, child, p, env, err, all_arms=every)
            if (err /= CAPNP_OK) return
         end do
         return
      end if
      if (field_which(f) /= FIELD_SLOT) return
      t = field_slot_type(f, err)
      if (err /= CAPNP_OK) return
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
      case (TYPE_TEXT, TYPE_DATA, TYPE_LIST, TYPE_STRUCT, TYPE_INTERFACE, TYPE_ANY_POINTER)
         call capnp_setp(p, int(off), capnp_ptr_t(), err)
      case default
         err = CAPNP_ERR_KIND
      end select
   end subroutine clear_field

   !> Apply union keys in document order, the way kj JsonCodec walks an
   !> object. A known tag clears the arm it selects. A second known tag
   !> is an error. An unknown tag selects nothing, and plain member keys
   !> still decode. valueName and flattened-union keys that appear before
   !> the tag are retried after it.
   recursive subroutine decode_union_keys(cx, schema, idx, p, env, pfx, opts, dkey, jv, &
                                          depth, clear_prev, err, unresolved)
      type(json_dec_t), intent(inout) :: cx
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx, depth
      type(capnp_ptr_t), intent(in) :: p
      type(capnp_brand_env_t), intent(in) :: env
      character(len=*), intent(in) :: pfx, dkey
      type(disc_opts_t), intent(in) :: opts
      type(jval), intent(in) :: jv
      logical, intent(in) :: clear_prev
      integer, intent(out) :: err
      logical, intent(out), optional :: unresolved
      type(capnp_ptr_t) :: child
      type(capnp_brand_env_t) :: cenv
      integer, allocatable :: pend(:), nxt(:)
      integer :: nk, np, nnext, i, guard, stat, child_which, disc
      logical :: deferred, progressed, tag_set, have_child
      err = CAPNP_OK
      if (present(unresolved)) unresolved = .false.
      if (j_nkid(jv) == 0) return
      nk = j_nkid(jv)
      disc = int(node_struct_discriminant_offset(schema%nodes(idx)))
      tag_set = union_was_seen(cx, p, disc)
      have_child = .false.
      child_which = -1
      allocate (pend(nk), nxt(nk), stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      np = 0
      do i = 1, nk
         call apply_key(i, deferred)
         if (err /= CAPNP_OK) return
         if (deferred) then
            np = np + 1
            pend(np) = i
         end if
      end do
      do guard = 1, nk
         if (np == 0) exit
         progressed = .false.
         nnext = 0
         do i = 1, np
            call apply_key(pend(i), deferred)
            if (err /= CAPNP_OK) return
            if (deferred) then
               nnext = nnext + 1
               nxt(nnext) = pend(i)
            else
               progressed = .true.
            end if
         end do
         if (.not. progressed) exit
         pend(1:nnext) = nxt(1:nnext)
         np = nnext
      end do
      if (present(unresolved)) unresolved = np > 0
   contains
      recursive subroutine apply_key(ki, defer)
         integer, intent(in) :: ki
         logical, intent(out) :: defer
         type(capnp_ptr_t) :: f, old_f, al, raw_t, t, q
         type(disc_opts_t) :: gdisc, no_disc
         type(jval) :: one, cur
         character(len=:), allocatable :: key, local, raw_nm, fpfx, vkey
         integer :: plen, w, dw, pw, gidx, sidx
         logical :: is_flat, owned, nested_deferred
         defer = .false.
         key = ''
         call kid_into(jv, ki, cur)
         if (allocated(cur%key)) key = cur%key
         plen = len(pfx)
         if (len(dkey) > 0 .and. exact_eq(key, dkey)) then
            if (cur%k /= JK_STR) then
               err = CAPNP_ERR_ARG
               return
            end if
            if (.not. find_union_json_field(schema, idx, cur%str, f)) return
            if (tag_set) then
               err = CAPNP_ERR_ARG
               return
            end if
            if (clear_prev) then
               if (active_union_field(schema, idx, p, old_f)) then
                  if (field_discriminant(old_f) /= field_discriminant(f)) then
                     call clear_field(schema, old_f, p, env, err, all_arms=.true.)
                     if (err /= CAPNP_OK) return
                  end if
               end if
            end if
            call capnp_set_which(p, int(node_struct_discriminant_offset(schema%nodes(idx))), &
                                  field_discriminant(f), err)
            if (err /= CAPNP_OK) return
            call clear_field(schema, f, p, env, err)
            if (err /= CAPNP_OK) return
            call union_note(cx, p, disc, err)
            if (err /= CAPNP_OK) return
            have_child = .false.
            tag_set = .true.
            return
         end if
         if (opts%has_val) then
            vkey = pfx//opts%val_name
            if (exact_eq(key, vkey)) then
               if (.not. tag_set) then
                  defer = .true.
                  return
               end if
               if (.not. active_union_field(schema, idx, p, f)) then
                  err = CAPNP_ERR_ARG
                  return
               end if
               if (union_arm_void(f, env)) return
               call fill_field(cx, schema, f, p, env, cur, depth + 1, err)
               return
            end if
         else if (plen <= len(key)) then
            if (plen == 0 .or. key(1:plen) == pfx) then
               local = key(plen + 1:)
               if (find_union_json_field(schema, idx, local, f)) then
                  call flatten_opts(f, is_flat, fpfx, err)
                  if (err /= CAPNP_OK) return
                  if (.not. is_flat) then
                     if (clear_prev) then
                        if (active_union_field(schema, idx, p, old_f)) then
                           if (field_discriminant(old_f) /= field_discriminant(f)) then
                              call clear_field(schema, old_f, p, env, err, all_arms=.true.)
                              if (err /= CAPNP_OK) return
                           else if (field_which(f) == FIELD_GROUP) then
                              ! Same group arm. Every nested arm clears.
                              ! The repeated group key sets discriminant 0 first.
                              call clear_field(schema, f, p, env, err, all_arms=.true.)
                              if (err /= CAPNP_OK) return
                           end if
                        end if
                     end if
                     call capnp_set_which(p, &
                        int(node_struct_discriminant_offset(schema%nodes(idx))), &
                        field_discriminant(f), err)
                     if (err /= CAPNP_OK) return
                     if (union_arm_void(f, env)) return
                     call fill_field(cx, schema, f, p, env, cur, depth + 1, err)
                     return
                  end if
               end if
            end if
         end if
         call flat_union_owns(schema, idx, env, pfx, key, depth, owned, err)
         if (err /= CAPNP_OK .or. .not. owned) return
         if (.not. tag_set) then
            defer = .true.
            return
         end if
         if (.not. active_union_field(schema, idx, p, f)) then
            err = CAPNP_ERR_ARG
            return
         end if
         call flatten_opts(f, is_flat, fpfx, err)
         if (err /= CAPNP_OK) return
         if (.not. is_flat) then
            err = CAPNP_ERR_ARG
            return
         end if
         one%k = JK_OBJ
         allocate (one%kids(1), stat=stat)
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            return
         end if
         call clone_jval(one%kids(1), cur, err)
         if (err /= CAPNP_OK) return
         if (field_which(f) == FIELD_GROUP) then
            gidx = capnp_codec_find_id(schema, field_group_type_id(f))
            if (gidx == 0) then
               err = CAPNP_ERR_ARG
               return
            end if
            call field_name(f, raw_nm, err)
            if (err /= CAPNP_OK) return
            al = field_annotations(f, err)
            if (err /= CAPNP_OK) return
            call read_disc_opts(al, gdisc, err)
            if (err /= CAPNP_OK) return
            call fill_struct_pfx(cx, schema, gidx, p, env, pfx//fpfx, gdisc, raw_nm, one, &
                                 depth, clear_prev, err, nested_deferred)
            if (err == CAPNP_OK .and. nested_deferred) defer = .true.
            return
         end if
         w = capnp_which(p, int(node_struct_discriminant_offset(schema%nodes(idx))))
         if (have_child .and. w /= child_which) have_child = .false.
         raw_t = field_slot_type(f, err)
         if (err /= CAPNP_OK) return
         t = capnp_brand_resolve(env, raw_t)
         if (type_which(t) /= TYPE_STRUCT) then
            err = CAPNP_ERR_KIND
            return
         end if
         sidx = capnp_codec_find_id(schema, type_type_id(t))
         if (sidx == 0) then
            err = CAPNP_ERR_ARG
            return
         end if
         call capnp_brand_enter(env, t, cenv, err)
         if (err /= CAPNP_OK) return
         if (.not. have_child) then
            dw = node_struct_data_words(schema%nodes(sidx))
            pw = node_struct_pointer_count(schema%nodes(sidx))
            q = capnp_codec_new_struct(p, dw, pw, err)
            if (err /= CAPNP_OK) return
            call capnp_setp(p, int(field_slot_offset(f)), q, err)
            if (err /= CAPNP_OK) return
            child = q
            child_which = w
            have_child = .true.
         end if
         call fill_struct_pfx(cx, schema, sidx, child, cenv, pfx//fpfx, no_disc, '', one, &
                              depth, .false., err, nested_deferred)
         if (err == CAPNP_OK .and. nested_deferred) defer = .true.
      end subroutine apply_key
   end subroutine decode_union_keys

   recursive subroutine struct_matches_any(schema, idx, env, pfx, parent_disc, union_decl, jv, &
                                           depth, hit, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx, depth
      type(capnp_brand_env_t), intent(in) :: env
      character(len=*), intent(in) :: pfx, union_decl
      type(disc_opts_t), intent(in) :: parent_disc
      type(jval), intent(in) :: jv
      logical, intent(out) :: hit
      integer, intent(out) :: err
      type(capnp_ptr_t) :: fl, f, al, raw_t, t
      type(capnp_brand_env_t) :: cenv
      type(disc_opts_t) :: opts, gdisc, no_disc
      character(len=:), allocatable :: nm, raw_nm, fpfx, dkey
      integer :: i, nf, gidx, sidx, kidx
      logical :: is_flat
      err = CAPNP_OK
      hit = .false.
      if (depth > MAX_DEPTH) then
         err = CAPNP_ERR_DEPTH
         return
      end if
      fl = node_struct_fields(schema%nodes(idx), err)
      if (err /= CAPNP_OK) return
      nf = int(capnp_list_len(fl))
      do i = 0, nf - 1
         f = capnp_list_get_struct(fl, i, err)
         if (err /= CAPNP_OK) return
         if (field_discriminant(f) /= NO_DISCRIMINANT) cycle
         call flatten_opts(f, is_flat, fpfx, err)
         if (err /= CAPNP_OK) return
         if (is_flat) then
            if (field_which(f) == FIELD_GROUP) then
               gidx = capnp_codec_find_id(schema, field_group_type_id(f))
               if (gidx == 0) cycle
               call field_name(f, raw_nm, err)
               if (err /= CAPNP_OK) return
               al = field_annotations(f, err)
               if (err /= CAPNP_OK) return
               call read_disc_opts(al, gdisc, err)
               if (err /= CAPNP_OK) return
               call struct_matches_any(schema, gidx, env, pfx//fpfx, gdisc, raw_nm, jv, &
                                       depth, hit, err)
            else
               raw_t = field_slot_type(f, err)
               if (err /= CAPNP_OK) return
               t = capnp_brand_resolve(env, raw_t)
               if (type_which(t) /= TYPE_STRUCT) cycle
               sidx = capnp_codec_find_id(schema, type_type_id(t))
               if (sidx == 0) cycle
               call capnp_brand_enter(env, t, cenv, err)
               if (err /= CAPNP_OK) return
               call struct_matches_any(schema, sidx, cenv, pfx//fpfx, no_disc, '', jv, &
                                       depth, hit, err)
            end if
            if (err /= CAPNP_OK .or. hit) return
         else
            call json_field_name(f, nm, err)
            if (err /= CAPNP_OK) return
            if (find_jkey(jv, pfx//nm, kidx)) then
               hit = .true.
               return
            end if
         end if
      end do

      if (node_struct_discriminant_count(schema%nodes(idx)) <= 0) return
      if (parent_disc%active) then
         opts = parent_disc
      else
         al = node_annotations(schema%nodes(idx), err)
         if (err /= CAPNP_OK) return
         call read_disc_opts(al, opts, err)
         if (err /= CAPNP_OK) return
      end if
      if (opts%active) then
         dkey = ''
         if (opts%has_name) then
            dkey = pfx//opts%name
         else if (len(union_decl) > 0) then
            dkey = pfx//union_decl
         end if
         if (len(dkey) > 0) then
            if (find_jkey(jv, dkey, kidx)) then
               hit = .true.
               return
            end if
         end if
         ! valueName is a key of this union even when the tag is absent
         ! from this object. Member names are not, once valueName is set.
         if (opts%has_val) then
            if (find_jkey(jv, pfx//opts%val_name, kidx)) then
               hit = .true.
               return
            end if
            return
         end if
      end if
      do i = 0, nf - 1
         f = capnp_list_get_struct(fl, i, err)
         if (err /= CAPNP_OK) return
         if (field_discriminant(f) == NO_DISCRIMINANT) cycle
         call json_field_name(f, nm, err)
         if (err /= CAPNP_OK) return
         if (find_jkey(jv, pfx//nm, kidx)) then
            hit = .true.
            return
         end if
      end do
   end subroutine struct_matches_any

   recursive subroutine fill_field(cx, schema, f, p, env, jv, depth, err)
      type(json_dec_t), intent(inout) :: cx
      type(capnp_dyn_schema_t), intent(in) :: schema
      type(capnp_ptr_t), intent(in) :: f, p
      type(capnp_brand_env_t), intent(in) :: env
      type(jval), intent(in) :: jv
      integer, intent(in) :: depth
      integer, intent(out) :: err
      type(capnp_ptr_t) :: raw_t, t, q, et, dv, al
      type(capnp_brand_env_t) :: cenv
      type(disc_opts_t) :: gdisc, no_disc
      integer :: tw, idx, dw, pw, stat, mode
      integer(int8), allocatable :: empty(:)
      integer(int64) :: off
      err = CAPNP_OK
      if (field_which(f) == FIELD_GROUP) then
         idx = capnp_codec_find_id(schema, field_group_type_id(f))
         if (idx == 0) then
            err = CAPNP_ERR_ARG
            return
         end if
         al = field_annotations(f, err)
         if (err /= CAPNP_OK) return
         call read_disc_opts(al, gdisc, err)
         if (err /= CAPNP_OK) return
         call clear_field(schema, f, p, env, err)
         if (err /= CAPNP_OK) return
         ! The object is decoded into a scratch struct of this group's
         ! size, then adopted. adopt copies the active union arm and the
         ! non-union fields. An inactive pointer written inside the object
         ! stays in the scratch struct. A pointer already in the parent
         ! stays when clear_field left it.
         dw = node_struct_data_words(schema%nodes(idx))
         pw = node_struct_pointer_count(schema%nodes(idx))
         q = capnp_codec_new_struct(p, dw, pw, err)
         if (err /= CAPNP_OK) return
         call fill_struct(cx, schema, idx, q, env, gdisc, jv, depth, .true., err)
         if (err /= CAPNP_OK) return
         call adopt_group(schema, idx, q, p, env, err)
         return
      end if
      raw_t = field_slot_type(f, err)
      if (err /= CAPNP_OK) return
      t = capnp_brand_resolve(env, raw_t)
      dv = field_slot_default(f, err)
      if (err /= CAPNP_OK) return
      tw = type_which(t)
      off = field_slot_offset(f)
      mode = data_mode(f, err)
      if (err /= CAPNP_OK) return
      select case (tw)
      case (TYPE_LIST)
         et = type_list_element(t, err)
         if (err /= CAPNP_OK) return
         call fill_list(cx, schema, et, p, int(off), env, jv, depth, err)
      case (TYPE_STRUCT)
         idx = capnp_codec_find_id(schema, type_type_id(t))
         if (idx == 0) then
            err = CAPNP_ERR_ARG
            return
         end if
         ! Json.Value accepts any JSON value. Every other struct is an object.
         if (jv%k /= JK_OBJ .and. node_id(schema%nodes(idx)) /= JSON_VALUE_ID) then
            err = CAPNP_ERR_ARG
            return
         end if
         call capnp_brand_enter(env, t, cenv, err)
         if (err /= CAPNP_OK) return
         dw = node_struct_data_words(schema%nodes(idx))
         pw = node_struct_pointer_count(schema%nodes(idx))
         q = capnp_codec_new_struct(p, dw, pw, err)
         if (err /= CAPNP_OK) return
         call capnp_setp(p, int(off), q, err)
         if (err /= CAPNP_OK) return
         call fill_struct(cx, schema, idx, q, cenv, no_disc, jv, depth, .false., err)
      case (TYPE_DATA)
         call fill_data(p, int(off), jv, mode, .false., 0_int64, err)
         ! `{}` and `[]` on $Json.hex or $Json.base64 store no bytes and still print.
         if (err /= CAPNP_OK .and. (mode == 1 .or. mode == 2) .and. &
             (jv%k == JK_ARR .or. jv%k == JK_OBJ)) then
            allocate (empty(0), stat=stat)
            if (stat /= 0) then
               err = CAPNP_ERR_ALLOC
            else
               call capnp_set_data(p, int(off), empty, err)
               if (err == CAPNP_OK) cx%value_bad = .true.
            end if
         end if
      case default
         call fill_scalar(cx, schema, t, p, off, dv, jv, .false., 0_int64, err)
      end select
   end subroutine fill_field

   !> Move a decoded group onto dst. Same rule as C++ adopt of a group:
   !> one active union arm, then each present non-union field.
   recursive subroutine adopt_group(schema, idx, src, dst, env, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      type(capnp_ptr_t), intent(in) :: src, dst
      type(capnp_brand_env_t), intent(in) :: env
      integer, intent(out) :: err
      type(capnp_ptr_t) :: fl, f
      integer :: i, nf, w, fd
      logical :: live
      err = CAPNP_OK
      if (idx < 1 .or. idx > size(schema%nodes)) then
         err = CAPNP_ERR_ARG
         return
      end if
      fl = node_struct_fields(schema%nodes(idx), err)
      if (err /= CAPNP_OK) return
      nf = int(capnp_list_len(fl))
      if (node_struct_discriminant_count(schema%nodes(idx)) > 0) then
         w = capnp_which(src, int(node_struct_discriminant_offset(schema%nodes(idx))))
         do i = 0, nf - 1
            f = capnp_list_get_struct(fl, i, err)
            if (err /= CAPNP_OK) return
            fd = field_discriminant(f)
            if (fd == NO_DISCRIMINANT .or. fd /= w) cycle
            call capnp_set_which(dst, &
               int(node_struct_discriminant_offset(schema%nodes(idx))), w, err)
            if (err /= CAPNP_OK) return
            call copy_adopted(schema, f, src, dst, env, err)
            if (err /= CAPNP_OK) return
            exit
         end do
      end if
      do i = 0, nf - 1
         f = capnp_list_get_struct(fl, i, err)
         if (err /= CAPNP_OK) return
         if (field_discriminant(f) /= NO_DISCRIMINANT) cycle
         live = capnp_codec_field_present(f, src, err)
         if (err /= CAPNP_OK) return
         if (.not. live) cycle
         call copy_adopted(schema, f, src, dst, env, err)
         if (err /= CAPNP_OK) return
      end do
   end subroutine adopt_group

   !> Copy one field from src to dst. A nested group is adopted again,
   !> so its inactive union pointer is not copied.
   recursive subroutine copy_adopted(schema, f, src, dst, env, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      type(capnp_ptr_t), intent(in) :: f, src, dst
      type(capnp_brand_env_t), intent(in) :: env
      integer, intent(out) :: err
      type(capnp_ptr_t) :: t, q, dv
      character(len=:), allocatable :: deftext
      integer(int8), allocatable :: defbytes(:)
      integer :: tw, gidx, idx, dw, pw
      integer(int64) :: off
      err = CAPNP_OK
      if (field_which(f) == FIELD_GROUP) then
         gidx = capnp_codec_find_id(schema, field_group_type_id(f))
         if (gidx == 0) then
            err = CAPNP_ERR_ARG
            return
         end if
         call clear_field(schema, f, dst, env, err)
         if (err /= CAPNP_OK) return
         call adopt_group(schema, gidx, src, dst, env, err)
         return
      end if
      if (field_which(f) /= FIELD_SLOT) return
      t = field_slot_type(f, err)
      if (err /= CAPNP_OK) return
      t = capnp_brand_resolve(env, t)
      tw = type_which(t)
      off = field_slot_offset(f)
      select case (tw)
      case (TYPE_VOID)
      case (TYPE_BOOL)
         call capnp_set_bool(dst, off, capnp_get_bool(src, off), err)
      case (TYPE_INT8)
         call capnp_set_i8(dst, off, capnp_get_i8(src, off), err)
      case (TYPE_INT16)
         call capnp_set_i16(dst, off*2_int64, capnp_get_i16(src, off*2_int64), err)
      case (TYPE_INT32)
         call capnp_set_i32(dst, off*4_int64, capnp_get_i32(src, off*4_int64), err)
      case (TYPE_INT64)
         call capnp_set_i64(dst, off*8_int64, capnp_get_i64(src, off*8_int64), err)
      case (TYPE_UINT8)
         call capnp_set_u8(dst, off, capnp_get_u8(src, off), err)
      case (TYPE_UINT16)
         call capnp_set_u16(dst, off*2_int64, capnp_get_u16(src, off*2_int64), err)
      case (TYPE_UINT32)
         call capnp_set_u32(dst, off*4_int64, capnp_get_u32(src, off*4_int64), err)
      case (TYPE_UINT64)
         call capnp_set_u64(dst, off*8_int64, capnp_get_u64(src, off*8_int64), err)
      case (TYPE_FLOAT32)
         call capnp_set_f32(dst, off*4_int64, capnp_get_f32(src, off*4_int64), err)
      case (TYPE_FLOAT64)
         call capnp_set_f64(dst, off*8_int64, capnp_get_f64(src, off*8_int64), err)
      case (TYPE_ENUM)
         call capnp_set_u16(dst, off*2_int64, capnp_get_u16(src, off*2_int64), err)
      case (TYPE_TEXT)
         q = capnp_getp(src, int(off), err)
         if (err /= CAPNP_OK) return
         if (q%kind == CAPNP_PK_NULL .and. field_slot_had_default(f)) then
            dv = field_slot_default(f, err)
            if (err /= CAPNP_OK) return
            if (dv%kind /= CAPNP_PK_NULL) then
               call value_text(dv, deftext, err)
               if (err /= CAPNP_OK) return
               call capnp_set_text(dst, int(off), deftext, err)
               return
            end if
         end if
         call capnp_setp(dst, int(off), q, err)
      case (TYPE_DATA)
         q = capnp_getp(src, int(off), err)
         if (err /= CAPNP_OK) return
         if (q%kind == CAPNP_PK_NULL .and. field_slot_had_default(f)) then
            dv = field_slot_default(f, err)
            if (err /= CAPNP_OK) return
            if (dv%kind /= CAPNP_PK_NULL) then
               call value_data(dv, defbytes, err)
               if (err /= CAPNP_OK) return
               call capnp_set_data(dst, int(off), defbytes, err)
               return
            end if
         end if
         call capnp_setp(dst, int(off), q, err)
      case (TYPE_STRUCT)
         q = capnp_getp(src, int(off), err)
         if (err /= CAPNP_OK) return
         if (q%kind == CAPNP_PK_NULL) then
            if (field_slot_had_default(f)) then
               dv = field_slot_default(f, err)
               if (err /= CAPNP_OK) return
               if (dv%kind /= CAPNP_PK_NULL) then
                  q = value_pointer(dv, err)
                  if (err /= CAPNP_OK) return
               end if
            end if
            if (q%kind == CAPNP_PK_NULL) then
               idx = capnp_codec_find_id(schema, type_type_id(t))
               if (idx /= 0) then
                  dw = node_struct_data_words(schema%nodes(idx))
                  pw = node_struct_pointer_count(schema%nodes(idx))
                  q = capnp_codec_new_struct(dst, dw, pw, err)
                  if (err /= CAPNP_OK) return
               end if
            end if
         end if
         call capnp_setp(dst, int(off), q, err)
      case (TYPE_LIST, TYPE_INTERFACE, TYPE_ANY_POINTER)
         q = capnp_getp(src, int(off), err)
         if (err /= CAPNP_OK) return
         call capnp_setp(dst, int(off), q, err)
      case default
         err = CAPNP_ERR_KIND
      end select
   end subroutine copy_adopted

   recursive subroutine fill_list(cx, schema, raw_et, parent, slot, env, jv, depth, err)
      type(json_dec_t), intent(inout) :: cx
      type(capnp_dyn_schema_t), intent(in) :: schema
      type(capnp_ptr_t), intent(in) :: raw_et, parent
      integer, intent(in) :: slot, depth
      type(capnp_brand_env_t), intent(in) :: env
      type(jval), intent(in) :: jv
      integer, intent(out) :: err
      type(capnp_ptr_t) :: lst, et, inner, el
      type(capnp_brand_env_t) :: cenv
      type(disc_opts_t) :: no_disc
      type(jval) :: one
      real(real64), allocatable :: f64s(:)
      integer(int32), allocatable :: ivals(:)
      integer :: n, i, tw, idx
      err = CAPNP_OK
      if (depth > MAX_DEPTH) then
         err = CAPNP_ERR_DEPTH
         return
      end if
      if (jv%k /= JK_ARR) then
         ! A non-array where a list is expected is an empty list, and the
         ! message is still written. An object where a number is expected
         ! stays a hard error in fill_scalar.
         cx%value_bad = .true.
         et = capnp_brand_resolve(env, raw_et)
         lst = capnp_codec_alloc_list(parent, et, 0, schema, err, env=env)
         if (err /= CAPNP_OK) return
         call capnp_setp(parent, slot, lst, err)
         return
      end if
      n = j_nkid(jv)
      et = capnp_brand_resolve(env, raw_et)
      lst = capnp_codec_alloc_list(parent, et, n, schema, err, env=env)
      if (err /= CAPNP_OK) return
      call capnp_setp(parent, slot, lst, err)
      if (err /= CAPNP_OK) return
      tw = type_which(et)
      if (n > 0 .and. tw == TYPE_INT32) then
         if (flat_i32_hold(jv, n, ivals)) then
            call capnp_list_set_items_i32(lst, ivals, err)
            return
         end if
      end if
      if (n > 0 .and. tw == TYPE_FLOAT64 .and. flat_num_f64(jv, f64s)) then
         call capnp_list_set_items_f64(lst, f64s, err)
         return
      end if
      do i = 1, n
         call kid_into(jv, i, one)
         select case (tw)
         case (TYPE_LIST)
            inner = type_list_element(et, err)
            if (err /= CAPNP_OK) return
            call fill_list(cx, schema, inner, lst, i - 1, env, one, depth + 1, err)
         case (TYPE_STRUCT)
            el = capnp_list_get_struct(lst, i - 1, err)
            if (err /= CAPNP_OK) return
            idx = capnp_codec_find_id(schema, type_type_id(et))
            if (idx == 0) then
               err = CAPNP_ERR_ARG
               return
            end if
            call capnp_brand_enter(env, et, cenv, err)
            if (err /= CAPNP_OK) return
            call fill_struct(cx, schema, idx, el, cenv, no_disc, one, depth + 1, .false., err)
         case (TYPE_DATA)
            call fill_data(lst, i - 1, one, 0, .true., int(i - 1, int64), err)
         case default
            call fill_scalar(cx, schema, et, lst, 0_int64, capnp_ptr_t(), one, .true., &
                              int(i - 1, int64), err)
         end select
         if (err /= CAPNP_OK) return
      end do
   end subroutine fill_list

   subroutine fill_scalar(cx, schema, t, p, off, dv, jv, in_list, ix, err)
      type(json_dec_t), intent(inout) :: cx
      type(capnp_dyn_schema_t), intent(in) :: schema
      type(capnp_ptr_t), intent(in) :: t, p, dv
      integer(int64), intent(in) :: off, ix
      type(jval), intent(in) :: jv
      logical, intent(in) :: in_list
      integer, intent(out) :: err
      integer(int64) :: iv
      real(real64) :: fv
      integer :: tw, ord
      logical :: bv
      err = CAPNP_OK
      tw = type_which(t)
      select case (tw)
      case (TYPE_VOID)
         ! Any JSON value is void, as in capnp's Void type.
      case (TYPE_BOOL)
         if (jv%k /= JK_BOOL) then
            err = CAPNP_ERR_ARG
            return
         end if
         bv = jv%b
         if (in_list) then
            call capnp_list_set_bool(p, ix, bv, err)
         else
            call capnp_set_bool(p, off, bv, err, default=capnp_def_bool(dv))
         end if
      case (TYPE_INT8, TYPE_INT16, TYPE_INT32, TYPE_INT64)
         call j_signed(cx, jv, iv, err)
         if (err /= CAPNP_OK) return
         call adjust_signed_json(cx, tw, jv, iv)
         call capnp_put_signed(p, off, tw, iv, in_list, ix, dv, err)
         if (err == CAPNP_ERR_ARG) then
            cx%value_bad = .true.
            err = CAPNP_OK
         end if
      case (TYPE_UINT8, TYPE_UINT16, TYPE_UINT32, TYPE_UINT64)
         call j_unsigned(cx, jv, iv, err)
         if (err /= CAPNP_OK) return
         call adjust_unsigned_json(cx, tw, jv, iv)
         call capnp_put_unsigned(p, off, tw, iv, in_list, ix, dv, err)
         if (err == CAPNP_ERR_ARG) then
            cx%value_bad = .true.
            err = CAPNP_OK
         end if
      case (TYPE_FLOAT32, TYPE_FLOAT64)
         call j_float(cx, jv, fv, err)
         if (err /= CAPNP_OK) return
         if (tw == TYPE_FLOAT32) then
            if (in_list) then
               call capnp_list_set_f32(p, ix, real(fv, real32), err)
            else
               call capnp_set_f32(p, off*4_int64, real(fv, real32), err, default=capnp_def_f32(dv))
            end if
         else
            if (in_list) then
               call capnp_list_set_f64(p, ix, fv, err)
            else
               call capnp_set_f64(p, off*8_int64, fv, err, default=capnp_def_f64(dv))
            end if
         end if
      case (TYPE_TEXT)
         if (jv%k /= JK_STR) then
            err = CAPNP_ERR_ARG
            return
         end if
         if (in_list) then
            call capnp_list_set_text(p, int(ix), jv%str, err)
         else
            call capnp_set_text(p, int(off), jv%str, err)
         end if
      case (TYPE_ENUM)
         call j_enum(schema, t, jv, ord, err)
         if (err /= CAPNP_OK) return
         if (in_list) then
            call capnp_list_set_i16(p, ix, capnp_as_i16(ord), err)
         else
            call capnp_set_u16(p, off*2_int64, int(ord, int32), err, default=capnp_def_u16(dv))
         end if
      case default
         err = CAPNP_ERR_KIND
      end select
   end subroutine fill_scalar

   subroutine fill_data(p, slot, jv, mode, in_list, ix, err)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: slot, mode
      type(jval), intent(in) :: jv
      logical, intent(in) :: in_list
      integer(int64), intent(in) :: ix
      integer, intent(out) :: err
      integer(int8), allocatable :: raw(:)
      integer :: stat
      err = CAPNP_OK
      if (mode == 1 .or. mode == 2) then
         ! A null, boolean, or number has no string arm. capnp 1.4.0
         ! then decodes an empty byte string. An array or object is an
         ! error.
         if (jv%k == JK_ARR .or. jv%k == JK_OBJ) then
            err = CAPNP_ERR_ARG
            return
         else if (jv%k /= JK_STR) then
            allocate (raw(0), stat=stat)
            if (stat /= 0) err = CAPNP_ERR_ALLOC
         else if (mode == 1) then
            call b64_decode(jv%str, raw, err)
         else
            call hex_decode(jv%str, raw, err)
         end if
      else
         call bytes_from_array(jv, raw, err)
      end if
      if (err /= CAPNP_OK) return
      if (in_list) then
         call capnp_set_data(p, int(ix), raw, err)
      else
         call capnp_set_data(p, slot, raw, err)
      end if
   end subroutine fill_data

   subroutine recover_i64(cx, iv, err)
      type(json_dec_t), intent(inout) :: cx
      integer(int64), intent(inout) :: iv
      integer, intent(inout) :: err
      if (err == CAPNP_OK) return
      iv = 0_int64
      err = CAPNP_OK
      cx%number_bad = .true.
   end subroutine recover_i64

   subroutine j_signed(cx, jv, iv, err)
      type(json_dec_t), intent(inout) :: cx
      type(jval), intent(in) :: jv
      integer(int64), intent(out) :: iv
      integer, intent(out) :: err
      err = CAPNP_OK
      iv = 0_int64
      if (jv%k == JK_STR) then
         call kj_parse_i64(jv%str, iv, err)
         call recover_i64(cx, iv, err)
      else if (jv%k == JK_NUM) then
         ! Unquoted JSON numbers are doubles. 2^53+1 rounds to 2^53.
         ! 9223372036854775807 rounds to 2^63 and does not fit Int64.
         call signed_from_f64(cx, jv%num, iv, err)
      else
         err = CAPNP_ERR_ARG
      end if
   end subroutine j_signed

   subroutine j_unsigned(cx, jv, iv, err)
      type(json_dec_t), intent(inout) :: cx
      type(jval), intent(in) :: jv
      integer(int64), intent(out) :: iv
      integer, intent(out) :: err
      err = CAPNP_OK
      iv = 0_int64
      if (jv%k == JK_STR) then
         call kj_parse_u64(jv%str, iv, err)
         call recover_i64(cx, iv, err)
      else if (jv%k == JK_NUM) then
         ! Same double rounding as Int64. Uint64 max rounds to 2^64 and fails.
         call unsigned_from_f64(cx, jv%num, iv, err)
      else
         err = CAPNP_ERR_ARG
      end if
   end subroutine j_unsigned

   !> Quoted integers keep the low bits of the field. capnp 1.4.0
   !> `checkRoundTrip` truncates, then keeps that result.
   !> An unquoted double of 2^64 passes the UInt64 range test in capnp
   !> 1.6.1. An x86-64 release build casts it to 0, the round trip
   !> fails, and 0 is kept.
   subroutine adjust_unsigned_json(cx, tw, jv, iv)
      type(json_dec_t), intent(inout) :: cx
      integer, intent(in) :: tw
      type(jval), intent(in) :: jv
      integer(int64), intent(inout) :: iv
      integer(int64) :: mask
      real(real64), parameter :: two64 = 18446744073709551616.0_real64
      if (jv%k == JK_NUM) then
         if (tw == TYPE_UINT64 .and. jv%num == two64) then
            iv = 0_int64
            cx%value_bad = .true.
         end if
         return
      end if
      if (jv%k /= JK_STR .or. tw == TYPE_UINT64) return
      select case (tw)
      case (TYPE_UINT8)
         mask = 255_int64
      case (TYPE_UINT16)
         mask = 65535_int64
      case (TYPE_UINT32)
         mask = 4294967295_int64
      case default
         return
      end select
      if (iv >= 0_int64 .and. iv <= mask) return
      iv = iand(iv, mask)
      cx%value_bad = .true.
   end subroutine adjust_unsigned_json

   !> An unquoted double of 2^63 saturates a field narrower than Int64
   !> to that field's maximum. A quoted integer keeps the low bits.
   subroutine adjust_signed_json(cx, tw, jv, iv)
      type(json_dec_t), intent(inout) :: cx
      integer, intent(in) :: tw
      type(jval), intent(in) :: jv
      integer(int64), intent(inout) :: iv
      integer(int64) :: mask, bits, span, sign
      real(real64), parameter :: two63 = 9223372036854775808.0_real64
      integer(int64), parameter :: max_i64 = 9223372036854775807_int64
      if (jv%k == JK_NUM) then
         if (tw /= TYPE_INT64 .and. jv%num == two63) iv = max_i64
         return
      end if
      if (jv%k /= JK_STR .or. tw == TYPE_INT64) return
      select case (tw)
      case (TYPE_INT8)
         mask = 255_int64
      case (TYPE_INT16)
         mask = 65535_int64
      case (TYPE_INT32)
         mask = 4294967295_int64
      case default
         return
      end select
      bits = iand(iv, mask)
      span = mask + 1_int64
      sign = shiftr(span, 1)
      if (bits >= sign) bits = bits - span
      if (bits /= iv) cx%value_bad = .true.
      iv = bits
   end subroutine adjust_signed_json

   !> capnp 1.4.0 `checkRoundTripFromFloat` for Int64. `double(Int64 max)`
   !> is 2^63, so that one value passes the range test and becomes Int64 min.
   subroutine signed_from_f64(cx, x, iv, err)
      type(json_dec_t), intent(inout) :: cx
      real(real64), intent(in) :: x
      integer(int64), intent(out) :: iv
      integer, intent(out) :: err
      real(real64), parameter :: min_f = -9223372036854775808.0_real64
      real(real64), parameter :: max_f = 9223372036854775808.0_real64
      integer(int64), parameter :: min_i64 = int(z'8000000000000000', int64)
      integer(int64), parameter :: max_i64 = 9223372036854775807_int64
      err = CAPNP_OK
      iv = 0_int64
      if (ieee_is_nan(x) .or. x < min_f) then
         iv = min_i64
         cx%value_bad = .true.
         return
      end if
      if (.not. ieee_is_finite(x) .or. x > max_f) then
         iv = max_i64
         cx%value_bad = .true.
         return
      end if
      if (x == max_f) then
         iv = min_i64
         cx%value_bad = .true.
         return
      end if
      if (x == min_f) then
         iv = min_i64
         return
      end if
      iv = int(x, int64)
      if (real(iv, real64) /= x) cx%value_bad = .true.
   end subroutine signed_from_f64

   !> capnp 1.6.1 `checkRoundTripFromFloat` for UInt64, except that a
   !> double equal to 2^64 gives 18446744073709551615 here. A field
   !> narrower than 64 bits saturates from it, and adjust_unsigned_json
   !> handles the UInt64 field.
   subroutine unsigned_from_f64(cx, x, iv, err)
      type(json_dec_t), intent(inout) :: cx
      real(real64), intent(in) :: x
      integer(int64), intent(out) :: iv
      integer, intent(out) :: err
      real(real64), parameter :: two64 = 18446744073709551616.0_real64
      integer(int64), parameter :: max_u64 = -1_int64
      err = CAPNP_OK
      iv = 0_int64
      if (ieee_is_nan(x) .or. x < 0.0_real64) then
         cx%value_bad = .true.
         return
      end if
      if (.not. ieee_is_finite(x) .or. x > two64) then
         iv = max_u64
         cx%value_bad = .true.
         return
      end if
      if (x == two64) then
         iv = max_u64
         return
      end if
      call capnp_f64_to_u64(aint(x), iv, err)
      if (err /= CAPNP_OK) then
         iv = 0_int64
         err = CAPNP_OK
         cx%value_bad = .true.
         return
      end if
      if (aint(x) /= x) cx%value_bad = .true.
   end subroutine unsigned_from_f64

   function json_list_ok(et, lst) result(ok)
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
   end function json_list_ok

   function kj_hex_prefix(tok) result(y)
      character(len=*), intent(in) :: tok
      logical :: y
      integer :: i
      y = .false.
      i = 1
      if (len(tok) >= 1) then
         if (tok(1:1) == '-') i = 2
      end if
      if (i + 1 > len(tok)) return
      y = tok(i:i) == '0' .and. (tok(i + 1:i + 1) == 'x' .or. tok(i + 1:i + 1) == 'X')
   end function kj_hex_prefix

   function kj_is_space(ch) result(y)
      character(len=1), intent(in) :: ch
      logical :: y
      integer :: c
      c = ichar(ch)
      y = c == 9 .or. c == 10 .or. c == 11 .or. c == 12 .or. c == 13 .or. c == 32
   end function kj_is_space

   function kj_digit(ch, base, dig) result(ok)
      character(len=1), intent(in) :: ch
      integer, intent(in) :: base
      integer, intent(out) :: dig
      logical :: ok
      integer :: c
      ok = .false.
      dig = 0
      c = ichar(ch)
      if (c >= ichar('0') .and. c <= ichar('9')) then
         dig = c - ichar('0')
      else if (c >= ichar('a') .and. c <= ichar('f')) then
         dig = c - ichar('a') + 10
      else if (c >= ichar('A') .and. c <= ichar('F')) then
         dig = c - ichar('A') + 10
      else
         return
      end if
      ok = dig < base
   end function kj_digit

   subroutine kj_acc(hi, lo, base, dig, err)
      integer(int64), intent(inout) :: hi, lo
      integer, intent(in) :: base, dig
      integer, intent(out) :: err
      integer(int64) :: prod, carry, b
      integer(int64), parameter :: limb = 4294967295_int64
      integer(int64), parameter :: base32 = 4294967296_int64
      err = CAPNP_OK
      b = int(base, int64)
      if (lo > (huge(lo) - int(dig, int64))/b) then
         err = CAPNP_ERR_ARG
         return
      end if
      prod = lo*b + int(dig, int64)
      carry = prod/base32
      lo = mod(prod, base32)
      if (hi > (limb - carry)/b) then
         err = CAPNP_ERR_ARG
         return
      end if
      hi = hi*b + carry
   end subroutine kj_acc

   function kj_as_i64(hi, lo) result(v)
      integer(int64), intent(in) :: hi, lo
      integer(int64) :: v
      integer(int64), parameter :: base32 = 4294967296_int64
      integer(int64), parameter :: signbit = 2147483648_int64
      if (hi >= signbit) then
         v = (hi - base32)*base32 + lo
      else
         v = hi*base32 + lo
      end if
   end function kj_as_i64

   subroutine kj_parse_mag(tok, neg, hi, lo, err)
      character(len=*), intent(in) :: tok
      logical, intent(out) :: neg
      integer(int64), intent(out) :: hi, lo
      integer, intent(out) :: err
      integer :: i, n, base, dig
      logical :: any, hex
      err = CAPNP_OK
      neg = .false.
      hi = 0_int64
      lo = 0_int64
      n = len(tok)
      i = 1
      do while (i <= n)
         if (.not. kj_is_space(tok(i:i))) exit
         i = i + 1
      end do
      if (i <= n) then
         if (tok(i:i) == '+') then
            i = i + 1
         else if (tok(i:i) == '-') then
            neg = .true.
            i = i + 1
         end if
      end if
      hex = kj_hex_prefix(tok)
      base = 10
      if (hex) base = 16
      if (hex) then
         if (i + 1 > n) then
            err = CAPNP_ERR_ARG
            return
         end if
         i = i + 2
      end if
      any = .false.
      do while (i <= n)
         if (.not. kj_digit(tok(i:i), base, dig)) exit
         any = .true.
         call kj_acc(hi, lo, base, dig, err)
         if (err /= CAPNP_OK) return
         i = i + 1
      end do
      if (.not. any .or. i <= n) err = CAPNP_ERR_ARG
   end subroutine kj_parse_mag

   subroutine kj_parse_i64(tok, v, err)
      character(len=*), intent(in) :: tok
      integer(int64), intent(out) :: v
      integer, intent(out) :: err
      logical :: neg
      integer(int64) :: hi, lo
      integer(int64), parameter :: signbit = 2147483648_int64
      err = CAPNP_OK
      v = 0_int64
      call kj_parse_mag(tok, neg, hi, lo, err)
      if (err /= CAPNP_OK) return
      if (hi > signbit .or. (hi == signbit .and. (lo /= 0_int64 .or. .not. neg))) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (hi == signbit) then
         v = int(z'8000000000000000', int64)
         return
      end if
      v = kj_as_i64(hi, lo)
      if (neg) v = -v
   end subroutine kj_parse_i64

   subroutine kj_parse_u64(tok, v, err)
      character(len=*), intent(in) :: tok
      integer(int64), intent(out) :: v
      integer, intent(out) :: err
      logical :: neg
      integer(int64) :: hi, lo
      integer(int64), parameter :: min_i64 = int(z'8000000000000000', int64)
      err = CAPNP_OK
      v = 0_int64
      if (len(tok) == 0) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (tok(1:1) == '-') then
         err = CAPNP_ERR_ARG
         return
      end if
      call kj_parse_mag(tok, neg, hi, lo, err)
      if (err /= CAPNP_OK) return
      v = kj_as_i64(hi, lo)
      if (neg .and. v /= 0_int64 .and. v /= min_i64) v = -v
   end subroutine kj_parse_u64

   subroutine j_float(cx, jv, fv, err)
      type(json_dec_t), intent(inout) :: cx
      type(jval), intent(in) :: jv
      real(real64), intent(out) :: fv
      integer, intent(out) :: err
      err = CAPNP_OK
      fv = 0.0_real64
      if (jv%k == JK_NULL) then
         fv = capnp_quiet_nan()
      else if (jv%k == JK_NUM) then
         fv = jv%num
      else if (jv%k == JK_STR) then
         call capnp_parse_f64(jv%str, fv, err)
         if (err /= CAPNP_OK) then
            fv = 0.0_real64
            err = CAPNP_OK
            cx%number_bad = .true.
         end if
      else
         err = CAPNP_ERR_ARG
      end if
   end subroutine j_float

   !> Low 16 bits of a toward-zero truncation to a signed 32-bit integer.
   !> A NaN, or a magnitude that does not fit in that integer, becomes
   !> zero. That is the conversion g++ applies for capnp 1.4.0's
   !> static_cast of an enum number.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function u16_from_f64(x) result(ord)
      real(real64), intent(in) :: x
      integer :: ord
      integer(int32) :: bits
      ord = 0
      if (ieee_is_nan(x)) return
      if (abs(x) >= 2147483648.0_real64) return
      bits = int(x, int32)
      ord = int(iand(int(bits, int64), 65535_int64))
   end function u16_from_f64

   !> Encode follows the message limit. JSON decode stays at 64.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function depth_cap(p) result(lim)
      type(capnp_ptr_t), intent(in) :: p
      integer :: lim
      lim = MAX_DEPTH
      if (associated(p%msg)) lim = p%msg%depth_limit
   end function depth_cap

   subroutine j_enum(schema, t, jv, ord, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      type(capnp_ptr_t), intent(in) :: t
      type(jval), intent(in) :: jv
      integer, intent(out) :: ord
      integer, intent(out) :: err
      type(capnp_ptr_t) :: el, e, al
      character(len=:), allocatable :: nm
      integer :: idx, i, n
      integer(int64) :: tid
      err = CAPNP_OK
      ord = 0
      if (jv%k == JK_NUM) then
         ord = u16_from_f64(jv%num)
         return
      end if
      if (jv%k /= JK_STR) then
         err = CAPNP_ERR_ARG
         return
      end if
      tid = type_type_id(t)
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
         al = enumerant_annotations(e, err)
         if (err /= CAPNP_OK) return
         call name_override(al, nm, err)
         if (err /= CAPNP_OK) return
         if (exact_eq(nm, jv%str)) then
            ord = i
            return
         end if
      end do
      err = CAPNP_ERR_ARG
   end subroutine j_enum

   recursive subroutine parse_value(sc, jv, depth, err)
      type(scan_t), intent(inout), target :: sc
      type(jval), intent(out) :: jv
      integer, intent(in) :: depth
      integer, intent(out) :: err
      integer :: slot
      err = CAPNP_OK
      slot = pool_add(sc%pool)
      call parse_into(sc, slot, jv, depth, err)
   end subroutine parse_value

   !> Parse one value into an existing pool slot. Direct children are one range.
   recursive subroutine parse_into(sc, slot, jv, depth, err)
      type(scan_t), intent(inout), target :: sc
      integer, intent(in) :: slot, depth
      type(jval), intent(inout) :: jv
      integer, intent(out) :: err
      character(len=1) :: c
      err = CAPNP_OK
      jv%slot = slot
      jv%pool => sc%pool
      call jskip(sc)
      c = jpeek(sc)
      if (c == '{') then
         call parse_object(sc, jv, slot, depth, err)
      else if (c == '[') then
         call parse_array(sc, jv, slot, depth, err)
      else if (c == '"') then
         jv%k = JK_STR
         call parse_string(sc, jv%str, err)
         if (err /= CAPNP_OK) return
         call node_set_str(sc%pool, slot, jv%str)
         sc%pool%node(slot)%k = JK_STR
      else if (c == 't' .or. c == 'f' .or. c == 'n') then
         call parse_word(sc, jv, err)
         if (err /= CAPNP_OK) return
         sc%pool%node(slot)%k = jv%k
         sc%pool%node(slot)%b = jv%b
      else
         jv%k = JK_NUM
         call parse_number(sc, jv, err)
         if (err /= CAPNP_OK) return
         sc%pool%node(slot)%k = jv%k
         sc%pool%node(slot)%num = jv%num
      end if
      if (err /= CAPNP_OK) return
      jv%slot = slot
      jv%pool => sc%pool
      jv%k = sc%pool%node(slot)%k
      jv%b = sc%pool%node(slot)%b
      jv%num = sc%pool%node(slot)%num
   end subroutine parse_into

   recursive subroutine parse_object(sc, jv, slot, depth, err)
      type(scan_t), intent(inout), target :: sc
      type(jval), intent(inout) :: jv
      integer, intent(in) :: slot, depth
      integer, intent(out) :: err
      type(jval) :: one
      character(len=:), allocatable :: key
      integer :: n, i, base
      err = CAPNP_OK
      if (depth >= MAX_DEPTH) then
         err = CAPNP_ERR_DEPTH
         return
      end if
      jv%slot = slot
      jv%pool => sc%pool
      jv%k = JK_OBJ
      sc%pool%node(slot)%k = JK_OBJ
      sc%i = sc%i + 1
      n = count_direct(sc)
      base = pool_reserve(sc%pool, n)
      sc%pool%node(slot)%child0 = base
      sc%pool%node(slot)%nchild = n
      call jskip(sc)
      if (jpeek(sc) == '}') then
         sc%i = sc%i + 1
         return
      end if
      if (n < 1) then
         err = CAPNP_ERR_ARG
         return
      end if
      do i = 1, n
         if (jpeek(sc) /= '"') then
            err = CAPNP_ERR_ARG
            return
         end if
         call parse_string(sc, key, err)
         if (err /= CAPNP_OK) return
         call jskip(sc)
         if (jpeek(sc) /= ':') then
            err = CAPNP_ERR_ARG
            return
         end if
         sc%i = sc%i + 1
         call parse_into(sc, base + i - 1, one, depth + 1, err)
         if (err /= CAPNP_OK) return
         call node_set_key(sc%pool, base + i - 1, key)
         call jskip(sc)
         if (i < n) then
            if (jpeek(sc) /= ',') then
               err = CAPNP_ERR_ARG
               return
            end if
            sc%i = sc%i + 1
            call jskip(sc)
         else if (jpeek(sc) == '}') then
            sc%i = sc%i + 1
         else
            err = CAPNP_ERR_ARG
            return
         end if
      end do
   end subroutine parse_object

   recursive subroutine parse_array(sc, jv, slot, depth, err)
      type(scan_t), intent(inout), target :: sc
      type(jval), intent(inout) :: jv
      integer, intent(in) :: slot, depth
      integer, intent(out) :: err
      type(jval) :: one
      integer :: n, i, base
      err = CAPNP_OK
      if (depth >= MAX_DEPTH) then
         err = CAPNP_ERR_DEPTH
         return
      end if
      jv%slot = slot
      jv%pool => sc%pool
      jv%k = JK_ARR
      sc%pool%node(slot)%k = JK_ARR
      sc%i = sc%i + 1
      n = count_direct(sc)
      base = pool_reserve(sc%pool, n)
      sc%pool%node(slot)%child0 = base
      sc%pool%node(slot)%nchild = n
      call jskip(sc)
      if (jpeek(sc) == ']') then
         sc%i = sc%i + 1
         return
      end if
      if (n < 1) then
         err = CAPNP_ERR_ARG
         return
      end if
      do i = 1, n
         call parse_into(sc, base + i - 1, one, depth + 1, err)
         if (err /= CAPNP_OK) return
         call jskip(sc)
         if (i < n) then
            if (jpeek(sc) /= ',') then
               err = CAPNP_ERR_ARG
               return
            end if
            sc%i = sc%i + 1
            call jskip(sc)
         else if (jpeek(sc) == ']') then
            sc%i = sc%i + 1
         else
            err = CAPNP_ERR_ARG
            return
         end if
      end do
   end subroutine parse_array

   !> Characters inside the quotes at sc%i. That is an upper bound on the
   !> decoded string, so a short value does not allocate the rest of the
   !> document. An unclosed quote uses the remaining input.
   subroutine quoted_span(sc, cap, err)
      type(scan_t), intent(in) :: sc
      integer, intent(out) :: cap
      integer, intent(out) :: err
      integer :: i
      character(len=1) :: c
      err = CAPNP_OK
      cap = 1
      if (jpeek(sc) /= '"') then
         err = CAPNP_ERR_ARG
         return
      end if
      i = sc%i + 1
      do
         if (i > sc%n) then
            cap = max(1, sc%n - sc%i)
            return
         end if
         c = sc%s(i:i)
         if (c == '"') then
            cap = max(1, i - (sc%i + 1))
            return
         else if (c == '\') then
            i = i + 2
         else
            i = i + 1
         end if
      end do
   end subroutine quoted_span

   subroutine parse_string(sc, s, err)
      type(scan_t), intent(inout) :: sc
      character(len=:), allocatable, intent(out) :: s
      integer, intent(out) :: err
      character(len=:), allocatable :: buf
      integer :: cp, n, cap, stat
      character(len=1) :: c
      err = CAPNP_OK
      s = ''
      if (jpeek(sc) /= '"') then
         err = CAPNP_ERR_ARG
         return
      end if
      call quoted_span(sc, cap, err)
      if (err /= CAPNP_OK) return
      if (cap < 1) cap = 1
      allocate (character(len=cap) :: buf, stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      sc%i = sc%i + 1
      n = 0
      do
         if (sc%i > sc%n) then
            err = CAPNP_ERR_ARG
            return
         end if
         c = sc%s(sc%i:sc%i)
         sc%i = sc%i + 1
         if (c == '"') then
            if (n == 0) then
               s = ''
            else
               s = buf(1:n)
            end if
            return
         end if
         if (c /= '\') then
            call buf_putc(buf, n, c, err)
            if (err /= CAPNP_OK) return
            cycle
         end if
         if (sc%i > sc%n) then
            err = CAPNP_ERR_ARG
            return
         end if
         c = sc%s(sc%i:sc%i)
         sc%i = sc%i + 1
         select case (c)
         case ('"'); call buf_putc(buf, n, '"', err)
         case ('\'); call buf_putc(buf, n, '\', err)
         case ('/'); call buf_putc(buf, n, '/', err)
         case ('b'); call buf_putc(buf, n, achar(8), err)
         case ('f'); call buf_putc(buf, n, achar(12), err)
         case ('n'); call buf_putc(buf, n, achar(10), err)
         case ('r'); call buf_putc(buf, n, achar(13), err)
         case ('t'); call buf_putc(buf, n, achar(9), err)
         case ('u')
            call read_u4(sc, cp, err)
            if (err /= CAPNP_OK) return
            call append_utf8(buf, n, cp, err)
         case default
            err = CAPNP_ERR_ARG
            return
         end select
         if (err /= CAPNP_OK) return
      end do
   end subroutine parse_string

   subroutine read_u4(sc, cp, err)
      type(scan_t), intent(inout) :: sc
      integer, intent(out) :: cp
      integer, intent(out) :: err
      integer :: h, k
      err = CAPNP_OK
      cp = 0
      do k = 1, 4
         if (sc%i > sc%n) then
            err = CAPNP_ERR_ARG
            return
         end if
         h = capnp_hex_digit(sc%s(sc%i:sc%i))
         if (h < 0) then
            err = CAPNP_ERR_ARG
            return
         end if
         cp = cp*16 + h
         sc%i = sc%i + 1
      end do
   end subroutine read_u4

   subroutine parse_word(sc, jv, err)
      type(scan_t), intent(inout) :: sc
      type(jval), intent(inout) :: jv
      integer, intent(out) :: err
      err = CAPNP_OK
      if (sc%i + 3 <= sc%n) then
         if (sc%s(sc%i:sc%i + 3) == 'true') then
            jv%k = JK_BOOL
            jv%b = .true.
            sc%i = sc%i + 4
            return
         else if (sc%s(sc%i:sc%i + 3) == 'null') then
            jv%k = JK_NULL
            sc%i = sc%i + 4
            return
         end if
      end if
      if (sc%i + 4 <= sc%n) then
         if (sc%s(sc%i:sc%i + 4) == 'false') then
            jv%k = JK_BOOL
            jv%b = .false.
            sc%i = sc%i + 5
            return
         end if
      end if
      err = CAPNP_ERR_ARG
   end subroutine parse_word

   subroutine parse_number(sc, jv, err)
      type(scan_t), intent(inout) :: sc
      type(jval), intent(inout) :: jv
      integer, intent(out) :: err
      integer :: a, d, nd
      integer(int64) :: mag
      logical :: neg, plain
      integer :: c
      err = CAPNP_OK
      a = sc%i
      neg = .false.
      c = scan_byte(sc)
      if (c == iachar('-')) then
         neg = .true.
         sc%i = sc%i + 1
         c = scan_byte(sc)
      end if
      if (c < iachar('0') .or. c > iachar('9')) then
         err = CAPNP_ERR_ARG
         return
      end if
      plain = .true.
      mag = 0_int64
      nd = 0
      if (c == iachar('0')) then
         sc%i = sc%i + 1
         nd = 1
      else
         do
            c = scan_byte(sc)
            if (c < iachar('0') .or. c > iachar('9')) exit
            d = c - iachar('0')
            nd = nd + 1
            ! 15 digits are exact in a double.
            ! A longer integer is parsed by capnp_parse_f64.
            if (nd > 15 .or. mag > 922337203685477580_int64) then
               plain = .false.
            else
               mag = mag*10_int64 + int(d, int64)
            end if
            sc%i = sc%i + 1
         end do
      end if
      c = scan_byte(sc)
      if (c == iachar('.')) then
         plain = .false.
         sc%i = sc%i + 1
         do
            c = scan_byte(sc)
            if (c < iachar('0') .or. c > iachar('9')) exit
            sc%i = sc%i + 1
         end do
      end if
      c = scan_byte(sc)
      if (c == iachar('e') .or. c == iachar('E')) then
         plain = .false.
         sc%i = sc%i + 1
         c = scan_byte(sc)
         if (c == iachar('+') .or. c == iachar('-')) then
            sc%i = sc%i + 1
            c = scan_byte(sc)
         end if
         ! capnp 1.4.0 consumeNumber keeps an exponent with no digits.
         ! parseAs recovers that token as 0.
         do
            c = scan_byte(sc)
            if (c < iachar('0') .or. c > iachar('9')) exit
            sc%i = sc%i + 1
         end do
      end if
      if (plain) then
         if (.not. neg) then
            jv%num = real(mag, real64)
         else if (mag == 0_int64) then
            jv%num = transfer(ibset(0_int64, 63), 0.0_real64)
         else
            jv%num = -real(mag, real64)
         end if
         return
      end if
      jv%str = sc%s(a:sc%i - 1)
      call capnp_parse_f64(jv%str, jv%num, err)
      if (err /= CAPNP_OK) then
         jv%num = 0.0_real64
         err = CAPNP_OK
         sc%nbad = sc%nbad + 1
      end if
   end subroutine parse_number

   subroutine bytes_from_array(jv, raw, err)
      type(jval), intent(in) :: jv
      integer(int8), allocatable, intent(out) :: raw(:)
      integer, intent(out) :: err
      integer :: i, n, u, stat
      type(jval) :: one
      err = CAPNP_OK
      if (jv%k /= JK_ARR) then
         err = CAPNP_ERR_ARG
         return
      end if
      n = j_nkid(jv)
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
         call kid_into(jv, i, one)
         if (one%k /= JK_NUM) then
            raw(i - 1) = 0_int8
            cycle
         end if
         if (one%num < 0.0_real64 .or. one%num > 255.0_real64) then
            err = CAPNP_ERR_ARG
            return
         end if
         u = int(one%num)
         if (abs(one%num - real(u, real64)) > 0.0_real64) then
            err = CAPNP_ERR_ARG
            return
         end if
         raw(i - 1) = capnp_as_i8(u)
      end do
   end subroutine bytes_from_array

   subroutine json_quote(s, out, err)
      character(len=*), intent(in) :: s
      character(len=:), allocatable, intent(out) :: out
      integer, intent(out) :: err
      character(len=:), allocatable :: buf
      integer :: i, j, m, cap, stat
      character(len=*), parameter :: hexd = '0123456789abcdef'
      err = CAPNP_OK
      out = ''
      if (int(len(s), int64)*6_int64 + 2_int64 > int(huge(cap), int64)) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      cap = len(s)*6 + 2
      allocate (character(len=cap) :: buf, stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      buf(1:1) = '"'
      m = 1
      i = 1
      do while (i + 7 <= len(s))
         if (.not. json_word_special(transfer(s(i:i + 7), 0_int64))) then
            buf(m + 1:m + 8) = s(i:i + 7)
            m = m + 8
         else
            do j = 0, 7
               call json_quote_byte(iachar(s(i + j:i + j)), hexd, buf, m)
            end do
         end if
         i = i + 8
      end do
      do while (i <= len(s))
         call json_quote_byte(iachar(s(i:i)), hexd, buf, m)
         i = i + 1
      end do
      m = m + 1
      buf(m:m) = '"'
      out = buf(1:m)
   end subroutine json_quote

   function json_zero_byte(v) result(yes)
      integer(int64), intent(in) :: v
      integer(int64) :: x
      logical :: yes
      x = iand(iand(v - int(z'0101010101010101', int64), not(v)), &
               int(z'8080808080808080', int64))
      yes = x /= 0_int64
   end function json_zero_byte

   function json_word_special(w) result(hit)
      integer(int64), intent(in) :: w
      logical :: hit
      hit = json_zero_byte(iand(w, int(z'E0E0E0E0E0E0E0E0', int64)))
      if (hit) return
      hit = json_zero_byte(ieor(w, int(z'2222222222222222', int64)))
      if (hit) return
      hit = json_zero_byte(ieor(w, int(z'5C5C5C5C5C5C5C5C', int64)))
   end function json_word_special

   subroutine json_quote_byte(ub, hexd, buf, m)
      integer, intent(in) :: ub
      character(len=*), intent(in) :: hexd
      character(len=*), intent(inout) :: buf
      integer, intent(inout) :: m
      character(len=2) :: hh
      select case (ub)
      case (34); buf(m + 1:m + 2) = '\"'; m = m + 2
      case (92); buf(m + 1:m + 2) = '\\'; m = m + 2
      case (8); buf(m + 1:m + 2) = '\b'; m = m + 2
      case (12); buf(m + 1:m + 2) = '\f'; m = m + 2
      case (10); buf(m + 1:m + 2) = '\n'; m = m + 2
      case (13); buf(m + 1:m + 2) = '\r'; m = m + 2
      case (9); buf(m + 1:m + 2) = '\t'; m = m + 2
      case default
         if (ub < 32) then
            hh(1:1) = hexd(ub/16 + 1:ub/16 + 1)
            hh(2:2) = hexd(mod(ub, 16) + 1:mod(ub, 16) + 1)
            buf(m + 1:m + 6) = '\u00'//hh
            m = m + 6
         else
            m = m + 1
            buf(m:m) = achar(ub)
         end if
      end select
   end subroutine json_quote_byte

   subroutine b64_encode(raw, s, err)
      integer(int8), intent(in) :: raw(:)
      character(len=:), allocatable, intent(out) :: s
      integer, intent(out) :: err
      integer :: i, n, a, b, c, v, p, m, lb, stat
      err = CAPNP_OK
      n = size(raw)
      if (n <= 0) then
         s = ''
         return
      end if
      if (int(n, int64)*2_int64 > int(huge(n), int64)) then
         err = CAPNP_ERR_ALLOC
         s = ''
         return
      end if
      m = (n/3)*4
      if (mod(n, 3) /= 0) m = m + 4
      allocate (character(len=m) :: s, stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         s = ''
         return
      end if
      lb = lbound(raw, 1)
      p = 1
      i = 0
      do while (i + 2 < n)
         a = capnp_u_of_i8(raw(lb + i))
         b = capnp_u_of_i8(raw(lb + i + 1))
         c = capnp_u_of_i8(raw(lb + i + 2))
         v = ior(ishft(a, 16), ior(ishft(b, 8), c))
         s(p:p) = B64(ishft(v, -18) + 1:ishft(v, -18) + 1)
         s(p + 1:p + 1) = B64(iand(ishft(v, -12), 63) + 1:iand(ishft(v, -12), 63) + 1)
         s(p + 2:p + 2) = B64(iand(ishft(v, -6), 63) + 1:iand(ishft(v, -6), 63) + 1)
         s(p + 3:p + 3) = B64(iand(v, 63) + 1:iand(v, 63) + 1)
         p = p + 4
         i = i + 3
      end do
      if (i < n) then
         a = capnp_u_of_i8(raw(lb + i))
         if (i + 1 == n) then
            v = ishft(a, 16)
            s(p:p) = B64(ishft(v, -18) + 1:ishft(v, -18) + 1)
            s(p + 1:p + 1) = B64(iand(ishft(v, -12), 63) + 1:iand(ishft(v, -12), 63) + 1)
            s(p + 2:p + 3) = '=='
         else
            b = capnp_u_of_i8(raw(lb + i + 1))
            v = ior(ishft(a, 16), ishft(b, 8))
            s(p:p) = B64(ishft(v, -18) + 1:ishft(v, -18) + 1)
            s(p + 1:p + 1) = B64(iand(ishft(v, -12), 63) + 1:iand(ishft(v, -12), 63) + 1)
            s(p + 2:p + 2) = B64(iand(ishft(v, -6), 63) + 1:iand(ishft(v, -6), 63) + 1)
            s(p + 3:p + 3) = '='
         end if
      end if
   end subroutine b64_encode

   !> kj::decodeBase64. Whitespace is skipped. Padding and invalid
   !> characters do not stop the decode; the bytes already formed are kept.
   subroutine b64_decode(s, raw, err)
      character(len=*), intent(in) :: s
      integer(int8), allocatable, intent(out) :: raw(:)
      integer, intent(out) :: err
      integer :: i, n, step, frag, outn, partial, stat
      integer(int64) :: cap
      integer(int8), allocatable :: buf(:)
      err = CAPNP_OK
      n = len(s)
      cap = (int(n, int64)*6_int64 + 7_int64)/8_int64
      if (cap < 1_int64) cap = 1_int64
      if (cap > int(huge(n), int64)) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      allocate (buf(0:int(cap) - 1), stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      step = 0
      outn = 0
      partial = 0
      i = 1
      do
         select case (step)
         case (0)
            do
               if (i > n) then
                  call b64_take(buf, outn, raw, err)
                  return
               end if
               frag = b64_value(s(i:i))
               i = i + 1
               if (frag >= 0) exit
            end do
            partial = ishft(iand(frag, 63), 2)
            step = 1
         case (1)
            do
               if (i > n) then
                  call b64_take(buf, outn, raw, err)
                  return
               end if
               frag = b64_value(s(i:i))
               i = i + 1
               if (frag >= 0) exit
            end do
            partial = ior(partial, ishft(iand(frag, 48), -4))
            buf(outn) = capnp_as_i8(iand(partial, 255))
            outn = outn + 1
            partial = ishft(iand(frag, 15), 4)
            step = 2
         case (2)
            do
               if (i > n) then
                  call b64_take(buf, outn, raw, err)
                  return
               end if
               frag = b64_value(s(i:i))
               i = i + 1
               if (frag >= 0) exit
            end do
            partial = ior(partial, ishft(iand(frag, 60), -2))
            buf(outn) = capnp_as_i8(iand(partial, 255))
            outn = outn + 1
            partial = ishft(iand(frag, 3), 6)
            step = 3
         case default
            do
               if (i > n) then
                  call b64_take(buf, outn, raw, err)
                  return
               end if
               frag = b64_value(s(i:i))
               i = i + 1
               if (frag >= 0) exit
            end do
            partial = ior(partial, iand(frag, 63))
            buf(outn) = capnp_as_i8(iand(partial, 255))
            outn = outn + 1
            step = 0
         end select
      end do
   end subroutine b64_decode

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function b64_value(ch) result(v)
      character(len=1), intent(in) :: ch
      integer :: v
      integer :: c, p
      c = iachar(ch)
      if (c == 9 .or. c == 10 .or. c == 12 .or. c == 13 .or. c == 32) then
         v = -1
      else if (ch == '=') then
         v = -2
      else
         p = index(B64, ch)
         if (p == 0) then
            v = -3
         else
            v = p - 1
         end if
      end if
   end function b64_value

   subroutine b64_take(buf, outn, raw, err)
      integer(int8), intent(in) :: buf(0:)
      integer, intent(in) :: outn
      integer(int8), allocatable, intent(out) :: raw(:)
      integer, intent(out) :: err
      integer :: stat
      err = CAPNP_OK
      if (outn <= 0) then
         allocate (raw(0), stat=stat)
      else
         allocate (raw(0:outn - 1), stat=stat)
      end if
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      if (outn > 0) raw(0:outn - 1) = buf(0:outn - 1)
   end subroutine b64_take

   subroutine hex_encode(raw, s, err)
      integer(int8), intent(in) :: raw(:)
      character(len=:), allocatable, intent(out) :: s
      integer, intent(out) :: err
      integer :: i, n, u, lb, stat
      character(len=*), parameter :: hexd = '0123456789abcdef'
      err = CAPNP_OK
      n = size(raw)
      if (n <= 0) then
         s = ''
         return
      end if
      if (int(n, int64)*2_int64 > int(huge(n), int64)) then
         err = CAPNP_ERR_ALLOC
         s = ''
         return
      end if
      allocate (character(len=n*2) :: s, stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         s = ''
         return
      end if
      lb = lbound(raw, 1)
      do i = 0, n - 1
         u = capnp_u_of_i8(raw(lb + i))
         s(2*i + 1:2*i + 1) = hexd(u/16 + 1:u/16 + 1)
         s(2*i + 2:2*i + 2) = hexd(mod(u, 16) + 1:mod(u, 16) + 1)
      end do
   end subroutine hex_encode

   !> kj::decodeHex. An odd trailing character is dropped. A bad nibble
   !> contributes a zero to that half of the byte.
   subroutine hex_decode(s, raw, err)
      character(len=*), intent(in) :: s
      integer(int8), allocatable, intent(out) :: raw(:)
      integer, intent(out) :: err
      integer :: i, n, hi, lo, b, stat
      err = CAPNP_OK
      n = len(s)/2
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
         hi = capnp_hex_digit(s(2*i - 1:2*i - 1))
         lo = capnp_hex_digit(s(2*i:2*i))
         b = 0
         if (hi >= 0) b = hi*16
         if (lo >= 0) b = b + lo
         raw(i - 1) = capnp_as_i8(b)
      end do
   end subroutine hex_decode

   subroutine buf_putc(buf, n, c, err)
      character(len=*), intent(inout) :: buf
      integer, intent(inout) :: n
      character(len=1), intent(in) :: c
      integer, intent(inout) :: err
      if (n >= len(buf)) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      n = n + 1
      buf(n:n) = c
   end subroutine buf_putc

   subroutine append_utf8(buf, n, cp, err)
      character(len=*), intent(inout) :: buf
      integer, intent(inout) :: n
      integer, intent(in) :: cp
      integer, intent(inout) :: err
      integer :: need
      if (cp < 0 .or. cp > 1114111) then
         err = CAPNP_ERR_ARG
         return
      else if (cp <= 127) then
         need = 1
      else if (cp <= 2047) then
         need = 2
      else if (cp <= 65535) then
         need = 3
      else
         need = 4
      end if
      if (n > len(buf) - need) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      if (cp <= 127) then
         n = n + 1
         buf(n:n) = achar(cp)
      else if (cp <= 2047) then
         buf(n + 1:n + 1) = achar(ior(192, ishft(cp, -6)))
         buf(n + 2:n + 2) = achar(ior(128, iand(cp, 63)))
         n = n + 2
      else if (cp <= 65535) then
         buf(n + 1:n + 1) = achar(ior(224, ishft(cp, -12)))
         buf(n + 2:n + 2) = achar(ior(128, iand(ishft(cp, -6), 63)))
         buf(n + 3:n + 3) = achar(ior(128, iand(cp, 63)))
         n = n + 3
      else
         buf(n + 1:n + 1) = achar(ior(240, ishft(cp, -18)))
         buf(n + 2:n + 2) = achar(ior(128, iand(ishft(cp, -12), 63)))
         buf(n + 3:n + 3) = achar(ior(128, iand(ishft(cp, -6), 63)))
         buf(n + 4:n + 4) = achar(ior(128, iand(cp, 63)))
         n = n + 4
      end if
   end subroutine append_utf8

   subroutine json_field_name(f, name, err)
      type(capnp_ptr_t), intent(in) :: f
      character(len=:), allocatable, intent(out) :: name
      integer, intent(out) :: err
      type(capnp_ptr_t) :: al
      call field_name(f, name, err)
      if (err /= CAPNP_OK) return
      al = field_annotations(f, err)
      if (err /= CAPNP_OK) return
      call name_override(al, name, err)
   end subroutine json_field_name

   subroutine name_override(al, name, err)
      type(capnp_ptr_t), intent(in) :: al
      character(len=:), allocatable, intent(inout) :: name
      integer, intent(out) :: err
      type(capnp_ptr_t) :: a, v
      character(len=:), allocatable :: alt
      integer :: i, n
      err = CAPNP_OK
      n = int(capnp_list_len(al))
      do i = 0, n - 1
         a = capnp_list_get_struct(al, i, err)
         if (err /= CAPNP_OK) return
         if (annotation_id(a) == ANN_NAME) then
            v = annotation_value(a, err)
            if (err /= CAPNP_OK) return
            call value_text(v, alt, err)
            if (err /= CAPNP_OK) return
            name = alt
            return
         end if
      end do
   end subroutine name_override

   subroutine flatten_opts(f, is_flat, pfx, err)
      type(capnp_ptr_t), intent(in) :: f
      logical, intent(out) :: is_flat
      character(len=:), allocatable, intent(out) :: pfx
      integer, intent(out) :: err
      type(capnp_ptr_t) :: al, a, v, opt, qp
      integer :: i, n
      err = CAPNP_OK
      is_flat = .false.
      pfx = ''
      al = field_annotations(f, err)
      if (err /= CAPNP_OK) return
      n = int(capnp_list_len(al))
      do i = 0, n - 1
         a = capnp_list_get_struct(al, i, err)
         if (err /= CAPNP_OK) return
         if (annotation_id(a) == ANN_FLATTEN) then
            is_flat = .true.
            v = annotation_value(a, err)
            if (err /= CAPNP_OK) return
            opt = value_pointer(v, err)
            if (err /= CAPNP_OK) return
            if (opt%kind /= CAPNP_PK_NULL) then
               qp = capnp_getp(opt, 0, err)
               if (err /= CAPNP_OK) return
               if (qp%kind /= CAPNP_PK_NULL) call capnp_get_text(opt, 0, pfx, err)
            end if
            return
         end if
      end do
   end subroutine flatten_opts

   subroutine read_disc_opts(al, opts, err)
      type(capnp_ptr_t), intent(in) :: al
      type(disc_opts_t), intent(out) :: opts
      integer, intent(out) :: err
      type(capnp_ptr_t) :: a, v, opt, q0, q1
      integer :: i, n
      err = CAPNP_OK
      opts%active = .false.
      opts%has_name = .false.
      opts%has_val = .false.
      n = int(capnp_list_len(al))
      do i = 0, n - 1
         a = capnp_list_get_struct(al, i, err)
         if (err /= CAPNP_OK) return
         if (annotation_id(a) == ANN_DISCRIMINATOR) then
            opts%active = .true.
            v = annotation_value(a, err)
            if (err /= CAPNP_OK) return
            opt = value_pointer(v, err)
            if (err /= CAPNP_OK) return
            if (opt%kind /= CAPNP_PK_NULL) then
               q0 = capnp_getp(opt, 0, err)
               if (err /= CAPNP_OK) return
               if (q0%kind /= CAPNP_PK_NULL) then
                  opts%has_name = .true.
                  call capnp_get_text(opt, 0, opts%name, err)
                  if (err /= CAPNP_OK) return
               end if
               q1 = capnp_getp(opt, 1, err)
               if (err /= CAPNP_OK) return
               if (q1%kind /= CAPNP_PK_NULL) then
                  opts%has_val = .true.
                  call capnp_get_text(opt, 1, opts%val_name, err)
                  if (err /= CAPNP_OK) return
               end if
            end if
            return
         end if
      end do
   end subroutine read_disc_opts

   function data_mode(f, err) result(mode)
      type(capnp_ptr_t), intent(in) :: f
      integer, intent(out) :: err
      integer :: mode
      type(capnp_ptr_t) :: al, a
      integer :: i, n
      err = CAPNP_OK
      mode = 0
      if (field_which(f) /= FIELD_SLOT) return
      al = field_annotations(f, err)
      if (err /= CAPNP_OK) return
      n = int(capnp_list_len(al))
      do i = 0, n - 1
         a = capnp_list_get_struct(al, i, err)
         if (err /= CAPNP_OK) return
         if (annotation_id(a) == ANN_B64) mode = 1
         if (annotation_id(a) == ANN_HEX) mode = 2
      end do
   end function data_mode

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure logical function exact_eq(a, b) result(y)
      character(len=*), intent(in) :: a, b
      y = .false.
      if (len(a) /= len(b)) return
      y = (a == b)
   end function exact_eq

   !> Read every value of key. Inside a group value, a union group keeps
   !> only the last value: the group is adopted with that arm. A struct
   !> keeps every value, so a later arm leaves the earlier text pointer.
   !> An earlier value is still decoded, and a wrong type is an error
   !> even when a later value would fit.
   recursive subroutine fill_each_key(cx, schema, f, p, env, jv, key, depth, &
      in_group, err)
      type(json_dec_t), intent(inout) :: cx
      type(capnp_dyn_schema_t), intent(in) :: schema
      type(capnp_ptr_t), intent(in) :: f, p
      type(capnp_brand_env_t), intent(in) :: env
      type(jval), intent(in) :: jv
      character(len=*), intent(in) :: key
      integer, intent(in) :: depth
      logical, intent(in) :: in_group
      integer, intent(out) :: err
      type(capnp_message_t) :: scratch
      type(capnp_ptr_t) :: obj
      type(disc_opts_t) :: no_disc
      type(jval) :: one
      integer :: i, last, gidx, dw, pw, nk
      logical :: union_group
      err = CAPNP_OK
      nk = j_nkid(jv)
      if (nk == 0) return
      union_group = .false.
      gidx = 0
      if (field_which(f) == FIELD_GROUP) then
         gidx = capnp_codec_find_id(schema, field_group_type_id(f))
         if (gidx /= 0) then
            union_group = node_struct_discriminant_count(schema%nodes(gidx)) > 0
         end if
      end if
      if (.not. (union_group .and. in_group)) then
         do i = 1, nk
            call kid_into(jv, i, one)
            if (.not. allocated(one%key)) cycle
            if (.not. exact_eq(one%key, key)) cycle
            call fill_field(cx, schema, f, p, env, one, depth, err)
            if (err /= CAPNP_OK) return
         end do
         return
      end if
      last = 0
      do i = 1, nk
         call kid_into(jv, i, one)
         if (.not. allocated(one%key)) cycle
         if (.not. exact_eq(one%key, key)) cycle
         if (last /= 0) then
            call capnp_message_init_builder(scratch, err)
            if (err /= CAPNP_OK) return
            dw = node_struct_data_words(schema%nodes(gidx))
            pw = node_struct_pointer_count(schema%nodes(gidx))
            obj = capnp_new_struct(scratch, dw, pw, err)
            if (err /= CAPNP_OK) then
               call capnp_message_free(scratch)
               return
            end if
            call capnp_set_root(scratch, obj, err)
            if (err /= CAPNP_OK) then
               call capnp_message_free(scratch)
               return
            end if
            call kid_into(jv, last, one)
            call fill_struct(cx, schema, gidx, obj, env, no_disc, one, &
               depth, .true., err)
            call capnp_message_free(scratch)
            if (err /= CAPNP_OK) return
         end if
         last = i
      end do
      if (last == 0) return
      call kid_into(jv, last, one)
      call fill_field(cx, schema, f, p, env, one, depth, err)
   end subroutine fill_each_key

   !> A struct field whose pointer is a list or a far/other word is a
   !> schema mismatch. Encoding continues from a null struct so the
   !> recovered text matches capnp 1.4.0, and the encode reports the error.
   subroutine expect_struct_ptr(cx, q)
      type(json_enc_t), intent(inout) :: cx
      type(capnp_ptr_t), intent(inout) :: q
      if (q%kind /= CAPNP_PK_NULL .and. q%kind /= CAPNP_PK_STRUCT) then
         cx%kind_bad = .true.
         q = capnp_ptr_t()
      end if
   end subroutine expect_struct_ptr

   function find_jkey(jv, key, idx) result(y)
      type(jval), intent(in) :: jv
      character(len=*), intent(in) :: key
      integer, intent(out) :: idx
      logical :: y
      integer :: i, n
      type(jval) :: one
      y = .false.
      idx = 0
      n = j_nkid(jv)
      if (n == 0) return
      do i = n, 1, -1
         call kid_into(jv, i, one)
         if (allocated(one%key)) then
            if (exact_eq(one%key, key)) then
               idx = i
               y = .true.
               return
            end if
         end if
      end do
   end function find_jkey

   function active_union_field(schema, idx, p, f) result(y)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      type(capnp_ptr_t), intent(in) :: p
      type(capnp_ptr_t), intent(out) :: f
      logical :: y
      type(capnp_ptr_t) :: fl
      integer :: w, i, n, err
      y = .false.
      w = capnp_which(p, int(node_struct_discriminant_offset(schema%nodes(idx))))
      fl = node_struct_fields(schema%nodes(idx), err)
      if (err /= CAPNP_OK) return
      n = int(capnp_list_len(fl))
      do i = 0, n - 1
         f = capnp_list_get_struct(fl, i, err)
         if (err /= CAPNP_OK) return
         if (field_discriminant(f) == w) then
            y = .true.
            return
         end if
      end do
   end function active_union_field

   function union_arm_void(f, env) result(y)
      type(capnp_ptr_t), intent(in) :: f
      type(capnp_brand_env_t), intent(in) :: env
      logical :: y
      type(capnp_ptr_t) :: raw_t, t
      integer :: err
      y = .false.
      if (field_which(f) /= FIELD_SLOT) return
      raw_t = field_slot_type(f, err)
      if (err /= CAPNP_OK) return
      t = capnp_brand_resolve(env, raw_t)
      y = type_which(t) == TYPE_VOID
   end function union_arm_void

   subroutine flat_union_owns(schema, idx, env, pfx, key, depth, owned, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx, depth
      type(capnp_brand_env_t), intent(in) :: env
      character(len=*), intent(in) :: pfx, key
      logical, intent(out) :: owned
      integer, intent(out) :: err
      type(capnp_ptr_t) :: fl, f, al, raw_t, t
      type(capnp_brand_env_t) :: cenv
      type(disc_opts_t) :: gdisc, no_disc
      type(jval) :: one
      character(len=:), allocatable :: raw_nm, fpfx
      integer :: i, n, gidx, sidx, stat
      logical :: is_flat, hit
      owned = .false.
      err = CAPNP_OK
      if (len(key) == 0) return
      one%k = JK_OBJ
      allocate (one%kids(1), stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      one%kids(1)%k = JK_NULL
      one%kids(1)%key = key
      fl = node_struct_fields(schema%nodes(idx), err)
      if (err /= CAPNP_OK) return
      n = int(capnp_list_len(fl))
      do i = 0, n - 1
         f = capnp_list_get_struct(fl, i, err)
         if (err /= CAPNP_OK) return
         if (field_discriminant(f) == NO_DISCRIMINANT) cycle
         call flatten_opts(f, is_flat, fpfx, err)
         if (err /= CAPNP_OK) return
         if (.not. is_flat) cycle
         hit = .false.
         if (field_which(f) == FIELD_GROUP) then
            gidx = capnp_codec_find_id(schema, field_group_type_id(f))
            if (gidx == 0) cycle
            call field_name(f, raw_nm, err)
            if (err /= CAPNP_OK) return
            al = field_annotations(f, err)
            if (err /= CAPNP_OK) return
            call read_disc_opts(al, gdisc, err)
            if (err /= CAPNP_OK) return
            call struct_matches_any(schema, gidx, env, pfx//fpfx, gdisc, raw_nm, one, &
                                    depth, hit, err)
         else
            raw_t = field_slot_type(f, err)
            if (err /= CAPNP_OK) return
            t = capnp_brand_resolve(env, raw_t)
            if (type_which(t) /= TYPE_STRUCT) cycle
            sidx = capnp_codec_find_id(schema, type_type_id(t))
            if (sidx == 0) cycle
            call capnp_brand_enter(env, t, cenv, err)
            if (err /= CAPNP_OK) return
            call struct_matches_any(schema, sidx, cenv, pfx//fpfx, no_disc, '', one, &
                                    depth, hit, err)
         end if
         if (err /= CAPNP_OK) return
         if (hit) then
            owned = .true.
            return
         end if
      end do
   end subroutine flat_union_owns

   function find_union_json_field(schema, idx, key, f) result(y)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      character(len=*), intent(in) :: key
      type(capnp_ptr_t), intent(out) :: f
      logical :: y
      type(capnp_ptr_t) :: fl
      character(len=:), allocatable :: nm
      integer :: i, n, err
      y = .false.
      fl = node_struct_fields(schema%nodes(idx), err)
      if (err /= CAPNP_OK) return
      n = int(capnp_list_len(fl))
      do i = 0, n - 1
         f = capnp_list_get_struct(fl, i, err)
         if (err /= CAPNP_OK) return
         if (field_discriminant(f) == NO_DISCRIMINANT) cycle
         call json_field_name(f, nm, err)
         if (err /= CAPNP_OK) return
         if (exact_eq(nm, key)) then
            y = .true.
            return
         end if
      end do
   end function find_union_json_field

   subroutine take_jval(dst, src)
      type(jval), intent(inout) :: dst, src
      dst%k = src%k
      dst%b = src%b
      dst%num = src%num
      dst%nrepeat = src%nrepeat
      dst%rend_n = src%rend_n
      dst%rend_multi = src%rend_multi
      src%nrepeat = 0
      src%rend_n = 0
      src%rend_multi = .false.
      if (allocated(src%str)) call move_alloc(src%str, dst%str)
      if (allocated(src%key)) call move_alloc(src%key, dst%key)
      if (allocated(src%kids)) call move_alloc(src%kids, dst%kids)
      dst%slot = src%slot
      dst%pool => src%pool
      src%slot = 0
      src%pool => null()
      src%k = JK_NULL
   end subroutine take_jval

   function pool_add(pool) result(slot)
      type(jpool), intent(inout), target :: pool
      integer :: slot
      call pool_ensure(pool, pool%n + 1)
      pool%n = pool%n + 1
      slot = pool%n
      pool%node(slot) = jnode()
   end function pool_add

   function pool_reserve(pool, n) result(base)
      type(jpool), intent(inout), target :: pool
      integer, intent(in) :: n
      integer :: base, i
      if (n <= 0) then
         base = 0
         return
      end if
      call pool_ensure(pool, pool%n + n)
      base = pool%n + 1
      pool%n = pool%n + n
      do i = base, pool%n
         pool%node(i) = jnode()
      end do
   end function pool_reserve

   subroutine pool_ensure(pool, need)
      type(jpool), intent(inout), target :: pool
      integer, intent(in) :: need
      integer :: cap, neu
      if (.not. associated(pool%node)) then
         allocate (pool%buf_a(max(need, 16)))
         pool%node => pool%buf_a
         pool%side = 1
         pool%n = 0
         return
      end if
      cap = size(pool%node)
      if (need <= cap) return
      neu = cap
      do while (neu < need)
         if (neu > huge(neu)/2) then
            neu = need
            exit
         end if
         neu = neu*2
      end do
      if (pool%side == 1) then
         allocate (pool%buf_b(neu))
         pool%buf_b(1:pool%n) = pool%buf_a(1:pool%n)
         pool%node => pool%buf_b
         pool%side = 2
         deallocate (pool%buf_a)
      else
         allocate (pool%buf_a(neu))
         pool%buf_a(1:pool%n) = pool%buf_b(1:pool%n)
         pool%node => pool%buf_a
         pool%side = 1
         deallocate (pool%buf_b)
      end if
   end subroutine pool_ensure

   subroutine node_set_str(pool, slot, s)
      type(jpool), intent(inout) :: pool
      integer, intent(in) :: slot
      character(len=*), intent(in) :: s
      call arena_add(pool, s, pool%node(slot)%str_a, pool%node(slot)%str_n)
   end subroutine node_set_str

   subroutine node_set_key(pool, slot, s)
      type(jpool), intent(inout) :: pool
      integer, intent(in) :: slot
      character(len=*), intent(in) :: s
      call arena_add(pool, s, pool%node(slot)%key_a, pool%node(slot)%key_n)
   end subroutine node_set_key

   subroutine arena_add(pool, s, a, n)
      type(jpool), intent(inout) :: pool
      character(len=*), intent(in) :: s
      integer, intent(out) :: a, n
      integer :: need
      n = len(s)
      if (n <= 0) then
         a = -1
         return
      end if
      need = pool%an + n
      call arena_ensure(pool, need)
      pool%arena(pool%an + 1:need) = s
      a = pool%an + 1
      pool%an = need
   end subroutine arena_add

   subroutine arena_ensure(pool, need)
      type(jpool), intent(inout) :: pool
      integer, intent(in) :: need
      integer :: neu
      character(len=:), allocatable :: tmp
      if (allocated(pool%arena)) then
         if (len(pool%arena) >= need) return
      end if
      neu = 64
      if (allocated(pool%arena)) neu = len(pool%arena)
      do while (neu < need)
         if (neu > huge(neu)/2) then
            neu = need
            exit
         end if
         neu = neu*2
      end do
      allocate (character(len=neu) :: tmp)
      if (pool%an > 0) tmp(1:pool%an) = pool%arena(1:pool%an)
      if (allocated(pool%arena)) deallocate (pool%arena)
      allocate (character(len=neu) :: pool%arena)
      pool%arena(1:neu) = tmp
   end subroutine arena_ensure

   !> Commas at depth 0, plus one, or zero when the closer is next.
   function count_direct(sc) result(n)
      type(scan_t), intent(in) :: sc
      integer :: n
      integer :: i, depth, c
      logical :: instr, esc
      n = 0
      i = sc%i
      do while (i <= sc%n)
         c = iachar(sc%s(i:i))
         if (c == 32 .or. c == 9 .or. c == 10 .or. c == 13) then
            i = i + 1
         else
            exit
         end if
      end do
      if (i > sc%n) return
      if (sc%s(i:i) == '}' .or. sc%s(i:i) == ']') return
      n = 1
      depth = 0
      instr = .false.
      esc = .false.
      do while (i <= sc%n)
         if (instr) then
            if (esc) then
               esc = .false.
            else if (sc%s(i:i) == '\') then
               esc = .true.
            else if (sc%s(i:i) == '"') then
               instr = .false.
            end if
         else if (sc%s(i:i) == '"') then
            instr = .true.
         else if (sc%s(i:i) == '{' .or. sc%s(i:i) == '[') then
            depth = depth + 1
         else if (sc%s(i:i) == '}' .or. sc%s(i:i) == ']') then
            if (depth == 0) return
            depth = depth - 1
         else if (sc%s(i:i) == ',' .and. depth == 0) then
            n = n + 1
         end if
         i = i + 1
      end do
   end function count_direct

   logical function flat_i32_hold(jv, n, vals) result(ok)
      type(jval), intent(in) :: jv
      integer, intent(in) :: n
      integer(int32), allocatable, intent(out) :: vals(:)
      integer :: i, slot, stat
      integer(int64) :: iv
      real(real64) :: x
      type(jnode) :: nd
      real(real64), parameter :: lo = -2147483648.0_real64
      real(real64), parameter :: hi = 2147483647.0_real64
      ok = .false.
      if (n <= 0 .or. jv%slot <= 0) return
      allocate (vals(0:n - 1), stat=stat)
      if (stat /= 0) return
      do i = 1, n
         slot = jv%pool%node(jv%slot)%child0 + i - 1
         nd = jv%pool%node(slot)
         if (nd%k /= JK_NUM) return
         x = nd%num
         if (x < lo .or. x > hi) return
         iv = int(x, int64)
         if (real(iv, real64) /= x) return
         vals(i - 1) = int(iv, int32)
      end do
      ok = .true.
   end function flat_i32_hold

   function flat_num_f64(jv, vals) result(ok)
      type(jval), intent(in) :: jv
      real(real64), allocatable, intent(out) :: vals(:)
      logical :: ok
      integer :: n, i, slot
      type(jnode) :: nd
      ok = .false.
      n = j_nkid(jv)
      if (n <= 0 .or. jv%slot <= 0) return
      allocate (vals(0:n - 1))
      do i = 1, n
         slot = jv%pool%node(jv%slot)%child0 + i - 1
         nd = jv%pool%node(slot)
         if (nd%k /= JK_NUM) return
         vals(i - 1) = nd%num
      end do
      ok = .true.
   end function flat_num_f64

   function j_nkid(jv) result(n)
      type(jval), intent(in) :: jv
      integer :: n
      if (jv%slot > 0) then
         n = jv%pool%node(jv%slot)%nchild
      else if (allocated(jv%kids)) then
         n = size(jv%kids)
      else
         n = 0
      end if
   end function j_nkid

   subroutine view_value(pool, slot, jv)
      type(jpool), intent(in), target :: pool
      integer, intent(in) :: slot
      type(jval), intent(out) :: jv
      integer :: a, n
      jv%slot = slot
      jv%pool => pool
      jv%k = pool%node(slot)%k
      jv%b = pool%node(slot)%b
      jv%num = pool%node(slot)%num
      a = pool%node(slot)%str_a
      n = pool%node(slot)%str_n
      if (a < 0) then
         jv%str = ''
      else if (n > 0) then
         jv%str = pool%arena(a:a + n - 1)
      end if
   end subroutine view_value

   subroutine view_at(pool, slot, jv)
      type(jpool), intent(in), target :: pool
      integer, intent(in) :: slot
      type(jval), intent(out) :: jv
      integer :: a, n
      jv%slot = slot
      jv%pool => pool
      jv%k = pool%node(slot)%k
      jv%b = pool%node(slot)%b
      jv%num = pool%node(slot)%num
      a = pool%node(slot)%str_a
      n = pool%node(slot)%str_n
      if (a < 0) then
         jv%str = ''
      else if (n > 0) then
         jv%str = pool%arena(a:a + n - 1)
      end if
      a = pool%node(slot)%key_a
      n = pool%node(slot)%key_n
      if (a < 0) then
         jv%key = ''
      else if (n > 0) then
         jv%key = pool%arena(a:a + n - 1)
      end if
   end subroutine view_at

   subroutine kid_into(jv, i, one)
      type(jval), intent(in) :: jv
      integer, intent(in) :: i
      type(jval), intent(out) :: one
      integer :: slot
      if (jv%slot > 0) then
         slot = jv%pool%node(jv%slot)%child0 + i - 1
         call view_at(jv%pool, slot, one)
      else
         one = jv%kids(i)
      end if
   end subroutine kid_into

   subroutine append_kid(kids, n, src, err)
      type(jval), allocatable, intent(inout) :: kids(:)
      integer, intent(inout) :: n
      type(jval), intent(inout) :: src
      integer, intent(out) :: err
      type(jval), allocatable :: tmp(:)
      integer :: i, cap, stat
      err = CAPNP_OK
      if (.not. allocated(kids)) then
         allocate (kids(4), stat=stat)
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            return
         end if
      end if
      if (n >= size(kids)) then
         cap = size(kids)*2
         allocate (tmp(cap), stat=stat)
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            return
         end if
         do i = 1, n
            call take_jval(tmp(i), kids(i))
         end do
         call move_alloc(tmp, kids)
      end if
      n = n + 1
      call take_jval(kids(n), src)
   end subroutine append_kid
   subroutine trim_kids(kids, n, err)
      type(jval), allocatable, intent(inout) :: kids(:)
      integer, intent(in) :: n
      integer, intent(out) :: err
      type(jval), allocatable :: tmp(:)
      integer :: i, stat
      err = CAPNP_OK
      if (n <= 0) then
         if (allocated(kids)) deallocate (kids)
         return
      end if
      if (allocated(kids)) then
         if (size(kids) == n) return
      end if
      allocate (tmp(n), stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      do i = 1, n
         call take_jval(tmp(i), kids(i))
      end do
      call move_alloc(tmp, kids)
   end subroutine trim_kids

   subroutine jskip(sc)
      type(scan_t), intent(inout) :: sc
      integer :: c
      do
         c = scan_byte(sc)
         if (c == iachar(' ') .or. c == 9 .or. c == 10 .or. c == 13) then
            sc%i = sc%i + 1
         else
            return
         end if
      end do
   end subroutine jskip

   function jpeek(sc) result(c)
      type(scan_t), intent(in) :: sc
      character(len=1) :: c
      integer :: b
      b = scan_byte(sc)
      if (b <= 0) then
         c = achar(0)
      else
         c = achar(b)
      end if
   end function jpeek

   !> Byte at sc%i, or 0 at the end. raw aliases the text when scan_load ran.
   function scan_byte(sc) result(b)
      type(scan_t), intent(in) :: sc
      integer :: b
      integer :: u
      if (sc%i < 1 .or. sc%i > sc%n) then
         b = 0
         return
      end if
      if (associated(sc%raw)) then
         u = int(sc%raw(sc%i))
         if (u < 0) u = u + 256
         b = u
      else
         b = iachar(sc%s(sc%i:sc%i))
      end if
   end function scan_byte

   !> Alias text so later scans index bytes. The alias lasts for this call.
   subroutine scan_load(sc, text)
      type(scan_t), intent(inout) :: sc
      character(len=*), intent(in), target :: text
      if (len(text) < 1) then
         sc%raw => null()
         return
      end if
      call c_f_pointer(c_loc(text), sc%raw, [len(text)])
   end subroutine scan_load

   function ieee_nan(x) result(y)
      real(real64), intent(in) :: x
      logical :: y
      y = ieee_is_nan(x)
   end function ieee_nan

   function ieee_finite(x) result(y)
      real(real64), intent(in) :: x
      logical :: y
      y = ieee_is_finite(x)
   end function ieee_finite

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

   subroutine buf_take(buf, out)
      type(buf_t), intent(in) :: buf
      character(len=:), allocatable, intent(out) :: out
      if (.not. allocated(buf%s) .or. buf%n <= 0) then
         out = ''
      else
         out = buf%s(1:buf%n)
      end if
   end subroutine buf_take

   function json_plan_ok(schema, idx, env) result(y)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      type(capnp_brand_env_t), intent(in) :: env
      logical :: y
      integer :: err
      y = .false.
      if (allocated(env%scopes)) then
         if (size(env%scopes) > 0) return
      end if
      call capnp_plan_prepare(schema, idx, err)
      if (err /= CAPNP_OK) return
      if (.not. associated(schema%field_plan)) return
      if (schema%field_plan%nodes(idx)%state /= CAPNP_PLAN_FILLED) return
      y = schema%field_plan%nodes(idx)%json_walk
   end function json_plan_ok

   subroutine json_from_plan(schema, idx, p, text, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      type(capnp_ptr_t), intent(in) :: p
      character(len=:), allocatable, intent(out) :: text
      integer, intent(out) :: err
      logical :: kind_bad, hold
      type(buf_t), target :: local
      type(buf_t), pointer :: buf
      err = CAPNP_OK
      kind_bad = .false.
      text = ''
      call capnp_json_scratch_lock()
      if (.not. json_scratch_live) then
         json_scratch_live = .true.
         hold = .true.
         buf => json_scratch
      else
         hold = .false.
         buf => local
      end if
      call capnp_json_scratch_unlock()
      buf%n = 0
      if (schema%field_plan%nodes(idx)%json_plain) then
         call json_plain_object(schema, idx, p, kind_bad, buf, err)
      else
         call json_object(schema, idx, p, 0, kind_bad, buf, err)
      end if
      if (err == CAPNP_OK) call buf_take(buf, text)
      if (kind_bad) err = CAPNP_ERR_KIND
      if (hold) then
         call capnp_json_scratch_lock()
         json_scratch_live = .false.
         call capnp_json_scratch_unlock()
      end if
   end subroutine json_from_plan

   subroutine json_plain_object(schema, idx, p, kind_bad, buf, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      type(capnp_ptr_t), intent(in) :: p
      logical, intent(inout) :: kind_bad
      type(buf_t), intent(inout) :: buf
      integer, intent(out) :: err
      integer :: i, nshow, at, nn
      err = CAPNP_OK
      call buf_add(buf, '{', err)
      if (err /= CAPNP_OK) return
      nshow = 0
      do i = 1, schema%field_plan%nodes(idx)%nf
         associate (pf => schema%field_plan%nodes(idx)%fields(i))
         if (.not. json_show(pf, p, err)) then
            if (err /= CAPNP_OK) return
            cycle
         end if
         if (nshow > 0) then
            call buf_add(buf, ',', err)
            if (err /= CAPNP_OK) return
         end if
         at = pf%name_at
         nn = pf%name_n
         call buf_add(buf, '"', err)
         if (err /= CAPNP_OK) return
         if (nn > 0) then
            call buf_add(buf, schema%field_plan%nodes(idx)%names(at:at + nn - 1), err)
            if (err /= CAPNP_OK) return
         end if
         call buf_add(buf, '":', err)
         if (err /= CAPNP_OK) return
         call json_emit(schema, pf, p, 0, kind_bad, buf, err)
         if (err /= CAPNP_OK) return
         nshow = nshow + 1
         end associate
      end do
      call buf_add(buf, '}', err)
   end subroutine json_plain_object

   recursive subroutine json_object(schema, idx, p, depth, kind_bad, buf, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx, depth
      type(capnp_ptr_t), intent(in) :: p
      logical, intent(inout) :: kind_bad
      type(buf_t), intent(inout) :: buf
      integer, intent(out) :: err
      integer :: i, nshow, at, nn
      err = CAPNP_OK
      if (depth > depth_cap(p)) then
         err = CAPNP_ERR_DEPTH
         return
      end if
      call capnp_plan_prepare(schema, idx, err)
      if (err /= CAPNP_OK) return
      call buf_add(buf, '{', err)
      if (err /= CAPNP_OK) return
      nshow = 0
      do i = 1, schema%field_plan%nodes(idx)%nf
         associate (pf => schema%field_plan%nodes(idx)%fields(i))
         if (.not. json_show(pf, p, err)) then
            if (err /= CAPNP_OK) return
            cycle
         end if
         if (nshow > 0) then
            call buf_add(buf, ',', err)
            if (err /= CAPNP_OK) return
         end if
         at = pf%name_at
         nn = pf%name_n
         call buf_add(buf, '"', err)
         if (err /= CAPNP_OK) return
         if (nn > 0) then
            call buf_add(buf, schema%field_plan%nodes(idx)%names(at:at + nn - 1), err)
            if (err /= CAPNP_OK) return
         end if
         call buf_add(buf, '":', err)
         if (err /= CAPNP_OK) return
         call json_emit(schema, pf, p, depth, kind_bad, buf, err)
         if (err /= CAPNP_OK) return
         nshow = nshow + 1
         end associate
      end do
      call buf_add(buf, '}', err)
   end subroutine json_object

   subroutine json_blank(q)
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
   end subroutine json_blank

   logical function json_prefix_word(p, i, slot) result(yes)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: i
      type(capnp_ptr_t), intent(out) :: slot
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
         if (.not. json_inside(p%msg%bump_len, at, w)) return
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
   end function json_prefix_word

   logical function json_inside(len, at, w) result(yes)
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
   end function json_inside

   subroutine json_quote_arena(bytes, off, nelem, buf, err)
      integer(int8), intent(in), target :: bytes(0:)
      integer(int64), intent(in) :: off, nelem
      type(buf_t), intent(inout) :: buf
      integer, intent(out) :: err
      integer(int8), pointer :: view(:)
      integer(int64) :: n, i, last
      integer :: c, stat
      character(len=:), allocatable :: raw, quoted
      logical :: special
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
      special = .false.
      do i = 0_int64, n - 1_int64
         c = iand(int(bytes(off + i)), 255)
         if (c < 32 .or. c == 34 .or. c == 92) then
            special = .true.
            exit
         end if
      end do
      if (special) then
         allocate (character(len=int(n)) :: raw, stat=stat)
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            return
         end if
         do i = 1_int64, n
            raw(int(i):int(i)) = achar(iand(int(bytes(off + i - 1_int64)), 255))
         end do
         call json_quote(raw, quoted, err)
         if (err /= CAPNP_OK) return
         call buf_add(buf, quoted, err)
         return
      end if
      call buf_add(buf, '"', err)
      if (err /= CAPNP_OK) return
      if (n > 0_int64) then
         view(0_int64:n - 1_int64) => bytes(off:off + n - 1_int64)
         call json_add_view(view, buf, err)
         if (err /= CAPNP_OK) return
      end if
      call buf_add(buf, '"', err)
   end subroutine json_quote_arena

   subroutine json_quote_view(view, buf, err)
      integer(int8), pointer, intent(in) :: view(:)
      type(buf_t), intent(inout) :: buf
      integer, intent(out) :: err
      integer :: n, lb, i, c, stat
      character(len=:), allocatable :: raw, quoted
      logical :: special
      err = CAPNP_OK
      if (.not. associated(view)) then
         call buf_add(buf, '""', err)
         return
      end if
      n = size(view)
      if (n <= 0) then
         call buf_add(buf, '""', err)
         return
      end if
      lb = lbound(view, 1)
      special = .false.
      do i = 0, n - 1
         c = iand(int(view(lb + i)), 255)
         if (c < 32 .or. c == 34 .or. c == 92) then
            special = .true.
            exit
         end if
      end do
      if (.not. special) then
         call buf_add(buf, '"', err)
         if (err /= CAPNP_OK) return
         call json_add_view(view, buf, err)
         if (err /= CAPNP_OK) return
         call buf_add(buf, '"', err)
         return
      end if
      allocate (character(len=n) :: raw, stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      do i = 1, n
         raw(i:i) = achar(iand(int(view(lb + i - 1)), 255))
      end do
      call json_quote(raw, quoted, err)
      if (err /= CAPNP_OK) return
      call buf_add(buf, quoted, err)
   end subroutine json_quote_view

   subroutine json_i32_arena(bytes, off, nelem, buf, err)
      integer(int8), intent(in) :: bytes(0:)
      integer(int64), intent(in) :: off, nelem
      type(buf_t), intent(inout) :: buf
      integer, intent(out) :: err
      integer :: n, i, pos, need
      integer(int32) :: one
      err = CAPNP_OK
      if (nelem <= 0_int64) then
         call buf_add(buf, '[]', err)
         return
      end if
      if (nelem > int(huge(n), int64)) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      n = int(nelem)
      if (off < 0_int64 .or. off + nelem*4_int64 > size(bytes, kind=int64)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (n > (huge(need) - 2)/12) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      need = 2 + n*12
      if (buf%n > huge(need) - need) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      call buf_fit(buf, buf%n + need, err)
      if (err /= CAPNP_OK) return
      pos = buf%n + 1
      buf%s(pos:pos) = '['
      pos = pos + 1
      do i = 0, n - 1
         if (i > 0) then
            buf%s(pos:pos) = ','
            pos = pos + 1
         end if
         one = cp_get_i32(bytes, off + int(i, int64)*4_int64)
         call capnp_append_i32(buf%s, pos, one)
      end do
      buf%s(pos:pos) = ']'
      buf%n = pos
   end subroutine json_i32_arena

   function json_show(pf, p, err) result(y)
      type(capnp_plan_field_t), intent(in) :: pf
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(out) :: err
      logical :: y
      type(capnp_ptr_t) :: q
      err = CAPNP_OK
      y = .true.
      if (.not. pf%ptr) return
      y = .false.
      if (p%kind == CAPNP_PK_NULL) return
      if (json_prefix_word(p, int(pf%off), q)) then
         y = q%kind /= CAPNP_PK_NULL
         return
      end if
      call capnp_read_ptr(p, int(pf%off), q, err)
      if (err /= CAPNP_OK) return
      y = q%kind /= CAPNP_PK_NULL
   end function json_show

   recursive subroutine json_emit(schema, pf, p, depth, kind_bad, buf, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      type(capnp_plan_field_t), intent(in) :: pf
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: depth
      logical, intent(inout) :: kind_bad
      type(buf_t), intent(inout) :: buf
      integer, intent(out) :: err
      character(len=24) :: tmp
      character(len=:), allocatable :: text
      integer(int8), pointer :: view(:)
      real(real64) :: fv
      integer(int64) :: bits
      integer :: nch
      type(capnp_ptr_t) :: q
      err = CAPNP_OK
      if (pf%tw == TYPE_BOOL) then
         if (capnp_get_bool(p, pf%off, default=pf%def_bool)) then
            call buf_add(buf, 'true', err)
         else
            call buf_add(buf, 'false', err)
         end if
         return
      end if
      if (pf%tw == TYPE_FLOAT32 .or. pf%tw == TYPE_FLOAT64) then
         if (pf%tw == TYPE_FLOAT32) then
            fv = real(capnp_get_f32(p, pf%off*4_int64, default=pf%def_f32), real64)
         else
            fv = capnp_get_f64(p, pf%off*8_int64, default=pf%def_f64)
         end if
         if (ieee_is_nan(fv)) then
            call buf_add(buf, '"NaN"', err)
         else if (.not. ieee_is_finite(fv)) then
            bits = transfer(fv, 0_int64)
            if (iand(bits, int(z'8000000000000000', int64)) /= 0_int64) then
               call buf_add(buf, '"-Infinity"', err)
            else
               call buf_add(buf, '"Infinity"', err)
            end if
         else
            call capnp_fmt_f64(fv, text)
            call buf_add(buf, text, err)
         end if
         return
      end if
      if (pf%json_str .and. pf%tw /= TYPE_TEXT) then
         if (pf%tw == TYPE_INT64) then
            call capnp_put_i64(capnp_get_i64(p, pf%off*8_int64, default=pf%def_i64), &
                               tmp, nch)
         else
            call capnp_put_u64(capnp_get_i64(p, pf%off*8_int64, default=pf%def_i64), &
                               tmp, nch)
         end if
         call buf_add(buf, '"', err)
         if (err /= CAPNP_OK) return
         call buf_add(buf, tmp(1:nch), err)
         if (err /= CAPNP_OK) return
         call buf_add(buf, '"', err)
         return
      end if
      if (pf%json_num) then
         if (pf%tw == TYPE_INT8) then
            call capnp_put_i64(int(capnp_get_i8(p, pf%off, default=pf%def_i8), int64), &
                               tmp, nch)
         else if (pf%tw == TYPE_INT16) then
            call capnp_put_i64(int(capnp_get_i16(p, pf%off*2_int64, default=pf%def_i16), &
                                   int64), tmp, nch)
         else if (pf%tw == TYPE_INT32) then
            call capnp_put_i64(int(capnp_get_i32(p, pf%off*4_int64, default=pf%def_i32), &
                                   int64), tmp, nch)
         else if (pf%tw == TYPE_UINT8) then
            call capnp_put_u64(int(capnp_get_u8(p, pf%off, default=pf%def_u8), int64), &
                               tmp, nch)
         else if (pf%tw == TYPE_UINT16) then
            call capnp_put_u64(int(capnp_get_u16(p, pf%off*2_int64, default=pf%def_u16), &
                                   int64), tmp, nch)
         else
            call capnp_put_u64(capnp_get_u32(p, pf%off*4_int64, default=pf%def_u32), tmp, nch)
         end if
         call buf_add(buf, tmp(1:nch), err)
         return
      end if
      if (pf%tw == TYPE_TEXT) then
         view => null()
         if (json_prefix_word(p, int(pf%off), q)) then
            if (q%kind == CAPNP_PK_NULL) then
               call buf_add(buf, '""', err)
               return
            end if
            if (q%kind == CAPNP_PK_LIST .and. q%esize == CAPNP_SZ_BYTE .and. q%seg == 1) then
               if (associated(q%msg)) then
                  if (allocated(q%msg%arena_a)) then
                     call json_quote_arena(q%msg%arena_a, q%off, q%nelem, buf, err)
                     if (err == CAPNP_ERR_KIND) then
                        kind_bad = .true.
                        err = CAPNP_OK
                        call buf_add(buf, '""', err)
                     end if
                     return
                  end if
               end if
            end if
         end if
         call capnp_get_text_view(p, int(pf%off), view, err)
         if (err == CAPNP_ERR_KIND) then
            kind_bad = .true.
            err = CAPNP_OK
            call buf_add(buf, '""', err)
            return
         end if
         if (err /= CAPNP_OK) return
         call json_quote_view(view, buf, err)
         return
      end if
      if (pf%tw == TYPE_VOID) then
         call buf_add(buf, 'null', err)
         return
      end if
      if (pf%tw == TYPE_LIST .and. pf%etw == TYPE_INT32) then
         call json_emit_i32(p, pf%off, kind_bad, buf, err)
         return
      end if
      if (pf%tw == TYPE_LIST) then
         if (json_list_direct(pf%etw)) then
            if (.not. json_prefix_word(p, int(pf%off), q)) &
               call capnp_read_ptr(p, int(pf%off), q, err)
            if (err /= CAPNP_OK) return
            call json_list(schema, pf, q, depth + 1, kind_bad, buf, err)
         else
            call json_jval_field(schema, pf, p, kind_bad, buf, err)
         end if
         return
      end if
      if (pf%tw == TYPE_STRUCT) then
         if (pf%branded) then
            call json_branded_field(schema, pf, p, depth, kind_bad, buf, err)
            return
         end if
         if (.not. json_prefix_word(p, int(pf%off), q)) &
            call capnp_read_ptr(p, int(pf%off), q, err)
         if (err /= CAPNP_OK) return
         if (q%kind /= CAPNP_PK_NULL .and. q%kind /= CAPNP_PK_STRUCT) then
            kind_bad = .true.
            call json_blank(q)
         end if
         call json_nested(schema, pf%node_idx, q, depth + 1, kind_bad, buf, err)
         return
      end if
      call json_jval_field(schema, pf, p, kind_bad, buf, err)
   end subroutine json_emit

   !> Compact JSON of a branded struct field. The plan path has no brand
   !> environment, so the field type's own brand is entered here.
   subroutine json_branded_field(schema, pf, p, depth, kind_bad, buf, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      type(capnp_plan_field_t), intent(in) :: pf
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: depth
      logical, intent(inout) :: kind_bad
      type(buf_t), intent(inout) :: buf
      integer, intent(out) :: err
      type(json_enc_t) :: cx
      type(jval) :: jv
      type(capnp_brand_env_t) :: env
      err = CAPNP_OK
      cx%compact = .true.
      call build_field_value(cx, schema, pf%field, p, env, depth, 0, jv, err)
      if (err /= CAPNP_OK) return
      call write_jval(jv, buf, 0, .false., .false., err)
      if (cx%kind_bad) kind_bad = .true.
   end subroutine json_branded_field

   subroutine json_add_view(view, buf, err)
      integer(int8), pointer, intent(in) :: view(:)
      type(buf_t), intent(inout) :: buf
      integer, intent(out) :: err
      integer(int8) :: tmp(8)
      character(len=8) :: chunk
      integer :: n, lb, n8, i, tail, base
      err = CAPNP_OK
      if (.not. associated(view)) return
      n = size(view)
      if (n <= 0) return
      if (buf%n > huge(n) - n) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      call buf_fit(buf, buf%n + n, err)
      if (err /= CAPNP_OK) return
      lb = lbound(view, 1)
      base = buf%n
      n8 = n/8
      do i = 0, n8 - 1
         tmp = view(lb + i*8:lb + i*8 + 7)
         chunk = transfer(tmp, chunk)
         buf%s(base + i*8 + 1:base + i*8 + 8) = chunk
      end do
      tail = n - n8*8
      if (tail > 0) then
         do i = 0, tail - 1
            buf%s(base + n8*8 + 1 + i:base + n8*8 + 1 + i) = &
               achar(iand(int(view(lb + n8*8 + i)), 255))
         end do
      end if
      buf%n = base + n
   end subroutine json_add_view

   subroutine json_emit_i32(p, off, kind_bad, buf, err)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: off
      logical, intent(inout) :: kind_bad
      type(buf_t), intent(inout) :: buf
      integer, intent(out) :: err
      type(capnp_ptr_t) :: q
      if (json_prefix_word(p, int(off), q)) then
         if (q%kind == CAPNP_PK_LIST .and. q%esize == CAPNP_SZ_FOUR .and. q%seg == 1) then
            if (associated(q%msg) .and. q%nelem <= 16_int64) then
               if (allocated(q%msg%arena_a)) then
                  call json_i32_arena(q%msg%arena_a, q%off, q%nelem, buf, err)
                  return
               end if
            end if
         end if
      else
         call capnp_read_ptr(p, int(off), q, err)
      end if
      if (err /= CAPNP_OK) return
      if (.not. (q%kind == CAPNP_PK_LIST .and. capnp_list_fits(q, CAPNP_SZ_FOUR))) then
         kind_bad = .true.
         call buf_add(buf, '[]', err)
         return
      end if
      call json_i32_list(q, buf, err)
   end subroutine json_emit_i32

   subroutine json_i32_list(lst, buf, err)
      type(capnp_ptr_t), intent(in) :: lst
      type(buf_t), intent(inout) :: buf
      integer, intent(out) :: err
      integer(int32), allocatable :: vals(:)
      integer(int32) :: one
      integer(int64) :: nlen
      integer :: n, i, pos, need, stat
      err = CAPNP_OK
      if (lst%kind /= CAPNP_PK_LIST) then
         call buf_add(buf, '[]', err)
         return
      end if
      nlen = capnp_list_len(lst)
      if (nlen <= 0_int64) then
         call buf_add(buf, '[]', err)
         return
      end if
      if (nlen > int(huge(n), int64)) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      n = int(nlen)
      if (n > (huge(need) - 2)/12) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      need = 2 + n*12
      if (buf%n > huge(need) - need) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      if (n > 16) then
         allocate (vals(0:n - 1), stat=stat)
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            return
         end if
         call capnp_list_get_items_i32(lst, vals, err)
         if (err /= CAPNP_OK) return
      end if
      call buf_fit(buf, buf%n + need, err)
      if (err /= CAPNP_OK) return
      pos = buf%n + 1
      buf%s(pos:pos) = '['
      pos = pos + 1
      do i = 0, n - 1
         if (i > 0) then
            buf%s(pos:pos) = ','
            pos = pos + 1
         end if
         if (n > 16) then
            call capnp_append_i32(buf%s, pos, vals(i))
         else
            one = capnp_list_get_i32(lst, int(i, int64), err)
            if (err /= CAPNP_OK) return
            call capnp_append_i32(buf%s, pos, one)
         end if
      end do
      buf%s(pos:pos) = ']'
      buf%n = pos
   end subroutine json_i32_list

   recursive subroutine json_nested(schema, idx, p, depth, kind_bad, buf, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx, depth
      type(capnp_ptr_t), intent(in) :: p
      logical, intent(inout) :: kind_bad
      type(buf_t), intent(inout) :: buf
      integer, intent(out) :: err
      type(json_enc_t) :: cx
      type(jval) :: jv
      type(capnp_brand_env_t) :: env
      type(disc_opts_t) :: no_disc
      err = CAPNP_OK
      if (idx < 1) then
         err = CAPNP_ERR_ARG
         return
      end if
      call capnp_plan_prepare(schema, idx, err)
      if (err /= CAPNP_OK) return
      if (schema%field_plan%nodes(idx)%state == CAPNP_PLAN_FILLED .and. &
          schema%field_plan%nodes(idx)%json_walk) then
         call json_object(schema, idx, p, depth, kind_bad, buf, err)
         return
      end if
      cx%compact = .true.
      call build_struct(cx, schema, idx, p, env, no_disc, depth, 0, jv, err)
      if (err /= CAPNP_OK) return
      call write_jval(jv, buf, 0, .false., .false., err)
      if (cx%kind_bad) kind_bad = .true.
   end subroutine json_nested

   subroutine json_jval_field(schema, pf, p, kind_bad, buf, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      type(capnp_plan_field_t), intent(in) :: pf
      type(capnp_ptr_t), intent(in) :: p
      logical, intent(inout) :: kind_bad
      type(buf_t), intent(inout) :: buf
      integer, intent(out) :: err
      type(json_enc_t) :: cx
      type(jval) :: jv
      type(capnp_brand_env_t) :: env
      err = CAPNP_OK
      cx%compact = .true.
      call build_field_value(cx, schema, pf%field, p, env, 0, 0, jv, err)
      if (err /= CAPNP_OK) return
      call write_jval(jv, buf, 0, .false., .false., err)
      if (cx%kind_bad) kind_bad = .true.
   end subroutine json_jval_field

   recursive subroutine json_list(schema, pf, lst, depth, kind_bad, buf, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      type(capnp_plan_field_t), intent(in) :: pf
      type(capnp_ptr_t), intent(in) :: lst
      integer, intent(in) :: depth
      logical, intent(inout) :: kind_bad
      type(buf_t), intent(inout) :: buf
      integer, intent(out) :: err
      type(capnp_ptr_t) :: el
      integer(int64) :: i, nlen, bits
      integer :: expect, nshow
      logical :: bv
      real(real32) :: f32
      real(real64) :: f64
      integer(int8) :: i8
      integer(int16) :: i16
      integer(int32) :: i32
      character(len=24) :: tmp
      character(len=:), allocatable :: text, quoted
      integer :: nch
      err = CAPNP_OK
      if (depth > depth_cap(lst)) then
         err = CAPNP_ERR_DEPTH
         return
      end if
      if (pf%etw == TYPE_INT32) then
         if (lst%kind == CAPNP_PK_LIST .and. capnp_list_fits(lst, CAPNP_SZ_FOUR)) then
            call json_i32_list(lst, buf, err)
         else
            kind_bad = .true.
            call buf_add(buf, '[]', err)
         end if
         return
      end if
      if (lst%kind /= CAPNP_PK_LIST) then
         kind_bad = .true.
         call buf_add(buf, '[]', err)
         return
      end if
      expect = capnp_codec_elem_esize(pf%etw)
      if (expect < 0) then
         kind_bad = .true.
         call buf_add(buf, '[]', err)
         return
      end if
      if (.not. capnp_list_fits(lst, expect)) then
         kind_bad = .true.
         call buf_add(buf, '[]', err)
         return
      end if
      nlen = capnp_list_len(lst)
      call buf_add(buf, '[', err)
      if (err /= CAPNP_OK) return
      if (pf%etw == TYPE_VOID) then
         if (nlen > 0_int64) then
            call buf_add(buf, 'null', err)
            if (err /= CAPNP_OK) return
            do i = 2_int64, nlen
               call buf_add(buf, ',null', err)
               if (err /= CAPNP_OK) return
            end do
         end if
         call buf_add(buf, ']', err)
         return
      end if
      nshow = 0
      do i = 0_int64, nlen - 1_int64
         if (nshow > 0) then
            call buf_add(buf, ',', err)
            if (err /= CAPNP_OK) return
         end if
         select case (pf%etw)
         case (TYPE_BOOL)
            bv = capnp_list_get_bool(lst, i, err)
            if (err /= CAPNP_OK) return
            if (bv) then
               call buf_add(buf, 'true', err)
            else
               call buf_add(buf, 'false', err)
            end if
         case (TYPE_INT8)
            i8 = capnp_list_get_i8(lst, i, err)
            if (err /= CAPNP_OK) return
            call capnp_put_i64(int(i8, int64), tmp, nch)
            call buf_add(buf, tmp(1:nch), err)
         case (TYPE_INT16)
            i16 = capnp_list_get_i16(lst, i, err)
            if (err /= CAPNP_OK) return
            call capnp_put_i64(int(i16, int64), tmp, nch)
            call buf_add(buf, tmp(1:nch), err)
         case (TYPE_INT64)
            bits = capnp_list_get_i64(lst, i, err)
            if (err /= CAPNP_OK) return
            call capnp_put_i64(bits, tmp, nch)
            call buf_add(buf, '"', err)
            if (err /= CAPNP_OK) return
            call buf_add(buf, tmp(1:nch), err)
            if (err /= CAPNP_OK) return
            call buf_add(buf, '"', err)
         case (TYPE_UINT8)
            i8 = capnp_list_get_i8(lst, i, err)
            if (err /= CAPNP_OK) return
            call capnp_put_u64(int(capnp_u_of_i8(i8), int64), tmp, nch)
            call buf_add(buf, tmp(1:nch), err)
         case (TYPE_UINT16)
            i16 = capnp_list_get_i16(lst, i, err)
            if (err /= CAPNP_OK) return
            call capnp_put_u64(int(capnp_u_of_i16(i16), int64), tmp, nch)
            call buf_add(buf, tmp(1:nch), err)
         case (TYPE_UINT32)
            i32 = capnp_list_get_i32(lst, i, err)
            if (err /= CAPNP_OK) return
            call capnp_put_u64(capnp_u_of_i32(i32), tmp, nch)
            call buf_add(buf, tmp(1:nch), err)
         case (TYPE_UINT64)
            bits = capnp_list_get_i64(lst, i, err)
            if (err /= CAPNP_OK) return
            call capnp_put_u64(bits, tmp, nch)
            call buf_add(buf, '"', err)
            if (err /= CAPNP_OK) return
            call buf_add(buf, tmp(1:nch), err)
            if (err /= CAPNP_OK) return
            call buf_add(buf, '"', err)
         case (TYPE_FLOAT32)
            f32 = capnp_list_get_f32(lst, i, err)
            if (err /= CAPNP_OK) return
            call json_f64(real(f32, real64), buf, err)
         case (TYPE_FLOAT64)
            f64 = capnp_list_get_f64(lst, i, err)
            if (err /= CAPNP_OK) return
            call json_f64(f64, buf, err)
         case (TYPE_TEXT)
            call capnp_list_get_text(lst, int(i), text, err)
            if (err /= CAPNP_OK) return
            call json_quote(text, quoted, err)
            if (err /= CAPNP_OK) return
            call buf_add(buf, quoted, err)
         case (TYPE_STRUCT)
            el = capnp_list_get_struct(lst, int(i), err)
            if (err /= CAPNP_OK) return
            call json_nested(schema, pf%node_idx, el, depth + 1, kind_bad, buf, err)
         case default
            err = CAPNP_ERR_KIND
         end select
         if (err /= CAPNP_OK) return
         nshow = nshow + 1
      end do
      call buf_add(buf, ']', err)
   end subroutine json_list

   logical function json_list_direct(etw) result(y)
      integer, intent(in) :: etw
      select case (etw)
      case (TYPE_VOID, TYPE_BOOL, TYPE_INT8, TYPE_INT16, TYPE_INT32, TYPE_INT64, &
            TYPE_UINT8, TYPE_UINT16, TYPE_UINT32, TYPE_UINT64, &
            TYPE_FLOAT32, TYPE_FLOAT64, TYPE_TEXT)
         y = .true.
      case default
         y = .false.
      end select
   end function json_list_direct

   subroutine json_f64(fv, buf, err)
      real(real64), intent(in) :: fv
      type(buf_t), intent(inout) :: buf
      integer, intent(out) :: err
      character(len=:), allocatable :: text
      integer(int64) :: bits
      err = CAPNP_OK
      if (ieee_is_nan(fv)) then
         call buf_add(buf, '"NaN"', err)
      else if (.not. ieee_is_finite(fv)) then
         bits = transfer(fv, 0_int64)
         if (iand(bits, int(z'8000000000000000', int64)) /= 0_int64) then
            call buf_add(buf, '"-Infinity"', err)
         else
            call buf_add(buf, '"Infinity"', err)
         end if
      else
         call capnp_fmt_f64(fv, text)
         call buf_add(buf, text, err)
      end if
   end subroutine json_f64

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

   !> Reject the name collisions C++ raises while building an annotated
   !> JSON handler: flattened fields, $Json.name, and discriminator keys.
   subroutine audit_json(schema, idx, err)
      type(capnp_dyn_schema_t), intent(inout) :: schema
      integer, intent(in) :: idx
      integer, intent(out) :: err
      logical, allocatable :: done(:), queued(:)
      integer, allocatable :: pending(:), stack(:)
      integer :: stat
      err = CAPNP_OK
      if (schema%json_audited .and. schema%json_audit_root == idx) then
         err = schema%json_audit_err
         return
      end if
      allocate (done(size(schema%nodes)), queued(size(schema%nodes)), &
                pending(size(schema%nodes)), stack(size(schema%nodes)), stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      done = .false.
      queued = .false.
      call audit_visit(schema, idx, done, queued, pending, stack, err)
      schema%json_audited = .true.
      schema%json_audit_root = idx
      schema%json_audit_err = err
   end subroutine audit_json

   subroutine audit_visit(schema, idx, done, queued, pending, stack, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      logical, intent(inout) :: done(:)
      logical, intent(inout) :: queued(:)
      integer, intent(inout) :: pending(:)
      integer, intent(inout) :: stack(:)
      integer, intent(out) :: err
      type(disc_opts_t) :: no_disc
      type(jname_t), allocatable :: names(:)
      type(capnp_ptr_t) :: fl, f, raw_t
      integer :: sp, nn, i, nf, sidx, cur, np
      err = CAPNP_OK
      np = 0
      call audit_queue(idx, done, queued, pending, np)
      do while (np > 0)
         cur = pending(np)
         np = np - 1
         if (done(cur)) cycle
         if (node_which(schema%nodes(cur)) /= NODE_STRUCT) cycle
         done(cur) = .true.
         sp = 0
         nn = 0
         call audit_build(schema, cur, no_disc, '', stack, sp, names, nn, err)
         if (err /= CAPNP_OK) return
         fl = node_struct_fields(schema%nodes(cur), err)
         if (err /= CAPNP_OK) return
         nf = int(capnp_list_len(fl))
         do i = 0, nf - 1
            f = capnp_list_get_struct(fl, i, err)
            if (err /= CAPNP_OK) return
            if (field_which(f) == FIELD_GROUP) then
               sidx = capnp_codec_find_id(schema, field_group_type_id(f))
               call audit_queue(sidx, done, queued, pending, np)
            else
               raw_t = field_slot_type(f, err)
               if (err /= CAPNP_OK) return
               call audit_field_type(schema, raw_t, done, queued, pending, np, err)
            end if
            if (err /= CAPNP_OK) return
         end do
      end do
   end subroutine audit_visit

   recursive subroutine audit_build(schema, idx, parent_disc, union_decl, stack, sp, &
                                    names, nn, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      type(disc_opts_t), intent(in) :: parent_disc
      character(len=*), intent(in) :: union_decl
      integer, intent(inout) :: stack(:)
      integer, intent(inout) :: sp
      type(jname_t), allocatable, intent(out) :: names(:)
      integer, intent(out) :: nn
      integer, intent(out) :: err
      type(disc_opts_t) :: opts, gdisc, no_disc
      type(jname_t), allocatable :: child(:)
      type(capnp_ptr_t) :: fl, f, al, raw_t, t
      character(len=:), allocatable :: nm, raw_nm, fpfx, dkey, udecl
      integer :: i, nf, gidx, sidx, cn, kind, k
      logical :: is_flat, is_union
      err = CAPNP_OK
      nn = 0
      if (idx < 1 .or. idx > size(schema%nodes)) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (sp >= size(stack)) then
         err = CAPNP_ERR_DEPTH
         return
      end if
      do i = 1, sp
         if (stack(i) == idx) then
            err = CAPNP_ERR_ARG
            return
         end if
      end do
      sp = sp + 1
      stack(sp) = idx
      if (parent_disc%active) then
         opts = parent_disc
      else
         al = node_annotations(schema%nodes(idx), err)
         if (err /= CAPNP_OK) then
            sp = sp - 1
            return
         end if
         call read_disc_opts(al, opts, err)
         if (err /= CAPNP_OK) then
            sp = sp - 1
            return
         end if
      end if
      if (opts%active) then
         dkey = ''
         if (opts%has_name) then
            dkey = opts%name
         else if (len(union_decl) > 0) then
            dkey = union_decl
         end if
         if (len(dkey) > 0) then
            call jname_add(names, nn, dkey, JN_TAG, err)
            if (err /= CAPNP_OK) then
               sp = sp - 1
               return
            end if
         end if
         if (opts%has_val) then
            call jname_add(names, nn, opts%val_name, JN_VALUE, err)
            if (err /= CAPNP_OK) then
               sp = sp - 1
               return
            end if
         end if
      end if
      fl = node_struct_fields(schema%nodes(idx), err)
      if (err /= CAPNP_OK) then
         sp = sp - 1
         return
      end if
      nf = int(capnp_list_len(fl))
      do i = 0, nf - 1
         f = capnp_list_get_struct(fl, i, err)
         if (err /= CAPNP_OK) exit
         call json_field_name(f, nm, err)
         if (err /= CAPNP_OK) exit
         call flatten_opts(f, is_flat, fpfx, err)
         if (err /= CAPNP_OK) exit
         is_union = field_discriminant(f) /= NO_DISCRIMINANT
         if (field_which(f) == FIELD_GROUP) then
            gidx = capnp_codec_find_id(schema, field_group_type_id(f))
            if (gidx == 0) then
               err = CAPNP_ERR_ARG
               exit
            end if
            call field_name(f, raw_nm, err)
            if (err /= CAPNP_OK) exit
            al = field_annotations(f, err)
            if (err /= CAPNP_OK) exit
            call read_disc_opts(al, gdisc, err)
            if (err /= CAPNP_OK) exit
            udecl = ''
            if (is_flat) udecl = raw_nm
            call audit_build(schema, gidx, gdisc, udecl, stack, sp, child, cn, err)
            if (err /= CAPNP_OK) exit
            if (is_flat) then
               kind = JN_FLAT
               if (is_union) kind = JN_FLAT_U
               do k = 1, cn
                  call jname_add(names, nn, fpfx//child(k)%key, kind, err)
                  if (err /= CAPNP_OK) exit
               end do
               if (err /= CAPNP_OK) exit
            end if
         else if (is_flat) then
            raw_t = field_slot_type(f, err)
            if (err /= CAPNP_OK) exit
            t = raw_t
            if (type_which(t) /= TYPE_STRUCT) then
               err = CAPNP_ERR_KIND
               exit
            end if
            sidx = capnp_codec_find_id(schema, type_type_id(t))
            if (sidx == 0) then
               err = CAPNP_ERR_ARG
               exit
            end if
            call audit_build(schema, sidx, no_disc, '', stack, sp, child, cn, err)
            if (err /= CAPNP_OK) exit
            kind = JN_FLAT
            if (is_union) kind = JN_FLAT_U
            do k = 1, cn
               call jname_add(names, nn, fpfx//child(k)%key, kind, err)
               if (err /= CAPNP_OK) exit
            end do
            if (err /= CAPNP_OK) exit
         end if
         if (err /= CAPNP_OK) exit
         if (.not. is_flat) then
            if (.not. (is_union .and. opts%active .and. opts%has_val)) then
               call jname_add(names, nn, nm, JN_NORMAL, err)
               if (err /= CAPNP_OK) exit
            end if
         end if
      end do
      sp = sp - 1
   end subroutine audit_build

   subroutine audit_field_type(schema, t, done, queued, pending, np, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      type(capnp_ptr_t), intent(in) :: t
      logical, intent(inout) :: done(:)
      logical, intent(inout) :: queued(:)
      integer, intent(inout) :: pending(:)
      integer, intent(inout) :: np
      integer, intent(out) :: err
      type(capnp_ptr_t) :: et
      integer :: sidx
      err = CAPNP_OK
      et = t
      do while (type_which(et) == TYPE_LIST)
         et = type_list_element(et, err)
         if (err /= CAPNP_OK) return
      end do
      select case (type_which(et))
      case (TYPE_STRUCT)
         sidx = capnp_codec_find_id(schema, type_type_id(et))
         call audit_queue(sidx, done, queued, pending, np)
      case (TYPE_ENUM)
         sidx = capnp_codec_find_id(schema, type_type_id(et))
         if (sidx /= 0) call audit_enum(schema, sidx, done, err)
      end select
   end subroutine audit_field_type

   subroutine audit_queue(idx, done, queued, pending, np)
      integer, intent(in) :: idx
      logical, intent(in) :: done(:)
      logical, intent(inout) :: queued(:)
      integer, intent(inout) :: pending(:)
      integer, intent(inout) :: np
      if (idx < 1 .or. idx > size(done)) return
      if (done(idx) .or. queued(idx)) return
      np = np + 1
      pending(np) = idx
      queued(idx) = .true.
   end subroutine audit_queue

   subroutine audit_enum(schema, idx, done, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      logical, intent(inout) :: done(:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: el, e, al
      type(jname_t), allocatable :: names(:)
      character(len=:), allocatable :: nm
      integer :: i, n, nn
      err = CAPNP_OK
      if (idx < 1 .or. idx > size(done)) return
      if (done(idx)) return
      done(idx) = .true.
      el = node_enumerants(schema%nodes(idx), err)
      if (err /= CAPNP_OK) return
      n = int(capnp_list_len(el))
      nn = 0
      do i = 0, n - 1
         e = capnp_list_get_struct(el, i, err)
         if (err /= CAPNP_OK) return
         call enumerant_name(e, nm, err)
         if (err /= CAPNP_OK) return
         al = enumerant_annotations(e, err)
         if (err /= CAPNP_OK) return
         call name_override(al, nm, err)
         if (err /= CAPNP_OK) return
         call jname_add(names, nn, nm, JN_NORMAL, err)
         if (err /= CAPNP_OK) return
      end do
   end subroutine audit_enum

   subroutine jname_add(names, n, key, kind, err)
      type(jname_t), allocatable, intent(inout) :: names(:)
      integer, intent(inout) :: n
      character(len=*), intent(in) :: key
      integer, intent(in) :: kind
      integer, intent(out) :: err
      type(jname_t), allocatable :: tmp(:)
      integer :: i, cap, stat
      err = CAPNP_OK
      if (allocated(names)) then
         do i = 1, n
            if (exact_eq(names(i)%key, key)) then
               if (kind == JN_FLAT_U .and. names(i)%kind == JN_FLAT_U) return
               err = CAPNP_ERR_ARG
               return
            end if
         end do
      end if
      if (.not. allocated(names)) then
         allocate (names(8), stat=stat)
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            return
         end if
      else if (n >= size(names)) then
         cap = size(names)*2
         allocate (tmp(cap), stat=stat)
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            return
         end if
         do i = 1, n
            tmp(i)%key = names(i)%key
            tmp(i)%kind = names(i)%kind
         end do
         call move_alloc(tmp, names)
      end if
      n = n + 1
      names(n)%key = key
      names(n)%kind = kind
   end subroutine jname_add

   !> Encode capnp/compat/json.capnp Value as the JSON value it holds.
   recursive subroutine json_value_to_jval(cx, schema, idx, p, env, depth, gdepth, jv, err)
      type(json_enc_t), intent(inout) :: cx
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx, depth, gdepth
      type(capnp_ptr_t), intent(in) :: p
      type(capnp_brand_env_t), intent(in) :: env
      type(jval), intent(out) :: jv
      integer, intent(out) :: err
      type(capnp_ptr_t) :: arm, slot_t, et, body, el, child
      type(disc_opts_t) :: no_disc
      character(len=:), allocatable :: nm, key
      integer :: which, vidx, bidx, n, i, stat
      integer(int64) :: slot
      err = CAPNP_OK
      jv%k = JK_NULL
      ! Encoding a value already on the wire follows the message limit.
      ! JSON text decode keeps the 64-level cap in the parser.
      if (depth > depth_cap(p)) then
         err = CAPNP_ERR_DEPTH
         return
      end if
      if (p%kind /= CAPNP_PK_STRUCT) return
      which = capnp_which(p, int(node_struct_discriminant_offset(schema%nodes(idx))))
      call value_arm(schema, idx, which, arm, nm, err)
      if (err /= CAPNP_OK) return
      slot = field_slot_offset(arm)
      select case (nm)
      case ('null')
         jv%k = JK_NULL
      case ('boolean')
         jv%k = JK_BOOL
         jv%b = capnp_get_bool(p, slot)
      case ('number')
         call put_float_jval(capnp_get_f64(p, slot*8_int64), jv)
      case ('string')
         jv%k = JK_STR
         call capnp_get_text(p, int(slot), jv%str, err)
      case ('raw')
         jv%k = JK_RAW
         call capnp_get_text(p, int(slot), jv%str, err)
      case ('array')
         jv%k = JK_ARR
         body = capnp_getp(p, int(slot), err)
         if (err /= CAPNP_OK) return
         n = int(capnp_list_len(body))
         if (n > 0) then
            allocate (jv%kids(n), stat=stat)
            if (stat /= 0) then
               err = CAPNP_ERR_ALLOC
               return
            end if
         end if
         vidx = capnp_codec_find_id(schema, JSON_VALUE_ID)
         do i = 1, n
            el = capnp_list_get_struct(body, i - 1, err)
            if (err /= CAPNP_OK) return
            call build_struct(cx, schema, vidx, el, env, no_disc, depth + 1, gdepth, jv%kids(i), err)
            if (err /= CAPNP_OK) return
         end do
      case ('object')
         jv%k = JK_OBJ
         body = capnp_getp(p, int(slot), err)
         if (err /= CAPNP_OK) return
         n = int(capnp_list_len(body))
         slot_t = field_slot_type(arm, err)
         if (err /= CAPNP_OK) return
         et = type_list_element(slot_t, err)
         if (err /= CAPNP_OK) return
         bidx = capnp_codec_find_id(schema, type_type_id(et))
         if (n > 0) then
            allocate (jv%kids(n), stat=stat)
            if (stat /= 0) then
               err = CAPNP_ERR_ALLOC
               return
            end if
         end if
         vidx = capnp_codec_find_id(schema, JSON_VALUE_ID)
         do i = 1, n
            el = capnp_list_get_struct(body, i - 1, err)
            if (err /= CAPNP_OK) return
            call named_text(schema, bidx, el, 'name', key, err)
            if (err /= CAPNP_OK) return
            child = named_ptr(schema, bidx, el, 'value', err)
            if (err /= CAPNP_OK) return
            if (child%kind == CAPNP_PK_STRUCT) then
               call build_struct(cx, schema, vidx, child, env, no_disc, depth + 1, gdepth, &
                                 jv%kids(i), err)
               if (err /= CAPNP_OK) return
            else if (child%kind /= CAPNP_PK_NULL) then
               err = CAPNP_ERR_KIND
               return
            end if
            jv%kids(i)%key = key
         end do
      case ('call')
         jv%k = JK_CALL
         body = capnp_getp(p, int(slot), err)
         if (err /= CAPNP_OK) return
         slot_t = field_slot_type(arm, err)
         if (err /= CAPNP_OK) return
         bidx = capnp_codec_find_id(schema, type_type_id(slot_t))
         call named_text(schema, bidx, body, 'function', jv%str, err)
         if (err /= CAPNP_OK) return
         child = named_ptr(schema, bidx, body, 'params', err)
         if (err /= CAPNP_OK) return
         n = int(capnp_list_len(child))
         if (n > 0) then
            allocate (jv%kids(n), stat=stat)
            if (stat /= 0) then
               err = CAPNP_ERR_ALLOC
               return
            end if
         end if
         vidx = capnp_codec_find_id(schema, JSON_VALUE_ID)
         do i = 1, n
            el = capnp_list_get_struct(child, i - 1, err)
            if (err /= CAPNP_OK) return
            call build_struct(cx, schema, vidx, el, env, no_disc, depth + 1, gdepth, jv%kids(i), err)
            if (err /= CAPNP_OK) return
         end do
      case default
         err = CAPNP_ERR_KIND
      end select
   end subroutine json_value_to_jval

   !> Decode any JSON value into a capnp/compat/json.capnp Value.
   recursive subroutine fill_json_value(cx, schema, idx, p, env, jv, depth, err)
      type(json_dec_t), intent(inout) :: cx
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx, depth
      type(capnp_ptr_t), intent(in) :: p
      type(capnp_brand_env_t), intent(in) :: env
      type(jval), intent(in) :: jv
      integer, intent(out) :: err
      type(capnp_ptr_t) :: arm, slot_t, et, lst, el, body, child
      type(disc_opts_t) :: no_disc
      type(jval) :: one
      character(len=:), allocatable :: nm, key
      integer :: bidx, vidx, n, i, dw, pw
      integer(int64) :: slot
      err = CAPNP_OK
      if (depth > MAX_DEPTH) then
         err = CAPNP_ERR_DEPTH
         return
      end if
      select case (jv%k)
      case (JK_NULL)
         nm = 'null'
      case (JK_BOOL)
         nm = 'boolean'
      case (JK_NUM)
         nm = 'number'
      case (JK_STR)
         nm = 'string'
      case (JK_ARR)
         nm = 'array'
      case (JK_OBJ)
         nm = 'object'
      case (JK_RAW)
         nm = 'raw'
      case (JK_CALL)
         nm = 'call'
      case default
         err = CAPNP_ERR_ARG
         return
      end select
      call value_arm_name(schema, idx, nm, arm, err)
      if (err /= CAPNP_OK) return
      call capnp_set_which(p, int(node_struct_discriminant_offset(schema%nodes(idx))), &
                           field_discriminant(arm), err)
      if (err /= CAPNP_OK) return
      slot = field_slot_offset(arm)
      select case (jv%k)
      case (JK_BOOL)
         call capnp_set_bool(p, slot, jv%b, err)
      case (JK_NUM)
         call capnp_set_f64(p, slot*8_int64, jv%num, err)
      case (JK_STR, JK_RAW)
         if (allocated(jv%str)) then
            call capnp_set_text(p, int(slot), jv%str, err)
         else
            call capnp_set_text(p, int(slot), '', err)
         end if
      case (JK_ARR)
         slot_t = field_slot_type(arm, err)
         if (err /= CAPNP_OK) return
         et = type_list_element(slot_t, err)
         if (err /= CAPNP_OK) return
         call fill_list(cx, schema, et, p, int(slot), env, jv, depth, err)
      case (JK_OBJ)
         n = j_nkid(jv)
         slot_t = field_slot_type(arm, err)
         if (err /= CAPNP_OK) return
         et = type_list_element(slot_t, err)
         if (err /= CAPNP_OK) return
         lst = capnp_codec_alloc_list(p, et, n, schema, err, env=env)
         if (err /= CAPNP_OK) return
         call capnp_setp(p, int(slot), lst, err)
         if (err /= CAPNP_OK) return
         bidx = capnp_codec_find_id(schema, type_type_id(et))
         vidx = capnp_codec_find_id(schema, JSON_VALUE_ID)
         dw = node_struct_data_words(schema%nodes(vidx))
         pw = node_struct_pointer_count(schema%nodes(vidx))
         do i = 1, n
            el = capnp_list_get_struct(lst, i - 1, err)
            if (err /= CAPNP_OK) return
            call kid_into(jv, i, one)
            if (allocated(one%key)) then
               key = one%key
            else
               key = ''
            end if
            call named_set_text(schema, bidx, el, 'name', key, err)
            if (err /= CAPNP_OK) return
            child = capnp_codec_new_struct(el, dw, pw, err)
            if (err /= CAPNP_OK) return
            call named_set_ptr(schema, bidx, el, 'value', child, err)
            if (err /= CAPNP_OK) return
            call fill_struct(cx, schema, vidx, child, env, no_disc, one, depth + 1, .false., err)
            if (err /= CAPNP_OK) return
         end do
      case (JK_CALL)
         slot_t = field_slot_type(arm, err)
         if (err /= CAPNP_OK) return
         bidx = capnp_codec_find_id(schema, type_type_id(slot_t))
         if (bidx == 0) then
            err = CAPNP_ERR_ARG
            return
         end if
         dw = node_struct_data_words(schema%nodes(bidx))
         pw = node_struct_pointer_count(schema%nodes(bidx))
         body = capnp_codec_new_struct(p, dw, pw, err)
         if (err /= CAPNP_OK) return
         call capnp_setp(p, int(slot), body, err)
         if (err /= CAPNP_OK) return
         if (allocated(jv%str)) then
            call named_set_text(schema, bidx, body, 'function', jv%str, err)
         else
            call named_set_text(schema, bidx, body, 'function', '', err)
         end if
         if (err /= CAPNP_OK) return
         n = j_nkid(jv)
         ! params is List(Value). Build a JSON array and reuse fill_list.
         block
            type(jval) :: arr
            type(capnp_ptr_t) :: pf, pet
            integer :: stat, ii
            arr%k = JK_ARR
            if (n > 0) then
               allocate (arr%kids(n), stat=stat)
               if (stat /= 0) then
                  err = CAPNP_ERR_ALLOC
                  return
               end if
               do ii = 1, n
                  call kid_into(jv, ii, one)
                  call clone_jval(arr%kids(ii), one, err)
                  if (err /= CAPNP_OK) return
               end do
            end if
            call capnp_codec_find_field(schema, bidx, 'params', pf, err)
            if (err /= CAPNP_OK) return
            pet = field_slot_type(pf, err)
            if (err /= CAPNP_OK) return
            pet = type_list_element(pet, err)
            if (err /= CAPNP_OK) return
            call fill_list(cx, schema, pet, body, int(field_slot_offset(pf)), env, arr, depth, err)
         end block
      end select
   end subroutine fill_json_value

   subroutine value_arm(schema, idx, which, arm, nm, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx, which
      type(capnp_ptr_t), intent(out) :: arm
      character(len=:), allocatable, intent(out) :: nm
      integer, intent(out) :: err
      type(capnp_ptr_t) :: fl, f
      integer :: i, n
      err = CAPNP_OK
      nm = ''
      fl = node_struct_fields(schema%nodes(idx), err)
      if (err /= CAPNP_OK) return
      n = int(capnp_list_len(fl))
      do i = 0, n - 1
         f = capnp_list_get_struct(fl, i, err)
         if (err /= CAPNP_OK) return
         if (field_which(f) /= FIELD_SLOT) cycle
         if (field_discriminant(f) == which) then
            arm = f
            call field_name(f, nm, err)
            return
         end if
      end do
      err = CAPNP_ERR_ARG
   end subroutine value_arm

   subroutine value_arm_name(schema, idx, want, arm, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      character(len=*), intent(in) :: want
      type(capnp_ptr_t), intent(out) :: arm
      integer, intent(out) :: err
      call capnp_codec_find_field(schema, idx, want, arm, err)
   end subroutine value_arm_name

   subroutine named_text(schema, idx, obj, name, text, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      type(capnp_ptr_t), intent(in) :: obj
      character(len=*), intent(in) :: name
      character(len=:), allocatable, intent(out) :: text
      integer, intent(out) :: err
      type(capnp_ptr_t) :: f
      call capnp_codec_find_field(schema, idx, name, f, err)
      if (err /= CAPNP_OK) return
      call capnp_get_text(obj, int(field_slot_offset(f)), text, err)
   end subroutine named_text

   function named_ptr(schema, idx, obj, name, err) result(q)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      type(capnp_ptr_t), intent(in) :: obj
      character(len=*), intent(in) :: name
      integer, intent(out) :: err
      type(capnp_ptr_t) :: q, f
      q = capnp_ptr_t()
      call capnp_codec_find_field(schema, idx, name, f, err)
      if (err /= CAPNP_OK) return
      q = capnp_getp(obj, int(field_slot_offset(f)), err)
   end function named_ptr

   subroutine named_set_text(schema, idx, obj, name, text, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      type(capnp_ptr_t), intent(in) :: obj
      character(len=*), intent(in) :: name, text
      integer, intent(out) :: err
      type(capnp_ptr_t) :: f
      call capnp_codec_find_field(schema, idx, name, f, err)
      if (err /= CAPNP_OK) return
      call capnp_set_text(obj, int(field_slot_offset(f)), text, err)
   end subroutine named_set_text

   subroutine named_set_ptr(schema, idx, obj, name, val, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      type(capnp_ptr_t), intent(in) :: obj, val
      character(len=*), intent(in) :: name
      integer, intent(out) :: err
      type(capnp_ptr_t) :: f
      call capnp_codec_find_field(schema, idx, name, f, err)
      if (err /= CAPNP_OK) return
      call capnp_setp(obj, int(field_slot_offset(f)), val, err)
   end subroutine named_set_ptr

   subroutine scan_bind(sc, local, hold)
      type(scan_t), intent(inout) :: sc
      type(jpool), intent(inout), target :: local
      logical, intent(out) :: hold
      call capnp_json_pool_lock()
      if (.not. json_pool_live) then
         json_pool_live = .true.
         hold = .true.
         json_pool%n = 0
         json_pool%an = 0
         sc%pool => json_pool
      else
         hold = .false.
         local%n = 0
         local%an = 0
         local%node => null()
         sc%pool => local
      end if
      call capnp_json_pool_unlock()
   end subroutine scan_bind

   subroutine scan_unbind(hold)
      logical, intent(in) :: hold
      if (.not. hold) return
      call capnp_json_pool_lock()
      json_pool_live = .false.
      call capnp_json_pool_unlock()
   end subroutine scan_unbind

   logical function decode_plan_plain(schema, idx, parent_disc) result(y)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      type(disc_opts_t), intent(in) :: parent_disc
      y = .false.
      if (parent_disc%active) return
      if (.not. associated(schema%field_plan)) return
      if (idx < 1 .or. idx > size(schema%field_plan%nodes)) return
      if (schema%field_plan%nodes(idx)%state /= CAPNP_PLAN_FILLED) return
      y = schema%field_plan%nodes(idx)%json_plain
   end function decode_plan_plain

   subroutine fill_from_plan(cx, schema, idx, p, env, jv, depth, err)
      type(json_dec_t), intent(inout) :: cx
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx, depth
      type(capnp_ptr_t), intent(in) :: p
      type(capnp_brand_env_t), intent(in) :: env
      type(jval), intent(in) :: jv
      integer, intent(out) :: err
      type(jval) :: one
      integer :: i, k, nk, base, slot
      err = CAPNP_OK
      if (depth > MAX_DEPTH) then
         err = CAPNP_ERR_DEPTH
         return
      end if
      if (jv%slot <= 0) then
         err = CAPNP_ERR_ARG
         return
      end if
      nk = jv%pool%node(jv%slot)%nchild
      base = jv%pool%node(jv%slot)%child0
      do i = 1, schema%field_plan%nodes(idx)%nf
         associate (pf => schema%field_plan%nodes(idx)%fields(i))
         do k = 0, nk - 1
            slot = base + k
            if (.not. arena_key_eq(jv%pool, slot, schema%field_plan%nodes(idx)%names, &
                                   pf%name_at, pf%name_n)) cycle
            call view_value(jv%pool, slot, one)
            call fill_field(cx, schema, pf%field, p, env, one, depth + 1, err)
            if (err /= CAPNP_OK) return
         end do
         end associate
      end do
   end subroutine fill_from_plan

   logical function arena_key_eq(pool, slot, names, at, nn) result(y)
      type(jpool), intent(in) :: pool
      integer, intent(in) :: slot, at, nn
      character(len=*), intent(in) :: names
      integer :: a, n
      y = .false.
      n = pool%node(slot)%key_n
      if (n /= nn) return
      if (n <= 0) then
         y = .true.
         return
      end if
      a = pool%node(slot)%key_a
      if (a < 1) return
      if (at < 1) return
      y = pool%arena(a:a + n - 1) == names(at:at + nn - 1)
   end function arena_key_eq

   !> Plain object from byte indexes. False leaves the pool parser to rewind.
   logical function plain_span_try(schema, idx, text, msg, env, err) result(ok)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      character(len=*), intent(in) :: text
      type(capnp_message_t), intent(inout), target :: msg
      type(capnp_brand_env_t), intent(in) :: env
      integer, intent(out) :: err
      type(capnp_ptr_t) :: root
      type(prefix_t) :: cur
      integer :: i, n, a, b, fi, nf, dw, pw, list_fi, list_n
      integer :: ta(256), tb(256)
      integer(int32) :: smallv(0:31)
      integer(int32), allocatable :: bigv(:)
      logical :: tseen(256), bad, use_big
      err = CAPNP_OK
      ok = .false.
      if (allocated(env%scopes)) then
         if (size(env%scopes) > 0) return
      end if
      if (.not. associated(schema%field_plan)) return
      call capnp_plan_prepare(schema, idx, err)
      if (err /= CAPNP_OK) then
         err = CAPNP_OK
         return
      end if
      if (schema%field_plan%nodes(idx)%state /= CAPNP_PLAN_FILLED) return
      if (.not. schema%field_plan%nodes(idx)%json_plain) return
      nf = schema%field_plan%nodes(idx)%nf
      if (nf > 256) return
      n = len(text)
      i = 1
      bad = .false.
      call span_ws(text, n, i, bad)
      if (bad .or. i > n) return
      if (iachar(text(i:i)) /= ichar('{')) return
      if (.not. capnp_builder_rewind(msg)) then
         call capnp_message_free(msg)
         call capnp_message_init_builder(msg, err)
         if (err /= CAPNP_OK) return
      end if
      dw = node_struct_data_words(schema%nodes(idx))
      pw = node_struct_pointer_count(schema%nodes(idx))
      call prefix_bind(msg, cur)
      call prefix_struct(msg, cur, root, dw, pw, err)
      if (err /= CAPNP_OK) return
      call prefix_root(msg, cur, root, err)
      if (err /= CAPNP_OK) return
      do fi = 1, nf
         tseen(fi) = .false.
      end do
      list_fi = 0
      list_n = 0
      use_big = .false.
      i = i + 1
      call span_ws(text, n, i, bad)
      if (bad) return
      if (i > n) return
      if (iachar(text(i:i)) == ichar('}')) then
         i = i + 1
      else
         do
            if (bad .or. i > n) return
            if (iachar(text(i:i)) /= ichar('"')) return
            if (.not. span_quote(text, n, i, a, b)) return
            call span_ws(text, n, i, bad)
            if (bad .or. i > n) return
            if (iachar(text(i:i)) /= ichar(':')) return
            i = i + 1
            call span_ws(text, n, i, bad)
            if (bad) return
            fi = span_find(schema, idx, text, a, b)
            if (fi < 1) return
            ! Copying the field record measured about 14 ns against 2 ns here.
            associate (pf => schema%field_plan%nodes(idx)%fields(fi))
               if (.not. span_store(msg, cur, text, n, i, root, pf, fi, ta, tb, &
                                     tseen, list_fi, list_n, smallv, bigv, use_big, &
                                     err)) return
            end associate
            if (err /= CAPNP_OK) return
            call span_ws(text, n, i, bad)
            if (bad .or. i > n) return
            if (iachar(text(i:i)) == ichar(',')) then
               i = i + 1
               call span_ws(text, n, i, bad)
               if (bad .or. i > n) return
               if (iachar(text(i:i)) == ichar('}')) return
               cycle
            end if
            if (iachar(text(i:i)) == ichar('}')) then
               i = i + 1
               exit
            end if
            return
         end do
      end if
      call span_emit(msg, cur, schema, idx, text, root, nf, tseen, ta, tb, &
                     list_fi, list_n, smallv, bigv, use_big, err)
      if (err /= CAPNP_OK) return
      call span_ws(text, n, i, bad)
      if (bad .or. i <= n) return
      ok = .true.
   end function plain_span_try

   subroutine span_ws(text, n, i, bad)
      character(len=*), intent(in) :: text
      integer, intent(in) :: n
      integer, intent(inout) :: i
      logical, intent(inout) :: bad
      integer :: c
      if (bad) return
      do while (i <= n)
         c = iachar(text(i:i))
         if (c == 0 .or. c == 92) then
            bad = .true.
            return
         end if
         if (c /= 32 .and. c /= 9 .and. c /= 10 .and. c /= 13) return
         i = i + 1
      end do
   end subroutine span_ws

   logical function span_quote(text, n, i, a, b) result(ok)
      character(len=*), intent(in) :: text
      integer, intent(in) :: n
      integer, intent(inout) :: i
      integer, intent(out) :: a, b
      integer :: c
      ok = .false.
      a = i
      b = i - 1
      if (i > n) return
      if (iachar(text(i:i)) /= ichar('"')) return
      i = i + 1
      a = i
      do while (i <= n)
         c = iachar(text(i:i))
         if (c == 0 .or. c == 92) return
         if (c == ichar('"')) exit
         i = i + 1
      end do
      if (i > n) return
      b = i - 1
      i = i + 1
      ok = .true.
   end function span_quote

   integer function span_find(schema, idx, text, a, b) result(k)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx, a, b
      character(len=*), intent(in) :: text
      integer :: i, nn, at, p, hits
      logical :: match
      k = 0
      nn = b - a + 1
      if (nn < 1) return
      hits = 0
      do i = 1, schema%field_plan%nodes(idx)%nf
         if (schema%field_plan%nodes(idx)%fields(i)%name_n /= nn) cycle
         at = schema%field_plan%nodes(idx)%fields(i)%name_at
         match = .true.
         do p = 1, nn
            if (iachar(text(a + p - 1:a + p - 1)) /= &
                iachar(schema%field_plan%nodes(idx)%names(at + p - 1:at + p - 1))) then
               match = .false.
               exit
            end if
         end do
         if (.not. match) cycle
         hits = hits + 1
         k = i
      end do
      if (hits /= 1) k = 0
   end function span_find

   logical function span_word(text, n, i, w) result(y)
      character(len=*), intent(in) :: text, w
      integer, intent(in) :: n, i
      integer :: k, m, c
      y = .false.
      m = len(w)
      if (i + m - 1 > n) return
      do k = 1, m
         if (iachar(text(i + k - 1:i + k - 1)) /= iachar(w(k:k))) return
      end do
      if (i + m <= n) then
         c = iachar(text(i + m:i + m))
         if ((c >= ichar('a') .and. c <= ichar('z')) .or. &
             (c >= ichar('A') .and. c <= ichar('Z')) .or. &
             (c >= ichar('0') .and. c <= ichar('9')) .or. c == ichar('_')) return
      end if
      y = .true.
   end function span_word

   logical function span_store(msg, cur, text, n, i, root, pf, fi, ta, tb, tseen, &
                                list_fi, list_n, smallv, bigv, use_big, err) result(ok)
      type(capnp_message_t), intent(inout) :: msg
      type(prefix_t), intent(inout) :: cur
      character(len=*), intent(in) :: text
      integer, intent(in) :: n, fi
      integer, intent(inout) :: i, list_fi, list_n
      type(capnp_ptr_t), intent(in) :: root
      type(capnp_plan_field_t), intent(in) :: pf
      integer, intent(inout) :: ta(256), tb(256)
      integer(int32), intent(inout) :: smallv(0:31)
      integer(int32), allocatable, intent(inout) :: bigv(:)
      logical, intent(inout) :: tseen(256), use_big
      integer, intent(out) :: err
      integer :: a, b, fn
      integer(int64) :: iv
      real(real64) :: fv
      character(len=64) :: tok
      err = CAPNP_OK
      ok = .false.
      if (i > n) return
      select case (pf%tw)
      case (TYPE_BOOL)
         if (span_word(text, n, i, 'true')) then
            call prefix_bool(msg, cur, root, pf%off, .true., pf%def_bool, err)
            i = i + 4
         else if (span_word(text, n, i, 'false')) then
            call prefix_bool(msg, cur, root, pf%off, .false., pf%def_bool, err)
            i = i + 5
         else
            return
         end if
         ok = err == CAPNP_OK
      case (TYPE_INT64)
         ! Unquoted JSON numbers are doubles. A quoted token is an integer.
         if (iachar(text(i:i)) /= ichar('"')) return
         if (.not. span_quote(text, n, i, a, b)) return
         fn = 0
         if (b >= a) fn = b - a + 1
         if (fn > len(tok)) return
         if (fn > 0) then
            tok = ' '
            tok(1:fn) = text(a:b)
            call kj_parse_i64(tok(1:fn), iv, err)
         else
            call kj_parse_i64('', iv, err)
         end if
         if (err /= CAPNP_OK) then
            err = CAPNP_OK
            return
         end if
         call prefix_i64(msg, cur, root, pf%off*8_int64, iv, pf%def_i64, err)
         ok = err == CAPNP_OK
      case (TYPE_FLOAT64)
         a = i
         if (.not. span_number(text, n, i)) return
         fn = i - a
         if (fn < 1 .or. fn > len(tok)) return
         ! capnp_parse_f64 takes this local buffer.
         ! It consumes the whole argument, so the argument length is the token.
         tok = ' '
         tok(1:fn) = text(a:a + fn - 1)
         call capnp_parse_f64(tok(1:fn), fv, err)
         if (err /= CAPNP_OK) then
            err = CAPNP_OK
            return
         end if
         call prefix_f64(msg, cur, root, pf%off*8_int64, fv, pf%def_f64, err)
         ok = err == CAPNP_OK
      case (TYPE_TEXT)
         if (iachar(text(i:i)) /= ichar('"')) return
         if (.not. span_quote(text, n, i, a, b)) return
         ta(fi) = a
         tb(fi) = b
         tseen(fi) = .true.
         ok = .true.
      case (TYPE_LIST)
         if (pf%etw /= TYPE_INT32) return
         if (list_fi /= 0 .and. list_fi /= fi) return
         if (.not. span_i32_list(text, n, i, list_n, smallv, bigv, use_big, &
                                  err)) return
         if (err /= CAPNP_OK) return
         list_fi = fi
         ok = .true.
      end select
   end function span_store

   !> Pointers land in schema order, so the bytes match capnp 1.4.0.
   subroutine span_emit(msg, cur, schema, idx, text, root, nf, tseen, ta, tb, &
                         list_fi, list_n, smallv, bigv, use_big, err)
      type(capnp_message_t), intent(inout) :: msg
      type(prefix_t), intent(inout) :: cur
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx, nf, list_fi, list_n
      character(len=*), intent(in) :: text
      type(capnp_ptr_t), intent(in) :: root
      logical, intent(in) :: tseen(256), use_big
      integer, intent(in) :: ta(256), tb(256)
      integer(int32), intent(in) :: smallv(0:31)
      integer(int32), allocatable, intent(in) :: bigv(:)
      integer, intent(out) :: err
      integer :: k
      err = CAPNP_OK
      do k = 1, nf
         associate (pf => schema%field_plan%nodes(idx)%fields(k))
         if (pf%tw == TYPE_TEXT .and. tseen(k)) then
            if (tb(k) < ta(k)) then
               call prefix_text(msg, cur, root, int(pf%off), '', err)
            else
               call prefix_text(msg, cur, root, int(pf%off), text(ta(k):tb(k)), err)
            end if
            if (err /= CAPNP_OK) return
         else if (pf%tw == TYPE_LIST .and. k == list_fi) then
            if (list_n <= 0) then
               call prefix_i32_list(msg, cur, root, int(pf%off), 0_int64, smallv, err, &
                                    root%seg)
            else if (use_big) then
               call prefix_i32_list(msg, cur, root, int(pf%off), int(list_n, int64), &
                                    bigv, err, root%seg)
            else
               call prefix_i32_list(msg, cur, root, int(pf%off), int(list_n, int64), &
                                    smallv(0:list_n - 1), err, root%seg)
            end if
            if (err /= CAPNP_OK) return
         end if
         end associate
      end do
   end subroutine span_emit

   logical function span_number(text, n, i) result(ok)
      character(len=*), intent(in) :: text
      integer, intent(in) :: n
      integer, intent(inout) :: i
      integer :: c
      ok = .false.
      if (i > n) return
      c = iachar(text(i:i))
      if (c == ichar('-')) then
         i = i + 1
         if (i > n) return
         c = iachar(text(i:i))
      end if
      if (c < ichar('0') .or. c > ichar('9')) return
      if (c == ichar('0')) then
         i = i + 1
         if (i <= n) then
            c = iachar(text(i:i))
            if (c >= ichar('0') .and. c <= ichar('9')) return
         end if
      else
         do while (i <= n)
            c = iachar(text(i:i))
            if (c < ichar('0') .or. c > ichar('9')) exit
            i = i + 1
         end do
      end if
      if (i <= n) then
         if (iachar(text(i:i)) == ichar('.')) then
            i = i + 1
            if (i > n) return
            c = iachar(text(i:i))
            if (c < ichar('0') .or. c > ichar('9')) return
            do while (i <= n)
               c = iachar(text(i:i))
               if (c < ichar('0') .or. c > ichar('9')) exit
               i = i + 1
            end do
         end if
      end if
      if (i <= n) then
         c = iachar(text(i:i))
         if (c == ichar('e') .or. c == ichar('E')) then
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
         end if
      end if
      ok = .true.
   end function span_number

end module capnp_json

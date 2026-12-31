!> Message reader/builder core: pointer resolution (far chains included),
!> struct/list object handles, primitive field access with default XOR,
!> text/data helpers.
!>
!> Generated from capnp_message.fypp; edit the template, then `pixi run gen`.
!>
!> Handles carry a pointer to their message, so messages must be declared
!> with the `target` attribute by callers (same contract as c-capnproto's
!> `struct capn*` inside `capn_ptr`).
module capnp_message
   use capnp_kinds
   use capnp_endian
   use capnp_pointer
   use capnp_arena, only: capnp_message_t, capnp_segment_t, &
                          capnp_arena_alloc, capnp_arena_alloc_in, capnp_arena_bump, &
                          capnp_arena_take_pad, &
                          capnp_message_table, capnp_seg_len, bump_fast, &
                          capnp_seg_bytes, capnp_seg_view, MAX_SEGMENT_WORDS
   use, intrinsic :: iso_c_binding, only: c_ptr, c_int, c_size_t, c_loc, c_f_pointer, &
                                         c_intptr_t, c_null_ptr, c_associated
   implicit none
   private

   public :: capnp_ptr_t
   public :: capnp_root, capnp_root_why, capnp_root_struct_why, capnp_root_list_why
   public :: capnp_set_root, capnp_getp, capnp_getp_why
   public :: capnp_clear_slot, capnp_read_ptr
   public :: capnp_getp_struct_why, capnp_getp_list_why, capnp_hasp, capnp_hasp_checked, capnp_setp
   public :: capnp_getp_cap
   public :: capnp_new_struct, capnp_new_list, capnp_new_composite_list
   public :: capnp_place_struct, capnp_place_list
   public :: capnp_list_len, capnp_count_fits, capnp_list_getp, capnp_list_get_struct
   public :: capnp_get_text, capnp_set_text, capnp_get_data, capnp_set_data
   public :: capnp_get_bool, capnp_set_bool
   public :: capnp_list_get_bool, capnp_list_set_bool
   public :: capnp_list_get_items_bool, capnp_list_set_items_bool
   public :: capnp_list_get_slice_bool, capnp_list_set_slice_bool
   public :: capnp_copy, capnp_copy_root, capnp_disown, capnp_upgrade
   public :: capnp_get_u64, capnp_set_u64
   public :: capnp_list_set_struct_i32
   public :: capnp_list_get_text, capnp_list_set_text
   public :: capnp_list_get_texts
   public :: capnp_list_set_texts
   public :: capnp_list_set_text_dec, capnp_list_set_text_decs
   public :: capnp_list_get_all_bool, capnp_list_set_all_bool
   public :: capnp_get_data_view, capnp_get_text_view, capnp_text_len
   public :: capnp_total_size, capnp_target_size
   public :: capnp_ptr_kind, capnp_ptr_is_null, capnp_ptr_list_len
   public :: capnp_seg_live
   public :: capnp_list_view_t, capnp_list_view, capnp_view_len
   public :: capnp_struct_cursor_t, capnp_list_open_cursor, capnp_cursor_len, capnp_cursor_struct
   public :: capnp_cursor_get_u64, capnp_cursor_set_u64, capnp_cursor_get_bool, capnp_cursor_set_bool

   !> esize of a struct handle whose bytes are still the wire pointer.
   !> The next read follows that word. -2 is outside the element-size enum.
   integer, parameter :: unread_esize = -2
   !> Which 1.4.0 operation is failing. The sentence is built only then.
   integer, parameter :: bop_size = 1, bop_read = 2, bop_copy = 3
   !> Rows of the 1.4.0 check table. Each row names one layout.c++ site.
   integer, parameter :: ck_far_pad = 2, ck_far_seg = 3
   integer, parameter :: ck_dfar_seg = 4, ck_dfar_kind = 5, ck_struct = 6
   integer, parameter :: ck_list_scalar = 7, ck_list_ptr = 8, ck_list_comp = 9
   integer, parameter :: ck_over = 10, ck_nonstr = 11, ck_unk = 12, ck_cap = 13
   integer, parameter :: ck_want_struct = 14, ck_want_list = 15
   integer, parameter :: ck_bit_struct = 16, ck_struct_bit = 17
   integer, parameter :: ck_need_data = 18, ck_need_ptr = 19
   integer, parameter :: ck_elem_bits = 20, ck_elem_ptrs = 21
   integer, parameter :: ck_no_root = 22, ck_trav = 23, ck_unexp_far = 24
   !> Recursive size and copy run through this depth. 1024 is the deepest
   !> nest the recursive walk finishes with no heap. A pointer already at
   !> this depth continues on the iterative walk, whose fixed stack holds
   !> the same number of resume frames. The heap is only for a nest past
   !> both of those.
   integer, parameter :: fast_depth = 1024

   character(len=*), parameter :: dig2s = &
      '00010203040506070809101112131415161718192021222324252627282930313233343536373839' // &
      '40414243444546474849505152535455565758596061626364656667686970717273747576777879' // &
      '8081828384858687888990919293949596979899'

   !> Little-endian ASCII pairs for 00..99.
   integer(int16), parameter :: dec_dig2(0:99) = int([ &
      int(z'3030'), int(z'3130'), int(z'3230'), int(z'3330'), int(z'3430'), &
      int(z'3530'), int(z'3630'), int(z'3730'), int(z'3830'), int(z'3930'), &
      int(z'3031'), int(z'3131'), int(z'3231'), int(z'3331'), int(z'3431'), &
      int(z'3531'), int(z'3631'), int(z'3731'), int(z'3831'), int(z'3931'), &
      int(z'3032'), int(z'3132'), int(z'3232'), int(z'3332'), int(z'3432'), &
      int(z'3532'), int(z'3632'), int(z'3732'), int(z'3832'), int(z'3932'), &
      int(z'3033'), int(z'3133'), int(z'3233'), int(z'3333'), int(z'3433'), &
      int(z'3533'), int(z'3633'), int(z'3733'), int(z'3833'), int(z'3933'), &
      int(z'3034'), int(z'3134'), int(z'3234'), int(z'3334'), int(z'3434'), &
      int(z'3534'), int(z'3634'), int(z'3734'), int(z'3834'), int(z'3934'), &
      int(z'3035'), int(z'3135'), int(z'3235'), int(z'3335'), int(z'3435'), &
      int(z'3535'), int(z'3635'), int(z'3735'), int(z'3835'), int(z'3935'), &
      int(z'3036'), int(z'3136'), int(z'3236'), int(z'3336'), int(z'3436'), &
      int(z'3536'), int(z'3636'), int(z'3736'), int(z'3836'), int(z'3936'), &
      int(z'3037'), int(z'3137'), int(z'3237'), int(z'3337'), int(z'3437'), &
      int(z'3537'), int(z'3637'), int(z'3737'), int(z'3837'), int(z'3937'), &
      int(z'3038'), int(z'3138'), int(z'3238'), int(z'3338'), int(z'3438'), &
      int(z'3538'), int(z'3638'), int(z'3738'), int(z'3838'), int(z'3938'), &
      int(z'3039'), int(z'3139'), int(z'3239'), int(z'3339'), int(z'3439'), &
      int(z'3539'), int(z'3639'), int(z'3739'), int(z'3839'), int(z'3939')], int16)
   !> 10**k for k = 1..18. 10**19 does not fit in int64.
   integer(int64), parameter :: dec_pow10(18) = [ &
      10_int64, 100_int64, 1000_int64, 10000_int64, 100000_int64, &
      1000000_int64, 10000000_int64, 100000000_int64, 1000000000_int64, &
      10000000000_int64, 100000000000_int64, 1000000000000_int64, &
      10000000000000_int64, 100000000000000_int64, 1000000000000000_int64, &
      10000000000000000_int64, 100000000000000000_int64, &
      1000000000000000000_int64]



   interface
      subroutine capnp_memcpy(dst, src, n) bind(c, name="memcpy")
         import :: c_ptr, c_size_t
         type(c_ptr), value :: dst, src
         integer(c_size_t), value :: n
      end subroutine capnp_memcpy
      subroutine capnp_memset(dst, c, n) bind(c, name="memset")
         import :: c_ptr, c_int, c_size_t
         type(c_ptr), value :: dst
         integer(c_int), value :: c
         integer(c_size_t), value :: n
      end subroutine capnp_memset
   end interface

   !> Nesting failures. totalSize is layout.c++:786. copyPointer is 1979.
   !> readStructPointer is 2186. readListPointer is 2277.
   !> A successful size or copy does not allocate them.
   character(len=*), parameter :: short_nest_text = &
      "expected nestingLimit > 0 [0 > 0]; Message is too deeply-nested."
   character(len=*), parameter :: long_nest_text = &
      "expected nestingLimit > 0 [0 > 0]; Message is too deeply-nested " // &
      "or contains cycles.  See capnp::ReaderOptions."
   !> message.c++:99-102. No segment, or a segment shorter than one word.
   character(len=*), parameter :: no_root_text = &
      "expected segment != nullptr && " // &
      "segment->checkObject(segment->getStartPtr(), ONE * WORDS); " // &
      "Message did not contain a root pointer."
   !> Paragraph Cap'n Proto 1.4.0 appends to an out-of-bounds pointer.
   character(len=*), parameter :: bounds_paragraph = &
      " This usually indicates that the input data was corrupted, " // &
      "used a different encoding than specified (e.g. packed vs. " // &
      "non-packed), or was not a Cap'n Proto message to begin with. " // &
      "Note that this error is NOT due to a schema mismatch; the input " // &
      "is invalid regardless of schema."
   public :: capnp_get_i8, capnp_set_i8
   public :: capnp_list_get_i8, capnp_list_set_i8
   public :: capnp_list_get_all_i8, capnp_list_set_all_i8
   public :: capnp_list_get_items_i8, capnp_list_set_items_i8
   public :: capnp_list_get_slice_i8, capnp_list_set_slice_i8
   public :: capnp_get_i16, capnp_set_i16
   public :: capnp_list_get_i16, capnp_list_set_i16
   public :: capnp_list_get_all_i16, capnp_list_set_all_i16
   public :: capnp_list_get_items_i16, capnp_list_set_items_i16
   public :: capnp_list_get_slice_i16, capnp_list_set_slice_i16
   public :: capnp_get_i32, capnp_set_i32
   public :: capnp_list_get_i32, capnp_list_set_i32
   public :: capnp_list_get_all_i32, capnp_list_set_all_i32
   public :: capnp_list_get_items_i32, capnp_list_set_items_i32
   public :: capnp_list_get_slice_i32, capnp_list_set_slice_i32
   public :: capnp_get_i64, capnp_set_i64
   public :: capnp_list_get_i64, capnp_list_set_i64
   public :: capnp_list_get_all_i64, capnp_list_set_all_i64
   public :: capnp_list_get_items_i64, capnp_list_set_items_i64
   public :: capnp_list_get_slice_i64, capnp_list_set_slice_i64
   public :: capnp_get_u8, capnp_set_u8
   public :: capnp_get_u16, capnp_set_u16
   public :: capnp_get_u32, capnp_set_u32
   public :: capnp_get_f32, capnp_set_f32
   public :: capnp_list_get_f32, capnp_list_set_f32
   public :: capnp_list_get_items_f32, capnp_list_set_items_f32
   public :: capnp_list_get_slice_f32, capnp_list_set_slice_f32
   public :: capnp_get_f64, capnp_set_f64
   public :: capnp_list_get_f64, capnp_list_set_f64
   public :: capnp_list_get_items_f64, capnp_list_set_items_f64
   public :: capnp_list_get_slice_f64, capnp_list_set_slice_f64
   public :: capnp_view_get_i8, capnp_view_set_i8
   public :: capnp_view_get_i16, capnp_view_set_i16
   public :: capnp_view_get_i32, capnp_view_set_i32
   public :: capnp_view_get_i64, capnp_view_set_i64
   public :: capnp_view_get_f32, capnp_view_set_f32
   public :: capnp_view_get_f64, capnp_view_set_f64
   public :: capnp_cursor_get_i8, capnp_cursor_set_i8
   public :: capnp_cursor_get_i16, capnp_cursor_set_i16
   public :: capnp_cursor_get_i32, capnp_cursor_set_i32
   public :: capnp_cursor_get_i64, capnp_cursor_set_i64
   public :: capnp_cursor_get_u8, capnp_cursor_set_u8
   public :: capnp_cursor_get_u16, capnp_cursor_set_u16
   public :: capnp_cursor_get_u32, capnp_cursor_set_u32
   public :: capnp_cursor_get_f32, capnp_cursor_set_f32
   public :: capnp_cursor_get_f64, capnp_cursor_set_f64

   !> Arms of a list view. view_none always takes the checked call.
   integer, parameter :: view_none = 0, view_bump = 1, view_loose = 2
   integer, parameter :: view_raw = 3, view_pool = 4
   !> Cursor arm for a field outside the element's data section.
   integer, parameter :: cursor_field = 5

   !> Resolved object handle; value type, cheap to copy. For composite lists
   !> off points past the tag word and dwords/pwords hold the element sizes.
   !> dbits >= 0 marks a synthetic struct view over a primitive list element
   !> (schema-evolution upgrade); reads beyond dbits yield defaults and
   !> writes beyond it are bounds errors.
   !> depth is the nesting level at which this handle was resolved (root = 0);
   !> subsequent getp/list pointer walks use depth+1 against msg%depth_limit.
   type :: capnp_ptr_t
      integer :: kind = CAPNP_PK_NULL
      integer :: seg = 0
      integer(int64) :: off = 0_int64
      integer :: dwords = 0
      integer :: pwords = 0
      integer :: esize = -1
      integer(int64) :: nelem = 0_int64
      integer(int64) :: capidx = 0_int64
      !> Schema node id when the type is known: a struct's id, the element
      !> id of a struct list, or the interface id of a capability. 0 means
      !> the handle was not stamped, so callers cannot check identity.
      integer(int64) :: schema_id = 0_int64
      integer(int64) :: dbits = -1_int64
      integer :: depth = 0
      !> Reader views of schema defaults. Writers refuse these so a
      !> default shared with the schema cannot be mutated.
      logical :: frozen = .false.
      type(capnp_message_t), pointer :: msg => null()
      !> Message live_gen at the bind. Reinit advances the message, so a
      !> later allocation at the same offset does not revive this handle.
      integer :: live_gen = 0
   end type capnp_ptr_t

   !> Primitive list opened once by capnp_list_view. Each get and set checks
   !> the index, the element width, the message generation, and the storage
   !> it read before; a call that fails a check runs capnp_list_get_<T> or
   !> capnp_list_set_<T> on the stored handle.
   type :: capnp_list_view_t
      private
      type(capnp_ptr_t) :: h
      logical :: open = .false.
      !> The list's element size when a direct arm applies, else -1.
      integer :: esz = -1
      integer :: arm = 0
      integer(int64) :: n = -1_int64
      !> Byte offset one past the list's word-rounded end.
      integer(int64) :: lim = 0_int64
      !> Segment bytes of a caller view, as capnp_seg_view gave them.
      type(c_ptr) :: raw = c_null_ptr
      integer(int8), pointer :: bytes(:) => null()
   end type capnp_list_view_t

   !> Struct list opened once by capnp_list_open_cursor. Each field get and
   !> set checks the index, the field range, the message generation, and the
   !> storage it read before; a call that fails a check runs
   !> capnp_list_get_struct and capnp_get_<T> or capnp_set_<T>.
   type :: capnp_struct_cursor_t
      private
      type(capnp_ptr_t) :: h
      logical :: open = .false.
      integer :: arm = 0
      integer(int64) :: n = -1_int64
      !> Element stride and data-section size in bytes.
      integer(int64) :: stride = 0_int64
      integer(int64) :: dbytes = 0_int64
      !> Byte offset one past the last element.
      integer(int64) :: lim = 0_int64
   end type capnp_struct_cursor_t

#if defined(__flang__)
   !> Copy the handle fields and the message pointer. Intrinsic assignment
   !> on flang follows that pointer and assigns the message, which walks
   !> the same handle again.
   interface assignment(=)
      module procedure assign_capnp_ptr
   end interface assignment(=)
   public :: assignment(=)
#endif


   !> Integer context for one failure sentence. The public entry owns the
   !> record. A recursive walk holds a pointer to that record and sets
   !> these fields. The public entry is the only place that builds text.
   type :: mark_t
      integer :: op = 0
      integer :: site = 0
      integer(int64) :: a = 0_int64
      integer(int64) :: b = 0_int64
   end type mark_t

   !> Deep-walk helpers. size_walk_struct, size_one_slot, and copy_one_slot
   !> hold a pointer handle. size_far_plain, size_dfar_plain, and
   !> copy_far_struct_slot hold none. Those three carried the same noinline
   !> attribute, so they moved with the handles. The bodies are submodule
   !> procedures, which keeps these frames out of size_struct_rec and
   !> copy_struct_rec.
   interface
      module recursive subroutine size_walk_struct(msg, seg, off, dw, pw, depth, words, err, note, &
                                  budget)
         type(capnp_message_t), intent(inout), target :: msg
         integer, intent(in) :: seg, dw, pw, depth
         integer(int64), intent(in) :: off
         integer(int64), intent(inout) :: words
         integer, intent(out) :: err
         type(mark_t), pointer, optional :: note
         logical, intent(in), optional :: budget
      end subroutine size_walk_struct

      module recursive subroutine size_one_slot(msg, seg, off, dw, pw, depth, slot_i, words, err, &
                               note, budget)
         type(capnp_message_t), intent(inout), target :: msg
         integer, intent(in) :: seg, dw, pw, depth, slot_i
         integer(int64), intent(in) :: off
         integer(int64), intent(inout) :: words
         integer, intent(out) :: err
         type(mark_t), pointer, optional :: note
         logical, intent(in), optional :: budget
      end subroutine size_one_slot

      module function size_far_plain(msg, w, depth, words, err, note, budget, &
                              oseg, oat, odw, opw) result(took)
         type(capnp_message_t), intent(inout), target :: msg
         integer(int64), intent(in) :: w
         integer, intent(in) :: depth
         integer(int64), intent(inout) :: words
         integer, intent(out) :: err
         type(mark_t), pointer, optional :: note
         logical, intent(in), optional :: budget
         integer, intent(out) :: oseg, odw, opw
         integer(int64), intent(out) :: oat
         logical :: took
      end function size_far_plain

      module function size_dfar_plain(msg, w, depth, words, err, note, budget, &
                              oseg, oat, odw, opw) result(took)
         type(capnp_message_t), intent(inout), target :: msg
         integer(int64), intent(in) :: w
         integer, intent(in) :: depth
         integer(int64), intent(inout) :: words
         integer, intent(out) :: err
         type(mark_t), pointer, optional :: note
         logical, intent(in), optional :: budget
         integer, intent(out) :: oseg, odw, opw
         integer(int64), intent(out) :: oat
         logical :: took
      end function size_dfar_plain

      module recursive subroutine copy_one_slot(msg, srcmsg, sseg, soff, sdw, spw, dseg, doff, &
                               slot_i, depth, err, caps, src_ncaps, note)
         type(capnp_message_t), intent(inout), target :: msg, srcmsg
         integer, intent(in) :: sseg, sdw, spw, dseg, slot_i, depth
         integer(int64), intent(in) :: soff, doff
         integer, intent(out) :: err
         type(mark_t), pointer, optional :: note
         integer(int64), allocatable, intent(inout), optional :: caps(:)
         integer(int64), intent(in), optional :: src_ncaps
      end subroutine copy_one_slot

      module function copy_far_struct_slot(msg, srcmsg, dst, slot_i, w, depth, err, &
                                   oseg, oat, odw, opw, made) result(took)
         type(capnp_message_t), intent(inout), target :: msg, srcmsg
         type(capnp_ptr_t), intent(in) :: dst
         integer, intent(in) :: slot_i, depth
         integer(int64), intent(in) :: w
         integer, intent(out) :: err
         integer, intent(out) :: oseg, odw, opw
         integer(int64), intent(out) :: oat
         type(capnp_ptr_t), intent(inout) :: made
         logical :: took
      end function copy_far_struct_slot
   end interface

   interface
      module recursive subroutine capnp_list_get_slice_i8 (p, offset, count, arr, err)
         type(capnp_ptr_t), intent(in) :: p
         integer(int64), intent(in) :: offset, count
         integer(int8), intent(inout), target :: arr(0:)
         integer, intent(out) :: err
      end subroutine capnp_list_get_slice_i8

      module recursive subroutine capnp_list_set_slice_i8 (p, offset, count, arr, err)
         type(capnp_ptr_t), intent(in) :: p
         integer(int64), intent(in) :: offset, count
         integer(int8), intent(in), target :: arr(0:)
         integer, intent(out) :: err
      end subroutine capnp_list_set_slice_i8

      module recursive subroutine capnp_list_get_items_i8 (p, arr, err)
         type(capnp_ptr_t), intent(in) :: p
         integer(int8), intent(inout), target :: arr(0:)
         integer, intent(out) :: err
      end subroutine capnp_list_get_items_i8

      module recursive subroutine capnp_list_set_items_i8 (p, arr, err)
         type(capnp_ptr_t), intent(in) :: p
         integer(int8), intent(in), target :: arr(0:)
         integer, intent(out) :: err
      end subroutine capnp_list_set_items_i8
      module recursive subroutine capnp_list_get_slice_i16 (p, offset, count, arr, err)
         type(capnp_ptr_t), intent(in) :: p
         integer(int64), intent(in) :: offset, count
         integer(int16), intent(inout), target :: arr(0:)
         integer, intent(out) :: err
      end subroutine capnp_list_get_slice_i16

      module recursive subroutine capnp_list_set_slice_i16 (p, offset, count, arr, err)
         type(capnp_ptr_t), intent(in) :: p
         integer(int64), intent(in) :: offset, count
         integer(int16), intent(in), target :: arr(0:)
         integer, intent(out) :: err
      end subroutine capnp_list_set_slice_i16

      module recursive subroutine capnp_list_get_items_i16 (p, arr, err)
         type(capnp_ptr_t), intent(in) :: p
         integer(int16), intent(inout), target :: arr(0:)
         integer, intent(out) :: err
      end subroutine capnp_list_get_items_i16

      module recursive subroutine capnp_list_set_items_i16 (p, arr, err)
         type(capnp_ptr_t), intent(in) :: p
         integer(int16), intent(in), target :: arr(0:)
         integer, intent(out) :: err
      end subroutine capnp_list_set_items_i16
      module recursive subroutine capnp_list_get_slice_i32 (p, offset, count, arr, err)
         type(capnp_ptr_t), intent(in) :: p
         integer(int64), intent(in) :: offset, count
         integer(int32), intent(inout), target :: arr(0:)
         integer, intent(out) :: err
      end subroutine capnp_list_get_slice_i32

      module recursive subroutine capnp_list_set_slice_i32 (p, offset, count, arr, err)
         type(capnp_ptr_t), intent(in) :: p
         integer(int64), intent(in) :: offset, count
         integer(int32), intent(in), target :: arr(0:)
         integer, intent(out) :: err
      end subroutine capnp_list_set_slice_i32

      module recursive subroutine capnp_list_get_items_i32 (p, arr, err)
         type(capnp_ptr_t), intent(in) :: p
         integer(int32), intent(inout), target :: arr(0:)
         integer, intent(out) :: err
      end subroutine capnp_list_get_items_i32

      module recursive subroutine capnp_list_set_items_i32 (p, arr, err)
         type(capnp_ptr_t), intent(in) :: p
         integer(int32), intent(in), target :: arr(0:)
         integer, intent(out) :: err
      end subroutine capnp_list_set_items_i32
      module recursive subroutine capnp_list_get_slice_i64 (p, offset, count, arr, err)
         type(capnp_ptr_t), intent(in) :: p
         integer(int64), intent(in) :: offset, count
         integer(int64), intent(inout), target :: arr(0:)
         integer, intent(out) :: err
      end subroutine capnp_list_get_slice_i64

      module recursive subroutine capnp_list_set_slice_i64 (p, offset, count, arr, err)
         type(capnp_ptr_t), intent(in) :: p
         integer(int64), intent(in) :: offset, count
         integer(int64), intent(in), target :: arr(0:)
         integer, intent(out) :: err
      end subroutine capnp_list_set_slice_i64

      module recursive subroutine capnp_list_get_items_i64 (p, arr, err)
         type(capnp_ptr_t), intent(in) :: p
         integer(int64), intent(inout), target :: arr(0:)
         integer, intent(out) :: err
      end subroutine capnp_list_get_items_i64

      module recursive subroutine capnp_list_set_items_i64 (p, arr, err)
         type(capnp_ptr_t), intent(in) :: p
         integer(int64), intent(in), target :: arr(0:)
         integer, intent(out) :: err
      end subroutine capnp_list_set_items_i64
      module recursive subroutine capnp_list_get_slice_f32 (p, offset, count, arr, err)
         type(capnp_ptr_t), intent(in) :: p
         integer(int64), intent(in) :: offset, count
         real(real32), intent(inout), target :: arr(0:)
         integer, intent(out) :: err
      end subroutine capnp_list_get_slice_f32

      module recursive subroutine capnp_list_set_slice_f32 (p, offset, count, arr, err)
         type(capnp_ptr_t), intent(in) :: p
         integer(int64), intent(in) :: offset, count
         real(real32), intent(in), target :: arr(0:)
         integer, intent(out) :: err
      end subroutine capnp_list_set_slice_f32

      module recursive subroutine capnp_list_get_items_f32 (p, arr, err)
         type(capnp_ptr_t), intent(in) :: p
         real(real32), intent(inout), target :: arr(0:)
         integer, intent(out) :: err
      end subroutine capnp_list_get_items_f32

      module recursive subroutine capnp_list_set_items_f32 (p, arr, err)
         type(capnp_ptr_t), intent(in) :: p
         real(real32), intent(in), target :: arr(0:)
         integer, intent(out) :: err
      end subroutine capnp_list_set_items_f32
      module recursive subroutine capnp_list_get_slice_f64 (p, offset, count, arr, err)
         type(capnp_ptr_t), intent(in) :: p
         integer(int64), intent(in) :: offset, count
         real(real64), intent(inout), target :: arr(0:)
         integer, intent(out) :: err
      end subroutine capnp_list_get_slice_f64

      module recursive subroutine capnp_list_set_slice_f64 (p, offset, count, arr, err)
         type(capnp_ptr_t), intent(in) :: p
         integer(int64), intent(in) :: offset, count
         real(real64), intent(in), target :: arr(0:)
         integer, intent(out) :: err
      end subroutine capnp_list_set_slice_f64

      module recursive subroutine capnp_list_get_items_f64 (p, arr, err)
         type(capnp_ptr_t), intent(in) :: p
         real(real64), intent(inout), target :: arr(0:)
         integer, intent(out) :: err
      end subroutine capnp_list_get_items_f64

      module recursive subroutine capnp_list_set_items_f64 (p, arr, err)
         type(capnp_ptr_t), intent(in) :: p
         real(real64), intent(in), target :: arr(0:)
         integer, intent(out) :: err
      end subroutine capnp_list_set_items_f64
      module recursive subroutine capnp_list_get_slice_bool(p, offset, count, arr, err)
         type(capnp_ptr_t), intent(in) :: p
         integer(int64), intent(in) :: offset, count
         logical, intent(inout) :: arr(0:)
         integer, intent(out) :: err
      end subroutine capnp_list_get_slice_bool

      module recursive subroutine capnp_list_set_slice_bool(p, offset, count, arr, err)
         type(capnp_ptr_t), intent(in) :: p
         integer(int64), intent(in) :: offset, count
         logical, intent(in) :: arr(0:)
         integer, intent(out) :: err
      end subroutine capnp_list_set_slice_bool

      module recursive subroutine capnp_list_get_items_bool(p, arr, err)
         type(capnp_ptr_t), intent(in) :: p
         logical, intent(inout) :: arr(0:)
         integer, intent(out) :: err
      end subroutine capnp_list_get_items_bool

      module recursive subroutine capnp_list_set_items_bool(p, arr, err)
         type(capnp_ptr_t), intent(in) :: p
         logical, intent(in) :: arr(0:)
         integer, intent(out) :: err
      end subroutine capnp_list_set_items_bool
   end interface

   ! bind(C) in the submodule needs this interface in the ancestor module.
   interface
      module subroutine capnp_list_copy_tail() bind(C)
      end subroutine capnp_list_copy_tail
   end interface


contains

#if defined(__flang__)
   !> Handle assignment copies the message pointer and does not walk it.
   subroutine assign_capnp_ptr(dst, src)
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
   end subroutine assign_capnp_ptr
#endif

   ! ------------------------------------------------------------------
   ! Pointer resolution
   ! ------------------------------------------------------------------

   !> Copy text into dest. A failed allocation leaves the allocation error.
   subroutine place(dest, text, err)
      character(len=:), allocatable, intent(out) :: dest
      character(len=*), intent(in) :: text
      integer, intent(inout) :: err
      integer :: stat, n
      n = len(text)
      allocate (character(len=n) :: dest, stat=stat)
      if (stat /= 0 .or. .not. allocated(dest)) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      if (n > 0) dest(1:n) = text(1:n)
   end subroutine place

   !> Append pieces into dest. A failed allocation leaves the allocation error.
   subroutine place_cat(dest, err, p1, p2, p3, p4, p5, p6, p7)
      character(len=:), allocatable, intent(out) :: dest
      integer, intent(inout) :: err
      character(len=*), intent(in) :: p1
      character(len=*), intent(in), optional :: p2, p3, p4, p5, p6, p7
      integer :: stat, n, pos
      n = len(p1)
      if (present(p2)) n = n + len(p2)
      if (present(p3)) n = n + len(p3)
      if (present(p4)) n = n + len(p4)
      if (present(p5)) n = n + len(p5)
      if (present(p6)) n = n + len(p6)
      if (present(p7)) n = n + len(p7)
      allocate (character(len=n) :: dest, stat=stat)
      if (stat /= 0 .or. .not. allocated(dest)) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      pos = 1
      call place_at(dest, pos, p1)
      if (present(p2)) call place_at(dest, pos, p2)
      if (present(p3)) call place_at(dest, pos, p3)
      if (present(p4)) call place_at(dest, pos, p4)
      if (present(p5)) call place_at(dest, pos, p5)
      if (present(p6)) call place_at(dest, pos, p6)
      if (present(p7)) call place_at(dest, pos, p7)
   end subroutine place_cat

   subroutine place_at(dest, pos, piece)
      character(len=*), intent(inout) :: dest
      integer, intent(inout) :: pos
      character(len=*), intent(in) :: piece
      integer :: n
      n = len(piece)
      if (n < 1) return
      dest(pos:pos + n - 1) = piece
      pos = pos + n
   end subroutine place_at

   !> Append one capability index. A failed allocation leaves the allocation error.
   subroutine append_cap(caps, idx, err)
      integer(int64), allocatable, intent(inout) :: caps(:)
      integer(int64), intent(in) :: idx
      integer, intent(inout) :: err
      integer(int64), allocatable :: grown(:)
      integer :: stat, n
      n = 0
      if (allocated(caps)) n = size(caps)
      ! move_alloc of an integer array can fault when its own allocation fails.
      if (n == 0) then
         if (allocated(caps)) deallocate (caps)
         allocate (caps(1), stat=stat)
         if (stat /= 0 .or. .not. allocated(caps)) then
            err = CAPNP_ERR_ALLOC
            return
         end if
         caps(1) = idx
         return
      end if
      allocate (grown(n + 1), stat=stat)
      if (stat /= 0 .or. .not. allocated(grown)) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      grown(1:n) = caps
      grown(n + 1) = idx
      deallocate (caps)
      allocate (caps(n + 1), stat=stat)
      if (stat /= 0 .or. .not. allocated(caps)) then
         allocate (caps(n), stat=stat)
         if (stat == 0 .and. allocated(caps)) caps(1:n) = grown(1:n)
         err = CAPNP_ERR_ALLOC
         return
      end if
      caps(1:n + 1) = grown(1:n + 1)
   end subroutine append_cap

   !> Decimal text of a non-negative integer, for a comparison bracket.
   !> A non-negative int64 has at most 19 digits. The local buffer holds
   !> that text. The result string is the only allocation, and a failed
   !> allocation returns the allocation error.
   subroutine dec_put(n, s, err)
      integer(int64), intent(in) :: n
      character(len=:), allocatable, intent(out) :: s
      integer, intent(inout) :: err
      !> A non-negative int64 has at most 19 digits.
      character(len=19) :: buf
      integer :: stat, nch, pos
      integer(int64) :: v
      buf(1:1) = '0'
      nch = 1
      if (n > 0_int64) then
         v = n
         pos = 19
         do while (v > 0_int64)
            buf(pos:pos) = achar(ichar('0') + int(mod(v, 10_int64)))
            v = v/10_int64
            pos = pos - 1
         end do
         nch = 19 - pos
         buf(1:nch) = buf(pos + 1:19)
      end if
      allocate (character(len=nch) :: s, stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      s(1:nch) = buf(1:nch)
   end subroutine dec_put

   !> One row of the 1.4.0 check table. `a` and `b` fill the comparison bracket.
   !> Depth failures store short_nest_text or long_nest_text.
   !> Traversal and a marked site take their sentence from this procedure.
   !> A null word and an accepted capability are successes and have no row.
   subroutine check_row(op, site, a, b, err, text)
      integer, intent(in) :: op, site
      integer(int64), intent(in) :: a, b
      integer, intent(inout) :: err
      character(len=:), allocatable, intent(out) :: text
      character(len=:), allocatable :: expr, sent, bracket, numa, numb, joined
      logical :: detail, bare
      integer :: stat, j
      call place(expr, "", err)
      call place(sent, "", err)
      call place(bracket, "", err)
      detail = .false.
      bare = .false.
      select case (site)
      case (ck_far_pad)
         ! layout.c++:587 followFars. Copy uses this same segment wording.
         call place(expr, "boundsCheck(segment, ptr, padWords)", err)
         call place(sent, "Message contains out-of-bounds far pointer.", err)
         detail = .true.
      case (ck_far_seg)
         ! layout.c++:580
         call place(expr, "segment != nullptr", err)
         call place(bracket, "0 != nullptr", err)
         call place(sent, "Message contains far pointer to unknown segment.", err)
      case (ck_dfar_seg)
         ! layout.c++:606
         call place(expr, "newSegment != nullptr", err)
         call place(bracket, "0 != nullptr", err)
         call place(sent, "Message contains double-far pointer to unknown segment.", err)
      case (ck_dfar_kind)
         ! layout.c++:610. `a` is the pad word's kind.
         call place(expr, "pad->kind() == WirePointer::FAR", err)
         call dec_put(a, numa, err)
         if (.not. allocated(numa)) return
         call place_cat(bracket, err, numa, " == 2")
         call place(sent, "Second word of double-far pad must be far pointer.", err)
      case (ck_struct)
         ! layout.c++:800 totalSize, 2204 readStructPointer, 1984 copyPointer.
         if (op == bop_copy) then
            call place(expr, "boundsCheck(srcSegment, ptr, src->structRef.wordSize())", err)
         else
            call place(expr, "boundsCheck(segment, ptr, ref->structRef.wordSize())", err)
         end if
         call place(sent, "Message contained out-of-bounds struct pointer.", err)
         detail = .true.
      case (ck_list_scalar)
         ! layout.c++:827 totalSize totalWords. 2390 read and 2053 copy wordCount.
         if (op == bop_size) then
            call place(expr, "boundsCheck(segment, ptr, totalWords)", err)
            call place(sent, "Message contained out-of-bounds list pointer.", err)
         else if (op == bop_copy) then
            call place(expr, "boundsCheck(srcSegment, ptr, wordCount)", err)
            call place(sent, "Message contains out-of-bounds list pointer.", err)
         else
            call place(expr, "boundsCheck(segment, ptr, wordCount)", err)
            call place(sent, "Message contains out-of-bounds list pointer.", err)
         end if
         detail = .true.
      case (ck_list_ptr)
         ! layout.c++:838 totalSize. Read and copy use wordCount (2390, 2053).
         if (op == bop_size) then
            call place(expr, "boundsCheck(segment, ptr, count * WORDS_PER_POINTER)", err)
            call place(sent, "Message contained out-of-bounds list pointer.", err)
         else if (op == bop_copy) then
            call place(expr, "boundsCheck(srcSegment, ptr, wordCount)", err)
            call place(sent, "Message contains out-of-bounds list pointer.", err)
         else
            call place(expr, "boundsCheck(segment, ptr, wordCount)", err)
            call place(sent, "Message contains out-of-bounds list pointer.", err)
         end if
         detail = .true.
      case (ck_list_comp)
         ! layout.c++:854 totalSize. 2302 read. 2009 copy.
         if (op == bop_size) then
            call place(expr, "boundsCheck(segment, ptr, wordCount + POINTER_SIZE_IN_WORDS)", err)
            call place(sent, "Message contained out-of-bounds list pointer.", err)
         else if (op == bop_copy) then
            call place(expr, "boundsCheck(srcSegment, ptr, wordCount + POINTER_SIZE_IN_WORDS)", err)
            call place(sent, "Message contains out-of-bounds list pointer.", err)
         else
            call place(expr, "boundsCheck(segment, ptr, wordCount + POINTER_SIZE_IN_WORDS)", err)
            call place(sent, "Message contains out-of-bounds list pointer.", err)
         end if
         detail = .true.
      case (ck_over)
         ! layout.c++:870 totalSize appends the bounds paragraph.
         ! 2318 readListPointer and 2025 copyPointer use their own expression
         ! and stop after the sentence. `a` is the element words, `b` the claim.
         if (op == bop_size) then
            call place(expr, "actualSize <= wordCount", err)
            call place(sent, "Struct list pointer's elements overran size.", err)
            detail = .true.
         else if (op == bop_copy) then
            call place(expr, "wordsPerElement * upgradeBound<uint64_t>(elementCount) <= wordCount", err)
            call place(sent, "INLINE_COMPOSITE list's elements overrun its word count.", err)
         else
            call place(expr, "upgradeBound<uint64_t>(size) * wordsPerElement <= wordCount", err)
            call place(sent, "INLINE_COMPOSITE list's elements overrun its word count.", err)
         end if
         call dec_put(a, numa, err)
         if (.not. allocated(numa)) return
         call dec_put(b, numb, err)
         if (.not. allocated(numb)) return
         call place_cat(bracket, err, numa, " <= ", numb)
      case (ck_nonstr)
         ! layout.c++:863 totalSize. 2310 read and 2017 copy share the other sentence.
         ! `a` is the tag kind.
         if (op == bop_size) then
            call place(expr, "elementTag->kind() == WirePointer::STRUCT", err)
            call place(sent, "Don't know how to handle non-STRUCT inline composite.", err)
         else
            call place(expr, "tag->kind() == WirePointer::STRUCT", err)
            call place(sent, "INLINE_COMPOSITE lists of non-STRUCT type are not supported.", err)
         end if
         call dec_put(a, numa, err)
         if (.not. allocated(numa)) return
         call place_cat(bracket, err, numa, " == 0")
      case (ck_unk)
         ! layout.c++:909 totalSize. 2081 copy. 2779 getPointerType.
         if (op == bop_size) then
            bare = .true.
            call place(sent, "Unknown pointer type.", err)
         else if (op == bop_copy) then
            call place(expr, "src->isCapability()", err)
            call place(sent, "Unknown pointer type.", err)
         else
            call place(expr, "ptr->isCapability()", err)
            call place(sent, "unknown pointer type", err)
         end if
      case (ck_cap)
         ! layout.c++:2097 copyPointer. Every caller passes bop_copy.
         bare = .true.
         call place(sent, "Message contained invalid capability pointer.", err)
      case (ck_want_struct)
         ! layout.c++:2198. The source string has no space before "was".
         ! `a` is the wire kind.
         call place(expr, "ref->kind() == WirePointer::STRUCT", err)
         call dec_put(a, numa, err)
         if (.not. allocated(numa)) return
         call place_cat(bracket, err, numa, " == 0")
         call place(sent, "Schema mismatch: Message contains non-struct pointer where &
            &struct pointerwas expected.", err)
      case (ck_want_list)
         ! layout.c++:2289. `a` is the wire kind.
         call place(expr, "ref->kind() == WirePointer::LIST", err)
         call dec_put(a, numa, err)
         if (.not. allocated(numa)) return
         call place_cat(bracket, err, numa, " == 1")
         call place(sent, "Schema mismatch: Message contains non-list pointer where &
            &list pointer was expected.", err)
      case (ck_bit_struct)
         ! layout.c++:2407. KJ_FAIL_REQUIRE, so the sentence stands alone.
         bare = .true.
         call place(sent, "Found bit list where struct list was expected; upgrading &
            &boolean lists to structs is no longer supported.", err)
      case (ck_struct_bit)
         ! layout.c++:2344.
         bare = .true.
         call place(sent, "Found struct list where bit list was expected; upgrading &
            &boolean lists to structs is no longer supported.", err)
      case (ck_need_data)
         ! layout.c++:2355. `a` is the tag data-word count.
         call place(expr, "tag->structRef.dataSize.get() > ZERO * WORDS", err)
         call dec_put(a, numa, err)
         if (.not. allocated(numa)) return
         call place_cat(bracket, err, numa, " > 0")
         call place(sent, "Schema mismatch: Expected a primitive list, but got a &
            &list of pointer-only structs.", err)
      case (ck_need_ptr)
         ! layout.c++:2363. `a` is the tag pointer count.
         call place(expr, "tag->structRef.ptrCount.get() > ZERO * POINTERS", err)
         call dec_put(a, numa, err)
         if (.not. allocated(numa)) return
         call place_cat(bracket, err, numa, " > 0")
         call place(sent, "Schema mismatch: Expected a pointer list, but got a list &
            &of data-only structs.", err)
      case (ck_elem_bits)
         ! layout.c++:2424. `a` is the expected bit count, `b` the wire count.
         call place(expr, "expectedDataBitsPerElement <= dataSize", err)
         call dec_put(a, numa, err)
         if (.not. allocated(numa)) return
         call dec_put(b, numb, err)
         if (.not. allocated(numb)) return
         call place_cat(bracket, err, numa, " <= ", numb)
         call place(sent, "Schema mismatch: Message contained list with incompatible &
            &element type.", err)
      case (ck_elem_ptrs)
         ! layout.c++:2428.
         call place(expr, "expectedPointersPerElement <= pointerCount", err)
         call dec_put(a, numa, err)
         if (.not. allocated(numa)) return
         call dec_put(b, numb, err)
         if (.not. allocated(numb)) return
         call place_cat(bracket, err, numa, " <= ", numb)
         call place(sent, "Schema mismatch: Message contained list with incompatible &
            &element type.", err)
      case (ck_no_root)
         ! message.c++:99
         call place(text, no_root_text, err)
         return
      case (ck_trav)
         ! arena.c++:152. Amplified checks (layout.c++:2033, 2062, 2326, 2399)
         ! call the same limiter, which reports this sentence first.
         bare = .true.
         call place(sent, "Exceeded message traversal limit.  See capnp::ReaderOptions.", err)
      case (ck_unexp_far)
         ! getPointerType (layout.c++:2773) and totalSize (901) and
         ! copyPointer (2076) each have their own sentence.
         bare = .true.
         if (op == bop_read) then
            call place(sent, "far pointer not followed?", err)
         else
            call place(sent, "Unexpected FAR pointer.", err)
         end if
      end select
      if (.not. allocated(expr) .or. .not. allocated(sent) .or. .not. allocated(bracket)) return
      if (detail) then
         if (bare) then
            call place_cat(joined, err, sent, bounds_paragraph)
         else if (len(bracket) > 0) then
            call place_cat(joined, err, "expected ", expr, " [", bracket, "]; ", sent, bounds_paragraph)
         else
            call place_cat(joined, err, "expected ", expr, "; ", sent, bounds_paragraph)
         end if
         if (.not. allocated(joined)) return
         if (allocated(text)) deallocate (text)
         allocate (character(len=len(joined)) :: text, stat=stat)
         if (stat /= 0 .or. .not. allocated(text)) then
            err = CAPNP_ERR_ALLOC
            return
         end if
         do j = 1, len(joined)
            text(j:j) = joined(j:j)
         end do
         return
      end if
      if (bare) then
         call place(text, sent, err)
      else if (len(bracket) > 0) then
         call place_cat(text, err, "expected ", expr, " [", bracket, "]; ", sent)
      else
         call place_cat(text, err, "expected ", expr, "; ", sent)
      end if
   end subroutine check_row

   !> totalSize counts the object in hand, then the child. A builder is not capped. huge(0) stays huge(0).
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function size_blocked(msg, depth) result(blocked)
      type(capnp_message_t), intent(in) :: msg
      integer, intent(in) :: depth
      logical :: blocked
      if (depth >= huge(0)) then
         blocked = .true.
      else if (msg%is_builder) then
         blocked = .false.
      else
         blocked = depth > 0 .and. depth >= msg%depth_limit
      end if
   end function size_blocked

   !> totalSize requires nestingLimit > 0 before the kind switch, including a capability.
   !> A null word has already returned.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function pointer_nest_blocked(msg, depth) result(blocked)
      type(capnp_message_t), intent(in) :: msg
      integer, intent(in) :: depth
      logical :: blocked
      if (depth >= huge(0)) then
         blocked = .true.
      else if (msg%is_builder) then
         blocked = .false.
      else
         blocked = depth >= msg%depth_limit
      end if
   end function pointer_nest_blocked

   !> Place text into dest. A failed allocation leaves the allocation error.
   subroutine store_text(err, dest, text)
      integer, intent(inout) :: err
      character(len=:), allocatable, intent(inout) :: dest
      character(len=*), intent(in) :: text
      integer :: stat, n
      n = len(text)
      if (allocated(dest)) deallocate (dest)
      allocate (character(len=n) :: dest, stat=stat)
      if (stat /= 0 .or. .not. allocated(dest)) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      if (n > 0) dest(1:n) = text(1:n)
   end subroutine store_text

   !> Record the check-table row a failure sentence is built from.
   !> The record belongs to the caller. An absent argument leaves it unchanged.
   subroutine set_mark(note, op, site, a, b)
      type(mark_t), pointer, optional :: note
      integer, intent(in) :: op, site
      integer(int64), intent(in) :: a, b
      if (.not. present(note)) return
      note%op = op
      note%site = site
      note%a = a
      note%b = b
   end subroutine set_mark

   !> Build the caller sentence from an integer status. A depth failure
   !> uses the totalSize wording when nest is 0, and the copy and read
   !> wording for any other nest.
   subroutine write_why(err, note, nest, dest)
      integer, intent(inout) :: err
      type(mark_t), pointer, intent(in) :: note
      integer, intent(in) :: nest
      character(len=:), allocatable, intent(inout) :: dest
      character(len=:), allocatable :: sentence
      integer :: prior
      select case (err)
      case (CAPNP_OK)
         return
      case (CAPNP_ERR_DEPTH)
         if (nest == 0) then
            call store_text(err, dest, short_nest_text)
         else
            call store_text(err, dest, long_nest_text)
         end if
      case (CAPNP_ERR_TRAVERSAL)
         prior = err
         call check_row(bop_read, ck_trav, 0_int64, 0_int64, err, sentence)
         if (err == prior) then
            if (allocated(sentence)) then
               call store_text(err, dest, sentence)
            else
               err = CAPNP_ERR_ALLOC
            end if
         end if
      case default
         if (note%site /= 0) then
            prior = err
            call check_row(note%op, note%site, note%a, note%b, err, sentence)
            if (err == prior) then
               if (allocated(sentence)) then
                  call store_text(err, dest, sentence)
               else
                  err = CAPNP_ERR_ALLOC
               end if
            end if
         end if
      end select
   end subroutine write_why

   !> Nesting check on a struct or list read. The text defaults to the copyPointer wording.
   function depth_exhausted(depth, msg, err) result(yes)
      integer, intent(in) :: depth
      type(capnp_message_t), intent(in) :: msg
      integer, intent(inout) :: err
      logical :: yes
      yes = depth >= msg%depth_limit
      if (.not. yes) return
      err = CAPNP_ERR_DEPTH
   end function depth_exhausted

   !> A near pointer stored in the arena prefix. Far pointers and composite
   !> lists return false so the general resolver handles them. A want_kind
   !> other than the wire kind does too, before the body is charged.
   logical function prefix_near(msg, seg, byte_off, depth, p, err, do_charge, &
                                do_budget, no_nest, want_kind) result(done)
      type(capnp_message_t), intent(inout), target :: msg
      integer, intent(in) :: seg, depth
      integer(int64), intent(in) :: byte_off
      type(capnp_ptr_t), intent(inout) :: p
      integer, intent(inout) :: err
      logical, intent(in) :: do_charge, do_budget, no_nest
      integer, intent(in), optional :: want_kind
      integer(int64) :: w, base, len, need, cnt
      integer :: k, es, sb
      done = .false.
      if (seg /= 1 .or. msg%table_slot /= 3) return
      if (msg%bump_gen == 0_int64 .or. msg%fix_a(1)%bump_at /= msg%bump_gen) return
      if (msg%arena_slot /= 1 .or. .not. allocated(msg%arena_a)) return
      len = msg%bump_len
      if (len < 0_int64) return
      if (byte_off < 0_int64 .or. byte_off + 8_int64 > len) then
         err = CAPNP_ERR_BOUNDS
         done = .true.
         return
      end if
      w = cp_get_i64(msg%arena_a, byte_off)
      if (w == 0_int64) then
         done = .true.
         return
      end if
      k = wp_kind(w)
      if (k == CAPNP_WK_FAR .or. k == CAPNP_WK_CAP) return
      if (k == CAPNP_WK_LIST .and. wp_list_esize(w) == CAPNP_SZ_COMPOSITE) return
      base = byte_off + 8_int64 + int(wp_offset(w), int64)*8_int64
      if (base < 0_int64 .or. base > len) base = len
      if (.not. no_nest) then
         if (depth_exhausted(depth, msg, err)) then
            done = .true.
            return
         end if
      end if
      ! Mismatch: resolve_at applies the typed kind check. The handle stays
      ! null and the body is not charged.
      if (present(want_kind)) then
         if (want_kind /= k) return
      end if
      if (k == CAPNP_WK_STRUCT) then
         need = int(wp_struct_dwords(w) + wp_struct_pwords(w), int64)*8_int64
         if (base + need > len) then
            err = CAPNP_ERR_BOUNDS
            done = .true.
            return
         end if
         if (do_budget) then
            if (.not. charge(msg, need, err)) then
               done = .true.
               return
            end if
         end if
         p%kind = CAPNP_PK_STRUCT
         p%seg = 1
         p%off = base
         p%dwords = wp_struct_dwords(w)
         p%pwords = wp_struct_pwords(w)
         p%depth = depth
         done = .true.
         return
      end if
      if (k /= CAPNP_WK_LIST) return
      es = wp_list_esize(w)
      cnt = wp_list_count(w)
      sb = capnp_list_step_bits(es)
      if (es /= CAPNP_SZ_VOID .and. sb < 0) return
      if (es == CAPNP_SZ_VOID) then
         need = 0_int64
      else
         need = (int(sb, int64)*cnt + 7_int64)/8_int64
      end if
      if (base + need > len) then
         err = CAPNP_ERR_BOUNDS
         done = .true.
         return
      end if
      if (do_budget .and. es /= CAPNP_SZ_VOID) then
         if (.not. charge(msg, (need + 7_int64)/8_int64*8_int64, err)) then
            done = .true.
            return
         end if
      end if
      p%kind = CAPNP_PK_LIST
      p%seg = 1
      p%off = base
      p%esize = es
      p%nelem = cnt
      p%depth = depth
      if (do_charge .and. es == CAPNP_SZ_VOID .and. cnt > 0_int64) then
         if (.not. charge(msg, cnt*8_int64, err)) p%kind = CAPNP_PK_NULL
      end if
      done = .true.
   end function prefix_near

   !> Resolve the word at (seg, byte_off), following far pointers. charged=.false. skips void amplification.
   subroutine resolve_at(msg, seg, byte_off, depth, p, err, charged, note, budget, &
                         far_first, size_text, follow_first, want_kind, &
                         blob)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:), capnp__sb2(:)
      type(capnp_message_t), intent(inout), target :: msg
      integer, intent(in) :: seg
      integer(int64), intent(in) :: byte_off
      integer, intent(in) :: depth
      type(capnp_ptr_t), intent(out) :: p
      integer, intent(out) :: err
      type(mark_t), pointer, optional :: note
      logical, intent(in), optional :: charged
      logical, intent(in), optional :: budget
      logical, intent(in), optional :: far_first, size_text, follow_first
      integer, intent(in), optional :: want_kind
      !> readTextPointer (layout.c++:2445) and readDataPointer (2501) do not
      !> require nestingLimit > 0. blob=.true. is that read.
      logical, intent(in), optional :: blob
      integer(int64) :: w, w0, base, need_bytes, tseg64, pad_off, pad_bytes
      integer(int64) :: slen
      integer :: k, tseg, oseg, bop
      logical :: do_charge, do_budget, nest_before_far, do_size, no_nest, hit

      err = CAPNP_OK
      p%msg => msg
      p%live_gen = msg%live_gen
      do_charge = .true.
      if (present(charged)) do_charge = charged
      do_budget = .true.
      if (present(budget)) do_budget = budget
      no_nest = .false.
      if (present(blob)) no_nest = blob
      ! totalSize (layout.c++:786) nests before followFars and before the kind
      ! switch. readStructPointer (2186) and readListPointer (2277) nest before
      ! followFars. getPointerType (2763) and copyPointer (1971) follow the pad
      ! first. followFars itself is layout.c++:571.
      nest_before_far = .true.
      if (present(far_first)) then
         if (far_first) nest_before_far = .false.
      end if
      if (present(follow_first)) then
         if (follow_first) nest_before_far = .false.
      end if
      ! Copy names srcSegment. totalSize says "contained". A read says "contains".
      ! The sentence is built only after a check fails.
      bop = bop_read
      if (present(far_first)) then
         if (far_first) bop = bop_copy
      end if
      if (present(size_text)) then
         if (size_text) bop = bop_size
      end if
      do_size = bop == bop_size
      ! A near pointer in the arena prefix does not build a segment view.
      if (prefix_near(msg, seg, byte_off, depth, p, err, do_charge, do_budget, &
                      no_nest, want_kind)) return

      if (seg < 1 .or. seg > msg%nsegs) then
         err = CAPNP_ERR_SEGMENT
         return
      end if
      hit = .false.
      if (seg == 1 .and. msg%bump_gen /= 0_int64 .and. msg%bump_cap >= 0_int64 .and. &
          msg%arena_slot == 1 .and. allocated(msg%arena_a)) then
         if (msg%table_slot == 3 .and. msg%fix_a(1)%bump_at == msg%bump_gen) then
            if (byte_off < 0_int64 .or. byte_off + 8_int64 > msg%fix_a(1)%len) then
               err = CAPNP_ERR_BOUNDS
               return
            end if
            w = cp_get_i64(msg%arena_a, byte_off)
            hit = .true.
         else if (msg%table_slot == 1 .and. allocated(msg%slot_a)) then
            if (size(msg%slot_a) >= 1) then
               if (msg%slot_a(1)%bump_at == msg%bump_gen) then
                  if (byte_off < 0_int64 .or. &
                      byte_off + 8_int64 > msg%slot_a(1)%len) then
                     err = CAPNP_ERR_BOUNDS
                     return
                  end if
                  w = cp_get_i64(msg%arena_a, byte_off)
                  hit = .true.
               end if
            end if
         end if
      end if
      if (.not. hit) then
         call capnp_message_table(msg, capnp__s1)
         if (byte_off < 0_int64 .or. byte_off + 8_int64 > capnp__s1(seg)%len) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         call capnp_message_table(msg, capnp__s1)
         call capnp_seg_view(capnp__s1(seg), capnp__sb1, msg)
         w = cp_get_i64(capnp__sb1, byte_off)
      end if
      ! A null pointer returns before the nesting check (layout.c++:2174).
      if (w == 0_int64) return
      ! readCapabilityPointer (layout.c++:2219) does not follow a far pointer.
      if (present(want_kind)) then
         if (want_kind == CAPNP_WK_CAP .and. wp_kind(w) /= CAPNP_WK_CAP) then
            err = CAPNP_ERR_KIND
            return
         end if
      end if

      ! totalSize (layout.c++:786) rejects an exhausted limit before followFars
      ! and before the kind switch. An unknown word and a capability take this
      ! path. A near void list charges zero words. A far void list charges
      ! the landing-pad words before the void return.
      if (do_size .and. .not. no_nest) then
         if (depth_exhausted(depth, msg, err)) return
      end if

      tseg = seg
      if (wp_kind(w) == CAPNP_WK_FAR) then
         ! readStructPointer (layout.c++:2186) and readListPointer (2277) nest
         ! before followFars (571). getPointerType (2763) and copyPointer (1971)
         ! follow the pad first. A zero-length segment is an unknown segment.
         if (nest_before_far .and. .not. do_size .and. .not. no_nest) then
            if (depth_exhausted(depth, msg, err)) return
         end if
         tseg64 = wp_far_seg(w)
         if (tseg64 < 0_int64 .or. tseg64 >= int(msg%nsegs, int64)) then
            err = CAPNP_ERR_SEGMENT
            call set_mark(note, bop, ck_far_seg, 0_int64, 0_int64)
            return
         end if
         tseg = int(tseg64) + 1
         call capnp_message_table(msg, capnp__s1)
         if (capnp__s1(tseg)%len == 0_int64) then
            err = CAPNP_ERR_SEGMENT
            call set_mark(note, bop, ck_far_seg, 0_int64, 0_int64)
            return
         end if
         pad_off = wp_far_off(w)*8_int64
         pad_bytes = merge(16_int64, 8_int64, wp_far_two(w))
         call capnp_message_table(msg, capnp__s1)
         if (pad_off < 0_int64 .or. pad_off + pad_bytes > capnp__s1(tseg)%len) then
            err = CAPNP_ERR_BOUNDS
            call set_mark(note, bop, ck_far_pad, 0_int64, 0_int64)
            return
         end if
         if (do_budget) then
            if (.not. charge(msg, pad_bytes, err)) then
               call set_mark(note, bop_read, ck_trav, 0_int64, 0_int64)
               return
            end if
         end if
         if (.not. wp_far_two(w)) then
            ! Single far: landing pad replaces the pointer without re-checking null.
            call capnp_message_table(msg, capnp__s1)
            call capnp_seg_view(capnp__s1(tseg), capnp__sb2, msg)
            w = cp_get_i64(capnp__sb2, pad_off)
            base = clamp_target(msg, tseg, pad_off + 8_int64 + int(wp_offset(w), int64)*8_int64)
         else
            ! Double far: pad word 0 locates the object, word 1 describes it.
            call capnp_message_table(msg, capnp__s1)
            call capnp_seg_view(capnp__s1(tseg), capnp__sb2, msg)
            w0 = cp_get_i64(capnp__sb2, pad_off)
            call capnp_message_table(msg, capnp__s1)
            call capnp_seg_view(capnp__s1(tseg), capnp__sb2, msg)
            w = cp_get_i64(capnp__sb2, pad_off + 8_int64)
            tseg64 = wp_far_seg(w0)
            if (tseg64 < 0_int64 .or. tseg64 >= int(msg%nsegs, int64)) then
               err = CAPNP_ERR_SEGMENT
               call set_mark(note, bop, ck_dfar_seg, 0_int64, 0_int64)
               return
            end if
            oseg = int(tseg64) + 1
            call capnp_message_table(msg, capnp__s1)
            if (capnp__s1(oseg)%len == 0_int64) then
               err = CAPNP_ERR_SEGMENT
               call set_mark(note, bop, ck_dfar_seg, 0_int64, 0_int64)
               return
            end if
            if (wp_kind(w0) /= CAPNP_WK_FAR) then
               err = CAPNP_ERR_KIND
               call set_mark(note, bop, ck_dfar_kind, int(wp_kind(w0), int64), 0_int64)
               return
            end if
            tseg = oseg
            base = clamp_target(msg, tseg, wp_far_off(w0)*8_int64)
         end if
      else
         base = clamp_target(msg, tseg, byte_off + 8_int64 + int(wp_offset(w), int64)*8_int64)
      end if

      k = wp_kind(w)
      ! A typed struct or list read checks nesting, then the wire kind, then
      ! the body (layout.c++:2186 then 2198, and 2277 then 2289).
      if (present(want_kind)) then
         if (.not. no_nest) then
            if (depth_exhausted(depth, msg, err)) return
         end if
         if (k /= want_kind) then
            if (want_kind == CAPNP_WK_STRUCT) then
               err = CAPNP_ERR_KIND
               call set_mark(note, bop_read, ck_want_struct, int(k, int64), 0_int64)
            else
               err = CAPNP_ERR_KIND
               call set_mark(note, bop_read, ck_want_list, int(k, int64), 0_int64)
            end if
            return
         end if
      end if
      select case (k)
      case (CAPNP_WK_STRUCT)
         if (.not. no_nest) then
            if (depth_exhausted(depth, msg, err)) return
         end if
         need_bytes = int(wp_struct_dwords(w) + wp_struct_pwords(w), int64)*8_int64
         slen = -1_int64
         if (tseg == 1 .and. msg%bump_gen /= 0_int64) then
            if (msg%table_slot == 3 .and. msg%fix_a(1)%bump_at == msg%bump_gen) then
               slen = msg%fix_a(1)%len
            else if (msg%table_slot == 1 .and. allocated(msg%slot_a)) then
               if (size(msg%slot_a) >= 1) then
                  if (msg%slot_a(1)%bump_at == msg%bump_gen) slen = msg%slot_a(1)%len
               end if
            end if
         end if
         if (slen < 0_int64) then
            call capnp_message_table(msg, capnp__s1)
            slen = capnp__s1(tseg)%len
         end if
         if (base + need_bytes > slen) then
            err = CAPNP_ERR_BOUNDS
            call set_mark(note, merge(bop_copy, bop_read, bop == bop_copy), ck_struct, 0_int64, 0_int64)
            return
         end if
         if (do_budget) then
            if (.not. charge(msg, need_bytes, err)) then
               call set_mark(note, bop_read, ck_trav, 0_int64, 0_int64)
               return
            end if
         end if
         p%kind = CAPNP_PK_STRUCT
         p%seg = tseg
         p%off = base
         p%dwords = wp_struct_dwords(w)
         p%pwords = wp_struct_pwords(w)
         p%depth = depth

      case (CAPNP_WK_LIST)
         ! A byte blob (readTextPointer, readDataPointer) does not check
         ! nesting. readListPointer (layout.c++:2277) still does.
         if (.not. no_nest) then
            if (depth_exhausted(depth, msg, err)) return
         end if
         ! totalSize (layout.c++:816) adds no words for VOID and does not
         ! bounds-check or charge the list.
         if (do_size .and. wp_list_esize(w) == CAPNP_SZ_VOID) then
            p%kind = CAPNP_PK_LIST
            p%seg = tseg
            p%off = base
            p%esize = CAPNP_SZ_VOID
            p%nelem = wp_list_count(w)
            p%depth = depth
            return
         end if
         call fill_list(msg, tseg, base, w, p, err, charged=do_charge, note=note, &
                        budget=do_budget, bop=bop)
         if (err == CAPNP_OK) p%depth = depth

      case (CAPNP_WK_FAR)
         ! The sentence depends on the operation: layout.c++:2773 for a
         ! read, 901 for totalSize, 2076 for copy.
         err = CAPNP_ERR_KIND
         call set_mark(note, bop, ck_unexp_far, 0_int64, 0_int64)

      case (CAPNP_WK_CAP)
         ! `WirePointer::isCapability` requires the whole low word to be
         ! OTHER. Bits 2 through 31 identify reserved pointer types.
         if (ibits(w, 2, 30) /= 0_int64) then
            err = CAPNP_ERR_KIND
            call set_mark(note, bop, ck_unk, 0_int64, 0_int64)
            return
         end if
         p%kind = CAPNP_PK_CAP
         p%capidx = wp_cap_index(w)
         p%depth = depth
      end select
   end subroutine resolve_at

   !> Fill a list handle from base. charged=.false. skips void amplification. budget=.false. skips the charge.
   subroutine fill_list(msg, seg, base, w, p, err, charged, note, budget, bop)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_message_t), intent(inout), target :: msg
      integer, intent(in) :: seg
      integer(int64), intent(in) :: base
      integer(int64), intent(in) :: w
      type(capnp_ptr_t), intent(out) :: p
      integer, intent(out) :: err
      type(mark_t), pointer, optional :: note
      logical, intent(in), optional :: charged
      logical, intent(in), optional :: budget
      integer, intent(in), optional :: bop
      integer(int64) :: cnt, content_bytes, tag, at
      integer :: es, sb, op
      logical :: do_charge, do_budget

      err = CAPNP_OK
      p%msg => msg
      p%live_gen = msg%live_gen
      do_charge = .true.
      if (present(charged)) do_charge = charged
      do_budget = .true.
      if (present(budget)) do_budget = budget
      if (.not. do_budget) do_charge = .false.
      op = bop_read
      if (present(bop)) op = bop
      es = wp_list_esize(w)
      cnt = wp_list_count(w)
      ! Same clamp as checkOffset. A zero-word list at the segment end passes.
      at = clamp_target(msg, seg, base)

      if (es == CAPNP_SZ_COMPOSITE) then
         content_bytes = (cnt + 1_int64)*8_int64 ! tag + content words
         call capnp_message_table(msg, capnp__s1)
         if (at < 0_int64 .or. at + content_bytes > capnp__s1(seg)%len) then
            err = CAPNP_ERR_BOUNDS
            call set_mark(note, op, ck_list_comp, 0_int64, 0_int64)
            return
         end if
         if (do_budget) then
            if (.not. charge(msg, content_bytes, err)) then
               call set_mark(note, bop_read, ck_trav, 0_int64, 0_int64)
               return
            end if
         end if
         call capnp_message_table(msg, capnp__s1)
         call capnp_seg_view(capnp__s1(seg), capnp__sb1, msg)
         tag = cp_get_i64(capnp__sb1, at)
         if (wp_kind(tag) /= CAPNP_WK_STRUCT) then
            err = CAPNP_ERR_KIND
            call set_mark(note, op, ck_nonstr, int(wp_kind(tag), int64), 0_int64)
            return
         end if
         p%kind = CAPNP_PK_LIST
         p%seg = seg
         p%off = at + 8_int64
         p%esize = es
         ! layout.c++ inlineCompositeListElementCount: unsigned 29-bit
         ! count in the tag offset field. Bit 31 is outside that mask.
         p%nelem = ibits(tag, 2, 29)
         p%dwords = wp_struct_dwords(tag)
         p%pwords = wp_struct_pwords(tag)
         ! Element count must fit the declared content words.
         if (p%nelem*int(p%dwords + p%pwords, int64) > cnt) then
            err = CAPNP_ERR_BOUNDS
            call set_mark(note, op, ck_over, p%nelem*int(p%dwords + p%pwords, int64), cnt)
            p%kind = CAPNP_PK_NULL
            return
         end if
         ! readListPointer (layout.c++:2323) and copyPointer (2033) charge a
         ! zero-word element. totalSize (854) counts the tag and the body
         ! and does not add that amplification.
         if (do_charge .and. op /= bop_size .and. p%dwords + p%pwords == 0 &
             .and. p%nelem > 0_int64) then
            if (.not. charge(msg, p%nelem*8_int64, err)) then
               call set_mark(note, bop_read, ck_trav, 0_int64, 0_int64)
               p%kind = CAPNP_PK_NULL
            end if
         end if
      else
         sb = capnp_list_step_bits(es)
         content_bytes = (int(sb, int64)*cnt + 7_int64)/8_int64
         call capnp_message_table(msg, capnp__s1)
         if (at < 0_int64 .or. at + content_bytes > capnp__s1(seg)%len) then
            if (es == CAPNP_SZ_PTR) then
               err = CAPNP_ERR_BOUNDS
               call set_mark(note, op, ck_list_ptr, 0_int64, 0_int64)
            else
               err = CAPNP_ERR_BOUNDS
               call set_mark(note, op, ck_list_scalar, 0_int64, 0_int64)
            end if
            return
         end if
         if (do_budget) then
            if (.not. charge(msg, word_round(content_bytes), err)) then
               call set_mark(note, bop_read, ck_trav, 0_int64, 0_int64)
               return
            end if
         end if
         p%kind = CAPNP_PK_LIST
         p%seg = seg
         p%off = at
         p%esize = es
         p%nelem = cnt
         ! readListPointer (layout.c++:2396) and copyPointer (2062) charge one
         ! word per void element. totalSize (816) adds nothing and does not
         ! call boundsCheck.
         if (do_charge .and. op /= bop_size .and. es == CAPNP_SZ_VOID &
             .and. cnt > 0_int64) then
            if (.not. charge(msg, cnt*8_int64, err)) then
               call set_mark(note, bop_read, ck_trav, 0_int64, 0_int64)
               p%kind = CAPNP_PK_NULL
            end if
         end if
      end if
   end subroutine fill_list

   !> A target outside its segment becomes the segment's end, so only an
   !> object of size zero can survive the bounds check that follows (C++
   !> `SegmentReader::checkOffset`).
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function clamp_target(msg, seg, base) result(r)
      type(capnp_message_t), intent(in) :: msg
      integer, intent(in) :: seg
      integer(int64), intent(in) :: base
      integer(int64) :: r
      if (base < 0_int64 .or. base > capnp_seg_len(msg, seg)) then
         r = capnp_seg_len(msg, seg)
      else
         r = base
      end if
   end function clamp_target

   !> Charge the reader traversal budget; builders are exempt.
   !> A spent budget sets the traversal error and this function returns false.
   function charge(msg, nbytes, err) result(ok)
      type(capnp_message_t), intent(inout) :: msg
      integer(int64), intent(in) :: nbytes
      integer, intent(out) :: err
      logical :: ok
      err = CAPNP_OK
      ok = .true.
      if (msg%is_builder) return
      msg%traversal_words = msg%traversal_words - (nbytes + 7_int64)/8_int64
      if (msg%traversal_words < 0_int64) then
         err = CAPNP_ERR_TRAVERSAL
         ok = .false.
      end if
   end function charge

   !> Give words back to the traversal budget. Builders never charged them.
   !> ReadLimiter::unread (arena.c++:41) refuses a wrapping add.
   subroutine refund_words(msg, words)
      type(capnp_message_t), intent(inout) :: msg
      integer(int64), intent(in) :: words
      if (msg%is_builder) return
      if (words <= 0_int64) return
      ! ReadLimiter::unread leaves the counter unchanged when the add would wrap.
      if (msg%traversal_words > huge(0_int64) - words) return
      msg%traversal_words = msg%traversal_words + words
   end subroutine refund_words

   !> Follow an unread wire pointer once. charged=.false. omits void amplification, as totalSize does.
   subroutine open_pending(p, q, err, charged, note, budget, far_first, &
                           size_text)
      type(capnp_ptr_t), intent(in) :: p
      type(capnp_ptr_t), intent(out) :: q
      integer, intent(out) :: err
      type(mark_t), pointer, optional :: note
      logical, intent(in), optional :: charged
      logical, intent(in), optional :: budget
      logical, intent(in), optional :: far_first, size_text
      err = CAPNP_OK
      if (p%esize /= unread_esize) then
         q = p
         return
      end if
      q = capnp_ptr_t()
      if (.not. associated(p%msg)) return
      call resolve_at(p%msg, p%seg, p%off, p%depth, q, err, charged=charged, &
                      note=note, budget=budget, far_first=far_first, &
                      size_text=size_text)
      if (.not. associated(q%msg)) then
         q%msg => p%msg
         q%live_gen = p%live_gen
      end if
      if (p%frozen) q%frozen = .true.
   end subroutine open_pending

   function opened(p) result(q)
      type(capnp_ptr_t), intent(in) :: p
      type(capnp_ptr_t) :: q
      integer :: err
      call open_pending(p, q, err)
   end function opened

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function word_round(nbytes) result(r)
      integer(int64), intent(in) :: nbytes
      integer(int64) :: r
      r = ((nbytes + 7_int64)/8_int64)*8_int64
   end function word_round

   !> Accessible data-section size in bits: the synthetic-view limit when
   !> set, the full section otherwise.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function data_bits(p) result(b)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64) :: b
      if (p%dbits >= 0_int64) then
         b = p%dbits
      else
         b = int(p%dwords, int64)*64_int64
      end if
   end function data_bits

   ! ------------------------------------------------------------------
   ! Roots and pointer fields
   ! ------------------------------------------------------------------

   !> Resolve the root object (segment 1, word 0).
   function capnp_root(msg, err) result(p)
      type(capnp_message_t), intent(inout), target :: msg
      integer, intent(out) :: err
      type(capnp_ptr_t) :: p
      p = resolve_root(msg, err)
   end function capnp_root

   !> Resolve the root. On failure `why` is the 1.4.0 text.
   function capnp_root_why(msg, err, why) result(p)
      type(capnp_message_t), intent(inout), target :: msg
      integer, intent(out) :: err
      character(len=:), allocatable, intent(inout) :: why
      type(capnp_ptr_t) :: p
      type(mark_t), target :: note_held
      type(mark_t), pointer :: note
      note => note_held
      p = resolve_root(msg, err, note)
      if (err /= CAPNP_OK) call write_why(err, note, 1, why)
   end function capnp_root_why

   !> Root read the way readStructPointer does (layout.c++:2170).
   !> Nesting is checked before followFars, including when the pad is a capability.
   function capnp_root_struct_why(msg, err, why) result(p)
      type(capnp_message_t), intent(inout), target :: msg
      integer, intent(out) :: err
      character(len=:), allocatable, intent(inout) :: why
      type(capnp_ptr_t) :: p
      type(mark_t), target :: note_held
      type(mark_t), pointer :: note
      note => note_held
      p = capnp_ptr_t()
      if (.not. root_located(msg, err, note)) then
         if (err /= CAPNP_OK) call write_why(err, note, 1, why)
         return
      end if
      p%msg => msg
      p%live_gen = msg%live_gen
      call resolve_at(msg, 1, 0_int64, 0, p, err, note=note, want_kind=CAPNP_WK_STRUCT)
      if (err /= CAPNP_OK) call write_why(err, note, 1, why)
   end function capnp_root_struct_why

   !> Root read the way readListPointer does (layout.c++:2260).
   !> Nesting is checked before followFars. expect < 0 is getAs<AnyList>.
   function capnp_root_list_why(msg, expect, err, why) result(p)
      type(capnp_message_t), intent(inout), target :: msg
      integer, intent(in) :: expect
      integer, intent(out) :: err
      character(len=:), allocatable, intent(inout) :: why
      type(capnp_ptr_t) :: p
      type(mark_t), target :: note_held
      type(mark_t), pointer :: note
      note => note_held
      p = capnp_ptr_t()
      if (.not. root_located(msg, err, note)) then
         if (err /= CAPNP_OK) call write_why(err, note, 1, why)
         return
      end if
      p%msg => msg
      p%live_gen = msg%live_gen
      call resolve_at(msg, 1, 0_int64, 0, p, err, note=note, want_kind=CAPNP_WK_LIST)
      if (err /= CAPNP_OK) then
         call write_why(err, note, 1, why)
         return
      end if
      if (p%kind /= CAPNP_PK_LIST) return
      call apply_expect(p, expect, err, note)
      if (err /= CAPNP_OK) call write_why(err, note, 1, why)
   end function capnp_root_list_why

   !> The root word is present and charged the way getRoot charges it.
   function root_located(msg, err, note) result(ok)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_message_t), intent(inout), target :: msg
      integer, intent(out) :: err
      type(mark_t), pointer, optional :: note
      logical :: ok
      err = CAPNP_OK
      ok = .false.
      call capnp_message_table(msg, capnp__s1)
      if (msg%nsegs < 1 .or. .not. associated(capnp__s1)) then
         err = CAPNP_ERR_BOUNDS
         call set_mark(note, bop_read, ck_no_root, 0_int64, 0_int64)
         return
      end if
      call capnp_message_table(msg, capnp__s1)
      if (size(capnp__s1) < 1) then
         err = CAPNP_ERR_BOUNDS
         call set_mark(note, bop_read, ck_no_root, 0_int64, 0_int64)
         return
      end if
      call capnp_message_table(msg, capnp__s1)
      if (capnp__s1(1)%len < 8_int64) then
         err = CAPNP_ERR_BOUNDS
         call set_mark(note, bop_read, ck_no_root, 0_int64, 0_int64)
         return
      end if
      if (.not. charge(msg, 8_int64, err)) then
         call set_mark(note, bop_read, ck_trav, 0_int64, 0_int64)
         return
      end if
      if (.not. charge(msg, 8_int64, err)) then
         call set_mark(note, bop_read, ck_trav, 0_int64, 0_int64)
         return
      end if
      ok = .true.
   end function root_located

   !> Data bits one list element carries. A pointer element carries none.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function elem_data_bits(es) result(n)
      integer, intent(in) :: es
      integer(int64) :: n
      select case (es)
      case (CAPNP_SZ_BIT); n = 1_int64
      case (CAPNP_SZ_BYTE); n = 8_int64
      case (CAPNP_SZ_TWO); n = 16_int64
      case (CAPNP_SZ_FOUR); n = 32_int64
      case (CAPNP_SZ_EIGHT); n = 64_int64
      case default; n = 0_int64
      end select
   end function elem_data_bits

   !> Pointers one list element carries.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function elem_ptr_count(es) result(n)
      integer, intent(in) :: es
      integer(int64) :: n
      if (es == CAPNP_SZ_PTR) then
         n = 1_int64
      else
         n = 0_int64
      end if
   end function elem_ptr_count

   !> readListPointer's element-size checks. expect < 0 leaves the list as AnyList.
   subroutine apply_expect(p, expect, err, note)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: expect
      integer, intent(out) :: err
      type(mark_t), pointer, optional :: note
      integer(int64) :: want, got
      err = CAPNP_OK
      if (expect < 0) return
      if (p%kind /= CAPNP_PK_LIST) return
      if (p%esize == CAPNP_SZ_COMPOSITE) then
         select case (expect)
         case (CAPNP_SZ_BIT)
            err = CAPNP_ERR_KIND
            call set_mark(note, bop_read, ck_struct_bit, 0_int64, 0_int64)
         case (CAPNP_SZ_BYTE, CAPNP_SZ_TWO, CAPNP_SZ_FOUR, CAPNP_SZ_EIGHT)
            if (p%dwords <= 0) then
               err = CAPNP_ERR_KIND
               call set_mark(note, bop_read, ck_need_data, int(p%dwords, int64), 0_int64)
            end if
         case (CAPNP_SZ_PTR)
            if (p%pwords <= 0) then
               err = CAPNP_ERR_KIND
               call set_mark(note, bop_read, ck_need_ptr, int(p%pwords, int64), 0_int64)
            end if
         end select
         return
      end if
      if (p%esize == CAPNP_SZ_BIT .and. expect /= CAPNP_SZ_BIT) then
         err = CAPNP_ERR_KIND
         call set_mark(note, bop_read, ck_bit_struct, 0_int64, 0_int64)
         return
      end if
      want = elem_data_bits(expect)
      got = elem_data_bits(p%esize)
      if (want > got) then
         err = CAPNP_ERR_KIND
         call set_mark(note, bop_read, ck_elem_bits, want, got)
         return
      end if
      want = elem_ptr_count(expect)
      got = elem_ptr_count(p%esize)
      if (want > got) then
         err = CAPNP_ERR_KIND
         call set_mark(note, bop_read, ck_elem_ptrs, want, got)
      end if
   end subroutine apply_expect

   function resolve_root(msg, err, note) result(p)
      type(capnp_message_t), intent(inout), target :: msg
      integer, intent(out) :: err
      type(mark_t), pointer, optional :: note
      type(capnp_ptr_t) :: p
      err = CAPNP_OK
      p = capnp_ptr_t()
      p%msg => msg
      p%live_gen = msg%live_gen
      ! An out-of-range root is not charged (arena.h:430 short-circuits).
      ! The root pointer word is charged twice: MessageReader::getRootInternal
      ! (message.c++:100) and PointerReader::getRoot (layout.c++:2707).
      if (.not. root_located(msg, err, note)) return
      ! getPointerType (layout.c++:2763) follows a far or double-far pad and
      ! returns the kind. A struct or list landing then checks nesting and
      ! the body. A capability root, including one behind a double-far pad,
      ! is accepted at limit zero.
      call resolve_at(msg, 1, 0_int64, 0, p, err, note=note, follow_first=.true.)
   end function resolve_root

   logical function stale_handle(p)
      type(capnp_ptr_t), intent(in) :: p
      stale_handle = associated(p%msg)
      if (stale_handle) stale_handle = p%live_gen /= p%msg%live_gen
   end function stale_handle

   !> Point the root at an object already in this message.
   !> MessageBuilder::setRoot of a pointer from another message is copyPointer
   !> (layout.c++:1952), which capnp_copy_root runs.
   recursive subroutine capnp_set_root(msg, q, err)
      type(capnp_message_t), intent(inout), target :: msg
      type(capnp_ptr_t), intent(in) :: q
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      if (q%kind /= CAPNP_PK_NULL) then
         if (stale_handle(q)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         if (associated(q%msg)) then
            call store_live(q, err)
            if (err /= CAPNP_OK) return
         end if
      end if
      if (q%esize == unread_esize) then
         call open_pending(q, r, err)
         if (err /= CAPNP_OK) return
         call write_ptr_slot(msg, 1, 0_int64, r, err)
         return
      end if
      if (q%seg == 1 .and. q%kind == CAPNP_PK_STRUCT .and. &
          associated(q%msg, msg) .and. msg%bump_gen /= 0_int64 .and. &
          msg%bump_cap >= 0_int64) then
         if (msg%table_slot == 3) then
            if (msg%fix_a(1)%bump_at /= msg%bump_gen) then
               call write_ptr_slot(msg, 1, 0_int64, q, err)
               return
            end if
         else if (.not. bump_fast(msg)) then
            call write_ptr_slot(msg, 1, 0_int64, q, err)
            return
         end if
         if (cp_get_i64(msg%arena_a, 0_int64) == 0_int64) then
            call cp_put_i64(msg%arena_a, 0_int64, local_ptr_word(q, 0_int64))
            err = CAPNP_OK
            return
         end if
      end if
      call write_ptr_slot(msg, 1, 0_int64, q, err)
   end subroutine capnp_set_root

   !> Read pointer field i the way getPointerType does (layout.c++:2763).
   !> A far pad is followed before any nesting check. Out-of-range struct
   !> pointer fields resolve to null, per spec.
   function capnp_getp(p, i, err) result(q)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: i
      integer, intent(out) :: err
      type(capnp_ptr_t) :: q
      q = getp_impl(p, i, err, charged=.true.)
   end function capnp_getp

   !> Same read as capnp_getp. Components are stored directly, so the defined
   !> assignment of capnp_ptr_t is not invoked.
   subroutine capnp_read_ptr(p, i, q, err)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: i
      type(capnp_ptr_t), intent(out) :: q
      integer, intent(out) :: err
      integer(int64) :: slot
      integer :: child_depth
      err = CAPNP_OK
      if (.not. associated(p%msg) .or. p%kind == CAPNP_PK_NULL) return
      if (p%kind /= CAPNP_PK_STRUCT) then
         q = capnp_getp(p, i, err)
         return
      end if
      if (i < 0 .or. i >= p%pwords) return
      q%msg => p%msg
      q%live_gen = p%live_gen
      slot = p%off + int(p%dwords, int64)*8_int64 + int(i, int64)*8_int64
      if (p%depth >= huge(0)) then
         err = CAPNP_ERR_DEPTH
         return
      end if
      child_depth = p%depth + 1
      call resolve_at(p%msg, p%seg, slot, child_depth, q, err, charged=.true., &
                      follow_first=.true.)
      if (p%frozen) q%frozen = .true.
   end subroutine capnp_read_ptr

   !> getPointerType (layout.c++:2763) with the 1.4.0 failure text.
   !> followFars runs before any nesting check. A struct or list landing
   !> then takes readStructPointer or readListPointer.
   function capnp_getp_why(p, i, err, why) result(q)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: i
      integer, intent(out) :: err
      character(len=:), allocatable, intent(inout) :: why
      type(capnp_ptr_t) :: q
      type(mark_t), target :: note_held
      type(mark_t), pointer :: note
      note => note_held
      q = getp_impl(p, i, err, charged=.true., note=note)
      if (err /= CAPNP_OK) call write_why(err, note, 1, why)
   end function capnp_getp_why

   !> Field read the way readStructPointer does (layout.c++:2170).
   !> Nesting is checked before followFars.
   function capnp_getp_struct_why(p, i, err, why) result(q)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: i
      integer, intent(out) :: err
      character(len=:), allocatable, intent(inout) :: why
      type(capnp_ptr_t) :: q
      type(mark_t), target :: note_held
      type(mark_t), pointer :: note
      note => note_held
      q = getp_impl(p, i, err, charged=.true., note=note, want_kind=CAPNP_WK_STRUCT)
      if (err /= CAPNP_OK) call write_why(err, note, 1, why)
   end function capnp_getp_struct_why

   !> Field read the way readListPointer does (layout.c++:2260).
   !> Nesting is checked before followFars. expect < 0 skips the element check.
   function capnp_getp_list_why(p, i, expect, err, why) result(q)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: i, expect
      integer, intent(out) :: err
      character(len=:), allocatable, intent(inout) :: why
      type(capnp_ptr_t) :: q
      type(mark_t), target :: note_held
      type(mark_t), pointer :: note
      note => note_held
      q = getp_impl(p, i, err, charged=.true., note=note, want_kind=CAPNP_WK_LIST)
      if (err /= CAPNP_OK) then
         call write_why(err, note, 1, why)
         return
      end if
      if (q%kind /= CAPNP_PK_LIST) return
      call apply_expect(q, expect, err, note)
      if (err /= CAPNP_OK) call write_why(err, note, 1, why)
   end function capnp_getp_list_why

   !> Field read the way readCapabilityPointer does (layout.c++:2219).
   !> Only a capability word in the slot itself is accepted. A far pointer,
   !> a struct and a list are CAPNP_ERR_KIND. Nesting is not checked.
   function capnp_getp_cap(p, i, err) result(q)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: i
      integer, intent(out) :: err
      type(capnp_ptr_t) :: q
      q = getp_impl(p, i, err, charged=.true., want_kind=CAPNP_WK_CAP, blob=.true.)
   end function capnp_getp_cap

   !> True when pointer field i is a non-zero word. The word is not resolved.
   recursive function capnp_hasp(p, i) result(v)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: i
      logical :: v
      integer(int64) :: slot
      if (p%esize == unread_esize) then
         v = capnp_hasp(opened(p), i)
         return
      end if
      v = .false.
      if (.not. associated(p%msg)) return
      if (p%kind /= CAPNP_PK_STRUCT) return
      if (i < 0 .or. i >= p%pwords) return
      if (p%seg < 1 .or. p%seg > p%msg%nsegs) return
      slot = p%off + int(p%dwords, int64)*8_int64 + int(i, int64)*8_int64
      call capnp_message_table(p%msg, capnp__s1)
      if (slot < 0_int64 .or. slot + 8_int64 > capnp__s1(p%seg)%len) return
      call capnp_message_table(p%msg, capnp__s1)
      call capnp_seg_view(capnp__s1(p%seg), capnp__sb1, p%msg)
      v = cp_get_i64(capnp__sb1, slot) /= 0_int64
   end function capnp_hasp

   !> `!PointerReader::isNull()` for pointer field i, as
   !> `DynamicStruct::Reader::has` asks it. getPointerType (layout.c++:2763)
   !> follows a far or double-far pad, charging the pad words, and rejects a
   !> far landing or an unknown kind. The target object is not checked.
   recursive function capnp_hasp_checked(p, i, err) result(v)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: i
      integer, intent(out) :: err
      logical :: v
      integer(int64) :: slot, w, w0, tseg64, pad_off, pad_bytes
      integer :: tseg
      type(capnp_ptr_t) :: q
      err = CAPNP_OK
      v = .false.
      if (p%esize == unread_esize) then
         call open_pending(p, q, err)
         if (err /= CAPNP_OK) return
         v = capnp_hasp_checked(q, i, err)
         return
      end if
      v = capnp_hasp(p, i)
      if (.not. v) return
      slot = p%off + int(p%dwords, int64)*8_int64 + int(i, int64)*8_int64
      call capnp_message_table(p%msg, capnp__s1)
      call capnp_seg_view(capnp__s1(p%seg), capnp__sb1, p%msg)
      w = cp_get_i64(capnp__sb1, slot)
      if (wp_kind(w) == CAPNP_WK_FAR) then
         tseg64 = wp_far_seg(w)
         if (tseg64 < 0_int64 .or. tseg64 >= int(p%msg%nsegs, int64)) then
            err = CAPNP_ERR_SEGMENT
            v = .false.
            return
         end if
         tseg = int(tseg64) + 1
         call capnp_message_table(p%msg, capnp__s1)
         if (capnp__s1(tseg)%len == 0_int64) then
            err = CAPNP_ERR_SEGMENT
            v = .false.
            return
         end if
         pad_off = wp_far_off(w)*8_int64
         pad_bytes = merge(16_int64, 8_int64, wp_far_two(w))
         if (pad_off < 0_int64 .or. pad_off + pad_bytes > capnp__s1(tseg)%len) then
            err = CAPNP_ERR_BOUNDS
            v = .false.
            return
         end if
         if (.not. charge(p%msg, pad_bytes, err)) then
            v = .false.
            return
         end if
         call capnp_seg_view(capnp__s1(tseg), capnp__sb1, p%msg)
         if (wp_far_two(w)) then
            w0 = cp_get_i64(capnp__sb1, pad_off)
            w = cp_get_i64(capnp__sb1, pad_off + 8_int64)
            tseg64 = wp_far_seg(w0)
            if (tseg64 < 0_int64 .or. tseg64 >= int(p%msg%nsegs, int64)) then
               err = CAPNP_ERR_SEGMENT
               v = .false.
               return
            end if
            if (capnp__s1(int(tseg64) + 1)%len == 0_int64) then
               err = CAPNP_ERR_SEGMENT
               v = .false.
               return
            end if
            if (wp_kind(w0) /= CAPNP_WK_FAR) then
               err = CAPNP_ERR_KIND
               v = .false.
               return
            end if
         else
            w = cp_get_i64(capnp__sb1, pad_off)
         end if
      end if
      select case (wp_kind(w))
      case (CAPNP_WK_FAR)
         err = CAPNP_ERR_KIND
      case (CAPNP_WK_CAP)
         if (ibits(w, 2, 30) /= 0_int64) err = CAPNP_ERR_KIND
      end select
      if (err /= CAPNP_OK) v = .false.
   end function capnp_hasp_checked

   recursive function getp_impl(p, i, err, charged, note, budget, &
                                far_first, size_text, want_kind, blob) result(q)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: i
      integer, intent(out) :: err
      type(mark_t), pointer, optional :: note
      logical, intent(in) :: charged
      logical, intent(in), optional :: budget
      logical, intent(in), optional :: far_first, size_text
      integer, intent(in), optional :: want_kind
      !> Byte blob read: do not consume a nesting level.
      logical, intent(in), optional :: blob
      type(capnp_ptr_t) :: q
      integer(int64) :: slot
      integer :: child_depth
      logical :: type_read, as_blob
      if (p%esize == unread_esize) then
         block
            type(capnp_ptr_t) :: r
            call open_pending(p, r, err, charged=charged, note=note, budget=budget, far_first=far_first, size_text=size_text)
            if (err /= CAPNP_OK) then
               q = r
            else
               q = getp_impl(r, i, err, charged, note, budget, far_first, &
                             size_text, want_kind, blob)
            end if
         end block
         return
      end if
      err = CAPNP_OK
      if (.not. associated(p%msg)) return
      q%msg => p%msg
      q%live_gen = p%live_gen
      select case (p%kind)
      case (CAPNP_PK_NULL)
         if (p%frozen) q%frozen = .true.
         return
      case (CAPNP_PK_STRUCT)
         if (i < 0 .or. i >= p%pwords) then
            if (p%frozen) q%frozen = .true.
            return
         end if
         slot = p%off + int(p%dwords, int64)*8_int64 + int(i, int64)*8_int64
      case (CAPNP_PK_LIST)
         if (i < 0 .or. int(i, int64) >= p%nelem) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         select case (p%esize)
         case (CAPNP_SZ_PTR)
            slot = p%off + int(i, int64)*8_int64
         case (CAPNP_SZ_COMPOSITE)
            ! Downgrade view: first pointer of the element's pointer section.
            if (p%pwords < 1) return
            slot = p%off + int(i, int64)*int(p%dwords + p%pwords, int64)*8_int64 &
                   + int(p%dwords, int64)*8_int64
         case default
            err = CAPNP_ERR_KIND
            return
         end select
      case default
         err = CAPNP_ERR_KIND
         return
      end select
      ! readTextPointer and readDataPointer do not consume nestingLimit.
      ! Every other read forms depth+1, which overflows at the max int.
      as_blob = .false.
      if (present(blob)) as_blob = blob
      if (.not. as_blob .and. p%depth >= huge(0)) then
         err = CAPNP_ERR_DEPTH
         return
      end if
      child_depth = p%depth
      if (.not. as_blob) child_depth = p%depth + 1
      ! getPointerType (layout.c++:2763) follows a far before nesting.
      ! readStructPointer, readListPointer, totalSize, and copyPointer pass
      ! their own order through want_kind, size_text, or far_first.
      type_read = .true.
      if (present(want_kind)) type_read = .false.
      if (present(size_text)) then
         if (size_text) type_read = .false.
      end if
      if (present(far_first)) then
         if (far_first) type_read = .false.
      end if
      call resolve_at(p%msg, p%seg, slot, child_depth, q, err, charged=charged, &
                      note=note, budget=budget, far_first=far_first, &
                      size_text=size_text, follow_first=type_read, &
                      want_kind=want_kind, blob=as_blob)
      if (p%frozen) q%frozen = .true.
   end function getp_impl

   !> Struct element i of a struct list. Composite lists give the real
   !> element; primitive and pointer lists give the schema-evolution upgrade
   !> view (the element is field @0 of a synthetic struct, per the spec's
   !> list-upgrade rules). Bit lists cannot upgrade.
   recursive function capnp_list_get_struct(p, i, err) result(q)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: i
      integer, intent(out) :: err
      type(capnp_ptr_t) :: q
      integer :: sb, dstep
      if (p%esize == unread_esize) then
         block
            type(capnp_ptr_t) :: r
            call open_pending(p, r, err)
            if (err /= CAPNP_OK) then
               q = r
            else
               q = capnp_list_get_struct(r, i, err)
            end if
         end block
         return
      end if
      err = CAPNP_OK
      if (.not. associated(p%msg)) return
      q%msg => p%msg
      q%live_gen = p%live_gen
      if (p%kind /= CAPNP_PK_LIST) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (i < 0 .or. int(i, int64) >= p%nelem) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      ! layout.c++ ListReader::getStructElement requires nestingLimit > 0
      ! and passes nestingLimit - 1 to the element reader. Builders carry no
      ! nesting limit in C++, so a builder element keeps the list's depth.
      dstep = 1
      if (p%msg%is_builder) dstep = 0
      ! Fortran .or. evaluates both sides, so the overflow check stands alone.
      if (.not. p%msg%is_builder) then
         if (p%depth >= huge(0)) then
            err = CAPNP_ERR_DEPTH
            return
         end if
         if (p%depth + 1 >= p%msg%depth_limit) then
            err = CAPNP_ERR_DEPTH
            return
         end if
      end if
      select case (p%esize)
      case (CAPNP_SZ_COMPOSITE)
         q%kind = CAPNP_PK_STRUCT
         q%seg = p%seg
         q%off = p%off + int(i, int64)*int(p%dwords + p%pwords, int64)*8_int64
         q%dwords = p%dwords
         q%pwords = p%pwords
         q%depth = p%depth + dstep
      case (CAPNP_SZ_BYTE, CAPNP_SZ_TWO, CAPNP_SZ_FOUR, CAPNP_SZ_EIGHT)
         sb = capnp_list_step_bits(p%esize)
         q%kind = CAPNP_PK_STRUCT
         q%seg = p%seg
         q%off = p%off + int(i, int64)*int(sb/8, int64)
         q%dwords = 1
         q%pwords = 0
         q%dbits = int(sb, int64)
         q%depth = p%depth + dstep
      case (CAPNP_SZ_PTR)
         q%kind = CAPNP_PK_STRUCT
         q%seg = p%seg
         q%off = p%off + int(i, int64)*8_int64
         q%dwords = 0
         q%pwords = 1
         q%dbits = 0_int64
         q%depth = p%depth + dstep
      case (CAPNP_SZ_VOID)
         ! layout.c++ readListPointer (the non-composite arm) treats VOID as
         ! a struct list with dataSize 0 and pointerCount 0.
         ! getStructElement then returns that zero-size struct.
         q%kind = CAPNP_PK_STRUCT
         q%seg = p%seg
         q%off = p%off
         q%dwords = 0
         q%pwords = 0
         q%dbits = 0_int64
         q%depth = p%depth + dstep
      case default
         err = CAPNP_ERR_KIND
      end select
      if (err == CAPNP_OK) q%frozen = p%frozen
   end function capnp_list_get_struct

   !> Element i of a pointer list (alias of capnp_getp for lists).
   function capnp_list_getp(p, i, err) result(q)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: i
      integer, intent(out) :: err
      type(capnp_ptr_t) :: q
      q = capnp_getp(p, i, err)
   end function capnp_list_getp

   !> Element count. An unread pointer is followed here, and that follow
   !> is the list read: it spends the traversal budget on the message.
   recursive function capnp_list_len(p) result(n)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64) :: n
      if (p%esize == unread_esize) then
         n = capnp_list_len(opened(p))
         return
      end if
      n = 0_int64
      if (p%kind == CAPNP_PK_LIST) n = p%nelem
   end function capnp_list_len

   !> A list count is usable as a default-integer allocation extent and fits
   !> within the backing segment (or traversal limit for zero-sized elements).
   recursive subroutine capnp_count_fits(host, n, err)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_ptr_t), intent(in) :: host
      integer(int64), intent(in) :: n
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      integer(int64) :: stride, need_bytes, avail
      integer :: sb
      if (host%esize == unread_esize) then
         call open_pending(host, r, err)
         if (err /= CAPNP_OK) return
         call capnp_count_fits(r, n, err)
         return
      end if
      err = CAPNP_OK
      if (n == 0_int64) return
      if (n < 0_int64 .or. n > int(huge(0), int64)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (.not. associated(host%msg)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (host%kind == CAPNP_PK_NULL) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (host%kind /= CAPNP_PK_LIST) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (n > host%nelem) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (host%esize == CAPNP_SZ_COMPOSITE) then
         stride = int(host%dwords, int64) + int(host%pwords, int64)
         if (stride > 0_int64) then
            call capnp_message_table(host%msg, capnp__s1)
            if (.not. associated(capnp__s1) .or. host%seg < 1 .or. host%seg > host%msg%nsegs) then
               err = CAPNP_ERR_BOUNDS
               return
            end if
            call capnp_message_table(host%msg, capnp__s1)
            avail = capnp__s1(host%seg)%len - host%off
            if (host%off < 0_int64 .or. avail < 0_int64 .or. &
                n > avail/(stride*CAPNP_WORD_BYTES)) then
               err = CAPNP_ERR_BOUNDS
               return
            end if
         else if (.not. host%msg%is_builder .and. n > host%msg%traversal_limit) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
      else
         sb = capnp_list_step_bits(host%esize)
         if (sb < 0) then
            err = CAPNP_ERR_KIND
            return
         end if
         if (sb > 0) then
            call capnp_message_table(host%msg, capnp__s1)
            if (.not. associated(capnp__s1) .or. host%seg < 1 .or. host%seg > host%msg%nsegs) then
               err = CAPNP_ERR_BOUNDS
               return
            end if
            call capnp_message_table(host%msg, capnp__s1)
            avail = capnp__s1(host%seg)%len - host%off
            need_bytes = (int(sb, int64)*n + 7_int64)/8_int64
            if (host%off < 0_int64 .or. avail < 0_int64 .or. need_bytes > avail) then
               err = CAPNP_ERR_BOUNDS
               return
            end if
         else if (.not. host%msg%is_builder .and. n > host%msg%traversal_limit) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
      end if
   end subroutine capnp_count_fits

   ! ------------------------------------------------------------------
   ! Builder: object allocation and pointer writing
   ! ------------------------------------------------------------------

   function capnp_new_struct(msg, dwords, pwords, err, from_seg) result(p)
      type(capnp_message_t), intent(inout), target :: msg
      integer, intent(in) :: dwords, pwords
      integer, intent(out) :: err
      integer, intent(in), optional :: from_seg
      type(capnp_ptr_t) :: p
      call capnp_place_struct(p, msg, dwords, pwords, err, from_seg)
   end function capnp_new_struct

   !> Fill dst from a new struct. The plain decode uses this so the handle
   !> is not assigned once inside the allocator and again at the caller.
   subroutine capnp_place_struct(dst, msg, dwords, pwords, err, from_seg)
      type(capnp_ptr_t), intent(inout) :: dst
      type(capnp_message_t), intent(inout), target :: msg
      integer, intent(in) :: dwords, pwords
      integer, intent(out) :: err
      integer, intent(in), optional :: from_seg
      integer :: seg
      integer(int64) :: off
      dst%kind = CAPNP_PK_NULL
      dst%seg = 0
      dst%off = 0_int64
      dst%dwords = 0
      dst%pwords = 0
      dst%esize = -1
      dst%nelem = 0_int64
      dst%capidx = 0_int64
      dst%schema_id = 0_int64
      dst%dbits = -1_int64
      dst%depth = 0
      dst%frozen = .false.
      dst%msg => null()
      dst%live_gen = 0
      if (dwords < 0 .or. pwords < 0 .or. dwords > 65535 .or. pwords > 65535) then
         err = CAPNP_ERR_ARG
         return
      end if
      call capnp_arena_alloc(msg, int(dwords + pwords, int64), seg, off, err, from_seg)
      if (err /= CAPNP_OK) return
      dst%msg => msg
      dst%live_gen = msg%live_gen
      dst%kind = CAPNP_PK_STRUCT
      dst%seg = seg
      dst%off = off
      dst%dwords = dwords
      dst%pwords = pwords
   end subroutine capnp_place_struct

   !> New list of a primitive/pointer element size (not composite).
   !> List(Text)/List(Data)/List(AnyPointer) use esize=CAPNP_SZ_PTR (wire C=6),
   !> matching Cap'n Proto C++ and encoding.html. Struct lists use
   !> capnp_new_composite_list (wire C=7).
   function capnp_new_list(msg, esize, count, err, from_seg, zero) result(p)
      type(capnp_message_t), intent(inout), target :: msg
      integer, intent(in) :: esize
      integer(int64), intent(in) :: count
      integer, intent(out) :: err
      integer, intent(in), optional :: from_seg
      !> False when the caller overwrites every byte before the list is read.
      logical, intent(in), optional :: zero
      type(capnp_ptr_t) :: p
      call capnp_place_list(p, msg, esize, count, err, from_seg, zero)
   end function capnp_new_list

   !> Fill dst from a new list. See capnp_place_struct.
   subroutine capnp_place_list(dst, msg, esize, count, err, from_seg, zero)
      type(capnp_ptr_t), intent(inout) :: dst
      type(capnp_message_t), intent(inout), target :: msg
      integer, intent(in) :: esize
      integer(int64), intent(in) :: count
      integer, intent(out) :: err
      integer, intent(in), optional :: from_seg
      logical, intent(in), optional :: zero
      integer :: seg, sb
      integer(int64) :: off, nwords, elem, pad
      logical :: do_zero
      dst%kind = CAPNP_PK_NULL
      dst%seg = 0
      dst%off = 0_int64
      dst%dwords = 0
      dst%pwords = 0
      dst%esize = -1
      dst%nelem = 0_int64
      dst%capidx = 0_int64
      dst%schema_id = 0_int64
      dst%dbits = -1_int64
      dst%depth = 0
      dst%frozen = .false.
      dst%msg => null()
      dst%live_gen = 0
      sb = capnp_list_step_bits(esize)
      ! layout.c++ initListPointer rejects elementCount >= 1<<29.
      if (sb < 0 .or. count < 0_int64 .or. count >= 536870912_int64) then
         err = CAPNP_ERR_ARG
         return
      end if
      nwords = (int(sb, int64)*count + 63_int64)/64_int64
      do_zero = .true.
      if (present(zero)) do_zero = zero
      call capnp_arena_alloc(msg, nwords, seg, off, err, from_seg, zero=do_zero)
      if (err /= CAPNP_OK) return
      if (.not. do_zero .and. count > 0_int64) then
         elem = (int(sb, int64)*count + 7_int64)/8_int64
         pad = nwords*CAPNP_WORD_BYTES - elem
         if (pad > 0_int64) call zero_span(msg, seg, off + elem, pad)
      end if
      dst%msg => msg
      dst%live_gen = msg%live_gen
      dst%kind = CAPNP_PK_LIST
      dst%seg = seg
      dst%off = off
      dst%esize = esize
      dst%nelem = count
   end subroutine capnp_place_list

   !> New list of structs (always encoded composite, tag word included).
   function capnp_new_composite_list(msg, count, dwords, pwords, err, from_seg) result(p)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_message_t), intent(inout), target :: msg
      integer(int64), intent(in) :: count
      integer, intent(in) :: dwords, pwords
      integer, intent(out) :: err
      integer, intent(in), optional :: from_seg
      type(capnp_ptr_t) :: p
      integer :: seg
      integer(int64) :: off, nwords
      p = capnp_ptr_t()
      ! layout.c++ initStructListPointer uses the same 29-bit element cap.
      if (count < 0_int64 .or. count >= 536870912_int64 .or. dwords < 0 .or. pwords < 0) then
         err = CAPNP_ERR_ARG
         return
      end if
      nwords = 1_int64 + count*int(dwords + pwords, int64)
      call capnp_arena_alloc(msg, nwords, seg, off, err, from_seg)
      if (err /= CAPNP_OK) return
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(seg), capnp__sb1, msg)
      call cp_put_i64(capnp__sb1, off, &
                      wp_make_struct(int(count, int32), int(dwords, int32), int(pwords, int32)))
      p%msg => msg
      p%live_gen = msg%live_gen
      p%kind = CAPNP_PK_LIST
      p%seg = seg
      p%off = off + 8_int64
      p%esize = CAPNP_SZ_COMPOSITE
      p%nelem = count
      p%dwords = dwords
      p%pwords = pwords
   end function capnp_new_composite_list

   !> Write pointer field i of struct p (or element i of a pointer list) to
   !> reference q. Same-segment references encode relative struct/list
   !> pointers; cross-segment references get a far pointer via a landing pad
   !> in q's segment.
   recursive subroutine capnp_setp(p, i, q, err)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: i
      type(capnp_ptr_t), intent(in) :: q
      integer, intent(out) :: err
      type(capnp_ptr_t) :: rp, rq
      integer(int64) :: slot
      if (stale_handle(p)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (q%kind /= CAPNP_PK_NULL) then
         if (stale_handle(q)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         ! Only a pointer to the same segment skips this, since it reads
         ! nothing at q. Another segment takes a landing pad next to q.
         if (associated(q%msg) .and. (.not. associated(q%msg, p%msg) &
             .or. q%seg /= p%seg)) then
            call store_live(q, err)
            if (err /= CAPNP_OK) return
         end if
      end if
      if (p%esize == unread_esize .or. q%esize == unread_esize) then
         call open_pending(p, rp, err)
         if (err /= CAPNP_OK) return
         call open_pending(q, rq, err)
         if (err /= CAPNP_OK) return
         call capnp_setp(rp, i, rq, err)
         return
      end if
      err = CAPNP_OK
      if (p%frozen) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (.not. associated(p%msg)) then
         err = CAPNP_ERR_ARG
         return
      end if
      select case (p%kind)
      case (CAPNP_PK_STRUCT)
         if (i < 0 .or. i >= p%pwords) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         slot = p%off + int(p%dwords, int64)*8_int64 + int(i, int64)*8_int64
      case (CAPNP_PK_LIST)
         if (p%esize /= CAPNP_SZ_PTR) then
            err = CAPNP_ERR_KIND
            return
         end if
         if (i < 0 .or. int(i, int64) >= p%nelem) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         slot = p%off + int(i, int64)*8_int64
      case default
         err = CAPNP_ERR_KIND
         return
      end select
      if (.not. span_ok(p%msg, p%seg, slot, 8_int64)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      call write_ptr_slot(p%msg, p%seg, slot, q, err)
   end subroutine capnp_setp

   !> First word of the object as referenced by a pointer: composite lists
   !> are referenced through their tag word.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function object_start_word(q) result(w)
      type(capnp_ptr_t), intent(in) :: q
      integer(int64) :: w
      w = q%off/8_int64
      if (q%kind == CAPNP_PK_LIST .and. q%esize == CAPNP_SZ_COMPOSITE) w = w - 1_int64
   end function object_start_word

   !> Pointer word describing q as seen from the word after loc_word.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function local_ptr_word(q, loc_word) result(w)
      type(capnp_ptr_t), intent(in) :: q
      integer(int64), intent(in) :: loc_word
      integer(int64) :: w
      integer(int32) :: rel
      rel = int(object_start_word(q) - (loc_word + 1_int64), int32)
      select case (q%kind)
      case (CAPNP_PK_STRUCT)
         if (q%dwords == 0 .and. q%pwords == 0) then
            ! encoding.html: empty struct is A=0 B=-1, not offset 0 (null).
            w = wp_make_struct(-1_int32, 0_int32, 0_int32)
         else
            w = wp_make_struct(rel, int(q%dwords, int32), int(q%pwords, int32))
         end if
      case (CAPNP_PK_LIST)
         if (q%esize == CAPNP_SZ_COMPOSITE) then
            w = wp_make_list(rel, q%esize, q%nelem*int(q%dwords + q%pwords, int64))
         else
            w = wp_make_list(rel, q%esize, q%nelem)
         end if
      case default
         w = 0_int64
      end select
   end function local_ptr_word

   !> True when [base, base+nbytes) lies inside segment seg.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function span_ok(msg, seg, base, nbytes) result(ok)
      type(capnp_message_t), intent(in) :: msg
      integer, intent(in) :: seg
      integer(int64), intent(in) :: base, nbytes
      logical :: ok
      integer(int64) :: nlen
      ok = .false.
      if (seg < 1 .or. seg > msg%nsegs) return
      if (base < 0_int64 .or. nbytes < 0_int64) return
      nlen = capnp_seg_len(msg, seg)
      if (base > nlen) return
      if (nbytes > nlen - base) return
      ok = .true.
   end function span_ok

   subroutine capnp_seg_live(p, err)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(out) :: err
      integer :: oseg
      integer(int64) :: obase, onbytes
      logical :: ok
      if (.not. associated(p%msg)) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (p%live_gen /= p%msg%live_gen) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (p%seg < 1 .or. p%seg > p%msg%nsegs) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      call locate_handle(p, oseg, obase, onbytes, ok)
      if (ok) then
         if (oseg /= p%seg .or. .not. span_ok(p%msg, oseg, obase, onbytes)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
      end if
      err = CAPNP_OK
   end subroutine capnp_seg_live

   !> A primitive list element is a one-word view with a shorter dbits
   !> limit, so the check uses that byte count. A pointer list element
   !> adds its pointer word.
   subroutine store_live(p, err)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(out) :: err
      integer :: oseg
      integer(int64) :: obase, onbytes, nlen
      logical :: ok
      if (.not. associated(p%msg)) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (p%live_gen /= p%msg%live_gen) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      call locate_handle(p, oseg, obase, onbytes, ok)
      if (p%kind == CAPNP_PK_STRUCT .and. p%dbits >= 0_int64) then
         obase = p%off
         onbytes = (p%dbits + 7_int64)/8_int64 + int(p%pwords, int64)*8_int64
         ok = .true.
      end if
      if (.not. ok) then
         err = CAPNP_OK
         return
      end if
      if (p%seg < 1 .or. p%seg > p%msg%nsegs .or. oseg /= p%seg) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (p%seg == 1 .and. p%msg%table_slot == 3 .and. &
          p%msg%bump_gen /= 0_int64 .and. p%msg%bump_len >= 0_int64 .and. &
          p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
         nlen = p%msg%bump_len
      else
         nlen = capnp_seg_len(p%msg, p%seg)
      end if
      if (obase < 0_int64 .or. onbytes < 0_int64 .or. obase > nlen .or. &
          onbytes > nlen - obase) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      err = CAPNP_OK
   end subroutine store_live

   subroutine zero_bytes(msg, seg, base, nbytes)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_message_t), intent(inout) :: msg
      integer, intent(in) :: seg
      integer(int64), intent(in) :: base, nbytes
      if (nbytes <= 0_int64) return
      if (.not. span_ok(msg, seg, base, nbytes)) return
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(seg), capnp__sb1, msg)
      capnp__sb1(base:base + nbytes - 1) = 0_int8
   end subroutine zero_bytes

   !> Bytes occupied by a list body. Composite includes the tag word.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function list_payload_bytes(w) result(n)
      integer(int64), intent(in) :: w
      integer(int64) :: n
      integer :: es, sb
      integer(int64) :: cnt
      es = wp_list_esize(w)
      cnt = wp_list_count(w)
      select case (es)
      case (CAPNP_SZ_VOID)
         n = 0_int64
      case (CAPNP_SZ_COMPOSITE)
         n = (cnt + 1_int64)*8_int64
      case (CAPNP_SZ_PTR)
         n = cnt*8_int64
      case default
         sb = capnp_list_step_bits(es)
         if (sb < 0) then
            n = -1_int64
         else
            n = ((int(sb, int64)*cnt + 63_int64)/64_int64)*8_int64
         end if
      end select
   end function list_payload_bytes

   !> Zero the object `tag` describes at `base`. The tag's offset is ignored.
   !> layout.c++ zeroObject(segment, capTable, tag, ptr), lines 669-737.
   !> 1.4.0 has no nesting counter here. This library stops after
   !> CAPNP_DEFAULT_DEPTH_LIMIT levels.
   recursive subroutine zero_at(msg, seg, base, tag, depth, q)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_message_t), intent(inout), target :: msg
      integer, intent(in) :: seg, depth
      integer(int64), intent(in) :: base, tag
      type(capnp_ptr_t), intent(in), optional :: q
      integer :: es, dwords, pwords, j
      integer(int64) :: cnt, nbytes, child, stride, nelem, i64, ctag, pos
      if (depth >= CAPNP_DEFAULT_DEPTH_LIMIT) return
      select case (wp_kind(tag))
      case (CAPNP_WK_STRUCT)
         dwords = wp_struct_dwords(tag)
         pwords = wp_struct_pwords(tag)
         nbytes = int(dwords + pwords, int64)*8_int64
         if (.not. span_ok(msg, seg, base, nbytes)) return
         do j = 0, pwords - 1
            child = base + int(dwords, int64)*8_int64 + int(j, int64)*8_int64
            if (present(q)) then
               call capnp_message_table(msg, capnp__s1)
               call capnp_seg_view(capnp__s1(seg), capnp__sb1, msg)
               call zero_pointer_word(msg, seg, child, &
                                      cp_get_i64(capnp__sb1, child), depth + 1, q)
            else
               call capnp_message_table(msg, capnp__s1)
               call capnp_seg_view(capnp__s1(seg), capnp__sb1, msg)
               call zero_pointer_word(msg, seg, child, &
                                      cp_get_i64(capnp__sb1, child), depth + 1)
            end if
         end do
         call zero_bytes(msg, seg, base, nbytes)
      case (CAPNP_WK_LIST)
         es = wp_list_esize(tag)
         cnt = wp_list_count(tag)
         if (es == CAPNP_SZ_VOID) return
         if (es == CAPNP_SZ_PTR) then
            nbytes = cnt*8_int64
            if (.not. span_ok(msg, seg, base, nbytes)) return
            do i64 = 0_int64, cnt - 1_int64
               child = base + i64*8_int64
               if (present(q)) then
                  call capnp_message_table(msg, capnp__s1)
                  call capnp_seg_view(capnp__s1(seg), capnp__sb1, msg)
                  call zero_pointer_word(msg, seg, child, &
                                         cp_get_i64(capnp__sb1, child), depth + 1, q)
               else
                  call capnp_message_table(msg, capnp__s1)
                  call capnp_seg_view(capnp__s1(seg), capnp__sb1, msg)
                  call zero_pointer_word(msg, seg, child, &
                                         cp_get_i64(capnp__sb1, child), depth + 1)
               end if
            end do
            call zero_bytes(msg, seg, base, nbytes)
         else if (es == CAPNP_SZ_COMPOSITE) then
            nbytes = (cnt + 1_int64)*8_int64
            if (.not. span_ok(msg, seg, base, nbytes)) return
            call capnp_message_table(msg, capnp__s1)
            call capnp_seg_view(capnp__s1(seg), capnp__sb1, msg)
            ctag = cp_get_i64(capnp__sb1, base)
            if (wp_kind(ctag) == CAPNP_WK_STRUCT) then
               dwords = wp_struct_dwords(ctag)
               pwords = wp_struct_pwords(ctag)
               stride = int(dwords + pwords, int64)
               nelem = ibits(ctag, 2, 29)
               if (pwords > 0 .and. stride > 0_int64) then
                  if (nelem > cnt/stride) nelem = cnt/stride
                  do i64 = 0_int64, nelem - 1_int64
                     pos = base + 8_int64 + i64*stride*8_int64 + int(dwords, int64)*8_int64
                     do j = 0, pwords - 1
                        child = pos + int(j, int64)*8_int64
                        if (present(q)) then
                           call capnp_message_table(msg, capnp__s1)
                           call capnp_seg_view(capnp__s1(seg), capnp__sb1, msg)
                           call zero_pointer_word(msg, seg, child, &
                              cp_get_i64(capnp__sb1, child), depth + 1, q)
                        else
                           call capnp_message_table(msg, capnp__s1)
                           call capnp_seg_view(capnp__s1(seg), capnp__sb1, msg)
                           call zero_pointer_word(msg, seg, child, &
                              cp_get_i64(capnp__sb1, child), depth + 1)
                        end if
                     end do
                  end do
               end if
            end if
            call zero_bytes(msg, seg, base, nbytes)
         else
            nbytes = list_payload_bytes(tag)
            call zero_bytes(msg, seg, base, nbytes)
         end if
      end select
   end subroutine zero_at

   !> Zero the object a pointer word addresses, including a far landing pad.
   !> layout.c++ zeroObject(segment, capTable, ref), lines 625-667.
   !> 1.4.0 has no nesting counter here. This library stops after
   !> CAPNP_DEFAULT_DEPTH_LIMIT levels.
   recursive subroutine zero_pointer_word(msg, seg, slot, w, depth, q)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_message_t), intent(inout), target :: msg
      integer, intent(in) :: seg, depth
      integer(int64), intent(in) :: slot, w
      type(capnp_ptr_t), intent(in), optional :: q
      integer :: tseg, oseg, qseg
      integer(int64) :: base, padoff, pad, cw, w0, tag, tseg64, oseg64
      integer(int64) :: obase, onbytes, qbase, qnbytes
      logical :: ok, qok
      if (depth >= CAPNP_DEFAULT_DEPTH_LIMIT .or. w == 0_int64) return
      if (present(q)) then
         if (associated(q%msg, msg)) then
            call locate_body(msg, seg, slot, w, oseg, obase, onbytes, ok)
            call locate_handle(q, qseg, qbase, qnbytes, qok)
            if (ok .and. qok .and. oseg == qseg .and. onbytes > 0_int64 .and. qnbytes > 0_int64) then
               if (obase < qbase + qnbytes .and. qbase < obase + onbytes) return
            end if
         end if
      end if
      select case (wp_kind(w))
      case (CAPNP_WK_STRUCT, CAPNP_WK_LIST)
         base = slot + 8_int64 + int(wp_offset(w), int64)*8_int64
         if (present(q)) then
            call zero_at(msg, seg, base, w, depth, q)
         else
            call zero_at(msg, seg, base, w, depth)
         end if
      case (CAPNP_WK_FAR)
         ! zeroObject follows a landing pad that is itself a far pointer and
         ! a far hop costs no nesting level. Each chained pad is cleared once
         ! read, so a cyclic chain ends at a word that is already zero.
         cw = w
         do
            tseg64 = wp_far_seg(cw)
            if (tseg64 < 0_int64 .or. tseg64 >= int(msg%nsegs, int64)) return
            tseg = int(tseg64) + 1
            padoff = wp_far_off(cw)*8_int64
            if (wp_far_two(cw)) then
               if (.not. span_ok(msg, tseg, padoff, 16_int64)) return
               call capnp_message_table(msg, capnp__s1)
               call capnp_seg_view(capnp__s1(tseg), capnp__sb1, msg)
               w0 = cp_get_i64(capnp__sb1, padoff)
               call capnp_message_table(msg, capnp__s1)
               call capnp_seg_view(capnp__s1(tseg), capnp__sb1, msg)
               tag = cp_get_i64(capnp__sb1, padoff + 8_int64)
               if (wp_kind(w0) == CAPNP_WK_FAR) then
                  oseg64 = wp_far_seg(w0)
                  if (oseg64 >= 0_int64 .and. oseg64 < int(msg%nsegs, int64)) then
                     oseg = int(oseg64) + 1
                     if (present(q)) then
                        call zero_at(msg, oseg, wp_far_off(w0)*8_int64, tag, depth, q)
                     else
                        call zero_at(msg, oseg, wp_far_off(w0)*8_int64, tag, depth)
                     end if
                  end if
               end if
               call zero_bytes(msg, tseg, padoff, 16_int64)
               return
            end if
            if (.not. span_ok(msg, tseg, padoff, 8_int64)) return
            call capnp_message_table(msg, capnp__s1)
            call capnp_seg_view(capnp__s1(tseg), capnp__sb1, msg)
            pad = cp_get_i64(capnp__sb1, padoff)
            if (wp_kind(pad) == CAPNP_WK_FAR) then
               call zero_bytes(msg, tseg, padoff, 8_int64)
               cw = pad
               cycle
            end if
            if (pad /= 0_int64 .and. &
                (wp_kind(pad) == CAPNP_WK_STRUCT .or. wp_kind(pad) == CAPNP_WK_LIST)) then
               base = padoff + 8_int64 + int(wp_offset(pad), int64)*8_int64
               if (present(q)) then
                  call zero_at(msg, tseg, base, pad, depth, q)
               else
                  call zero_at(msg, tseg, base, pad, depth)
               end if
            end if
            call zero_bytes(msg, tseg, padoff, 8_int64)
            return
         end do
      end select
   end subroutine zero_pointer_word

   !> Byte range of the object a pointer word addresses (far pads excluded).
   subroutine locate_body(msg, seg, slot, w, oseg, obase, onbytes, ok)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_message_t), intent(in) :: msg
      integer, intent(in) :: seg
      integer(int64), intent(in) :: slot, w
      integer, intent(out) :: oseg
      integer(int64), intent(out) :: obase, onbytes
      logical, intent(out) :: ok
      integer :: tseg
      integer(int64) :: padoff, w0, tag, tseg64, oseg64
      ok = .false.
      oseg = 0
      obase = 0_int64
      onbytes = 0_int64
      if (w == 0_int64) return
      select case (wp_kind(w))
      case (CAPNP_WK_STRUCT)
         oseg = seg
         obase = slot + 8_int64 + int(wp_offset(w), int64)*8_int64
         onbytes = int(wp_struct_dwords(w) + wp_struct_pwords(w), int64)*8_int64
         ok = .true.
      case (CAPNP_WK_LIST)
         oseg = seg
         obase = slot + 8_int64 + int(wp_offset(w), int64)*8_int64
         onbytes = list_payload_bytes(w)
         ok = onbytes >= 0_int64
      case (CAPNP_WK_FAR)
         tseg64 = wp_far_seg(w)
         if (tseg64 < 0_int64 .or. tseg64 >= int(msg%nsegs, int64)) return
         tseg = int(tseg64) + 1
         padoff = wp_far_off(w)*8_int64
         if (.not. wp_far_two(w)) then
            if (.not. span_ok(msg, tseg, padoff, 8_int64)) return
            call capnp_message_table(msg, capnp__s1)
            call capnp_seg_view(capnp__s1(tseg), capnp__sb1, msg)
            tag = cp_get_i64(capnp__sb1, padoff)
            if (tag == 0_int64 .or. wp_kind(tag) == CAPNP_WK_FAR) return
            oseg = tseg
            obase = padoff + 8_int64 + int(wp_offset(tag), int64)*8_int64
            if (wp_kind(tag) == CAPNP_WK_STRUCT) then
               onbytes = int(wp_struct_dwords(tag) + wp_struct_pwords(tag), int64)*8_int64
            else if (wp_kind(tag) == CAPNP_WK_LIST) then
               onbytes = list_payload_bytes(tag)
            else
               return
            end if
            ok = onbytes >= 0_int64
         else
            if (.not. span_ok(msg, tseg, padoff, 16_int64)) return
            call capnp_message_table(msg, capnp__s1)
            call capnp_seg_view(capnp__s1(tseg), capnp__sb1, msg)
            w0 = cp_get_i64(capnp__sb1, padoff)
            call capnp_message_table(msg, capnp__s1)
            call capnp_seg_view(capnp__s1(tseg), capnp__sb1, msg)
            tag = cp_get_i64(capnp__sb1, padoff + 8_int64)
            if (wp_kind(w0) /= CAPNP_WK_FAR) return
            oseg64 = wp_far_seg(w0)
            if (oseg64 < 0_int64 .or. oseg64 >= int(msg%nsegs, int64)) return
            oseg = int(oseg64) + 1
            obase = wp_far_off(w0)*8_int64
            if (wp_kind(tag) == CAPNP_WK_STRUCT) then
               onbytes = int(wp_struct_dwords(tag) + wp_struct_pwords(tag), int64)*8_int64
            else if (wp_kind(tag) == CAPNP_WK_LIST) then
               onbytes = list_payload_bytes(tag)
            else
               return
            end if
            ok = onbytes >= 0_int64
         end if
      end select
   end subroutine locate_body

   !> Byte range of an object handle already in hand.
   subroutine locate_handle(q, oseg, obase, onbytes, ok)
      type(capnp_ptr_t), intent(in) :: q
      integer, intent(out) :: oseg
      integer(int64), intent(out) :: obase, onbytes
      logical, intent(out) :: ok
      integer :: sb
      ok = .false.
      oseg = q%seg
      obase = q%off
      onbytes = 0_int64
      select case (q%kind)
      case (CAPNP_PK_STRUCT)
         onbytes = int(q%dwords + q%pwords, int64)*8_int64
         ok = .true.
      case (CAPNP_PK_LIST)
         if (q%esize == CAPNP_SZ_COMPOSITE) then
            obase = q%off - 8_int64
            onbytes = 8_int64 + q%nelem*int(q%dwords + q%pwords, int64)*8_int64
         else if (q%esize == CAPNP_SZ_PTR) then
            onbytes = q%nelem*8_int64
         else if (q%esize == CAPNP_SZ_VOID) then
            onbytes = 0_int64
         else
            sb = capnp_list_step_bits(q%esize)
            if (sb < 0) return
            onbytes = ((int(sb, int64)*q%nelem + 63_int64)/64_int64)*8_int64
         end if
         ok = .true.
      end select
   end subroutine locate_handle

   ! Segment 1 bytes sit at the front of arena_a.
   function plain_arena(msg, seg, off, nbyte) result(ok)
      type(capnp_message_t), intent(in) :: msg
      integer, intent(in) :: seg
      integer(int64), intent(in) :: off, nbyte
      logical :: ok
      integer(int64) :: len
      ok = .false.
      if (seg /= 1 .or. msg%nsegs < 1) return
      if (msg%arena_slot /= 1 .or. .not. allocated(msg%arena_a)) return
      len = -1_int64
      if (msg%table_slot == 3) then
         if (.not. msg%fix_a(1)%owned) return
         if (msg%fix_a(1)%pool_chunk /= 0) return
         if (msg%fix_a(1)%pool_at /= 0_int64) return
         len = msg%fix_a(1)%len
      else if (msg%table_slot == 1 .and. allocated(msg%slot_a)) then
         if (size(msg%slot_a) < 1) return
         if (.not. msg%slot_a(1)%owned) return
         if (msg%slot_a(1)%pool_chunk /= 0) return
         if (msg%slot_a(1)%pool_at /= 0_int64) return
         len = msg%slot_a(1)%len
      else if (msg%table_slot == 2 .and. allocated(msg%slot_b)) then
         if (size(msg%slot_b) < 1) return
         if (.not. msg%slot_b(1)%owned) return
         if (msg%slot_b(1)%pool_chunk /= 0) return
         if (msg%slot_b(1)%pool_at /= 0_int64) return
         len = msg%slot_b(1)%len
      else
         return
      end if
      if (off < 0_int64 .or. off + nbyte > len) return
      ok = .true.
   end function plain_arena




   subroutine wire_load_i8(msg, idx, off, v)
      type(capnp_message_t), intent(in), target :: msg
      integer, intent(in) :: idx
      integer(int64), intent(in) :: off
      integer(int8), intent(out) :: v
      type(capnp_segment_t), pointer :: sg, segs(:)
      integer(int8), pointer :: bytes(:)
      v = 0_int8
      if (idx == 1 .and. msg%bump_gen /= 0_int64 .and. msg%bump_cap >= 0_int64 .and. &
          msg%arena_slot == 1 .and. allocated(msg%arena_a)) then
         if (msg%table_slot == 3) then
            if (msg%fix_a(1)%bump_at == msg%bump_gen) then
               if (off >= 0_int64 .and. off <= size(msg%arena_a, kind=int64) - 1_int64) &
                  v = cp_get_i8(msg%arena_a, off)
               return
            end if
         else if (msg%table_slot == 1 .and. allocated(msg%slot_a)) then
            if (size(msg%slot_a) >= 1) then
               if (msg%slot_a(1)%bump_at == msg%bump_gen) then
                  if (off >= 0_int64 .and. off <= size(msg%arena_a, kind=int64) - 1_int64) &
                     v = cp_get_i8(msg%arena_a, off)
                  return
               end if
            end if
         else if (msg%table_slot == 2 .and. allocated(msg%slot_b)) then
            if (size(msg%slot_b) >= 1) then
               if (msg%slot_b(1)%bump_at == msg%bump_gen) then
                  if (off >= 0_int64 .and. off <= size(msg%arena_a, kind=int64) - 1_int64) &
                     v = cp_get_i8(msg%arena_a, off)
                  return
               end if
            end if
         end if
      end if
      if (plain_arena(msg, idx, off, int(8/8, int64))) then
         v = cp_get_i8(msg%arena_a, off)
         return
      end if
      sg => null()
      if (msg%table_slot == 3) then
         if (idx >= 1 .and. idx <= msg%nsegs .and. idx <= size(msg%fix_a)) &
            sg => msg%fix_a(idx)
      else if (msg%table_slot == 1 .and. allocated(msg%slot_a)) then
         if (idx >= 1 .and. idx <= msg%nsegs .and. idx <= size(msg%slot_a)) &
            sg => msg%slot_a(idx)
      else if (msg%table_slot == 2 .and. allocated(msg%slot_b)) then
         if (idx >= 1 .and. idx <= msg%nsegs .and. idx <= size(msg%slot_b)) &
            sg => msg%slot_b(idx)
      end if
      if (associated(sg)) then
         if (sg%pool_at < 0_int64 .and. allocated(sg%loose)) then
            if (off >= 0_int64 .and. off <= size(sg%loose, kind=int64) - 1_int64) &
               v = cp_get_i8(sg%loose, off)
         else if (sg%owned .and. sg%pool_chunk == 0 .and. sg%pool_at >= 0_int64 .and. &
                  msg%arena_slot == 1 .and. allocated(msg%arena_a)) then
            if (off >= 0_int64 .and. off <= sg%cap - 1_int64) &
               v = cp_get_i8(msg%arena_a, sg%pool_at + off)
         else if (sg%owned .and. sg%pool_chunk == 0 .and. sg%pool_at >= 0_int64 .and. &
                  msg%arena_slot == 2 .and. allocated(msg%arena_b)) then
            if (off >= 0_int64 .and. off <= sg%cap - 1_int64) &
               v = cp_get_i8(msg%arena_b, sg%pool_at + off)
         else
            call capnp_seg_view(sg, bytes, msg)
            if (associated(bytes)) then
               if (off >= 0_int64 .and. off <= size(bytes, kind=int64) - 1_int64) &
                  v = cp_get_i8(bytes, off)
            end if
         end if
      else
         call capnp_message_table(msg, segs)
         if (.not. associated(segs)) return
         if (idx < 1 .or. idx > msg%nsegs .or. idx > size(segs)) return
         call capnp_seg_view(segs(idx), bytes, msg)
         if (associated(bytes)) then
            if (off >= 0_int64 .and. off <= size(bytes, kind=int64) - 1_int64) &
               v = cp_get_i8(bytes, off)
         end if
      end if
   end subroutine wire_load_i8

   subroutine wire_store_i8(msg, idx, off, val, err)
      type(capnp_message_t), intent(inout), target :: msg
      integer, intent(in) :: idx
      integer(int64), intent(in) :: off
      integer(int8), intent(in) :: val
      integer, intent(inout) :: err
      type(capnp_segment_t), pointer :: sg, segs(:)
      integer(int8), pointer :: bytes(:)
      if (idx == 1 .and. msg%bump_gen /= 0_int64 .and. msg%bump_cap >= 0_int64) then
         if (bump_fast(msg)) then
            call cp_put_i8(msg%arena_a, off, val)
            return
         end if
      end if
      sg => null()
      if (msg%table_slot == 3) then
         if (idx >= 1 .and. idx <= msg%nsegs .and. idx <= size(msg%fix_a)) &
            sg => msg%fix_a(idx)
      else if (msg%table_slot == 1 .and. allocated(msg%slot_a)) then
         if (idx >= 1 .and. idx <= msg%nsegs .and. idx <= size(msg%slot_a)) &
            sg => msg%slot_a(idx)
      else if (msg%table_slot == 2 .and. allocated(msg%slot_b)) then
         if (idx >= 1 .and. idx <= msg%nsegs .and. idx <= size(msg%slot_b)) &
            sg => msg%slot_b(idx)
      end if
      if (associated(sg)) then
         if (sg%pool_at < 0_int64 .and. allocated(sg%loose)) then
            call cp_put_i8(sg%loose, off, val)
         else if (sg%owned .and. sg%pool_chunk == 0 .and. sg%pool_at >= 0_int64 .and. &
                  msg%arena_slot == 1 .and. allocated(msg%arena_a)) then
            call cp_put_i8(msg%arena_a, sg%pool_at + off, val)
         else if (sg%owned .and. sg%pool_chunk == 0 .and. sg%pool_at >= 0_int64 .and. &
                  msg%arena_slot == 2 .and. allocated(msg%arena_b)) then
            call cp_put_i8(msg%arena_b, sg%pool_at + off, val)
         else
            call capnp_seg_view(sg, bytes, msg)
            if (associated(bytes)) then
               call cp_put_i8(bytes, off, val)
            else
               err = CAPNP_ERR_BOUNDS
            end if
         end if
      else
         call capnp_message_table(msg, segs)
         if (.not. associated(segs)) then
            err = CAPNP_ERR_BOUNDS
         else if (idx < 1 .or. idx > msg%nsegs .or. idx > size(segs)) then
            err = CAPNP_ERR_BOUNDS
         else
            call capnp_seg_view(segs(idx), bytes, msg)
            if (associated(bytes)) then
               call cp_put_i8(bytes, off, val)
            else
               err = CAPNP_ERR_BOUNDS
            end if
         end if
      end if
   end subroutine wire_store_i8
   subroutine wire_load_i16(msg, idx, off, v)
      type(capnp_message_t), intent(in), target :: msg
      integer, intent(in) :: idx
      integer(int64), intent(in) :: off
      integer(int16), intent(out) :: v
      type(capnp_segment_t), pointer :: sg, segs(:)
      integer(int8), pointer :: bytes(:)
      v = 0_int16
      if (idx == 1 .and. msg%bump_gen /= 0_int64 .and. msg%bump_cap >= 0_int64 .and. &
          msg%arena_slot == 1 .and. allocated(msg%arena_a)) then
         if (msg%table_slot == 3) then
            if (msg%fix_a(1)%bump_at == msg%bump_gen) then
               if (off >= 0_int64 .and. off <= size(msg%arena_a, kind=int64) - 2_int64) &
                  v = cp_get_i16(msg%arena_a, off)
               return
            end if
         else if (msg%table_slot == 1 .and. allocated(msg%slot_a)) then
            if (size(msg%slot_a) >= 1) then
               if (msg%slot_a(1)%bump_at == msg%bump_gen) then
                  if (off >= 0_int64 .and. off <= size(msg%arena_a, kind=int64) - 2_int64) &
                     v = cp_get_i16(msg%arena_a, off)
                  return
               end if
            end if
         else if (msg%table_slot == 2 .and. allocated(msg%slot_b)) then
            if (size(msg%slot_b) >= 1) then
               if (msg%slot_b(1)%bump_at == msg%bump_gen) then
                  if (off >= 0_int64 .and. off <= size(msg%arena_a, kind=int64) - 2_int64) &
                     v = cp_get_i16(msg%arena_a, off)
                  return
               end if
            end if
         end if
      end if
      if (plain_arena(msg, idx, off, int(16/8, int64))) then
         v = cp_get_i16(msg%arena_a, off)
         return
      end if
      sg => null()
      if (msg%table_slot == 3) then
         if (idx >= 1 .and. idx <= msg%nsegs .and. idx <= size(msg%fix_a)) &
            sg => msg%fix_a(idx)
      else if (msg%table_slot == 1 .and. allocated(msg%slot_a)) then
         if (idx >= 1 .and. idx <= msg%nsegs .and. idx <= size(msg%slot_a)) &
            sg => msg%slot_a(idx)
      else if (msg%table_slot == 2 .and. allocated(msg%slot_b)) then
         if (idx >= 1 .and. idx <= msg%nsegs .and. idx <= size(msg%slot_b)) &
            sg => msg%slot_b(idx)
      end if
      if (associated(sg)) then
         if (sg%pool_at < 0_int64 .and. allocated(sg%loose)) then
            if (off >= 0_int64 .and. off <= size(sg%loose, kind=int64) - 2_int64) &
               v = cp_get_i16(sg%loose, off)
         else if (sg%owned .and. sg%pool_chunk == 0 .and. sg%pool_at >= 0_int64 .and. &
                  msg%arena_slot == 1 .and. allocated(msg%arena_a)) then
            if (off >= 0_int64 .and. off <= sg%cap - 2_int64) &
               v = cp_get_i16(msg%arena_a, sg%pool_at + off)
         else if (sg%owned .and. sg%pool_chunk == 0 .and. sg%pool_at >= 0_int64 .and. &
                  msg%arena_slot == 2 .and. allocated(msg%arena_b)) then
            if (off >= 0_int64 .and. off <= sg%cap - 2_int64) &
               v = cp_get_i16(msg%arena_b, sg%pool_at + off)
         else
            call capnp_seg_view(sg, bytes, msg)
            if (associated(bytes)) then
               if (off >= 0_int64 .and. off <= size(bytes, kind=int64) - 2_int64) &
                  v = cp_get_i16(bytes, off)
            end if
         end if
      else
         call capnp_message_table(msg, segs)
         if (.not. associated(segs)) return
         if (idx < 1 .or. idx > msg%nsegs .or. idx > size(segs)) return
         call capnp_seg_view(segs(idx), bytes, msg)
         if (associated(bytes)) then
            if (off >= 0_int64 .and. off <= size(bytes, kind=int64) - 2_int64) &
               v = cp_get_i16(bytes, off)
         end if
      end if
   end subroutine wire_load_i16

   subroutine wire_store_i16(msg, idx, off, val, err)
      type(capnp_message_t), intent(inout), target :: msg
      integer, intent(in) :: idx
      integer(int64), intent(in) :: off
      integer(int16), intent(in) :: val
      integer, intent(inout) :: err
      type(capnp_segment_t), pointer :: sg, segs(:)
      integer(int8), pointer :: bytes(:)
      if (idx == 1 .and. msg%bump_gen /= 0_int64 .and. msg%bump_cap >= 0_int64) then
         if (bump_fast(msg)) then
            call cp_put_i16(msg%arena_a, off, val)
            return
         end if
      end if
      sg => null()
      if (msg%table_slot == 3) then
         if (idx >= 1 .and. idx <= msg%nsegs .and. idx <= size(msg%fix_a)) &
            sg => msg%fix_a(idx)
      else if (msg%table_slot == 1 .and. allocated(msg%slot_a)) then
         if (idx >= 1 .and. idx <= msg%nsegs .and. idx <= size(msg%slot_a)) &
            sg => msg%slot_a(idx)
      else if (msg%table_slot == 2 .and. allocated(msg%slot_b)) then
         if (idx >= 1 .and. idx <= msg%nsegs .and. idx <= size(msg%slot_b)) &
            sg => msg%slot_b(idx)
      end if
      if (associated(sg)) then
         if (sg%pool_at < 0_int64 .and. allocated(sg%loose)) then
            call cp_put_i16(sg%loose, off, val)
         else if (sg%owned .and. sg%pool_chunk == 0 .and. sg%pool_at >= 0_int64 .and. &
                  msg%arena_slot == 1 .and. allocated(msg%arena_a)) then
            call cp_put_i16(msg%arena_a, sg%pool_at + off, val)
         else if (sg%owned .and. sg%pool_chunk == 0 .and. sg%pool_at >= 0_int64 .and. &
                  msg%arena_slot == 2 .and. allocated(msg%arena_b)) then
            call cp_put_i16(msg%arena_b, sg%pool_at + off, val)
         else
            call capnp_seg_view(sg, bytes, msg)
            if (associated(bytes)) then
               call cp_put_i16(bytes, off, val)
            else
               err = CAPNP_ERR_BOUNDS
            end if
         end if
      else
         call capnp_message_table(msg, segs)
         if (.not. associated(segs)) then
            err = CAPNP_ERR_BOUNDS
         else if (idx < 1 .or. idx > msg%nsegs .or. idx > size(segs)) then
            err = CAPNP_ERR_BOUNDS
         else
            call capnp_seg_view(segs(idx), bytes, msg)
            if (associated(bytes)) then
               call cp_put_i16(bytes, off, val)
            else
               err = CAPNP_ERR_BOUNDS
            end if
         end if
      end if
   end subroutine wire_store_i16
   subroutine wire_load_i32(msg, idx, off, v)
      type(capnp_message_t), intent(in), target :: msg
      integer, intent(in) :: idx
      integer(int64), intent(in) :: off
      integer(int32), intent(out) :: v
      type(capnp_segment_t), pointer :: sg, segs(:)
      integer(int8), pointer :: bytes(:)
      v = 0_int32
      if (idx == 1 .and. msg%bump_gen /= 0_int64 .and. msg%bump_cap >= 0_int64 .and. &
          msg%arena_slot == 1 .and. allocated(msg%arena_a)) then
         if (msg%table_slot == 3) then
            if (msg%fix_a(1)%bump_at == msg%bump_gen) then
               if (off >= 0_int64 .and. off <= size(msg%arena_a, kind=int64) - 4_int64) &
                  v = cp_get_i32(msg%arena_a, off)
               return
            end if
         else if (msg%table_slot == 1 .and. allocated(msg%slot_a)) then
            if (size(msg%slot_a) >= 1) then
               if (msg%slot_a(1)%bump_at == msg%bump_gen) then
                  if (off >= 0_int64 .and. off <= size(msg%arena_a, kind=int64) - 4_int64) &
                     v = cp_get_i32(msg%arena_a, off)
                  return
               end if
            end if
         else if (msg%table_slot == 2 .and. allocated(msg%slot_b)) then
            if (size(msg%slot_b) >= 1) then
               if (msg%slot_b(1)%bump_at == msg%bump_gen) then
                  if (off >= 0_int64 .and. off <= size(msg%arena_a, kind=int64) - 4_int64) &
                     v = cp_get_i32(msg%arena_a, off)
                  return
               end if
            end if
         end if
      end if
      if (plain_arena(msg, idx, off, int(32/8, int64))) then
         v = cp_get_i32(msg%arena_a, off)
         return
      end if
      sg => null()
      if (msg%table_slot == 3) then
         if (idx >= 1 .and. idx <= msg%nsegs .and. idx <= size(msg%fix_a)) &
            sg => msg%fix_a(idx)
      else if (msg%table_slot == 1 .and. allocated(msg%slot_a)) then
         if (idx >= 1 .and. idx <= msg%nsegs .and. idx <= size(msg%slot_a)) &
            sg => msg%slot_a(idx)
      else if (msg%table_slot == 2 .and. allocated(msg%slot_b)) then
         if (idx >= 1 .and. idx <= msg%nsegs .and. idx <= size(msg%slot_b)) &
            sg => msg%slot_b(idx)
      end if
      if (associated(sg)) then
         if (sg%pool_at < 0_int64 .and. allocated(sg%loose)) then
            if (off >= 0_int64 .and. off <= size(sg%loose, kind=int64) - 4_int64) &
               v = cp_get_i32(sg%loose, off)
         else if (sg%owned .and. sg%pool_chunk == 0 .and. sg%pool_at >= 0_int64 .and. &
                  msg%arena_slot == 1 .and. allocated(msg%arena_a)) then
            if (off >= 0_int64 .and. off <= sg%cap - 4_int64) &
               v = cp_get_i32(msg%arena_a, sg%pool_at + off)
         else if (sg%owned .and. sg%pool_chunk == 0 .and. sg%pool_at >= 0_int64 .and. &
                  msg%arena_slot == 2 .and. allocated(msg%arena_b)) then
            if (off >= 0_int64 .and. off <= sg%cap - 4_int64) &
               v = cp_get_i32(msg%arena_b, sg%pool_at + off)
         else
            call capnp_seg_view(sg, bytes, msg)
            if (associated(bytes)) then
               if (off >= 0_int64 .and. off <= size(bytes, kind=int64) - 4_int64) &
                  v = cp_get_i32(bytes, off)
            end if
         end if
      else
         call capnp_message_table(msg, segs)
         if (.not. associated(segs)) return
         if (idx < 1 .or. idx > msg%nsegs .or. idx > size(segs)) return
         call capnp_seg_view(segs(idx), bytes, msg)
         if (associated(bytes)) then
            if (off >= 0_int64 .and. off <= size(bytes, kind=int64) - 4_int64) &
               v = cp_get_i32(bytes, off)
         end if
      end if
   end subroutine wire_load_i32

   subroutine wire_store_i32(msg, idx, off, val, err)
      type(capnp_message_t), intent(inout), target :: msg
      integer, intent(in) :: idx
      integer(int64), intent(in) :: off
      integer(int32), intent(in) :: val
      integer, intent(inout) :: err
      type(capnp_segment_t), pointer :: sg, segs(:)
      integer(int8), pointer :: bytes(:)
      if (idx == 1 .and. msg%bump_gen /= 0_int64 .and. msg%bump_cap >= 0_int64) then
         if (bump_fast(msg)) then
            call cp_put_i32(msg%arena_a, off, val)
            return
         end if
      end if
      sg => null()
      if (msg%table_slot == 3) then
         if (idx >= 1 .and. idx <= msg%nsegs .and. idx <= size(msg%fix_a)) &
            sg => msg%fix_a(idx)
      else if (msg%table_slot == 1 .and. allocated(msg%slot_a)) then
         if (idx >= 1 .and. idx <= msg%nsegs .and. idx <= size(msg%slot_a)) &
            sg => msg%slot_a(idx)
      else if (msg%table_slot == 2 .and. allocated(msg%slot_b)) then
         if (idx >= 1 .and. idx <= msg%nsegs .and. idx <= size(msg%slot_b)) &
            sg => msg%slot_b(idx)
      end if
      if (associated(sg)) then
         if (sg%pool_at < 0_int64 .and. allocated(sg%loose)) then
            call cp_put_i32(sg%loose, off, val)
         else if (sg%owned .and. sg%pool_chunk == 0 .and. sg%pool_at >= 0_int64 .and. &
                  msg%arena_slot == 1 .and. allocated(msg%arena_a)) then
            call cp_put_i32(msg%arena_a, sg%pool_at + off, val)
         else if (sg%owned .and. sg%pool_chunk == 0 .and. sg%pool_at >= 0_int64 .and. &
                  msg%arena_slot == 2 .and. allocated(msg%arena_b)) then
            call cp_put_i32(msg%arena_b, sg%pool_at + off, val)
         else
            call capnp_seg_view(sg, bytes, msg)
            if (associated(bytes)) then
               call cp_put_i32(bytes, off, val)
            else
               err = CAPNP_ERR_BOUNDS
            end if
         end if
      else
         call capnp_message_table(msg, segs)
         if (.not. associated(segs)) then
            err = CAPNP_ERR_BOUNDS
         else if (idx < 1 .or. idx > msg%nsegs .or. idx > size(segs)) then
            err = CAPNP_ERR_BOUNDS
         else
            call capnp_seg_view(segs(idx), bytes, msg)
            if (associated(bytes)) then
               call cp_put_i32(bytes, off, val)
            else
               err = CAPNP_ERR_BOUNDS
            end if
         end if
      end if
   end subroutine wire_store_i32
   subroutine wire_load_i64(msg, idx, off, v)
      type(capnp_message_t), intent(in), target :: msg
      integer, intent(in) :: idx
      integer(int64), intent(in) :: off
      integer(int64), intent(out) :: v
      type(capnp_segment_t), pointer :: sg, segs(:)
      integer(int8), pointer :: bytes(:)
      v = 0_int64
      if (idx == 1 .and. msg%bump_gen /= 0_int64 .and. msg%bump_cap >= 0_int64 .and. &
          msg%arena_slot == 1 .and. allocated(msg%arena_a)) then
         if (msg%table_slot == 3) then
            if (msg%fix_a(1)%bump_at == msg%bump_gen) then
               if (off >= 0_int64 .and. off <= size(msg%arena_a, kind=int64) - 8_int64) &
                  v = cp_get_i64(msg%arena_a, off)
               return
            end if
         else if (msg%table_slot == 1 .and. allocated(msg%slot_a)) then
            if (size(msg%slot_a) >= 1) then
               if (msg%slot_a(1)%bump_at == msg%bump_gen) then
                  if (off >= 0_int64 .and. off <= size(msg%arena_a, kind=int64) - 8_int64) &
                     v = cp_get_i64(msg%arena_a, off)
                  return
               end if
            end if
         else if (msg%table_slot == 2 .and. allocated(msg%slot_b)) then
            if (size(msg%slot_b) >= 1) then
               if (msg%slot_b(1)%bump_at == msg%bump_gen) then
                  if (off >= 0_int64 .and. off <= size(msg%arena_a, kind=int64) - 8_int64) &
                     v = cp_get_i64(msg%arena_a, off)
                  return
               end if
            end if
         end if
      end if
      if (plain_arena(msg, idx, off, int(64/8, int64))) then
         v = cp_get_i64(msg%arena_a, off)
         return
      end if
      sg => null()
      if (msg%table_slot == 3) then
         if (idx >= 1 .and. idx <= msg%nsegs .and. idx <= size(msg%fix_a)) &
            sg => msg%fix_a(idx)
      else if (msg%table_slot == 1 .and. allocated(msg%slot_a)) then
         if (idx >= 1 .and. idx <= msg%nsegs .and. idx <= size(msg%slot_a)) &
            sg => msg%slot_a(idx)
      else if (msg%table_slot == 2 .and. allocated(msg%slot_b)) then
         if (idx >= 1 .and. idx <= msg%nsegs .and. idx <= size(msg%slot_b)) &
            sg => msg%slot_b(idx)
      end if
      if (associated(sg)) then
         if (sg%pool_at < 0_int64 .and. allocated(sg%loose)) then
            if (off >= 0_int64 .and. off <= size(sg%loose, kind=int64) - 8_int64) &
               v = cp_get_i64(sg%loose, off)
         else if (sg%owned .and. sg%pool_chunk == 0 .and. sg%pool_at >= 0_int64 .and. &
                  msg%arena_slot == 1 .and. allocated(msg%arena_a)) then
            if (off >= 0_int64 .and. off <= sg%cap - 8_int64) &
               v = cp_get_i64(msg%arena_a, sg%pool_at + off)
         else if (sg%owned .and. sg%pool_chunk == 0 .and. sg%pool_at >= 0_int64 .and. &
                  msg%arena_slot == 2 .and. allocated(msg%arena_b)) then
            if (off >= 0_int64 .and. off <= sg%cap - 8_int64) &
               v = cp_get_i64(msg%arena_b, sg%pool_at + off)
         else
            call capnp_seg_view(sg, bytes, msg)
            if (associated(bytes)) then
               if (off >= 0_int64 .and. off <= size(bytes, kind=int64) - 8_int64) &
                  v = cp_get_i64(bytes, off)
            end if
         end if
      else
         call capnp_message_table(msg, segs)
         if (.not. associated(segs)) return
         if (idx < 1 .or. idx > msg%nsegs .or. idx > size(segs)) return
         call capnp_seg_view(segs(idx), bytes, msg)
         if (associated(bytes)) then
            if (off >= 0_int64 .and. off <= size(bytes, kind=int64) - 8_int64) &
               v = cp_get_i64(bytes, off)
         end if
      end if
   end subroutine wire_load_i64

   subroutine wire_store_i64(msg, idx, off, val, err)
      type(capnp_message_t), intent(inout), target :: msg
      integer, intent(in) :: idx
      integer(int64), intent(in) :: off
      integer(int64), intent(in) :: val
      integer, intent(inout) :: err
      type(capnp_segment_t), pointer :: sg, segs(:)
      integer(int8), pointer :: bytes(:)
      if (idx == 1 .and. msg%bump_gen /= 0_int64 .and. msg%bump_cap >= 0_int64) then
         if (bump_fast(msg)) then
            call cp_put_i64(msg%arena_a, off, val)
            return
         end if
      end if
      sg => null()
      if (msg%table_slot == 3) then
         if (idx >= 1 .and. idx <= msg%nsegs .and. idx <= size(msg%fix_a)) &
            sg => msg%fix_a(idx)
      else if (msg%table_slot == 1 .and. allocated(msg%slot_a)) then
         if (idx >= 1 .and. idx <= msg%nsegs .and. idx <= size(msg%slot_a)) &
            sg => msg%slot_a(idx)
      else if (msg%table_slot == 2 .and. allocated(msg%slot_b)) then
         if (idx >= 1 .and. idx <= msg%nsegs .and. idx <= size(msg%slot_b)) &
            sg => msg%slot_b(idx)
      end if
      if (associated(sg)) then
         if (sg%pool_at < 0_int64 .and. allocated(sg%loose)) then
            call cp_put_i64(sg%loose, off, val)
         else if (sg%owned .and. sg%pool_chunk == 0 .and. sg%pool_at >= 0_int64 .and. &
                  msg%arena_slot == 1 .and. allocated(msg%arena_a)) then
            call cp_put_i64(msg%arena_a, sg%pool_at + off, val)
         else if (sg%owned .and. sg%pool_chunk == 0 .and. sg%pool_at >= 0_int64 .and. &
                  msg%arena_slot == 2 .and. allocated(msg%arena_b)) then
            call cp_put_i64(msg%arena_b, sg%pool_at + off, val)
         else
            call capnp_seg_view(sg, bytes, msg)
            if (associated(bytes)) then
               call cp_put_i64(bytes, off, val)
            else
               err = CAPNP_ERR_BOUNDS
            end if
         end if
      else
         call capnp_message_table(msg, segs)
         if (.not. associated(segs)) then
            err = CAPNP_ERR_BOUNDS
         else if (idx < 1 .or. idx > msg%nsegs .or. idx > size(segs)) then
            err = CAPNP_ERR_BOUNDS
         else
            call capnp_seg_view(segs(idx), bytes, msg)
            if (associated(bytes)) then
               call cp_put_i64(bytes, off, val)
            else
               err = CAPNP_ERR_BOUNDS
            end if
         end if
      end if
   end subroutine wire_store_i64


   !> Zero the object a live pointer word addresses. A null word is left alone.
   subroutine capnp_clear_slot(msg, seg, slot)
      type(capnp_message_t), intent(inout), target :: msg
      integer, intent(in) :: seg
      integer(int64), intent(in) :: slot
      type(capnp_ptr_t) :: keep
      keep%msg => null()
      keep%live_gen = 0
      call zero_slot_target(msg, seg, slot, keep)
   end subroutine capnp_clear_slot

   !> Zero the object currently addressed by a slot, unless `q` is that
   !> object (or lives inside it). layout.c++ allocate() line 485.
   subroutine zero_slot_target(msg, seg, slot, q)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_segment_t), pointer :: capnp__sg
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_message_t), intent(inout), target :: msg
      integer, intent(in) :: seg
      integer(int64), intent(in) :: slot
      type(capnp_ptr_t), intent(in) :: q
      integer(int64) :: w
      if (.not. span_ok(msg, seg, slot, 8_int64)) return
            if (seg == 1 .and. msg%table_slot == 3 .and. &
          msg%bump_gen /= 0_int64 .and. msg%bump_cap >= 0_int64 .and. &
          msg%arena_slot == 1 .and. allocated(msg%arena_a)) then
         if (msg%fix_a(1)%bump_at == msg%bump_gen .and. &
             slot >= 0_int64 .and. &
             slot <= size(msg%arena_a, kind=int64) - 8_int64) then
            w = cp_get_i64 (msg%arena_a, slot)
         else
            call wire_load_i64 (msg, seg, slot, w)
         end if
      else
         call wire_load_i64 (msg, seg, slot, w)
      end if
      if (w == 0_int64) return
      call zero_pointer_word(msg, seg, slot, w, 0, q)
   end subroutine zero_slot_target

   recursive subroutine write_ptr_slot(msg, sseg, slot, q, err, adopt)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:), capnp__sb2(:)
      type(capnp_message_t), intent(inout), target :: msg
      integer, intent(in) :: sseg
      integer(int64), intent(in) :: slot
      type(capnp_ptr_t), intent(in) :: q
      integer, intent(out) :: err
      logical, intent(in), optional :: adopt
      integer(int64) :: pad_off, capnp__w
      type(capnp_segment_t), pointer :: capnp__sg
      logical :: clear
      err = CAPNP_OK
      if (.not. msg%is_builder) then
         err = CAPNP_ERR_ARG
         return
      end if
      ! Drop the previous object before the slot word changes, matching
      ! layout.c++ allocate() which calls zeroObject on a live pointer.
      ! adopt=.true. only overwrites the word. Upgrade uses that after it
      ! has zeroed the old body itself, so the children stay put.
      clear = .true.
      if (present(adopt)) clear = .not. adopt
      if (clear) call zero_slot_target(msg, sseg, slot, q)
      if (q%kind == CAPNP_PK_NULL .or. .not. associated(q%msg)) then
         call capnp_message_table(msg, capnp__s1)
         call capnp_seg_view(capnp__s1(sseg), capnp__sb1, msg)
         call cp_put_i64(capnp__sb1, slot, 0_int64)
         return
      end if
      if (.not. associated(q%msg, msg)) then
         ! Cross-message reference: deep-copy the object into this message
         ! (capnp C++ set() semantics), then link locally.
         call capnp_message_table(msg, capnp__s1)
         call capnp_seg_view(capnp__s1(sseg), capnp__sb1, msg)
         call cp_put_i64(capnp__sb1, slot, 0_int64)
         block
            type(capnp_ptr_t) :: c
            c = copy_depth(msg, q, q%depth, sseg, err)
            if (err < 0) err = CAPNP_ERR_KIND
            if (err /= CAPNP_OK) return
            call write_ptr_slot(msg, sseg, slot, c, err)
         end block
         return
      end if
      if (q%kind == CAPNP_PK_CAP) then
         call capnp_message_table(msg, capnp__s1)
         call capnp_seg_view(capnp__s1(sseg), capnp__sb1, msg)
         call cp_put_i64(capnp__sb1, slot, wp_make_cap(q%capidx))
         return
      end if
      if (q%seg == sseg) then
         capnp__w = local_ptr_word(q, slot/8_int64)
               if (sseg == 1 .and. msg%table_slot == 3 .and. &
          msg%bump_gen /= 0_int64 .and. msg%bump_cap >= 0_int64 .and. &
          msg%fix_a(1)%bump_at == msg%bump_gen) then
         call cp_put_i64 (msg%arena_a, slot, capnp__w)
      else
         call wire_store_i64 (msg, sseg, slot, capnp__w, err)
      end if
      else
         ! A pad reserved in front of the object is used first. Otherwise
         ! word 0 of a segment opened for this object is that pad. Any
         ! other far pointer allocates one. Wire segment ids are 0-based.
         call capnp_message_table(msg, capnp__s1)
         if (capnp_arena_take_pad(msg, q%seg, object_start_word(q) - 1_int64, pad_off)) then
            err = CAPNP_OK
         else if (capnp__s1(q%seg)%far_pad .and. object_start_word(q) == 1_int64) then
            pad_off = 0_int64
            capnp__s1(q%seg)%far_pad = .false.
            err = CAPNP_OK
         else
            call capnp_arena_alloc_in(msg, q%seg, 1_int64, pad_off, err)
            if (err /= CAPNP_OK) return
         end if
         call capnp_message_table(msg, capnp__s1)
         call capnp_seg_view(capnp__s1(q%seg), capnp__sb2, msg)
         call cp_put_i64(capnp__sb2, pad_off, local_ptr_word(q, pad_off/8_int64))
         call capnp_message_table(msg, capnp__s1)
         call capnp_seg_view(capnp__s1(sseg), capnp__sb1, msg)
         call cp_put_i64(capnp__sb1, slot, &
                         wp_make_far(.false., pad_off/8_int64, int(q%seg - 1, int64)))
      end if
   end subroutine write_ptr_slot

   !> Byte address of element i viewed as a want_bits scalar. A
   !> matching-width primitive list addresses the element directly; a
   !> composite list downgrades to field @0 of each element (list-upgrade
   !> rules); anything else is a kind error.
   function list_elem_base(p, i, want_bits, err) result(base)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: i
      integer, intent(in) :: want_bits
      integer, intent(out) :: err
      integer(int64) :: base
      err = CAPNP_OK
      base = 0_int64
      if (p%kind /= CAPNP_PK_LIST .or. .not. associated(p%msg)) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (i < 0_int64 .or. i >= p%nelem) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      ! A primitive list may be stored wider than the schema type. The
      ! value is the low-order bytes of each element (layout.c++ requires
      ! dataSize >= expected). A narrower list, a pointer list, and a
      ! pointer-only composite are kind errors.
      if (wider_data_step(p%esize) >= want_bits .and. wider_data_step(p%esize) > 0) then
         base = p%off + i*int(wider_data_step(p%esize)/8, int64)
      else if (p%esize == CAPNP_SZ_COMPOSITE .and. p%dwords >= 1) then
         base = p%off + i*int(p%dwords + p%pwords, int64)*8_int64
      else
         err = CAPNP_ERR_KIND
      end if
   end function list_elem_base

   !> Byte stride, in bits, of a data element that can widen. Zero when
   !> the size is void, bit, pointer, or composite.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function wider_data_step(esize) result(bits)
      integer, intent(in) :: esize
      integer :: bits
      select case (esize)
      case (CAPNP_SZ_BYTE, CAPNP_SZ_TWO, CAPNP_SZ_FOUR, CAPNP_SZ_EIGHT)
         bits = capnp_list_step_bits(esize)
      case default
         bits = 0
      end select
   end function wider_data_step

   !> True when the host stores multi-byte integers little-endian.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function host_little() result(le)
      logical :: le
      integer(int16) :: one
      integer(int8) :: raw(2)
      one = 1_int16
      raw = transfer(one, raw)
      le = raw(1) == 1_int8
   end function host_little

   !> Byte stride of a primitive element, or -1 when the list cannot hold one.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function list_data_stride(p, want_bits) result(step)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: want_bits
      integer(int64) :: step
      integer :: bits
      step = -1_int64
      if (p%kind /= CAPNP_PK_LIST .or. .not. associated(p%msg)) return
      bits = wider_data_step(p%esize)
      if (bits >= want_bits .and. bits > 0) then
         step = int(bits/8, int64)
      else if (p%esize == CAPNP_SZ_COMPOSITE .and. p%dwords >= 1) then
         step = int(p%dwords + p%pwords, int64)*8_int64
      end if
   end function list_data_stride

   !> True when [offset, offset + count) sits inside a list of nelem elements.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function slice_in_range(nelem, offset, count) result(ok)
      integer(int64), intent(in) :: nelem, offset, count
      logical :: ok
      ok = .false.
      if (offset < 0_int64 .or. offset > nelem) return
      if (count > nelem - offset) return
      ok = .true.
   end function slice_in_range

   !> True when the list body can be addressed in its segment.
   ! Segment bytes for a bulk copy. Segment 1's plain prefix is arena_a.
   function slice_bytes(p) result(bytes)
      type(capnp_ptr_t), intent(in) :: p
      integer(int8), pointer :: bytes(:)
      type(capnp_segment_t), pointer :: segs(:)
      bytes => null()
      if (.not. associated(p%msg)) return
      if (p%seg < 1 .or. p%seg > p%msg%nsegs) return
      if (p%seg == 1 .and. bump_fast(p%msg) .and. p%msg%arena_slot == 1 .and. &
          allocated(p%msg%arena_a)) then
         bytes => p%msg%arena_a
         return
      end if
      call capnp_message_table(p%msg, segs)
      if (.not. associated(segs)) return
      if (p%seg > size(segs)) return
      call capnp_seg_view(segs(p%seg), bytes, p%msg)
   end function slice_bytes

   function list_seg_ok(p) result(ok)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: p
      logical :: ok
      ok = associated(p%msg)
      if (.not. ok) return
      if (p%seg < 1 .or. p%seg > p%msg%nsegs) then
         ok = .false.
         return
      end if
      ! The prefix is arena_a. The association test does not build a view.
      if (p%seg == 1 .and. bump_fast(p%msg) .and. p%msg%arena_slot == 1 .and. &
          allocated(p%msg%arena_a)) then
         ok = .true.
         return
      end if
      call capnp_message_table(p%msg, capnp__s1)
      ok = associated(capnp__s1)
      if (.not. ok) return
      if (p%seg > size(capnp__s1)) then
         ok = .false.
         return
      end if
      call capnp_seg_view(capnp__s1(p%seg), capnp__sb1, p%msg)
      ok = associated(capnp__sb1)
   end function list_seg_ok

   !> True when bool element reads accept this list.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function bool_list_readable(p) result(ok)
      type(capnp_ptr_t), intent(in) :: p
      logical :: ok
      ok = p%kind == CAPNP_PK_LIST .and. associated(p%msg)
      if (.not. ok) return
      ok = p%esize == CAPNP_SZ_BIT .or. wider_data_step(p%esize) > 0
   end function bool_list_readable

   !> True when a bulk primitive read can address every element. Checked
   !> once, before the host array is allocated.
   function bulk_elem_ok(p, want_bits) result(ok)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: want_bits
      logical :: ok
      ok = .false.
      if (p%kind /= CAPNP_PK_LIST .or. .not. associated(p%msg)) return
      if (p%esize == CAPNP_SZ_PTR) return
      if (p%esize == CAPNP_SZ_COMPOSITE .and. p%dwords >= 1) then
         ok = .true.
      else if (capnp_list_step_bits(p%esize) >= want_bits .and. &
               capnp_list_step_bits(p%esize) > 0) then
         ! layout.c++ accepts a primitive element at least as wide as the
         ! schema type and reads the low-order bytes.
         ok = .true.
      end if
   end function bulk_elem_ok

   ! ------------------------------------------------------------------
   ! Primitive struct fields. Reads past the data section return the
   ! default (spec: short structs from older schema versions). Writes past
   ! the data section are errors. Defaults XOR onto the wire.
   ! ------------------------------------------------------------------


   subroutine capnp_word_cold(msg, seg, off, nbytes, raw, base, hit)
      type(capnp_message_t), intent(in), target :: msg
      integer, intent(in) :: seg
      integer(int64), intent(in) :: off, nbytes
      integer(int8), pointer, intent(out) :: raw(:)
      integer(int64), intent(out) :: base
      logical, intent(out) :: hit
      type(capnp_segment_t), pointer :: segs(:)
      integer(int8), pointer :: bytes(:)
      integer(int64) :: nlen, nview
      integer(c_intptr_t) :: addr
      hit = .false.
      raw => null()
      base = 0_int64
      if (seg < 1 .or. seg > msg%nsegs) return
      if (off < 0_int64 .or. nbytes < 0_int64) return
      if (seg == 1 .and. msg%table_slot == 3) then
         if (msg%bump_gen /= 0_int64 .and. msg%bump_len >= 0_int64) then
            if (msg%fix_a(1)%bump_at == msg%bump_gen) then
               nlen = msg%bump_len
            else
               nlen = capnp_seg_len(msg, seg)
            end if
         else
            nlen = capnp_seg_len(msg, seg)
         end if
      else
         nlen = capnp_seg_len(msg, seg)
      end if
      if (off > nlen) return
      if (nbytes > nlen - off) return
      call capnp_message_table(msg, segs)
      if (.not. associated(segs)) return
      if (seg > size(segs)) return
      call capnp_seg_view(segs(seg), bytes, msg)
      if (.not. associated(bytes)) return
      if (lbound(bytes, 1) /= 0) return
      nview = size(bytes, kind=int64)
      if (nview < 1_int64) return
      if (off > nview) return
      if (nbytes > nview - off) return
      if (iand(off, 7_int64) /= 0_int64) return
      addr = transfer(c_loc(bytes(0_int64)), 0_c_intptr_t)
      if (iand(addr, 7_c_intptr_t) /= 0) return
      raw => bytes
      base = off
      hit = .true.
   end subroutine capnp_word_cold





   function capnp_get_i8 (p, off, default) result(v)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: off
      integer(int8), intent(in), optional :: default
      integer(int8) :: v, d, w
      integer(int64) :: nb, nlen, at
      d = 0_int8
      if (present(default)) d = default
      v = d
      if (p%esize == unread_esize .or. .not. cp_host_le) then
         v = capnp_get_i8_slow(p, off, default)
         return
      end if
      if (p%kind /= CAPNP_PK_STRUCT .or. .not. associated(p%msg)) return
      if (off < 0_int64) return
      if (p%live_gen /= p%msg%live_gen .or. p%frozen) then
         v = capnp_get_i8_slow(p, off, default)
         return
      end if
      if (p%dbits >= 0_int64) then
         if (p%dbits < 1_int64*8_int64 .or. &
             off > (p%dbits - 1_int64*8_int64)/8_int64) return
         nb = (p%dbits + 7_int64)/8_int64
      else
         if (int(p%dwords, int64)*64_int64 < 1_int64*8_int64 .or. &
             off > (int(p%dwords, int64)*64_int64 - 1_int64*8_int64)/8_int64) &
            return
         nb = int(p%dwords + p%pwords, int64)*8_int64
      end if
      if (p%msg%table_slot == 3 .and. p%seg >= 1) then
         if (p%seg <= p%msg%nsegs .and. p%seg <= size(p%msg%fix_a)) then
            if (p%off >= 0_int64 .and. p%off <= huge(1_int64) - off) then
               at = p%off + off
               if (p%seg > 1) then
                  if (p%msg%fix_a(p%seg)%pool_at < 0_int64) then
                     if (allocated(p%msg%fix_a(p%seg)%loose)) then
                        nlen = p%msg%fix_a(p%seg)%len
                        if (p%off <= nlen) then
                           if (nb <= nlen - p%off) then
                              if (nlen >= int(1, int64)) then
                                 if (at <= nlen - int(1, int64)) then
                                    if (iand(at, int(1 - 1, int64)) == 0_int64) then
                                       w = p%msg%fix_a(p%seg)%loose(at)
                                       v = ieor(w, d)
                                       return
                                    end if
                                 end if
                              end if
                           end if
                        end if
                     end if
                  end if
               else if (p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 8_int64) then
                  if (p%msg%bump_len >= 0_int64 .and. p%msg%bump_len <= p%msg%bump_cap) then
                     if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
                        if (p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
                           nlen = p%msg%bump_len
                           if (p%off <= nlen) then
                              if (nb <= nlen - p%off) then
                                 if (nlen >= int(1, int64)) then
                                    if (at <= nlen - int(1, int64)) then
                                       if (iand(at, int(1 - 1, int64)) == 0_int64) then
                                          w = p%msg%arena_a(at)
                                          v = ieor(w, d)
                                          return
                                       end if
                                    end if
                                 end if
                              end if
                           end if
                        end if
                     end if
                  end if
               end if
            end if
         end if
      end if
            if (p%seg == 1 .and. p%msg%table_slot == 3 .and. &
          p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 0_int64 .and. &
          p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
         if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen .and. &
             p%off + off >= 0_int64 .and. &
             p%off + off <= size(p%msg%arena_a, kind=int64) - 1_int64) then
            w = cp_get_i8 (p%msg%arena_a, p%off + off)
         else
            call wire_load_i8 (p%msg, p%seg, p%off + off, w)
         end if
      else
         call wire_load_i8 (p%msg, p%seg, p%off + off, w)
      end if
      v = ieor(w, d)
   end function capnp_get_i8

   recursive function capnp_get_i8_slow (p, off, default) result(v)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_segment_t), pointer :: capnp__sg
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: off
      integer(int8), intent(in), optional :: default
      integer(int8) :: v, d, capnp__w
      integer(int8), pointer :: capnp__raw(:)
      integer(int64) :: capnp__base, capnp__at, capnp__nb
      logical :: capnp__hit
      if (p%esize == unread_esize) then
         v = capnp_get_i8_slow(opened(p), off, default)
         return
      end if
      d = 0_int8
      if (present(default)) d = default
      v = d
      if (p%kind /= CAPNP_PK_STRUCT .or. .not. associated(p%msg)) return
      if (off < 0_int64) return
      if (p%dbits >= 0_int64) then
         if (p%dbits < 1_int64*8_int64 .or. off > (p%dbits - 1_int64*8_int64)/8_int64) return
      else
         if (int(p%dwords, int64)*64_int64 < 1_int64*8_int64 .or. &
             off > (int(p%dwords, int64)*64_int64 - 1_int64*8_int64)/8_int64) return
      end if
      if (cp_host_le .and. .not. stale_handle(p) .and. .not. p%frozen) then
         if (p%dbits >= 0_int64) then
            capnp__nb = (p%dbits + 7_int64) / 8_int64
         else
            capnp__nb = int(p%dwords + p%pwords, int64) * 8_int64
         end if
               capnp__hit = .false.
      capnp__raw => null()
      capnp__base = 0_int64
      if (p%msg%table_slot == 3 .and. p%seg >= 1) then
         if (p%seg <= p%msg%nsegs .and. p%seg <= size(p%msg%fix_a)) then
            if (p%off >= 0_int64 .and. capnp__nb >= 0_int64) then
               if (p%seg > 1) then
                  if (p%msg%fix_a(p%seg)%pool_at < 0_int64) then
                     if (allocated(p%msg%fix_a(p%seg)%loose)) then
                        if (p%off <= p%msg%fix_a(p%seg)%len) then
                           if (capnp__nb <= p%msg%fix_a(p%seg)%len - p%off) then
                              capnp__raw => p%msg%fix_a(p%seg)%loose
                              capnp__base = p%off
                              capnp__hit = .true.
                           end if
                        end if
                     end if
                  end if
               else if (p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 8_int64) then
                  if (p%msg%bump_len >= 0_int64 .and. p%msg%bump_len <= p%msg%bump_cap) then
                     if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
                        if (p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
                           if (p%off <= p%msg%bump_len) then
                              if (capnp__nb <= p%msg%bump_len - p%off) then
                                 capnp__raw => p%msg%arena_a
                                 capnp__base = p%off
                                 capnp__hit = .true.
                              end if
                           end if
                        end if
                     end if
                  end if
               end if
            end if
         end if
      end if
      if (.not. capnp__hit) call capnp_word_cold(p%msg, p%seg, p%off, capnp__nb, &
                                               capnp__raw, capnp__base, capnp__hit)
         if (capnp__hit) then
            capnp__at = capnp__base + off
            if (capnp__at >= 0_int64) then
               if (capnp__at <= size(capnp__raw, kind=int64)) then
                  if (iand(capnp__at, int(1 - 1, int64)) == 0_int64) then
                     if (int(1, int64) <= size(capnp__raw, kind=int64) - capnp__at) then
                        v = ieor(capnp__raw(capnp__at), d)
                        return
                     end if
                  end if
               end if
            end if
         end if
      end if
            if (p%seg == 1 .and. p%msg%table_slot == 3 .and. &
          p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 0_int64 .and. &
          p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
         if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen .and. &
             p%off + off >= 0_int64 .and. &
             p%off + off <= size(p%msg%arena_a, kind=int64) - 1_int64) then
            capnp__w = cp_get_i8 (p%msg%arena_a, p%off + off)
         else
            call wire_load_i8 (p%msg, p%seg, p%off + off, capnp__w)
         end if
      else
         call wire_load_i8 (p%msg, p%seg, p%off + off, capnp__w)
      end if
      v = ieor(capnp__w, d)
   end function capnp_get_i8_slow

   subroutine capnp_set_i8 (p, off, v, err, default)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: off
      integer(int8), intent(in) :: v
      integer, intent(out) :: err
      integer(int8), intent(in), optional :: default
      integer(int8) :: d, w
      integer(int64) :: nb, nlen, at
      if (p%esize == unread_esize .or. .not. cp_host_le) then
         call capnp_set_i8_slow(p, off, v, err, default)
         return
      end if
      err = CAPNP_OK
      if (p%frozen) then
         err = CAPNP_ERR_ARG
         return
      end if
      d = 0_int8
      if (present(default)) d = default
      if (p%kind /= CAPNP_PK_STRUCT .or. .not. associated(p%msg)) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (p%live_gen /= p%msg%live_gen) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (off < 0_int64) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (p%dbits >= 0_int64) then
         if (p%dbits < 1_int64*8_int64 .or. &
             off > (p%dbits - 1_int64*8_int64)/8_int64) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         nb = (p%dbits + 7_int64)/8_int64
      else
         if (int(p%dwords, int64)*64_int64 < 1_int64*8_int64 .or. &
             off > (int(p%dwords, int64)*64_int64 - 1_int64*8_int64)/8_int64) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         nb = int(p%dwords + p%pwords, int64)*8_int64
      end if
      w = ieor(v, d)
      if (p%msg%table_slot == 3 .and. p%seg >= 1) then
         if (p%seg <= p%msg%nsegs .and. p%seg <= size(p%msg%fix_a)) then
            if (p%off >= 0_int64 .and. p%off <= huge(1_int64) - off) then
               at = p%off + off
               if (p%seg > 1) then
                  if (p%msg%fix_a(p%seg)%pool_at < 0_int64) then
                     if (allocated(p%msg%fix_a(p%seg)%loose)) then
                        nlen = p%msg%fix_a(p%seg)%len
                        if (p%off <= nlen) then
                           if (nb <= nlen - p%off) then
                              if (nlen >= int(1, int64)) then
                                 if (at <= nlen - int(1, int64)) then
                                    if (iand(at, int(1 - 1, int64)) == 0_int64) then
                                       p%msg%fix_a(p%seg)%loose(at) = w
                                       return
                                    end if
                                 end if
                              end if
                           end if
                        end if
                     end if
                  end if
               else if (p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 8_int64) then
                  if (p%msg%bump_len >= 0_int64 .and. p%msg%bump_len <= p%msg%bump_cap) then
                     if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
                        if (p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
                           nlen = p%msg%bump_len
                           if (p%off <= nlen) then
                              if (nb <= nlen - p%off) then
                                 if (nlen >= int(1, int64)) then
                                    if (at <= nlen - int(1, int64)) then
                                       if (iand(at, int(1 - 1, int64)) == 0_int64) then
                                          p%msg%arena_a(at) = w
                                          return
                                       end if
                                    end if
                                 end if
                              end if
                           end if
                        end if
                     end if
                  end if
               end if
            end if
         end if
      end if
      call capnp_set_i8_slow(p, off, v, err, default)
   end subroutine capnp_set_i8

   recursive subroutine capnp_set_i8_slow (p, off, v, err, default)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_segment_t), pointer :: capnp__sg
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: off
      integer(int8), intent(in) :: v
      integer, intent(out) :: err
      integer(int8), intent(in), optional :: default
      integer(int8) :: d, capnp__w
      integer(int8), pointer :: capnp__raw(:)
      integer(int64) :: capnp__base, capnp__at, capnp__nb
      logical :: capnp__hit
      if (p%esize == unread_esize) then
         if (stale_handle(p)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         call capnp_set_i8_slow(opened(p), off, v, err, default)
         return
      end if
      err = CAPNP_OK
      if (p%frozen) then
         err = CAPNP_ERR_ARG
         return
      end if
      d = 0_int8
      if (present(default)) d = default
      if (p%kind /= CAPNP_PK_STRUCT .or. .not. associated(p%msg)) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (p%live_gen /= p%msg%live_gen) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (off < 0_int64) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (p%dbits >= 0_int64) then
         if (p%dbits < 1_int64*8_int64 .or. &
             off > (p%dbits - 1_int64*8_int64)/8_int64) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
      else if (int(p%dwords, int64)*64_int64 < 1_int64*8_int64 .or. &
               off > (int(p%dwords, int64)*64_int64 - 1_int64*8_int64)/8_int64) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      capnp__w = ieor(v, d)
      if (cp_host_le .and. .not. stale_handle(p) .and. .not. p%frozen) then
         if (p%dbits >= 0_int64) then
            capnp__nb = (p%dbits + 7_int64) / 8_int64
         else
            capnp__nb = int(p%dwords + p%pwords, int64) * 8_int64
         end if
               capnp__hit = .false.
      capnp__raw => null()
      capnp__base = 0_int64
      if (p%msg%table_slot == 3 .and. p%seg >= 1) then
         if (p%seg <= p%msg%nsegs .and. p%seg <= size(p%msg%fix_a)) then
            if (p%off >= 0_int64 .and. capnp__nb >= 0_int64) then
               if (p%seg > 1) then
                  if (p%msg%fix_a(p%seg)%pool_at < 0_int64) then
                     if (allocated(p%msg%fix_a(p%seg)%loose)) then
                        if (p%off <= p%msg%fix_a(p%seg)%len) then
                           if (capnp__nb <= p%msg%fix_a(p%seg)%len - p%off) then
                              capnp__raw => p%msg%fix_a(p%seg)%loose
                              capnp__base = p%off
                              capnp__hit = .true.
                           end if
                        end if
                     end if
                  end if
               else if (p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 8_int64) then
                  if (p%msg%bump_len >= 0_int64 .and. p%msg%bump_len <= p%msg%bump_cap) then
                     if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
                        if (p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
                           if (p%off <= p%msg%bump_len) then
                              if (capnp__nb <= p%msg%bump_len - p%off) then
                                 capnp__raw => p%msg%arena_a
                                 capnp__base = p%off
                                 capnp__hit = .true.
                              end if
                           end if
                        end if
                     end if
                  end if
               end if
            end if
         end if
      end if
      if (.not. capnp__hit) call capnp_word_cold(p%msg, p%seg, p%off, capnp__nb, &
                                               capnp__raw, capnp__base, capnp__hit)
         if (capnp__hit) then
            capnp__at = capnp__base + off
            if (capnp__at >= 0_int64) then
               if (capnp__at <= size(capnp__raw, kind=int64)) then
                  if (iand(capnp__at, int(1 - 1, int64)) == 0_int64) then
                     if (int(1, int64) <= size(capnp__raw, kind=int64) - capnp__at) then
                        capnp__raw(capnp__at) = capnp__w
                        return
                     end if
                  end if
               end if
            end if
         end if
      end if
      call store_live(p, err)
      if (err /= CAPNP_OK) return
            if (p%seg == 1 .and. p%msg%table_slot == 3 .and. &
          p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 0_int64 .and. &
          p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
         call cp_put_i8 (p%msg%arena_a, p%off + off, capnp__w)
      else
         call wire_store_i8 (p%msg, p%seg, p%off + off, capnp__w, err)
      end if
   end subroutine capnp_set_i8_slow



   function capnp_list_get_i8 (p, i, err) result(v)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: i
      integer, intent(out) :: err
      integer(int8) :: v
      integer(int64) :: nlen, at
      err = CAPNP_OK
      v = 0_int8
      if (associated(p%msg) .and. cp_host_le) then
         if (p%live_gen == p%msg%live_gen .and. .not. p%frozen) then
            if (p%kind == CAPNP_PK_LIST .and. p%esize == CAPNP_SZ_BYTE) then
               if (i >= 0_int64 .and. i < p%nelem) then
                  if (p%msg%table_slot == 3 .and. p%seg <= p%msg%nsegs) then
                     if (p%off >= 0_int64) then
                        if (p%seg == 2) then
                           if (p%msg%fix_a(2)%pool_at < 0_int64) then
                              if (allocated(p%msg%fix_a(2)%loose)) then
                                 nlen = p%msg%fix_a(2)%len
                                 if (p%off <= nlen) then
                                    if (p%nelem <= iand(nlen - p%off, -8_int64)/int(1, int64)) then
                                       at = p%off + i*int(1, int64)
                                       v = p%msg%fix_a(2)%loose(at)
                                       return
                                    end if
                                 end if
                              end if
                           end if
                        else if (p%seg == 1) then
                           if (p%msg%bump_gen /= 0_int64 .and. p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
                              if (p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
                                 nlen = p%msg%bump_len
                                 if (nlen <= p%msg%bump_cap .and. p%off <= nlen) then
                                    if (p%nelem <= iand(nlen - p%off, -8_int64)/int(1, int64)) then
                                       at = p%off + i*int(1, int64)
                                       v = p%msg%arena_a(at)
                                       return
                                    end if
                                 end if
                              end if
                           end if
                        end if
                     end if
                  end if
               end if
            end if
         end if
      end if
      v = capnp_list_get_i8_slow(p, i, err)
   end function capnp_list_get_i8

   subroutine capnp_list_set_i8 (p, i, v, err)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: i
      integer(int8), intent(in) :: v
      integer, intent(out) :: err
      integer(int64) :: nlen, at
      err = CAPNP_OK
      if (associated(p%msg) .and. cp_host_le) then
         if (p%live_gen == p%msg%live_gen .and. .not. p%frozen) then
            if (p%kind == CAPNP_PK_LIST .and. p%esize == CAPNP_SZ_BYTE) then
               if (i >= 0_int64 .and. i < p%nelem) then
                  if (p%msg%table_slot == 3 .and. p%seg <= p%msg%nsegs) then
                     if (p%off >= 0_int64) then
                        if (p%seg == 2) then
                           if (p%msg%fix_a(2)%pool_at < 0_int64) then
                              if (allocated(p%msg%fix_a(2)%loose)) then
                                 nlen = p%msg%fix_a(2)%len
                                 if (p%off <= nlen) then
                                    if (p%nelem <= iand(nlen - p%off, -8_int64)/int(1, int64)) then
                                       at = p%off + i*int(1, int64)
                                       p%msg%fix_a(2)%loose(at) = v
                                       return
                                    end if
                                 end if
                              end if
                           end if
                        else if (p%seg == 1) then
                           if (p%msg%bump_gen /= 0_int64 .and. p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
                              if (p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
                                 nlen = p%msg%bump_len
                                 if (nlen <= p%msg%bump_cap .and. p%off <= nlen) then
                                    if (p%nelem <= iand(nlen - p%off, -8_int64)/int(1, int64)) then
                                       at = p%off + i*int(1, int64)
                                       p%msg%arena_a(at) = v
                                       return
                                    end if
                                 end if
                              end if
                           end if
                        end if
                     end if
                  end if
               end if
            end if
         end if
      end if
      call capnp_list_set_i8_slow(p, i, v, err)
   end subroutine capnp_list_set_i8

   recursive function capnp_list_get_i8_slow(p, i, err) result(v)
#if defined(__GNUC__) && (__GNUC__ >= 13)
      !GCC$ ATTRIBUTES NOINLINE :: capnp_list_get_i8_slow
#endif
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_segment_t), pointer :: capnp__sg
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: i
      integer, intent(out) :: err
      integer(int8) :: v
      integer(int64) :: base
      if (p%esize == unread_esize) then
         v = capnp_list_get_i8_slow(opened(p), i, err)
         return
      end if
      err = CAPNP_OK
      v = 0_int8
      base = list_elem_base(p, i, 8, err)
      if (err /= CAPNP_OK) return
            if (p%seg == 1 .and. p%msg%table_slot == 3 .and. &
          p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 0_int64 .and. &
          p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
         if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen .and. &
             base >= 0_int64 .and. &
             base <= size(p%msg%arena_a, kind=int64) - 1_int64) then
            v = cp_get_i8 (p%msg%arena_a, base)
         else
            call wire_load_i8 (p%msg, p%seg, base, v)
         end if
      else
         call wire_load_i8 (p%msg, p%seg, base, v)
      end if
   end function capnp_list_get_i8_slow

   recursive subroutine capnp_list_set_i8_slow(p, i, v, err)
#if defined(__GNUC__) && (__GNUC__ >= 13)
      !GCC$ ATTRIBUTES NOINLINE :: capnp_list_set_i8_slow
#endif
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_segment_t), pointer :: capnp__sg
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: i
      integer(int8), intent(in) :: v
      integer, intent(out) :: err
      integer(int64) :: base
      if (p%esize == unread_esize) then
         if (stale_handle(p)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         call capnp_list_set_i8_slow(opened(p), i, v, err)
         return
      end if
      if (stale_handle(p)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      err = CAPNP_OK
      if (p%frozen) then
         err = CAPNP_ERR_ARG
         return
      end if
      base = list_elem_base(p, i, 8, err)
      if (err /= CAPNP_OK) return
      call store_live(p, err)
      if (err /= CAPNP_OK) return
            if (p%seg == 1 .and. p%msg%table_slot == 3 .and. &
          p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 0_int64 .and. &
          p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
         call cp_put_i8 (p%msg%arena_a, base, v)
      else
         call wire_store_i8 (p%msg, p%seg, base, v, err)
      end if
   end subroutine capnp_list_set_i8_slow

   !> Whole-list read (capn_getv parity). arr is allocated to the length.
   recursive subroutine capnp_list_get_all_i8 (p, arr, err)
      type(capnp_ptr_t), intent(in) :: p
      integer(int8), allocatable, intent(out) :: arr(:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      integer(int64) :: i, n
      integer :: stat
      if (p%esize == unread_esize) then
         call open_pending(p, r, err)
         if (err /= CAPNP_OK) then
            allocate (arr(0), stat=stat)
            return
         end if
         call capnp_list_get_all_i8 (r, arr, err)
         return
      end if
      err = CAPNP_OK
      n = capnp_list_len(p)
      if (n < 0_int64) then
         err = CAPNP_ERR_ALLOC
         allocate (arr(0), stat=stat)
         return
      end if
      if (n > 0_int64 .and. .not. bulk_elem_ok(p, 8)) then
         err = CAPNP_ERR_KIND
         allocate (arr(0), stat=stat)
         return
      end if
      allocate (arr(0:max(n, 1_int64) - 1), stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      if (n == 0_int64) then
         deallocate (arr)
         allocate (arr(0), stat=stat)
         if (stat /= 0) err = CAPNP_ERR_ALLOC
         return
      end if
      do i = 0_int64, n - 1_int64
         arr(i) = capnp_list_get_i8 (p, i, err)
         if (err /= CAPNP_OK) return
      end do
   end subroutine capnp_list_get_all_i8

   !> Whole-list write (capn_setv parity).
   !> size(arr) must equal the length.
   !> A length of zero returns before the kind check.
   !> A positive length copies through capnp_list_set_slice_i8.
   recursive subroutine capnp_list_set_all_i8 (p, arr, err)
      type(capnp_ptr_t), intent(in) :: p
      integer(int8), intent(in) :: arr(0:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      integer(int64) :: n
      ! The volatile local is incremented so each store stays in the procedure.
      integer, volatile :: capnp_pad
      capnp_pad = 0
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      if (p%esize == unread_esize) then
         if (stale_handle(p)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         call open_pending(p, r, err)
         if (err /= CAPNP_OK) return
         call capnp_list_set_all_i8 (r, arr, err)
         return
      end if
      if (stale_handle(p)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      err = CAPNP_OK
      n = capnp_list_len(p)
      if (size(arr, kind=int64) /= n) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (n == 0_int64) return
      call capnp_list_set_slice_i8 (p, 0_int64, n, arr, err)
   end subroutine capnp_list_set_all_i8


   function capnp_get_i16 (p, off, default) result(v)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: off
      integer(int16), intent(in), optional :: default
      integer(int16) :: v, d, w
      integer(int64) :: nb, nlen, at
      integer(int16), pointer :: wv
      d = 0_int16
      if (present(default)) d = default
      v = d
      if (p%esize == unread_esize .or. .not. cp_host_le) then
         v = capnp_get_i16_slow(p, off, default)
         return
      end if
      if (p%kind /= CAPNP_PK_STRUCT .or. .not. associated(p%msg)) return
      if (off < 0_int64) return
      if (p%live_gen /= p%msg%live_gen .or. p%frozen) then
         v = capnp_get_i16_slow(p, off, default)
         return
      end if
      if (p%dbits >= 0_int64) then
         if (p%dbits < 2_int64*8_int64 .or. &
             off > (p%dbits - 2_int64*8_int64)/8_int64) return
         nb = (p%dbits + 7_int64)/8_int64
      else
         if (int(p%dwords, int64)*64_int64 < 2_int64*8_int64 .or. &
             off > (int(p%dwords, int64)*64_int64 - 2_int64*8_int64)/8_int64) &
            return
         nb = int(p%dwords + p%pwords, int64)*8_int64
      end if
      if (p%msg%table_slot == 3 .and. p%seg >= 1) then
         if (p%seg <= p%msg%nsegs .and. p%seg <= size(p%msg%fix_a)) then
            if (p%off >= 0_int64 .and. p%off <= huge(1_int64) - off) then
               at = p%off + off
               if (p%seg > 1) then
                  if (p%msg%fix_a(p%seg)%pool_at < 0_int64) then
                     if (allocated(p%msg%fix_a(p%seg)%loose)) then
                        nlen = p%msg%fix_a(p%seg)%len
                        if (p%off <= nlen) then
                           if (nb <= nlen - p%off) then
                              if (nlen >= int(2, int64)) then
                                 if (at <= nlen - int(2, int64)) then
                                    if (iand(at, int(2 - 1, int64)) == 0_int64) then
                                       call c_f_pointer(c_loc(p%msg%fix_a(p%seg)%loose(at)), wv)
                                       w = wv
                                       v = ieor(w, d)
                                       return
                                    end if
                                 end if
                              end if
                           end if
                        end if
                     end if
                  end if
               else if (p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 8_int64) then
                  if (p%msg%bump_len >= 0_int64 .and. p%msg%bump_len <= p%msg%bump_cap) then
                     if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
                        if (p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
                           nlen = p%msg%bump_len
                           if (p%off <= nlen) then
                              if (nb <= nlen - p%off) then
                                 if (nlen >= int(2, int64)) then
                                    if (at <= nlen - int(2, int64)) then
                                       if (iand(at, int(2 - 1, int64)) == 0_int64) then
                                          call c_f_pointer(c_loc(p%msg%arena_a(at)), wv)
                                          w = wv
                                          v = ieor(w, d)
                                          return
                                       end if
                                    end if
                                 end if
                              end if
                           end if
                        end if
                     end if
                  end if
               end if
            end if
         end if
      end if
            if (p%seg == 1 .and. p%msg%table_slot == 3 .and. &
          p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 0_int64 .and. &
          p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
         if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen .and. &
             p%off + off >= 0_int64 .and. &
             p%off + off <= size(p%msg%arena_a, kind=int64) - 2_int64) then
            w = cp_get_i16 (p%msg%arena_a, p%off + off)
         else
            call wire_load_i16 (p%msg, p%seg, p%off + off, w)
         end if
      else
         call wire_load_i16 (p%msg, p%seg, p%off + off, w)
      end if
      v = ieor(w, d)
   end function capnp_get_i16

   recursive function capnp_get_i16_slow (p, off, default) result(v)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_segment_t), pointer :: capnp__sg
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: off
      integer(int16), intent(in), optional :: default
      integer(int16) :: v, d, capnp__w
      integer(int8), pointer :: capnp__raw(:)
      integer(int64) :: capnp__base, capnp__at, capnp__nb
      logical :: capnp__hit
      integer(int16), pointer :: capnp__wv
      if (p%esize == unread_esize) then
         v = capnp_get_i16_slow(opened(p), off, default)
         return
      end if
      d = 0_int16
      if (present(default)) d = default
      v = d
      if (p%kind /= CAPNP_PK_STRUCT .or. .not. associated(p%msg)) return
      if (off < 0_int64) return
      if (p%dbits >= 0_int64) then
         if (p%dbits < 2_int64*8_int64 .or. off > (p%dbits - 2_int64*8_int64)/8_int64) return
      else
         if (int(p%dwords, int64)*64_int64 < 2_int64*8_int64 .or. &
             off > (int(p%dwords, int64)*64_int64 - 2_int64*8_int64)/8_int64) return
      end if
      if (cp_host_le .and. .not. stale_handle(p) .and. .not. p%frozen) then
         if (p%dbits >= 0_int64) then
            capnp__nb = (p%dbits + 7_int64) / 8_int64
         else
            capnp__nb = int(p%dwords + p%pwords, int64) * 8_int64
         end if
               capnp__hit = .false.
      capnp__raw => null()
      capnp__base = 0_int64
      if (p%msg%table_slot == 3 .and. p%seg >= 1) then
         if (p%seg <= p%msg%nsegs .and. p%seg <= size(p%msg%fix_a)) then
            if (p%off >= 0_int64 .and. capnp__nb >= 0_int64) then
               if (p%seg > 1) then
                  if (p%msg%fix_a(p%seg)%pool_at < 0_int64) then
                     if (allocated(p%msg%fix_a(p%seg)%loose)) then
                        if (p%off <= p%msg%fix_a(p%seg)%len) then
                           if (capnp__nb <= p%msg%fix_a(p%seg)%len - p%off) then
                              capnp__raw => p%msg%fix_a(p%seg)%loose
                              capnp__base = p%off
                              capnp__hit = .true.
                           end if
                        end if
                     end if
                  end if
               else if (p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 8_int64) then
                  if (p%msg%bump_len >= 0_int64 .and. p%msg%bump_len <= p%msg%bump_cap) then
                     if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
                        if (p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
                           if (p%off <= p%msg%bump_len) then
                              if (capnp__nb <= p%msg%bump_len - p%off) then
                                 capnp__raw => p%msg%arena_a
                                 capnp__base = p%off
                                 capnp__hit = .true.
                              end if
                           end if
                        end if
                     end if
                  end if
               end if
            end if
         end if
      end if
      if (.not. capnp__hit) call capnp_word_cold(p%msg, p%seg, p%off, capnp__nb, &
                                               capnp__raw, capnp__base, capnp__hit)
         if (capnp__hit) then
            capnp__at = capnp__base + off
            if (capnp__at >= 0_int64) then
               if (capnp__at <= size(capnp__raw, kind=int64)) then
                  if (iand(capnp__at, int(2 - 1, int64)) == 0_int64) then
                     if (int(2, int64) <= size(capnp__raw, kind=int64) - capnp__at) then
                        call c_f_pointer(c_loc(capnp__raw(capnp__at)), capnp__wv)
                        v = ieor(capnp__wv, d)
                        return
                     end if
                  end if
               end if
            end if
         end if
      end if
            if (p%seg == 1 .and. p%msg%table_slot == 3 .and. &
          p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 0_int64 .and. &
          p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
         if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen .and. &
             p%off + off >= 0_int64 .and. &
             p%off + off <= size(p%msg%arena_a, kind=int64) - 2_int64) then
            capnp__w = cp_get_i16 (p%msg%arena_a, p%off + off)
         else
            call wire_load_i16 (p%msg, p%seg, p%off + off, capnp__w)
         end if
      else
         call wire_load_i16 (p%msg, p%seg, p%off + off, capnp__w)
      end if
      v = ieor(capnp__w, d)
   end function capnp_get_i16_slow

   subroutine capnp_set_i16 (p, off, v, err, default)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: off
      integer(int16), intent(in) :: v
      integer, intent(out) :: err
      integer(int16), intent(in), optional :: default
      integer(int16) :: d, w
      integer(int64) :: nb, nlen, at
      integer(int16), pointer :: wv
      if (p%esize == unread_esize .or. .not. cp_host_le) then
         call capnp_set_i16_slow(p, off, v, err, default)
         return
      end if
      err = CAPNP_OK
      if (p%frozen) then
         err = CAPNP_ERR_ARG
         return
      end if
      d = 0_int16
      if (present(default)) d = default
      if (p%kind /= CAPNP_PK_STRUCT .or. .not. associated(p%msg)) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (p%live_gen /= p%msg%live_gen) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (off < 0_int64) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (p%dbits >= 0_int64) then
         if (p%dbits < 2_int64*8_int64 .or. &
             off > (p%dbits - 2_int64*8_int64)/8_int64) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         nb = (p%dbits + 7_int64)/8_int64
      else
         if (int(p%dwords, int64)*64_int64 < 2_int64*8_int64 .or. &
             off > (int(p%dwords, int64)*64_int64 - 2_int64*8_int64)/8_int64) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         nb = int(p%dwords + p%pwords, int64)*8_int64
      end if
      w = ieor(v, d)
      if (p%msg%table_slot == 3 .and. p%seg >= 1) then
         if (p%seg <= p%msg%nsegs .and. p%seg <= size(p%msg%fix_a)) then
            if (p%off >= 0_int64 .and. p%off <= huge(1_int64) - off) then
               at = p%off + off
               if (p%seg > 1) then
                  if (p%msg%fix_a(p%seg)%pool_at < 0_int64) then
                     if (allocated(p%msg%fix_a(p%seg)%loose)) then
                        nlen = p%msg%fix_a(p%seg)%len
                        if (p%off <= nlen) then
                           if (nb <= nlen - p%off) then
                              if (nlen >= int(2, int64)) then
                                 if (at <= nlen - int(2, int64)) then
                                    if (iand(at, int(2 - 1, int64)) == 0_int64) then
                                       call c_f_pointer(c_loc(p%msg%fix_a(p%seg)%loose(at)), wv)
                                       wv = w
                                       return
                                    end if
                                 end if
                              end if
                           end if
                        end if
                     end if
                  end if
               else if (p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 8_int64) then
                  if (p%msg%bump_len >= 0_int64 .and. p%msg%bump_len <= p%msg%bump_cap) then
                     if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
                        if (p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
                           nlen = p%msg%bump_len
                           if (p%off <= nlen) then
                              if (nb <= nlen - p%off) then
                                 if (nlen >= int(2, int64)) then
                                    if (at <= nlen - int(2, int64)) then
                                       if (iand(at, int(2 - 1, int64)) == 0_int64) then
                                          call c_f_pointer(c_loc(p%msg%arena_a(at)), wv)
                                          wv = w
                                          return
                                       end if
                                    end if
                                 end if
                              end if
                           end if
                        end if
                     end if
                  end if
               end if
            end if
         end if
      end if
      call capnp_set_i16_slow(p, off, v, err, default)
   end subroutine capnp_set_i16

   recursive subroutine capnp_set_i16_slow (p, off, v, err, default)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_segment_t), pointer :: capnp__sg
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: off
      integer(int16), intent(in) :: v
      integer, intent(out) :: err
      integer(int16), intent(in), optional :: default
      integer(int16) :: d, capnp__w
      integer(int8), pointer :: capnp__raw(:)
      integer(int64) :: capnp__base, capnp__at, capnp__nb
      logical :: capnp__hit
      integer(int16), pointer :: capnp__wv
      if (p%esize == unread_esize) then
         if (stale_handle(p)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         call capnp_set_i16_slow(opened(p), off, v, err, default)
         return
      end if
      err = CAPNP_OK
      if (p%frozen) then
         err = CAPNP_ERR_ARG
         return
      end if
      d = 0_int16
      if (present(default)) d = default
      if (p%kind /= CAPNP_PK_STRUCT .or. .not. associated(p%msg)) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (p%live_gen /= p%msg%live_gen) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (off < 0_int64) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (p%dbits >= 0_int64) then
         if (p%dbits < 2_int64*8_int64 .or. &
             off > (p%dbits - 2_int64*8_int64)/8_int64) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
      else if (int(p%dwords, int64)*64_int64 < 2_int64*8_int64 .or. &
               off > (int(p%dwords, int64)*64_int64 - 2_int64*8_int64)/8_int64) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      capnp__w = ieor(v, d)
      if (cp_host_le .and. .not. stale_handle(p) .and. .not. p%frozen) then
         if (p%dbits >= 0_int64) then
            capnp__nb = (p%dbits + 7_int64) / 8_int64
         else
            capnp__nb = int(p%dwords + p%pwords, int64) * 8_int64
         end if
               capnp__hit = .false.
      capnp__raw => null()
      capnp__base = 0_int64
      if (p%msg%table_slot == 3 .and. p%seg >= 1) then
         if (p%seg <= p%msg%nsegs .and. p%seg <= size(p%msg%fix_a)) then
            if (p%off >= 0_int64 .and. capnp__nb >= 0_int64) then
               if (p%seg > 1) then
                  if (p%msg%fix_a(p%seg)%pool_at < 0_int64) then
                     if (allocated(p%msg%fix_a(p%seg)%loose)) then
                        if (p%off <= p%msg%fix_a(p%seg)%len) then
                           if (capnp__nb <= p%msg%fix_a(p%seg)%len - p%off) then
                              capnp__raw => p%msg%fix_a(p%seg)%loose
                              capnp__base = p%off
                              capnp__hit = .true.
                           end if
                        end if
                     end if
                  end if
               else if (p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 8_int64) then
                  if (p%msg%bump_len >= 0_int64 .and. p%msg%bump_len <= p%msg%bump_cap) then
                     if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
                        if (p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
                           if (p%off <= p%msg%bump_len) then
                              if (capnp__nb <= p%msg%bump_len - p%off) then
                                 capnp__raw => p%msg%arena_a
                                 capnp__base = p%off
                                 capnp__hit = .true.
                              end if
                           end if
                        end if
                     end if
                  end if
               end if
            end if
         end if
      end if
      if (.not. capnp__hit) call capnp_word_cold(p%msg, p%seg, p%off, capnp__nb, &
                                               capnp__raw, capnp__base, capnp__hit)
         if (capnp__hit) then
            capnp__at = capnp__base + off
            if (capnp__at >= 0_int64) then
               if (capnp__at <= size(capnp__raw, kind=int64)) then
                  if (iand(capnp__at, int(2 - 1, int64)) == 0_int64) then
                     if (int(2, int64) <= size(capnp__raw, kind=int64) - capnp__at) then
                        call c_f_pointer(c_loc(capnp__raw(capnp__at)), capnp__wv)
                        capnp__wv = capnp__w
                        return
                     end if
                  end if
               end if
            end if
         end if
      end if
      call store_live(p, err)
      if (err /= CAPNP_OK) return
            if (p%seg == 1 .and. p%msg%table_slot == 3 .and. &
          p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 0_int64 .and. &
          p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
         call cp_put_i16 (p%msg%arena_a, p%off + off, capnp__w)
      else
         call wire_store_i16 (p%msg, p%seg, p%off + off, capnp__w, err)
      end if
   end subroutine capnp_set_i16_slow



   function capnp_list_get_i16 (p, i, err) result(v)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: i
      integer, intent(out) :: err
      integer(int16) :: v
      integer(int64) :: nlen, at
      integer(int16), pointer :: wv
      err = CAPNP_OK
      v = 0_int16
      if (associated(p%msg) .and. cp_host_le) then
         if (p%live_gen == p%msg%live_gen .and. .not. p%frozen) then
            if (p%kind == CAPNP_PK_LIST .and. p%esize == CAPNP_SZ_TWO) then
               if (i >= 0_int64 .and. i < p%nelem) then
                  if (p%msg%table_slot == 3 .and. p%seg <= p%msg%nsegs) then
                     if (p%off >= 0_int64 .and. iand(p%off, int(2 - 1, int64)) == 0_int64) then
                        if (p%seg == 2) then
                           if (p%msg%fix_a(2)%pool_at < 0_int64) then
                              if (allocated(p%msg%fix_a(2)%loose)) then
                                 nlen = p%msg%fix_a(2)%len
                                 if (p%off <= nlen) then
                                    if (p%nelem <= iand(nlen - p%off, -8_int64)/int(2, int64)) then
                                       at = p%off + i*int(2, int64)
                                       call c_f_pointer(c_loc(p%msg%fix_a(2)%loose(at)), wv)
                                       v = wv
                                       return
                                    end if
                                 end if
                              end if
                           end if
                        else if (p%seg == 1) then
                           if (p%msg%bump_gen /= 0_int64 .and. p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
                              if (p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
                                 nlen = p%msg%bump_len
                                 if (nlen <= p%msg%bump_cap .and. p%off <= nlen) then
                                    if (p%nelem <= iand(nlen - p%off, -8_int64)/int(2, int64)) then
                                       at = p%off + i*int(2, int64)
                                       call c_f_pointer(c_loc(p%msg%arena_a(at)), wv)
                                       v = wv
                                       return
                                    end if
                                 end if
                              end if
                           end if
                        end if
                     end if
                  end if
               end if
            end if
         end if
      end if
      v = capnp_list_get_i16_slow(p, i, err)
   end function capnp_list_get_i16

   subroutine capnp_list_set_i16 (p, i, v, err)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: i
      integer(int16), intent(in) :: v
      integer, intent(out) :: err
      integer(int64) :: nlen, at
      integer(int16), pointer :: wv
      err = CAPNP_OK
      if (associated(p%msg) .and. cp_host_le) then
         if (p%live_gen == p%msg%live_gen .and. .not. p%frozen) then
            if (p%kind == CAPNP_PK_LIST .and. p%esize == CAPNP_SZ_TWO) then
               if (i >= 0_int64 .and. i < p%nelem) then
                  if (p%msg%table_slot == 3 .and. p%seg <= p%msg%nsegs) then
                     if (p%off >= 0_int64 .and. iand(p%off, int(2 - 1, int64)) == 0_int64) then
                        if (p%seg == 2) then
                           if (p%msg%fix_a(2)%pool_at < 0_int64) then
                              if (allocated(p%msg%fix_a(2)%loose)) then
                                 nlen = p%msg%fix_a(2)%len
                                 if (p%off <= nlen) then
                                    if (p%nelem <= iand(nlen - p%off, -8_int64)/int(2, int64)) then
                                       at = p%off + i*int(2, int64)
                                       call c_f_pointer(c_loc(p%msg%fix_a(2)%loose(at)), wv)
                                       wv = v
                                       return
                                    end if
                                 end if
                              end if
                           end if
                        else if (p%seg == 1) then
                           if (p%msg%bump_gen /= 0_int64 .and. p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
                              if (p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
                                 nlen = p%msg%bump_len
                                 if (nlen <= p%msg%bump_cap .and. p%off <= nlen) then
                                    if (p%nelem <= iand(nlen - p%off, -8_int64)/int(2, int64)) then
                                       at = p%off + i*int(2, int64)
                                       call c_f_pointer(c_loc(p%msg%arena_a(at)), wv)
                                       wv = v
                                       return
                                    end if
                                 end if
                              end if
                           end if
                        end if
                     end if
                  end if
               end if
            end if
         end if
      end if
      call capnp_list_set_i16_slow(p, i, v, err)
   end subroutine capnp_list_set_i16

   recursive function capnp_list_get_i16_slow(p, i, err) result(v)
#if defined(__GNUC__) && (__GNUC__ >= 13)
      !GCC$ ATTRIBUTES NOINLINE :: capnp_list_get_i16_slow
#endif
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_segment_t), pointer :: capnp__sg
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: i
      integer, intent(out) :: err
      integer(int16) :: v
      integer(int64) :: base
      if (p%esize == unread_esize) then
         v = capnp_list_get_i16_slow(opened(p), i, err)
         return
      end if
      err = CAPNP_OK
      v = 0_int16
      base = list_elem_base(p, i, 16, err)
      if (err /= CAPNP_OK) return
            if (p%seg == 1 .and. p%msg%table_slot == 3 .and. &
          p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 0_int64 .and. &
          p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
         if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen .and. &
             base >= 0_int64 .and. &
             base <= size(p%msg%arena_a, kind=int64) - 2_int64) then
            v = cp_get_i16 (p%msg%arena_a, base)
         else
            call wire_load_i16 (p%msg, p%seg, base, v)
         end if
      else
         call wire_load_i16 (p%msg, p%seg, base, v)
      end if
   end function capnp_list_get_i16_slow

   recursive subroutine capnp_list_set_i16_slow(p, i, v, err)
#if defined(__GNUC__) && (__GNUC__ >= 13)
      !GCC$ ATTRIBUTES NOINLINE :: capnp_list_set_i16_slow
#endif
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_segment_t), pointer :: capnp__sg
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: i
      integer(int16), intent(in) :: v
      integer, intent(out) :: err
      integer(int64) :: base
      if (p%esize == unread_esize) then
         if (stale_handle(p)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         call capnp_list_set_i16_slow(opened(p), i, v, err)
         return
      end if
      if (stale_handle(p)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      err = CAPNP_OK
      if (p%frozen) then
         err = CAPNP_ERR_ARG
         return
      end if
      base = list_elem_base(p, i, 16, err)
      if (err /= CAPNP_OK) return
      call store_live(p, err)
      if (err /= CAPNP_OK) return
            if (p%seg == 1 .and. p%msg%table_slot == 3 .and. &
          p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 0_int64 .and. &
          p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
         call cp_put_i16 (p%msg%arena_a, base, v)
      else
         call wire_store_i16 (p%msg, p%seg, base, v, err)
      end if
   end subroutine capnp_list_set_i16_slow

   !> Whole-list read (capn_getv parity). arr is allocated to the length.
   recursive subroutine capnp_list_get_all_i16 (p, arr, err)
      type(capnp_ptr_t), intent(in) :: p
      integer(int16), allocatable, intent(out) :: arr(:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      integer(int64) :: i, n
      integer :: stat
      if (p%esize == unread_esize) then
         call open_pending(p, r, err)
         if (err /= CAPNP_OK) then
            allocate (arr(0), stat=stat)
            return
         end if
         call capnp_list_get_all_i16 (r, arr, err)
         return
      end if
      err = CAPNP_OK
      n = capnp_list_len(p)
      if (n < 0_int64) then
         err = CAPNP_ERR_ALLOC
         allocate (arr(0), stat=stat)
         return
      end if
      if (n > 0_int64 .and. .not. bulk_elem_ok(p, 16)) then
         err = CAPNP_ERR_KIND
         allocate (arr(0), stat=stat)
         return
      end if
      allocate (arr(0:max(n, 1_int64) - 1), stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      if (n == 0_int64) then
         deallocate (arr)
         allocate (arr(0), stat=stat)
         if (stat /= 0) err = CAPNP_ERR_ALLOC
         return
      end if
      do i = 0_int64, n - 1_int64
         arr(i) = capnp_list_get_i16 (p, i, err)
         if (err /= CAPNP_OK) return
      end do
   end subroutine capnp_list_get_all_i16

   !> Whole-list write (capn_setv parity).
   !> size(arr) must equal the length.
   !> A length of zero returns before the kind check.
   !> A positive length copies through capnp_list_set_slice_i16.
   recursive subroutine capnp_list_set_all_i16 (p, arr, err)
      type(capnp_ptr_t), intent(in) :: p
      integer(int16), intent(in) :: arr(0:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      integer(int64) :: n
      ! The volatile local is incremented so each store stays in the procedure.
      integer, volatile :: capnp_pad
      capnp_pad = 0
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      if (p%esize == unread_esize) then
         if (stale_handle(p)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         call open_pending(p, r, err)
         if (err /= CAPNP_OK) return
         call capnp_list_set_all_i16 (r, arr, err)
         return
      end if
      if (stale_handle(p)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      err = CAPNP_OK
      n = capnp_list_len(p)
      if (size(arr, kind=int64) /= n) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (n == 0_int64) return
      call capnp_list_set_slice_i16 (p, 0_int64, n, arr, err)
   end subroutine capnp_list_set_all_i16


   function capnp_get_i32 (p, off, default) result(v)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: off
      integer(int32), intent(in), optional :: default
      integer(int32) :: v, d, w
      integer(int64) :: nb, nlen, at
      integer(int32), pointer :: wv
      d = 0_int32
      if (present(default)) d = default
      v = d
      if (p%esize == unread_esize .or. .not. cp_host_le) then
         v = capnp_get_i32_slow(p, off, default)
         return
      end if
      if (p%kind /= CAPNP_PK_STRUCT .or. .not. associated(p%msg)) return
      if (off < 0_int64) return
      if (p%live_gen /= p%msg%live_gen .or. p%frozen) then
         v = capnp_get_i32_slow(p, off, default)
         return
      end if
      if (p%dbits >= 0_int64) then
         if (p%dbits < 4_int64*8_int64 .or. &
             off > (p%dbits - 4_int64*8_int64)/8_int64) return
         nb = (p%dbits + 7_int64)/8_int64
      else
         if (int(p%dwords, int64)*64_int64 < 4_int64*8_int64 .or. &
             off > (int(p%dwords, int64)*64_int64 - 4_int64*8_int64)/8_int64) &
            return
         nb = int(p%dwords + p%pwords, int64)*8_int64
      end if
      if (p%msg%table_slot == 3 .and. p%seg >= 1) then
         if (p%seg <= p%msg%nsegs .and. p%seg <= size(p%msg%fix_a)) then
            if (p%off >= 0_int64 .and. p%off <= huge(1_int64) - off) then
               at = p%off + off
               if (p%seg > 1) then
                  if (p%msg%fix_a(p%seg)%pool_at < 0_int64) then
                     if (allocated(p%msg%fix_a(p%seg)%loose)) then
                        nlen = p%msg%fix_a(p%seg)%len
                        if (p%off <= nlen) then
                           if (nb <= nlen - p%off) then
                              if (nlen >= int(4, int64)) then
                                 if (at <= nlen - int(4, int64)) then
                                    if (iand(at, int(4 - 1, int64)) == 0_int64) then
                                       call c_f_pointer(c_loc(p%msg%fix_a(p%seg)%loose(at)), wv)
                                       w = wv
                                       v = ieor(w, d)
                                       return
                                    end if
                                 end if
                              end if
                           end if
                        end if
                     end if
                  end if
               else if (p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 8_int64) then
                  if (p%msg%bump_len >= 0_int64 .and. p%msg%bump_len <= p%msg%bump_cap) then
                     if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
                        if (p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
                           nlen = p%msg%bump_len
                           if (p%off <= nlen) then
                              if (nb <= nlen - p%off) then
                                 if (nlen >= int(4, int64)) then
                                    if (at <= nlen - int(4, int64)) then
                                       if (iand(at, int(4 - 1, int64)) == 0_int64) then
                                          call c_f_pointer(c_loc(p%msg%arena_a(at)), wv)
                                          w = wv
                                          v = ieor(w, d)
                                          return
                                       end if
                                    end if
                                 end if
                              end if
                           end if
                        end if
                     end if
                  end if
               end if
            end if
         end if
      end if
            if (p%seg == 1 .and. p%msg%table_slot == 3 .and. &
          p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 0_int64 .and. &
          p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
         if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen .and. &
             p%off + off >= 0_int64 .and. &
             p%off + off <= size(p%msg%arena_a, kind=int64) - 4_int64) then
            w = cp_get_i32 (p%msg%arena_a, p%off + off)
         else
            call wire_load_i32 (p%msg, p%seg, p%off + off, w)
         end if
      else
         call wire_load_i32 (p%msg, p%seg, p%off + off, w)
      end if
      v = ieor(w, d)
   end function capnp_get_i32

   recursive function capnp_get_i32_slow (p, off, default) result(v)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_segment_t), pointer :: capnp__sg
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: off
      integer(int32), intent(in), optional :: default
      integer(int32) :: v, d, capnp__w
      integer(int8), pointer :: capnp__raw(:)
      integer(int64) :: capnp__base, capnp__at, capnp__nb
      logical :: capnp__hit
      integer(int32), pointer :: capnp__wv
      if (p%esize == unread_esize) then
         v = capnp_get_i32_slow(opened(p), off, default)
         return
      end if
      d = 0_int32
      if (present(default)) d = default
      v = d
      if (p%kind /= CAPNP_PK_STRUCT .or. .not. associated(p%msg)) return
      if (off < 0_int64) return
      if (p%dbits >= 0_int64) then
         if (p%dbits < 4_int64*8_int64 .or. off > (p%dbits - 4_int64*8_int64)/8_int64) return
      else
         if (int(p%dwords, int64)*64_int64 < 4_int64*8_int64 .or. &
             off > (int(p%dwords, int64)*64_int64 - 4_int64*8_int64)/8_int64) return
      end if
      if (cp_host_le .and. .not. stale_handle(p) .and. .not. p%frozen) then
         if (p%dbits >= 0_int64) then
            capnp__nb = (p%dbits + 7_int64) / 8_int64
         else
            capnp__nb = int(p%dwords + p%pwords, int64) * 8_int64
         end if
               capnp__hit = .false.
      capnp__raw => null()
      capnp__base = 0_int64
      if (p%msg%table_slot == 3 .and. p%seg >= 1) then
         if (p%seg <= p%msg%nsegs .and. p%seg <= size(p%msg%fix_a)) then
            if (p%off >= 0_int64 .and. capnp__nb >= 0_int64) then
               if (p%seg > 1) then
                  if (p%msg%fix_a(p%seg)%pool_at < 0_int64) then
                     if (allocated(p%msg%fix_a(p%seg)%loose)) then
                        if (p%off <= p%msg%fix_a(p%seg)%len) then
                           if (capnp__nb <= p%msg%fix_a(p%seg)%len - p%off) then
                              capnp__raw => p%msg%fix_a(p%seg)%loose
                              capnp__base = p%off
                              capnp__hit = .true.
                           end if
                        end if
                     end if
                  end if
               else if (p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 8_int64) then
                  if (p%msg%bump_len >= 0_int64 .and. p%msg%bump_len <= p%msg%bump_cap) then
                     if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
                        if (p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
                           if (p%off <= p%msg%bump_len) then
                              if (capnp__nb <= p%msg%bump_len - p%off) then
                                 capnp__raw => p%msg%arena_a
                                 capnp__base = p%off
                                 capnp__hit = .true.
                              end if
                           end if
                        end if
                     end if
                  end if
               end if
            end if
         end if
      end if
      if (.not. capnp__hit) call capnp_word_cold(p%msg, p%seg, p%off, capnp__nb, &
                                               capnp__raw, capnp__base, capnp__hit)
         if (capnp__hit) then
            capnp__at = capnp__base + off
            if (capnp__at >= 0_int64) then
               if (capnp__at <= size(capnp__raw, kind=int64)) then
                  if (iand(capnp__at, int(4 - 1, int64)) == 0_int64) then
                     if (int(4, int64) <= size(capnp__raw, kind=int64) - capnp__at) then
                        call c_f_pointer(c_loc(capnp__raw(capnp__at)), capnp__wv)
                        v = ieor(capnp__wv, d)
                        return
                     end if
                  end if
               end if
            end if
         end if
      end if
            if (p%seg == 1 .and. p%msg%table_slot == 3 .and. &
          p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 0_int64 .and. &
          p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
         if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen .and. &
             p%off + off >= 0_int64 .and. &
             p%off + off <= size(p%msg%arena_a, kind=int64) - 4_int64) then
            capnp__w = cp_get_i32 (p%msg%arena_a, p%off + off)
         else
            call wire_load_i32 (p%msg, p%seg, p%off + off, capnp__w)
         end if
      else
         call wire_load_i32 (p%msg, p%seg, p%off + off, capnp__w)
      end if
      v = ieor(capnp__w, d)
   end function capnp_get_i32_slow

   subroutine capnp_set_i32 (p, off, v, err, default)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: off
      integer(int32), intent(in) :: v
      integer, intent(out) :: err
      integer(int32), intent(in), optional :: default
      integer(int32) :: d, w
      integer(int64) :: nb, nlen, at
      integer(int32), pointer :: wv
      if (p%esize == unread_esize .or. .not. cp_host_le) then
         call capnp_set_i32_slow(p, off, v, err, default)
         return
      end if
      err = CAPNP_OK
      if (p%frozen) then
         err = CAPNP_ERR_ARG
         return
      end if
      d = 0_int32
      if (present(default)) d = default
      if (p%kind /= CAPNP_PK_STRUCT .or. .not. associated(p%msg)) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (p%live_gen /= p%msg%live_gen) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (off < 0_int64) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (p%dbits >= 0_int64) then
         if (p%dbits < 4_int64*8_int64 .or. &
             off > (p%dbits - 4_int64*8_int64)/8_int64) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         nb = (p%dbits + 7_int64)/8_int64
      else
         if (int(p%dwords, int64)*64_int64 < 4_int64*8_int64 .or. &
             off > (int(p%dwords, int64)*64_int64 - 4_int64*8_int64)/8_int64) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         nb = int(p%dwords + p%pwords, int64)*8_int64
      end if
      w = ieor(v, d)
      if (p%msg%table_slot == 3 .and. p%seg >= 1) then
         if (p%seg <= p%msg%nsegs .and. p%seg <= size(p%msg%fix_a)) then
            if (p%off >= 0_int64 .and. p%off <= huge(1_int64) - off) then
               at = p%off + off
               if (p%seg > 1) then
                  if (p%msg%fix_a(p%seg)%pool_at < 0_int64) then
                     if (allocated(p%msg%fix_a(p%seg)%loose)) then
                        nlen = p%msg%fix_a(p%seg)%len
                        if (p%off <= nlen) then
                           if (nb <= nlen - p%off) then
                              if (nlen >= int(4, int64)) then
                                 if (at <= nlen - int(4, int64)) then
                                    if (iand(at, int(4 - 1, int64)) == 0_int64) then
                                       call c_f_pointer(c_loc(p%msg%fix_a(p%seg)%loose(at)), wv)
                                       wv = w
                                       return
                                    end if
                                 end if
                              end if
                           end if
                        end if
                     end if
                  end if
               else if (p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 8_int64) then
                  if (p%msg%bump_len >= 0_int64 .and. p%msg%bump_len <= p%msg%bump_cap) then
                     if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
                        if (p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
                           nlen = p%msg%bump_len
                           if (p%off <= nlen) then
                              if (nb <= nlen - p%off) then
                                 if (nlen >= int(4, int64)) then
                                    if (at <= nlen - int(4, int64)) then
                                       if (iand(at, int(4 - 1, int64)) == 0_int64) then
                                          call c_f_pointer(c_loc(p%msg%arena_a(at)), wv)
                                          wv = w
                                          return
                                       end if
                                    end if
                                 end if
                              end if
                           end if
                        end if
                     end if
                  end if
               end if
            end if
         end if
      end if
      call capnp_set_i32_slow(p, off, v, err, default)
   end subroutine capnp_set_i32

   recursive subroutine capnp_set_i32_slow (p, off, v, err, default)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_segment_t), pointer :: capnp__sg
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: off
      integer(int32), intent(in) :: v
      integer, intent(out) :: err
      integer(int32), intent(in), optional :: default
      integer(int32) :: d, capnp__w
      integer(int8), pointer :: capnp__raw(:)
      integer(int64) :: capnp__base, capnp__at, capnp__nb
      logical :: capnp__hit
      integer(int32), pointer :: capnp__wv
      if (p%esize == unread_esize) then
         if (stale_handle(p)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         call capnp_set_i32_slow(opened(p), off, v, err, default)
         return
      end if
      err = CAPNP_OK
      if (p%frozen) then
         err = CAPNP_ERR_ARG
         return
      end if
      d = 0_int32
      if (present(default)) d = default
      if (p%kind /= CAPNP_PK_STRUCT .or. .not. associated(p%msg)) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (p%live_gen /= p%msg%live_gen) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (off < 0_int64) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (p%dbits >= 0_int64) then
         if (p%dbits < 4_int64*8_int64 .or. &
             off > (p%dbits - 4_int64*8_int64)/8_int64) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
      else if (int(p%dwords, int64)*64_int64 < 4_int64*8_int64 .or. &
               off > (int(p%dwords, int64)*64_int64 - 4_int64*8_int64)/8_int64) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      capnp__w = ieor(v, d)
      if (cp_host_le .and. .not. stale_handle(p) .and. .not. p%frozen) then
         if (p%dbits >= 0_int64) then
            capnp__nb = (p%dbits + 7_int64) / 8_int64
         else
            capnp__nb = int(p%dwords + p%pwords, int64) * 8_int64
         end if
               capnp__hit = .false.
      capnp__raw => null()
      capnp__base = 0_int64
      if (p%msg%table_slot == 3 .and. p%seg >= 1) then
         if (p%seg <= p%msg%nsegs .and. p%seg <= size(p%msg%fix_a)) then
            if (p%off >= 0_int64 .and. capnp__nb >= 0_int64) then
               if (p%seg > 1) then
                  if (p%msg%fix_a(p%seg)%pool_at < 0_int64) then
                     if (allocated(p%msg%fix_a(p%seg)%loose)) then
                        if (p%off <= p%msg%fix_a(p%seg)%len) then
                           if (capnp__nb <= p%msg%fix_a(p%seg)%len - p%off) then
                              capnp__raw => p%msg%fix_a(p%seg)%loose
                              capnp__base = p%off
                              capnp__hit = .true.
                           end if
                        end if
                     end if
                  end if
               else if (p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 8_int64) then
                  if (p%msg%bump_len >= 0_int64 .and. p%msg%bump_len <= p%msg%bump_cap) then
                     if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
                        if (p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
                           if (p%off <= p%msg%bump_len) then
                              if (capnp__nb <= p%msg%bump_len - p%off) then
                                 capnp__raw => p%msg%arena_a
                                 capnp__base = p%off
                                 capnp__hit = .true.
                              end if
                           end if
                        end if
                     end if
                  end if
               end if
            end if
         end if
      end if
      if (.not. capnp__hit) call capnp_word_cold(p%msg, p%seg, p%off, capnp__nb, &
                                               capnp__raw, capnp__base, capnp__hit)
         if (capnp__hit) then
            capnp__at = capnp__base + off
            if (capnp__at >= 0_int64) then
               if (capnp__at <= size(capnp__raw, kind=int64)) then
                  if (iand(capnp__at, int(4 - 1, int64)) == 0_int64) then
                     if (int(4, int64) <= size(capnp__raw, kind=int64) - capnp__at) then
                        call c_f_pointer(c_loc(capnp__raw(capnp__at)), capnp__wv)
                        capnp__wv = capnp__w
                        return
                     end if
                  end if
               end if
            end if
         end if
      end if
      call store_live(p, err)
      if (err /= CAPNP_OK) return
            if (p%seg == 1 .and. p%msg%table_slot == 3 .and. &
          p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 0_int64 .and. &
          p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
         call cp_put_i32 (p%msg%arena_a, p%off + off, capnp__w)
      else
         call wire_store_i32 (p%msg, p%seg, p%off + off, capnp__w, err)
      end if
   end subroutine capnp_set_i32_slow



   function capnp_list_get_i32 (p, i, err) result(v)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: i
      integer, intent(out) :: err
      integer(int32) :: v
      integer(int64) :: nlen, at
      integer(int32), pointer :: wv
      err = CAPNP_OK
      v = 0_int32
      if (associated(p%msg) .and. cp_host_le) then
         if (p%live_gen == p%msg%live_gen .and. .not. p%frozen) then
            if (p%kind == CAPNP_PK_LIST .and. p%esize == CAPNP_SZ_FOUR) then
               if (i >= 0_int64 .and. i < p%nelem) then
                  if (p%msg%table_slot == 3 .and. p%seg <= p%msg%nsegs) then
                     if (p%off >= 0_int64 .and. iand(p%off, int(4 - 1, int64)) == 0_int64) then
                        if (p%seg == 2) then
                           if (p%msg%fix_a(2)%pool_at < 0_int64) then
                              if (allocated(p%msg%fix_a(2)%loose)) then
                                 nlen = p%msg%fix_a(2)%len
                                 if (p%off <= nlen) then
                                    if (p%nelem <= iand(nlen - p%off, -8_int64)/int(4, int64)) then
                                       at = p%off + i*int(4, int64)
                                       call c_f_pointer(c_loc(p%msg%fix_a(2)%loose(at)), wv)
                                       v = wv
                                       return
                                    end if
                                 end if
                              end if
                           end if
                        else if (p%seg == 1) then
                           if (p%msg%bump_gen /= 0_int64 .and. p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
                              if (p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
                                 nlen = p%msg%bump_len
                                 if (nlen <= p%msg%bump_cap .and. p%off <= nlen) then
                                    if (p%nelem <= iand(nlen - p%off, -8_int64)/int(4, int64)) then
                                       at = p%off + i*int(4, int64)
                                       call c_f_pointer(c_loc(p%msg%arena_a(at)), wv)
                                       v = wv
                                       return
                                    end if
                                 end if
                              end if
                           end if
                        end if
                     end if
                  end if
               end if
            end if
         end if
      end if
      v = capnp_list_get_i32_slow(p, i, err)
   end function capnp_list_get_i32

   subroutine capnp_list_set_i32 (p, i, v, err)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: i
      integer(int32), intent(in) :: v
      integer, intent(out) :: err
      integer(int64) :: nlen, at
      integer(int32), pointer :: wv
      err = CAPNP_OK
      if (associated(p%msg) .and. cp_host_le) then
         if (p%live_gen == p%msg%live_gen .and. .not. p%frozen) then
            if (p%kind == CAPNP_PK_LIST .and. p%esize == CAPNP_SZ_FOUR) then
               if (i >= 0_int64 .and. i < p%nelem) then
                  if (p%msg%table_slot == 3 .and. p%seg <= p%msg%nsegs) then
                     if (p%off >= 0_int64 .and. iand(p%off, int(4 - 1, int64)) == 0_int64) then
                        if (p%seg == 2) then
                           if (p%msg%fix_a(2)%pool_at < 0_int64) then
                              if (allocated(p%msg%fix_a(2)%loose)) then
                                 nlen = p%msg%fix_a(2)%len
                                 if (p%off <= nlen) then
                                    if (p%nelem <= iand(nlen - p%off, -8_int64)/int(4, int64)) then
                                       at = p%off + i*int(4, int64)
                                       call c_f_pointer(c_loc(p%msg%fix_a(2)%loose(at)), wv)
                                       wv = v
                                       return
                                    end if
                                 end if
                              end if
                           end if
                        else if (p%seg == 1) then
                           if (p%msg%bump_gen /= 0_int64 .and. p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
                              if (p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
                                 nlen = p%msg%bump_len
                                 if (nlen <= p%msg%bump_cap .and. p%off <= nlen) then
                                    if (p%nelem <= iand(nlen - p%off, -8_int64)/int(4, int64)) then
                                       at = p%off + i*int(4, int64)
                                       call c_f_pointer(c_loc(p%msg%arena_a(at)), wv)
                                       wv = v
                                       return
                                    end if
                                 end if
                              end if
                           end if
                        end if
                     end if
                  end if
               end if
            end if
         end if
      end if
      call capnp_list_set_i32_slow(p, i, v, err)
   end subroutine capnp_list_set_i32

   recursive function capnp_list_get_i32_slow(p, i, err) result(v)
#if defined(__GNUC__) && (__GNUC__ >= 13)
      !GCC$ ATTRIBUTES NOINLINE :: capnp_list_get_i32_slow
#endif
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_segment_t), pointer :: capnp__sg
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: i
      integer, intent(out) :: err
      integer(int32) :: v
      integer(int64) :: base
      if (p%esize == unread_esize) then
         v = capnp_list_get_i32_slow(opened(p), i, err)
         return
      end if
      err = CAPNP_OK
      v = 0_int32
      base = list_elem_base(p, i, 32, err)
      if (err /= CAPNP_OK) return
            if (p%seg == 1 .and. p%msg%table_slot == 3 .and. &
          p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 0_int64 .and. &
          p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
         if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen .and. &
             base >= 0_int64 .and. &
             base <= size(p%msg%arena_a, kind=int64) - 4_int64) then
            v = cp_get_i32 (p%msg%arena_a, base)
         else
            call wire_load_i32 (p%msg, p%seg, base, v)
         end if
      else
         call wire_load_i32 (p%msg, p%seg, base, v)
      end if
   end function capnp_list_get_i32_slow

   recursive subroutine capnp_list_set_i32_slow(p, i, v, err)
#if defined(__GNUC__) && (__GNUC__ >= 13)
      !GCC$ ATTRIBUTES NOINLINE :: capnp_list_set_i32_slow
#endif
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_segment_t), pointer :: capnp__sg
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: i
      integer(int32), intent(in) :: v
      integer, intent(out) :: err
      integer(int64) :: base
      if (p%esize == unread_esize) then
         if (stale_handle(p)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         call capnp_list_set_i32_slow(opened(p), i, v, err)
         return
      end if
      if (stale_handle(p)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      err = CAPNP_OK
      if (p%frozen) then
         err = CAPNP_ERR_ARG
         return
      end if
      base = list_elem_base(p, i, 32, err)
      if (err /= CAPNP_OK) return
      call store_live(p, err)
      if (err /= CAPNP_OK) return
            if (p%seg == 1 .and. p%msg%table_slot == 3 .and. &
          p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 0_int64 .and. &
          p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
         call cp_put_i32 (p%msg%arena_a, base, v)
      else
         call wire_store_i32 (p%msg, p%seg, base, v, err)
      end if
   end subroutine capnp_list_set_i32_slow

   !> Whole-list read (capn_getv parity). arr is allocated to the length.
   recursive subroutine capnp_list_get_all_i32 (p, arr, err)
      type(capnp_ptr_t), intent(in) :: p
      integer(int32), allocatable, intent(out) :: arr(:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      integer(int64) :: i, n
      integer :: stat
      if (p%esize == unread_esize) then
         call open_pending(p, r, err)
         if (err /= CAPNP_OK) then
            allocate (arr(0), stat=stat)
            return
         end if
         call capnp_list_get_all_i32 (r, arr, err)
         return
      end if
      err = CAPNP_OK
      n = capnp_list_len(p)
      if (n < 0_int64) then
         err = CAPNP_ERR_ALLOC
         allocate (arr(0), stat=stat)
         return
      end if
      if (n > 0_int64 .and. .not. bulk_elem_ok(p, 32)) then
         err = CAPNP_ERR_KIND
         allocate (arr(0), stat=stat)
         return
      end if
      allocate (arr(0:max(n, 1_int64) - 1), stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      if (n == 0_int64) then
         deallocate (arr)
         allocate (arr(0), stat=stat)
         if (stat /= 0) err = CAPNP_ERR_ALLOC
         return
      end if
      do i = 0_int64, n - 1_int64
         arr(i) = capnp_list_get_i32 (p, i, err)
         if (err /= CAPNP_OK) return
      end do
   end subroutine capnp_list_get_all_i32

   !> Whole-list write (capn_setv parity).
   !> size(arr) must equal the length.
   !> A length of zero returns before the kind check.
   !> A positive length copies through capnp_list_set_slice_i32.
   recursive subroutine capnp_list_set_all_i32 (p, arr, err)
      type(capnp_ptr_t), intent(in) :: p
      integer(int32), intent(in) :: arr(0:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      integer(int64) :: n
      ! The volatile local is incremented so each store stays in the procedure.
      integer, volatile :: capnp_pad
      capnp_pad = 0
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      if (p%esize == unread_esize) then
         if (stale_handle(p)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         call open_pending(p, r, err)
         if (err /= CAPNP_OK) return
         call capnp_list_set_all_i32 (r, arr, err)
         return
      end if
      if (stale_handle(p)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      err = CAPNP_OK
      n = capnp_list_len(p)
      if (size(arr, kind=int64) /= n) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (n == 0_int64) return
      call capnp_list_set_slice_i32 (p, 0_int64, n, arr, err)
   end subroutine capnp_list_set_all_i32


   function capnp_get_i64 (p, off, default) result(v)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: off
      integer(int64), intent(in), optional :: default
      integer(int64) :: v, d, w
      integer(int64) :: nb, nlen, at
      integer(int64), pointer :: wv
      d = 0_int64
      if (present(default)) d = default
      v = d
      if (p%esize == unread_esize .or. .not. cp_host_le) then
         v = capnp_get_i64_slow(p, off, default)
         return
      end if
      if (p%kind /= CAPNP_PK_STRUCT .or. .not. associated(p%msg)) return
      if (off < 0_int64) return
      if (p%live_gen /= p%msg%live_gen .or. p%frozen) then
         v = capnp_get_i64_slow(p, off, default)
         return
      end if
      if (p%dbits >= 0_int64) then
         if (p%dbits < 8_int64*8_int64 .or. &
             off > (p%dbits - 8_int64*8_int64)/8_int64) return
         nb = (p%dbits + 7_int64)/8_int64
      else
         if (int(p%dwords, int64)*64_int64 < 8_int64*8_int64 .or. &
             off > (int(p%dwords, int64)*64_int64 - 8_int64*8_int64)/8_int64) &
            return
         nb = int(p%dwords + p%pwords, int64)*8_int64
      end if
      if (p%msg%table_slot == 3 .and. p%seg >= 1) then
         if (p%seg <= p%msg%nsegs .and. p%seg <= size(p%msg%fix_a)) then
            if (p%off >= 0_int64 .and. p%off <= huge(1_int64) - off) then
               at = p%off + off
               if (p%seg > 1) then
                  if (p%msg%fix_a(p%seg)%pool_at < 0_int64) then
                     if (allocated(p%msg%fix_a(p%seg)%loose)) then
                        nlen = p%msg%fix_a(p%seg)%len
                        if (p%off <= nlen) then
                           if (nb <= nlen - p%off) then
                              if (nlen >= int(8, int64)) then
                                 if (at <= nlen - int(8, int64)) then
                                    if (iand(at, int(8 - 1, int64)) == 0_int64) then
                                       call c_f_pointer(c_loc(p%msg%fix_a(p%seg)%loose(at)), wv)
                                       w = wv
                                       v = ieor(w, d)
                                       return
                                    end if
                                 end if
                              end if
                           end if
                        end if
                     end if
                  end if
               else if (p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 8_int64) then
                  if (p%msg%bump_len >= 0_int64 .and. p%msg%bump_len <= p%msg%bump_cap) then
                     if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
                        if (p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
                           nlen = p%msg%bump_len
                           if (p%off <= nlen) then
                              if (nb <= nlen - p%off) then
                                 if (nlen >= int(8, int64)) then
                                    if (at <= nlen - int(8, int64)) then
                                       if (iand(at, int(8 - 1, int64)) == 0_int64) then
                                          call c_f_pointer(c_loc(p%msg%arena_a(at)), wv)
                                          w = wv
                                          v = ieor(w, d)
                                          return
                                       end if
                                    end if
                                 end if
                              end if
                           end if
                        end if
                     end if
                  end if
               end if
            end if
         end if
      end if
            if (p%seg == 1 .and. p%msg%table_slot == 3 .and. &
          p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 0_int64 .and. &
          p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
         if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen .and. &
             p%off + off >= 0_int64 .and. &
             p%off + off <= size(p%msg%arena_a, kind=int64) - 8_int64) then
            w = cp_get_i64 (p%msg%arena_a, p%off + off)
         else
            call wire_load_i64 (p%msg, p%seg, p%off + off, w)
         end if
      else
         call wire_load_i64 (p%msg, p%seg, p%off + off, w)
      end if
      v = ieor(w, d)
   end function capnp_get_i64

   recursive function capnp_get_i64_slow (p, off, default) result(v)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_segment_t), pointer :: capnp__sg
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: off
      integer(int64), intent(in), optional :: default
      integer(int64) :: v, d, capnp__w
      integer(int8), pointer :: capnp__raw(:)
      integer(int64) :: capnp__base, capnp__at, capnp__nb
      logical :: capnp__hit
      integer(int64), pointer :: capnp__wv
      if (p%esize == unread_esize) then
         v = capnp_get_i64_slow(opened(p), off, default)
         return
      end if
      d = 0_int64
      if (present(default)) d = default
      v = d
      if (p%kind /= CAPNP_PK_STRUCT .or. .not. associated(p%msg)) return
      if (off < 0_int64) return
      if (p%dbits >= 0_int64) then
         if (p%dbits < 8_int64*8_int64 .or. off > (p%dbits - 8_int64*8_int64)/8_int64) return
      else
         if (int(p%dwords, int64)*64_int64 < 8_int64*8_int64 .or. &
             off > (int(p%dwords, int64)*64_int64 - 8_int64*8_int64)/8_int64) return
      end if
      if (cp_host_le .and. .not. stale_handle(p) .and. .not. p%frozen) then
         if (p%dbits >= 0_int64) then
            capnp__nb = (p%dbits + 7_int64) / 8_int64
         else
            capnp__nb = int(p%dwords + p%pwords, int64) * 8_int64
         end if
               capnp__hit = .false.
      capnp__raw => null()
      capnp__base = 0_int64
      if (p%msg%table_slot == 3 .and. p%seg >= 1) then
         if (p%seg <= p%msg%nsegs .and. p%seg <= size(p%msg%fix_a)) then
            if (p%off >= 0_int64 .and. capnp__nb >= 0_int64) then
               if (p%seg > 1) then
                  if (p%msg%fix_a(p%seg)%pool_at < 0_int64) then
                     if (allocated(p%msg%fix_a(p%seg)%loose)) then
                        if (p%off <= p%msg%fix_a(p%seg)%len) then
                           if (capnp__nb <= p%msg%fix_a(p%seg)%len - p%off) then
                              capnp__raw => p%msg%fix_a(p%seg)%loose
                              capnp__base = p%off
                              capnp__hit = .true.
                           end if
                        end if
                     end if
                  end if
               else if (p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 8_int64) then
                  if (p%msg%bump_len >= 0_int64 .and. p%msg%bump_len <= p%msg%bump_cap) then
                     if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
                        if (p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
                           if (p%off <= p%msg%bump_len) then
                              if (capnp__nb <= p%msg%bump_len - p%off) then
                                 capnp__raw => p%msg%arena_a
                                 capnp__base = p%off
                                 capnp__hit = .true.
                              end if
                           end if
                        end if
                     end if
                  end if
               end if
            end if
         end if
      end if
      if (.not. capnp__hit) call capnp_word_cold(p%msg, p%seg, p%off, capnp__nb, &
                                               capnp__raw, capnp__base, capnp__hit)
         if (capnp__hit) then
            capnp__at = capnp__base + off
            if (capnp__at >= 0_int64) then
               if (capnp__at <= size(capnp__raw, kind=int64)) then
                  if (iand(capnp__at, int(8 - 1, int64)) == 0_int64) then
                     if (int(8, int64) <= size(capnp__raw, kind=int64) - capnp__at) then
                        call c_f_pointer(c_loc(capnp__raw(capnp__at)), capnp__wv)
                        v = ieor(capnp__wv, d)
                        return
                     end if
                  end if
               end if
            end if
         end if
      end if
            if (p%seg == 1 .and. p%msg%table_slot == 3 .and. &
          p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 0_int64 .and. &
          p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
         if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen .and. &
             p%off + off >= 0_int64 .and. &
             p%off + off <= size(p%msg%arena_a, kind=int64) - 8_int64) then
            capnp__w = cp_get_i64 (p%msg%arena_a, p%off + off)
         else
            call wire_load_i64 (p%msg, p%seg, p%off + off, capnp__w)
         end if
      else
         call wire_load_i64 (p%msg, p%seg, p%off + off, capnp__w)
      end if
      v = ieor(capnp__w, d)
   end function capnp_get_i64_slow

   subroutine capnp_set_i64 (p, off, v, err, default)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: off
      integer(int64), intent(in) :: v
      integer, intent(out) :: err
      integer(int64), intent(in), optional :: default
      integer(int64) :: d, w
      integer(int64) :: nb, nlen, at
      integer(int64), pointer :: wv
      if (p%esize == unread_esize .or. .not. cp_host_le) then
         call capnp_set_i64_slow(p, off, v, err, default)
         return
      end if
      err = CAPNP_OK
      if (p%frozen) then
         err = CAPNP_ERR_ARG
         return
      end if
      d = 0_int64
      if (present(default)) d = default
      if (p%kind /= CAPNP_PK_STRUCT .or. .not. associated(p%msg)) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (p%live_gen /= p%msg%live_gen) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (off < 0_int64) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (p%dbits >= 0_int64) then
         if (p%dbits < 8_int64*8_int64 .or. &
             off > (p%dbits - 8_int64*8_int64)/8_int64) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         nb = (p%dbits + 7_int64)/8_int64
      else
         if (int(p%dwords, int64)*64_int64 < 8_int64*8_int64 .or. &
             off > (int(p%dwords, int64)*64_int64 - 8_int64*8_int64)/8_int64) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         nb = int(p%dwords + p%pwords, int64)*8_int64
      end if
      w = ieor(v, d)
      if (p%msg%table_slot == 3 .and. p%seg >= 1) then
         if (p%seg <= p%msg%nsegs .and. p%seg <= size(p%msg%fix_a)) then
            if (p%off >= 0_int64 .and. p%off <= huge(1_int64) - off) then
               at = p%off + off
               if (p%seg > 1) then
                  if (p%msg%fix_a(p%seg)%pool_at < 0_int64) then
                     if (allocated(p%msg%fix_a(p%seg)%loose)) then
                        nlen = p%msg%fix_a(p%seg)%len
                        if (p%off <= nlen) then
                           if (nb <= nlen - p%off) then
                              if (nlen >= int(8, int64)) then
                                 if (at <= nlen - int(8, int64)) then
                                    if (iand(at, int(8 - 1, int64)) == 0_int64) then
                                       call c_f_pointer(c_loc(p%msg%fix_a(p%seg)%loose(at)), wv)
                                       wv = w
                                       return
                                    end if
                                 end if
                              end if
                           end if
                        end if
                     end if
                  end if
               else if (p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 8_int64) then
                  if (p%msg%bump_len >= 0_int64 .and. p%msg%bump_len <= p%msg%bump_cap) then
                     if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
                        if (p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
                           nlen = p%msg%bump_len
                           if (p%off <= nlen) then
                              if (nb <= nlen - p%off) then
                                 if (nlen >= int(8, int64)) then
                                    if (at <= nlen - int(8, int64)) then
                                       if (iand(at, int(8 - 1, int64)) == 0_int64) then
                                          call c_f_pointer(c_loc(p%msg%arena_a(at)), wv)
                                          wv = w
                                          return
                                       end if
                                    end if
                                 end if
                              end if
                           end if
                        end if
                     end if
                  end if
               end if
            end if
         end if
      end if
      call capnp_set_i64_slow(p, off, v, err, default)
   end subroutine capnp_set_i64

   recursive subroutine capnp_set_i64_slow (p, off, v, err, default)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_segment_t), pointer :: capnp__sg
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: off
      integer(int64), intent(in) :: v
      integer, intent(out) :: err
      integer(int64), intent(in), optional :: default
      integer(int64) :: d, capnp__w
      integer(int8), pointer :: capnp__raw(:)
      integer(int64) :: capnp__base, capnp__at, capnp__nb
      logical :: capnp__hit
      integer(int64), pointer :: capnp__wv
      if (p%esize == unread_esize) then
         if (stale_handle(p)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         call capnp_set_i64_slow(opened(p), off, v, err, default)
         return
      end if
      err = CAPNP_OK
      if (p%frozen) then
         err = CAPNP_ERR_ARG
         return
      end if
      d = 0_int64
      if (present(default)) d = default
      if (p%kind /= CAPNP_PK_STRUCT .or. .not. associated(p%msg)) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (p%live_gen /= p%msg%live_gen) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (off < 0_int64) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (p%dbits >= 0_int64) then
         if (p%dbits < 8_int64*8_int64 .or. &
             off > (p%dbits - 8_int64*8_int64)/8_int64) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
      else if (int(p%dwords, int64)*64_int64 < 8_int64*8_int64 .or. &
               off > (int(p%dwords, int64)*64_int64 - 8_int64*8_int64)/8_int64) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      capnp__w = ieor(v, d)
      if (cp_host_le .and. .not. stale_handle(p) .and. .not. p%frozen) then
         if (p%dbits >= 0_int64) then
            capnp__nb = (p%dbits + 7_int64) / 8_int64
         else
            capnp__nb = int(p%dwords + p%pwords, int64) * 8_int64
         end if
               capnp__hit = .false.
      capnp__raw => null()
      capnp__base = 0_int64
      if (p%msg%table_slot == 3 .and. p%seg >= 1) then
         if (p%seg <= p%msg%nsegs .and. p%seg <= size(p%msg%fix_a)) then
            if (p%off >= 0_int64 .and. capnp__nb >= 0_int64) then
               if (p%seg > 1) then
                  if (p%msg%fix_a(p%seg)%pool_at < 0_int64) then
                     if (allocated(p%msg%fix_a(p%seg)%loose)) then
                        if (p%off <= p%msg%fix_a(p%seg)%len) then
                           if (capnp__nb <= p%msg%fix_a(p%seg)%len - p%off) then
                              capnp__raw => p%msg%fix_a(p%seg)%loose
                              capnp__base = p%off
                              capnp__hit = .true.
                           end if
                        end if
                     end if
                  end if
               else if (p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 8_int64) then
                  if (p%msg%bump_len >= 0_int64 .and. p%msg%bump_len <= p%msg%bump_cap) then
                     if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
                        if (p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
                           if (p%off <= p%msg%bump_len) then
                              if (capnp__nb <= p%msg%bump_len - p%off) then
                                 capnp__raw => p%msg%arena_a
                                 capnp__base = p%off
                                 capnp__hit = .true.
                              end if
                           end if
                        end if
                     end if
                  end if
               end if
            end if
         end if
      end if
      if (.not. capnp__hit) call capnp_word_cold(p%msg, p%seg, p%off, capnp__nb, &
                                               capnp__raw, capnp__base, capnp__hit)
         if (capnp__hit) then
            capnp__at = capnp__base + off
            if (capnp__at >= 0_int64) then
               if (capnp__at <= size(capnp__raw, kind=int64)) then
                  if (iand(capnp__at, int(8 - 1, int64)) == 0_int64) then
                     if (int(8, int64) <= size(capnp__raw, kind=int64) - capnp__at) then
                        call c_f_pointer(c_loc(capnp__raw(capnp__at)), capnp__wv)
                        capnp__wv = capnp__w
                        return
                     end if
                  end if
               end if
            end if
         end if
      end if
      call store_live(p, err)
      if (err /= CAPNP_OK) return
            if (p%seg == 1 .and. p%msg%table_slot == 3 .and. &
          p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 0_int64 .and. &
          p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
         call cp_put_i64 (p%msg%arena_a, p%off + off, capnp__w)
      else
         call wire_store_i64 (p%msg, p%seg, p%off + off, capnp__w, err)
      end if
   end subroutine capnp_set_i64_slow



   function capnp_list_get_i64 (p, i, err) result(v)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: i
      integer, intent(out) :: err
      integer(int64) :: v
      integer(int64) :: nlen, at
      integer(int64), pointer :: wv
      err = CAPNP_OK
      v = 0_int64
      if (associated(p%msg) .and. cp_host_le) then
         if (p%live_gen == p%msg%live_gen .and. .not. p%frozen) then
            if (p%kind == CAPNP_PK_LIST .and. p%esize == CAPNP_SZ_EIGHT) then
               if (i >= 0_int64 .and. i < p%nelem) then
                  if (p%msg%table_slot == 3 .and. p%seg <= p%msg%nsegs) then
                     if (p%off >= 0_int64 .and. iand(p%off, int(8 - 1, int64)) == 0_int64) then
                        if (p%seg == 2) then
                           if (p%msg%fix_a(2)%pool_at < 0_int64) then
                              if (allocated(p%msg%fix_a(2)%loose)) then
                                 nlen = p%msg%fix_a(2)%len
                                 if (p%off <= nlen) then
                                    if (p%nelem <= iand(nlen - p%off, -8_int64)/int(8, int64)) then
                                       at = p%off + i*int(8, int64)
                                       call c_f_pointer(c_loc(p%msg%fix_a(2)%loose(at)), wv)
                                       v = wv
                                       return
                                    end if
                                 end if
                              end if
                           end if
                        else if (p%seg == 1) then
                           if (p%msg%bump_gen /= 0_int64 .and. p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
                              if (p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
                                 nlen = p%msg%bump_len
                                 if (nlen <= p%msg%bump_cap .and. p%off <= nlen) then
                                    if (p%nelem <= iand(nlen - p%off, -8_int64)/int(8, int64)) then
                                       at = p%off + i*int(8, int64)
                                       call c_f_pointer(c_loc(p%msg%arena_a(at)), wv)
                                       v = wv
                                       return
                                    end if
                                 end if
                              end if
                           end if
                        end if
                     end if
                  end if
               end if
            end if
         end if
      end if
      v = capnp_list_get_i64_slow(p, i, err)
   end function capnp_list_get_i64

   subroutine capnp_list_set_i64 (p, i, v, err)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: i
      integer(int64), intent(in) :: v
      integer, intent(out) :: err
      integer(int64) :: nlen, at
      integer(int64), pointer :: wv
      err = CAPNP_OK
      if (associated(p%msg) .and. cp_host_le) then
         if (p%live_gen == p%msg%live_gen .and. .not. p%frozen) then
            if (p%kind == CAPNP_PK_LIST .and. p%esize == CAPNP_SZ_EIGHT) then
               if (i >= 0_int64 .and. i < p%nelem) then
                  if (p%msg%table_slot == 3 .and. p%seg <= p%msg%nsegs) then
                     if (p%off >= 0_int64 .and. iand(p%off, int(8 - 1, int64)) == 0_int64) then
                        if (p%seg == 2) then
                           if (p%msg%fix_a(2)%pool_at < 0_int64) then
                              if (allocated(p%msg%fix_a(2)%loose)) then
                                 nlen = p%msg%fix_a(2)%len
                                 if (p%off <= nlen) then
                                    if (p%nelem <= iand(nlen - p%off, -8_int64)/int(8, int64)) then
                                       at = p%off + i*int(8, int64)
                                       call c_f_pointer(c_loc(p%msg%fix_a(2)%loose(at)), wv)
                                       wv = v
                                       return
                                    end if
                                 end if
                              end if
                           end if
                        else if (p%seg == 1) then
                           if (p%msg%bump_gen /= 0_int64 .and. p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
                              if (p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
                                 nlen = p%msg%bump_len
                                 if (nlen <= p%msg%bump_cap .and. p%off <= nlen) then
                                    if (p%nelem <= iand(nlen - p%off, -8_int64)/int(8, int64)) then
                                       at = p%off + i*int(8, int64)
                                       call c_f_pointer(c_loc(p%msg%arena_a(at)), wv)
                                       wv = v
                                       return
                                    end if
                                 end if
                              end if
                           end if
                        end if
                     end if
                  end if
               end if
            end if
         end if
      end if
      call capnp_list_set_i64_slow(p, i, v, err)
   end subroutine capnp_list_set_i64

   recursive function capnp_list_get_i64_slow(p, i, err) result(v)
#if defined(__GNUC__) && (__GNUC__ >= 13)
      !GCC$ ATTRIBUTES NOINLINE :: capnp_list_get_i64_slow
#endif
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_segment_t), pointer :: capnp__sg
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: i
      integer, intent(out) :: err
      integer(int64) :: v
      integer(int64) :: base
      if (p%esize == unread_esize) then
         v = capnp_list_get_i64_slow(opened(p), i, err)
         return
      end if
      err = CAPNP_OK
      v = 0_int64
      base = list_elem_base(p, i, 64, err)
      if (err /= CAPNP_OK) return
            if (p%seg == 1 .and. p%msg%table_slot == 3 .and. &
          p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 0_int64 .and. &
          p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
         if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen .and. &
             base >= 0_int64 .and. &
             base <= size(p%msg%arena_a, kind=int64) - 8_int64) then
            v = cp_get_i64 (p%msg%arena_a, base)
         else
            call wire_load_i64 (p%msg, p%seg, base, v)
         end if
      else
         call wire_load_i64 (p%msg, p%seg, base, v)
      end if
   end function capnp_list_get_i64_slow

   recursive subroutine capnp_list_set_i64_slow(p, i, v, err)
#if defined(__GNUC__) && (__GNUC__ >= 13)
      !GCC$ ATTRIBUTES NOINLINE :: capnp_list_set_i64_slow
#endif
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_segment_t), pointer :: capnp__sg
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: i
      integer(int64), intent(in) :: v
      integer, intent(out) :: err
      integer(int64) :: base
      if (p%esize == unread_esize) then
         if (stale_handle(p)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         call capnp_list_set_i64_slow(opened(p), i, v, err)
         return
      end if
      if (stale_handle(p)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      err = CAPNP_OK
      if (p%frozen) then
         err = CAPNP_ERR_ARG
         return
      end if
      base = list_elem_base(p, i, 64, err)
      if (err /= CAPNP_OK) return
      call store_live(p, err)
      if (err /= CAPNP_OK) return
            if (p%seg == 1 .and. p%msg%table_slot == 3 .and. &
          p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 0_int64 .and. &
          p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
         call cp_put_i64 (p%msg%arena_a, base, v)
      else
         call wire_store_i64 (p%msg, p%seg, base, v, err)
      end if
   end subroutine capnp_list_set_i64_slow

   !> Whole-list read (capn_getv parity). arr is allocated to the length.
   recursive subroutine capnp_list_get_all_i64 (p, arr, err)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), allocatable, intent(out) :: arr(:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      integer(int64) :: i, n
      integer :: stat
      if (p%esize == unread_esize) then
         call open_pending(p, r, err)
         if (err /= CAPNP_OK) then
            allocate (arr(0), stat=stat)
            return
         end if
         call capnp_list_get_all_i64 (r, arr, err)
         return
      end if
      err = CAPNP_OK
      n = capnp_list_len(p)
      if (n < 0_int64) then
         err = CAPNP_ERR_ALLOC
         allocate (arr(0), stat=stat)
         return
      end if
      if (n > 0_int64 .and. .not. bulk_elem_ok(p, 64)) then
         err = CAPNP_ERR_KIND
         allocate (arr(0), stat=stat)
         return
      end if
      allocate (arr(0:max(n, 1_int64) - 1), stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      if (n == 0_int64) then
         deallocate (arr)
         allocate (arr(0), stat=stat)
         if (stat /= 0) err = CAPNP_ERR_ALLOC
         return
      end if
      do i = 0_int64, n - 1_int64
         arr(i) = capnp_list_get_i64 (p, i, err)
         if (err /= CAPNP_OK) return
      end do
   end subroutine capnp_list_get_all_i64

   !> Whole-list write (capn_setv parity).
   !> size(arr) must equal the length.
   !> A length of zero returns before the kind check.
   !> A positive length copies through capnp_list_set_slice_i64.
   recursive subroutine capnp_list_set_all_i64 (p, arr, err)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: arr(0:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      integer(int64) :: n
      ! The volatile local is incremented so each store stays in the procedure.
      integer, volatile :: capnp_pad
      capnp_pad = 0
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      if (p%esize == unread_esize) then
         if (stale_handle(p)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         call open_pending(p, r, err)
         if (err /= CAPNP_OK) return
         call capnp_list_set_all_i64 (r, arr, err)
         return
      end if
      if (stale_handle(p)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      err = CAPNP_OK
      n = capnp_list_len(p)
      if (size(arr, kind=int64) /= n) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (n == 0_int64) return
      call capnp_list_set_slice_i64 (p, 0_int64, n, arr, err)
   end subroutine capnp_list_set_all_i64


   ! Unsigned views: same wire bytes, widened into the next signed kind so
   ! the full unsigned range is representable.
   function capnp_get_u8 (p, off, default) result(v)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: off
      integer(int16), intent(in), optional :: default
      integer(int16) :: v, d
      integer(int8) :: w
      integer(int64) :: nb, nlen, at
      d = 0_int16
      if (present(default)) d = default
      v = d
      if (p%esize == unread_esize .or. .not. cp_host_le) then
         v = capnp_get_u8_slow(p, off, default)
         return
      end if
      if (p%kind /= CAPNP_PK_STRUCT .or. .not. associated(p%msg)) return
      if (off < 0_int64) return
      if (p%live_gen /= p%msg%live_gen .or. p%frozen) then
         v = capnp_get_u8_slow(p, off, default)
         return
      end if
      if (p%dbits >= 0_int64) then
         if (p%dbits < 1_int64*8_int64 .or. &
             off > (p%dbits - 1_int64*8_int64)/8_int64) return
         nb = (p%dbits + 7_int64)/8_int64
      else
         if (int(p%dwords, int64)*64_int64 < 1_int64*8_int64 .or. &
             off > (int(p%dwords, int64)*64_int64 - 1_int64*8_int64)/8_int64) &
            return
         nb = int(p%dwords + p%pwords, int64)*8_int64
      end if
      if (p%msg%table_slot == 3 .and. p%seg >= 1) then
         if (p%seg <= p%msg%nsegs .and. p%seg <= size(p%msg%fix_a)) then
            if (p%off >= 0_int64 .and. p%off <= huge(1_int64) - off) then
               at = p%off + off
               if (p%seg > 1) then
                  if (p%msg%fix_a(p%seg)%pool_at < 0_int64) then
                     if (allocated(p%msg%fix_a(p%seg)%loose)) then
                        nlen = p%msg%fix_a(p%seg)%len
                        if (p%off <= nlen) then
                           if (nb <= nlen - p%off) then
                              if (nlen >= int(1, int64)) then
                                 if (at <= nlen - int(1, int64)) then
                                    if (iand(at, int(1 - 1, int64)) == 0_int64) then
                                       w = p%msg%fix_a(p%seg)%loose(at)
                                       v = ieor(iand(int(w, int16), 255_int16), d)
                                       return
                                    end if
                                 end if
                              end if
                           end if
                        end if
                     end if
                  end if
               else if (p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 8_int64) then
                  if (p%msg%bump_len >= 0_int64 .and. p%msg%bump_len <= p%msg%bump_cap) then
                     if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
                        if (p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
                           nlen = p%msg%bump_len
                           if (p%off <= nlen) then
                              if (nb <= nlen - p%off) then
                                 if (nlen >= int(1, int64)) then
                                    if (at <= nlen - int(1, int64)) then
                                       if (iand(at, int(1 - 1, int64)) == 0_int64) then
                                          w = p%msg%arena_a(at)
                                          v = ieor(iand(int(w, int16), 255_int16), d)
                                          return
                                       end if
                                    end if
                                 end if
                              end if
                           end if
                        end if
                     end if
                  end if
               end if
            end if
         end if
      end if
            if (p%seg == 1 .and. p%msg%table_slot == 3 .and. &
          p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 0_int64 .and. &
          p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
         if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen .and. &
             p%off + off >= 0_int64 .and. &
             p%off + off <= size(p%msg%arena_a, kind=int64) - 1_int64) then
            w = cp_get_i8 (p%msg%arena_a, p%off + off)
         else
            call wire_load_i8 (p%msg, p%seg, p%off + off, w)
         end if
      else
         call wire_load_i8 (p%msg, p%seg, p%off + off, w)
      end if
      v = ieor(iand(int(w, int16), 255_int16), d)
   end function capnp_get_u8

   recursive function capnp_get_u8_slow (p, off, default) result(v)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_segment_t), pointer :: capnp__sg
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: off
      integer(int16), intent(in), optional :: default
      integer(int16) :: v, d
      integer(int8) :: capnp__w
      integer(int8), pointer :: capnp__raw(:)
      integer(int64) :: capnp__base, capnp__at, capnp__nb
      logical :: capnp__hit
      if (p%esize == unread_esize) then
         v = capnp_get_u8_slow(opened(p), off, default)
         return
      end if
      d = 0_int16
      if (present(default)) d = default
      v = d
      if (p%kind /= CAPNP_PK_STRUCT .or. .not. associated(p%msg)) return
      if (off < 0_int64) return
      if (p%dbits >= 0_int64) then
         if (p%dbits < 1_int64*8_int64 .or. off > (p%dbits - 1_int64*8_int64)/8_int64) return
      else
         if (int(p%dwords, int64)*64_int64 < 1_int64*8_int64 .or. &
             off > (int(p%dwords, int64)*64_int64 - 1_int64*8_int64)/8_int64) return
      end if
      if (cp_host_le .and. .not. stale_handle(p) .and. .not. p%frozen) then
         if (p%dbits >= 0_int64) then
            capnp__nb = (p%dbits + 7_int64) / 8_int64
         else
            capnp__nb = int(p%dwords + p%pwords, int64) * 8_int64
         end if
               capnp__hit = .false.
      capnp__raw => null()
      capnp__base = 0_int64
      if (p%msg%table_slot == 3 .and. p%seg >= 1) then
         if (p%seg <= p%msg%nsegs .and. p%seg <= size(p%msg%fix_a)) then
            if (p%off >= 0_int64 .and. capnp__nb >= 0_int64) then
               if (p%seg > 1) then
                  if (p%msg%fix_a(p%seg)%pool_at < 0_int64) then
                     if (allocated(p%msg%fix_a(p%seg)%loose)) then
                        if (p%off <= p%msg%fix_a(p%seg)%len) then
                           if (capnp__nb <= p%msg%fix_a(p%seg)%len - p%off) then
                              capnp__raw => p%msg%fix_a(p%seg)%loose
                              capnp__base = p%off
                              capnp__hit = .true.
                           end if
                        end if
                     end if
                  end if
               else if (p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 8_int64) then
                  if (p%msg%bump_len >= 0_int64 .and. p%msg%bump_len <= p%msg%bump_cap) then
                     if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
                        if (p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
                           if (p%off <= p%msg%bump_len) then
                              if (capnp__nb <= p%msg%bump_len - p%off) then
                                 capnp__raw => p%msg%arena_a
                                 capnp__base = p%off
                                 capnp__hit = .true.
                              end if
                           end if
                        end if
                     end if
                  end if
               end if
            end if
         end if
      end if
      if (.not. capnp__hit) call capnp_word_cold(p%msg, p%seg, p%off, capnp__nb, &
                                               capnp__raw, capnp__base, capnp__hit)
         if (capnp__hit) then
            capnp__at = capnp__base + off
            if (capnp__at >= 0_int64) then
               if (capnp__at <= size(capnp__raw, kind=int64)) then
                  if (iand(capnp__at, int(1 - 1, int64)) == 0_int64) then
                     if (int(1, int64) <= size(capnp__raw, kind=int64) - capnp__at) then
                        capnp__w = capnp__raw(capnp__at)
                        v = ieor(iand(int(capnp__w, int16), 255_int16), d)
                        return
                     end if
                  end if
               end if
            end if
         end if
      end if
            if (p%seg == 1 .and. p%msg%table_slot == 3 .and. &
          p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 0_int64 .and. &
          p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
         if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen .and. &
             p%off + off >= 0_int64 .and. &
             p%off + off <= size(p%msg%arena_a, kind=int64) - 1_int64) then
            capnp__w = cp_get_i8 (p%msg%arena_a, p%off + off)
         else
            call wire_load_i8 (p%msg, p%seg, p%off + off, capnp__w)
         end if
      else
         call wire_load_i8 (p%msg, p%seg, p%off + off, capnp__w)
      end if
      v = ieor(iand(int(capnp__w, int16), 255_int16), d)
   end function capnp_get_u8_slow

   subroutine capnp_set_u8 (p, off, v, err, default)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: off
      integer(int16), intent(in) :: v
      integer, intent(out) :: err
      integer(int16), intent(in), optional :: default
      integer(int16) :: d, x
      integer(int8) :: w
      integer(int64) :: u
      integer(int64) :: nb, nlen, at
      if (p%esize == unread_esize .or. .not. cp_host_le) then
         call capnp_set_u8_slow(p, off, v, err, default)
         return
      end if
      err = CAPNP_OK
      if (p%frozen) then
         err = CAPNP_ERR_ARG
         return
      end if
      d = 0_int16
      if (present(default)) d = default
      if (p%kind /= CAPNP_PK_STRUCT .or. .not. associated(p%msg)) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (p%live_gen /= p%msg%live_gen) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (off < 0_int64) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (p%dbits >= 0_int64) then
         if (p%dbits < 1_int64*8_int64 .or. &
             off > (p%dbits - 1_int64*8_int64)/8_int64) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         nb = (p%dbits + 7_int64)/8_int64
      else
         if (int(p%dwords, int64)*64_int64 < 1_int64*8_int64 .or. &
             off > (int(p%dwords, int64)*64_int64 - 1_int64*8_int64)/8_int64) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         nb = int(p%dwords + p%pwords, int64)*8_int64
      end if
      x = iand(ieor(v, d), 255_int16)
      u = int(x, int64)
      if (u > 127_int64) u = u - 256_int64
      w = int(u, int8)
      if (p%msg%table_slot == 3 .and. p%seg >= 1) then
         if (p%seg <= p%msg%nsegs .and. p%seg <= size(p%msg%fix_a)) then
            if (p%off >= 0_int64 .and. p%off <= huge(1_int64) - off) then
               at = p%off + off
               if (p%seg > 1) then
                  if (p%msg%fix_a(p%seg)%pool_at < 0_int64) then
                     if (allocated(p%msg%fix_a(p%seg)%loose)) then
                        nlen = p%msg%fix_a(p%seg)%len
                        if (p%off <= nlen) then
                           if (nb <= nlen - p%off) then
                              if (nlen >= int(1, int64)) then
                                 if (at <= nlen - int(1, int64)) then
                                    if (iand(at, int(1 - 1, int64)) == 0_int64) then
                                       p%msg%fix_a(p%seg)%loose(at) = w
                                       return
                                    end if
                                 end if
                              end if
                           end if
                        end if
                     end if
                  end if
               else if (p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 8_int64) then
                  if (p%msg%bump_len >= 0_int64 .and. p%msg%bump_len <= p%msg%bump_cap) then
                     if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
                        if (p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
                           nlen = p%msg%bump_len
                           if (p%off <= nlen) then
                              if (nb <= nlen - p%off) then
                                 if (nlen >= int(1, int64)) then
                                    if (at <= nlen - int(1, int64)) then
                                       if (iand(at, int(1 - 1, int64)) == 0_int64) then
                                          p%msg%arena_a(at) = w
                                          return
                                       end if
                                    end if
                                 end if
                              end if
                           end if
                        end if
                     end if
                  end if
               end if
            end if
         end if
      end if
      call capnp_set_u8_slow(p, off, v, err, default)
   end subroutine capnp_set_u8

   recursive subroutine capnp_set_u8_slow (p, off, v, err, default)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_segment_t), pointer :: capnp__sg
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: off
      integer(int16), intent(in) :: v
      integer, intent(out) :: err
      integer(int16), intent(in), optional :: default
      integer(int16) :: d, x
      integer(int8) :: capnp__w
      integer(int64) :: u
      integer(int8), pointer :: capnp__raw(:)
      integer(int64) :: capnp__base, capnp__at, capnp__nb
      logical :: capnp__hit
      if (p%esize == unread_esize) then
         if (stale_handle(p)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         call capnp_set_u8_slow(opened(p), off, v, err, default)
         return
      end if
      err = CAPNP_OK
      if (p%frozen) then
         err = CAPNP_ERR_ARG
         return
      end if
      d = 0_int16
      if (present(default)) d = default
      if (p%kind /= CAPNP_PK_STRUCT .or. .not. associated(p%msg)) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (p%live_gen /= p%msg%live_gen) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (off < 0_int64) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (p%dbits >= 0_int64) then
         if (p%dbits < 1_int64*8_int64 .or. &
             off > (p%dbits - 1_int64*8_int64)/8_int64) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
      else if (int(p%dwords, int64)*64_int64 < 1_int64*8_int64 .or. &
               off > (int(p%dwords, int64)*64_int64 - 1_int64*8_int64)/8_int64) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      x = iand(ieor(v, d), 255_int16)
      u = int(x, int64)
      if (u > 127_int64) u = u - 256_int64
      capnp__w = int(u, int8)
      if (cp_host_le .and. .not. stale_handle(p) .and. .not. p%frozen) then
         if (p%dbits >= 0_int64) then
            capnp__nb = (p%dbits + 7_int64) / 8_int64
         else
            capnp__nb = int(p%dwords + p%pwords, int64) * 8_int64
         end if
               capnp__hit = .false.
      capnp__raw => null()
      capnp__base = 0_int64
      if (p%msg%table_slot == 3 .and. p%seg >= 1) then
         if (p%seg <= p%msg%nsegs .and. p%seg <= size(p%msg%fix_a)) then
            if (p%off >= 0_int64 .and. capnp__nb >= 0_int64) then
               if (p%seg > 1) then
                  if (p%msg%fix_a(p%seg)%pool_at < 0_int64) then
                     if (allocated(p%msg%fix_a(p%seg)%loose)) then
                        if (p%off <= p%msg%fix_a(p%seg)%len) then
                           if (capnp__nb <= p%msg%fix_a(p%seg)%len - p%off) then
                              capnp__raw => p%msg%fix_a(p%seg)%loose
                              capnp__base = p%off
                              capnp__hit = .true.
                           end if
                        end if
                     end if
                  end if
               else if (p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 8_int64) then
                  if (p%msg%bump_len >= 0_int64 .and. p%msg%bump_len <= p%msg%bump_cap) then
                     if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
                        if (p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
                           if (p%off <= p%msg%bump_len) then
                              if (capnp__nb <= p%msg%bump_len - p%off) then
                                 capnp__raw => p%msg%arena_a
                                 capnp__base = p%off
                                 capnp__hit = .true.
                              end if
                           end if
                        end if
                     end if
                  end if
               end if
            end if
         end if
      end if
      if (.not. capnp__hit) call capnp_word_cold(p%msg, p%seg, p%off, capnp__nb, &
                                               capnp__raw, capnp__base, capnp__hit)
         if (capnp__hit) then
            capnp__at = capnp__base + off
            if (capnp__at >= 0_int64) then
               if (capnp__at <= size(capnp__raw, kind=int64)) then
                  if (iand(capnp__at, int(1 - 1, int64)) == 0_int64) then
                     if (int(1, int64) <= size(capnp__raw, kind=int64) - capnp__at) then
                        capnp__raw(capnp__at) = capnp__w
                        return
                     end if
                  end if
               end if
            end if
         end if
      end if
      call store_live(p, err)
      if (err /= CAPNP_OK) return
            if (p%seg == 1 .and. p%msg%table_slot == 3 .and. &
          p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 0_int64 .and. &
          p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
         call cp_put_i8 (p%msg%arena_a, p%off + off, capnp__w)
      else
         call wire_store_i8 (p%msg, p%seg, p%off + off, capnp__w, err)
      end if
   end subroutine capnp_set_u8_slow

   function capnp_get_u16 (p, off, default) result(v)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: off
      integer(int32), intent(in), optional :: default
      integer(int32) :: v, d
      integer(int16) :: w
      integer(int64) :: nb, nlen, at
      integer(int16), pointer :: wv
      d = 0_int32
      if (present(default)) d = default
      v = d
      if (p%esize == unread_esize .or. .not. cp_host_le) then
         v = capnp_get_u16_slow(p, off, default)
         return
      end if
      if (p%kind /= CAPNP_PK_STRUCT .or. .not. associated(p%msg)) return
      if (off < 0_int64) return
      if (p%live_gen /= p%msg%live_gen .or. p%frozen) then
         v = capnp_get_u16_slow(p, off, default)
         return
      end if
      if (p%dbits >= 0_int64) then
         if (p%dbits < 2_int64*8_int64 .or. &
             off > (p%dbits - 2_int64*8_int64)/8_int64) return
         nb = (p%dbits + 7_int64)/8_int64
      else
         if (int(p%dwords, int64)*64_int64 < 2_int64*8_int64 .or. &
             off > (int(p%dwords, int64)*64_int64 - 2_int64*8_int64)/8_int64) &
            return
         nb = int(p%dwords + p%pwords, int64)*8_int64
      end if
      if (p%msg%table_slot == 3 .and. p%seg >= 1) then
         if (p%seg <= p%msg%nsegs .and. p%seg <= size(p%msg%fix_a)) then
            if (p%off >= 0_int64 .and. p%off <= huge(1_int64) - off) then
               at = p%off + off
               if (p%seg > 1) then
                  if (p%msg%fix_a(p%seg)%pool_at < 0_int64) then
                     if (allocated(p%msg%fix_a(p%seg)%loose)) then
                        nlen = p%msg%fix_a(p%seg)%len
                        if (p%off <= nlen) then
                           if (nb <= nlen - p%off) then
                              if (nlen >= int(2, int64)) then
                                 if (at <= nlen - int(2, int64)) then
                                    if (iand(at, int(2 - 1, int64)) == 0_int64) then
                                       call c_f_pointer(c_loc(p%msg%fix_a(p%seg)%loose(at)), wv)
                                       w = wv
                                       v = ieor(iand(int(w, int32), 65535_int32), d)
                                       return
                                    end if
                                 end if
                              end if
                           end if
                        end if
                     end if
                  end if
               else if (p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 8_int64) then
                  if (p%msg%bump_len >= 0_int64 .and. p%msg%bump_len <= p%msg%bump_cap) then
                     if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
                        if (p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
                           nlen = p%msg%bump_len
                           if (p%off <= nlen) then
                              if (nb <= nlen - p%off) then
                                 if (nlen >= int(2, int64)) then
                                    if (at <= nlen - int(2, int64)) then
                                       if (iand(at, int(2 - 1, int64)) == 0_int64) then
                                          call c_f_pointer(c_loc(p%msg%arena_a(at)), wv)
                                          w = wv
                                          v = ieor(iand(int(w, int32), 65535_int32), d)
                                          return
                                       end if
                                    end if
                                 end if
                              end if
                           end if
                        end if
                     end if
                  end if
               end if
            end if
         end if
      end if
            if (p%seg == 1 .and. p%msg%table_slot == 3 .and. &
          p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 0_int64 .and. &
          p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
         if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen .and. &
             p%off + off >= 0_int64 .and. &
             p%off + off <= size(p%msg%arena_a, kind=int64) - 2_int64) then
            w = cp_get_i16 (p%msg%arena_a, p%off + off)
         else
            call wire_load_i16 (p%msg, p%seg, p%off + off, w)
         end if
      else
         call wire_load_i16 (p%msg, p%seg, p%off + off, w)
      end if
      v = ieor(iand(int(w, int32), 65535_int32), d)
   end function capnp_get_u16

   recursive function capnp_get_u16_slow (p, off, default) result(v)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_segment_t), pointer :: capnp__sg
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: off
      integer(int32), intent(in), optional :: default
      integer(int32) :: v, d
      integer(int16) :: capnp__w
      integer(int8), pointer :: capnp__raw(:)
      integer(int64) :: capnp__base, capnp__at, capnp__nb
      logical :: capnp__hit
      integer(int16), pointer :: capnp__wv
      if (p%esize == unread_esize) then
         v = capnp_get_u16_slow(opened(p), off, default)
         return
      end if
      d = 0_int32
      if (present(default)) d = default
      v = d
      if (p%kind /= CAPNP_PK_STRUCT .or. .not. associated(p%msg)) return
      if (off < 0_int64) return
      if (p%dbits >= 0_int64) then
         if (p%dbits < 2_int64*8_int64 .or. off > (p%dbits - 2_int64*8_int64)/8_int64) return
      else
         if (int(p%dwords, int64)*64_int64 < 2_int64*8_int64 .or. &
             off > (int(p%dwords, int64)*64_int64 - 2_int64*8_int64)/8_int64) return
      end if
      if (cp_host_le .and. .not. stale_handle(p) .and. .not. p%frozen) then
         if (p%dbits >= 0_int64) then
            capnp__nb = (p%dbits + 7_int64) / 8_int64
         else
            capnp__nb = int(p%dwords + p%pwords, int64) * 8_int64
         end if
               capnp__hit = .false.
      capnp__raw => null()
      capnp__base = 0_int64
      if (p%msg%table_slot == 3 .and. p%seg >= 1) then
         if (p%seg <= p%msg%nsegs .and. p%seg <= size(p%msg%fix_a)) then
            if (p%off >= 0_int64 .and. capnp__nb >= 0_int64) then
               if (p%seg > 1) then
                  if (p%msg%fix_a(p%seg)%pool_at < 0_int64) then
                     if (allocated(p%msg%fix_a(p%seg)%loose)) then
                        if (p%off <= p%msg%fix_a(p%seg)%len) then
                           if (capnp__nb <= p%msg%fix_a(p%seg)%len - p%off) then
                              capnp__raw => p%msg%fix_a(p%seg)%loose
                              capnp__base = p%off
                              capnp__hit = .true.
                           end if
                        end if
                     end if
                  end if
               else if (p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 8_int64) then
                  if (p%msg%bump_len >= 0_int64 .and. p%msg%bump_len <= p%msg%bump_cap) then
                     if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
                        if (p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
                           if (p%off <= p%msg%bump_len) then
                              if (capnp__nb <= p%msg%bump_len - p%off) then
                                 capnp__raw => p%msg%arena_a
                                 capnp__base = p%off
                                 capnp__hit = .true.
                              end if
                           end if
                        end if
                     end if
                  end if
               end if
            end if
         end if
      end if
      if (.not. capnp__hit) call capnp_word_cold(p%msg, p%seg, p%off, capnp__nb, &
                                               capnp__raw, capnp__base, capnp__hit)
         if (capnp__hit) then
            capnp__at = capnp__base + off
            if (capnp__at >= 0_int64) then
               if (capnp__at <= size(capnp__raw, kind=int64)) then
                  if (iand(capnp__at, int(2 - 1, int64)) == 0_int64) then
                     if (int(2, int64) <= size(capnp__raw, kind=int64) - capnp__at) then
                        call c_f_pointer(c_loc(capnp__raw(capnp__at)), capnp__wv)
                        capnp__w = capnp__wv
                        v = ieor(iand(int(capnp__w, int32), 65535_int32), d)
                        return
                     end if
                  end if
               end if
            end if
         end if
      end if
            if (p%seg == 1 .and. p%msg%table_slot == 3 .and. &
          p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 0_int64 .and. &
          p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
         if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen .and. &
             p%off + off >= 0_int64 .and. &
             p%off + off <= size(p%msg%arena_a, kind=int64) - 2_int64) then
            capnp__w = cp_get_i16 (p%msg%arena_a, p%off + off)
         else
            call wire_load_i16 (p%msg, p%seg, p%off + off, capnp__w)
         end if
      else
         call wire_load_i16 (p%msg, p%seg, p%off + off, capnp__w)
      end if
      v = ieor(iand(int(capnp__w, int32), 65535_int32), d)
   end function capnp_get_u16_slow

   subroutine capnp_set_u16 (p, off, v, err, default)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: off
      integer(int32), intent(in) :: v
      integer, intent(out) :: err
      integer(int32), intent(in), optional :: default
      integer(int32) :: d, x
      integer(int16) :: w
      integer(int64) :: u
      integer(int64) :: nb, nlen, at
      integer(int16), pointer :: wv
      if (p%esize == unread_esize .or. .not. cp_host_le) then
         call capnp_set_u16_slow(p, off, v, err, default)
         return
      end if
      err = CAPNP_OK
      if (p%frozen) then
         err = CAPNP_ERR_ARG
         return
      end if
      d = 0_int32
      if (present(default)) d = default
      if (p%kind /= CAPNP_PK_STRUCT .or. .not. associated(p%msg)) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (p%live_gen /= p%msg%live_gen) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (off < 0_int64) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (p%dbits >= 0_int64) then
         if (p%dbits < 2_int64*8_int64 .or. &
             off > (p%dbits - 2_int64*8_int64)/8_int64) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         nb = (p%dbits + 7_int64)/8_int64
      else
         if (int(p%dwords, int64)*64_int64 < 2_int64*8_int64 .or. &
             off > (int(p%dwords, int64)*64_int64 - 2_int64*8_int64)/8_int64) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         nb = int(p%dwords + p%pwords, int64)*8_int64
      end if
      x = iand(ieor(v, d), 65535_int32)
      u = int(x, int64)
      if (u > 32767_int64) u = u - 65536_int64
      w = int(u, int16)
      if (p%msg%table_slot == 3 .and. p%seg >= 1) then
         if (p%seg <= p%msg%nsegs .and. p%seg <= size(p%msg%fix_a)) then
            if (p%off >= 0_int64 .and. p%off <= huge(1_int64) - off) then
               at = p%off + off
               if (p%seg > 1) then
                  if (p%msg%fix_a(p%seg)%pool_at < 0_int64) then
                     if (allocated(p%msg%fix_a(p%seg)%loose)) then
                        nlen = p%msg%fix_a(p%seg)%len
                        if (p%off <= nlen) then
                           if (nb <= nlen - p%off) then
                              if (nlen >= int(2, int64)) then
                                 if (at <= nlen - int(2, int64)) then
                                    if (iand(at, int(2 - 1, int64)) == 0_int64) then
                                       call c_f_pointer(c_loc(p%msg%fix_a(p%seg)%loose(at)), wv)
                                       wv = w
                                       return
                                    end if
                                 end if
                              end if
                           end if
                        end if
                     end if
                  end if
               else if (p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 8_int64) then
                  if (p%msg%bump_len >= 0_int64 .and. p%msg%bump_len <= p%msg%bump_cap) then
                     if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
                        if (p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
                           nlen = p%msg%bump_len
                           if (p%off <= nlen) then
                              if (nb <= nlen - p%off) then
                                 if (nlen >= int(2, int64)) then
                                    if (at <= nlen - int(2, int64)) then
                                       if (iand(at, int(2 - 1, int64)) == 0_int64) then
                                          call c_f_pointer(c_loc(p%msg%arena_a(at)), wv)
                                          wv = w
                                          return
                                       end if
                                    end if
                                 end if
                              end if
                           end if
                        end if
                     end if
                  end if
               end if
            end if
         end if
      end if
      call capnp_set_u16_slow(p, off, v, err, default)
   end subroutine capnp_set_u16

   recursive subroutine capnp_set_u16_slow (p, off, v, err, default)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_segment_t), pointer :: capnp__sg
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: off
      integer(int32), intent(in) :: v
      integer, intent(out) :: err
      integer(int32), intent(in), optional :: default
      integer(int32) :: d, x
      integer(int16) :: capnp__w
      integer(int64) :: u
      integer(int8), pointer :: capnp__raw(:)
      integer(int64) :: capnp__base, capnp__at, capnp__nb
      logical :: capnp__hit
      integer(int16), pointer :: capnp__wv
      if (p%esize == unread_esize) then
         if (stale_handle(p)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         call capnp_set_u16_slow(opened(p), off, v, err, default)
         return
      end if
      err = CAPNP_OK
      if (p%frozen) then
         err = CAPNP_ERR_ARG
         return
      end if
      d = 0_int32
      if (present(default)) d = default
      if (p%kind /= CAPNP_PK_STRUCT .or. .not. associated(p%msg)) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (p%live_gen /= p%msg%live_gen) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (off < 0_int64) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (p%dbits >= 0_int64) then
         if (p%dbits < 2_int64*8_int64 .or. &
             off > (p%dbits - 2_int64*8_int64)/8_int64) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
      else if (int(p%dwords, int64)*64_int64 < 2_int64*8_int64 .or. &
               off > (int(p%dwords, int64)*64_int64 - 2_int64*8_int64)/8_int64) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      x = iand(ieor(v, d), 65535_int32)
      u = int(x, int64)
      if (u > 32767_int64) u = u - 65536_int64
      capnp__w = int(u, int16)
      if (cp_host_le .and. .not. stale_handle(p) .and. .not. p%frozen) then
         if (p%dbits >= 0_int64) then
            capnp__nb = (p%dbits + 7_int64) / 8_int64
         else
            capnp__nb = int(p%dwords + p%pwords, int64) * 8_int64
         end if
               capnp__hit = .false.
      capnp__raw => null()
      capnp__base = 0_int64
      if (p%msg%table_slot == 3 .and. p%seg >= 1) then
         if (p%seg <= p%msg%nsegs .and. p%seg <= size(p%msg%fix_a)) then
            if (p%off >= 0_int64 .and. capnp__nb >= 0_int64) then
               if (p%seg > 1) then
                  if (p%msg%fix_a(p%seg)%pool_at < 0_int64) then
                     if (allocated(p%msg%fix_a(p%seg)%loose)) then
                        if (p%off <= p%msg%fix_a(p%seg)%len) then
                           if (capnp__nb <= p%msg%fix_a(p%seg)%len - p%off) then
                              capnp__raw => p%msg%fix_a(p%seg)%loose
                              capnp__base = p%off
                              capnp__hit = .true.
                           end if
                        end if
                     end if
                  end if
               else if (p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 8_int64) then
                  if (p%msg%bump_len >= 0_int64 .and. p%msg%bump_len <= p%msg%bump_cap) then
                     if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
                        if (p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
                           if (p%off <= p%msg%bump_len) then
                              if (capnp__nb <= p%msg%bump_len - p%off) then
                                 capnp__raw => p%msg%arena_a
                                 capnp__base = p%off
                                 capnp__hit = .true.
                              end if
                           end if
                        end if
                     end if
                  end if
               end if
            end if
         end if
      end if
      if (.not. capnp__hit) call capnp_word_cold(p%msg, p%seg, p%off, capnp__nb, &
                                               capnp__raw, capnp__base, capnp__hit)
         if (capnp__hit) then
            capnp__at = capnp__base + off
            if (capnp__at >= 0_int64) then
               if (capnp__at <= size(capnp__raw, kind=int64)) then
                  if (iand(capnp__at, int(2 - 1, int64)) == 0_int64) then
                     if (int(2, int64) <= size(capnp__raw, kind=int64) - capnp__at) then
                        call c_f_pointer(c_loc(capnp__raw(capnp__at)), capnp__wv)
                        capnp__wv = capnp__w
                        return
                     end if
                  end if
               end if
            end if
         end if
      end if
      call store_live(p, err)
      if (err /= CAPNP_OK) return
            if (p%seg == 1 .and. p%msg%table_slot == 3 .and. &
          p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 0_int64 .and. &
          p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
         call cp_put_i16 (p%msg%arena_a, p%off + off, capnp__w)
      else
         call wire_store_i16 (p%msg, p%seg, p%off + off, capnp__w, err)
      end if
   end subroutine capnp_set_u16_slow

   function capnp_get_u32 (p, off, default) result(v)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: off
      integer(int64), intent(in), optional :: default
      integer(int64) :: v, d
      integer(int32) :: w
      integer(int64) :: nb, nlen, at
      integer(int32), pointer :: wv
      d = 0_int64
      if (present(default)) d = default
      v = d
      if (p%esize == unread_esize .or. .not. cp_host_le) then
         v = capnp_get_u32_slow(p, off, default)
         return
      end if
      if (p%kind /= CAPNP_PK_STRUCT .or. .not. associated(p%msg)) return
      if (off < 0_int64) return
      if (p%live_gen /= p%msg%live_gen .or. p%frozen) then
         v = capnp_get_u32_slow(p, off, default)
         return
      end if
      if (p%dbits >= 0_int64) then
         if (p%dbits < 4_int64*8_int64 .or. &
             off > (p%dbits - 4_int64*8_int64)/8_int64) return
         nb = (p%dbits + 7_int64)/8_int64
      else
         if (int(p%dwords, int64)*64_int64 < 4_int64*8_int64 .or. &
             off > (int(p%dwords, int64)*64_int64 - 4_int64*8_int64)/8_int64) &
            return
         nb = int(p%dwords + p%pwords, int64)*8_int64
      end if
      if (p%msg%table_slot == 3 .and. p%seg >= 1) then
         if (p%seg <= p%msg%nsegs .and. p%seg <= size(p%msg%fix_a)) then
            if (p%off >= 0_int64 .and. p%off <= huge(1_int64) - off) then
               at = p%off + off
               if (p%seg > 1) then
                  if (p%msg%fix_a(p%seg)%pool_at < 0_int64) then
                     if (allocated(p%msg%fix_a(p%seg)%loose)) then
                        nlen = p%msg%fix_a(p%seg)%len
                        if (p%off <= nlen) then
                           if (nb <= nlen - p%off) then
                              if (nlen >= int(4, int64)) then
                                 if (at <= nlen - int(4, int64)) then
                                    if (iand(at, int(4 - 1, int64)) == 0_int64) then
                                       call c_f_pointer(c_loc(p%msg%fix_a(p%seg)%loose(at)), wv)
                                       w = wv
                                       v = ieor(iand(int(w, int64), 4294967295_int64), d)
                                       return
                                    end if
                                 end if
                              end if
                           end if
                        end if
                     end if
                  end if
               else if (p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 8_int64) then
                  if (p%msg%bump_len >= 0_int64 .and. p%msg%bump_len <= p%msg%bump_cap) then
                     if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
                        if (p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
                           nlen = p%msg%bump_len
                           if (p%off <= nlen) then
                              if (nb <= nlen - p%off) then
                                 if (nlen >= int(4, int64)) then
                                    if (at <= nlen - int(4, int64)) then
                                       if (iand(at, int(4 - 1, int64)) == 0_int64) then
                                          call c_f_pointer(c_loc(p%msg%arena_a(at)), wv)
                                          w = wv
                                          v = ieor(iand(int(w, int64), 4294967295_int64), d)
                                          return
                                       end if
                                    end if
                                 end if
                              end if
                           end if
                        end if
                     end if
                  end if
               end if
            end if
         end if
      end if
            if (p%seg == 1 .and. p%msg%table_slot == 3 .and. &
          p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 0_int64 .and. &
          p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
         if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen .and. &
             p%off + off >= 0_int64 .and. &
             p%off + off <= size(p%msg%arena_a, kind=int64) - 4_int64) then
            w = cp_get_i32 (p%msg%arena_a, p%off + off)
         else
            call wire_load_i32 (p%msg, p%seg, p%off + off, w)
         end if
      else
         call wire_load_i32 (p%msg, p%seg, p%off + off, w)
      end if
      v = ieor(iand(int(w, int64), 4294967295_int64), d)
   end function capnp_get_u32

   recursive function capnp_get_u32_slow (p, off, default) result(v)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_segment_t), pointer :: capnp__sg
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: off
      integer(int64), intent(in), optional :: default
      integer(int64) :: v, d
      integer(int32) :: capnp__w
      integer(int8), pointer :: capnp__raw(:)
      integer(int64) :: capnp__base, capnp__at, capnp__nb
      logical :: capnp__hit
      integer(int32), pointer :: capnp__wv
      if (p%esize == unread_esize) then
         v = capnp_get_u32_slow(opened(p), off, default)
         return
      end if
      d = 0_int64
      if (present(default)) d = default
      v = d
      if (p%kind /= CAPNP_PK_STRUCT .or. .not. associated(p%msg)) return
      if (off < 0_int64) return
      if (p%dbits >= 0_int64) then
         if (p%dbits < 4_int64*8_int64 .or. off > (p%dbits - 4_int64*8_int64)/8_int64) return
      else
         if (int(p%dwords, int64)*64_int64 < 4_int64*8_int64 .or. &
             off > (int(p%dwords, int64)*64_int64 - 4_int64*8_int64)/8_int64) return
      end if
      if (cp_host_le .and. .not. stale_handle(p) .and. .not. p%frozen) then
         if (p%dbits >= 0_int64) then
            capnp__nb = (p%dbits + 7_int64) / 8_int64
         else
            capnp__nb = int(p%dwords + p%pwords, int64) * 8_int64
         end if
               capnp__hit = .false.
      capnp__raw => null()
      capnp__base = 0_int64
      if (p%msg%table_slot == 3 .and. p%seg >= 1) then
         if (p%seg <= p%msg%nsegs .and. p%seg <= size(p%msg%fix_a)) then
            if (p%off >= 0_int64 .and. capnp__nb >= 0_int64) then
               if (p%seg > 1) then
                  if (p%msg%fix_a(p%seg)%pool_at < 0_int64) then
                     if (allocated(p%msg%fix_a(p%seg)%loose)) then
                        if (p%off <= p%msg%fix_a(p%seg)%len) then
                           if (capnp__nb <= p%msg%fix_a(p%seg)%len - p%off) then
                              capnp__raw => p%msg%fix_a(p%seg)%loose
                              capnp__base = p%off
                              capnp__hit = .true.
                           end if
                        end if
                     end if
                  end if
               else if (p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 8_int64) then
                  if (p%msg%bump_len >= 0_int64 .and. p%msg%bump_len <= p%msg%bump_cap) then
                     if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
                        if (p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
                           if (p%off <= p%msg%bump_len) then
                              if (capnp__nb <= p%msg%bump_len - p%off) then
                                 capnp__raw => p%msg%arena_a
                                 capnp__base = p%off
                                 capnp__hit = .true.
                              end if
                           end if
                        end if
                     end if
                  end if
               end if
            end if
         end if
      end if
      if (.not. capnp__hit) call capnp_word_cold(p%msg, p%seg, p%off, capnp__nb, &
                                               capnp__raw, capnp__base, capnp__hit)
         if (capnp__hit) then
            capnp__at = capnp__base + off
            if (capnp__at >= 0_int64) then
               if (capnp__at <= size(capnp__raw, kind=int64)) then
                  if (iand(capnp__at, int(4 - 1, int64)) == 0_int64) then
                     if (int(4, int64) <= size(capnp__raw, kind=int64) - capnp__at) then
                        call c_f_pointer(c_loc(capnp__raw(capnp__at)), capnp__wv)
                        capnp__w = capnp__wv
                        v = ieor(iand(int(capnp__w, int64), 4294967295_int64), d)
                        return
                     end if
                  end if
               end if
            end if
         end if
      end if
            if (p%seg == 1 .and. p%msg%table_slot == 3 .and. &
          p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 0_int64 .and. &
          p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
         if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen .and. &
             p%off + off >= 0_int64 .and. &
             p%off + off <= size(p%msg%arena_a, kind=int64) - 4_int64) then
            capnp__w = cp_get_i32 (p%msg%arena_a, p%off + off)
         else
            call wire_load_i32 (p%msg, p%seg, p%off + off, capnp__w)
         end if
      else
         call wire_load_i32 (p%msg, p%seg, p%off + off, capnp__w)
      end if
      v = ieor(iand(int(capnp__w, int64), 4294967295_int64), d)
   end function capnp_get_u32_slow

   subroutine capnp_set_u32 (p, off, v, err, default)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: off
      integer(int64), intent(in) :: v
      integer, intent(out) :: err
      integer(int64), intent(in), optional :: default
      integer(int64) :: d, x
      integer(int32) :: w
      integer(int64) :: u
      integer(int64) :: nb, nlen, at
      integer(int32), pointer :: wv
      if (p%esize == unread_esize .or. .not. cp_host_le) then
         call capnp_set_u32_slow(p, off, v, err, default)
         return
      end if
      err = CAPNP_OK
      if (p%frozen) then
         err = CAPNP_ERR_ARG
         return
      end if
      d = 0_int64
      if (present(default)) d = default
      if (p%kind /= CAPNP_PK_STRUCT .or. .not. associated(p%msg)) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (p%live_gen /= p%msg%live_gen) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (off < 0_int64) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (p%dbits >= 0_int64) then
         if (p%dbits < 4_int64*8_int64 .or. &
             off > (p%dbits - 4_int64*8_int64)/8_int64) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         nb = (p%dbits + 7_int64)/8_int64
      else
         if (int(p%dwords, int64)*64_int64 < 4_int64*8_int64 .or. &
             off > (int(p%dwords, int64)*64_int64 - 4_int64*8_int64)/8_int64) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         nb = int(p%dwords + p%pwords, int64)*8_int64
      end if
      x = iand(ieor(v, d), 4294967295_int64)
      u = int(x, int64)
      if (u > 2147483647_int64) u = u - 4294967296_int64
      w = int(u, int32)
      if (p%msg%table_slot == 3 .and. p%seg >= 1) then
         if (p%seg <= p%msg%nsegs .and. p%seg <= size(p%msg%fix_a)) then
            if (p%off >= 0_int64 .and. p%off <= huge(1_int64) - off) then
               at = p%off + off
               if (p%seg > 1) then
                  if (p%msg%fix_a(p%seg)%pool_at < 0_int64) then
                     if (allocated(p%msg%fix_a(p%seg)%loose)) then
                        nlen = p%msg%fix_a(p%seg)%len
                        if (p%off <= nlen) then
                           if (nb <= nlen - p%off) then
                              if (nlen >= int(4, int64)) then
                                 if (at <= nlen - int(4, int64)) then
                                    if (iand(at, int(4 - 1, int64)) == 0_int64) then
                                       call c_f_pointer(c_loc(p%msg%fix_a(p%seg)%loose(at)), wv)
                                       wv = w
                                       return
                                    end if
                                 end if
                              end if
                           end if
                        end if
                     end if
                  end if
               else if (p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 8_int64) then
                  if (p%msg%bump_len >= 0_int64 .and. p%msg%bump_len <= p%msg%bump_cap) then
                     if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
                        if (p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
                           nlen = p%msg%bump_len
                           if (p%off <= nlen) then
                              if (nb <= nlen - p%off) then
                                 if (nlen >= int(4, int64)) then
                                    if (at <= nlen - int(4, int64)) then
                                       if (iand(at, int(4 - 1, int64)) == 0_int64) then
                                          call c_f_pointer(c_loc(p%msg%arena_a(at)), wv)
                                          wv = w
                                          return
                                       end if
                                    end if
                                 end if
                              end if
                           end if
                        end if
                     end if
                  end if
               end if
            end if
         end if
      end if
      call capnp_set_u32_slow(p, off, v, err, default)
   end subroutine capnp_set_u32

   recursive subroutine capnp_set_u32_slow (p, off, v, err, default)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_segment_t), pointer :: capnp__sg
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: off
      integer(int64), intent(in) :: v
      integer, intent(out) :: err
      integer(int64), intent(in), optional :: default
      integer(int64) :: d, x
      integer(int32) :: capnp__w
      integer(int64) :: u
      integer(int8), pointer :: capnp__raw(:)
      integer(int64) :: capnp__base, capnp__at, capnp__nb
      logical :: capnp__hit
      integer(int32), pointer :: capnp__wv
      if (p%esize == unread_esize) then
         if (stale_handle(p)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         call capnp_set_u32_slow(opened(p), off, v, err, default)
         return
      end if
      err = CAPNP_OK
      if (p%frozen) then
         err = CAPNP_ERR_ARG
         return
      end if
      d = 0_int64
      if (present(default)) d = default
      if (p%kind /= CAPNP_PK_STRUCT .or. .not. associated(p%msg)) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (p%live_gen /= p%msg%live_gen) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (off < 0_int64) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (p%dbits >= 0_int64) then
         if (p%dbits < 4_int64*8_int64 .or. &
             off > (p%dbits - 4_int64*8_int64)/8_int64) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
      else if (int(p%dwords, int64)*64_int64 < 4_int64*8_int64 .or. &
               off > (int(p%dwords, int64)*64_int64 - 4_int64*8_int64)/8_int64) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      x = iand(ieor(v, d), 4294967295_int64)
      u = int(x, int64)
      if (u > 2147483647_int64) u = u - 4294967296_int64
      capnp__w = int(u, int32)
      if (cp_host_le .and. .not. stale_handle(p) .and. .not. p%frozen) then
         if (p%dbits >= 0_int64) then
            capnp__nb = (p%dbits + 7_int64) / 8_int64
         else
            capnp__nb = int(p%dwords + p%pwords, int64) * 8_int64
         end if
               capnp__hit = .false.
      capnp__raw => null()
      capnp__base = 0_int64
      if (p%msg%table_slot == 3 .and. p%seg >= 1) then
         if (p%seg <= p%msg%nsegs .and. p%seg <= size(p%msg%fix_a)) then
            if (p%off >= 0_int64 .and. capnp__nb >= 0_int64) then
               if (p%seg > 1) then
                  if (p%msg%fix_a(p%seg)%pool_at < 0_int64) then
                     if (allocated(p%msg%fix_a(p%seg)%loose)) then
                        if (p%off <= p%msg%fix_a(p%seg)%len) then
                           if (capnp__nb <= p%msg%fix_a(p%seg)%len - p%off) then
                              capnp__raw => p%msg%fix_a(p%seg)%loose
                              capnp__base = p%off
                              capnp__hit = .true.
                           end if
                        end if
                     end if
                  end if
               else if (p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 8_int64) then
                  if (p%msg%bump_len >= 0_int64 .and. p%msg%bump_len <= p%msg%bump_cap) then
                     if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
                        if (p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
                           if (p%off <= p%msg%bump_len) then
                              if (capnp__nb <= p%msg%bump_len - p%off) then
                                 capnp__raw => p%msg%arena_a
                                 capnp__base = p%off
                                 capnp__hit = .true.
                              end if
                           end if
                        end if
                     end if
                  end if
               end if
            end if
         end if
      end if
      if (.not. capnp__hit) call capnp_word_cold(p%msg, p%seg, p%off, capnp__nb, &
                                               capnp__raw, capnp__base, capnp__hit)
         if (capnp__hit) then
            capnp__at = capnp__base + off
            if (capnp__at >= 0_int64) then
               if (capnp__at <= size(capnp__raw, kind=int64)) then
                  if (iand(capnp__at, int(4 - 1, int64)) == 0_int64) then
                     if (int(4, int64) <= size(capnp__raw, kind=int64) - capnp__at) then
                        call c_f_pointer(c_loc(capnp__raw(capnp__at)), capnp__wv)
                        capnp__wv = capnp__w
                        return
                     end if
                  end if
               end if
            end if
         end if
      end if
      call store_live(p, err)
      if (err /= CAPNP_OK) return
            if (p%seg == 1 .and. p%msg%table_slot == 3 .and. &
          p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 0_int64 .and. &
          p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
         call cp_put_i32 (p%msg%arena_a, p%off + off, capnp__w)
      else
         call wire_store_i32 (p%msg, p%seg, p%off + off, capnp__w, err)
      end if
   end subroutine capnp_set_u32_slow

   ! Floats: default XOR applies to the IEEE bit pattern.
   recursive function capnp_get_f32 (p, off, default) result(x)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_segment_t), pointer :: capnp__sg
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: off
      real(real32), intent(in), optional :: default
      real(real32) :: x
      integer(int32) :: d, capnp__w
      if (p%esize == unread_esize) then
         x = capnp_get_f32 (opened(p), off, default)
         return
      end if
      d = 0_int32
      if (present(default)) d = cp_f32_bits(default)
      x = cp_bits_f32 (d)
      if (p%kind /= CAPNP_PK_STRUCT .or. .not. associated(p%msg)) return
      if (off < 0_int64) return
      if (p%dbits >= 0_int64) then
         if (p%dbits < 4_int64*8_int64 .or. off > (p%dbits - 4_int64*8_int64)/8_int64) return
      else
         if (int(p%dwords, int64)*64_int64 < 4_int64*8_int64 .or. &
             off > (int(p%dwords, int64)*64_int64 - 4_int64*8_int64)/8_int64) return
      end if
            if (p%seg == 1 .and. p%msg%table_slot == 3 .and. &
          p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 0_int64 .and. &
          p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
         if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen .and. &
             p%off + off >= 0_int64 .and. &
             p%off + off <= size(p%msg%arena_a, kind=int64) - 4_int64) then
            capnp__w = cp_get_i32 (p%msg%arena_a, p%off + off)
         else
            call wire_load_i32 (p%msg, p%seg, p%off + off, capnp__w)
         end if
      else
         call wire_load_i32 (p%msg, p%seg, p%off + off, capnp__w)
      end if
      x = cp_bits_f32 (ieor(capnp__w, d))
   end function capnp_get_f32

   recursive subroutine capnp_set_f32 (p, off, x, err, default)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_segment_t), pointer :: capnp__sg
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: off
      real(real32), intent(in) :: x
      integer, intent(out) :: err
      real(real32), intent(in), optional :: default
      integer(int32) :: d, capnp__w
      integer(int8), pointer :: capnp__raw(:)
      integer(int32), pointer :: capnp__wv
      integer(int64) :: capnp__base, capnp__at, capnp__nb
      logical :: capnp__hit
      if (p%esize == unread_esize) then
         if (stale_handle(p)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         call capnp_set_f32 (opened(p), off, x, err, default)
         return
      end if
      err = CAPNP_OK
      if (p%frozen) then
         err = CAPNP_ERR_ARG
         return
      end if
      d = 0_int32
      if (present(default)) d = cp_f32_bits(default)
      if (p%kind /= CAPNP_PK_STRUCT .or. .not. associated(p%msg)) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (p%live_gen /= p%msg%live_gen) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (off < 0_int64) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (p%dbits >= 0_int64) then
         if (p%dbits < 4_int64*8_int64 .or. &
             off > (p%dbits - 4_int64*8_int64)/8_int64) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
      else if (int(p%dwords, int64)*64_int64 < 4_int64*8_int64 .or. &
               off > (int(p%dwords, int64)*64_int64 - 4_int64*8_int64)/8_int64) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      capnp__w = ieor(cp_f32_bits(x), d)
      if (cp_host_le .and. .not. stale_handle(p) .and. .not. p%frozen) then
         if (p%dbits >= 0_int64) then
            capnp__nb = (p%dbits + 7_int64) / 8_int64
         else
            capnp__nb = int(p%dwords + p%pwords, int64) * 8_int64
         end if
               capnp__hit = .false.
      capnp__raw => null()
      capnp__base = 0_int64
      if (p%msg%table_slot == 3 .and. p%seg >= 1) then
         if (p%seg <= p%msg%nsegs .and. p%seg <= size(p%msg%fix_a)) then
            if (p%off >= 0_int64 .and. capnp__nb >= 0_int64) then
               if (p%seg > 1) then
                  if (p%msg%fix_a(p%seg)%pool_at < 0_int64) then
                     if (allocated(p%msg%fix_a(p%seg)%loose)) then
                        if (p%off <= p%msg%fix_a(p%seg)%len) then
                           if (capnp__nb <= p%msg%fix_a(p%seg)%len - p%off) then
                              capnp__raw => p%msg%fix_a(p%seg)%loose
                              capnp__base = p%off
                              capnp__hit = .true.
                           end if
                        end if
                     end if
                  end if
               else if (p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 8_int64) then
                  if (p%msg%bump_len >= 0_int64 .and. p%msg%bump_len <= p%msg%bump_cap) then
                     if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
                        if (p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
                           if (p%off <= p%msg%bump_len) then
                              if (capnp__nb <= p%msg%bump_len - p%off) then
                                 capnp__raw => p%msg%arena_a
                                 capnp__base = p%off
                                 capnp__hit = .true.
                              end if
                           end if
                        end if
                     end if
                  end if
               end if
            end if
         end if
      end if
      if (.not. capnp__hit) call capnp_word_cold(p%msg, p%seg, p%off, capnp__nb, &
                                               capnp__raw, capnp__base, capnp__hit)
         if (capnp__hit) then
            capnp__at = capnp__base + off
            if (capnp__at >= 0_int64) then
               if (capnp__at <= size(capnp__raw, kind=int64)) then
                  if (iand(capnp__at, int(4 - 1, int64)) == 0_int64) then
                     if (int(4, int64) <= size(capnp__raw, kind=int64) - capnp__at) then
                        call c_f_pointer(c_loc(capnp__raw(capnp__at)), capnp__wv)
                        capnp__wv = capnp__w
                        return
                     end if
                  end if
               end if
            end if
         end if
      end if
      call store_live(p, err)
      if (err /= CAPNP_OK) return
            if (p%seg == 1 .and. p%msg%table_slot == 3 .and. &
          p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 0_int64 .and. &
          p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
         call cp_put_i32 (p%msg%arena_a, p%off + off, capnp__w)
      else
         call wire_store_i32 (p%msg, p%seg, p%off + off, capnp__w, err)
      end if
   end subroutine capnp_set_f32

   function capnp_list_get_f32 (p, i, err) result(x)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: i
      integer, intent(out) :: err
      real(real32) :: x
      x = cp_bits_f32 (capnp_list_get_i32 (p, i, err))
   end function capnp_list_get_f32

   subroutine capnp_list_set_f32 (p, i, x, err)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: i
      real(real32), intent(in) :: x
      integer, intent(out) :: err
      call capnp_list_set_i32 (p, i, cp_f32_bits(x), err)
   end subroutine capnp_list_set_f32


   recursive function capnp_get_f64 (p, off, default) result(x)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_segment_t), pointer :: capnp__sg
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: off
      real(real64), intent(in), optional :: default
      real(real64) :: x
      integer(int64) :: d, capnp__w
      if (p%esize == unread_esize) then
         x = capnp_get_f64 (opened(p), off, default)
         return
      end if
      d = 0_int64
      if (present(default)) d = cp_f64_bits(default)
      x = cp_bits_f64 (d)
      if (p%kind /= CAPNP_PK_STRUCT .or. .not. associated(p%msg)) return
      if (off < 0_int64) return
      if (p%dbits >= 0_int64) then
         if (p%dbits < 8_int64*8_int64 .or. off > (p%dbits - 8_int64*8_int64)/8_int64) return
      else
         if (int(p%dwords, int64)*64_int64 < 8_int64*8_int64 .or. &
             off > (int(p%dwords, int64)*64_int64 - 8_int64*8_int64)/8_int64) return
      end if
            if (p%seg == 1 .and. p%msg%table_slot == 3 .and. &
          p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 0_int64 .and. &
          p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
         if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen .and. &
             p%off + off >= 0_int64 .and. &
             p%off + off <= size(p%msg%arena_a, kind=int64) - 8_int64) then
            capnp__w = cp_get_i64 (p%msg%arena_a, p%off + off)
         else
            call wire_load_i64 (p%msg, p%seg, p%off + off, capnp__w)
         end if
      else
         call wire_load_i64 (p%msg, p%seg, p%off + off, capnp__w)
      end if
      x = cp_bits_f64 (ieor(capnp__w, d))
   end function capnp_get_f64

   recursive subroutine capnp_set_f64 (p, off, x, err, default)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_segment_t), pointer :: capnp__sg
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: off
      real(real64), intent(in) :: x
      integer, intent(out) :: err
      real(real64), intent(in), optional :: default
      integer(int64) :: d, capnp__w
      integer(int8), pointer :: capnp__raw(:)
      integer(int64), pointer :: capnp__wv
      integer(int64) :: capnp__base, capnp__at, capnp__nb
      logical :: capnp__hit
      if (p%esize == unread_esize) then
         if (stale_handle(p)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         call capnp_set_f64 (opened(p), off, x, err, default)
         return
      end if
      err = CAPNP_OK
      if (p%frozen) then
         err = CAPNP_ERR_ARG
         return
      end if
      d = 0_int64
      if (present(default)) d = cp_f64_bits(default)
      if (p%kind /= CAPNP_PK_STRUCT .or. .not. associated(p%msg)) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (p%live_gen /= p%msg%live_gen) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (off < 0_int64) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (p%dbits >= 0_int64) then
         if (p%dbits < 8_int64*8_int64 .or. &
             off > (p%dbits - 8_int64*8_int64)/8_int64) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
      else if (int(p%dwords, int64)*64_int64 < 8_int64*8_int64 .or. &
               off > (int(p%dwords, int64)*64_int64 - 8_int64*8_int64)/8_int64) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      capnp__w = ieor(cp_f64_bits(x), d)
      if (cp_host_le .and. .not. stale_handle(p) .and. .not. p%frozen) then
         if (p%dbits >= 0_int64) then
            capnp__nb = (p%dbits + 7_int64) / 8_int64
         else
            capnp__nb = int(p%dwords + p%pwords, int64) * 8_int64
         end if
               capnp__hit = .false.
      capnp__raw => null()
      capnp__base = 0_int64
      if (p%msg%table_slot == 3 .and. p%seg >= 1) then
         if (p%seg <= p%msg%nsegs .and. p%seg <= size(p%msg%fix_a)) then
            if (p%off >= 0_int64 .and. capnp__nb >= 0_int64) then
               if (p%seg > 1) then
                  if (p%msg%fix_a(p%seg)%pool_at < 0_int64) then
                     if (allocated(p%msg%fix_a(p%seg)%loose)) then
                        if (p%off <= p%msg%fix_a(p%seg)%len) then
                           if (capnp__nb <= p%msg%fix_a(p%seg)%len - p%off) then
                              capnp__raw => p%msg%fix_a(p%seg)%loose
                              capnp__base = p%off
                              capnp__hit = .true.
                           end if
                        end if
                     end if
                  end if
               else if (p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 8_int64) then
                  if (p%msg%bump_len >= 0_int64 .and. p%msg%bump_len <= p%msg%bump_cap) then
                     if (p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
                        if (p%msg%arena_slot == 1 .and. allocated(p%msg%arena_a)) then
                           if (p%off <= p%msg%bump_len) then
                              if (capnp__nb <= p%msg%bump_len - p%off) then
                                 capnp__raw => p%msg%arena_a
                                 capnp__base = p%off
                                 capnp__hit = .true.
                              end if
                           end if
                        end if
                     end if
                  end if
               end if
            end if
         end if
      end if
      if (.not. capnp__hit) call capnp_word_cold(p%msg, p%seg, p%off, capnp__nb, &
                                               capnp__raw, capnp__base, capnp__hit)
         if (capnp__hit) then
            capnp__at = capnp__base + off
            if (capnp__at >= 0_int64) then
               if (capnp__at <= size(capnp__raw, kind=int64)) then
                  if (iand(capnp__at, int(8 - 1, int64)) == 0_int64) then
                     if (int(8, int64) <= size(capnp__raw, kind=int64) - capnp__at) then
                        call c_f_pointer(c_loc(capnp__raw(capnp__at)), capnp__wv)
                        capnp__wv = capnp__w
                        return
                     end if
                  end if
               end if
            end if
         end if
      end if
      call store_live(p, err)
      if (err /= CAPNP_OK) return
            if (p%seg == 1 .and. p%msg%table_slot == 3 .and. &
          p%msg%bump_gen /= 0_int64 .and. p%msg%bump_cap >= 0_int64 .and. &
          p%msg%fix_a(1)%bump_at == p%msg%bump_gen) then
         call cp_put_i64 (p%msg%arena_a, p%off + off, capnp__w)
      else
         call wire_store_i64 (p%msg, p%seg, p%off + off, capnp__w, err)
      end if
   end subroutine capnp_set_f64

   function capnp_list_get_f64 (p, i, err) result(x)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: i
      integer, intent(out) :: err
      real(real64) :: x
      x = cp_bits_f64 (capnp_list_get_i64 (p, i, err))
   end function capnp_list_get_f64

   subroutine capnp_list_set_f64 (p, i, x, err)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: i
      real(real64), intent(in) :: x
      integer, intent(out) :: err
      call capnp_list_set_i64 (p, i, cp_f64_bits(x), err)
   end subroutine capnp_list_set_f64


   ! ------------------------------------------------------------------
   ! List views: a primitive list checked once, then indexed.
   ! ------------------------------------------------------------------




   !> Open the primitive list p for repeated element access.
   !> err is CAPNP_ERR_KIND when p has no message or is not a list,
   !> CAPNP_ERR_ARG when p is a pointer that has not been read yet, and
   !> CAPNP_ERR_BOUNDS when the message was freed or reinitialised after p
   !> was made. A failed open leaves v unopened, and every call on an
   !> unopened view returns CAPNP_ERR_KIND.
   subroutine capnp_list_view(p, v, err)
      type(capnp_ptr_t), intent(in) :: p
      type(capnp_list_view_t), intent(out) :: v
      integer, intent(out) :: err
      type(capnp_segment_t), pointer :: sg
      integer(int64) :: nb
      err = CAPNP_OK
      if (.not. associated(p%msg)) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (p%esize == unread_esize) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (p%live_gen /= p%msg%live_gen) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (p%kind /= CAPNP_PK_LIST) then
         err = CAPNP_ERR_KIND
         return
      end if
      v%h = p
      v%open = .true.
      v%n = p%nelem
      select case (p%esize)
      case (CAPNP_SZ_BYTE)
         nb = 1_int64
      case (CAPNP_SZ_TWO)
         nb = 2_int64
      case (CAPNP_SZ_FOUR)
         nb = 4_int64
      case (CAPNP_SZ_EIGHT)
         nb = 8_int64
      case default
         return
      end select
      if (p%frozen .or. .not. cp_host_le) return
      if (p%nelem < 1_int64 .or. p%off < 0_int64) return
      if (iand(p%off, nb - 1_int64) /= 0_int64) return
      if (p%nelem > (huge(1_int64) - 7_int64 - p%off)/nb) return
      v%lim = p%off + ((p%nelem*nb + 7_int64)/8_int64)*8_int64
            sg => null()
      if (p%msg%table_slot == 3) then
         if (p%seg >= 1 .and. p%seg <= p%msg%nsegs .and. p%seg <= size(p%msg%fix_a)) &
            sg => p%msg%fix_a(p%seg)
      else if (p%msg%table_slot == 1 .and. allocated(p%msg%slot_a)) then
         if (p%seg >= 1 .and. p%seg <= p%msg%nsegs .and. p%seg <= size(p%msg%slot_a)) &
            sg => p%msg%slot_a(p%seg)
      else if (p%msg%table_slot == 2 .and. allocated(p%msg%slot_b)) then
         if (p%seg >= 1 .and. p%seg <= p%msg%nsegs .and. p%seg <= size(p%msg%slot_b)) &
            sg => p%msg%slot_b(p%seg)
      end if
      if (.not. associated(sg)) return
      if (p%msg%table_slot == 3 .and. p%seg == 1 .and. p%msg%bump_gen /= 0_int64) then
         v%arm = view_bump
      else if (p%msg%table_slot == 3 .and. p%seg == 2 .and. sg%pool_at < 0_int64) then
         v%arm = view_loose
      else if (.not. sg%owned .and. sg%pool_at < 0_int64 .and. .not. allocated(sg%loose)) then
         call capnp_seg_view(sg, v%bytes, p%msg)
         if (.not. associated(v%bytes)) return
         if (size(v%bytes, kind=int64) < v%lim) then
            v%bytes => null()
            return
         end if
         v%raw = sg%raw
         v%arm = view_raw
      else if (sg%owned .and. sg%pool_chunk == 0 .and. sg%pool_at >= 0_int64) then
         if (p%seg == 1 .and. sg%pool_at /= 0_int64) return
         v%arm = view_pool
      else
         return
      end if
      v%esz = p%esize
   end subroutine capnp_list_view

   !> Element count of an opened view, -1 for an unopened view.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function capnp_view_len(v) result(n)
      type(capnp_list_view_t), intent(in) :: v
      integer(int64) :: n
      n = -1_int64
      if (v%open) n = v%n
   end function capnp_view_len

   !> Element i of an opened view. Value and err equal capnp_list_get_i8
   !> on the handle the view was opened from.
   function capnp_view_get_i8 (v, i, err) result(x)
      type(capnp_list_view_t), intent(in) :: v
      integer(int64), intent(in) :: i
      integer, intent(out) :: err
      integer(int8) :: x
      type(capnp_message_t), pointer :: m
      type(capnp_segment_t), pointer :: sg
      integer(int64) :: at
      logical :: hit
      err = CAPNP_OK
      if (v%esz == CAPNP_SZ_BYTE .and. i >= 0_int64 .and. i < v%n) then
         m => v%h%msg
         if (v%h%live_gen == m%live_gen) then
            at = v%h%off + i*int(1, int64)
            if (v%arm == view_bump) then
                     hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 1) then
         if (m%bump_gen /= 0_int64 .and. m%fix_a(1)%bump_at == m%bump_gen) then
            if (m%arena_slot == 1 .and. allocated(m%arena_a)) then
               hit = m%bump_len <= m%bump_cap .and. v%lim <= m%bump_len
            end if
         end if
      end if
               if (hit) then
                  x = m%arena_a(at)
                  return
               end if
            else if (v%arm == view_loose) then
                     hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 2) then
         if (m%fix_a(2)%pool_at < 0_int64 .and. allocated(m%fix_a(2)%loose)) then
            hit = v%lim <= m%fix_a(2)%len
         end if
      end if
               if (hit) then
                  x = m%fix_a(2)%loose(at)
                  return
               end if
            else if (v%arm == view_raw) then
                     sg => null()
      if (m%table_slot == 3) then
         if (v%h%seg >= 1 .and. v%h%seg <= m%nsegs .and. v%h%seg <= size(m%fix_a)) &
            sg => m%fix_a(v%h%seg)
      else if (m%table_slot == 1 .and. allocated(m%slot_a)) then
         if (v%h%seg >= 1 .and. v%h%seg <= m%nsegs .and. v%h%seg <= size(m%slot_a)) &
            sg => m%slot_a(v%h%seg)
      else if (m%table_slot == 2 .and. allocated(m%slot_b)) then
         if (v%h%seg >= 1 .and. v%h%seg <= m%nsegs .and. v%h%seg <= size(m%slot_b)) &
            sg => m%slot_b(v%h%seg)
      end if
               if (associated(sg) .and. m%bump_gen == 0_int64) then
                  if (.not. sg%owned .and. sg%pool_at < 0_int64 .and. .not. allocated(sg%loose)) then
                     if (c_associated(sg%raw, v%raw) .and. v%lim <= sg%cap) then
                        x = v%bytes(at)
                        return
                     end if
                  end if
               end if
            else if (v%arm == view_pool) then
                     sg => null()
      if (m%table_slot == 3) then
         if (v%h%seg >= 1 .and. v%h%seg <= m%nsegs .and. v%h%seg <= size(m%fix_a)) &
            sg => m%fix_a(v%h%seg)
      else if (m%table_slot == 1 .and. allocated(m%slot_a)) then
         if (v%h%seg >= 1 .and. v%h%seg <= m%nsegs .and. v%h%seg <= size(m%slot_a)) &
            sg => m%slot_a(v%h%seg)
      else if (m%table_slot == 2 .and. allocated(m%slot_b)) then
         if (v%h%seg >= 1 .and. v%h%seg <= m%nsegs .and. v%h%seg <= size(m%slot_b)) &
            sg => m%slot_b(v%h%seg)
      end if
               if (associated(sg)) then
                  if (sg%owned .and. sg%pool_chunk == 0 .and. sg%pool_at >= 0_int64 .and. &
                      v%lim <= sg%cap) then
                     if (v%h%seg > 1 .or. sg%pool_at == 0_int64) then
                        if (m%arena_slot == 1 .and. allocated(m%arena_a)) then
                           if (sg%pool_at <= size(m%arena_a, kind=int64) - sg%cap) then
                              x = m%arena_a(sg%pool_at + at)
                              return
                           end if
                        else if (m%arena_slot == 2 .and. allocated(m%arena_b)) then
                           if (sg%pool_at <= size(m%arena_b, kind=int64) - sg%cap) then
                              x = m%arena_b(sg%pool_at + at)
                              return
                           end if
                        end if
                     end if
                  end if
               end if
            end if
         end if
      end if
      if (v%open) then
         x = capnp_list_get_i8 (v%h, i, err)
      else
         x = 0_int8
         err = CAPNP_ERR_KIND
      end if
   end function capnp_view_get_i8

   !> Store element i of an opened view. err and the message bytes equal
   !> capnp_list_set_i8 on the handle the view was opened from.
   subroutine capnp_view_set_i8 (v, i, x, err)
      type(capnp_list_view_t), intent(in) :: v
      integer(int64), intent(in) :: i
      integer(int8), intent(in) :: x
      integer, intent(out) :: err
      type(capnp_message_t), pointer :: m
      integer(int64) :: at
      logical :: hit
      err = CAPNP_OK
      if (v%esz == CAPNP_SZ_BYTE .and. i >= 0_int64 .and. i < v%n) then
         m => v%h%msg
         if (v%h%live_gen == m%live_gen) then
            at = v%h%off + i*int(1, int64)
            if (v%arm == view_bump) then
                     hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 1) then
         if (m%bump_gen /= 0_int64 .and. m%fix_a(1)%bump_at == m%bump_gen) then
            if (m%arena_slot == 1 .and. allocated(m%arena_a)) then
               hit = m%bump_len <= m%bump_cap .and. v%lim <= m%bump_len
            end if
         end if
      end if
               if (hit) then
                  m%arena_a(at) = x
                  return
               end if
            else if (v%arm == view_loose) then
                     hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 2) then
         if (m%fix_a(2)%pool_at < 0_int64 .and. allocated(m%fix_a(2)%loose)) then
            hit = v%lim <= m%fix_a(2)%len
         end if
      end if
               if (hit) then
                  m%fix_a(2)%loose(at) = x
                  return
               end if
            end if
         end if
      end if
      if (v%open) then
         call capnp_list_set_i8 (v%h, i, x, err)
      else
         err = CAPNP_ERR_KIND
      end if
   end subroutine capnp_view_set_i8

   !> Element i of an opened view. Value and err equal capnp_list_get_i16
   !> on the handle the view was opened from.
   function capnp_view_get_i16 (v, i, err) result(x)
      type(capnp_list_view_t), intent(in) :: v
      integer(int64), intent(in) :: i
      integer, intent(out) :: err
      integer(int16) :: x
      type(capnp_message_t), pointer :: m
      type(capnp_segment_t), pointer :: sg
      integer(int64) :: at
      logical :: hit
      integer(int16), pointer :: wv
      err = CAPNP_OK
      if (v%esz == CAPNP_SZ_TWO .and. i >= 0_int64 .and. i < v%n) then
         m => v%h%msg
         if (v%h%live_gen == m%live_gen) then
            at = v%h%off + i*int(2, int64)
            if (v%arm == view_bump) then
                     hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 1) then
         if (m%bump_gen /= 0_int64 .and. m%fix_a(1)%bump_at == m%bump_gen) then
            if (m%arena_slot == 1 .and. allocated(m%arena_a)) then
               hit = m%bump_len <= m%bump_cap .and. v%lim <= m%bump_len
            end if
         end if
      end if
               if (hit) then
                  call c_f_pointer(c_loc(m%arena_a(at)), wv)
                  x = wv
                  return
               end if
            else if (v%arm == view_loose) then
                     hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 2) then
         if (m%fix_a(2)%pool_at < 0_int64 .and. allocated(m%fix_a(2)%loose)) then
            hit = v%lim <= m%fix_a(2)%len
         end if
      end if
               if (hit) then
                  call c_f_pointer(c_loc(m%fix_a(2)%loose(at)), wv)
                  x = wv
                  return
               end if
            else if (v%arm == view_raw) then
                     sg => null()
      if (m%table_slot == 3) then
         if (v%h%seg >= 1 .and. v%h%seg <= m%nsegs .and. v%h%seg <= size(m%fix_a)) &
            sg => m%fix_a(v%h%seg)
      else if (m%table_slot == 1 .and. allocated(m%slot_a)) then
         if (v%h%seg >= 1 .and. v%h%seg <= m%nsegs .and. v%h%seg <= size(m%slot_a)) &
            sg => m%slot_a(v%h%seg)
      else if (m%table_slot == 2 .and. allocated(m%slot_b)) then
         if (v%h%seg >= 1 .and. v%h%seg <= m%nsegs .and. v%h%seg <= size(m%slot_b)) &
            sg => m%slot_b(v%h%seg)
      end if
               if (associated(sg) .and. m%bump_gen == 0_int64) then
                  if (.not. sg%owned .and. sg%pool_at < 0_int64 .and. .not. allocated(sg%loose)) then
                     if (c_associated(sg%raw, v%raw) .and. v%lim <= sg%cap) then
                        call c_f_pointer(c_loc(v%bytes(at)), wv)
                        x = wv
                        return
                     end if
                  end if
               end if
            else if (v%arm == view_pool) then
                     sg => null()
      if (m%table_slot == 3) then
         if (v%h%seg >= 1 .and. v%h%seg <= m%nsegs .and. v%h%seg <= size(m%fix_a)) &
            sg => m%fix_a(v%h%seg)
      else if (m%table_slot == 1 .and. allocated(m%slot_a)) then
         if (v%h%seg >= 1 .and. v%h%seg <= m%nsegs .and. v%h%seg <= size(m%slot_a)) &
            sg => m%slot_a(v%h%seg)
      else if (m%table_slot == 2 .and. allocated(m%slot_b)) then
         if (v%h%seg >= 1 .and. v%h%seg <= m%nsegs .and. v%h%seg <= size(m%slot_b)) &
            sg => m%slot_b(v%h%seg)
      end if
               if (associated(sg)) then
                  if (sg%owned .and. sg%pool_chunk == 0 .and. sg%pool_at >= 0_int64 .and. &
                      v%lim <= sg%cap) then
                     if (v%h%seg > 1 .or. sg%pool_at == 0_int64) then
                        if (m%arena_slot == 1 .and. allocated(m%arena_a)) then
                           if (sg%pool_at <= size(m%arena_a, kind=int64) - sg%cap) then
                              call c_f_pointer(c_loc(m%arena_a(sg%pool_at + at)), wv)
                              x = wv
                              return
                           end if
                        else if (m%arena_slot == 2 .and. allocated(m%arena_b)) then
                           if (sg%pool_at <= size(m%arena_b, kind=int64) - sg%cap) then
                              call c_f_pointer(c_loc(m%arena_b(sg%pool_at + at)), wv)
                              x = wv
                              return
                           end if
                        end if
                     end if
                  end if
               end if
            end if
         end if
      end if
      if (v%open) then
         x = capnp_list_get_i16 (v%h, i, err)
      else
         x = 0_int16
         err = CAPNP_ERR_KIND
      end if
   end function capnp_view_get_i16

   !> Store element i of an opened view. err and the message bytes equal
   !> capnp_list_set_i16 on the handle the view was opened from.
   subroutine capnp_view_set_i16 (v, i, x, err)
      type(capnp_list_view_t), intent(in) :: v
      integer(int64), intent(in) :: i
      integer(int16), intent(in) :: x
      integer, intent(out) :: err
      type(capnp_message_t), pointer :: m
      integer(int64) :: at
      logical :: hit
      integer(int16), pointer :: wv
      err = CAPNP_OK
      if (v%esz == CAPNP_SZ_TWO .and. i >= 0_int64 .and. i < v%n) then
         m => v%h%msg
         if (v%h%live_gen == m%live_gen) then
            at = v%h%off + i*int(2, int64)
            if (v%arm == view_bump) then
                     hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 1) then
         if (m%bump_gen /= 0_int64 .and. m%fix_a(1)%bump_at == m%bump_gen) then
            if (m%arena_slot == 1 .and. allocated(m%arena_a)) then
               hit = m%bump_len <= m%bump_cap .and. v%lim <= m%bump_len
            end if
         end if
      end if
               if (hit) then
                  call c_f_pointer(c_loc(m%arena_a(at)), wv)
                  wv = x
                  return
               end if
            else if (v%arm == view_loose) then
                     hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 2) then
         if (m%fix_a(2)%pool_at < 0_int64 .and. allocated(m%fix_a(2)%loose)) then
            hit = v%lim <= m%fix_a(2)%len
         end if
      end if
               if (hit) then
                  call c_f_pointer(c_loc(m%fix_a(2)%loose(at)), wv)
                  wv = x
                  return
               end if
            end if
         end if
      end if
      if (v%open) then
         call capnp_list_set_i16 (v%h, i, x, err)
      else
         err = CAPNP_ERR_KIND
      end if
   end subroutine capnp_view_set_i16

   !> Element i of an opened view. Value and err equal capnp_list_get_i32
   !> on the handle the view was opened from.
   function capnp_view_get_i32 (v, i, err) result(x)
      type(capnp_list_view_t), intent(in) :: v
      integer(int64), intent(in) :: i
      integer, intent(out) :: err
      integer(int32) :: x
      type(capnp_message_t), pointer :: m
      type(capnp_segment_t), pointer :: sg
      integer(int64) :: at
      logical :: hit
      integer(int32), pointer :: wv
      err = CAPNP_OK
      if (v%esz == CAPNP_SZ_FOUR .and. i >= 0_int64 .and. i < v%n) then
         m => v%h%msg
         if (v%h%live_gen == m%live_gen) then
            at = v%h%off + i*int(4, int64)
            if (v%arm == view_bump) then
                     hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 1) then
         if (m%bump_gen /= 0_int64 .and. m%fix_a(1)%bump_at == m%bump_gen) then
            if (m%arena_slot == 1 .and. allocated(m%arena_a)) then
               hit = m%bump_len <= m%bump_cap .and. v%lim <= m%bump_len
            end if
         end if
      end if
               if (hit) then
                  call c_f_pointer(c_loc(m%arena_a(at)), wv)
                  x = wv
                  return
               end if
            else if (v%arm == view_loose) then
                     hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 2) then
         if (m%fix_a(2)%pool_at < 0_int64 .and. allocated(m%fix_a(2)%loose)) then
            hit = v%lim <= m%fix_a(2)%len
         end if
      end if
               if (hit) then
                  call c_f_pointer(c_loc(m%fix_a(2)%loose(at)), wv)
                  x = wv
                  return
               end if
            else if (v%arm == view_raw) then
                     sg => null()
      if (m%table_slot == 3) then
         if (v%h%seg >= 1 .and. v%h%seg <= m%nsegs .and. v%h%seg <= size(m%fix_a)) &
            sg => m%fix_a(v%h%seg)
      else if (m%table_slot == 1 .and. allocated(m%slot_a)) then
         if (v%h%seg >= 1 .and. v%h%seg <= m%nsegs .and. v%h%seg <= size(m%slot_a)) &
            sg => m%slot_a(v%h%seg)
      else if (m%table_slot == 2 .and. allocated(m%slot_b)) then
         if (v%h%seg >= 1 .and. v%h%seg <= m%nsegs .and. v%h%seg <= size(m%slot_b)) &
            sg => m%slot_b(v%h%seg)
      end if
               if (associated(sg) .and. m%bump_gen == 0_int64) then
                  if (.not. sg%owned .and. sg%pool_at < 0_int64 .and. .not. allocated(sg%loose)) then
                     if (c_associated(sg%raw, v%raw) .and. v%lim <= sg%cap) then
                        call c_f_pointer(c_loc(v%bytes(at)), wv)
                        x = wv
                        return
                     end if
                  end if
               end if
            else if (v%arm == view_pool) then
                     sg => null()
      if (m%table_slot == 3) then
         if (v%h%seg >= 1 .and. v%h%seg <= m%nsegs .and. v%h%seg <= size(m%fix_a)) &
            sg => m%fix_a(v%h%seg)
      else if (m%table_slot == 1 .and. allocated(m%slot_a)) then
         if (v%h%seg >= 1 .and. v%h%seg <= m%nsegs .and. v%h%seg <= size(m%slot_a)) &
            sg => m%slot_a(v%h%seg)
      else if (m%table_slot == 2 .and. allocated(m%slot_b)) then
         if (v%h%seg >= 1 .and. v%h%seg <= m%nsegs .and. v%h%seg <= size(m%slot_b)) &
            sg => m%slot_b(v%h%seg)
      end if
               if (associated(sg)) then
                  if (sg%owned .and. sg%pool_chunk == 0 .and. sg%pool_at >= 0_int64 .and. &
                      v%lim <= sg%cap) then
                     if (v%h%seg > 1 .or. sg%pool_at == 0_int64) then
                        if (m%arena_slot == 1 .and. allocated(m%arena_a)) then
                           if (sg%pool_at <= size(m%arena_a, kind=int64) - sg%cap) then
                              call c_f_pointer(c_loc(m%arena_a(sg%pool_at + at)), wv)
                              x = wv
                              return
                           end if
                        else if (m%arena_slot == 2 .and. allocated(m%arena_b)) then
                           if (sg%pool_at <= size(m%arena_b, kind=int64) - sg%cap) then
                              call c_f_pointer(c_loc(m%arena_b(sg%pool_at + at)), wv)
                              x = wv
                              return
                           end if
                        end if
                     end if
                  end if
               end if
            end if
         end if
      end if
      if (v%open) then
         x = capnp_list_get_i32 (v%h, i, err)
      else
         x = 0_int32
         err = CAPNP_ERR_KIND
      end if
   end function capnp_view_get_i32

   !> Store element i of an opened view. err and the message bytes equal
   !> capnp_list_set_i32 on the handle the view was opened from.
   subroutine capnp_view_set_i32 (v, i, x, err)
      type(capnp_list_view_t), intent(in) :: v
      integer(int64), intent(in) :: i
      integer(int32), intent(in) :: x
      integer, intent(out) :: err
      type(capnp_message_t), pointer :: m
      integer(int64) :: at
      logical :: hit
      integer(int32), pointer :: wv
      err = CAPNP_OK
      if (v%esz == CAPNP_SZ_FOUR .and. i >= 0_int64 .and. i < v%n) then
         m => v%h%msg
         if (v%h%live_gen == m%live_gen) then
            at = v%h%off + i*int(4, int64)
            if (v%arm == view_bump) then
                     hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 1) then
         if (m%bump_gen /= 0_int64 .and. m%fix_a(1)%bump_at == m%bump_gen) then
            if (m%arena_slot == 1 .and. allocated(m%arena_a)) then
               hit = m%bump_len <= m%bump_cap .and. v%lim <= m%bump_len
            end if
         end if
      end if
               if (hit) then
                  call c_f_pointer(c_loc(m%arena_a(at)), wv)
                  wv = x
                  return
               end if
            else if (v%arm == view_loose) then
                     hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 2) then
         if (m%fix_a(2)%pool_at < 0_int64 .and. allocated(m%fix_a(2)%loose)) then
            hit = v%lim <= m%fix_a(2)%len
         end if
      end if
               if (hit) then
                  call c_f_pointer(c_loc(m%fix_a(2)%loose(at)), wv)
                  wv = x
                  return
               end if
            end if
         end if
      end if
      if (v%open) then
         call capnp_list_set_i32 (v%h, i, x, err)
      else
         err = CAPNP_ERR_KIND
      end if
   end subroutine capnp_view_set_i32

   !> Element i of an opened view. Value and err equal capnp_list_get_i64
   !> on the handle the view was opened from.
   function capnp_view_get_i64 (v, i, err) result(x)
      type(capnp_list_view_t), intent(in) :: v
      integer(int64), intent(in) :: i
      integer, intent(out) :: err
      integer(int64) :: x
      type(capnp_message_t), pointer :: m
      type(capnp_segment_t), pointer :: sg
      integer(int64) :: at
      logical :: hit
      integer(int64), pointer :: wv
      err = CAPNP_OK
      if (v%esz == CAPNP_SZ_EIGHT .and. i >= 0_int64 .and. i < v%n) then
         m => v%h%msg
         if (v%h%live_gen == m%live_gen) then
            at = v%h%off + i*int(8, int64)
            if (v%arm == view_bump) then
                     hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 1) then
         if (m%bump_gen /= 0_int64 .and. m%fix_a(1)%bump_at == m%bump_gen) then
            if (m%arena_slot == 1 .and. allocated(m%arena_a)) then
               hit = m%bump_len <= m%bump_cap .and. v%lim <= m%bump_len
            end if
         end if
      end if
               if (hit) then
                  call c_f_pointer(c_loc(m%arena_a(at)), wv)
                  x = wv
                  return
               end if
            else if (v%arm == view_loose) then
                     hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 2) then
         if (m%fix_a(2)%pool_at < 0_int64 .and. allocated(m%fix_a(2)%loose)) then
            hit = v%lim <= m%fix_a(2)%len
         end if
      end if
               if (hit) then
                  call c_f_pointer(c_loc(m%fix_a(2)%loose(at)), wv)
                  x = wv
                  return
               end if
            else if (v%arm == view_raw) then
                     sg => null()
      if (m%table_slot == 3) then
         if (v%h%seg >= 1 .and. v%h%seg <= m%nsegs .and. v%h%seg <= size(m%fix_a)) &
            sg => m%fix_a(v%h%seg)
      else if (m%table_slot == 1 .and. allocated(m%slot_a)) then
         if (v%h%seg >= 1 .and. v%h%seg <= m%nsegs .and. v%h%seg <= size(m%slot_a)) &
            sg => m%slot_a(v%h%seg)
      else if (m%table_slot == 2 .and. allocated(m%slot_b)) then
         if (v%h%seg >= 1 .and. v%h%seg <= m%nsegs .and. v%h%seg <= size(m%slot_b)) &
            sg => m%slot_b(v%h%seg)
      end if
               if (associated(sg) .and. m%bump_gen == 0_int64) then
                  if (.not. sg%owned .and. sg%pool_at < 0_int64 .and. .not. allocated(sg%loose)) then
                     if (c_associated(sg%raw, v%raw) .and. v%lim <= sg%cap) then
                        call c_f_pointer(c_loc(v%bytes(at)), wv)
                        x = wv
                        return
                     end if
                  end if
               end if
            else if (v%arm == view_pool) then
                     sg => null()
      if (m%table_slot == 3) then
         if (v%h%seg >= 1 .and. v%h%seg <= m%nsegs .and. v%h%seg <= size(m%fix_a)) &
            sg => m%fix_a(v%h%seg)
      else if (m%table_slot == 1 .and. allocated(m%slot_a)) then
         if (v%h%seg >= 1 .and. v%h%seg <= m%nsegs .and. v%h%seg <= size(m%slot_a)) &
            sg => m%slot_a(v%h%seg)
      else if (m%table_slot == 2 .and. allocated(m%slot_b)) then
         if (v%h%seg >= 1 .and. v%h%seg <= m%nsegs .and. v%h%seg <= size(m%slot_b)) &
            sg => m%slot_b(v%h%seg)
      end if
               if (associated(sg)) then
                  if (sg%owned .and. sg%pool_chunk == 0 .and. sg%pool_at >= 0_int64 .and. &
                      v%lim <= sg%cap) then
                     if (v%h%seg > 1 .or. sg%pool_at == 0_int64) then
                        if (m%arena_slot == 1 .and. allocated(m%arena_a)) then
                           if (sg%pool_at <= size(m%arena_a, kind=int64) - sg%cap) then
                              call c_f_pointer(c_loc(m%arena_a(sg%pool_at + at)), wv)
                              x = wv
                              return
                           end if
                        else if (m%arena_slot == 2 .and. allocated(m%arena_b)) then
                           if (sg%pool_at <= size(m%arena_b, kind=int64) - sg%cap) then
                              call c_f_pointer(c_loc(m%arena_b(sg%pool_at + at)), wv)
                              x = wv
                              return
                           end if
                        end if
                     end if
                  end if
               end if
            end if
         end if
      end if
      if (v%open) then
         x = capnp_list_get_i64 (v%h, i, err)
      else
         x = 0_int64
         err = CAPNP_ERR_KIND
      end if
   end function capnp_view_get_i64

   !> Store element i of an opened view. err and the message bytes equal
   !> capnp_list_set_i64 on the handle the view was opened from.
   subroutine capnp_view_set_i64 (v, i, x, err)
      type(capnp_list_view_t), intent(in) :: v
      integer(int64), intent(in) :: i
      integer(int64), intent(in) :: x
      integer, intent(out) :: err
      type(capnp_message_t), pointer :: m
      integer(int64) :: at
      logical :: hit
      integer(int64), pointer :: wv
      err = CAPNP_OK
      if (v%esz == CAPNP_SZ_EIGHT .and. i >= 0_int64 .and. i < v%n) then
         m => v%h%msg
         if (v%h%live_gen == m%live_gen) then
            at = v%h%off + i*int(8, int64)
            if (v%arm == view_bump) then
                     hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 1) then
         if (m%bump_gen /= 0_int64 .and. m%fix_a(1)%bump_at == m%bump_gen) then
            if (m%arena_slot == 1 .and. allocated(m%arena_a)) then
               hit = m%bump_len <= m%bump_cap .and. v%lim <= m%bump_len
            end if
         end if
      end if
               if (hit) then
                  call c_f_pointer(c_loc(m%arena_a(at)), wv)
                  wv = x
                  return
               end if
            else if (v%arm == view_loose) then
                     hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 2) then
         if (m%fix_a(2)%pool_at < 0_int64 .and. allocated(m%fix_a(2)%loose)) then
            hit = v%lim <= m%fix_a(2)%len
         end if
      end if
               if (hit) then
                  call c_f_pointer(c_loc(m%fix_a(2)%loose(at)), wv)
                  wv = x
                  return
               end if
            end if
         end if
      end if
      if (v%open) then
         call capnp_list_set_i64 (v%h, i, x, err)
      else
         err = CAPNP_ERR_KIND
      end if
   end subroutine capnp_view_set_i64

   !> Element i of an opened view, as capnp_list_get_f32 reads it.
   function capnp_view_get_f32 (v, i, err) result(x)
      type(capnp_list_view_t), intent(in) :: v
      integer(int64), intent(in) :: i
      integer, intent(out) :: err
      real(real32) :: x
      x = cp_bits_f32 (capnp_view_get_i32 (v, i, err))
   end function capnp_view_get_f32

   !> Store element i of an opened view, as capnp_list_set_f32 stores it.
   subroutine capnp_view_set_f32 (v, i, x, err)
      type(capnp_list_view_t), intent(in) :: v
      integer(int64), intent(in) :: i
      real(real32), intent(in) :: x
      integer, intent(out) :: err
      call capnp_view_set_i32 (v, i, cp_f32_bits(x), err)
   end subroutine capnp_view_set_f32

   !> Element i of an opened view, as capnp_list_get_f64 reads it.
   function capnp_view_get_f64 (v, i, err) result(x)
      type(capnp_list_view_t), intent(in) :: v
      integer(int64), intent(in) :: i
      integer, intent(out) :: err
      real(real64) :: x
      x = cp_bits_f64 (capnp_view_get_i64 (v, i, err))
   end function capnp_view_get_f64

   !> Store element i of an opened view, as capnp_list_set_f64 stores it.
   subroutine capnp_view_set_f64 (v, i, x, err)
      type(capnp_list_view_t), intent(in) :: v
      integer(int64), intent(in) :: i
      real(real64), intent(in) :: x
      integer, intent(out) :: err
      call capnp_view_set_i64 (v, i, cp_f64_bits(x), err)
   end subroutine capnp_view_set_f64

   ! ------------------------------------------------------------------
   ! Struct-list cursors: a composite list checked once, then strided.
   ! ------------------------------------------------------------------


   !> Open the struct list p for repeated field access.
   !> err is CAPNP_ERR_KIND when p has no message or is not a list,
   !> CAPNP_ERR_ARG when p is a pointer that has not been read yet, and
   !> CAPNP_ERR_BOUNDS when the message was freed or reinitialised after p
   !> was made. A failed open leaves c unopened, and every call on an
   !> unopened cursor returns CAPNP_ERR_KIND.
   subroutine capnp_list_open_cursor(p, c, err)
      type(capnp_ptr_t), intent(in) :: p
      type(capnp_struct_cursor_t), intent(out) :: c
      integer, intent(out) :: err
      integer(int64) :: stride
      err = CAPNP_OK
      if (.not. associated(p%msg)) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (p%esize == unread_esize) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (p%live_gen /= p%msg%live_gen) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (p%kind /= CAPNP_PK_LIST) then
         err = CAPNP_ERR_KIND
         return
      end if
      c%h = p
      c%open = .true.
      c%n = p%nelem
      if (p%esize /= CAPNP_SZ_COMPOSITE .or. p%frozen .or. .not. cp_host_le) return
      if (p%nelem < 1_int64 .or. p%nelem > int(huge(0), int64)) return
      if (p%off < 0_int64 .or. iand(p%off, 7_int64) /= 0_int64) return
      if (p%dwords < 0 .or. p%pwords < 0) return
      stride = (int(p%dwords, int64) + int(p%pwords, int64))*8_int64
      if (stride > 0_int64) then
         if (p%nelem > (huge(1_int64) - p%off)/stride) return
      end if
      c%stride = stride
      c%dbytes = int(p%dwords, int64)*8_int64
      c%lim = p%off + p%nelem*stride
      if (p%msg%table_slot == 3 .and. p%seg == 1 .and. p%msg%bump_gen /= 0_int64) then
         c%arm = view_bump
      else if (p%msg%table_slot == 3 .and. p%seg == 2 .and. p%seg <= p%msg%nsegs) then
         if (p%msg%fix_a(2)%pool_at < 0_int64) c%arm = view_loose
      end if
   end subroutine capnp_list_open_cursor

   !> Element count of an opened cursor, -1 for an unopened cursor.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function capnp_cursor_len(c) result(n)
      type(capnp_struct_cursor_t), intent(in) :: c
      integer(int64) :: n
      n = -1_int64
      if (c%open) n = c%n
   end function capnp_cursor_len

   !> Element i, as capnp_list_get_struct returns it for int(i).
   !> An i outside the default integer range is CAPNP_ERR_BOUNDS.
   function capnp_cursor_struct(c, i, err) result(q)
      type(capnp_struct_cursor_t), intent(in) :: c
      integer(int64), intent(in) :: i
      integer, intent(out) :: err
      type(capnp_ptr_t) :: q
      if (.not. c%open) then
         err = CAPNP_ERR_KIND
      else if (i < -int(huge(0), int64) - 1_int64 .or. i > int(huge(0), int64)) then
         err = CAPNP_ERR_BOUNDS
      else
         q = capnp_list_get_struct(c%h, int(i), err)
      end if
   end function capnp_cursor_struct

   !> Field off of element i. Value and err equal capnp_get_i8 on
   !> capnp_cursor_struct(c, i, err); a failed element gives the default.
   function capnp_cursor_get_i8 (c, i, off, err, default) result(v)
      type(capnp_struct_cursor_t), intent(in) :: c
      integer(int64), intent(in) :: i, off
      integer, intent(out) :: err
      integer(int8), intent(in), optional :: default
      integer(int8) :: v, d
      type(capnp_message_t), pointer :: m
      type(capnp_ptr_t) :: q
      integer(int64) :: at
      integer :: arm
      logical :: hit
            arm = view_none
      if (c%arm /= view_none .and. i >= 0_int64 .and. i < c%n) then
         m => c%h%msg
         if (c%h%live_gen == m%live_gen .and. m%is_builder) then
            if (off < 0_int64 .or. off > c%dbytes - 1_int64) then
               arm = cursor_field
            else
               at = c%h%off + i*c%stride + off
               if (c%arm == view_bump) then
                        hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 1) then
         if (m%bump_gen /= 0_int64 .and. m%fix_a(1)%bump_at == m%bump_gen) then
            if (m%arena_slot == 1 .and. allocated(m%arena_a)) then
               hit = m%bump_len <= m%bump_cap .and. c%lim <= m%bump_len
            end if
         end if
      end if
                  if (hit) arm = view_bump
               else
                        hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 2) then
         if (m%fix_a(2)%pool_at < 0_int64 .and. allocated(m%fix_a(2)%loose)) then
            hit = c%lim <= m%fix_a(2)%len
         end if
      end if
                  if (hit) arm = view_loose
               end if
            end if
         end if
      end if
      if (arm /= view_none) then
         err = CAPNP_OK
         d = 0_int8
         if (present(default)) d = default
         if (arm == view_bump) then
            v = ieor(m%arena_a(at), d)
         else if (arm == view_loose) then
            v = ieor(m%fix_a(2)%loose(at), d)
         else
            v = d
         end if
         return
      end if
      call cursor_elem(c, i, q, err)
      v = capnp_get_i8 (q, off, default)
   end function capnp_cursor_get_i8

   !> Store field off of element i. err and bytes equal capnp_set_i8 on
   !> capnp_cursor_struct(c, i, err); a failed element writes nothing.
   subroutine capnp_cursor_set_i8 (c, i, off, v, err, default)
      type(capnp_struct_cursor_t), intent(in) :: c
      integer(int64), intent(in) :: i, off
      integer(int8), intent(in) :: v
      integer, intent(out) :: err
      integer(int8), intent(in), optional :: default
      integer(int8) :: d
      type(capnp_message_t), pointer :: m
      type(capnp_ptr_t) :: q
      integer(int64) :: at
      integer :: arm
      logical :: hit
            arm = view_none
      if (c%arm /= view_none .and. i >= 0_int64 .and. i < c%n) then
         m => c%h%msg
         if (c%h%live_gen == m%live_gen .and. m%is_builder) then
            if (off < 0_int64 .or. off > c%dbytes - 1_int64) then
               arm = cursor_field
            else
               at = c%h%off + i*c%stride + off
               if (c%arm == view_bump) then
                        hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 1) then
         if (m%bump_gen /= 0_int64 .and. m%fix_a(1)%bump_at == m%bump_gen) then
            if (m%arena_slot == 1 .and. allocated(m%arena_a)) then
               hit = m%bump_len <= m%bump_cap .and. c%lim <= m%bump_len
            end if
         end if
      end if
                  if (hit) arm = view_bump
               else
                        hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 2) then
         if (m%fix_a(2)%pool_at < 0_int64 .and. allocated(m%fix_a(2)%loose)) then
            hit = c%lim <= m%fix_a(2)%len
         end if
      end if
                  if (hit) arm = view_loose
               end if
            end if
         end if
      end if
      if (arm /= view_none) then
         err = CAPNP_OK
         d = 0_int8
         if (present(default)) d = default
         if (arm == view_bump) then
            m%arena_a(at) = ieor(v, d)
         else if (arm == view_loose) then
            m%fix_a(2)%loose(at) = ieor(v, d)
         else
            err = CAPNP_ERR_BOUNDS
         end if
         return
      end if
      call cursor_elem(c, i, q, err)
      if (err /= CAPNP_OK) return
      call capnp_set_i8 (q, off, v, err, default)
   end subroutine capnp_cursor_set_i8

   !> Field off of element i. Value and err equal capnp_get_i16 on
   !> capnp_cursor_struct(c, i, err); a failed element gives the default.
   function capnp_cursor_get_i16 (c, i, off, err, default) result(v)
      type(capnp_struct_cursor_t), intent(in) :: c
      integer(int64), intent(in) :: i, off
      integer, intent(out) :: err
      integer(int16), intent(in), optional :: default
      integer(int16) :: v, d
      type(capnp_message_t), pointer :: m
      type(capnp_ptr_t) :: q
      integer(int64) :: at
      integer :: arm
      logical :: hit
      integer(int16), pointer :: wv
            arm = view_none
      if (c%arm /= view_none .and. i >= 0_int64 .and. i < c%n) then
         m => c%h%msg
         if (c%h%live_gen == m%live_gen .and. m%is_builder) then
            if (off < 0_int64 .or. off > c%dbytes - 2_int64) then
               arm = cursor_field
            else if (iand(off, 1_int64) == 0_int64) then
               at = c%h%off + i*c%stride + off
               if (c%arm == view_bump) then
                        hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 1) then
         if (m%bump_gen /= 0_int64 .and. m%fix_a(1)%bump_at == m%bump_gen) then
            if (m%arena_slot == 1 .and. allocated(m%arena_a)) then
               hit = m%bump_len <= m%bump_cap .and. c%lim <= m%bump_len
            end if
         end if
      end if
                  if (hit) arm = view_bump
               else
                        hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 2) then
         if (m%fix_a(2)%pool_at < 0_int64 .and. allocated(m%fix_a(2)%loose)) then
            hit = c%lim <= m%fix_a(2)%len
         end if
      end if
                  if (hit) arm = view_loose
               end if
            end if
         end if
      end if
      if (arm /= view_none) then
         err = CAPNP_OK
         d = 0_int16
         if (present(default)) d = default
         if (arm == view_bump) then
            call c_f_pointer(c_loc(m%arena_a(at)), wv)
            v = ieor(wv, d)
         else if (arm == view_loose) then
            call c_f_pointer(c_loc(m%fix_a(2)%loose(at)), wv)
            v = ieor(wv, d)
         else
            v = d
         end if
         return
      end if
      call cursor_elem(c, i, q, err)
      v = capnp_get_i16 (q, off, default)
   end function capnp_cursor_get_i16

   !> Store field off of element i. err and bytes equal capnp_set_i16 on
   !> capnp_cursor_struct(c, i, err); a failed element writes nothing.
   subroutine capnp_cursor_set_i16 (c, i, off, v, err, default)
      type(capnp_struct_cursor_t), intent(in) :: c
      integer(int64), intent(in) :: i, off
      integer(int16), intent(in) :: v
      integer, intent(out) :: err
      integer(int16), intent(in), optional :: default
      integer(int16) :: d
      type(capnp_message_t), pointer :: m
      type(capnp_ptr_t) :: q
      integer(int64) :: at
      integer :: arm
      logical :: hit
      integer(int16), pointer :: wv
            arm = view_none
      if (c%arm /= view_none .and. i >= 0_int64 .and. i < c%n) then
         m => c%h%msg
         if (c%h%live_gen == m%live_gen .and. m%is_builder) then
            if (off < 0_int64 .or. off > c%dbytes - 2_int64) then
               arm = cursor_field
            else if (iand(off, 1_int64) == 0_int64) then
               at = c%h%off + i*c%stride + off
               if (c%arm == view_bump) then
                        hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 1) then
         if (m%bump_gen /= 0_int64 .and. m%fix_a(1)%bump_at == m%bump_gen) then
            if (m%arena_slot == 1 .and. allocated(m%arena_a)) then
               hit = m%bump_len <= m%bump_cap .and. c%lim <= m%bump_len
            end if
         end if
      end if
                  if (hit) arm = view_bump
               else
                        hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 2) then
         if (m%fix_a(2)%pool_at < 0_int64 .and. allocated(m%fix_a(2)%loose)) then
            hit = c%lim <= m%fix_a(2)%len
         end if
      end if
                  if (hit) arm = view_loose
               end if
            end if
         end if
      end if
      if (arm /= view_none) then
         err = CAPNP_OK
         d = 0_int16
         if (present(default)) d = default
         if (arm == view_bump) then
            call c_f_pointer(c_loc(m%arena_a(at)), wv)
            wv = ieor(v, d)
         else if (arm == view_loose) then
            call c_f_pointer(c_loc(m%fix_a(2)%loose(at)), wv)
            wv = ieor(v, d)
         else
            err = CAPNP_ERR_BOUNDS
         end if
         return
      end if
      call cursor_elem(c, i, q, err)
      if (err /= CAPNP_OK) return
      call capnp_set_i16 (q, off, v, err, default)
   end subroutine capnp_cursor_set_i16

   !> Field off of element i. Value and err equal capnp_get_i32 on
   !> capnp_cursor_struct(c, i, err); a failed element gives the default.
   function capnp_cursor_get_i32 (c, i, off, err, default) result(v)
      type(capnp_struct_cursor_t), intent(in) :: c
      integer(int64), intent(in) :: i, off
      integer, intent(out) :: err
      integer(int32), intent(in), optional :: default
      integer(int32) :: v, d
      type(capnp_message_t), pointer :: m
      type(capnp_ptr_t) :: q
      integer(int64) :: at
      integer :: arm
      logical :: hit
      integer(int32), pointer :: wv
            arm = view_none
      if (c%arm /= view_none .and. i >= 0_int64 .and. i < c%n) then
         m => c%h%msg
         if (c%h%live_gen == m%live_gen .and. m%is_builder) then
            if (off < 0_int64 .or. off > c%dbytes - 4_int64) then
               arm = cursor_field
            else if (iand(off, 3_int64) == 0_int64) then
               at = c%h%off + i*c%stride + off
               if (c%arm == view_bump) then
                        hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 1) then
         if (m%bump_gen /= 0_int64 .and. m%fix_a(1)%bump_at == m%bump_gen) then
            if (m%arena_slot == 1 .and. allocated(m%arena_a)) then
               hit = m%bump_len <= m%bump_cap .and. c%lim <= m%bump_len
            end if
         end if
      end if
                  if (hit) arm = view_bump
               else
                        hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 2) then
         if (m%fix_a(2)%pool_at < 0_int64 .and. allocated(m%fix_a(2)%loose)) then
            hit = c%lim <= m%fix_a(2)%len
         end if
      end if
                  if (hit) arm = view_loose
               end if
            end if
         end if
      end if
      if (arm /= view_none) then
         err = CAPNP_OK
         d = 0_int32
         if (present(default)) d = default
         if (arm == view_bump) then
            call c_f_pointer(c_loc(m%arena_a(at)), wv)
            v = ieor(wv, d)
         else if (arm == view_loose) then
            call c_f_pointer(c_loc(m%fix_a(2)%loose(at)), wv)
            v = ieor(wv, d)
         else
            v = d
         end if
         return
      end if
      call cursor_elem(c, i, q, err)
      v = capnp_get_i32 (q, off, default)
   end function capnp_cursor_get_i32

   !> Store field off of element i. err and bytes equal capnp_set_i32 on
   !> capnp_cursor_struct(c, i, err); a failed element writes nothing.
   subroutine capnp_cursor_set_i32 (c, i, off, v, err, default)
      type(capnp_struct_cursor_t), intent(in) :: c
      integer(int64), intent(in) :: i, off
      integer(int32), intent(in) :: v
      integer, intent(out) :: err
      integer(int32), intent(in), optional :: default
      integer(int32) :: d
      type(capnp_message_t), pointer :: m
      type(capnp_ptr_t) :: q
      integer(int64) :: at
      integer :: arm
      logical :: hit
      integer(int32), pointer :: wv
            arm = view_none
      if (c%arm /= view_none .and. i >= 0_int64 .and. i < c%n) then
         m => c%h%msg
         if (c%h%live_gen == m%live_gen .and. m%is_builder) then
            if (off < 0_int64 .or. off > c%dbytes - 4_int64) then
               arm = cursor_field
            else if (iand(off, 3_int64) == 0_int64) then
               at = c%h%off + i*c%stride + off
               if (c%arm == view_bump) then
                        hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 1) then
         if (m%bump_gen /= 0_int64 .and. m%fix_a(1)%bump_at == m%bump_gen) then
            if (m%arena_slot == 1 .and. allocated(m%arena_a)) then
               hit = m%bump_len <= m%bump_cap .and. c%lim <= m%bump_len
            end if
         end if
      end if
                  if (hit) arm = view_bump
               else
                        hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 2) then
         if (m%fix_a(2)%pool_at < 0_int64 .and. allocated(m%fix_a(2)%loose)) then
            hit = c%lim <= m%fix_a(2)%len
         end if
      end if
                  if (hit) arm = view_loose
               end if
            end if
         end if
      end if
      if (arm /= view_none) then
         err = CAPNP_OK
         d = 0_int32
         if (present(default)) d = default
         if (arm == view_bump) then
            call c_f_pointer(c_loc(m%arena_a(at)), wv)
            wv = ieor(v, d)
         else if (arm == view_loose) then
            call c_f_pointer(c_loc(m%fix_a(2)%loose(at)), wv)
            wv = ieor(v, d)
         else
            err = CAPNP_ERR_BOUNDS
         end if
         return
      end if
      call cursor_elem(c, i, q, err)
      if (err /= CAPNP_OK) return
      call capnp_set_i32 (q, off, v, err, default)
   end subroutine capnp_cursor_set_i32

   !> Field off of element i. Value and err equal capnp_get_i64 on
   !> capnp_cursor_struct(c, i, err); a failed element gives the default.
   function capnp_cursor_get_i64 (c, i, off, err, default) result(v)
      type(capnp_struct_cursor_t), intent(in) :: c
      integer(int64), intent(in) :: i, off
      integer, intent(out) :: err
      integer(int64), intent(in), optional :: default
      integer(int64) :: v, d
      type(capnp_message_t), pointer :: m
      type(capnp_ptr_t) :: q
      integer(int64) :: at
      integer :: arm
      logical :: hit
      integer(int64), pointer :: wv
            arm = view_none
      if (c%arm /= view_none .and. i >= 0_int64 .and. i < c%n) then
         m => c%h%msg
         if (c%h%live_gen == m%live_gen .and. m%is_builder) then
            if (off < 0_int64 .or. off > c%dbytes - 8_int64) then
               arm = cursor_field
            else if (iand(off, 7_int64) == 0_int64) then
               at = c%h%off + i*c%stride + off
               if (c%arm == view_bump) then
                        hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 1) then
         if (m%bump_gen /= 0_int64 .and. m%fix_a(1)%bump_at == m%bump_gen) then
            if (m%arena_slot == 1 .and. allocated(m%arena_a)) then
               hit = m%bump_len <= m%bump_cap .and. c%lim <= m%bump_len
            end if
         end if
      end if
                  if (hit) arm = view_bump
               else
                        hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 2) then
         if (m%fix_a(2)%pool_at < 0_int64 .and. allocated(m%fix_a(2)%loose)) then
            hit = c%lim <= m%fix_a(2)%len
         end if
      end if
                  if (hit) arm = view_loose
               end if
            end if
         end if
      end if
      if (arm /= view_none) then
         err = CAPNP_OK
         d = 0_int64
         if (present(default)) d = default
         if (arm == view_bump) then
            call c_f_pointer(c_loc(m%arena_a(at)), wv)
            v = ieor(wv, d)
         else if (arm == view_loose) then
            call c_f_pointer(c_loc(m%fix_a(2)%loose(at)), wv)
            v = ieor(wv, d)
         else
            v = d
         end if
         return
      end if
      call cursor_elem(c, i, q, err)
      v = capnp_get_i64 (q, off, default)
   end function capnp_cursor_get_i64

   !> Store field off of element i. err and bytes equal capnp_set_i64 on
   !> capnp_cursor_struct(c, i, err); a failed element writes nothing.
   subroutine capnp_cursor_set_i64 (c, i, off, v, err, default)
      type(capnp_struct_cursor_t), intent(in) :: c
      integer(int64), intent(in) :: i, off
      integer(int64), intent(in) :: v
      integer, intent(out) :: err
      integer(int64), intent(in), optional :: default
      integer(int64) :: d
      type(capnp_message_t), pointer :: m
      type(capnp_ptr_t) :: q
      integer(int64) :: at
      integer :: arm
      logical :: hit
      integer(int64), pointer :: wv
            arm = view_none
      if (c%arm /= view_none .and. i >= 0_int64 .and. i < c%n) then
         m => c%h%msg
         if (c%h%live_gen == m%live_gen .and. m%is_builder) then
            if (off < 0_int64 .or. off > c%dbytes - 8_int64) then
               arm = cursor_field
            else if (iand(off, 7_int64) == 0_int64) then
               at = c%h%off + i*c%stride + off
               if (c%arm == view_bump) then
                        hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 1) then
         if (m%bump_gen /= 0_int64 .and. m%fix_a(1)%bump_at == m%bump_gen) then
            if (m%arena_slot == 1 .and. allocated(m%arena_a)) then
               hit = m%bump_len <= m%bump_cap .and. c%lim <= m%bump_len
            end if
         end if
      end if
                  if (hit) arm = view_bump
               else
                        hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 2) then
         if (m%fix_a(2)%pool_at < 0_int64 .and. allocated(m%fix_a(2)%loose)) then
            hit = c%lim <= m%fix_a(2)%len
         end if
      end if
                  if (hit) arm = view_loose
               end if
            end if
         end if
      end if
      if (arm /= view_none) then
         err = CAPNP_OK
         d = 0_int64
         if (present(default)) d = default
         if (arm == view_bump) then
            call c_f_pointer(c_loc(m%arena_a(at)), wv)
            wv = ieor(v, d)
         else if (arm == view_loose) then
            call c_f_pointer(c_loc(m%fix_a(2)%loose(at)), wv)
            wv = ieor(v, d)
         else
            err = CAPNP_ERR_BOUNDS
         end if
         return
      end if
      call cursor_elem(c, i, q, err)
      if (err /= CAPNP_OK) return
      call capnp_set_i64 (q, off, v, err, default)
   end subroutine capnp_cursor_set_i64

   !> Field off of element i, as capnp_get_u8 reads it.
   function capnp_cursor_get_u8 (c, i, off, err, default) result(v)
      type(capnp_struct_cursor_t), intent(in) :: c
      integer(int64), intent(in) :: i, off
      integer, intent(out) :: err
      integer(int16), intent(in), optional :: default
      integer(int16) :: v, d
      integer(int8) :: w
      type(capnp_message_t), pointer :: m
      type(capnp_ptr_t) :: q
      integer(int64) :: at
      integer :: arm
      logical :: hit
            arm = view_none
      if (c%arm /= view_none .and. i >= 0_int64 .and. i < c%n) then
         m => c%h%msg
         if (c%h%live_gen == m%live_gen .and. m%is_builder) then
            if (off < 0_int64 .or. off > c%dbytes - 1_int64) then
               arm = cursor_field
            else
               at = c%h%off + i*c%stride + off
               if (c%arm == view_bump) then
                        hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 1) then
         if (m%bump_gen /= 0_int64 .and. m%fix_a(1)%bump_at == m%bump_gen) then
            if (m%arena_slot == 1 .and. allocated(m%arena_a)) then
               hit = m%bump_len <= m%bump_cap .and. c%lim <= m%bump_len
            end if
         end if
      end if
                  if (hit) arm = view_bump
               else
                        hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 2) then
         if (m%fix_a(2)%pool_at < 0_int64 .and. allocated(m%fix_a(2)%loose)) then
            hit = c%lim <= m%fix_a(2)%len
         end if
      end if
                  if (hit) arm = view_loose
               end if
            end if
         end if
      end if
      if (arm /= view_none) then
         err = CAPNP_OK
         d = 0_int16
         if (present(default)) d = default
         v = d
         if (arm == view_bump) then
            w = m%arena_a(at)
            v = ieor(iand(int(w, int16), 255_int16), d)
         else if (arm == view_loose) then
            w = m%fix_a(2)%loose(at)
            v = ieor(iand(int(w, int16), 255_int16), d)
         end if
         return
      end if
      call cursor_elem(c, i, q, err)
      v = capnp_get_u8 (q, off, default)
   end function capnp_cursor_get_u8

   !> Store field off of element i, as capnp_set_u8 stores it.
   subroutine capnp_cursor_set_u8 (c, i, off, v, err, default)
      type(capnp_struct_cursor_t), intent(in) :: c
      integer(int64), intent(in) :: i, off
      integer(int16), intent(in) :: v
      integer, intent(out) :: err
      integer(int16), intent(in), optional :: default
      integer(int16) :: d, x
      integer(int8) :: w
      integer(int64) :: u
      type(capnp_message_t), pointer :: m
      type(capnp_ptr_t) :: q
      integer(int64) :: at
      integer :: arm
      logical :: hit
            arm = view_none
      if (c%arm /= view_none .and. i >= 0_int64 .and. i < c%n) then
         m => c%h%msg
         if (c%h%live_gen == m%live_gen .and. m%is_builder) then
            if (off < 0_int64 .or. off > c%dbytes - 1_int64) then
               arm = cursor_field
            else
               at = c%h%off + i*c%stride + off
               if (c%arm == view_bump) then
                        hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 1) then
         if (m%bump_gen /= 0_int64 .and. m%fix_a(1)%bump_at == m%bump_gen) then
            if (m%arena_slot == 1 .and. allocated(m%arena_a)) then
               hit = m%bump_len <= m%bump_cap .and. c%lim <= m%bump_len
            end if
         end if
      end if
                  if (hit) arm = view_bump
               else
                        hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 2) then
         if (m%fix_a(2)%pool_at < 0_int64 .and. allocated(m%fix_a(2)%loose)) then
            hit = c%lim <= m%fix_a(2)%len
         end if
      end if
                  if (hit) arm = view_loose
               end if
            end if
         end if
      end if
      if (arm /= view_none) then
         err = CAPNP_OK
         d = 0_int16
         if (present(default)) d = default
         x = iand(ieor(v, d), 255_int16)
         u = int(x, int64)
         if (u > 127_int64) u = u - 256_int64
         w = int(u, int8)
         if (arm == view_bump) then
            m%arena_a(at) = w
         else if (arm == view_loose) then
            m%fix_a(2)%loose(at) = w
         else
            err = CAPNP_ERR_BOUNDS
         end if
         return
      end if
      call cursor_elem(c, i, q, err)
      if (err /= CAPNP_OK) return
      call capnp_set_u8 (q, off, v, err, default)
   end subroutine capnp_cursor_set_u8

   !> Field off of element i, as capnp_get_u16 reads it.
   function capnp_cursor_get_u16 (c, i, off, err, default) result(v)
      type(capnp_struct_cursor_t), intent(in) :: c
      integer(int64), intent(in) :: i, off
      integer, intent(out) :: err
      integer(int32), intent(in), optional :: default
      integer(int32) :: v, d
      integer(int16) :: w
      type(capnp_message_t), pointer :: m
      type(capnp_ptr_t) :: q
      integer(int64) :: at
      integer :: arm
      logical :: hit
      integer(int16), pointer :: wv
            arm = view_none
      if (c%arm /= view_none .and. i >= 0_int64 .and. i < c%n) then
         m => c%h%msg
         if (c%h%live_gen == m%live_gen .and. m%is_builder) then
            if (off < 0_int64 .or. off > c%dbytes - 2_int64) then
               arm = cursor_field
            else if (iand(off, 1_int64) == 0_int64) then
               at = c%h%off + i*c%stride + off
               if (c%arm == view_bump) then
                        hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 1) then
         if (m%bump_gen /= 0_int64 .and. m%fix_a(1)%bump_at == m%bump_gen) then
            if (m%arena_slot == 1 .and. allocated(m%arena_a)) then
               hit = m%bump_len <= m%bump_cap .and. c%lim <= m%bump_len
            end if
         end if
      end if
                  if (hit) arm = view_bump
               else
                        hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 2) then
         if (m%fix_a(2)%pool_at < 0_int64 .and. allocated(m%fix_a(2)%loose)) then
            hit = c%lim <= m%fix_a(2)%len
         end if
      end if
                  if (hit) arm = view_loose
               end if
            end if
         end if
      end if
      if (arm /= view_none) then
         err = CAPNP_OK
         d = 0_int32
         if (present(default)) d = default
         v = d
         if (arm == view_bump) then
            call c_f_pointer(c_loc(m%arena_a(at)), wv)
            w = wv
            v = ieor(iand(int(w, int32), 65535_int32), d)
         else if (arm == view_loose) then
            call c_f_pointer(c_loc(m%fix_a(2)%loose(at)), wv)
            w = wv
            v = ieor(iand(int(w, int32), 65535_int32), d)
         end if
         return
      end if
      call cursor_elem(c, i, q, err)
      v = capnp_get_u16 (q, off, default)
   end function capnp_cursor_get_u16

   !> Store field off of element i, as capnp_set_u16 stores it.
   subroutine capnp_cursor_set_u16 (c, i, off, v, err, default)
      type(capnp_struct_cursor_t), intent(in) :: c
      integer(int64), intent(in) :: i, off
      integer(int32), intent(in) :: v
      integer, intent(out) :: err
      integer(int32), intent(in), optional :: default
      integer(int32) :: d, x
      integer(int16) :: w
      integer(int64) :: u
      type(capnp_message_t), pointer :: m
      type(capnp_ptr_t) :: q
      integer(int64) :: at
      integer :: arm
      logical :: hit
      integer(int16), pointer :: wv
            arm = view_none
      if (c%arm /= view_none .and. i >= 0_int64 .and. i < c%n) then
         m => c%h%msg
         if (c%h%live_gen == m%live_gen .and. m%is_builder) then
            if (off < 0_int64 .or. off > c%dbytes - 2_int64) then
               arm = cursor_field
            else if (iand(off, 1_int64) == 0_int64) then
               at = c%h%off + i*c%stride + off
               if (c%arm == view_bump) then
                        hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 1) then
         if (m%bump_gen /= 0_int64 .and. m%fix_a(1)%bump_at == m%bump_gen) then
            if (m%arena_slot == 1 .and. allocated(m%arena_a)) then
               hit = m%bump_len <= m%bump_cap .and. c%lim <= m%bump_len
            end if
         end if
      end if
                  if (hit) arm = view_bump
               else
                        hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 2) then
         if (m%fix_a(2)%pool_at < 0_int64 .and. allocated(m%fix_a(2)%loose)) then
            hit = c%lim <= m%fix_a(2)%len
         end if
      end if
                  if (hit) arm = view_loose
               end if
            end if
         end if
      end if
      if (arm /= view_none) then
         err = CAPNP_OK
         d = 0_int32
         if (present(default)) d = default
         x = iand(ieor(v, d), 65535_int32)
         u = int(x, int64)
         if (u > 32767_int64) u = u - 65536_int64
         w = int(u, int16)
         if (arm == view_bump) then
            call c_f_pointer(c_loc(m%arena_a(at)), wv)
            wv = w
         else if (arm == view_loose) then
            call c_f_pointer(c_loc(m%fix_a(2)%loose(at)), wv)
            wv = w
         else
            err = CAPNP_ERR_BOUNDS
         end if
         return
      end if
      call cursor_elem(c, i, q, err)
      if (err /= CAPNP_OK) return
      call capnp_set_u16 (q, off, v, err, default)
   end subroutine capnp_cursor_set_u16

   !> Field off of element i, as capnp_get_u32 reads it.
   function capnp_cursor_get_u32 (c, i, off, err, default) result(v)
      type(capnp_struct_cursor_t), intent(in) :: c
      integer(int64), intent(in) :: i, off
      integer, intent(out) :: err
      integer(int64), intent(in), optional :: default
      integer(int64) :: v, d
      integer(int32) :: w
      type(capnp_message_t), pointer :: m
      type(capnp_ptr_t) :: q
      integer(int64) :: at
      integer :: arm
      logical :: hit
      integer(int32), pointer :: wv
            arm = view_none
      if (c%arm /= view_none .and. i >= 0_int64 .and. i < c%n) then
         m => c%h%msg
         if (c%h%live_gen == m%live_gen .and. m%is_builder) then
            if (off < 0_int64 .or. off > c%dbytes - 4_int64) then
               arm = cursor_field
            else if (iand(off, 3_int64) == 0_int64) then
               at = c%h%off + i*c%stride + off
               if (c%arm == view_bump) then
                        hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 1) then
         if (m%bump_gen /= 0_int64 .and. m%fix_a(1)%bump_at == m%bump_gen) then
            if (m%arena_slot == 1 .and. allocated(m%arena_a)) then
               hit = m%bump_len <= m%bump_cap .and. c%lim <= m%bump_len
            end if
         end if
      end if
                  if (hit) arm = view_bump
               else
                        hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 2) then
         if (m%fix_a(2)%pool_at < 0_int64 .and. allocated(m%fix_a(2)%loose)) then
            hit = c%lim <= m%fix_a(2)%len
         end if
      end if
                  if (hit) arm = view_loose
               end if
            end if
         end if
      end if
      if (arm /= view_none) then
         err = CAPNP_OK
         d = 0_int64
         if (present(default)) d = default
         v = d
         if (arm == view_bump) then
            call c_f_pointer(c_loc(m%arena_a(at)), wv)
            w = wv
            v = ieor(iand(int(w, int64), 4294967295_int64), d)
         else if (arm == view_loose) then
            call c_f_pointer(c_loc(m%fix_a(2)%loose(at)), wv)
            w = wv
            v = ieor(iand(int(w, int64), 4294967295_int64), d)
         end if
         return
      end if
      call cursor_elem(c, i, q, err)
      v = capnp_get_u32 (q, off, default)
   end function capnp_cursor_get_u32

   !> Store field off of element i, as capnp_set_u32 stores it.
   subroutine capnp_cursor_set_u32 (c, i, off, v, err, default)
      type(capnp_struct_cursor_t), intent(in) :: c
      integer(int64), intent(in) :: i, off
      integer(int64), intent(in) :: v
      integer, intent(out) :: err
      integer(int64), intent(in), optional :: default
      integer(int64) :: d, x
      integer(int32) :: w
      integer(int64) :: u
      type(capnp_message_t), pointer :: m
      type(capnp_ptr_t) :: q
      integer(int64) :: at
      integer :: arm
      logical :: hit
      integer(int32), pointer :: wv
            arm = view_none
      if (c%arm /= view_none .and. i >= 0_int64 .and. i < c%n) then
         m => c%h%msg
         if (c%h%live_gen == m%live_gen .and. m%is_builder) then
            if (off < 0_int64 .or. off > c%dbytes - 4_int64) then
               arm = cursor_field
            else if (iand(off, 3_int64) == 0_int64) then
               at = c%h%off + i*c%stride + off
               if (c%arm == view_bump) then
                        hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 1) then
         if (m%bump_gen /= 0_int64 .and. m%fix_a(1)%bump_at == m%bump_gen) then
            if (m%arena_slot == 1 .and. allocated(m%arena_a)) then
               hit = m%bump_len <= m%bump_cap .and. c%lim <= m%bump_len
            end if
         end if
      end if
                  if (hit) arm = view_bump
               else
                        hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 2) then
         if (m%fix_a(2)%pool_at < 0_int64 .and. allocated(m%fix_a(2)%loose)) then
            hit = c%lim <= m%fix_a(2)%len
         end if
      end if
                  if (hit) arm = view_loose
               end if
            end if
         end if
      end if
      if (arm /= view_none) then
         err = CAPNP_OK
         d = 0_int64
         if (present(default)) d = default
         x = iand(ieor(v, d), 4294967295_int64)
         u = int(x, int64)
         if (u > 2147483647_int64) u = u - 4294967296_int64
         w = int(u, int32)
         if (arm == view_bump) then
            call c_f_pointer(c_loc(m%arena_a(at)), wv)
            wv = w
         else if (arm == view_loose) then
            call c_f_pointer(c_loc(m%fix_a(2)%loose(at)), wv)
            wv = w
         else
            err = CAPNP_ERR_BOUNDS
         end if
         return
      end if
      call cursor_elem(c, i, q, err)
      if (err /= CAPNP_OK) return
      call capnp_set_u32 (q, off, v, err, default)
   end subroutine capnp_cursor_set_u32

   !> Field off of element i, as capnp_get_f32 reads it.
   function capnp_cursor_get_f32 (c, i, off, err, default) result(x)
      type(capnp_struct_cursor_t), intent(in) :: c
      integer(int64), intent(in) :: i, off
      integer, intent(out) :: err
      real(real32), intent(in), optional :: default
      real(real32) :: x
      integer(int32) :: d
      type(capnp_message_t), pointer :: m
      type(capnp_ptr_t) :: q
      integer(int64) :: at
      integer :: arm
      logical :: hit
      integer(int32), pointer :: wv
            arm = view_none
      if (c%arm /= view_none .and. i >= 0_int64 .and. i < c%n) then
         m => c%h%msg
         if (c%h%live_gen == m%live_gen .and. m%is_builder) then
            if (off < 0_int64 .or. off > c%dbytes - 4_int64) then
               arm = cursor_field
            else if (iand(off, 3_int64) == 0_int64) then
               at = c%h%off + i*c%stride + off
               if (c%arm == view_bump) then
                        hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 1) then
         if (m%bump_gen /= 0_int64 .and. m%fix_a(1)%bump_at == m%bump_gen) then
            if (m%arena_slot == 1 .and. allocated(m%arena_a)) then
               hit = m%bump_len <= m%bump_cap .and. c%lim <= m%bump_len
            end if
         end if
      end if
                  if (hit) arm = view_bump
               else
                        hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 2) then
         if (m%fix_a(2)%pool_at < 0_int64 .and. allocated(m%fix_a(2)%loose)) then
            hit = c%lim <= m%fix_a(2)%len
         end if
      end if
                  if (hit) arm = view_loose
               end if
            end if
         end if
      end if
      if (arm /= view_none) then
         err = CAPNP_OK
         d = 0_int32
         if (present(default)) d = cp_f32_bits(default)
         if (arm == view_bump) then
            call c_f_pointer(c_loc(m%arena_a(at)), wv)
            x = cp_bits_f32 (ieor(wv, d))
         else if (arm == view_loose) then
            call c_f_pointer(c_loc(m%fix_a(2)%loose(at)), wv)
            x = cp_bits_f32 (ieor(wv, d))
         else
            x = cp_bits_f32 (d)
         end if
         return
      end if
      call cursor_elem(c, i, q, err)
      x = capnp_get_f32 (q, off, default)
   end function capnp_cursor_get_f32

   !> Store field off of element i, as capnp_set_f32 stores it.
   subroutine capnp_cursor_set_f32 (c, i, off, x, err, default)
      type(capnp_struct_cursor_t), intent(in) :: c
      integer(int64), intent(in) :: i, off
      real(real32), intent(in) :: x
      integer, intent(out) :: err
      real(real32), intent(in), optional :: default
      integer(int32) :: d
      type(capnp_message_t), pointer :: m
      type(capnp_ptr_t) :: q
      integer(int64) :: at
      integer :: arm
      logical :: hit
      integer(int32), pointer :: wv
            arm = view_none
      if (c%arm /= view_none .and. i >= 0_int64 .and. i < c%n) then
         m => c%h%msg
         if (c%h%live_gen == m%live_gen .and. m%is_builder) then
            if (off < 0_int64 .or. off > c%dbytes - 4_int64) then
               arm = cursor_field
            else if (iand(off, 3_int64) == 0_int64) then
               at = c%h%off + i*c%stride + off
               if (c%arm == view_bump) then
                        hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 1) then
         if (m%bump_gen /= 0_int64 .and. m%fix_a(1)%bump_at == m%bump_gen) then
            if (m%arena_slot == 1 .and. allocated(m%arena_a)) then
               hit = m%bump_len <= m%bump_cap .and. c%lim <= m%bump_len
            end if
         end if
      end if
                  if (hit) arm = view_bump
               else
                        hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 2) then
         if (m%fix_a(2)%pool_at < 0_int64 .and. allocated(m%fix_a(2)%loose)) then
            hit = c%lim <= m%fix_a(2)%len
         end if
      end if
                  if (hit) arm = view_loose
               end if
            end if
         end if
      end if
      if (arm /= view_none) then
         err = CAPNP_OK
         d = 0_int32
         if (present(default)) d = cp_f32_bits(default)
         if (arm == view_bump) then
            call c_f_pointer(c_loc(m%arena_a(at)), wv)
            wv = ieor(cp_f32_bits(x), d)
         else if (arm == view_loose) then
            call c_f_pointer(c_loc(m%fix_a(2)%loose(at)), wv)
            wv = ieor(cp_f32_bits(x), d)
         else
            err = CAPNP_ERR_BOUNDS
         end if
         return
      end if
      call cursor_elem(c, i, q, err)
      if (err /= CAPNP_OK) return
      call capnp_set_f32 (q, off, x, err, default)
   end subroutine capnp_cursor_set_f32

   !> Field off of element i, as capnp_get_f64 reads it.
   function capnp_cursor_get_f64 (c, i, off, err, default) result(x)
      type(capnp_struct_cursor_t), intent(in) :: c
      integer(int64), intent(in) :: i, off
      integer, intent(out) :: err
      real(real64), intent(in), optional :: default
      real(real64) :: x
      integer(int64) :: d
      type(capnp_message_t), pointer :: m
      type(capnp_ptr_t) :: q
      integer(int64) :: at
      integer :: arm
      logical :: hit
      integer(int64), pointer :: wv
            arm = view_none
      if (c%arm /= view_none .and. i >= 0_int64 .and. i < c%n) then
         m => c%h%msg
         if (c%h%live_gen == m%live_gen .and. m%is_builder) then
            if (off < 0_int64 .or. off > c%dbytes - 8_int64) then
               arm = cursor_field
            else if (iand(off, 7_int64) == 0_int64) then
               at = c%h%off + i*c%stride + off
               if (c%arm == view_bump) then
                        hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 1) then
         if (m%bump_gen /= 0_int64 .and. m%fix_a(1)%bump_at == m%bump_gen) then
            if (m%arena_slot == 1 .and. allocated(m%arena_a)) then
               hit = m%bump_len <= m%bump_cap .and. c%lim <= m%bump_len
            end if
         end if
      end if
                  if (hit) arm = view_bump
               else
                        hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 2) then
         if (m%fix_a(2)%pool_at < 0_int64 .and. allocated(m%fix_a(2)%loose)) then
            hit = c%lim <= m%fix_a(2)%len
         end if
      end if
                  if (hit) arm = view_loose
               end if
            end if
         end if
      end if
      if (arm /= view_none) then
         err = CAPNP_OK
         d = 0_int64
         if (present(default)) d = cp_f64_bits(default)
         if (arm == view_bump) then
            call c_f_pointer(c_loc(m%arena_a(at)), wv)
            x = cp_bits_f64 (ieor(wv, d))
         else if (arm == view_loose) then
            call c_f_pointer(c_loc(m%fix_a(2)%loose(at)), wv)
            x = cp_bits_f64 (ieor(wv, d))
         else
            x = cp_bits_f64 (d)
         end if
         return
      end if
      call cursor_elem(c, i, q, err)
      x = capnp_get_f64 (q, off, default)
   end function capnp_cursor_get_f64

   !> Store field off of element i, as capnp_set_f64 stores it.
   subroutine capnp_cursor_set_f64 (c, i, off, x, err, default)
      type(capnp_struct_cursor_t), intent(in) :: c
      integer(int64), intent(in) :: i, off
      real(real64), intent(in) :: x
      integer, intent(out) :: err
      real(real64), intent(in), optional :: default
      integer(int64) :: d
      type(capnp_message_t), pointer :: m
      type(capnp_ptr_t) :: q
      integer(int64) :: at
      integer :: arm
      logical :: hit
      integer(int64), pointer :: wv
            arm = view_none
      if (c%arm /= view_none .and. i >= 0_int64 .and. i < c%n) then
         m => c%h%msg
         if (c%h%live_gen == m%live_gen .and. m%is_builder) then
            if (off < 0_int64 .or. off > c%dbytes - 8_int64) then
               arm = cursor_field
            else if (iand(off, 7_int64) == 0_int64) then
               at = c%h%off + i*c%stride + off
               if (c%arm == view_bump) then
                        hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 1) then
         if (m%bump_gen /= 0_int64 .and. m%fix_a(1)%bump_at == m%bump_gen) then
            if (m%arena_slot == 1 .and. allocated(m%arena_a)) then
               hit = m%bump_len <= m%bump_cap .and. c%lim <= m%bump_len
            end if
         end if
      end if
                  if (hit) arm = view_bump
               else
                        hit = .false.
      if (m%table_slot == 3 .and. m%nsegs >= 2) then
         if (m%fix_a(2)%pool_at < 0_int64 .and. allocated(m%fix_a(2)%loose)) then
            hit = c%lim <= m%fix_a(2)%len
         end if
      end if
                  if (hit) arm = view_loose
               end if
            end if
         end if
      end if
      if (arm /= view_none) then
         err = CAPNP_OK
         d = 0_int64
         if (present(default)) d = cp_f64_bits(default)
         if (arm == view_bump) then
            call c_f_pointer(c_loc(m%arena_a(at)), wv)
            wv = ieor(cp_f64_bits(x), d)
         else if (arm == view_loose) then
            call c_f_pointer(c_loc(m%fix_a(2)%loose(at)), wv)
            wv = ieor(cp_f64_bits(x), d)
         else
            err = CAPNP_ERR_BOUNDS
         end if
         return
      end if
      call cursor_elem(c, i, q, err)
      if (err /= CAPNP_OK) return
      call capnp_set_f64 (q, off, x, err, default)
   end subroutine capnp_cursor_set_f64

   !> Field off of element i, as capnp_get_u64 reads it.
   function capnp_cursor_get_u64(c, i, off, err, default) result(v)
      type(capnp_struct_cursor_t), intent(in) :: c
      integer(int64), intent(in) :: i, off
      integer, intent(out) :: err
      integer(int64), intent(in), optional :: default
      integer(int64) :: v
      v = capnp_cursor_get_i64(c, i, off, err, default)
   end function capnp_cursor_get_u64

   !> Store field off of element i, as capnp_set_u64 stores it.
   subroutine capnp_cursor_set_u64(c, i, off, v, err, default)
      type(capnp_struct_cursor_t), intent(in) :: c
      integer(int64), intent(in) :: i, off
      integer(int64), intent(in) :: v
      integer, intent(out) :: err
      integer(int64), intent(in), optional :: default
      call capnp_cursor_set_i64(c, i, off, v, err, default)
   end subroutine capnp_cursor_set_u64

   !> Bit bit_off of element i, as capnp_get_bool reads it.
   function capnp_cursor_get_bool(c, i, bit_off, err, default) result(v)
      type(capnp_struct_cursor_t), intent(in) :: c
      integer(int64), intent(in) :: i, bit_off
      integer, intent(out) :: err
      logical, intent(in), optional :: default
      logical :: v
      type(capnp_ptr_t) :: q
      call cursor_elem(c, i, q, err)
      v = capnp_get_bool(q, bit_off, default)
   end function capnp_cursor_get_bool

   !> Store bit bit_off of element i, as capnp_set_bool stores it.
   subroutine capnp_cursor_set_bool(c, i, bit_off, v, err, default)
      type(capnp_struct_cursor_t), intent(in) :: c
      integer(int64), intent(in) :: i, bit_off
      logical, intent(in) :: v
      integer, intent(out) :: err
      logical, intent(in), optional :: default
      type(capnp_ptr_t) :: q
      call cursor_elem(c, i, q, err)
      if (err /= CAPNP_OK) return
      call capnp_set_bool(q, bit_off, v, err, default)
   end subroutine capnp_cursor_set_bool

   !> The checked element for the cursor calls. A failed element leaves q
   !> a null handle, so a getter returns its default.
   subroutine cursor_elem(c, i, q, err)
      type(capnp_struct_cursor_t), intent(in) :: c
      integer(int64), intent(in) :: i
      type(capnp_ptr_t), intent(out) :: q
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      q = capnp_cursor_struct(c, i, err)
      if (err /= CAPNP_OK) q = r
   end subroutine cursor_elem

   ! ------------------------------------------------------------------
   ! Bools: struct field offsets count in bits; bit lists likewise.
   ! ------------------------------------------------------------------

   recursive function capnp_get_bool(p, bit_off, default) result(v)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: bit_off
      logical, intent(in), optional :: default
      logical :: v, d
      integer(int64) :: byte
      integer :: bit
      if (p%esize == unread_esize) then
         v = capnp_get_bool(opened(p), bit_off, default)
         return
      end if
      d = .false.
      if (present(default)) d = default
      v = d
      if (p%kind /= CAPNP_PK_STRUCT .or. .not. associated(p%msg)) return
      if (bit_off < 0_int64 .or. bit_off >= data_bits(p)) return
      byte = p%off + bit_off/8_int64
      bit = int(mod(bit_off, 8_int64))
      call capnp_message_table(p%msg, capnp__s1)
      if (.not. associated(capnp__s1)) return
      if (p%seg < 1 .or. p%seg > p%msg%nsegs .or. p%seg > size(capnp__s1)) return
      call capnp_seg_view(capnp__s1(p%seg), capnp__sb1, p%msg)
      if (.not. associated(capnp__sb1)) return
      if (byte < 0_int64 .or. byte >= size(capnp__sb1, kind=int64)) return
      v = btest(capnp__sb1(byte), bit) .neqv. d
   end function capnp_get_bool

   recursive subroutine capnp_set_bool(p, bit_off, v, err, default)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: bit_off
      logical, intent(in) :: v
      integer, intent(out) :: err
      logical, intent(in), optional :: default
      logical :: d, w
      integer(int64) :: byte
      integer :: bit
      if (p%esize == unread_esize) then
         if (stale_handle(p)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         call capnp_set_bool(opened(p), bit_off, v, err, default)
         return
      end if
      err = CAPNP_OK
      if (p%frozen) then
         err = CAPNP_ERR_ARG
         return
      end if
      d = .false.
      if (present(default)) d = default
      if (p%kind /= CAPNP_PK_STRUCT .or. .not. associated(p%msg)) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (p%live_gen /= p%msg%live_gen) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (bit_off < 0_int64 .or. bit_off >= data_bits(p)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      byte = p%off + bit_off/8_int64
      bit = int(mod(bit_off, 8_int64))
      w = v .neqv. d
      call store_live(p, err)
      if (err /= CAPNP_OK) return
      call capnp_message_table(p%msg, capnp__s1)
      if (.not. associated(capnp__s1)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (p%seg < 1 .or. p%seg > p%msg%nsegs .or. p%seg > size(capnp__s1)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      call capnp_seg_view(capnp__s1(p%seg), capnp__sb1, p%msg)
      if (.not. associated(capnp__sb1)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (w) then
         capnp__sb1(byte) = ibset(capnp__sb1(byte), bit)
      else
         capnp__sb1(byte) = ibclr(capnp__sb1(byte), bit)
      end if
   end subroutine capnp_set_bool

   recursive function capnp_list_get_bool(p, i, err) result(v)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: i
      integer, intent(out) :: err
      logical :: v
      integer(int64) :: byte
      if (p%esize == unread_esize) then
         v = capnp_list_get_bool(opened(p), i, err)
         return
      end if
      err = CAPNP_OK
      v = .false.
      if (p%kind /= CAPNP_PK_LIST .or. .not. associated(p%msg)) then
         err = CAPNP_ERR_KIND
         return
      end if
      ! Bool lists ignore the element stride and read packed bits. A byte
      ! or wider data list is accepted; a composite list is not.
      if (p%esize /= CAPNP_SZ_BIT .and. wider_data_step(p%esize) == 0) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (i < 0_int64 .or. i >= p%nelem) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      byte = p%off + i/8_int64
      call capnp_message_table(p%msg, capnp__s1)
      if (.not. associated(capnp__s1)) return
      if (p%seg < 1 .or. p%seg > p%msg%nsegs .or. p%seg > size(capnp__s1)) return
      call capnp_seg_view(capnp__s1(p%seg), capnp__sb1, p%msg)
      if (.not. associated(capnp__sb1)) return
      if (byte < 0_int64 .or. byte >= size(capnp__sb1, kind=int64)) return
      v = btest(capnp__sb1(byte), int(mod(i, 8_int64)))
   end function capnp_list_get_bool

   recursive subroutine capnp_list_set_bool(p, i, v, err)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: i
      logical, intent(in) :: v
      integer, intent(out) :: err
      integer(int64) :: byte
      if (p%esize == unread_esize) then
         if (stale_handle(p)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         call capnp_list_set_bool(opened(p), i, v, err)
         return
      end if
      if (stale_handle(p)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      err = CAPNP_OK
      if (p%frozen) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (p%kind /= CAPNP_PK_LIST .or. p%esize /= CAPNP_SZ_BIT .or. &
          .not. associated(p%msg)) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (i < 0_int64 .or. i >= p%nelem) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      call store_live(p, err)
      if (err /= CAPNP_OK) return
      byte = p%off + i/8_int64
      call capnp_message_table(p%msg, capnp__s1)
      if (.not. associated(capnp__s1)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (p%seg < 1 .or. p%seg > p%msg%nsegs .or. p%seg > size(capnp__s1)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      call capnp_seg_view(capnp__s1(p%seg), capnp__sb1, p%msg)
      if (.not. associated(capnp__sb1)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (v) then
         capnp__sb1(byte) = ibset(capnp__sb1(byte), int(mod(i, 8_int64)))
      else
         capnp__sb1(byte) = ibclr(capnp__sb1(byte), int(mod(i, 8_int64)))
      end if
   end subroutine capnp_list_set_bool

   ! ------------------------------------------------------------------
   ! Text and Data. Text is a byte list whose count includes a trailing
   ! NUL; Data is a bare byte list.
   ! ------------------------------------------------------------------

   !> Text bytes include a trailing NUL. A missing NUL is malformed.
   function text_has_nul(q) result(ok)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: q
      logical :: ok
      integer(int64) :: last
      ok = .false.
      if (.not. associated(q%msg)) return
      if (q%nelem < 1_int64) return
      last = q%off + q%nelem - 1_int64
      capnp__sb1 => slice_bytes(q)
      if (.not. associated(capnp__sb1)) return
      ok = cp_u8(capnp__sb1(last)) == 0
   end function text_has_nul

   !> Text at pointer field i of p. Missing/null yields an empty string with
   !> err = CAPNP_OK, matching default-text-is-empty semantics.
   !> A byte list whose last byte is not NUL is malformed text.
   subroutine capnp_get_text(p, i, str, err)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: i
      character(len=:), allocatable, target, intent(out) :: str
      integer, intent(out) :: err
      type(capnp_ptr_t) :: q
      integer(int64) :: n
      integer :: stat
      allocate (character(len=0) :: str, stat=stat)
      if (stat /= 0 .or. .not. allocated(str)) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      ! readTextPointer (layout.c++:2445) follows the pad and does not
      ! check nestingLimit. A struct at limit 1 still yields its text.
      q = getp_impl(p, i, err, charged=.true., blob=.true.)
      if (err /= CAPNP_OK .or. q%kind == CAPNP_PK_NULL) return
      if (q%kind /= CAPNP_PK_LIST .or. q%esize /= CAPNP_SZ_BYTE .or. q%nelem < 1_int64) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (.not. text_has_nul(q)) then
         err = CAPNP_ERR_KIND
         return
      end if
      n = q%nelem - 1_int64 ! trailing NUL
      if (n <= 0_int64) return
      ! The copy is the only further allocate. Failure leaves the empty string.
      deallocate (str)
      allocate (character(len=n) :: str, stat=stat)
      if (stat /= 0 .or. .not. allocated(str)) then
         allocate (character(len=0) :: str, stat=stat)
         err = CAPNP_ERR_ALLOC
         return
      end if
      capnp__sb1 => slice_bytes(q)
      if (.not. associated(capnp__sb1)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      call capnp_memcpy(c_loc(str), c_loc(capnp__sb1(q%off)), int(n, c_size_t))
   end subroutine capnp_get_text

   subroutine capnp_set_text(p, i, str, err)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: i
      character(len=*), intent(in), target :: str
      integer, intent(out) :: err
      type(capnp_ptr_t) :: q, host
      integer(int64) :: n
      logical :: prefer_seg
      if (p%frozen .or. .not. associated(p%msg)) then
         err = CAPNP_ERR_ARG
         return
      end if
      n = len(str, kind=int64)
      host = p
      prefer_seg = .true.
      if (p%esize == unread_esize) then
         if (stale_handle(p)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         call open_pending(p, host, err)
         if (err /= CAPNP_OK) return
         prefer_seg = .false.
      else
         call capnp_seg_live(p, err)
         if (err /= CAPNP_OK) return
         if (text_place(p, i, str, n, err)) return
         if (text_near(p, i, str, n)) then
            err = CAPNP_OK
            return
         end if
      end if
      if (.not. associated(host%msg)) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (host%frozen .or. .not. host%msg%is_builder) then
         err = CAPNP_ERR_ARG
         return
      end if
      select case (host%kind)
      case (CAPNP_PK_STRUCT)
         if (i < 0 .or. i >= host%pwords) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
      case (CAPNP_PK_LIST)
         if (host%esize /= CAPNP_SZ_PTR) then
            err = CAPNP_ERR_KIND
            return
         else if (i < 0 .or. int(i, int64) >= host%nelem) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
      case default
         err = CAPNP_ERR_KIND
         return
      end select
      call capnp_seg_live(host, err)
      if (err /= CAPNP_OK) return
      if (prefer_seg) then
         ! Reinit drops this segment and keeps the handle. A scalar store
         ! reports bounds for that id, not a far-pointer segment error.
         if (p%seg < 1 .or. p%seg > p%msg%nsegs) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         q = capnp_new_list(p%msg, CAPNP_SZ_BYTE, n + 1_int64, err, p%seg, &
                            zero=.false.)
      else
         q = capnp_new_list(p%msg, CAPNP_SZ_BYTE, n + 1_int64, err, zero=.false.)
      end if
      if (err /= CAPNP_OK) return
      if (n > 0_int64) then
         capnp__sb1 => slice_bytes(q)
         if (.not. associated(capnp__sb1)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         call capnp_memcpy(c_loc(capnp__sb1(q%off)), c_loc(str), &
                           int(n, c_size_t))
      end if
      call zero_span(q%msg, q%seg, q%off + n, &
                     list_alloc_bytes(8, n + 1_int64) - n)
      call capnp_setp(host, i, q, err)
   end subroutine capnp_set_text

   subroutine capnp_get_data(p, i, bytes, err)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: i
      integer(int8), allocatable, intent(out) :: bytes(:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: q
      integer :: stat
      allocate (bytes(0), stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      ! readDataPointer (layout.c++:2501) follows the pad and does not
      ! check nestingLimit. A struct at limit 1 still yields its data.
      q = getp_impl(p, i, err, charged=.true., blob=.true.)
      if (err /= CAPNP_OK .or. q%kind == CAPNP_PK_NULL) return
      if (q%kind /= CAPNP_PK_LIST .or. q%esize /= CAPNP_SZ_BYTE) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (q%nelem > 0_int64) then
         deallocate (bytes)
         allocate (bytes(0:q%nelem - 1), stat=stat)
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            return
         end if
         call capnp_message_table(q%msg, capnp__s1)
         call capnp_seg_view(capnp__s1(q%seg), capnp__sb1, q%msg)
         bytes = capnp__sb1(q%off:q%off + q%nelem - 1)
      end if
   end subroutine capnp_get_data

   subroutine capnp_set_data(p, i, bytes, err)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: i
      integer(int8), intent(in), target :: bytes(:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: q, host
      integer(int64) :: n
      if (p%frozen .or. .not. associated(p%msg)) then
         err = CAPNP_ERR_ARG
         return
      end if
      n = size(bytes, kind=int64)
      host = p
      if (p%esize == unread_esize) then
         if (stale_handle(p)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         call open_pending(p, host, err)
         if (err /= CAPNP_OK) return
      end if
      if (.not. associated(host%msg)) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (host%frozen .or. .not. host%msg%is_builder) then
         err = CAPNP_ERR_ARG
         return
      end if
      select case (host%kind)
      case (CAPNP_PK_STRUCT)
         if (i < 0 .or. i >= host%pwords) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
      case (CAPNP_PK_LIST)
         if (host%esize /= CAPNP_SZ_PTR) then
            err = CAPNP_ERR_KIND
            return
         else if (i < 0 .or. int(i, int64) >= host%nelem) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
      case default
         err = CAPNP_ERR_KIND
         return
      end select
      if (host%seg < 1 .or. host%seg > host%msg%nsegs) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      call capnp_seg_live(host, err)
      if (err /= CAPNP_OK) return
      q = capnp_new_list(p%msg, CAPNP_SZ_BYTE, n, err, zero=.false.)
      if (err /= CAPNP_OK) return
      if (n > 0_int64) then
         call capnp_message_table(q%msg, capnp__s1)
         call capnp_seg_view(capnp__s1(q%seg), capnp__sb1, q%msg)
         if (is_contiguous(bytes)) then
            call capnp_memcpy(c_loc(capnp__sb1(q%off)), &
                              c_loc(bytes(lbound(bytes, 1))), int(n, c_size_t))
         else
            capnp__sb1(q%off:q%off + n - 1) = bytes
         end if
      end if
      call zero_span(q%msg, q%seg, q%off + n, list_alloc_bytes(8, n) - n)
      call capnp_setp(host, i, q, err)
   end subroutine capnp_set_data

   !> Text element i of a List(Text).
   !> Normative encoding (capnproto.org/encoding.html): List(Text) is a pointer
   !> list (element size C=6); each element points at Text (byte list + NUL).
   !> Also accepts the composite upgrade view (C=7, 0 data words, 1 pointer)
   !> used when a pointer list is read as a struct list.
   recursive subroutine capnp_list_get_text(p, i, str, err)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: i
      character(len=:), allocatable, intent(out) :: str
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      str = ''
      if (p%esize == unread_esize) then
         call open_pending(p, r, err)
         if (err /= CAPNP_OK) return
         call capnp_list_get_text(r, i, str, err)
         return
      end if
      err = CAPNP_OK
      if (p%kind /= CAPNP_PK_LIST) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (p%esize == CAPNP_SZ_PTR) then
         ! C=6: element is a Text pointer; capnp_get_text on the list uses
         ! getp(list,i) then expects a byte list (see capnp_get_text).
         call capnp_get_text(p, i, str, err)
         return
      end if
      if (p%esize == CAPNP_SZ_COMPOSITE) then
         ! C=7 upgrade: element is a struct whose first pointer is Text
         ! (layout.h ListReader::getPointerElement keeps nestingLimit).
         call capnp_get_text(p, i, str, err)
         return
      end if
      err = CAPNP_ERR_KIND
   end subroutine capnp_list_get_text

   recursive subroutine capnp_list_set_text(p, i, str, err)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: i
      character(len=*), intent(in) :: str
      integer, intent(out) :: err
      type(capnp_ptr_t) :: el, r
      if (p%esize == unread_esize) then
         if (stale_handle(p)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         call open_pending(p, r, err)
         if (err /= CAPNP_OK) return
         call capnp_list_set_text(r, i, str, err)
         return
      end if
      if (stale_handle(p)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (p%frozen) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (p%kind /= CAPNP_PK_LIST) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (p%esize == CAPNP_SZ_PTR) then
         call capnp_set_text(p, i, str, err)
         return
      end if
      if (p%esize == CAPNP_SZ_COMPOSITE) then
         if (.not. associated(p%msg)) then
            err = CAPNP_ERR_ARG
            return
         end if
         if (.not. p%msg%is_builder) then
            err = CAPNP_ERR_ARG
            return
         end if
         if (p%pwords < 1) then
            err = CAPNP_ERR_KIND
            return
         end if
         el = capnp_list_get_struct(p, i, err)
         if (err /= CAPNP_OK) return
         call capnp_set_text(el, 0, str, err)
         return
      end if
      err = CAPNP_ERR_KIND
   end subroutine capnp_list_set_text

   ! ------------------------------------------------------------------
   ! u64: identical wire bytes to i64, kept for capnp-c surface parity.
   ! The int64 container carries the two's-complement bit pattern.
   ! ------------------------------------------------------------------

   function capnp_get_u64(p, off, default) result(v)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: off
      integer(int64), intent(in), optional :: default
      integer(int64) :: v
      v = capnp_get_i64(p, off, default)
   end function capnp_get_u64

   subroutine capnp_set_u64(p, off, v, err, default)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: off
      integer(int64), intent(in) :: v
      integer, intent(out) :: err
      integer(int64), intent(in), optional :: default
      call capnp_set_i64(p, off, v, err, default)
   end subroutine capnp_set_u64

   recursive subroutine capnp_list_get_all_bool(p, arr, err)
      type(capnp_ptr_t), intent(in) :: p
      logical, allocatable, intent(out) :: arr(:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      integer(int64) :: i, n
      integer :: stat
      if (p%esize == unread_esize) then
         call open_pending(p, r, err)
         if (err /= CAPNP_OK) then
            allocate (arr(0), stat=stat)
            return
         end if
         call capnp_list_get_all_bool(r, arr, err)
         return
      end if
      err = CAPNP_OK
      n = capnp_list_len(p)
      if (n < 0_int64) then
         err = CAPNP_ERR_ALLOC
         allocate (arr(0), stat=stat)
         return
      end if
      if (n > 0_int64 .and. .not. bulk_elem_ok(p, 1)) then
         err = CAPNP_ERR_KIND
         allocate (arr(0), stat=stat)
         return
      end if
      allocate (arr(0:max(n, 1_int64) - 1), stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      if (n == 0_int64) then
         deallocate (arr)
         allocate (arr(0), stat=stat)
         if (stat /= 0) err = CAPNP_ERR_ALLOC
         return
      end if
      do i = 0_int64, n - 1_int64
         arr(i) = capnp_list_get_bool(p, i, err)
         if (err /= CAPNP_OK) return
      end do
   end subroutine capnp_list_get_all_bool

   !> Whole-list bool write.
   !> size(arr) must equal the length.
   !> A length of zero returns before the kind check.
   !> A positive length copies through capnp_list_set_slice_bool.
   recursive subroutine capnp_list_set_all_bool(p, arr, err)
      type(capnp_ptr_t), intent(in) :: p
      logical, intent(in) :: arr(0:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      integer(int64) :: n
      ! The volatile local is incremented so each store stays in the procedure.
      integer, volatile :: capnp_pad
      capnp_pad = 0
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      capnp_pad = capnp_pad + 1
      if (p%esize == unread_esize) then
         if (stale_handle(p)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         call open_pending(p, r, err)
         if (err /= CAPNP_OK) return
         call capnp_list_set_all_bool(r, arr, err)
         return
      end if
      if (stale_handle(p)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      err = CAPNP_OK
      n = capnp_list_len(p)
      if (size(arr, kind=int64) /= n) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (n == 0_int64) return
      call capnp_list_set_slice_bool(p, 0_int64, n, arr, err)
   end subroutine capnp_list_set_all_bool


   !> Zero-copy view of a Text or Data field's bytes (capn_text/capn_data
   !> parity: pointer + length instead of a copy). For Text the trailing NUL
   !> is excluded. The view aliases message storage: valid only while the
   !> message lives and its segment is not grown by further allocation.
   subroutine capnp_get_data_view(p, i, view, err)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: i
      integer(int8), pointer, intent(out) :: view(:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: q
      integer(int64) :: n
      integer(int8), pointer :: bytes(:)
      view => null()
      q = getp_impl(p, i, err, charged=.true., blob=.true.)
      if (err /= CAPNP_OK .or. q%kind == CAPNP_PK_NULL) return
      if (q%kind /= CAPNP_PK_LIST .or. q%esize /= CAPNP_SZ_BYTE) then
         err = CAPNP_ERR_KIND
         return
      end if
      n = q%nelem
      bytes => slice_bytes(q)
      if (n > 0_int64 .and. associated(bytes)) &
         view(0:n - 1) => bytes(q%off:q%off + n - 1)
   end subroutine capnp_get_data_view

   !> Zero-copy view of a Text field's characters, trailing NUL excluded.
   !> Same aliasing contract as capnp_get_data_view.
   subroutine capnp_get_text_view(p, i, view, err)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: i
      integer(int8), pointer, intent(out) :: view(:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: q
      integer(int64) :: n
      integer(int8), pointer :: bytes(:)
      view => null()
      q = getp_impl(p, i, err, charged=.true., blob=.true.)
      if (err /= CAPNP_OK .or. q%kind == CAPNP_PK_NULL) return
      if (q%kind /= CAPNP_PK_LIST .or. q%esize /= CAPNP_SZ_BYTE .or. q%nelem < 1_int64) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (.not. text_has_nul(q)) then
         err = CAPNP_ERR_KIND
         return
      end if
      n = max(0_int64, q%nelem - 1_int64)
      bytes => slice_bytes(q)
      if (n > 0_int64 .and. associated(bytes)) &
         view(0:n - 1) => bytes(q%off:q%off + n - 1)
   end subroutine capnp_get_text_view

   !> Length of a Text field in characters (NUL excluded), without copying.
   function capnp_text_len(p, i, err) result(n)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: i
      integer, intent(out) :: err
      integer(int64) :: n
      type(capnp_ptr_t) :: q
      n = 0_int64
      q = getp_impl(p, i, err, charged=.true., blob=.true.)
      if (err /= CAPNP_OK .or. q%kind == CAPNP_PK_NULL) return
      if (q%kind /= CAPNP_PK_LIST .or. q%esize /= CAPNP_SZ_BYTE .or. q%nelem < 1_int64) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (.not. text_has_nul(q)) then
         err = CAPNP_ERR_KIND
         return
      end if
      n = max(0_int64, q%nelem - 1_int64)
   end function capnp_text_len

   !> Detach pointer field i from struct p, returning the object (orphan
   !> disown): the slot is zeroed, the object's storage stays put and can be
   !> re-linked with capnp_setp within the same message.
   recursive function capnp_disown(p, i, err) result(q)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: i
      integer, intent(out) :: err
      type(capnp_ptr_t) :: q, r
      integer(int64) :: slot
      if (p%esize == unread_esize) then
         call open_pending(p, r, err)
         if (err /= CAPNP_OK) then
            q = r
            return
         end if
         q = capnp_disown(r, i, err)
         return
      end if
      q = capnp_getp(p, i, err)
      if (err /= CAPNP_OK .or. q%kind == CAPNP_PK_NULL) return
      if (p%frozen .or. .not. p%msg%is_builder) then
         err = CAPNP_ERR_ARG
         q = capnp_ptr_t()
         return
      end if
      select case (p%kind)
      case (CAPNP_PK_STRUCT)
         slot = p%off + int(p%dwords, int64)*8_int64 + int(i, int64)*8_int64
      case (CAPNP_PK_LIST)
         slot = p%off + int(i, int64)*8_int64
      case default
         err = CAPNP_ERR_KIND
         return
      end select
      call capnp_message_table(p%msg, capnp__s1)
      call capnp_seg_view(capnp__s1(p%seg), capnp__sb1, p%msg)
      call cp_put_i64(capnp__sb1, slot, 0_int64)
   end function capnp_disown

   !> Inquiry getters: the handle's components are conventionally read
   !> directly (generated code does), but these keep user code free of
   !> component access where opacity is preferred.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function capnp_ptr_kind(p) result(k)
      type(capnp_ptr_t), intent(in) :: p
      integer :: k
      k = p%kind
   end function capnp_ptr_kind

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function capnp_ptr_is_null(p) result(is_null)
      type(capnp_ptr_t), intent(in) :: p
      logical :: is_null
      is_null = p%kind == CAPNP_PK_NULL
   end function capnp_ptr_is_null

   !> Element count of a list handle, 0 for anything else. Calls
   !> capnp_list_len and spends the traversal charge on an unread pointer.
   function capnp_ptr_list_len(p) result(n)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64) :: n
      n = capnp_list_len(p)
   end function capnp_ptr_list_len

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function child_past(p, depth) result(blocked)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: depth
      logical :: blocked
      if (.not. associated(p%msg)) then
         blocked = .false.
      else
         blocked = size_blocked(p%msg, depth)
      end if
   end function child_past

   !> totalSize checks nesting before the kind. walk+1 is not formed at huge(0).
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function descent_blocked(p, walk) result(blocked)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: walk
      logical :: blocked
      if (walk >= huge(0)) then
         blocked = .true.
      else
         blocked = child_past(p, walk + 1)
      end if
   end function descent_blocked


   !> totalSize (layout.c++:776) from the handle's depth. Far landing pads
   !> stay out of the returned word count. An object already in hand at
   !> depth 0 is counted. budget=.false. leaves the traversal counter
   !> unchanged. A near void list adds no words (816). A far void list
   !> still charges its landing-pad words. The walk continues in place
   !> for a struct with one nonzero pointer and for a list with one
   !> pointer slot, near or far. A second nonzero pointer in a struct, or
   !> a second slot in a list, pushes a resume frame. That frame stays
   !> while a later slot of the same struct or list is still pending. The
   !> frame stack grows without bound when the walk follows a pointer into
   !> the cycle while such a later slot is still pending, on a reader with
   !> depth huge(0) and budget=.false. A cycle entered only by that
   !> in-place step, or only as the last slot of each struct or list, loops
   !> without growing memory. That pending slot grows the frame stack on a
   !> builder with the default budget, because a builder skips the
   !> traversal charge. A reader of untrusted data should keep the default
   !> budget or a finite depth.
   function capnp_total_size(p, err, why, budget) result(words)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(out) :: err
      character(len=:), allocatable, intent(inout), optional :: why
      logical, intent(in), optional :: budget
      integer(int64) :: words
      logical :: counted, do_budget
      type(mark_t), target :: note_held
      type(mark_t), pointer :: note
      ! A scalar list, or a composite list with no pointer section, is a formula.
      note => note_held
      err = CAPNP_OK
      words = 0_int64
      counted = .false.
      do_budget = .true.
      if (present(budget)) do_budget = budget
      if (p%kind == CAPNP_PK_LIST .and. p%esize /= unread_esize) then
         select case (p%esize)
         case (CAPNP_SZ_VOID)
            counted = .true.
         case (CAPNP_SZ_BIT)
            words = (p%nelem + 63_int64)/64_int64
            counted = .true.
         case (CAPNP_SZ_BYTE)
            words = (p%nelem*8_int64 + 63_int64)/64_int64
            counted = .true.
         case (CAPNP_SZ_TWO)
            words = (p%nelem*16_int64 + 63_int64)/64_int64
            counted = .true.
         case (CAPNP_SZ_FOUR)
            words = (p%nelem*32_int64 + 63_int64)/64_int64
            counted = .true.
         case (CAPNP_SZ_EIGHT)
            words = p%nelem
            counted = .true.
         case (CAPNP_SZ_COMPOSITE)
            if (p%pwords <= 0 .or. p%nelem <= 0_int64) then
               words = 1_int64 + p%nelem*(int(p%dwords, int64) + int(p%pwords, int64))
               counted = .true.
            end if
         end select
      end if
      if (.not. counted) then
         words = size_depth(p, p%depth, err, note, budget=budget)
         ! A failed totalSize throws, so no partial word count is returned.
         if (err /= CAPNP_OK) then
            words = 0_int64
            if (present(why)) call write_why(err, note, 0, why)
            return
         end if
      end if
      ! StructReader::totalSize (layout.c++:2986) and ListReader::totalSize
      ! (3234) unread result.wordCount. PointerReader::targetSize (2758)
      ! does not, and capnp_target_size does not. budget=.false. neither
      ! charges nor unreads, so the counter stays at the value it had.
      if (do_budget .and. associated(p%msg)) call refund_words(p%msg, words)
   end function capnp_total_size

   !> The root word as an unread pointer. totalSize and copyPointer read it.
   function root_word(msg) result(p)
      type(capnp_message_t), intent(inout), target :: msg
      type(capnp_ptr_t) :: p
      p = capnp_ptr_t()
      p%msg => msg
      p%live_gen = msg%live_gen
      p%seg = 1
      p%off = 0_int64
      p%depth = 0
      p%esize = unread_esize
   end function root_word

   !> getRoot then totalSize (layout.c++:776). The root pointer is charged,
   !> then nesting is checked before followFars and before the kind switch.
   !> A near void list adds no words and charges zero words. A single-far
   !> void list charges the one-word landing pad. A double-far void list
   !> charges the two-word landing pad. The returned count is zero, so the
   !> pad words stay spent.
   function capnp_target_size(msg, err, why) result(words)
      type(capnp_message_t), intent(inout), target :: msg
      integer, intent(out) :: err
      character(len=:), allocatable, intent(inout), optional :: why
      integer(int64) :: words
      type(capnp_ptr_t) :: p
      type(mark_t), target :: note_held
      type(mark_t), pointer :: note
      note => note_held
      err = CAPNP_OK
      words = 0_int64
      if (.not. root_located(msg, err, note)) then
         if (present(why) .and. err /= CAPNP_OK) call write_why(err, note, 0, why)
         return
      end if
      p = root_word(msg)
      words = size_depth(p, 0, err, note)
      if (err /= CAPNP_OK) words = 0_int64
      if (present(why) .and. err /= CAPNP_OK) call write_why(err, note, 0, why)
   end function capnp_target_size

   !> totalSize of the object in hand. A one-pointer struct is followed
   !> in place. Pointer targets sit one level under the list.
   function size_depth(p, depth, err, note, budget) result(words)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: depth
      integer, intent(out) :: err
      type(mark_t), pointer, optional :: note
      logical, intent(in), optional :: budget
      type(capnp_ptr_t) :: cur, nxt
      integer :: sb
      integer(int64) :: words
      err = CAPNP_OK
      words = 0_int64
      cur = p
      do
         if (cur%esize /= unread_esize) exit
         call open_pending(cur, nxt, err, charged=.false., note=note, budget=budget, size_text=.true.)
         if (err /= CAPNP_OK) return
         cur = nxt
      end do
      if (cur%kind == CAPNP_PK_NULL) return
      ! totalSize checks nestingLimit before the kind switch. A capability
      ! has no body, so the check is this call. PointerReader::targetSize
      ! passes the handle's nestingLimit through unchanged.
      if (cur%kind == CAPNP_PK_CAP) then
         if (associated(cur%msg)) then
            if (pointer_nest_blocked(cur%msg, depth)) then
               err = CAPNP_ERR_DEPTH
            end if
         end if
         return
      end if
      if (associated(cur%msg)) then
         if (size_blocked(cur%msg, depth)) then
            err = CAPNP_ERR_DEPTH
            return
         end if
      end if
      if (cur%kind == CAPNP_PK_STRUCT) then
         if (cur%pwords <= 0) then
            words = int(cur%dwords, int64) + int(cur%pwords, int64)
            return
         end if
      else if (cur%kind == CAPNP_PK_LIST) then
         if (cur%esize == CAPNP_SZ_COMPOSITE) then
            if (cur%pwords <= 0 .or. cur%nelem <= 0_int64) then
               words = 1_int64 + cur%nelem*(int(cur%dwords, int64) + int(cur%pwords, int64))
               return
            end if
         else if (cur%esize /= CAPNP_SZ_PTR) then
            sb = capnp_list_step_bits(cur%esize)
            if (sb < 0) then
               err = CAPNP_ERR_KIND
               return
            end if
            words = (cur%nelem*int(sb, int64) + 63_int64)/64_int64
            return
         else if (cur%nelem <= 0_int64) then
            return
         end if
      else
         return
      end if
      ! Objects through fast_depth stay on the recursive path. The walk
      ! starts only once a pointer is already past fast_depth.
      if (depth < fast_depth) then
         words = size_fast(cur, depth, err, note, budget)
      else
         words = size_walk(cur, depth, err, note, budget)
      end if
   end function size_depth

   !> totalSize for a pointer that is already in hand and within fast_depth.
   !> A chain past fast_depth continues on the iterative walk.
   recursive function size_fast(p, depth, err, note, budget) result(words)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: depth
      integer, intent(out) :: err
      type(mark_t), pointer, optional :: note
      logical, intent(in), optional :: budget
      type(capnp_ptr_t) :: elem
      integer :: sb, j
      integer(int64) :: words, i
      err = CAPNP_OK
      words = 0_int64
      if (depth >= fast_depth) then
         words = size_walk(p, depth, err, note, budget)
         return
      end if
      if (p%kind == CAPNP_PK_NULL) return
      if (p%kind == CAPNP_PK_CAP) then
         if (associated(p%msg)) then
            if (pointer_nest_blocked(p%msg, depth)) then
               err = CAPNP_ERR_DEPTH
            end if
         end if
         return
      end if
      if (associated(p%msg)) then
         if (size_blocked(p%msg, depth)) then
            err = CAPNP_ERR_DEPTH
            return
         end if
      end if
      if (p%kind == CAPNP_PK_STRUCT) then
         if (.not. associated(p%msg)) then
            words = int(p%dwords, int64) + int(p%pwords, int64)
            return
         end if
         call size_struct_rec(p%msg, p%seg, p%off, p%dwords, p%pwords, depth, &
                              words, err, note, budget, add_body=.true.)
         else if (p%kind == CAPNP_PK_LIST) then
         if (p%esize == CAPNP_SZ_COMPOSITE) then
            words = 1_int64 + p%nelem*(int(p%dwords, int64) + int(p%pwords, int64))
            if (p%pwords <= 0 .or. p%nelem <= 0_int64) return
            do i = 0_int64, p%nelem - 1_int64
               elem = capnp_ptr_t()
               if (associated(p%msg)) then
                  elem%msg => p%msg
                  elem%live_gen = p%live_gen
               end if
               elem%kind = CAPNP_PK_STRUCT
               elem%seg = p%seg
               elem%dwords = p%dwords
               elem%pwords = p%pwords
               elem%depth = p%depth
               elem%off = p%off + i*int(p%dwords + p%pwords, int64)*8_int64
               if (.not. associated(elem%msg)) cycle
               call size_struct_rec(elem%msg, elem%seg, elem%off, elem%dwords, &
                                    elem%pwords, depth, words, err, note, budget, &
                                    add_body=.false.)
               if (err /= CAPNP_OK) then
                  return
               end if
            end do
         else if (p%esize == CAPNP_SZ_PTR) then
            words = p%nelem
            if (p%nelem <= 0_int64) return
            do j = 0, int(p%nelem) - 1
               call size_one(p, j, depth, words, err, note, budget)
               if (err /= CAPNP_OK) return
            end do
         else
            sb = capnp_list_step_bits(p%esize)
            if (sb < 0) then
               err = CAPNP_ERR_KIND
               return
            end if
            words = (p%nelem*int(sb, int64) + 63_int64)/64_int64
         end if
      end if
   end function size_fast

   !> Count a struct that is already in hand, then its children.
   !> add_body is false when the caller already counted the body, as a
   !> composite list does. A near struct recurses here. A near scalar list
   !> is counted here. A single-far struct recurses after size_far_plain.
   !> A double-far struct recurses after size_dfar_plain when it has
   !> pointers. Any other word goes through size_one.
   recursive subroutine size_struct_rec(msg, seg, off, dw, pw, depth, words, &
                                        err, note, budget, add_body)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_message_t), intent(inout), target :: msg
      integer, intent(in) :: seg, dw, pw, depth
      integer(int64), intent(in) :: off
      integer(int64), intent(inout) :: words
      integer, intent(out) :: err
      type(mark_t), pointer, optional :: note
      logical, intent(in), optional :: budget
      logical, intent(in) :: add_body
      integer(int64) :: slot, w, at, need, cnt
      integer :: j, k, es, cdw, cpw, sb
      logical :: do_budget, near
      err = CAPNP_OK
      if (add_body .and. depth >= fast_depth) then
         call size_walk_struct(msg, seg, off, dw, pw, depth, words, err, note, &
                               budget)
         return
      end if
      if (size_blocked(msg, depth)) then
         err = CAPNP_ERR_DEPTH
         return
      end if
      if (add_body) words = words + int(dw, int64) + int(pw, int64)
      if (pw <= 0) return
      do_budget = .true.
      if (present(budget)) do_budget = budget
      do j = 0, pw - 1
         if (seg < 1 .or. seg > msg%nsegs) cycle
         slot = off + int(dw, int64)*8_int64 + int(j, int64)*8_int64
         call capnp_message_table(msg, capnp__s1)
         if (slot < 0_int64 .or. slot + 8_int64 > capnp__s1(seg)%len) cycle
         call capnp_message_table(msg, capnp__s1)
         call capnp_seg_view(capnp__s1(seg), capnp__sb1, msg)
         w = cp_get_i64(capnp__sb1, slot)
         if (w == 0_int64) cycle
         k = wp_kind(w)
         near = .false.
         es = 0
         if (k == CAPNP_WK_STRUCT) then
            near = .true.
         else if (k == CAPNP_WK_LIST) then
            es = wp_list_esize(w)
            near = es > CAPNP_SZ_VOID .and. es < CAPNP_SZ_PTR
         end if
         if (.not. near) then
            if (k == CAPNP_WK_CAP .and. ibits(w, 2, 30) == 0_int64) then
               if (pointer_nest_blocked(msg, depth + 1)) then
                  err = CAPNP_ERR_DEPTH
                  return
               end if
               cycle
            end if
            if (k == CAPNP_WK_FAR .and. .not. wp_far_two(w)) then
               if (size_far_plain(msg, w, depth, words, err, note, budget, &
                                  es, at, cdw, cpw)) then
                  if (err /= CAPNP_OK) return
                  if (cpw > 0) then
                     call size_struct_rec(msg, es, at, cdw, cpw, depth + 1, &
                                          words, err, note, budget, &
                                          add_body=.true.)
                     if (err /= CAPNP_OK) return
                  end if
                  cycle
               end if
               if (err /= CAPNP_OK) return
            end if
            if (k == CAPNP_WK_FAR .and. wp_far_two(w)) then
               if (size_dfar_plain(msg, w, depth, words, err, note, budget, &
                                  es, at, cdw, cpw)) then
                  if (err /= CAPNP_OK) return
                  if (cpw > 0) then
                     call size_struct_rec(msg, es, at, cdw, cpw, depth + 1, &
                                          words, err, note, budget, &
                                          add_body=.true.)
                     if (err /= CAPNP_OK) return
                  end if
                  cycle
               end if
               if (err /= CAPNP_OK) return
            end if
            call size_one_slot(msg, seg, off, dw, pw, depth, j, words, err, &
                               note, budget)
            if (err /= CAPNP_OK) return
            cycle
         end if
         if (depth_exhausted(depth + 1, msg, err)) return
         at = clamp_target(msg, seg, &
                           slot + 8_int64 + int(wp_offset(w), int64)*8_int64)
         if (k == CAPNP_WK_STRUCT) then
            cdw = wp_struct_dwords(w)
            cpw = wp_struct_pwords(w)
            need = int(cdw + cpw, int64)*8_int64
            call capnp_message_table(msg, capnp__s1)
            if (at >= 0_int64 .and. at + need <= capnp__s1(seg)%len) then
               if (do_budget) then
                  if (.not. charge(msg, need, err)) return
               end if
               call size_struct_rec(msg, seg, at, cdw, cpw, depth + 1, words, &
                                    err, note, budget, add_body=.true.)
               if (err /= CAPNP_OK) return
               cycle
            end if
         else
            sb = capnp_list_step_bits(es)
            cnt = wp_list_count(w)
            need = (int(sb, int64)*cnt + 7_int64)/8_int64
            call capnp_message_table(msg, capnp__s1)
            if (sb >= 0 .and. at >= 0_int64 .and. at + need <= capnp__s1(seg)%len) then
               if (do_budget) then
                  if (.not. charge(msg, word_round(need), err)) return
               end if
               words = words + (cnt*int(sb, int64) + 63_int64)/64_int64
               cycle
            end if
         end if
         call size_one_slot(msg, seg, off, dw, pw, depth, j, words, err, &
                            note, budget)
         if (err /= CAPNP_OK) return
      end do
   end subroutine size_struct_rec

   !> Count a single-far data struct or scalar list. A capability pad returns
   !> false so getp can follow it. Other failures return false after nesting
   !> has been checked, and getp reports the bounds or segment text.
   recursive function far_leaf_size(msg, w, depth, words, err, note, budget) result(took)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_message_t), intent(inout), target :: msg
      integer(int64), intent(in) :: w
      integer, intent(in) :: depth
      integer(int64), intent(inout) :: words
      integer, intent(out) :: err
      type(mark_t), pointer, optional :: note
      logical, intent(in), optional :: budget
      logical :: took
      type(capnp_ptr_t) :: child
      integer(int64) :: tseg64, pad, land, at, need, cnt
      integer :: tseg, k, dw, pw, es, sb
      logical :: do_budget
      err = CAPNP_OK
      took = .false.
      tseg64 = wp_far_seg(w)
      pad = wp_far_off(w)*8_int64
      if (tseg64 < 0_int64 .or. tseg64 >= int(msg%nsegs, int64)) then
         if (depth_exhausted(depth + 1, msg, err)) then

            took = .true.
         end if
         return
      end if
      tseg = int(tseg64) + 1
      call capnp_message_table(msg, capnp__s1)
      if (capnp__s1(tseg)%len == 0_int64 .or. pad < 0_int64 .or. pad + 8_int64 > capnp__s1(tseg)%len) then
         if (depth_exhausted(depth + 1, msg, err)) then

            took = .true.
         end if
         return
      end if
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(tseg), capnp__sb1, msg)
      land = cp_get_i64(capnp__sb1, pad)
      if (wp_kind(land) == CAPNP_WK_CAP .and. ibits(land, 2, 30) == 0_int64) return
      if (depth_exhausted(depth + 1, msg, err)) then

         took = .true.
         return
      end if
      k = wp_kind(land)
      at = clamp_target(msg, tseg, pad + 8_int64 + int(wp_offset(land), int64)*8_int64)
      do_budget = .true.
      if (present(budget)) do_budget = budget
      if (k == CAPNP_WK_STRUCT) then
         dw = wp_struct_dwords(land)
         pw = wp_struct_pwords(land)
         need = int(dw + pw, int64)*8_int64
         call capnp_message_table(msg, capnp__s1)
         if (at < 0_int64 .or. at + need > capnp__s1(tseg)%len) return
         if (do_budget) then
            if (.not. charge(msg, 8_int64, err)) then
               took = .true.
               return
            end if
            if (.not. charge(msg, need, err)) then
               took = .true.
               return
            end if
         end if
         child = capnp_ptr_t()
         child%msg => msg
         child%live_gen = msg%live_gen
         child%kind = CAPNP_PK_STRUCT
         child%seg = tseg
         child%off = at
         child%dwords = dw
         child%pwords = pw
         child%depth = depth + 1
         took = .true.
         call size_struct_rec(msg, child%seg, child%off, dw, pw, depth + 1, &
                              words, err, note, budget, add_body=.true.)
         else if (k == CAPNP_WK_LIST) then
         es = wp_list_esize(land)
         if (es <= CAPNP_SZ_VOID .or. es >= CAPNP_SZ_PTR) return
         sb = capnp_list_step_bits(es)
         cnt = wp_list_count(land)
         need = (int(sb, int64)*cnt + 7_int64)/8_int64
         call capnp_message_table(msg, capnp__s1)
         if (sb < 0 .or. at < 0_int64 .or. at + need > capnp__s1(tseg)%len) return
         if (do_budget) then
            if (.not. charge(msg, 8_int64, err)) then
               took = .true.
               return
            end if
            if (.not. charge(msg, word_round(need), err)) then
               took = .true.
               return
            end if
         end if
         words = words + (cnt*int(sb, int64) + 63_int64)/64_int64
         took = .true.
      end if
   end function far_leaf_size

   !> Count a double-far data struct or scalar list. The object address is the
   !> first pad word. A capability tag returns false so getp can follow it.
   recursive function dfar_leaf_size(msg, w, depth, words, err, note, budget) result(took)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_message_t), intent(inout), target :: msg
      integer(int64), intent(in) :: w
      integer, intent(in) :: depth
      integer(int64), intent(inout) :: words
      integer, intent(out) :: err
      type(mark_t), pointer, optional :: note
      logical, intent(in), optional :: budget
      logical :: took
      type(capnp_ptr_t) :: child
      integer(int64) :: tseg64, pad, w0, tag, at, need, cnt, oseg64
      integer :: tseg, oseg, k, dw, pw, es, sb
      logical :: do_budget
      err = CAPNP_OK
      took = .false.
      tseg64 = wp_far_seg(w)
      pad = wp_far_off(w)*8_int64
      if (tseg64 < 0_int64 .or. tseg64 >= int(msg%nsegs, int64)) then
         if (depth_exhausted(depth + 1, msg, err)) then

            took = .true.
         end if
         return
      end if
      tseg = int(tseg64) + 1
      call capnp_message_table(msg, capnp__s1)
      if (capnp__s1(tseg)%len == 0_int64 .or. pad < 0_int64 .or. pad + 16_int64 > capnp__s1(tseg)%len) then
         if (depth_exhausted(depth + 1, msg, err)) then

            took = .true.
         end if
         return
      end if
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(tseg), capnp__sb1, msg)
      w0 = cp_get_i64(capnp__sb1, pad)
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(tseg), capnp__sb1, msg)
      tag = cp_get_i64(capnp__sb1, pad + 8_int64)
      if (wp_kind(tag) == CAPNP_WK_CAP .and. ibits(tag, 2, 30) == 0_int64) return
      if (depth_exhausted(depth + 1, msg, err)) then

         took = .true.
         return
      end if
      if (wp_kind(w0) /= CAPNP_WK_FAR) return
      oseg64 = wp_far_seg(w0)
      if (oseg64 < 0_int64 .or. oseg64 >= int(msg%nsegs, int64)) return
      oseg = int(oseg64) + 1
      call capnp_message_table(msg, capnp__s1)
      if (capnp__s1(oseg)%len == 0_int64) return
      at = clamp_target(msg, oseg, wp_far_off(w0)*8_int64)
      do_budget = .true.
      if (present(budget)) do_budget = budget
      k = wp_kind(tag)
      if (k == CAPNP_WK_STRUCT) then
         dw = wp_struct_dwords(tag)
         pw = wp_struct_pwords(tag)
         need = int(dw + pw, int64)*8_int64
         call capnp_message_table(msg, capnp__s1)
         if (at < 0_int64 .or. at + need > capnp__s1(oseg)%len) return
         if (do_budget) then
            if (.not. charge(msg, 16_int64, err)) then
               took = .true.
               return
            end if
            if (.not. charge(msg, need, err)) then
               took = .true.
               return
            end if
         end if
         child = capnp_ptr_t()
         child%msg => msg
         child%live_gen = msg%live_gen
         child%kind = CAPNP_PK_STRUCT
         child%seg = oseg
         child%off = at
         child%dwords = dw
         child%pwords = pw
         child%depth = depth + 1
         took = .true.
         call size_struct_rec(msg, child%seg, child%off, dw, pw, depth + 1, &
                              words, err, note, budget, add_body=.true.)
         else if (k == CAPNP_WK_LIST) then
         es = wp_list_esize(tag)
         if (es <= CAPNP_SZ_VOID .or. es >= CAPNP_SZ_PTR) return
         sb = capnp_list_step_bits(es)
         cnt = wp_list_count(tag)
         need = (int(sb, int64)*cnt + 7_int64)/8_int64
         call capnp_message_table(msg, capnp__s1)
         if (sb < 0 .or. at < 0_int64 .or. at + need > capnp__s1(oseg)%len) return
         if (do_budget) then
            if (.not. charge(msg, 16_int64, err)) then
               took = .true.
               return
            end if
            if (.not. charge(msg, word_round(need), err)) then
               took = .true.
               return
            end if
         end if
         words = words + (cnt*int(sb, int64) + 63_int64)/64_int64
         took = .true.
      end if
   end function dfar_leaf_size

   !> Add totalSize of pointer slot j. A null word adds nothing.
   !> A near data struct or a near scalar list is counted here. Far pointers
   !> and pointer-bearing objects go through getp.
   recursive subroutine size_one(host, slot_i, depth, words, err, note, budget)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: host
      integer, intent(in) :: slot_i, depth
      integer(int64), intent(inout) :: words
      integer, intent(out) :: err
      type(mark_t), pointer, optional :: note
      logical, intent(in), optional :: budget
      type(capnp_ptr_t) :: child
      integer(int64) :: slot, w, at, need, cnt
      integer :: k, dw, pw, es, sb
      logical :: do_budget, leaf
      err = CAPNP_OK
      if (.not. associated(host%msg)) return
      if (host%seg < 1 .or. host%seg > host%msg%nsegs) return
      slot = host%off + int(host%dwords, int64)*8_int64 + int(slot_i, int64)*8_int64
      call capnp_message_table(host%msg, capnp__s1)
      if (slot < 0_int64 .or. slot + 8_int64 > capnp__s1(host%seg)%len) return
      call capnp_message_table(host%msg, capnp__s1)
      call capnp_seg_view(capnp__s1(host%seg), capnp__sb1, host%msg)
      w = cp_get_i64(capnp__sb1, slot)
      if (w == 0_int64) return
      k = wp_kind(w)
      ! A near capability adds no words. totalSize still nests first.
      ! An unknown word with the capability kind bits stays on getp.
      if (k == CAPNP_WK_CAP .and. ibits(w, 2, 30) == 0_int64) then
         if (pointer_nest_blocked(host%msg, depth + 1)) then
            err = CAPNP_ERR_DEPTH
         end if
         return
      end if
      leaf = .false.
      if (k == CAPNP_WK_STRUCT) then
         leaf = .true.
      else if (k == CAPNP_WK_LIST) then
         es = wp_list_esize(w)
         leaf = es > CAPNP_SZ_VOID .and. es < CAPNP_SZ_PTR
      end if
      if (leaf) then
         if (depth_exhausted(depth + 1, host%msg, err)) then

            return
         end if
         at = clamp_target(host%msg, host%seg, &
                           slot + 8_int64 + int(wp_offset(w), int64)*8_int64)
         do_budget = .true.
         if (present(budget)) do_budget = budget
         if (k == CAPNP_WK_STRUCT) then
            dw = wp_struct_dwords(w)
            pw = wp_struct_pwords(w)
            need = int(dw + pw, int64)*8_int64
            call capnp_message_table(host%msg, capnp__s1)
            if (at >= 0_int64 .and. at + need <= capnp__s1(host%seg)%len) then
               if (do_budget) then
                  if (.not. charge(host%msg, need, err)) then
                     return
                  end if
               end if
               child = capnp_ptr_t()
               child%msg => host%msg
               child%live_gen = host%live_gen
               child%kind = CAPNP_PK_STRUCT
               child%seg = host%seg
               child%off = at
               child%dwords = dw
               child%pwords = pw
               child%depth = depth + 1
               call size_struct_rec(host%msg, child%seg, child%off, dw, pw, &
                                    depth + 1, words, err, note, budget, &
                                    add_body=.true.)
               return
            end if
         else
            sb = capnp_list_step_bits(es)
            cnt = wp_list_count(w)
            need = (int(sb, int64)*cnt + 7_int64)/8_int64
            call capnp_message_table(host%msg, capnp__s1)
            if (sb >= 0 .and. at >= 0_int64 .and. at + need <= capnp__s1(host%seg)%len) then
               if (do_budget) then
                  if (.not. charge(host%msg, word_round(need), err)) then
                     return
                  end if
               end if
               words = words + (cnt*int(sb, int64) + 63_int64)/64_int64
               return
            end if
         end if
      end if
      ! A single far whose pad is a data struct or a scalar list. totalSize
      ! has already nested when this read runs. A capability landing stays
      ! on that read.
      if (k == CAPNP_WK_FAR) then
         if (wp_far_two(w)) then
            if (dfar_leaf_size(host%msg, w, depth, words, err, note, budget)) return
         else
            if (far_leaf_size(host%msg, w, depth, words, err, note, budget)) return
         end if
         if (err /= CAPNP_OK) return
      end if
      ! totalSize (layout.c++:786) nests inside this read, before followFars
      ! and before the kind switch. A void list (816) adds no words.
      child = getp_impl(host, slot_i, err, .false., note=note, budget=budget, size_text=.true.)
      if (err /= CAPNP_OK) return
      if (child%kind == CAPNP_PK_NULL .or. child%kind == CAPNP_PK_CAP) return
      words = words + size_fast(child, depth + 1, err, note, budget)
   end subroutine size_one

   !> Pointer-following half of totalSize. A chain reuses the object
   !> in hand. 1024 resume frames stay in a local array of this call.
   !> A nest past that array uses the heap and releases it before this
   !> function returns, including when the walk stops on an error.
   recursive function size_walk(p, depth, err, note, budget) result(words)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: depth
      integer, intent(out) :: err
      type(mark_t), pointer, optional :: note
      logical, intent(in), optional :: budget
      integer, parameter :: inl_n = 1024
      integer, parameter :: sk_struct = 1, sk_comp = 2, sk_list = 3
      type :: scan
         integer :: kind
         integer :: seg
         integer :: dep
         integer :: dw
         integer :: pw
         integer :: walk
         integer(int64) :: off
         integer(int64) :: idx
         integer(int64) :: n
      end type scan
      type(scan) :: inl(inl_n), fr
      type(scan), allocatable :: hp(:)
      type(capnp_message_t), pointer :: srcmsg
      type(capnp_ptr_t) :: cur, nxt, child, elem
      integer :: sp, hcap, walk, sb, live, nlive, jj
      integer(int64) :: nptr, words, slotw
      logical :: finished, use_hp
      err = CAPNP_OK
      words = 0_int64
      finished = .false.
      use_hp = .false.
      sp = 0
      hcap = 0
      walk = depth
      cur = p
      srcmsg => null()
      if (associated(p%msg)) srcmsg => p%msg
      size_scan: do
         if (finished) exit
         do
            if (cur%esize /= unread_esize) exit
            call open_pending(cur, nxt, err, charged=.false., note=note, budget=budget, size_text=.true.)
            if (err /= CAPNP_OK) exit size_scan
            cur = nxt
         end do
         if (cur%kind == CAPNP_PK_NULL .or. cur%kind == CAPNP_PK_CAP) then
            call pull()
            cycle
         end if
         if (associated(cur%msg)) then
            if (size_blocked(cur%msg, walk)) then
               err = CAPNP_ERR_DEPTH
               exit size_scan
            end if
         end if
         select case (cur%kind)
         case (CAPNP_PK_STRUCT)
            words = words + int(cur%dwords, int64) + int(cur%pwords, int64)
            if (cur%pwords <= 0) then
               call pull()
            else
               ! One live pointer continues in place. A chain of wide structs
               ! then costs the same walk as a one-pointer chain.
               live = 0; nlive = 1
               if (cur%pwords > 1) then
                  nlive = 0
                  do jj = 0, cur%pwords - 1
                     slotw = cur%off + int(cur%dwords, int64)*8_int64 + int(jj, int64)*8_int64
                     call capnp_message_table(cur%msg, capnp__s1)
                     if (slotw < 0_int64 .or. slotw + 8_int64 > capnp__s1(cur%seg)%len) then
                        nlive = 2; exit
                     end if
                     call capnp_message_table(cur%msg, capnp__s1)
                     call capnp_seg_view(capnp__s1(cur%seg), capnp__sb1, cur%msg)
                     if (cp_get_i64(capnp__sb1(slotw:slotw + 7), 0_int64) /= 0_int64) then
                        nlive = nlive + 1; live = jj
                        if (nlive > 1) exit
                     end if
                  end do
               end if
               if (nlive > 1) then
                  call fill_struct(fr, cur, walk, int(cur%pwords, int64))
                  call push_scan(fr)
                  if (err /= CAPNP_OK) exit size_scan
                  call pull()
               else if (nlive == 0) then
                  call pull()
               else
                  child = getp_impl(cur, live, err, .false., note=note, budget=budget, size_text=.true.)
                  if (err /= CAPNP_OK) exit size_scan
                  if (child%kind == CAPNP_PK_NULL) then
                     call pull()
                  else if (child%kind == CAPNP_PK_CAP) then
                     if (descent_blocked(child, walk)) then
                        err = CAPNP_ERR_DEPTH
                        exit size_scan
                     end if
                     call pull()
                  else if (walk >= huge(0)) then
                     err = CAPNP_ERR_DEPTH
                     exit size_scan
                  else
                     cur = child
                     walk = walk + 1
                  end if
               end if
            end if
         case (CAPNP_PK_LIST)
            if (cur%esize == CAPNP_SZ_COMPOSITE) then
               words = words + 1_int64 + cur%nelem*(int(cur%dwords, int64) + &
                                                    int(cur%pwords, int64))
               if (cur%pwords <= 0 .or. cur%nelem <= 0_int64) then
                  call pull()
               else
                  nptr = cur%nelem*int(cur%pwords, int64)
                  if (nptr == 1_int64) then
                     elem = element_at(cur, 0_int64)
                     child = getp_impl(elem, 0, err, .false., note=note, budget=budget, size_text=.true.)
                     if (err /= CAPNP_OK) exit size_scan
                     if (child%kind == CAPNP_PK_NULL) then
                        call pull()
                     else if (child%kind == CAPNP_PK_CAP) then
                        if (descent_blocked(child, walk)) then
                           err = CAPNP_ERR_DEPTH
                           exit size_scan
                        end if
                        call pull()
                     else if (walk >= huge(0)) then
                        err = CAPNP_ERR_DEPTH
                        exit size_scan
                     else
                        cur = child
                        walk = walk + 1
                     end if
                  else
                     call fill_struct(fr, cur, walk, nptr)
                     fr%kind = sk_comp
                     call push_scan(fr)
                     if (err /= CAPNP_OK) exit size_scan
                     call pull()
                  end if
               end if
            else if (cur%esize == CAPNP_SZ_PTR) then
               words = words + cur%nelem
               if (cur%nelem <= 0_int64) then
                  call pull()
               else if (cur%nelem == 1_int64) then
                  child = getp_impl(cur, 0, err, .false., note=note, budget=budget, size_text=.true.)
                  if (err /= CAPNP_OK) exit size_scan
                  if (child%kind == CAPNP_PK_NULL) then
                     call pull()
                  else if (child%kind == CAPNP_PK_CAP) then
                     if (descent_blocked(child, walk)) then
                        err = CAPNP_ERR_DEPTH
                        exit size_scan
                     end if
                     call pull()
                  else if (walk >= huge(0)) then
                     err = CAPNP_ERR_DEPTH
                     exit size_scan
                  else
                     cur = child
                     walk = walk + 1
                  end if
               else
                  call fill_list(fr, cur, walk)
                  call push_scan(fr)
                  if (err /= CAPNP_OK) exit size_scan
                  call pull()
               end if
            else
               sb = capnp_list_step_bits(cur%esize)
               if (sb < 0) then
                  err = CAPNP_ERR_KIND
                  exit size_scan
               end if
               words = words + (cur%nelem*int(sb, int64) + 63_int64)/64_int64
               call pull()
            end if
         case default
            call pull()
         end select
      end do size_scan
      if (allocated(hp)) deallocate (hp)

   contains

      subroutine fill_struct(f, src, src_walk, count)
         type(scan), intent(out) :: f
         type(capnp_ptr_t), intent(in) :: src
         integer, intent(in) :: src_walk
         integer(int64), intent(in) :: count
         f%kind = sk_struct
         f%seg = src%seg
         f%off = src%off
         f%dep = src%depth
         f%dw = src%dwords
         f%pw = src%pwords
         f%walk = src_walk
         f%idx = 0_int64
         f%n = count
      end subroutine fill_struct

      subroutine fill_list(f, src, src_walk)
         type(scan), intent(out) :: f
         type(capnp_ptr_t), intent(in) :: src
         integer, intent(in) :: src_walk
         f%kind = sk_list
         f%seg = src%seg
         f%off = src%off
         f%dep = src%depth
         f%dw = 0
         f%pw = 0
         f%walk = src_walk
         f%idx = 0_int64
         f%n = src%nelem
      end subroutine fill_list

      function element_at(src, which) result(el)
         type(capnp_ptr_t), intent(in) :: src
         integer(int64), intent(in) :: which
         type(capnp_ptr_t) :: el
         el = capnp_ptr_t()
         if (associated(srcmsg)) then
            el%msg => srcmsg
            el%live_gen = srcmsg%live_gen
         end if
         el%kind = CAPNP_PK_STRUCT
         el%seg = src%seg
         el%dwords = src%dwords
         el%pwords = src%pwords
         el%depth = src%depth
         el%off = src%off + which*int(src%dwords + src%pwords, int64)*8_int64
      end function element_at

      subroutine push_scan(f)
         type(scan), intent(in) :: f
         type(scan), allocatable :: tmp(:)
         integer :: stat
         sp = sp + 1
         if (.not. use_hp) then
            if (sp <= inl_n) then
               inl(sp) = f
               return
            end if
            allocate (hp(inl_n*2), stat=stat)
            if (stat /= 0) then
               err = CAPNP_ERR_ALLOC
               finished = .true.
               return
            end if
            hp(1:inl_n) = inl(1:inl_n)
            hcap = inl_n*2
            use_hp = .true.
         else if (sp > hcap) then
            allocate (tmp(hcap*2), stat=stat)
            if (stat /= 0) then
               err = CAPNP_ERR_ALLOC
               finished = .true.
               return
            end if
            tmp(1:hcap) = hp(1:hcap)
            call move_alloc(tmp, hp)
            hcap = hcap*2
         end if
         hp(sp) = f
      end subroutine push_scan

      subroutine load_scan(f)
         type(scan), intent(out) :: f
         if (use_hp) then
            f = hp(sp)
         else
            f = inl(sp)
         end if
      end subroutine load_scan

      subroutine save_scan(f)
         type(scan), intent(in) :: f
         if (use_hp) then
            hp(sp) = f
         else
            inl(sp) = f
         end if
      end subroutine save_scan

      function child_at(f, at) result(out)
         type(scan), intent(in) :: f
         integer(int64), intent(in) :: at
         type(capnp_ptr_t) :: out, host
         integer(int64) :: pw, e
         integer :: j
         out = capnp_ptr_t()
         host = capnp_ptr_t()
         if (associated(srcmsg)) then
            host%msg => srcmsg
            host%live_gen = srcmsg%live_gen
         end if
         select case (f%kind)
         case (sk_struct)
            host%kind = CAPNP_PK_STRUCT
            host%seg = f%seg
            host%off = f%off
            host%dwords = f%dw
            host%pwords = f%pw
            host%depth = f%dep
            out = getp_impl(host, int(at), err, .false., note=note, budget=budget, size_text=.true.)
         case (sk_comp)
            pw = int(f%pw, int64)
            if (pw <= 0_int64) return
            e = at/pw
            j = int(mod(at, pw))
            host%kind = CAPNP_PK_STRUCT
            host%seg = f%seg
            host%dwords = f%dw
            host%pwords = f%pw
            host%depth = f%dep
            host%off = f%off + e*int(f%dw + f%pw, int64)*8_int64
            out = getp_impl(host, j, err, .false., note=note, budget=budget, size_text=.true.)
         case (sk_list)
            host%kind = CAPNP_PK_LIST
            host%seg = f%seg
            host%off = f%off
            host%esize = CAPNP_SZ_PTR
            host%nelem = f%n
            host%depth = f%dep
            out = getp_impl(host, int(at), err, .false., note=note, budget=budget, size_text=.true.)
         case default
            err = CAPNP_ERR_KIND
         end select
      end function child_at

      subroutine pull()
         type(scan) :: f
         type(capnp_ptr_t) :: nxt_child
         integer :: parent_walk
         integer(int64) :: at
         do
            if (sp < 1) then
               finished = .true.
               return
            end if
            call load_scan(f)
            if (f%idx >= f%n) then
               sp = sp - 1
               cycle
            end if
            at = f%idx
            nxt_child = child_at(f, at)
            if (err /= CAPNP_OK) then
               finished = .true.
               return
            end if
            f%idx = at + 1_int64
            parent_walk = f%walk
            if (f%idx >= f%n) then
               sp = sp - 1
            else
               call save_scan(f)
            end if
            if (nxt_child%kind == CAPNP_PK_NULL) cycle
            if (nxt_child%kind == CAPNP_PK_CAP) then
               if (descent_blocked(nxt_child, parent_walk)) then
                  err = CAPNP_ERR_DEPTH
                  finished = .true.
                  return
               end if
               cycle
            end if
            if (parent_walk >= huge(0)) then
               err = CAPNP_ERR_DEPTH
               finished = .true.
               return
            end if
            cur = nxt_child
            walk = parent_walk + 1
            return
         end do
      end subroutine pull
   end function size_walk

   ! Deep copy into a builder.

   !> `caps` records source cap indexes in visit order. An index outside `src_ncaps` fails the copy.
   !> setRoot from another message: getRoot, then copyPointer (layout.c++:1952).
   !> copyPointer follows a far pad before nesting, and nests only for a
   !> struct or a list. A capability has no nesting check.
   function capnp_copy_root(dst, src, err, why) result(q)
      type(capnp_message_t), intent(inout), target :: dst, src
      integer, intent(out) :: err
      character(len=:), allocatable, intent(inout), optional :: why
      type(capnp_ptr_t) :: q, p
      type(mark_t), target :: note_held
      type(mark_t), pointer :: note
      note => note_held
      err = CAPNP_OK
      q = capnp_ptr_t()
      if (.not. root_located(src, err, note)) then
         if (present(why) .and. err /= CAPNP_OK) call write_why(err, note, 1, why)
         return
      end if
      p = root_word(src)
      if (is_plain_list(p)) then
         q = copy_plain_list(dst, p, 1, err)
      else
         q = copy_depth(dst, p, p%depth, 1, err, src_ncaps=0_int64, note=note)
         if (err < 0) then
            call set_mark(note, bop_copy, -err, 0_int64, 0_int64)
            err = CAPNP_ERR_KIND
         end if
      end if
      if (present(why) .and. err /= CAPNP_OK) call write_why(err, note, 1, why)
      if (err /= CAPNP_OK) return
      ! MessageBuilder::setRoot writes the copied pointer into the root word.
      call capnp_set_root(dst, q, err)
   end function capnp_copy_root

   function capnp_copy(msg, src, err, caps, from_seg, src_ncaps, why) &
      result(q)
      type(capnp_message_t), intent(inout), target :: msg
      type(capnp_ptr_t), intent(in) :: src
      integer, intent(out) :: err
      integer(int64), allocatable, intent(inout), optional :: caps(:)
      integer, intent(in), optional :: from_seg
      integer(int64), intent(in), optional :: src_ncaps
      character(len=:), allocatable, intent(inout), optional :: why
      type(capnp_ptr_t) :: q
      type(mark_t), target :: note_held
      type(mark_t), pointer :: note
      integer :: seg, stat
      note => note_held
      if (present(caps)) then
         if (.not. allocated(caps)) then
            allocate (caps(0), stat=stat)
            if (stat /= 0 .or. .not. allocated(caps)) then
               err = CAPNP_ERR_ALLOC
               return
            end if
         end if
      end if
      seg = 1
      if (present(from_seg)) seg = from_seg
      q = capnp_ptr_t()
      if ((src%kind == CAPNP_PK_STRUCT .or. src%kind == CAPNP_PK_LIST) .and. &
          associated(src%msg)) then
         call capnp_seg_live(src, err)
         if (err /= CAPNP_OK) return
      end if
      ! A scalar list, or a composite list with no pointer section, is one
      ! byte span. capnp_copy receives that list already in hand.
      ! The walk starts at the pointer's own depth, so a child meets the
      ! nesting check a getp of that pointer would apply.
      if (is_plain_list(src)) then
         q = copy_plain_list(msg, src, seg, err)
         return
      end if
      q = copy_depth(msg, src, src%depth, seg, err, caps, src_ncaps, note)
      if (err < 0) then
         call set_mark(note, bop_copy, -err, 0_int64, 0_int64)
         err = CAPNP_ERR_KIND
      end if
      if (present(why) .and. err /= CAPNP_OK) call write_why(err, note, 1, why)
   end function capnp_copy

   !> A scalar list, or a composite list with no pointer words.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function is_plain_list(p) result(yes)
      type(capnp_ptr_t), intent(in) :: p
      logical :: yes
      yes = .false.
      if (p%kind /= CAPNP_PK_LIST .or. p%esize == unread_esize) return
      if (p%esize == CAPNP_SZ_PTR) return
      if (p%esize == CAPNP_SZ_COMPOSITE) then
         yes = p%pwords <= 0 .or. p%nelem <= 0_int64
      else
         yes = .true.
      end if
   end function is_plain_list

   !> True when seg names an element of the live segment table.
   function seg_in_table(msg, seg) result(ok)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_message_t), intent(in), target :: msg
      integer, intent(in) :: seg
      logical :: ok
      call capnp_message_table(msg, capnp__s1)
      ok = associated(capnp__s1)
      if (.not. ok) return
      ok = seg >= 1 .and. seg <= msg%nsegs .and. seg <= size(capnp__s1)
   end function seg_in_table

   !> Copy the bytes of a plain list. One span when the elements are packed.
   function copy_plain_list(msg, src, from_seg, err) result(q)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:), capnp__sb2(:)
      type(capnp_message_t), intent(inout), target :: msg
      type(capnp_ptr_t), intent(in) :: src
      integer, intent(in) :: from_seg
      integer, intent(out) :: err
      type(capnp_ptr_t) :: q
      integer :: sb
      integer(int64) :: nb, stride, i
      err = CAPNP_OK
      q = capnp_ptr_t()
      if (associated(src%msg)) then
         call capnp_seg_live(src, err)
         if (err /= CAPNP_OK) return
      end if
      if (src%esize == CAPNP_SZ_COMPOSITE) then
         nb = min(int(src%dwords, int64)*8_int64, (data_bits(src) + 7_int64)/8_int64)
         stride = int(src%dwords + src%pwords, int64)*8_int64
         if (nb > 0_int64 .and. src%nelem > 0_int64 .and. associated(src%msg)) then
            if (.not. seg_in_table(src%msg, src%seg)) then
               err = CAPNP_ERR_BOUNDS
               return
            end if
         end if
         q = capnp_new_composite_list(msg, src%nelem, src%dwords, src%pwords, err, from_seg)
         if (err /= CAPNP_OK) return
         if (nb <= 0_int64 .or. src%nelem <= 0_int64 .or. .not. associated(src%msg)) return
         call capnp_message_table(q%msg, capnp__s1)
         call capnp_seg_view(capnp__s1(q%seg), capnp__sb1, q%msg)
         call capnp_message_table(src%msg, capnp__s1)
         call capnp_seg_view(capnp__s1(src%seg), capnp__sb2, src%msg)
         if (src%pwords == 0 .and. nb == stride) then
            call capnp_memcpy(c_loc(capnp__sb1(q%off)), &
               c_loc(capnp__sb2(src%off)), int(nb*src%nelem, c_size_t))
         else
            do i = 0_int64, src%nelem - 1_int64
               call capnp_memcpy(c_loc(capnp__sb1(q%off + i*stride)), &
                  c_loc(capnp__sb2(src%off + i*stride)), int(nb, c_size_t))
            end do
         end if
         return
      end if
      sb = capnp_list_step_bits(src%esize)
      if (sb < 0) then
         err = CAPNP_ERR_KIND
         return
      end if
      nb = (int(sb, int64)*src%nelem + 7_int64)/8_int64
      if (nb > 0_int64 .and. associated(src%msg)) then
         if (.not. seg_in_table(src%msg, src%seg)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
      end if
      q = capnp_new_list(msg, src%esize, src%nelem, err, from_seg, zero=.false.)
      if (err /= CAPNP_OK) return
      if (nb > 0_int64 .and. associated(src%msg) .and. associated(q%msg)) then
         call capnp_message_table(q%msg, capnp__s1)
         call capnp_seg_view(capnp__s1(q%seg), capnp__sb1, q%msg)
         call capnp_message_table(src%msg, capnp__s1)
         call capnp_seg_view(capnp__s1(src%seg), capnp__sb2, src%msg)
         call capnp_memcpy(c_loc(capnp__sb1(q%off)), &
            c_loc(capnp__sb2(src%off)), int(nb, c_size_t))
         call zero_span(q%msg, q%seg, q%off + nb, &
                        list_alloc_bytes(sb, src%nelem) - nb)
      else if (associated(q%msg)) then
         call zero_span(q%msg, q%seg, q%off, list_alloc_bytes(sb, src%nelem))
      end if
      ! layout.c++ setListPointer (1.4.0 lines 1868-1874) copies the whole
      ! bytes of a data list, then the leftover bits of a partial byte under
      ! (1 << leftoverBits) - 1. Only a bit list has leftover bits.
      if (src%esize == CAPNP_SZ_BIT .and. mod(src%nelem, 8_int64) /= 0_int64) then
         call capnp_message_table(q%msg, capnp__s1)
         call capnp_seg_view(capnp__s1(q%seg), capnp__sb1, q%msg)
         capnp__sb1(q%off + nb - 1_int64) = int(iand( &
            int(capnp__sb1(q%off + nb - 1_int64), int32), &
            ishft(1_int32, int(mod(src%nelem, 8_int64))) - 1_int32), int8)
      end if
   end function copy_plain_list


   !> Copy the object in hand. Null and capability skip the nesting
   !> check. Pointer targets of a composite element are one level deeper.
   function copy_depth(msg, src, depth, from_seg, err, caps, src_ncaps, note) result(q)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:), capnp__sb2(:)
      type(capnp_message_t), intent(inout), target :: msg
      type(capnp_ptr_t), intent(in) :: src
      integer, intent(in) :: depth, from_seg
      integer, intent(out) :: err
      type(mark_t), pointer, optional :: note
      integer(int64), allocatable, intent(inout), optional :: caps(:)
      integer(int64), intent(in), optional :: src_ncaps
      type(capnp_ptr_t) :: q, cur, nxt
      integer(int64) :: nbytes
      logical :: blocked
      err = CAPNP_OK
      q = capnp_ptr_t()
      cur = src
      do
         if (cur%esize /= unread_esize) exit
         call open_pending(cur, nxt, err, note=note, far_first=.true.)
         if (err /= CAPNP_OK) return
         cur = nxt
      end do
      if (cur%kind == CAPNP_PK_NULL) return
      if (cur%kind == CAPNP_PK_CAP) then
         if (present(src_ncaps)) then
            if (cur%capidx < 0_int64 .or. cur%capidx >= src_ncaps) then
               err = -ck_cap
               return
            end if
         end if
         q%msg => msg
         q%live_gen = msg%live_gen
         q%kind = CAPNP_PK_CAP
         q%capidx = cur%capidx
         if (present(caps)) then
            q%capidx = int(size(caps), int64)
            call append_cap(caps, cur%capidx, err)
            if (err /= CAPNP_OK) return
         end if
         return
      end if
      if (cur%kind == CAPNP_PK_STRUCT .or. cur%kind == CAPNP_PK_LIST) then
         if (associated(cur%msg)) then
            call store_live(cur, err)
            if (err /= CAPNP_OK) return
            blocked = size_blocked(cur%msg, depth)
         else
            blocked = size_blocked(msg, depth)
         end if
         if (blocked) then
            err = CAPNP_ERR_DEPTH
            return
         end if
      end if
      if (cur%kind == CAPNP_PK_STRUCT .and. cur%pwords <= 0) then
         nbytes = min(int(cur%dwords, int64)*8_int64, (data_bits(cur) + 7_int64)/8_int64)
         if (nbytes > 0_int64 .and. associated(cur%msg)) then
            if (.not. seg_in_table(cur%msg, cur%seg)) then
               err = CAPNP_ERR_BOUNDS
               return
            end if
         end if
         q = capnp_new_struct(msg, cur%dwords, cur%pwords, err, from_seg)
         if (err /= CAPNP_OK) return
         if (nbytes > 0_int64 .and. associated(cur%msg)) then
            call capnp_message_table(q%msg, capnp__s1)
            call capnp_seg_view(capnp__s1(q%seg), capnp__sb1, q%msg)
            call capnp_message_table(cur%msg, capnp__s1)
            call capnp_seg_view(capnp__s1(cur%seg), capnp__sb2, cur%msg)
            capnp__sb1(q%off:q%off + nbytes - 1) = &
               capnp__sb2(cur%off:cur%off + nbytes - 1)
         end if
         return
      end if
      if (is_plain_list(cur)) then
         q = copy_plain_list(msg, cur, from_seg, err)
         return
      end if
      if (cur%kind == CAPNP_PK_LIST .and. cur%esize == CAPNP_SZ_PTR .and. &
          cur%nelem <= 0_int64) then
         q = capnp_new_list(msg, CAPNP_SZ_PTR, cur%nelem, err, from_seg)
         return
      end if
      ! Objects through fast_depth stay on the recursive path. The walk
      ! starts only once a pointer is already past fast_depth. copy_depth
      ! stays a straight procedure.
      if (depth < fast_depth) then
         q = copy_fast(msg, cur, depth, from_seg, err, caps, src_ncaps, note)
      else
         q = copy_walk(msg, cur, depth, from_seg, err, caps, src_ncaps, note)
      end if
   end function copy_depth

   !> copyPointer for an object already in hand and within fast_depth.
   !> A chain past fast_depth continues on copy_walk.
   recursive function copy_fast(msg, src, depth, from_seg, err, caps, src_ncaps, &
                                 note) result(q)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:), capnp__sb2(:)
      type(capnp_message_t), intent(inout), target :: msg
      type(capnp_ptr_t), intent(in) :: src
      integer, intent(in) :: depth, from_seg
      integer, intent(out) :: err
      type(mark_t), pointer, optional :: note
      integer(int64), allocatable, intent(inout), optional :: caps(:)
      integer(int64), intent(in), optional :: src_ncaps
      type(capnp_ptr_t) :: q
      integer(int64) :: i, nbytes
      integer :: j
      err = CAPNP_OK
      q = capnp_ptr_t()
      if (depth >= fast_depth) then
         q = copy_walk(msg, src, depth, from_seg, err, caps, src_ncaps, note)
         return
      end if
      if (src%kind == CAPNP_PK_NULL) return
      if (src%kind == CAPNP_PK_CAP) then
         if (present(src_ncaps)) then
            if (src%capidx < 0_int64 .or. src%capidx >= src_ncaps) then
               err = -ck_cap
               return
            end if
         end if
         q%msg => msg
         q%live_gen = msg%live_gen
         q%kind = CAPNP_PK_CAP
         q%capidx = src%capidx
         if (present(caps)) then
            q%capidx = int(size(caps), int64)
            call append_cap(caps, src%capidx, err)
            if (err /= CAPNP_OK) return
         end if
         return
      end if
      if (src%kind == CAPNP_PK_STRUCT .or. src%kind == CAPNP_PK_LIST) then
         if (associated(src%msg)) then
            if (size_blocked(src%msg, depth)) then
               err = CAPNP_ERR_DEPTH
               return
            end if
         end if
      end if
      if (src%kind == CAPNP_PK_STRUCT) then
         nbytes = min(int(src%dwords, int64)*8_int64, (data_bits(src) + 7_int64)/8_int64)
         if ((nbytes > 0_int64 .or. src%pwords > 0) .and. associated(src%msg)) then
            if (.not. seg_in_table(src%msg, src%seg)) then
               err = CAPNP_ERR_BOUNDS
               return
            end if
         end if
         q = capnp_new_struct(msg, src%dwords, src%pwords, err, from_seg)
         if (err /= CAPNP_OK) return
         if (nbytes > 0_int64 .and. associated(src%msg)) then
            call capnp_message_table(q%msg, capnp__s1)
            call capnp_seg_view(capnp__s1(q%seg), capnp__sb1, q%msg)
            call capnp_message_table(src%msg, capnp__s1)
            call capnp_seg_view(capnp__s1(src%seg), capnp__sb2, src%msg)
            call capnp_memcpy(c_loc(capnp__sb1(q%off)), &
               c_loc(capnp__sb2(src%off)), int(nbytes, c_size_t))
         end if
         if (src%pwords <= 0) return
         q%depth = src%depth
         if (.not. associated(src%msg)) return
         call copy_struct_rec(msg, src%msg, src%seg, src%off, src%dwords, &
                              src%pwords, q%seg, q%off, depth, err, caps, &
                              src_ncaps, note)
      else if (src%kind == CAPNP_PK_LIST) then
         if (is_plain_list(src)) then
            q = copy_plain_list(msg, src, from_seg, err)
            return
         end if
         if (src%esize == CAPNP_SZ_PTR) then
            if (src%nelem > 0_int64 .and. associated(src%msg)) then
               if (.not. seg_in_table(src%msg, src%seg)) then
                  err = CAPNP_ERR_BOUNDS
                  return
               end if
            end if
            q = capnp_new_list(msg, CAPNP_SZ_PTR, src%nelem, err, from_seg)
            if (err /= CAPNP_OK) return
            q%depth = src%depth
            do j = 0, int(src%nelem) - 1
               call copy_one(msg, src, q, j, depth, err, caps, src_ncaps, note)
               if (err /= CAPNP_OK) return
            end do
         else if (src%esize == CAPNP_SZ_COMPOSITE) then
            nbytes = min(int(src%dwords, int64)*8_int64, (data_bits(src) + 7_int64)/8_int64)
            if ((nbytes > 0_int64 .or. src%pwords > 0) .and. src%nelem > 0_int64 .and. &
                associated(src%msg)) then
               if (.not. seg_in_table(src%msg, src%seg)) then
                  err = CAPNP_ERR_BOUNDS
                  return
               end if
            end if
            q = capnp_new_composite_list(msg, src%nelem, src%dwords, src%pwords, &
                                         err, from_seg)
            if (err /= CAPNP_OK) return
            if (nbytes > 0_int64 .and. src%nelem > 0_int64 .and. associated(src%msg)) then
               do i = 0_int64, src%nelem - 1_int64
                  call capnp_message_table(q%msg, capnp__s1)
                  call capnp_seg_view(capnp__s1(q%seg), capnp__sb1, q%msg)
                  call capnp_message_table(src%msg, capnp__s1)
                  call capnp_seg_view(capnp__s1(src%seg), capnp__sb2, src%msg)
                  call capnp_memcpy( &
                     c_loc(capnp__sb1(q%off + i*int(src%dwords + src%pwords, int64)*8_int64)), &
                     c_loc(capnp__sb2(src%off + i*int(src%dwords + src%pwords, int64)*8_int64)), &
                     int(nbytes, c_size_t))
               end do
            end if
            q%depth = src%depth
            do i = 0_int64, src%nelem - 1_int64
               if (.not. associated(src%msg)) cycle
               call copy_struct_rec(msg, src%msg, src%seg, &
                    src%off + i*int(src%dwords + src%pwords, int64)*8_int64, &
                    src%dwords, src%pwords, q%seg, &
                    q%off + i*int(q%dwords + q%pwords, int64)*8_int64, &
                    depth, err, caps, src_ncaps, note)
               if (err /= CAPNP_OK) return
            end do
         end if
      end if
   end function copy_fast

   !> Copy the pointer section of a struct whose data bytes are already in
   !> the destination. A near struct is allocated and copied here, and its
   !> own pointers recurse. Every other word goes through copy_one.
   recursive subroutine copy_struct_rec(msg, srcmsg, sseg, soff, sdw, spw, &
                                        dseg, doff, depth, err, caps, &
                                        src_ncaps, note)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:), capnp__sb2(:)
      type(capnp_message_t), intent(inout), target :: msg, srcmsg
      integer, intent(in) :: sseg, sdw, spw, dseg, depth
      integer(int64), intent(in) :: soff, doff
      integer, intent(out) :: err
      type(mark_t), pointer, optional :: note
      integer(int64), allocatable, intent(inout), optional :: caps(:)
      integer(int64), intent(in), optional :: src_ncaps
      type(capnp_ptr_t) :: dst, made
      integer(int64) :: slot, w, at, need
      integer :: j, k, cdw, cpw, tseg
      err = CAPNP_OK
      if (spw <= 0) return
      dst = capnp_ptr_t()
      dst%msg => msg
      dst%live_gen = msg%live_gen
      dst%kind = CAPNP_PK_STRUCT
      dst%seg = dseg
      dst%off = doff
      dst%dwords = sdw
      dst%pwords = spw
      dst%depth = depth
      do j = 0, spw - 1
         if (sseg < 1 .or. sseg > srcmsg%nsegs) cycle
         slot = soff + int(sdw, int64)*8_int64 + int(j, int64)*8_int64
         call capnp_message_table(srcmsg, capnp__s1)
         if (slot < 0_int64 .or. slot + 8_int64 > capnp__s1(sseg)%len) cycle
         call capnp_message_table(srcmsg, capnp__s1)
         call capnp_seg_view(capnp__s1(sseg), capnp__sb1, srcmsg)
         w = cp_get_i64(capnp__sb1, slot)
         if (w == 0_int64) cycle
         k = wp_kind(w)
         cdw = 0
         cpw = 0
         at = 0_int64
         need = 0_int64
         if (k == CAPNP_WK_STRUCT .and. depth + 1 < fast_depth) then
            if (depth_exhausted(depth + 1, srcmsg, err)) then
               return
            end if
            cdw = wp_struct_dwords(w)
            cpw = wp_struct_pwords(w)
            need = int(cdw + cpw, int64)*8_int64
            at = clamp_target(srcmsg, sseg, &
                              slot + 8_int64 + int(wp_offset(w), int64)*8_int64)
            call capnp_message_table(srcmsg, capnp__s1)
            if (at >= 0_int64 .and. at + need <= capnp__s1(sseg)%len) then
               if (.not. charge(srcmsg, need, err)) then
                  return
               end if
               made = capnp_new_struct(msg, cdw, cpw, err, dseg)
               if (err /= CAPNP_OK) return
               if (cdw > 0) then
                  call capnp_message_table(msg, capnp__s1)
                  call capnp_seg_view(capnp__s1(made%seg), capnp__sb1, msg)
                  call capnp_message_table(srcmsg, capnp__s1)
                  call capnp_seg_view(capnp__s1(sseg), capnp__sb2, srcmsg)
                  call capnp_memcpy(c_loc(capnp__sb1(made%off)), &
                     c_loc(capnp__sb2(at)), &
                     int(int(cdw, int64)*8_int64, c_size_t))
               end if
               call capnp_setp(dst, j, made, err)
               if (err /= CAPNP_OK) return
               if (cpw > 0) then
                  call copy_struct_rec(msg, srcmsg, sseg, at, cdw, cpw, &
                                       made%seg, made%off, depth + 1, err, caps, &
                                       src_ncaps, note)
                  if (err /= CAPNP_OK) return
               end if
               cycle
            end if
         end if
         if (k == CAPNP_WK_FAR .and. .not. wp_far_two(w) .and. &
             depth + 1 < fast_depth) then
            if (copy_far_struct_slot(msg, srcmsg, dst, j, w, depth, err, &
                                     tseg, at, cdw, cpw, made)) then
               if (err /= CAPNP_OK) return
               if (cpw > 0) then
                  call copy_struct_rec(msg, srcmsg, tseg, at, cdw, cpw, &
                                       made%seg, made%off, depth + 1, err, caps, &
                                       src_ncaps, note)
                  if (err /= CAPNP_OK) return
               end if
               cycle
            end if
            if (err /= CAPNP_OK) return
         end if
         ! A near scalar list is one byte span. Bit lists stay on the
         ! general copy so the tail mask still runs.
         if (k == CAPNP_WK_LIST .and. depth + 1 < fast_depth) then
            cdw = wp_list_esize(w)
            if (cdw >= CAPNP_SZ_BYTE .and. cdw <= CAPNP_SZ_EIGHT) then
               cpw = capnp_list_step_bits(cdw)
               need = wp_list_count(w)
               if (cpw >= 0) then
                  at = clamp_target(srcmsg, sseg, slot + 8_int64 + &
                     int(wp_offset(w), int64)*8_int64)
                  slot = (need*int(cpw, int64) + 7_int64)/8_int64
                  call capnp_message_table(srcmsg, capnp__s1)
                  if (at >= 0_int64 .and. at + slot <= capnp__s1(sseg)%len) then
                     if (depth_exhausted(depth + 1, srcmsg, err)) then
                        return
                     end if
                     if (.not. charge(srcmsg, word_round(slot), err)) then
                        return
                     end if
                     made = capnp_new_list(msg, cdw, need, err, dseg)
                     if (err /= CAPNP_OK) return
                     if (slot > 0_int64) then
                        call capnp_message_table(msg, capnp__s1)
                        call capnp_seg_view(capnp__s1(made%seg), capnp__sb1, msg)
                        call capnp_message_table(srcmsg, capnp__s1)
                        call capnp_seg_view(capnp__s1(sseg), capnp__sb2, srcmsg)
                        call capnp_memcpy( &
                           c_loc(capnp__sb1(made%off)), &
                           c_loc(capnp__sb2(at)), &
                           int(slot, c_size_t))
                     end if
                     call capnp_setp(dst, j, made, err)
                     if (err /= CAPNP_OK) return
                     cycle
                  end if
               end if
            end if
         end if
         call copy_one_slot(msg, srcmsg, sseg, soff, sdw, spw, dseg, doff, &
                            j, depth, err, caps, src_ncaps, note)
         if (err /= CAPNP_OK) return
      end do
   end subroutine copy_struct_rec

   !> Copy one single-far pointer whose landing pad is a scalar list.
   !> The general resolver still handles every other word. A hit charges the
   !> landing pad and the list body, then copies the bytes.
   function copy_far_scalar(msg, src, dst, slot_i, w, depth, err) result(took)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:), capnp__sb2(:)
      type(capnp_message_t), intent(inout), target :: msg
      type(capnp_ptr_t), intent(in) :: src, dst
      integer, intent(in) :: slot_i, depth
      integer(int64), intent(in) :: w
      integer, intent(out) :: err
      logical :: took
      type(capnp_ptr_t) :: made
      integer(int64) :: tseg64, pad, land, at, need, cnt
      integer :: tseg, es, sb
      err = CAPNP_OK
      took = .false.
      if (wp_kind(w) /= CAPNP_WK_FAR .or. wp_far_two(w)) return
      if (.not. associated(src%msg)) return
      if (depth >= huge(0)) return
      if (.not. src%msg%is_builder .and. depth + 1 >= src%msg%depth_limit) return
      tseg64 = wp_far_seg(w)
      if (tseg64 < 0_int64 .or. tseg64 >= int(src%msg%nsegs, int64)) return
      tseg = int(tseg64) + 1
      pad = wp_far_off(w)*8_int64
      call capnp_message_table(src%msg, capnp__s1)
      if (capnp__s1(tseg)%len == 0_int64 .or. pad < 0_int64 .or. pad + 8_int64 > capnp__s1(tseg)%len) return
      call capnp_message_table(src%msg, capnp__s1)
      call capnp_seg_view(capnp__s1(tseg), capnp__sb1, src%msg)
      land = cp_get_i64(capnp__sb1, pad)
      if (wp_kind(land) /= CAPNP_WK_LIST) return
      es = wp_list_esize(land)
      ! Bit lists stay on the general copy so the tail mask still runs.
      if (es < CAPNP_SZ_BYTE .or. es > CAPNP_SZ_EIGHT) return
      sb = capnp_list_step_bits(es)
      cnt = wp_list_count(land)
      if (sb < 0) return
      at = clamp_target(src%msg, tseg, pad + 8_int64 + int(wp_offset(land), int64)*8_int64)
      need = (int(sb, int64)*cnt + 7_int64)/8_int64
      call capnp_message_table(src%msg, capnp__s1)
      if (at < 0_int64 .or. at + need > capnp__s1(tseg)%len) return
      ! One word of payload is the list this path copies. A longer body
      ! costs less on the general list copy, which already has the bytes.
      if (need > 8_int64) return
      if (.not. charge(src%msg, 8_int64, err)) then
         took = .true.
         return
      end if
      if (.not. charge(src%msg, word_round(need), err)) then
         took = .true.
         return
      end if
      made = capnp_new_list(msg, es, cnt, err, dst%seg)
      if (err /= CAPNP_OK) then
         took = .true.
         return
      end if
      if (need > 0_int64) then
         call capnp_message_table(made%msg, capnp__s1)
         call capnp_seg_view(capnp__s1(made%seg), capnp__sb1, made%msg)
         call capnp_message_table(src%msg, capnp__s1)
         call capnp_seg_view(capnp__s1(tseg), capnp__sb2, src%msg)
         capnp__sb1(made%off:made%off + need - 1_int64) = &
            capnp__sb2(at:at + need - 1_int64)
      end if
      call capnp_setp(dst, slot_i, made, err)
      took = .true.
   end function copy_far_scalar

   !> Copy one single-far pointer whose landing pad is a struct with no
   !> pointer section. A struct that has pointers stays on the general copy.
   function copy_far_data_struct(msg, src, dst, slot_i, w, depth, err) result(took)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:), capnp__sb2(:)
      type(capnp_message_t), intent(inout), target :: msg
      type(capnp_ptr_t), intent(in) :: src, dst
      integer, intent(in) :: slot_i, depth
      integer(int64), intent(in) :: w
      integer, intent(out) :: err
      logical :: took
      type(capnp_ptr_t) :: made
      integer(int64) :: tseg64, pad, land, at, need
      integer :: tseg, dw, pw
      err = CAPNP_OK
      took = .false.
      if (wp_kind(w) /= CAPNP_WK_FAR .or. wp_far_two(w)) return
      if (.not. associated(src%msg)) return
      if (depth >= huge(0)) return
      if (.not. src%msg%is_builder .and. depth + 1 >= src%msg%depth_limit) return
      tseg64 = wp_far_seg(w)
      if (tseg64 < 0_int64 .or. tseg64 >= int(src%msg%nsegs, int64)) return
      tseg = int(tseg64) + 1
      pad = wp_far_off(w)*8_int64
      call capnp_message_table(src%msg, capnp__s1)
      if (capnp__s1(tseg)%len == 0_int64 .or. pad < 0_int64 .or. pad + 8_int64 > capnp__s1(tseg)%len) return
      call capnp_message_table(src%msg, capnp__s1)
      call capnp_seg_view(capnp__s1(tseg), capnp__sb1, src%msg)
      land = cp_get_i64(capnp__sb1, pad)
      if (wp_kind(land) /= CAPNP_WK_STRUCT) return
      dw = wp_struct_dwords(land)
      pw = wp_struct_pwords(land)
      if (pw /= 0) return
      at = clamp_target(src%msg, tseg, &
                        pad + 8_int64 + int(wp_offset(land), int64)*8_int64)
      need = int(dw, int64)*8_int64
      call capnp_message_table(src%msg, capnp__s1)
      if (at < 0_int64 .or. at + need > capnp__s1(tseg)%len) return
      if (.not. charge(src%msg, 8_int64, err)) then
         took = .true.
         return
      end if
      if (.not. charge(src%msg, need, err)) then
         took = .true.
         return
      end if
      made = capnp_new_struct(msg, dw, 0, err, dst%seg)
      if (err /= CAPNP_OK) then
         took = .true.
         return
      end if
      if (need > 0_int64) then
         call capnp_message_table(msg, capnp__s1)
         call capnp_seg_view(capnp__s1(made%seg), capnp__sb1, msg)
         call capnp_message_table(src%msg, capnp__s1)
         call capnp_seg_view(capnp__s1(tseg), capnp__sb2, src%msg)
         call capnp_memcpy(c_loc(capnp__sb1(made%off)), &
            c_loc(capnp__sb2(at)), int(need, c_size_t))
      end if
      call capnp_setp(dst, slot_i, made, err)
      took = .true.
   end function copy_far_data_struct

   !> Copy one double-far pointer whose tag is a struct with no pointer
   !> section. A miss leaves the error unset so the general copy reports it.
   function copy_dfar_data_struct(msg, src, dst, slot_i, w, depth, err) result(took)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:), capnp__sb2(:)
      type(capnp_message_t), intent(inout), target :: msg
      type(capnp_ptr_t), intent(in) :: src, dst
      integer, intent(in) :: slot_i, depth
      integer(int64), intent(in) :: w
      integer, intent(out) :: err
      logical :: took
      type(capnp_ptr_t) :: made
      integer(int64) :: tseg64, pad, w0, tag, at, need, oseg64
      integer :: tseg, oseg, dw
      err = CAPNP_OK
      took = .false.
      if (wp_kind(w) /= CAPNP_WK_FAR .or. .not. wp_far_two(w)) return
      if (.not. associated(src%msg)) return
      if (depth >= huge(0)) return
      if (.not. src%msg%is_builder .and. depth + 1 >= src%msg%depth_limit) return
      tseg64 = wp_far_seg(w)
      if (tseg64 < 0_int64 .or. tseg64 >= int(src%msg%nsegs, int64)) return
      tseg = int(tseg64) + 1
      pad = wp_far_off(w)*8_int64
      call capnp_message_table(src%msg, capnp__s1)
      if (capnp__s1(tseg)%len == 0_int64 .or. pad < 0_int64 .or. pad + 16_int64 > capnp__s1(tseg)%len) return
      call capnp_message_table(src%msg, capnp__s1)
      call capnp_seg_view(capnp__s1(tseg), capnp__sb1, src%msg)
      w0 = cp_get_i64(capnp__sb1, pad)
      call capnp_message_table(src%msg, capnp__s1)
      call capnp_seg_view(capnp__s1(tseg), capnp__sb1, src%msg)
      tag = cp_get_i64(capnp__sb1, pad + 8_int64)
      if (wp_kind(tag) /= CAPNP_WK_STRUCT) return
      if (wp_struct_pwords(tag) /= 0) return
      if (wp_kind(w0) /= CAPNP_WK_FAR) return
      oseg64 = wp_far_seg(w0)
      if (oseg64 < 0_int64 .or. oseg64 >= int(src%msg%nsegs, int64)) return
      oseg = int(oseg64) + 1
      call capnp_message_table(src%msg, capnp__s1)
      if (capnp__s1(oseg)%len == 0_int64) return
      at = clamp_target(src%msg, oseg, wp_far_off(w0)*8_int64)
      dw = wp_struct_dwords(tag)
      need = int(dw, int64)*8_int64
      call capnp_message_table(src%msg, capnp__s1)
      if (at < 0_int64 .or. at + need > capnp__s1(oseg)%len) return
      if (.not. charge(src%msg, 16_int64, err)) then
         took = .true.
         return
      end if
      if (.not. charge(src%msg, need, err)) then
         took = .true.
         return
      end if
      made = capnp_new_struct(msg, dw, 0, err, dst%seg)
      if (err /= CAPNP_OK) then
         took = .true.
         return
      end if
      if (need > 0_int64) then
         call capnp_message_table(msg, capnp__s1)
         call capnp_seg_view(capnp__s1(made%seg), capnp__sb1, msg)
         call capnp_message_table(src%msg, capnp__s1)
         call capnp_seg_view(capnp__s1(oseg), capnp__sb2, src%msg)
         call capnp_memcpy(c_loc(capnp__sb1(made%off)), &
            c_loc(capnp__sb2(at)), int(need, c_size_t))
      end if
      call capnp_setp(dst, slot_i, made, err)
      took = .true.
   end function copy_dfar_data_struct

   !> Copy pointer slot j the way copyPointer copies one child.
   recursive subroutine copy_one(msg, src, dst, slot_i, depth, err, caps, src_ncaps, note)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_message_t), intent(inout), target :: msg
      type(capnp_ptr_t), intent(in) :: src, dst
      integer, intent(in) :: slot_i, depth
      integer, intent(out) :: err
      type(mark_t), pointer, optional :: note
      integer(int64), allocatable, intent(inout), optional :: caps(:)
      integer(int64), intent(in), optional :: src_ncaps
      type(capnp_ptr_t) :: child, made
      integer(int64) :: slot, w, idx
      integer :: child_seg
      err = CAPNP_OK
      if (.not. associated(src%msg)) return
      if (src%seg < 1 .or. src%seg > src%msg%nsegs) return
      slot = src%off + int(src%dwords, int64)*8_int64 + int(slot_i, int64)*8_int64
      call capnp_message_table(src%msg, capnp__s1)
      if (slot < 0_int64 .or. slot + 8_int64 > capnp__s1(src%seg)%len) return
      call capnp_message_table(src%msg, capnp__s1)
      call capnp_seg_view(capnp__s1(src%seg), capnp__sb1, src%msg)
      w = cp_get_i64(capnp__sb1, slot)
      if (w == 0_int64) return
      ! A near word never enters the far copy. A double far whose tag is
      ! a struct with pointers stays on the general resolver.
      if (wp_kind(w) == CAPNP_WK_FAR) then
         if (wp_far_two(w)) then
            if (copy_dfar_data_struct(msg, src, dst, slot_i, w, depth, err)) &
               return
         else
            if (copy_far_scalar(msg, src, dst, slot_i, w, depth, err)) return
            if (copy_far_data_struct(msg, src, dst, slot_i, w, depth, err)) &
               return
         end if
      end if
      if (wp_kind(w) == CAPNP_WK_CAP .and. ibits(w, 2, 30) == 0_int64) then
         idx = wp_cap_index(w)
         if (present(src_ncaps)) then
            if (idx < 0_int64 .or. idx >= src_ncaps) then
               err = -ck_cap
               return
            end if
         end if
         made = capnp_ptr_t()
         made%msg => msg
         made%live_gen = msg%live_gen
         made%kind = CAPNP_PK_CAP
         made%capidx = idx
         if (present(caps)) then
            made%capidx = int(size(caps), int64)
            call append_cap(caps, idx, err)
            if (err /= CAPNP_OK) return
         end if
         call capnp_setp(dst, slot_i, made, err)
         return
      end if
      child = getp_impl(src, slot_i, err, .true., note=note, &
                        far_first=.true.)
      if (err /= CAPNP_OK) return
      if (child%kind == CAPNP_PK_NULL) return
      child_seg = dst%seg
      made = copy_fast(msg, child, depth + 1, child_seg, err, caps, src_ncaps, note)
      if (err /= CAPNP_OK) return
      if (made%kind == CAPNP_PK_NULL) return
      call capnp_setp(dst, slot_i, made, err)
   end subroutine copy_one

   !> Pointer-following half of copy. A one-pointer struct is followed
   !> in place. 1024 resume frames stay in a local array of this call.
   !> A nest past that array uses the heap and releases it before this
   !> function returns, including when the walk stops on an error.
   recursive function copy_walk(msg, src, depth, from_seg, err, caps, src_ncaps, note) result(q)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:), capnp__sb2(:), capnp__sb3(:), capnp__sb4(:)
      type(capnp_message_t), intent(inout), target :: msg
      type(capnp_ptr_t), intent(in) :: src
      integer, intent(in) :: depth, from_seg
      integer, intent(out) :: err
      type(mark_t), pointer, optional :: note
      integer(int64), allocatable, intent(inout), optional :: caps(:)
      integer(int64), intent(in), optional :: src_ncaps
      integer, parameter :: inl_n = 1024
      integer, parameter :: sk_struct = 1, sk_comp = 2, sk_list = 3
      type :: scan
         integer :: kind
         integer :: src_seg
         integer :: src_dep
         integer :: src_dw
         integer :: src_pw
         integer :: walk
         integer :: dst_seg
         integer :: dst_dw
         integer :: dst_pw
         integer(int64) :: src_off
         integer(int64) :: dst_off
         integer(int64) :: idx
         integer(int64) :: n
      end type scan
      type(scan) :: inl(inl_n), fr
      type(scan), allocatable :: hp(:)
      type(capnp_message_t), pointer :: srcmsg
      type(capnp_ptr_t) :: q, cur, nxt, child, newp, elem
      integer :: sp, hcap, walk, from_here, sb, live, nlive, jj
      integer :: lk_kind, lk_seg, lk_dw, lk_pw, lk_esize, lk_slot
      integer(int64) :: lk_off, lk_nelem, nptr, nb, slotw
      logical :: finished, use_hp, pending, have_root, blocked
      err = CAPNP_OK
      q = capnp_ptr_t()
      finished = .false.
      use_hp = .false.
      pending = .false.
      have_root = .false.
      sp = 0
      hcap = 0
      walk = depth
      from_here = from_seg
      cur = src
      srcmsg => null()
      if (associated(src%msg)) srcmsg => src%msg
      copy_scan: do
         if (finished) exit
         do
            if (cur%esize /= unread_esize) exit
            call open_pending(cur, nxt, err, note=note, far_first=.true.)
            if (err /= CAPNP_OK) exit copy_scan
            cur = nxt
         end do
         if (cur%kind == CAPNP_PK_NULL) then
            pending = .false.
            call pull()
            cycle
         end if
         if (cur%kind == CAPNP_PK_CAP) then
            call emit_cap(cur%capidx)
            if (err /= CAPNP_OK) exit copy_scan
            call pull()
            cycle
         end if
         if (cur%kind == CAPNP_PK_STRUCT .or. cur%kind == CAPNP_PK_LIST) then
            if (associated(cur%msg)) then
               blocked = size_blocked(cur%msg, walk)
            else
               blocked = size_blocked(msg, walk)
            end if
            if (blocked) then
               err = CAPNP_ERR_DEPTH
               exit copy_scan
            end if
         end if
         select case (cur%kind)
         case (CAPNP_PK_STRUCT)
            newp = capnp_new_struct(msg, cur%dwords, cur%pwords, err, from_here)
            if (err /= CAPNP_OK) exit copy_scan
            call copy_struct_bytes(newp, cur)
            call link_and_root(newp)
            if (finished .or. err /= CAPNP_OK) exit copy_scan
            if (cur%pwords <= 0) then
               call pull()
            else
               live = 0; nlive = 1
               if (cur%pwords > 1) then
                  nlive = 0
                  do jj = 0, cur%pwords - 1
                     slotw = cur%off + int(cur%dwords, int64)*8_int64 + int(jj, int64)*8_int64
                     call capnp_message_table(cur%msg, capnp__s1)
                     if (.not. associated(capnp__s1) .or. cur%seg < 1 .or. &
                         cur%seg > cur%msg%nsegs .or. cur%seg > size(capnp__s1)) then
                        err = CAPNP_ERR_BOUNDS
                        exit copy_scan
                     end if
                     if (slotw < 0_int64 .or. slotw + 8_int64 > capnp__s1(cur%seg)%len) then
                        nlive = 2; exit
                     end if
                     call capnp_message_table(cur%msg, capnp__s1)
                     call capnp_seg_view(capnp__s1(cur%seg), capnp__sb1, cur%msg)
                     if (cp_get_i64(capnp__sb1(slotw:slotw + 7), 0_int64) /= 0_int64) then
                        nlive = nlive + 1; live = jj
                        if (nlive > 1) exit
                     end if
                  end do
               end if
               if (nlive > 1) then
                  call fill_struct(fr, cur, newp, walk, int(cur%pwords, int64))
                  call push_scan(fr)
                  if (err /= CAPNP_OK) exit copy_scan
                  call pull()
               else if (nlive == 0) then
                  call pull()
               else
                  child = getp_impl(cur, live, err, .true., note=note, &
                                    far_first=.true.)
                  if (err /= CAPNP_OK) exit copy_scan
                  call take_one(child, newp, live, .false.)
                  if (err /= CAPNP_OK) exit copy_scan
               end if
            end if
         case (CAPNP_PK_LIST)
            if (cur%esize == CAPNP_SZ_COMPOSITE) then
               newp = capnp_new_composite_list(msg, cur%nelem, cur%dwords, cur%pwords, err, &
                                               from_here)
               if (err /= CAPNP_OK) exit copy_scan
               call copy_element_bytes(newp, cur)
               call link_and_root(newp)
               if (finished .or. err /= CAPNP_OK) exit copy_scan
               if (cur%pwords <= 0 .or. cur%nelem <= 0_int64) then
                  call pull()
               else
                  nptr = cur%nelem*int(cur%pwords, int64)
                  if (nptr == 1_int64) then
                     elem = element_at(cur, 0_int64)
                     child = getp_impl(elem, 0, err, .true., note=note, far_first=.true.)
                     if (err /= CAPNP_OK) exit copy_scan
                     call take_one(child, newp, 0, .false.)
                     if (err /= CAPNP_OK) exit copy_scan
                  else
                     call fill_struct(fr, cur, newp, walk, nptr)
                     fr%kind = sk_comp
                     call push_scan(fr)
                     if (err /= CAPNP_OK) exit copy_scan
                     call pull()
                  end if
               end if
            else if (cur%esize == CAPNP_SZ_PTR) then
               newp = capnp_new_list(msg, CAPNP_SZ_PTR, cur%nelem, err, from_here)
               if (err /= CAPNP_OK) exit copy_scan
               call link_and_root(newp)
               if (finished .or. err /= CAPNP_OK) exit copy_scan
               if (cur%nelem <= 0_int64) then
                  call pull()
               else if (cur%nelem == 1_int64) then
                  child = getp_impl(cur, 0, err, .true., note=note, far_first=.true.)
                  if (err /= CAPNP_OK) exit copy_scan
                  call take_one(child, newp, 0, .true.)
                  if (err /= CAPNP_OK) exit copy_scan
               else
                  call fill_list(fr, cur, newp, walk)
                  call push_scan(fr)
                  if (err /= CAPNP_OK) exit copy_scan
                  call pull()
               end if
            else
               sb = capnp_list_step_bits(cur%esize)
               if (sb < 0) then
                  err = CAPNP_ERR_KIND
                  exit copy_scan
               end if
               newp = capnp_new_list(msg, cur%esize, cur%nelem, err, from_here)
               if (err /= CAPNP_OK) exit copy_scan
               call link_and_root(newp)
               if (finished .or. err /= CAPNP_OK) exit copy_scan
               nb = (int(sb, int64)*cur%nelem + 7_int64)/8_int64
               if (nb > 0_int64 .and. associated(cur%msg)) then
                  if (.not. seg_in_table(cur%msg, cur%seg)) then
                     err = CAPNP_ERR_BOUNDS
                     exit copy_scan
                  end if
                  call capnp_message_table(newp%msg, capnp__s1)
                  call capnp_seg_view(capnp__s1(newp%seg), capnp__sb2, newp%msg)
                  call capnp_message_table(cur%msg, capnp__s1)
                  call capnp_seg_view(capnp__s1(cur%seg), capnp__sb1, cur%msg)
                  capnp__sb2(newp%off:newp%off + nb - 1) = &
                     capnp__sb1(cur%off:cur%off + nb - 1)
               end if
               ! layout.c++ setListPointer (1.4.0 lines 1868-1874) masks the
               ! leftover bits of a bit list after the byte copy.
               if (cur%esize == CAPNP_SZ_BIT .and. mod(cur%nelem, 8_int64) /= 0_int64) then
                  call capnp_message_table(newp%msg, capnp__s1)
                  call capnp_seg_view(capnp__s1(newp%seg), capnp__sb2, newp%msg)
                  capnp__sb2(newp%off + nb - 1_int64) = int(iand( &
                     int(capnp__sb2(newp%off + nb - 1_int64), int32), &
                     ishft(1_int32, int(mod(cur%nelem, 8_int64))) - 1_int32), int8)
               end if
               call pull()
            end if
         case default
            pending = .false.
            call pull()
         end select
      end do copy_scan
      if (allocated(hp)) deallocate (hp)

   contains

      subroutine take_one(got, parent, slot, as_list)
         type(capnp_ptr_t), intent(in) :: got, parent
         integer, intent(in) :: slot
         logical, intent(in) :: as_list
         if (got%kind == CAPNP_PK_NULL) then
            call pull()
            return
         end if
         if (walk >= huge(0) .and. got%kind /= CAPNP_PK_CAP) then
            err = CAPNP_ERR_DEPTH
            finished = .true.
            return
         end if
         if (as_list) then
            call arm_list(parent%seg, parent%off, parent%nelem, slot, parent%seg)
         else
            call arm_struct(parent%seg, parent%off, parent%dwords, parent%pwords, slot, &
                            parent%seg)
         end if
         if (got%kind == CAPNP_PK_CAP) then
            call emit_cap(got%capidx)
            if (err /= CAPNP_OK) then
               finished = .true.
               return
            end if
            call pull()
            return
         end if
         cur = got
         walk = walk + 1
      end subroutine take_one

      subroutine fill_struct(f, from, dst, src_walk, count)
         type(scan), intent(out) :: f
         type(capnp_ptr_t), intent(in) :: from, dst
         integer, intent(in) :: src_walk
         integer(int64), intent(in) :: count
         f%kind = sk_struct
         f%src_seg = from%seg
         f%src_off = from%off
         f%src_dep = from%depth
         f%src_dw = from%dwords
         f%src_pw = from%pwords
         f%dst_seg = dst%seg
         f%dst_off = dst%off
         f%dst_dw = dst%dwords
         f%dst_pw = dst%pwords
         f%walk = src_walk
         f%idx = 0_int64
         f%n = count
      end subroutine fill_struct

      subroutine fill_list(f, from, dst, src_walk)
         type(scan), intent(out) :: f
         type(capnp_ptr_t), intent(in) :: from, dst
         integer, intent(in) :: src_walk
         f%kind = sk_list
         f%src_seg = from%seg
         f%src_off = from%off
         f%src_dep = from%depth
         f%src_dw = 0
         f%src_pw = 0
         f%dst_seg = dst%seg
         f%dst_off = dst%off
         f%dst_dw = 0
         f%dst_pw = 0
         f%walk = src_walk
         f%idx = 0_int64
         f%n = from%nelem
      end subroutine fill_list

      function element_at(from, which) result(el)
         type(capnp_ptr_t), intent(in) :: from
         integer(int64), intent(in) :: which
         type(capnp_ptr_t) :: el
         el = capnp_ptr_t()
         if (associated(srcmsg)) then
            el%msg => srcmsg
            el%live_gen = srcmsg%live_gen
         end if
         el%kind = CAPNP_PK_STRUCT
         el%seg = from%seg
         el%dwords = from%dwords
         el%pwords = from%pwords
         el%depth = from%depth
         el%off = from%off + which*int(from%dwords + from%pwords, int64)*8_int64
      end function element_at

      subroutine copy_struct_bytes(dst, from)
         type(capnp_segment_t), pointer :: capnp__s1(:)
         type(capnp_ptr_t), intent(in) :: dst, from
         integer(int64) :: nbytes
         nbytes = min(int(dst%dwords, int64)*8_int64, (data_bits(from) + 7_int64)/8_int64)
         if (nbytes > 0_int64 .and. associated(from%msg)) then
            if (.not. seg_in_table(from%msg, from%seg)) then
               err = CAPNP_ERR_BOUNDS
               return
            end if
            call capnp_message_table(dst%msg, capnp__s1)
            call capnp_seg_view(capnp__s1(dst%seg), capnp__sb3, dst%msg)
            call capnp_message_table(from%msg, capnp__s1)
            call capnp_seg_view(capnp__s1(from%seg), capnp__sb4, from%msg)
            capnp__sb3(dst%off:dst%off + nbytes - 1) = &
               capnp__sb4(from%off:from%off + nbytes - 1)
         end if
      end subroutine copy_struct_bytes

      subroutine copy_element_bytes(dst, from)
         type(capnp_segment_t), pointer :: capnp__s1(:)
         type(capnp_ptr_t), intent(in) :: dst, from
         integer(int64) :: nbytes, stride, i
         nbytes = min(int(dst%dwords, int64)*8_int64, (data_bits(from) + 7_int64)/8_int64)
         stride = int(from%dwords + from%pwords, int64)*8_int64
         if (nbytes <= 0_int64 .or. from%nelem <= 0_int64 .or. .not. associated(from%msg)) return
         if (.not. seg_in_table(from%msg, from%seg)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         call capnp_message_table(dst%msg, capnp__s1)
         call capnp_seg_view(capnp__s1(dst%seg), capnp__sb3, dst%msg)
         call capnp_message_table(from%msg, capnp__s1)
         call capnp_seg_view(capnp__s1(from%seg), capnp__sb4, from%msg)
         do i = 0_int64, from%nelem - 1_int64
            capnp__sb3(dst%off + i*stride:dst%off + i*stride + nbytes - 1) = &
               capnp__sb4(from%off + i*stride:from%off + i*stride + nbytes - 1)
         end do
      end subroutine copy_element_bytes

      subroutine arm_struct(seg, off, dw, pw, slot, near)
         integer, intent(in) :: seg, dw, pw, slot, near
         integer(int64), intent(in) :: off
         pending = .true.
         lk_kind = CAPNP_PK_STRUCT
         lk_seg = seg
         lk_off = off
         lk_dw = dw
         lk_pw = pw
         lk_esize = -1
         lk_nelem = 0_int64
         lk_slot = slot
         from_here = near
      end subroutine arm_struct

      subroutine arm_list(seg, off, nelem, slot, near)
         integer, intent(in) :: seg, slot, near
         integer(int64), intent(in) :: off, nelem
         pending = .true.
         lk_kind = CAPNP_PK_LIST
         lk_seg = seg
         lk_off = off
         lk_dw = 0
         lk_pw = 0
         lk_esize = CAPNP_SZ_PTR
         lk_nelem = nelem
         lk_slot = slot
         from_here = near
      end subroutine arm_list

      subroutine apply_link(childp)
         type(capnp_ptr_t), intent(in) :: childp
         type(capnp_ptr_t) :: host
         if (.not. pending) return
         host = capnp_ptr_t()
         host%msg => msg
         host%live_gen = msg%live_gen
         host%kind = lk_kind
         host%seg = lk_seg
         host%off = lk_off
         host%dwords = lk_dw
         host%pwords = lk_pw
         host%esize = lk_esize
         host%nelem = lk_nelem
         call capnp_setp(host, lk_slot, childp, err)
         pending = .false.
      end subroutine apply_link

      subroutine link_and_root(newobj)
         type(capnp_ptr_t), intent(in) :: newobj
         if (pending) call apply_link(newobj)
         if (err /= CAPNP_OK) then
            finished = .true.
            return
         end if
         if (.not. have_root) then
            q = newobj
            have_root = .true.
         end if
         pending = .false.
         from_here = newobj%seg
      end subroutine link_and_root

      subroutine emit_cap(capidx)
         integer(int64), value :: capidx
         type(capnp_ptr_t) :: made
         if (present(src_ncaps)) then
            if (capidx < 0_int64 .or. capidx >= src_ncaps) then
               err = -ck_cap
               return
            end if
         end if
         made = capnp_ptr_t()
         made%msg => msg
         made%live_gen = msg%live_gen
         made%kind = CAPNP_PK_CAP
         made%capidx = capidx
         if (present(caps)) then
            made%capidx = int(size(caps), int64)
            call append_cap(caps, capidx, err)
            if (err /= CAPNP_OK) return
         end if
         if (pending) call apply_link(made)
         if (err /= CAPNP_OK) return
         if (.not. have_root) then
            q = made
            have_root = .true.
         end if
         pending = .false.
      end subroutine emit_cap

      subroutine push_scan(f)
         type(scan), intent(in) :: f
         type(scan), allocatable :: tmp(:)
         integer :: stat
         sp = sp + 1
         if (.not. use_hp) then
            if (sp <= inl_n) then
               inl(sp) = f
               return
            end if
            allocate (hp(inl_n*2), stat=stat)
            if (stat /= 0) then
               err = CAPNP_ERR_ALLOC
               finished = .true.
               return
            end if
            hp(1:inl_n) = inl(1:inl_n)
            hcap = inl_n*2
            use_hp = .true.
         else if (sp > hcap) then
            allocate (tmp(hcap*2), stat=stat)
            if (stat /= 0) then
               err = CAPNP_ERR_ALLOC
               finished = .true.
               return
            end if
            tmp(1:hcap) = hp(1:hcap)
            call move_alloc(tmp, hp)
            hcap = hcap*2
         end if
         hp(sp) = f
      end subroutine push_scan

      subroutine load_scan(f)
         type(scan), intent(out) :: f
         if (use_hp) then
            f = hp(sp)
         else
            f = inl(sp)
         end if
      end subroutine load_scan

      subroutine save_scan(f)
         type(scan), intent(in) :: f
         if (use_hp) then
            hp(sp) = f
         else
            inl(sp) = f
         end if
      end subroutine save_scan

      subroutine arm_frame(f, at)
         type(scan), intent(in) :: f
         integer(int64), intent(in) :: at
         integer(int64) :: pw, e, stride
         integer :: j
         select case (f%kind)
         case (sk_struct)
            call arm_struct(f%dst_seg, f%dst_off, f%dst_dw, f%dst_pw, int(at), f%dst_seg)
         case (sk_comp)
            pw = int(f%src_pw, int64)
            if (pw <= 0_int64) return
            e = at/pw
            j = int(mod(at, pw))
            stride = int(f%dst_dw + f%dst_pw, int64)*8_int64
            call arm_struct(f%dst_seg, f%dst_off + e*stride, f%dst_dw, f%dst_pw, j, f%dst_seg)
         case (sk_list)
            call arm_list(f%dst_seg, f%dst_off, f%n, int(at), f%dst_seg)
         end select
      end subroutine arm_frame

      function child_at(f, at) result(out)
         type(scan), intent(in) :: f
         integer(int64), intent(in) :: at
         type(capnp_ptr_t) :: out, host
         integer(int64) :: pw, e
         integer :: j
         out = capnp_ptr_t()
         host = capnp_ptr_t()
         if (associated(srcmsg)) then
            host%msg => srcmsg
            host%live_gen = srcmsg%live_gen
         end if
         select case (f%kind)
         case (sk_struct)
            host%kind = CAPNP_PK_STRUCT
            host%seg = f%src_seg
            host%off = f%src_off
            host%dwords = f%src_dw
            host%pwords = f%src_pw
            host%depth = f%src_dep
            out = getp_impl(host, int(at), err, .true., note=note, far_first=.true.)
         case (sk_comp)
            pw = int(f%src_pw, int64)
            if (pw <= 0_int64) return
            e = at/pw
            j = int(mod(at, pw))
            host%kind = CAPNP_PK_STRUCT
            host%seg = f%src_seg
            host%dwords = f%src_dw
            host%pwords = f%src_pw
            host%depth = f%src_dep
            host%off = f%src_off + e*int(f%src_dw + f%src_pw, int64)*8_int64
            out = getp_impl(host, j, err, .true., note=note, far_first=.true.)
         case (sk_list)
            host%kind = CAPNP_PK_LIST
            host%seg = f%src_seg
            host%off = f%src_off
            host%esize = CAPNP_SZ_PTR
            host%nelem = f%n
            host%depth = f%src_dep
            out = getp_impl(host, int(at), err, .true., note=note, far_first=.true.)
         case default
            err = CAPNP_ERR_KIND
         end select
      end function child_at

      subroutine pull()
         type(scan) :: f
         type(capnp_ptr_t) :: nxt_child
         integer :: parent_walk
         integer(int64) :: at
         do
            if (sp < 1) then
               finished = .true.
               return
            end if
            call load_scan(f)
            if (f%idx >= f%n) then
               sp = sp - 1
               cycle
            end if
            at = f%idx
            nxt_child = child_at(f, at)
            if (err /= CAPNP_OK) then
               finished = .true.
               return
            end if
            f%idx = at + 1_int64
            parent_walk = f%walk
            if (f%idx >= f%n) then
               sp = sp - 1
            else
               call save_scan(f)
            end if
            if (nxt_child%kind == CAPNP_PK_NULL) cycle
            if (parent_walk >= huge(0) .and. nxt_child%kind /= CAPNP_PK_CAP) then
               err = CAPNP_ERR_DEPTH
               finished = .true.
               return
            end if
            call arm_frame(f, at)
            if (nxt_child%kind == CAPNP_PK_CAP) then
               call emit_cap(nxt_child%capidx)
               if (err /= CAPNP_OK) then
                  finished = .true.
                  return
               end if
               cycle
            end if
            cur = nxt_child
            walk = parent_walk + 1
            return
         end do
      end subroutine pull
   end function copy_walk

   !> Widen a builder struct or struct list. A bit list is CAPNP_ERR_KIND.
   recursive subroutine capnp_upgrade(host, slot, obj, dwords, pwords, err, as_list)
      type(capnp_ptr_t), intent(in) :: host
      integer, intent(in) :: slot
      type(capnp_ptr_t), intent(inout) :: obj
      integer, intent(in) :: dwords, pwords
      integer, intent(out) :: err
      logical, intent(in), optional :: as_list
      type(capnp_ptr_t) :: rh, ro
      logical :: list_mode
      if (host%esize == unread_esize .or. obj%esize == unread_esize) then
         if (slot >= 0) then
            if (.not. associated(host%msg)) then
               err = CAPNP_ERR_ARG
               return
            end if
            if (host%seg < 1 .or. host%seg > host%msg%nsegs) then
               err = CAPNP_ERR_SEGMENT
               return
            end if
         end if
         if (host%esize == unread_esize) then
            if (stale_handle(host)) then
               err = CAPNP_ERR_BOUNDS
               return
            end if
         end if
         if (obj%esize == unread_esize .and. obj%kind /= CAPNP_PK_NULL) then
            if (stale_handle(obj)) then
               err = CAPNP_ERR_BOUNDS
               return
            end if
         end if
         call open_pending(host, rh, err)
         if (err /= CAPNP_OK) return
         if (obj%esize == unread_esize) then
            call open_pending(obj, ro, err)
            if (err /= CAPNP_OK) return
            obj = ro
         end if
         call capnp_upgrade(rh, slot, obj, dwords, pwords, err, as_list)
         return
      end if
      err = CAPNP_OK
      list_mode = .false.
      if (present(as_list)) list_mode = as_list
      if (.not. associated(obj%msg)) return
      if (.not. obj%msg%is_builder) return
      if (obj%frozen) return
      if (slot >= 0) then
         if (.not. associated(host%msg, obj%msg)) return
         if (host%frozen .or. host%kind /= CAPNP_PK_STRUCT) return
         if (slot >= host%pwords) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
      end if
      if (list_mode) then
         call upgrade_list(host, slot, obj, dwords, pwords, err)
      else
         call upgrade_struct(host, slot, obj, dwords, pwords, err)
      end if
   end subroutine capnp_upgrade

   !> Segment that holds the pointer word being replaced.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function upgrade_seg(host, slot) result(seg)
      type(capnp_ptr_t), intent(in) :: host
      integer, intent(in) :: slot
      integer :: seg
      seg = 1
      if (slot >= 0 .and. host%seg >= 1) seg = host%seg
   end function upgrade_seg

   !> Byte address of the pointer word `slot` names. The root is segment 1.
   subroutine upgrade_slot_at(host, slot, seg, off)
      type(capnp_ptr_t), intent(in) :: host
      integer, intent(in) :: slot
      integer, intent(out) :: seg
      integer(int64), intent(out) :: off
      if (slot < 0) then
         seg = 1
         off = 0_int64
      else
         seg = host%seg
         off = host%off + int(host%dwords, int64)*8_int64 + int(slot, int64)*8_int64
      end if
   end subroutine upgrade_slot_at

   !> Where a far pointer's landing pad sits. `has` is false for a near word.
   subroutine upgrade_pad_at(msg, seg, slot, pseg, poff, nbytes, has)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_message_t), intent(in) :: msg
      integer, intent(in) :: seg
      integer(int64), intent(in) :: slot
      integer, intent(out) :: pseg
      integer(int64), intent(out) :: poff, nbytes
      logical, intent(out) :: has
      integer(int64) :: w, tseg64
      has = .false.
      pseg = 0
      poff = 0_int64
      nbytes = 0_int64
      if (.not. span_ok(msg, seg, slot, 8_int64)) return
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(seg), capnp__sb1, msg)
      w = cp_get_i64(capnp__sb1, slot)
      if (wp_kind(w) /= CAPNP_WK_FAR) return
      tseg64 = wp_far_seg(w)
      if (tseg64 < 0_int64 .or. tseg64 >= int(msg%nsegs, int64)) return
      pseg = int(tseg64) + 1
      poff = wp_far_off(w)*8_int64
      nbytes = merge(16_int64, 8_int64, wp_far_two(w))
      if (.not. span_ok(msg, pseg, poff, nbytes)) return
      has = .true.
   end subroutine upgrade_pad_at

   !> True when `nwords` fit after the used prefix. The segment is not grown.
   logical function upgrade_room(msg, seg, nwords)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_message_t), intent(in) :: msg
      integer, intent(in) :: seg
      integer(int64), intent(in) :: nwords
      integer(int64) :: need, cap, used, max_bytes
      upgrade_room = .false.
      if (seg < 1 .or. seg > msg%nsegs) return
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(seg), capnp__sb1, msg)
      if (.not. associated(capnp__sb1)) return
      call capnp_message_table(msg, capnp__s1)
      if (capnp__s1(seg)%len < 0_int64) return
      need = nwords*CAPNP_WORD_BYTES
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(seg), capnp__sb1, msg)
      cap = size(capnp__sb1, kind=int64)
      call capnp_message_table(msg, capnp__s1)
      used = capnp__s1(seg)%len
      if (used > cap) return
      if (need > 0_int64) then
         max_bytes = MAX_SEGMENT_WORDS*CAPNP_WORD_BYTES
         if (used > max_bytes) return
         if (need > max_bytes - used) return
      end if
      call capnp_message_table(msg, capnp__s1)
      upgrade_room = need <= cap - capnp__s1(seg)%len
   end function upgrade_room

   !> Allocate `nwords` with no leading far-pad word.
   !>
   !> capnp_arena_alloc opens a fresh segment with a landing-pad word in
   !> front of the object. A double-far pad is itself the landing pad, so
   !> that extra word is folded away and the used length is exactly nwords.
   !> An append onto a segment that already has room stays at that offset.
   subroutine upgrade_alloc_exact(msg, nwords, seg, off, err)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_message_t), intent(inout) :: msg
      integer(int64), intent(in) :: nwords
      integer, intent(out) :: seg
      integer(int64), intent(out) :: off
      integer, intent(out) :: err
      integer(int64) :: n
      call capnp_arena_alloc(msg, nwords, seg, off, err)
      if (err /= CAPNP_OK) return
      n = nwords*8_int64
      call capnp_message_table(msg, capnp__s1)
      if (off == 8_int64 .and. capnp__s1(seg)%far_pad .and. capnp__s1(seg)%len == n + 8_int64) then
         call capnp_message_table(msg, capnp__s1)
         capnp__s1(seg)%len = n
         call capnp_message_table(msg, capnp__s1)
         capnp__s1(seg)%far_pad = .false.
         off = 0_int64
      end if
   end subroutine upgrade_alloc_exact

   !> Pointer word at dst_off describing the same object as the word at
   !> src_off. The upper 32 bits are the original sizes.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function upgrade_retarget(w, src_off, dst_off) result(out)
      integer(int64), intent(in) :: w, src_off, dst_off
      integer(int64) :: out, target
      integer(int32) :: rel
      integer :: k
      k = wp_kind(w)
      target = src_off + 8_int64 + int(wp_offset(w), int64)*8_int64
      rel = int(target/8_int64 - (dst_off/8_int64 + 1_int64), int32)
      if (k == CAPNP_WK_STRUCT) then
         out = wp_make_struct(rel, wp_struct_dwords(w), wp_struct_pwords(w))
      else
         out = wp_make_list(rel, int(wp_list_esize(w), int32), wp_list_count(w))
      end if
   end function upgrade_retarget

   !> Make the word at dst_off name the same object as the word at src_off.
   !> layout.c++ transferPointer. The source word is left for the caller to
   !> clear with the rest of the old body.
   subroutine upgrade_transfer(msg, dst_seg, dst_off, src_seg, src_off, err)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:), capnp__sb2(:), capnp__sb3(:)
      type(capnp_message_t), intent(inout) :: msg
      integer, intent(in) :: dst_seg, src_seg
      integer(int64), intent(in) :: dst_off, src_off
      integer, intent(out) :: err
      integer(int64) :: w, target, pad, tag
      integer :: k, pseg
      integer(int64) :: poff
      err = CAPNP_OK
      if (.not. span_ok(msg, src_seg, src_off, 8_int64) .or. &
          .not. span_ok(msg, dst_seg, dst_off, 8_int64)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(src_seg), capnp__sb1, msg)
      w = cp_get_i64(capnp__sb1, src_off)
      k = wp_kind(w)
      if (w == 0_int64 .or. (k /= CAPNP_WK_STRUCT .and. k /= CAPNP_WK_LIST)) then
         call capnp_message_table(msg, capnp__s1)
         call capnp_seg_view(capnp__s1(dst_seg), capnp__sb2, msg)
         call cp_put_i64(capnp__sb2, dst_off, w)
         return
      end if
      if (dst_seg == src_seg) then
         if (k == CAPNP_WK_STRUCT .and. wp_struct_dwords(w) == 0 .and. &
             wp_struct_pwords(w) == 0) then
            call capnp_message_table(msg, capnp__s1)
            call capnp_seg_view(capnp__s1(dst_seg), capnp__sb2, msg)
            call cp_put_i64(capnp__sb2, dst_off, &
                            wp_make_struct(-1_int32, 0_int32, 0_int32))
         else
            call capnp_message_table(msg, capnp__s1)
            call capnp_seg_view(capnp__s1(dst_seg), capnp__sb2, msg)
            call cp_put_i64(capnp__sb2, dst_off, &
                            upgrade_retarget(w, src_off, dst_off))
         end if
         return
      end if
      ! One word in the object's own segment keeps the far pointer single.
      ! A full segment cannot grow: the pad is then two words elsewhere.
      if (upgrade_room(msg, src_seg, 1_int64)) then
         call capnp_message_table(msg, capnp__s1)
         pad = capnp__s1(src_seg)%len
         call capnp_message_table(msg, capnp__s1)
         call capnp_seg_view(capnp__s1(src_seg), capnp__sb1, msg)
         capnp__sb1(pad:pad + 7) = 0_int8
         call capnp_message_table(msg, capnp__s1)
         capnp__s1(src_seg)%len = pad + 8_int64
         call capnp_message_table(msg, capnp__s1)
         call capnp_seg_view(capnp__s1(src_seg), capnp__sb1, msg)
         call cp_put_i64(capnp__sb1, pad, &
                         upgrade_retarget(w, src_off, pad))
         call capnp_message_table(msg, capnp__s1)
         call capnp_seg_view(capnp__s1(dst_seg), capnp__sb2, msg)
         call cp_put_i64(capnp__sb2, dst_off, &
                         wp_make_far(.false., pad/8_int64, int(src_seg - 1, int64)))
         return
      end if
      call upgrade_alloc_exact(msg, 2_int64, pseg, poff, err)
      if (err /= CAPNP_OK) return
      target = src_off + 8_int64 + int(wp_offset(w), int64)*8_int64
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(pseg), capnp__sb3, msg)
      call cp_put_i64(capnp__sb3, poff, &
                      wp_make_far(.false., target/8_int64, int(src_seg - 1, int64)))
      tag = ior(int(k, int64), iand(w, not(4294967295_int64)))
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(pseg), capnp__sb3, msg)
      call cp_put_i64(capnp__sb3, poff + 8_int64, tag)
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(dst_seg), capnp__sb2, msg)
      call cp_put_i64(capnp__sb2, dst_off, &
                      wp_make_far(.true., poff/8_int64, int(pseg - 1, int64)))
   end subroutine upgrade_transfer

   subroutine upgrade_copy(msg, dseg, doff, sseg, soff, nbytes, err)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:), capnp__sb2(:)
      type(capnp_message_t), intent(inout) :: msg
      integer, intent(in) :: dseg, sseg
      integer(int64), intent(in) :: doff, soff, nbytes
      integer, intent(out) :: err
      err = CAPNP_OK
      if (nbytes <= 0_int64) return
      if (.not. span_ok(msg, dseg, doff, nbytes) .or. &
          .not. span_ok(msg, sseg, soff, nbytes)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(dseg), capnp__sb1, msg)
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(sseg), capnp__sb2, msg)
      capnp__sb1(doff:doff + nbytes - 1) = &
         capnp__sb2(soff:soff + nbytes - 1)
   end subroutine upgrade_copy

   !> Clear only the old body. A composite list includes its tag word.
   !> An unowned segment is external data and is left alone.
   subroutine upgrade_zero_body(msg, obj)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_message_t), intent(inout) :: msg
      type(capnp_ptr_t), intent(in) :: obj
      integer :: oseg
      integer(int64) :: obase, onbytes
      logical :: ok
      call locate_handle(obj, oseg, obase, onbytes, ok)
      if (.not. ok .or. onbytes <= 0_int64) return
      if (oseg < 1 .or. oseg > msg%nsegs) return
      call capnp_message_table(msg, capnp__s1)
      if (.not. capnp__s1(oseg)%owned) return
      call zero_bytes(msg, oseg, obase, onbytes)
   end subroutine upgrade_zero_body

   !> Point the slot at dst without zeroing the children, then clear the
   !> landing pad the old pointer used. A near word has no pad, so the pad
   !> segment stays 0 and is not indexed. The old body is cleared by the
   !> caller after this returns, so a failed install leaves that body intact.
   subroutine upgrade_install(msg, host, slot, dst, err)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_message_t), intent(inout), target :: msg
      type(capnp_ptr_t), intent(in) :: host, dst
      integer, intent(in) :: slot
      integer, intent(out) :: err
      integer :: sseg, pseg
      integer(int64) :: soff, poff, pn
      logical :: has
      call upgrade_slot_at(host, slot, sseg, soff)
      call upgrade_pad_at(msg, sseg, soff, pseg, poff, pn, has)
      call write_ptr_slot(msg, sseg, soff, dst, err, adopt=.true.)
      if (err /= CAPNP_OK) return
      ! A processor may or may not evaluate the second operand of .and.,
      ! so the guard cannot rely on either choice. A near word leaves
      ! pseg at 0, and that index is read only in the nested check.
      if (has) then
         call capnp_message_table(msg, capnp__s1)
         if (capnp__s1(pseg)%owned) call zero_bytes(msg, pseg, poff, pn)
      end if
   end subroutine upgrade_install

   subroutine upgrade_stamp(dst, obj)
      type(capnp_ptr_t), intent(inout) :: dst
      type(capnp_ptr_t), intent(in) :: obj
      dst%depth = obj%depth
      dst%schema_id = obj%schema_id
   end subroutine upgrade_stamp

   subroutine upgrade_reject(host, slot, obj, err)
      type(capnp_ptr_t), intent(in) :: host, obj
      integer, intent(in) :: slot
      integer, intent(out) :: err
      integer :: seg
      integer(int64) :: off
      err = CAPNP_OK
      if (slot >= 0) then
         if (.not. associated(host%msg)) then
            err = CAPNP_ERR_ARG
            return
         end if
         if (host%seg < 1 .or. host%seg > host%msg%nsegs) then
            err = CAPNP_ERR_SEGMENT
            return
         end if
         if (stale_handle(host)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         call upgrade_slot_at(host, slot, seg, off)
         if (.not. span_ok(host%msg, seg, off, 8_int64)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
      end if
      if (slot < 0) then
         if (stale_handle(host)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
      end if
      if (obj%kind == CAPNP_PK_NULL) return
      call capnp_seg_live(obj, err)
   end subroutine upgrade_reject

   subroutine upgrade_struct(host, slot, obj, dwords, pwords, err)
      type(capnp_ptr_t), intent(in) :: host
      integer, intent(in) :: slot
      type(capnp_ptr_t), intent(inout) :: obj
      integer, intent(in) :: dwords, pwords
      integer, intent(out) :: err
      type(capnp_ptr_t) :: dst, old
      type(capnp_message_t), pointer :: msg
      integer :: nd, npw, i, seg
      integer(int64) :: nb
      err = CAPNP_OK
      msg => obj%msg
      if (obj%kind == CAPNP_PK_NULL) then
         call upgrade_reject(host, slot, obj, err)
         if (err /= CAPNP_OK) return
         seg = upgrade_seg(host, slot)
         dst = capnp_new_struct(msg, dwords, pwords, err, from_seg=seg)
         if (err /= CAPNP_OK) return
         call upgrade_stamp(dst, obj)
         call upgrade_install(msg, host, slot, dst, err)
         if (err /= CAPNP_OK) return
         obj = dst
         return
      end if
      if (obj%kind /= CAPNP_PK_STRUCT) then
         err = CAPNP_ERR_KIND
         return
      end if
      call upgrade_reject(host, slot, obj, err)
      if (err /= CAPNP_OK) return
      if (obj%dwords >= dwords .and. obj%pwords >= pwords) return
      nd = max(obj%dwords, dwords)
      npw = max(obj%pwords, pwords)
      seg = upgrade_seg(host, slot)
      old = obj
      dst = capnp_new_struct(msg, nd, npw, err, from_seg=seg)
      if (err /= CAPNP_OK) return
      nb = int(old%dwords, int64)*8_int64
      call upgrade_copy(msg, dst%seg, dst%off, old%seg, old%off, nb, err)
      if (err /= CAPNP_OK) return
      do i = 0, old%pwords - 1
         call upgrade_transfer(msg, dst%seg, &
                               dst%off + int(nd, int64)*8_int64 + int(i, int64)*8_int64, &
                               old%seg, &
                               old%off + int(old%dwords, int64)*8_int64 + int(i, int64)*8_int64, &
                               err)
         if (err /= CAPNP_OK) return
      end do
      call upgrade_stamp(dst, old)
      call upgrade_install(msg, host, slot, dst, err)
      if (err /= CAPNP_OK) return
      call upgrade_zero_body(msg, old)
      obj = dst
   end subroutine upgrade_struct

   subroutine upgrade_list(host, slot, obj, dwords, pwords, err)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: host
      integer, intent(in) :: slot
      type(capnp_ptr_t), intent(inout) :: obj
      integer, intent(in) :: dwords, pwords
      integer, intent(out) :: err
      type(capnp_ptr_t) :: dst, old
      type(capnp_message_t), pointer :: msg
      integer :: nd, npw, seg, j
      integer(int64) :: i, step, stride, nb, tag, soff, doff
      err = CAPNP_OK
      msg => obj%msg
      if (obj%kind == CAPNP_PK_NULL) return
      if (obj%kind /= CAPNP_PK_LIST) then
         err = CAPNP_ERR_KIND
         return
      end if
      ! Refused before any allocation, including a list of no elements.
      if (obj%esize == CAPNP_SZ_BIT) then
         err = CAPNP_ERR_KIND
         return
      end if
      call upgrade_reject(host, slot, obj, err)
      if (err /= CAPNP_OK) return
      seg = upgrade_seg(host, slot)
      if (obj%esize == CAPNP_SZ_COMPOSITE) then
         if (obj%off < 8_int64 .or. .not. span_ok(msg, obj%seg, obj%off - 8_int64, 8_int64)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         call capnp_message_table(msg, capnp__s1)
         call capnp_seg_view(capnp__s1(obj%seg), capnp__sb1, msg)
         tag = cp_get_i64(capnp__sb1, obj%off - 8_int64)
         if (wp_kind(tag) /= CAPNP_WK_STRUCT) then
            err = CAPNP_ERR_KIND
            return
         end if
         if (obj%dwords >= dwords .and. obj%pwords >= pwords) return
         nd = max(obj%dwords, dwords)
         npw = max(obj%pwords, pwords)
         old = obj
         dst = capnp_new_composite_list(msg, old%nelem, nd, npw, err, from_seg=seg)
         if (err /= CAPNP_OK) return
         stride = int(nd + npw, int64)*8_int64
         step = int(old%dwords + old%pwords, int64)*8_int64
         nb = int(old%dwords, int64)*8_int64
         do i = 0_int64, old%nelem - 1_int64
            soff = old%off + i*step
            doff = dst%off + i*stride
            call upgrade_copy(msg, dst%seg, doff, old%seg, soff, nb, err)
            if (err /= CAPNP_OK) return
            do j = 0, old%pwords - 1
               call upgrade_transfer(msg, dst%seg, &
                                     doff + int(nd, int64)*8_int64 + int(j, int64)*8_int64, &
                                     old%seg, &
                                     soff + int(old%dwords, int64)*8_int64 + int(j, int64)*8_int64, &
                                     err)
               if (err /= CAPNP_OK) return
            end do
         end do
         call upgrade_stamp(dst, old)
         call upgrade_install(msg, host, slot, dst, err)
         if (err /= CAPNP_OK) return
         call upgrade_zero_body(msg, old)
         obj = dst
         return
      end if
      if (obj%esize == CAPNP_SZ_VOID) then
         dst = capnp_new_composite_list(msg, obj%nelem, dwords, pwords, err, from_seg=seg)
         if (err /= CAPNP_OK) return
         call upgrade_stamp(dst, obj)
         call upgrade_install(msg, host, slot, dst, err)
         if (err /= CAPNP_OK) return
         obj = dst
         return
      end if
      old = obj
      if (old%esize == CAPNP_SZ_PTR) then
         nd = dwords
         npw = max(pwords, 1)
         step = 8_int64
      else
         nd = max(dwords, 1)
         npw = pwords
         select case (old%esize)
         case (CAPNP_SZ_BYTE)
            step = 1_int64
         case (CAPNP_SZ_TWO)
            step = 2_int64
         case (CAPNP_SZ_FOUR)
            step = 4_int64
         case (CAPNP_SZ_EIGHT)
            step = 8_int64
         case default
            err = CAPNP_ERR_KIND
            return
         end select
      end if
      dst = capnp_new_composite_list(msg, old%nelem, nd, npw, err, from_seg=seg)
      if (err /= CAPNP_OK) return
      stride = int(nd + npw, int64)*8_int64
      if (old%esize == CAPNP_SZ_PTR) then
         do i = 0_int64, old%nelem - 1_int64
            call upgrade_transfer(msg, dst%seg, &
                                  dst%off + i*stride + int(nd, int64)*8_int64, &
                                  old%seg, old%off + i*8_int64, err)
            if (err /= CAPNP_OK) return
         end do
      else
         do i = 0_int64, old%nelem - 1_int64
            call upgrade_copy(msg, dst%seg, dst%off + i*stride, &
                              old%seg, old%off + i*step, step, err)
            if (err /= CAPNP_OK) return
         end do
      end if
      call upgrade_stamp(dst, old)
      call upgrade_install(msg, host, slot, dst, err)
      if (err /= CAPNP_OK) return
      call upgrade_zero_body(msg, old)
      obj = dst
   end subroutine upgrade_list


   function seg_bytes(msg, idx) result(bytes)
      type(capnp_message_t), intent(in), target :: msg
      integer, intent(in) :: idx
      integer(int8), pointer :: bytes(:)
      type(capnp_segment_t), pointer :: segs(:)
      bytes => null()
      if (idx < 1 .or. idx > msg%nsegs) return
      if (idx == 1 .and. bump_fast(msg) .and. msg%arena_slot == 1 .and. &
          allocated(msg%arena_a)) then
         bytes => msg%arena_a
         return
      end if
      call capnp_message_table(msg, segs)
      if (.not. associated(segs)) return
      if (idx > size(segs)) return
      call capnp_seg_view(segs(idx), bytes, msg)
   end function seg_bytes


   subroutine set_seg_len(msg, idx, n)
      type(capnp_message_t), intent(inout) :: msg
      integer, intent(in) :: idx
      integer(int64), intent(in) :: n
      type(capnp_segment_t), pointer :: segs(:)
      if (idx < 1 .or. idx > msg%nsegs) return
      call capnp_message_table(msg, segs)
      if (.not. associated(segs)) return
      if (idx > size(segs)) return
      segs(idx)%len = n
      if (idx == 1 .and. bump_fast(msg)) msg%bump_len = n
   end subroutine set_seg_len


   subroutine set_far_pad(msg, idx, flag)
      type(capnp_message_t), intent(inout) :: msg
      integer, intent(in) :: idx
      logical, intent(in) :: flag
      type(capnp_segment_t), pointer :: segs(:)
      if (idx < 1 .or. idx > msg%nsegs) return
      call capnp_message_table(msg, segs)
      if (.not. associated(segs)) return
      if (idx > size(segs)) return
      segs(idx)%far_pad = flag
   end subroutine set_far_pad


   function seg_far_pad(msg, idx) result(flag)
      type(capnp_message_t), intent(in) :: msg
      integer, intent(in) :: idx
      logical :: flag
      type(capnp_segment_t), pointer :: segs(:)
      flag = .false.
      if (idx < 1 .or. idx > msg%nsegs) return
      call capnp_message_table(msg, segs)
      if (.not. associated(segs)) return
      if (idx > size(segs)) return
      flag = segs(idx)%far_pad
   end function seg_far_pad


   recursive subroutine capnp_list_set_struct_i32(p, off, arr, err)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: off
      integer(int32), intent(in), target :: arr(0:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      integer(int8), pointer :: bytes(:)
      integer(int64) :: n, stride, limit, need, base, i, jump, span64, avail
      integer :: sb
      if (p%frozen) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (.not. associated(p%msg)) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (.not. p%msg%is_builder) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (p%esize == unread_esize) then
         if (stale_handle(p)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         call open_pending(p, r, err)
         if (err /= CAPNP_OK) return
         call capnp_list_set_struct_i32(r, off, arr, err)
         return
      end if
      if (stale_handle(p)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      err = CAPNP_OK
      if (p%kind /= CAPNP_PK_LIST .or. .not. associated(p%msg)) then
         err = CAPNP_ERR_KIND
         return
      end if
      n = p%nelem
      if (size(arr, kind=int64) /= n) then
         err = CAPNP_ERR_ARG
         return
      end if
      stride = -1_int64
      limit = -1_int64
      if (p%esize == CAPNP_SZ_COMPOSITE) then
         if (p%dwords < 1 .and. p%dbits < 0_int64) then
            err = CAPNP_ERR_KIND
            return
         end if
         stride = int(p%dwords + p%pwords, int64)*8_int64
         if (p%dbits >= 0_int64) then
            limit = p%dbits
         else
            limit = int(p%dwords, int64)*64_int64
         end if
      else if (p%esize == CAPNP_SZ_BYTE .or. p%esize == CAPNP_SZ_TWO .or. &
               p%esize == CAPNP_SZ_FOUR .or. p%esize == CAPNP_SZ_EIGHT) then
         sb = capnp_list_step_bits(p%esize)
         stride = int(sb/8, int64)
         limit = int(sb, int64)
      else
         err = CAPNP_ERR_KIND
         return
      end if
      if (off < 0_int64) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      ! (off + 4_int64)*8_int64 overflows a signed int64 when off > huge(0_int64)/8_int64 - 4_int64.
      if (limit < 32_int64 .or. off > (limit - 32_int64)/8_int64) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (stride < 4_int64) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (n == 0_int64) return
      if (n > 1_int64) then
         if (stride > (huge(0_int64) - (off + 4_int64))/(n - 1_int64)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
      end if
      need = (n - 1_int64)*stride + off + 4_int64
      if (.not. list_seg_ok(p)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      avail = capnp_seg_len(p%msg, p%seg) - p%off
      if (p%off < 0_int64 .or. avail < 0_int64 .or. need > avail) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      bytes => seg_bytes(p%msg, p%seg)
      base = p%off + off
      if (host_little() .and. mod(stride, 4_int64) == 0_int64 .and. &
          mod(base, 4_int64) == 0_int64) then
         if (stride == 4_int64 .and. is_contiguous(arr)) then
            call capnp_memcpy(c_loc(bytes(base)), c_loc(arr(0)), &
                              int(n*4_int64, c_size_t))
         else
            block
               integer(int32), pointer :: view(:)
               integer :: span, j
               view => null()
               jump = stride/4_int64
               span64 = (n - 1_int64)*jump + 1_int64
               if (span64 <= int(huge(span), int64)) then
                  span = int(span64)
                  call c_f_pointer(c_loc(bytes(base)), view, [span])
                  if (jump == 1_int64) then
                     view(1:span) = arr(0_int64:n - 1_int64)
                  else
                     do i = 0_int64, n - 1_int64
                        j = 1 + int(i*jump)
                        view(j) = arr(i)
                     end do
                  end if
               else
                  do i = 0_int64, n - 1_int64
                     call cp_put_i32(bytes, base + i*stride, arr(i))
                  end do
               end if
            end block
         end if
      else
         do i = 0_int64, n - 1_int64
            call cp_put_i32(bytes, base + i*stride, arr(i))
         end do
      end if
   end subroutine capnp_list_set_struct_i32


   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function list_alloc_bytes(step_bits, count) result(n)
      integer, intent(in) :: step_bits
      integer(int64), intent(in) :: count
      integer(int64) :: n
      n = 0_int64
      if (step_bits <= 0 .or. count <= 0_int64) return
      n = ((int(step_bits, int64)*count + 63_int64)/64_int64)*CAPNP_WORD_BYTES
   end function list_alloc_bytes


   subroutine zero_span(msg, seg, off, n)
      type(capnp_message_t), intent(inout) :: msg
      integer, intent(in) :: seg
      integer(int64), intent(in) :: off, n
      if (n <= 0_int64) return
      block
         integer(int8), pointer :: capnp__zb(:)
         capnp__zb => seg_bytes(msg, seg)
         if (.not. associated(capnp__zb)) return
         if (off < 0_int64) return
         if (off > size(capnp__zb, kind=int64)) return
         if (n > size(capnp__zb, kind=int64) - off) return
         call capnp_memset(c_loc(capnp__zb(off)), 0_c_int, int(n, c_size_t))
      end block
   end subroutine zero_span


   subroutine store_word(bytes, off, w)
      integer(int8), intent(inout), target :: bytes(0:)
      integer(int64), intent(in) :: off, w
      integer(int64), pointer :: wp
      call c_f_pointer(c_loc(bytes(off)), wp)
      wp = w
   end subroutine store_word


   function load_word(bytes, off) result(w)
      integer(int8), intent(in), target :: bytes(0:)
      integer(int64), intent(in) :: off
      integer(int64) :: w
      integer(int64), pointer :: wp
      call c_f_pointer(c_loc(bytes(off)), wp)
      w = wp
   end function load_word


   subroutine copy_words_to_char(dst, bytes, off, n)
      character(len=*), intent(inout) :: dst
      integer(int8), intent(in), target :: bytes(0:)
      integer(int64), intent(in) :: off, n
      integer(int64) :: i, nfull, r, w, tail
      integer :: a, b
      character(len=8) :: chunk
      nfull = n/8_int64
      r = n - nfull*8_int64
      do i = 0_int64, nfull - 1_int64
         w = load_word(bytes, off + i*8_int64)
         chunk = transfer(w, chunk)
         a = int(i*8_int64) + 1
         b = a + 7
         dst(a:b) = chunk
      end do
      if (r > 0_int64 .and. n >= 8_int64) then
         tail = n - 8_int64
         w = load_word(bytes, off + tail)
         chunk = transfer(w, chunk)
         a = int(tail) + 1
         dst(a:a + 7) = chunk
      else
         do i = 0_int64, r - 1_int64
            a = int(nfull*8_int64 + i) + 1
            dst(a:a) = char(cp_u8(bytes(off + nfull*8_int64 + i)))
         end do
      end if
   end subroutine copy_words_to_char


   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function list_ptr_word(off, count) result(w)
      integer(int32), intent(in) :: off
      integer(int64), intent(in) :: count
      integer(int64) :: w
      w = ior(1_int64, shiftl(iand(int(off, int64), 1073741823_int64), 2))
      w = ior(w, shiftl(2_int64, 32))
      w = ior(w, shiftl(iand(count, 536870911_int64), 35))
   end function list_ptr_word


   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function far_ptr_word(word, seg0) result(w)
      integer(int64), intent(in) :: word, seg0
      integer(int64) :: w
      w = ior(2_int64, shiftl(iand(word, 536870911_int64), 3))
      w = ior(w, shiftl(iand(seg0, 4294967295_int64), 32))
   end function far_ptr_word


   subroutine place_text20(bytes, off, str)
      integer(int8), intent(inout), target :: bytes(0:)
      integer(int64), intent(in) :: off
      character(len=*), intent(in), target :: str
      integer(int8), pointer :: sb(:)
      integer(int64), pointer :: sw, dw
      integer(int32), pointer :: p32
      integer(int64) :: a, b, c
      call c_f_pointer(c_loc(str), sb, [20])
      call c_f_pointer(c_loc(sb(1)), sw)
      a = sw
      call c_f_pointer(c_loc(sb(9)), sw)
      b = sw
      call c_f_pointer(c_loc(sb(13)), sw)
      c = sw
      call c_f_pointer(c_loc(bytes(off)), dw)
      dw = a
      call c_f_pointer(c_loc(bytes(off + 8_int64)), dw)
      dw = b
      call c_f_pointer(c_loc(bytes(off + 12_int64)), dw)
      dw = c
      call c_f_pointer(c_loc(bytes(off + 20_int64)), p32)
      p32 = 0_int32
   end subroutine place_text20


   subroutine place_text_le32(bytes, off, str, n)
      integer(int8), intent(inout), target :: bytes(0:)
      integer(int64), intent(in) :: off, n
      character(len=*), intent(in), target :: str
      integer(int8), pointer :: sb(:)
      integer(int64), pointer :: sw, dw
      integer(int64) :: a
      integer :: k
      if (n < 8_int64) then
         call c_f_pointer(c_loc(str), sb, [int(n)])
         do k = 1, int(n)
            bytes(off + k - 1) = sb(k)
         end do
         return
      end if
      call c_f_pointer(c_loc(str), sb, [int(n)])
      call c_f_pointer(c_loc(sb(1)), sw)
      a = sw
      call c_f_pointer(c_loc(bytes(off)), dw)
      dw = a
      if (n > 16_int64) then
         call c_f_pointer(c_loc(sb(9)), sw)
         a = sw
         call c_f_pointer(c_loc(bytes(off + 8_int64)), dw)
         dw = a
      end if
      if (n > 24_int64) then
         call c_f_pointer(c_loc(sb(17)), sw)
         a = sw
         call c_f_pointer(c_loc(bytes(off + 16_int64)), dw)
         dw = a
      end if
      if (n > 8_int64) then
         call c_f_pointer(c_loc(sb(int(n) - 7)), sw)
         a = sw
         call c_f_pointer(c_loc(bytes(off + n - 8_int64)), dw)
         dw = a
      end if
   end subroutine place_text_le32


   subroutine zero_text_tail(bytes, off, n)
      integer(int8), intent(inout), target :: bytes(0:)
      integer(int64), intent(in) :: off, n
      integer(int64), pointer :: p64
      integer(int32), pointer :: p32
      integer(int16), pointer :: p16
      integer(int64) :: k
      if (n == 8_int64) then
         call c_f_pointer(c_loc(bytes(off)), p64)
         p64 = 0_int64
      else if (n == 4_int64) then
         call c_f_pointer(c_loc(bytes(off)), p32)
         p32 = 0_int32
      else if (n == 2_int64) then
         call c_f_pointer(c_loc(bytes(off)), p16)
         p16 = 0_int16
      else if (n == 1_int64) then
         bytes(off) = 0_int8
      else if (n > 0_int64) then
         do k = 0_int64, n - 1_int64
            bytes(off + k) = 0_int8
         end do
      end if
   end subroutine zero_text_tail


   subroutine place_text_bytes(bytes, off, str, n, need)
      integer(int8), intent(inout), target :: bytes(0:)
      integer(int64), intent(in) :: off, n, need
      character(len=*), intent(in), target :: str
      if (cp_host_le .and. n == 20_int64 .and. need >= 24_int64) then
         call place_text20(bytes, off, str)
         if (need > 24_int64) call zero_text_tail(bytes, off + 24_int64, need - 24_int64)
         return
      end if
      if (n > 32_int64 .or. .not. cp_host_le) then
         if (n > 0_int64) call capnp_memcpy(c_loc(bytes(off)), c_loc(str), int(n, c_size_t))
      else if (n > 0_int64) then
         call place_text_le32(bytes, off, str, n)
      end if
      if (need > n) call zero_text_tail(bytes, off + n, need - n)
   end subroutine place_text_bytes


   function text_place(p, i, str, n, err) result(done)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: i
      character(len=*), intent(in), target :: str
      integer(int64), intent(in) :: n
      integer, intent(inout) :: err
      logical :: done
      integer(int64) :: slot, nwords, need, off, cap, pad_off, tmp
      integer :: seg, last
      logical :: found
      done = .false.
      if (.not. cp_host_le) return
      if (.not. associated(p%msg)) return
      if (.not. p%msg%is_builder .or. p%frozen) return
      if (p%esize == unread_esize) return
      if (n < 0_int64 .or. n >= 536870911_int64) return
      select case (p%kind)
      case (CAPNP_PK_STRUCT)
         if (i < 0 .or. i >= p%pwords) return
         slot = p%off + int(p%dwords, int64)*8_int64 + int(i, int64)*8_int64
      case (CAPNP_PK_LIST)
         if (p%esize /= CAPNP_SZ_PTR) return
         if (i < 0 .or. int(i, int64) >= p%nelem) return
         slot = p%off + int(i, int64)*8_int64
      case default
         return
      end select
      if (p%seg < 1 .or. p%seg > p%msg%nsegs) return
      if (.not. associated(seg_bytes(p%msg, p%seg))) return
      if (slot < 0_int64 .or. slot > capnp_seg_len(p%msg, p%seg) - 8_int64) return
      if (load_word(seg_bytes(p%msg, p%seg), slot) /= 0_int64) return
      nwords = (8_int64*(n + 1_int64) + 63_int64)/64_int64
      need = nwords*8_int64
      off = capnp_seg_len(p%msg, p%seg)
      cap = size(seg_bytes(p%msg, p%seg), kind=int64)
      if (off >= 0_int64 .and. off <= cap .and. need <= cap - off) then
         if (iand(off, 7_int64) /= 0_int64) return
         call set_seg_len(p%msg, p%seg, off + need)
         call place_text_bytes(seg_bytes(p%msg, p%seg), off, str, n, need)
         call store_word(seg_bytes(p%msg, p%seg), slot, list_ptr_word( &
                         int(off/8_int64 - (slot/8_int64 + 1_int64), int32), &
                         n + 1_int64))
         err = CAPNP_OK
         done = .true.
         return
      end if
      last = p%msg%nsegs
      if (last >= 1 .and. last /= p%seg) then
         if (associated(seg_bytes(p%msg, last))) then
            off = capnp_seg_len(p%msg, last)
            cap = size(seg_bytes(p%msg, last), kind=int64)
            if (off >= 0_int64 .and. iand(off, 7_int64) == 0_int64 .and. &
                off <= cap .and. need + 8_int64 <= cap - off) then
               pad_off = off
               call set_seg_len(p%msg, last, off + need + 8_int64)
               call place_text_bytes(seg_bytes(p%msg, last), pad_off + 8_int64, &
                                     str, n, need)
               call store_word(seg_bytes(p%msg, last), pad_off, &
                               list_ptr_word(0_int32, n + 1_int64))
               call store_word(seg_bytes(p%msg, p%seg), slot, &
                               far_ptr_word(pad_off/8_int64, int(last - 1, int64)))
               err = CAPNP_OK
               done = .true.
               return
            end if
         end if
      end if
      call capnp_arena_alloc(p%msg, nwords, seg, off, err, p%seg, zero=.false.)
      if (err /= CAPNP_OK) return
      call place_text_bytes(seg_bytes(p%msg, seg), off, str, n, need)
      if (seg == p%seg) then
         call store_word(seg_bytes(p%msg, seg), slot, list_ptr_word( &
                         int(off/8_int64 - (slot/8_int64 + 1_int64), int32), &
                         n + 1_int64))
      else
         pad_off = off - 8_int64
         found = .false.
         if (pad_off >= 0_int64) &
            found = capnp_arena_take_pad(p%msg, seg, pad_off/8_int64, tmp)
         if (.not. found) then
            if (seg_far_pad(p%msg, seg) .and. off == 8_int64) then
               call set_far_pad(p%msg, seg, .false.)
               pad_off = 0_int64
            else
               call capnp_arena_alloc_in(p%msg, seg, 1_int64, pad_off, err)
               if (err /= CAPNP_OK) then
                  done = .true.
                  return
               end if
            end if
         end if
         call store_word(seg_bytes(p%msg, seg), pad_off, list_ptr_word( &
                         int(off/8_int64 - (pad_off/8_int64 + 1_int64), int32), &
                         n + 1_int64))
         call store_word(seg_bytes(p%msg, p%seg), slot, &
                         far_ptr_word(pad_off/8_int64, int(seg - 1, int64)))
      end if
      err = CAPNP_OK
      done = .true.
   end function text_place


   function text_near(p, i, str, n) result(done)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: i
      character(len=*), intent(in), target :: str
      integer(int64), intent(in) :: n
      logical :: done
      integer(int64) :: slot, nwords, off
      integer(int32) :: rel
      done = .false.
      if (.not. p%msg%is_builder .or. p%esize == unread_esize) return
      select case (p%kind)
      case (CAPNP_PK_STRUCT)
         if (i < 0 .or. i >= p%pwords) return
         slot = p%off + int(p%dwords, int64)*8_int64 + int(i, int64)*8_int64
      case (CAPNP_PK_LIST)
         if (p%esize /= CAPNP_SZ_PTR) return
         if (i < 0 .or. int(i, int64) >= p%nelem) return
         slot = p%off + int(i, int64)*8_int64
      case default
         return
      end select
      if (.not. span_ok(p%msg, p%seg, slot, 8_int64)) return
      if (cp_get_i64(seg_bytes(p%msg, p%seg), slot) /= 0_int64) return
      ! elementCount is n + 1. 536870912 is rejected by capnp_new_list.
      if (n >= 536870911_int64) return
      nwords = (8_int64*(n + 1_int64) + 63_int64)/64_int64
      if (.not. capnp_arena_bump(p%msg, p%seg, nwords, off, zero=.false.)) return
      block
         integer(int8), pointer :: capnp__nb(:)
         capnp__nb => seg_bytes(p%msg, p%seg)
         if (.not. associated(capnp__nb)) return
         if (n > 0_int64) &
            call capnp_memcpy(c_loc(capnp__nb(off)), c_loc(str), int(n, c_size_t))
         call zero_text_tail(capnp__nb, off + n, nwords*CAPNP_WORD_BYTES - n)
      end block
      rel = int(off/8_int64 - (slot/8_int64 + 1_int64), int32)
      call cp_put_i64(seg_bytes(p%msg, p%seg), slot, &
                      wp_make_list(rel, CAPNP_SZ_BYTE, n + 1_int64))
      done = .true.
   end function text_near


   function seg_tail_words(msg, idx) result(n)
      type(capnp_message_t), intent(in) :: msg
      integer, intent(in) :: idx
      integer(int64) :: n, cap, used
      type(capnp_segment_t), pointer :: segs(:)
      n = 0_int64
      if (idx < 1 .or. idx > msg%nsegs) return
      call capnp_message_table(msg, segs)
      if (.not. associated(segs)) return
      if (idx > size(segs)) return
      cap = segs(idx)%cap
      used = capnp_seg_len(msg, idx)
      if (used < 0_int64 .or. used > cap) return
      n = (cap - used)/CAPNP_WORD_BYTES
   end function seg_tail_words


   function ptr_slots_clear(p) result(ok)
      type(capnp_ptr_t), intent(in) :: p
      logical :: ok
      integer(int64) :: i
      ok = .false.
      if (p%nelem < 0_int64) return
      if (p%nelem == 0_int64) then
         ok = .true.
         return
      end if
      if (.not. span_ok(p%msg, p%seg, p%off, p%nelem*8_int64)) return
      do i = 0_int64, p%nelem - 1_int64
         if (cp_get_i64(seg_bytes(p%msg, p%seg), p%off + i*8_int64) /= 0_int64) return
      end do
      ok = .true.
   end function ptr_slots_clear


   subroutine write_text_near_run(p, i0, nfit, obj, nwords, n, texts, lb)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: i0, nfit, obj, nwords, n
      character(len=*), intent(in), target :: texts(:)
      integer, intent(in) :: lb
      integer(int8), pointer :: bytes(:)
      integer(int64) :: k, slot, off
      integer(int32) :: rel
      bytes => seg_bytes(p%msg, p%seg)
      do k = 0_int64, nfit - 1_int64
         slot = p%off + (i0 + k)*8_int64
         off = obj + k*nwords*CAPNP_WORD_BYTES
         rel = int(off/CAPNP_WORD_BYTES - (slot/CAPNP_WORD_BYTES + 1_int64), int32)
         call cp_put_i64(bytes, slot, wp_make_list(rel, CAPNP_SZ_BYTE, n + 1_int64))
         if (n > 0_int64) then
            call capnp_memcpy(c_loc(bytes(off)), &
                              c_loc(texts(lb + int(i0 + k))), int(n, c_size_t))
         end if
         call zero_text_tail(bytes, off + n, nwords*CAPNP_WORD_BYTES - n)
      end do
   end subroutine write_text_near_run


   subroutine write_text_far_run(p, last, i0, nfit, obj, nwords, n, texts, lb)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: last
      integer(int64), intent(in) :: i0, nfit, obj, nwords, n
      character(len=*), intent(in), target :: texts(:)
      integer, intent(in) :: lb
      integer(int8), pointer :: listb(:), bodyb(:)
      integer(int64) :: k, slot, pad, body
      listb => seg_bytes(p%msg, p%seg)
      bodyb => seg_bytes(p%msg, last)
      do k = 0_int64, nfit - 1_int64
         pad = obj + k*(nwords + 1_int64)*CAPNP_WORD_BYTES
         body = pad + CAPNP_WORD_BYTES
         slot = p%off + (i0 + k)*8_int64
         call cp_put_i64(bodyb, pad, &
                         wp_make_list(0_int32, CAPNP_SZ_BYTE, n + 1_int64))
         call cp_put_i64(listb, slot, &
                         wp_make_far(.false., pad/CAPNP_WORD_BYTES, &
                                     int(last - 1, int64)))
         if (n > 0_int64) then
            call capnp_memcpy(c_loc(bodyb(body)), &
                              c_loc(texts(lb + int(i0 + k))), int(n, c_size_t))
         end if
         call zero_text_tail(bodyb, body + n, nwords*CAPNP_WORD_BYTES - n)
      end do
   end subroutine write_text_far_run


   recursive subroutine capnp_list_set_texts(p, texts, err)
      type(capnp_ptr_t), intent(in) :: p
      character(len=*), intent(in), target :: texts(:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      integer :: lb, last
      integer(int64) :: n, nwords, count, idx, nfit, left, off, room
      logical :: one_by_one
      if (p%esize == unread_esize) then
         if (stale_handle(p)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         call open_pending(p, r, err)
         if (err /= CAPNP_OK) return
         call capnp_list_set_texts(r, texts, err)
         return
      end if
      if (stale_handle(p)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      err = CAPNP_OK
      if (p%frozen .or. .not. associated(p%msg)) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (p%kind /= CAPNP_PK_LIST) then
         err = CAPNP_ERR_KIND
         return
      end if
      count = size(texts, kind=int64)
      if (count /= p%nelem) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (count > int(huge(0), int64)) then
         err = CAPNP_ERR_ARG
         return
      end if
      one_by_one = p%esize /= CAPNP_SZ_PTR
      if (p%esize /= CAPNP_SZ_PTR .and. p%esize /= CAPNP_SZ_COMPOSITE) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (count == 0_int64) return
      n = len(texts, kind=int64)
      if ((.not. one_by_one) .and. (n >= 536870911_int64 .or. &
          .not. ptr_slots_clear(p) .or. .not. is_contiguous(texts))) &
         one_by_one = .true.
      lb = lbound(texts, 1)
      if (one_by_one) then
         call set_texts_one(p, texts, lb, count, err)
         return
      end if
      nwords = (8_int64*(n + 1_int64) + 63_int64)/64_int64
      idx = 0_int64
      do while (idx < count)
         left = count - idx
         room = seg_tail_words(p%msg, p%seg)
         nfit = 0_int64
         if (nwords > 0_int64) nfit = room/nwords
         if (nfit > left) nfit = left
         if (nfit > 0_int64) then
            if (capnp_arena_bump(p%msg, p%seg, nfit*nwords, off, zero=.false.)) then
               call write_text_near_run(p, idx, nfit, off, nwords, n, texts, lb)
               idx = idx + nfit
               cycle
            end if
         end if
         last = p%msg%nsegs
         if (last /= p%seg .and. last >= 1) then
            room = seg_tail_words(p%msg, last)
            nfit = 0_int64
            if (nwords < 536870912_int64) nfit = room/(nwords + 1_int64)
            if (nfit > left) nfit = left
            if (nfit > 0_int64) then
               if (capnp_arena_bump(p%msg, last, nfit*(nwords + 1_int64), off, &
                                    zero=.false.)) then
                  call write_text_far_run(p, last, idx, nfit, off, nwords, n, texts, lb)
                  idx = idx + nfit
                  cycle
               end if
            end if
         end if
         call capnp_set_text(p, int(idx), texts(lb + int(idx)), err)
         if (err /= CAPNP_OK) return
         idx = idx + 1_int64
      end do
   end subroutine capnp_list_set_texts


   subroutine set_texts_one(p, texts, lb, count, err)
      type(capnp_ptr_t), intent(in) :: p
      character(len=*), intent(in) :: texts(:)
      integer, intent(in) :: lb
      integer(int64), intent(in) :: count
      integer, intent(out) :: err
      integer(int64) :: k
      do k = 0_int64, count - 1_int64
         call capnp_list_set_text(p, int(k), texts(lb + int(k)), err)
         if (err /= CAPNP_OK) return
      end do
   end subroutine set_texts_one


   subroutine place_dec_bytes(bytes, off, lbytes, num, nd, tbytes, n, need)
      integer(int8), intent(inout), target :: bytes(0:)
      integer(int64), intent(in) :: off, num, n, need
      integer(int8), intent(in) :: lbytes(:), tbytes(:)
      integer, intent(in) :: nd
      integer :: nlead, ntrail, left, pair
      integer(int32) :: v32
      integer(int64) :: v64, pos, at
      nlead = size(lbytes)
      ntrail = size(tbytes)
      if (nlead > 0) bytes(off:off + nlead - 1) = lbytes
      pos = off + int(nlead, int64) + int(nd, int64)
      left = nd
      if (num <= 2147483647_int64) then
         v32 = int(num, int32)
         do while (left >= 2)
            pair = mod(v32, 100)
            v32 = v32/100
            left = left - 2
            pos = pos - 2_int64
            bytes(pos:pos + 1) = transfer(dec_dig2(pair), 0_int8, 2)
         end do
         if (left == 1) bytes(pos - 1) = int(ichar('0') + v32, int8)
      else
         v64 = num
         do while (left >= 2)
            pair = int(mod(v64, 100_int64))
            v64 = v64/100_int64
            left = left - 2
            pos = pos - 2_int64
            bytes(pos:pos + 1) = transfer(dec_dig2(pair), 0_int8, 2)
         end do
         if (left == 1) bytes(pos - 1) = int(ichar('0') + int(v64), int8)
      end if
      if (ntrail > 0) then
         at = off + int(nlead, int64) + int(nd, int64)
         bytes(at:at + ntrail - 1) = tbytes
      end if
      do pos = n, need - 1_int64
         bytes(off + pos) = 0_int8
      end do
   end subroutine place_dec_bytes


   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function dec_nd(num, width) result(nd)
      integer(int64), intent(in) :: num
      integer, intent(in) :: width
      integer :: nd
      integer(int64) :: v
      if (width >= 19) then
         nd = width
         return
      end if
      if (num < dec_pow10(width)) then
         nd = width
         return
      end if
      v = num
      nd = 1
      do while (v >= 10_int64)
         v = v/10_int64
         nd = nd + 1
      end do
   end function dec_nd


   subroutine capnp_list_set_text_dec(p, i, lead, num, width, trail, err)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: i, width
      character(len=*), intent(in) :: lead, trail
      integer(int64), intent(in) :: num
      integer, intent(out) :: err
      character(len=256) :: buf
      integer :: nlead, ntrail, nd, k, n
      integer(int64) :: v, nb
      nlead = len(lead)
      ntrail = len(trail)
      if (num < 0_int64 .or. width < 1 .or. width > 20) then
         err = CAPNP_ERR_ARG
         return
      end if
      v = num
      nd = 1
      do while (v >= 10_int64)
         v = v/10_int64
         nd = nd + 1
      end do
      if (width > nd) nd = width
      nb = int(nlead, int64) + int(nd, int64) + int(ntrail, int64)
      if (nb < 1_int64 .or. nb > int(len(buf), int64)) then
         err = CAPNP_ERR_ARG
         return
      end if
      n = int(nb)
      if (nlead > 0) buf(1:nlead) = lead
      v = num
      do k = nd, 1, -1
         buf(nlead + k:nlead + k) = achar(ichar('0') + int(mod(v, 10_int64)))
         v = v/10_int64
      end do
      if (ntrail > 0) buf(nlead + nd + 1:n) = trail
      call capnp_list_set_text(p, i, buf(1:n), err)
   end subroutine capnp_list_set_text_dec


   recursive subroutine capnp_list_set_text_decs(p, lead, nums, width, trail, err)
      type(capnp_ptr_t), intent(in) :: p
      character(len=*), intent(in) :: lead, trail
      integer(int64), intent(in) :: nums(:)
      integer, intent(in) :: width
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      integer(int8) :: lbuf(256), tbuf(256)
      integer :: lb, nlead, ntrail, nd, last
      integer(int64) :: n64, nwords, need, count, idx, nfit, left, off, cap
      integer(int64) :: room, k, mx, nb
      logical :: wider, one_by_one
      if (.not. associated(p%msg)) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (p%frozen .or. .not. p%msg%is_builder) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (p%esize == unread_esize) then
         if (stale_handle(p)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         call open_pending(p, r, err)
         if (err /= CAPNP_OK) return
         call capnp_list_set_text_decs(r, lead, nums, width, trail, err)
         return
      end if
      if (stale_handle(p)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      err = CAPNP_OK
      if (p%kind /= CAPNP_PK_LIST) then
         err = CAPNP_ERR_KIND
         return
      end if
      count = size(nums, kind=int64)
      if (count /= p%nelem) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (count > int(huge(0), int64)) then
         err = CAPNP_ERR_ARG
         return
      end if
      one_by_one = p%esize /= CAPNP_SZ_PTR
      if (p%esize /= CAPNP_SZ_PTR .and. p%esize /= CAPNP_SZ_COMPOSITE) then
         err = CAPNP_ERR_KIND
         return
      end if
      nlead = len(lead)
      ntrail = len(trail)
      if (width < 1 .or. width > 20) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (count == 0_int64) return
      lb = lbound(nums, 1)
      wider = .false.
      mx = 0_int64
      do k = 0_int64, count - 1_int64
         if (nums(lb + int(k)) < 0_int64) then
            err = CAPNP_ERR_ARG
            return
         end if
         if (nums(lb + int(k)) > mx) mx = nums(lb + int(k))
      end do
      nd = dec_nd(mx, width)
      if (nd > width) wider = .true.
      nb = int(nlead, int64) + int(nd, int64) + int(ntrail, int64)
      if (nb < 1_int64 .or. nb > 256_int64) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (one_by_one .or. wider .or. .not. cp_host_le .or. &
          .not. ptr_slots_clear(p)) then
         call set_decs_one(p, lead, nums, lb, count, width, trail, err)
         return
      end if
      n64 = nb
      if (nlead > 0) lbuf(1:nlead) = transfer(lead, lbuf(1:nlead))
      if (ntrail > 0) tbuf(1:ntrail) = transfer(trail, tbuf(1:ntrail))
      nwords = (8_int64*(n64 + 1_int64) + 63_int64)/64_int64
      need = nwords*8_int64
      idx = 0_int64
      do while (idx < count)
         left = count - idx
         nfit = 0_int64
         if (associated(seg_bytes(p%msg, p%seg))) then
            off = capnp_seg_len(p%msg, p%seg)
            cap = size(seg_bytes(p%msg, p%seg), kind=int64)
            if (off >= 0_int64 .and. iand(off, 7_int64) == 0_int64 .and. &
                off <= cap .and. need <= cap - off) then
               room = cap - off
               nfit = room/need
               if (nfit > left) nfit = left
               call set_seg_len(p%msg, p%seg, off + nfit*need)
               call write_dec_near(p, idx, nfit, off, need, n64, nums, lb, &
                                   lbuf(1:nlead), nd, tbuf(1:ntrail))
               idx = idx + nfit
               cycle
            end if
         end if
         last = p%msg%nsegs
         if (last /= p%seg .and. last >= 1) then
            if (associated(seg_bytes(p%msg, last))) then
               off = capnp_seg_len(p%msg, last)
               cap = size(seg_bytes(p%msg, last), kind=int64)
               if (off >= 0_int64 .and. iand(off, 7_int64) == 0_int64 .and. &
                   off <= cap .and. need + 8_int64 <= cap - off) then
                  room = cap - off
                  nfit = room/(need + 8_int64)
                  if (nfit > left) nfit = left
                  call set_seg_len(p%msg, last, off + nfit*(need + 8_int64))
                  call write_dec_far(p, last, idx, nfit, off, need, n64, &
                                     nums, lb, lbuf(1:nlead), nd, tbuf(1:ntrail))
                  idx = idx + nfit
                  cycle
               end if
            end if
         end if
         call capnp_list_set_text_dec(p, int(idx), lead, nums(lb + int(idx)), &
                                      width, trail, err)
         if (err /= CAPNP_OK) return
         idx = idx + 1_int64
      end do
   end subroutine capnp_list_set_text_decs


   subroutine set_decs_one(p, lead, nums, lb, count, width, trail, err)
      type(capnp_ptr_t), intent(in) :: p
      character(len=*), intent(in) :: lead, trail
      integer(int64), intent(in) :: nums(:)
      integer, intent(in) :: lb, width
      integer(int64), intent(in) :: count
      integer, intent(out) :: err
      integer(int64) :: k
      do k = 0_int64, count - 1_int64
         call capnp_list_set_text_dec(p, int(k), lead, nums(lb + int(k)), &
                                      width, trail, err)
         if (err /= CAPNP_OK) return
      end do
   end subroutine set_decs_one


   subroutine write_dec_near(p, i0, nfit, obj, need, n, nums, lb, lbytes, nd, &
                             tbytes)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: i0, nfit, obj, need, n
      integer(int64), intent(in) :: nums(:)
      integer, intent(in) :: lb, nd
      integer(int8), intent(in) :: lbytes(:), tbytes(:)
      integer(int8), pointer :: bytes(:)
      integer(int64) :: k, slot, off
      integer(int32) :: rel
      bytes => seg_bytes(p%msg, p%seg)
      do k = 0_int64, nfit - 1_int64
         slot = p%off + (i0 + k)*8_int64
         off = obj + k*need
         rel = int(off/8_int64 - (slot/8_int64 + 1_int64), int32)
         call place_dec_bytes(bytes, off, lbytes, nums(lb + int(i0 + k)), nd, &
                              tbytes, n, need)
         call store_word(bytes, slot, list_ptr_word(rel, n + 1_int64))
      end do
   end subroutine write_dec_near


   subroutine write_dec_far(p, last, i0, nfit, obj, need, n, nums, lb, lbytes, &
                            nd, tbytes)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: last
      integer(int64), intent(in) :: i0, nfit, obj, need, n
      integer(int64), intent(in) :: nums(:)
      integer, intent(in) :: lb, nd
      integer(int8), intent(in) :: lbytes(:), tbytes(:)
      integer(int8), pointer :: listb(:), bodyb(:)
      integer(int64) :: k, slot, pad, body
      listb => seg_bytes(p%msg, p%seg)
      bodyb => seg_bytes(p%msg, last)
      do k = 0_int64, nfit - 1_int64
         pad = obj + k*(need + 8_int64)
         body = pad + 8_int64
         slot = p%off + (i0 + k)*8_int64
         call place_dec_bytes(bodyb, body, lbytes, nums(lb + int(i0 + k)), nd, &
                              tbytes, n, need)
         call store_word(bodyb, pad, list_ptr_word(0_int32, n + 1_int64))
         call store_word(listb, slot, &
                         far_ptr_word(pad/8_int64, int(last - 1, int64)))
      end do
   end subroutine write_dec_far


   subroutine poke_word(raw, i, w)
      integer(int8), pointer, intent(in) :: raw(:)
      integer(int64), intent(in) :: i, w
      integer(int64), pointer :: wp
      call c_f_pointer(c_loc(raw(int(i) + 1)), wp)
      wp = w
   end subroutine poke_word


   subroutine take_text_bytes(bytes, off, dst, n)
      integer(int8), intent(in), target :: bytes(0:)
      integer(int64), intent(in) :: off, n
      character(len=*), intent(inout), target :: dst
      integer(int8), pointer :: raw(:)
      integer :: nchar
      if (n <= 0_int64) return
      if (n < 8_int64 .or. n > 32_int64 .or. .not. cp_host_le) then
         call capnp_memcpy(c_loc(dst), c_loc(bytes(off)), int(n, c_size_t))
         return
      end if
      nchar = len(dst)
      call c_f_pointer(c_loc(dst), raw, [nchar])
      if (n >= 16_int64) then
         call poke_word(raw, 0_int64, load_word(bytes, off))
         call poke_word(raw, 8_int64, load_word(bytes, off + 8_int64))
         call poke_word(raw, n - 16_int64, load_word(bytes, off + n - 16_int64))
         call poke_word(raw, n - 8_int64, load_word(bytes, off + n - 8_int64))
      else
         call poke_word(raw, 0_int64, load_word(bytes, off))
         call poke_word(raw, n - 8_int64, load_word(bytes, off + n - 8_int64))
      end if
   end subroutine take_text_bytes


   function text_blob_at(msg, seg0, slot, w, seg, base, cnt, pad_bytes) result(ok)
      type(capnp_message_t), intent(in) :: msg
      integer, intent(in) :: seg0
      integer(int64), intent(in) :: slot, w
      integer, intent(out) :: seg
      integer(int64), intent(out) :: base, cnt, pad_bytes
      logical :: ok
      integer(int64) :: word, tseg64, pad
      integer :: tseg
      ok = .false.
      pad_bytes = 0_int64
      seg = seg0
      base = 0_int64
      cnt = 0_int64
      word = w
      if (wp_kind(w) == CAPNP_WK_FAR) then
         if (wp_far_two(w)) return
         tseg64 = wp_far_seg(w)
         if (tseg64 < 0_int64 .or. tseg64 >= int(msg%nsegs, int64)) return
         tseg = int(tseg64) + 1
         if (capnp_seg_len(msg, tseg) == 0_int64) return
         pad = wp_far_off(w)*8_int64
         if (pad < 0_int64 .or. pad + 8_int64 > capnp_seg_len(msg, tseg)) return
         word = cp_get_i64(seg_bytes(msg, tseg), pad)
         if (wp_kind(word) /= CAPNP_WK_LIST) return
         seg = tseg
         base = clamp_target(msg, seg, &
                             pad + 8_int64 + int(wp_offset(word), int64)*8_int64)
         pad_bytes = 8_int64
      else if (wp_kind(w) == CAPNP_WK_LIST) then
         base = clamp_target(msg, seg, &
                             slot + 8_int64 + int(wp_offset(w), int64)*8_int64)
      else
         return
      end if
      if (wp_list_esize(word) /= CAPNP_SZ_BYTE) return
      cnt = wp_list_count(word)
      ok = .true.
   end function text_blob_at


   subroutine read_text_ptrs(p, texts, lb, count, n, err)
      type(capnp_ptr_t), intent(in) :: p
      character(len=*), intent(inout), target :: texts(:)
      integer, intent(in) :: lb
      integer(int64), intent(in) :: count, n
      integer, intent(out) :: err
      character(len=:), allocatable :: one
      integer(int64) :: k, w, base, cnt, m, pad_bytes
      integer :: seg
      err = CAPNP_OK
      do k = 0_int64, count - 1_int64
         w = cp_get_i64(seg_bytes(p%msg, p%seg), p%off + k*8_int64)
         if (w == 0_int64) then
            texts(lb + int(k)) = ''
            cycle
         end if
         if (.not. text_blob_at(p%msg, p%seg, p%off + k*8_int64, w, seg, base, &
                                cnt, pad_bytes)) then
            call capnp_list_get_text(p, int(k), one, err)
            if (err /= CAPNP_OK) return
            if (len(one, kind=int64) > n) then
               err = CAPNP_ERR_ARG
               return
            end if
            texts(lb + int(k)) = one
            cycle
         end if
         if (pad_bytes > 0_int64) then
            if (.not. charge(p%msg, pad_bytes, err)) return
         end if
         if (cnt < 1_int64 .or. .not. span_ok(p%msg, seg, base, cnt)) then
            err = CAPNP_ERR_BOUNDS
            if (cnt < 1_int64) err = CAPNP_ERR_KIND
            return
         end if
         if (.not. charge(p%msg, word_round(cnt), err)) return
         block
            integer(int8), pointer :: capnp__tb(:)
            capnp__tb => seg_bytes(p%msg, seg)
            if (.not. associated(capnp__tb)) then
               err = CAPNP_ERR_BOUNDS
               return
            end if
            if (cp_u8(capnp__tb(base + cnt - 1_int64)) /= 0) then
               err = CAPNP_ERR_KIND
               return
            end if
         end block
         m = cnt - 1_int64
         if (m > n) then
            err = CAPNP_ERR_ARG
            return
         end if
         if (m < n .or. m == 0_int64) texts(lb + int(k)) = ''
         if (m > 0_int64) &
            call take_text_bytes(seg_bytes(p%msg, seg), base, &
                                 texts(lb + int(k)), m)
      end do
   end subroutine read_text_ptrs


   recursive subroutine capnp_list_get_texts(p, texts, err)
      type(capnp_ptr_t), intent(in) :: p
      character(len=*), intent(out), target :: texts(:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      character(len=:), allocatable :: one
      integer :: lb
      integer(int64) :: count, n, k
      if (p%esize == unread_esize) then
         call open_pending(p, r, err)
         if (err /= CAPNP_OK) return
         call capnp_list_get_texts(r, texts, err)
         return
      end if
      err = CAPNP_OK
      if (.not. associated(p%msg)) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (p%kind /= CAPNP_PK_LIST) then
         err = CAPNP_ERR_KIND
         return
      end if
      count = size(texts, kind=int64)
      if (count /= p%nelem .or. count > int(huge(0), int64)) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (p%esize /= CAPNP_SZ_PTR .and. p%esize /= CAPNP_SZ_COMPOSITE) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (count == 0_int64) return
      n = len(texts, kind=int64)
      lb = lbound(texts, 1)
      if (p%esize == CAPNP_SZ_PTR .and. is_contiguous(texts) .and. &
          span_ok(p%msg, p%seg, p%off, count*8_int64)) then
         call read_text_ptrs(p, texts, lb, count, n, err)
         return
      end if
      do k = 0_int64, count - 1_int64
         call capnp_list_get_text(p, int(k), one, err)
         if (err /= CAPNP_OK) return
         if (len(one, kind=int64) > n) then
            err = CAPNP_ERR_ARG
            return
         end if
         texts(lb + int(k)) = one
      end do
   end subroutine capnp_list_get_texts


   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function dec_digits(v) result(nd)
      integer(int64), intent(in) :: v
      integer :: nd
      integer(int64) :: x
      nd = 1
      x = v
      do while (x >= 10_int64)
         x = x/10_int64
         nd = nd + 1
      end do
   end function dec_digits

end module capnp_message

!> Deep-walk helpers compiled apart from the recursive size and copy routines.
!>
!> size_walk_struct, size_one_slot, and copy_one_slot hold a pointer handle
!> in this unit. size_far_plain, size_dfar_plain, and copy_far_struct_slot
!> hold none. They carried the same noinline attribute, so they moved with
!> the three that hold a handle. A submodule procedure keeps these frames
!> out of size_struct_rec and copy_struct_rec. gfortran 12 rejects that
!> attribute, and a submodule procedure has the same effect on compilers
!> which accept it.
!> The primitive list copies are in this unit.
submodule (capnp_message) capnp_message_walk
   implicit none
contains

   ! The volatile local is incremented so each store stays in the procedure.
   module subroutine capnp_list_copy_tail() bind(C)
      integer, volatile :: x
      x = 0
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
      x = x + 1
   end subroutine capnp_list_copy_tail

   !> Copy count elements into arr, starting at offset.
   !> Kind, stride, and the slice bounds are checked once.
   !> A failed check leaves arr unchanged.
   module recursive subroutine capnp_list_get_slice_i8 (p, offset, count, arr, err)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: offset, count
      integer(int8), intent(inout), target :: arr(0:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      integer(int8), pointer :: bytes(:)
      integer(int64) :: step, base, i
      logical :: le
      if (p%esize == unread_esize) then
         r = opened(p)
         call capnp_list_get_slice_i8 (r, offset, count, arr, err)
         return
      end if
      err = CAPNP_OK
      if (count < 0_int64) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (count == 0_int64 .and. offset == 0_int64 .and. capnp_list_len(p) == 0_int64) return
      step = list_data_stride(p, 8)
      if (step < 0_int64) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (.not. slice_in_range(p%nelem, offset, count)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (size(arr, kind=int64) < count) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (count == 0_int64) return
      bytes => slice_bytes(p)
      if (.not. associated(bytes)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      base = p%off + offset*step
      if (base < 0_int64 .or. (count - 1_int64)*step > size(bytes, kind=int64) - 1_int64 - base) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      le = host_little()
      if (le .and. step == 1_int64 .and. is_contiguous(arr)) then
         call capnp_memcpy(c_loc(arr(0)), c_loc(bytes(base)), &
                           int(count*1_int64, c_size_t))
      else if (le .and. mod(step, 1_int64) == 0_int64) then
         block
            integer(int8), pointer :: view(:)
            integer :: span, j
            integer(int64) :: jump, span64
            view => null()
            jump = step/1_int64
            span64 = (count - 1_int64)*jump + 1_int64
            if (span64 <= int(huge(span), int64)) then
               span = int(span64)
               call c_f_pointer(c_loc(bytes(base)), view, [span])
               if (jump == 1_int64) then
                  arr(0_int64:count - 1_int64) = view(1:span)
               else
                  do i = 0_int64, count - 1_int64
                     j = 1 + int(i*jump)
                     arr(i) = view(j)
                  end do
               end if
            else
               do i = 0_int64, count - 1_int64
                  arr(i) = cp_get_i8 (bytes, base + i*step)
               end do
            end if
         end block
      else
         do i = 0_int64, count - 1_int64
            arr(i) = cp_get_i8 (bytes, base + i*step)
         end do
      end if
   end subroutine capnp_list_get_slice_i8

   !> Copy count elements from arr, starting at offset.
   !> Kind, stride, and the slice bounds are checked once.
   !> A failed check leaves the message bytes unchanged.
   module recursive subroutine capnp_list_set_slice_i8 (p, offset, count, arr, err)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: offset, count
      integer(int8), intent(in), target :: arr(0:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      integer(int8), pointer :: bytes(:)
      integer(int64) :: step, base, i, nbytes, pad
      logical :: le
      if (p%esize == unread_esize) then
         if (stale_handle(p)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         r = opened(p)
         call capnp_list_set_slice_i8 (r, offset, count, arr, err)
         return
      end if
      if (stale_handle(p)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      err = CAPNP_OK
      if (count < 0_int64) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (p%frozen) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (count == 0_int64 .and. offset == 0_int64 .and. capnp_list_len(p) == 0_int64) return
      step = list_data_stride(p, 8)
      if (step < 0_int64) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (.not. slice_in_range(p%nelem, offset, count)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (size(arr, kind=int64) < count) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (count == 0_int64) return
      if (associated(p%msg)) then
         call capnp_seg_live(p, err)
         if (err /= CAPNP_OK) return
      end if
      bytes => slice_bytes(p)
      if (.not. associated(bytes)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      base = p%off + offset*step
      le = host_little()
      if (le .and. step == 1_int64 .and. is_contiguous(arr)) then
         nbytes = count*step
         call capnp_memcpy(c_loc(bytes(base)), c_loc(arr(0)), &
                           int(nbytes, c_size_t))
         ! A full overwrite of a list allocated with zero false. The body
         ! is the caller's bytes. Only the word tail still has to be clear.
         if (offset == 0_int64 .and. count == p%nelem) then
            pad = iand(8_int64 - iand(nbytes, 7_int64), 7_int64)
            if (pad > 0_int64) &
               call capnp_memset(c_loc(bytes(base + nbytes)), 0_c_int, &
                                 int(pad, c_size_t))
         end if
      else if (le .and. mod(step, 1_int64) == 0_int64) then
         block
            integer(int8), pointer :: view(:)
            integer :: span, j
            integer(int64) :: jump, span64
            view => null()
            jump = step/1_int64
            span64 = (count - 1_int64)*jump + 1_int64
            if (span64 <= int(huge(span), int64)) then
               span = int(span64)
               call c_f_pointer(c_loc(bytes(base)), view, [span])
               if (jump == 1_int64) then
                  view(1:span) = arr(0_int64:count - 1_int64)
               else
                  do i = 0_int64, count - 1_int64
                     j = 1 + int(i*jump)
                     view(j) = arr(i)
                  end do
               end if
            else
               do i = 0_int64, count - 1_int64
                  call cp_put_i8 (bytes, base + i*step, arr(i))
               end do
            end if
         end block
      else
         do i = 0_int64, count - 1_int64
            call cp_put_i8 (bytes, base + i*step, arr(i))
         end do
      end if
   end subroutine capnp_list_set_slice_i8

   !> Copy the whole list into arr.
   !> size(arr) must equal the length.
   module recursive subroutine capnp_list_get_items_i8 (p, arr, err)
      type(capnp_ptr_t), intent(in) :: p
      integer(int8), intent(inout), target :: arr(0:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      if (p%esize == unread_esize) then
         r = opened(p)
         call capnp_list_get_items_i8 (r, arr, err)
         return
      end if
      err = CAPNP_OK
      if (size(arr, kind=int64) == 0_int64 .and. capnp_list_len(p) == 0_int64) return
      if (list_data_stride(p, 8) < 0_int64) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (size(arr, kind=int64) /= p%nelem) then
         err = CAPNP_ERR_ARG
         return
      end if
      call capnp_list_get_slice_i8 (p, 0_int64, p%nelem, arr, err)
   end subroutine capnp_list_get_items_i8

   !> Copy the whole list from arr.
   !> size(arr) must equal the length.
   module recursive subroutine capnp_list_set_items_i8 (p, arr, err)
      type(capnp_ptr_t), intent(in) :: p
      integer(int8), intent(in), target :: arr(0:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      if (p%esize == unread_esize) then
         if (stale_handle(p)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         r = opened(p)
         call capnp_list_set_items_i8 (r, arr, err)
         return
      end if
      if (stale_handle(p)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      err = CAPNP_OK
      if (p%frozen) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (size(arr, kind=int64) == 0_int64 .and. capnp_list_len(p) == 0_int64) return
      if (list_data_stride(p, 8) < 0_int64) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (size(arr, kind=int64) /= p%nelem) then
         err = CAPNP_ERR_ARG
         return
      end if
      call capnp_list_set_slice_i8 (p, 0_int64, p%nelem, arr, err)
   end subroutine capnp_list_set_items_i8
   !> Copy count elements into arr, starting at offset.
   !> Kind, stride, and the slice bounds are checked once.
   !> A failed check leaves arr unchanged.
   module recursive subroutine capnp_list_get_slice_i16 (p, offset, count, arr, err)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: offset, count
      integer(int16), intent(inout), target :: arr(0:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      integer(int8), pointer :: bytes(:)
      integer(int64) :: step, base, i
      logical :: le
      if (p%esize == unread_esize) then
         r = opened(p)
         call capnp_list_get_slice_i16 (r, offset, count, arr, err)
         return
      end if
      err = CAPNP_OK
      if (count < 0_int64) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (count == 0_int64 .and. offset == 0_int64 .and. capnp_list_len(p) == 0_int64) return
      step = list_data_stride(p, 16)
      if (step < 0_int64) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (.not. slice_in_range(p%nelem, offset, count)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (size(arr, kind=int64) < count) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (count == 0_int64) return
      bytes => slice_bytes(p)
      if (.not. associated(bytes)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      base = p%off + offset*step
      if (base < 0_int64 .or. (count - 1_int64)*step > size(bytes, kind=int64) - 2_int64 - base) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      le = host_little()
      if (le .and. step == 2_int64 .and. is_contiguous(arr)) then
         call capnp_memcpy(c_loc(arr(0)), c_loc(bytes(base)), &
                           int(count*2_int64, c_size_t))
      else if (le .and. mod(step, 2_int64) == 0_int64) then
         block
            integer(int16), pointer :: view(:)
            integer :: span, j
            integer(int64) :: jump, span64
            view => null()
            jump = step/2_int64
            span64 = (count - 1_int64)*jump + 1_int64
            if (span64 <= int(huge(span), int64)) then
               span = int(span64)
               call c_f_pointer(c_loc(bytes(base)), view, [span])
               if (jump == 1_int64) then
                  arr(0_int64:count - 1_int64) = view(1:span)
               else
                  do i = 0_int64, count - 1_int64
                     j = 1 + int(i*jump)
                     arr(i) = view(j)
                  end do
               end if
            else
               do i = 0_int64, count - 1_int64
                  arr(i) = cp_get_i16 (bytes, base + i*step)
               end do
            end if
         end block
      else
         do i = 0_int64, count - 1_int64
            arr(i) = cp_get_i16 (bytes, base + i*step)
         end do
      end if
   end subroutine capnp_list_get_slice_i16

   !> Copy count elements from arr, starting at offset.
   !> Kind, stride, and the slice bounds are checked once.
   !> A failed check leaves the message bytes unchanged.
   module recursive subroutine capnp_list_set_slice_i16 (p, offset, count, arr, err)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: offset, count
      integer(int16), intent(in), target :: arr(0:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      integer(int8), pointer :: bytes(:)
      integer(int64) :: step, base, i, nbytes, pad
      logical :: le
      if (p%esize == unread_esize) then
         if (stale_handle(p)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         r = opened(p)
         call capnp_list_set_slice_i16 (r, offset, count, arr, err)
         return
      end if
      if (stale_handle(p)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      err = CAPNP_OK
      if (count < 0_int64) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (p%frozen) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (count == 0_int64 .and. offset == 0_int64 .and. capnp_list_len(p) == 0_int64) return
      step = list_data_stride(p, 16)
      if (step < 0_int64) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (.not. slice_in_range(p%nelem, offset, count)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (size(arr, kind=int64) < count) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (count == 0_int64) return
      if (associated(p%msg)) then
         call capnp_seg_live(p, err)
         if (err /= CAPNP_OK) return
      end if
      bytes => slice_bytes(p)
      if (.not. associated(bytes)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      base = p%off + offset*step
      le = host_little()
      if (le .and. step == 2_int64 .and. is_contiguous(arr)) then
         nbytes = count*step
         call capnp_memcpy(c_loc(bytes(base)), c_loc(arr(0)), &
                           int(nbytes, c_size_t))
         ! A full overwrite of a list allocated with zero false. The body
         ! is the caller's bytes. Only the word tail still has to be clear.
         if (offset == 0_int64 .and. count == p%nelem) then
            pad = iand(8_int64 - iand(nbytes, 7_int64), 7_int64)
            if (pad > 0_int64) &
               call capnp_memset(c_loc(bytes(base + nbytes)), 0_c_int, &
                                 int(pad, c_size_t))
         end if
      else if (le .and. mod(step, 2_int64) == 0_int64) then
         block
            integer(int16), pointer :: view(:)
            integer :: span, j
            integer(int64) :: jump, span64
            view => null()
            jump = step/2_int64
            span64 = (count - 1_int64)*jump + 1_int64
            if (span64 <= int(huge(span), int64)) then
               span = int(span64)
               call c_f_pointer(c_loc(bytes(base)), view, [span])
               if (jump == 1_int64) then
                  view(1:span) = arr(0_int64:count - 1_int64)
               else
                  do i = 0_int64, count - 1_int64
                     j = 1 + int(i*jump)
                     view(j) = arr(i)
                  end do
               end if
            else
               do i = 0_int64, count - 1_int64
                  call cp_put_i16 (bytes, base + i*step, arr(i))
               end do
            end if
         end block
      else
         do i = 0_int64, count - 1_int64
            call cp_put_i16 (bytes, base + i*step, arr(i))
         end do
      end if
   end subroutine capnp_list_set_slice_i16

   !> Copy the whole list into arr.
   !> size(arr) must equal the length.
   module recursive subroutine capnp_list_get_items_i16 (p, arr, err)
      type(capnp_ptr_t), intent(in) :: p
      integer(int16), intent(inout), target :: arr(0:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      if (p%esize == unread_esize) then
         r = opened(p)
         call capnp_list_get_items_i16 (r, arr, err)
         return
      end if
      err = CAPNP_OK
      if (size(arr, kind=int64) == 0_int64 .and. capnp_list_len(p) == 0_int64) return
      if (list_data_stride(p, 16) < 0_int64) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (size(arr, kind=int64) /= p%nelem) then
         err = CAPNP_ERR_ARG
         return
      end if
      call capnp_list_get_slice_i16 (p, 0_int64, p%nelem, arr, err)
   end subroutine capnp_list_get_items_i16

   !> Copy the whole list from arr.
   !> size(arr) must equal the length.
   module recursive subroutine capnp_list_set_items_i16 (p, arr, err)
      type(capnp_ptr_t), intent(in) :: p
      integer(int16), intent(in), target :: arr(0:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      if (p%esize == unread_esize) then
         if (stale_handle(p)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         r = opened(p)
         call capnp_list_set_items_i16 (r, arr, err)
         return
      end if
      if (stale_handle(p)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      err = CAPNP_OK
      if (p%frozen) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (size(arr, kind=int64) == 0_int64 .and. capnp_list_len(p) == 0_int64) return
      if (list_data_stride(p, 16) < 0_int64) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (size(arr, kind=int64) /= p%nelem) then
         err = CAPNP_ERR_ARG
         return
      end if
      call capnp_list_set_slice_i16 (p, 0_int64, p%nelem, arr, err)
   end subroutine capnp_list_set_items_i16
   !> Copy count elements into arr, starting at offset.
   !> Kind, stride, and the slice bounds are checked once.
   !> A failed check leaves arr unchanged.
   module recursive subroutine capnp_list_get_slice_i32 (p, offset, count, arr, err)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: offset, count
      integer(int32), intent(inout), target :: arr(0:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      integer(int8), pointer :: bytes(:)
      integer(int64) :: step, base, i
      logical :: le
      if (p%esize == unread_esize) then
         r = opened(p)
         call capnp_list_get_slice_i32 (r, offset, count, arr, err)
         return
      end if
      err = CAPNP_OK
      if (count < 0_int64) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (count == 0_int64 .and. offset == 0_int64 .and. capnp_list_len(p) == 0_int64) return
      step = list_data_stride(p, 32)
      if (step < 0_int64) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (.not. slice_in_range(p%nelem, offset, count)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (size(arr, kind=int64) < count) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (count == 0_int64) return
      bytes => slice_bytes(p)
      if (.not. associated(bytes)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      base = p%off + offset*step
      if (base < 0_int64 .or. (count - 1_int64)*step > size(bytes, kind=int64) - 4_int64 - base) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      le = host_little()
      if (le .and. step == 4_int64 .and. is_contiguous(arr)) then
         call capnp_memcpy(c_loc(arr(0)), c_loc(bytes(base)), &
                           int(count*4_int64, c_size_t))
      else if (le .and. mod(step, 4_int64) == 0_int64) then
         block
            integer(int32), pointer :: view(:)
            integer :: span, j
            integer(int64) :: jump, span64
            view => null()
            jump = step/4_int64
            span64 = (count - 1_int64)*jump + 1_int64
            if (span64 <= int(huge(span), int64)) then
               span = int(span64)
               call c_f_pointer(c_loc(bytes(base)), view, [span])
               if (jump == 1_int64) then
                  arr(0_int64:count - 1_int64) = view(1:span)
               else
                  do i = 0_int64, count - 1_int64
                     j = 1 + int(i*jump)
                     arr(i) = view(j)
                  end do
               end if
            else
               do i = 0_int64, count - 1_int64
                  arr(i) = cp_get_i32 (bytes, base + i*step)
               end do
            end if
         end block
      else
         do i = 0_int64, count - 1_int64
            arr(i) = cp_get_i32 (bytes, base + i*step)
         end do
      end if
   end subroutine capnp_list_get_slice_i32

   !> Copy count elements from arr, starting at offset.
   !> Kind, stride, and the slice bounds are checked once.
   !> A failed check leaves the message bytes unchanged.
   module recursive subroutine capnp_list_set_slice_i32 (p, offset, count, arr, err)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: offset, count
      integer(int32), intent(in), target :: arr(0:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      integer(int8), pointer :: bytes(:)
      integer(int64) :: step, base, i, nbytes, pad
      logical :: le
      if (p%esize == unread_esize) then
         if (stale_handle(p)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         r = opened(p)
         call capnp_list_set_slice_i32 (r, offset, count, arr, err)
         return
      end if
      if (stale_handle(p)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      err = CAPNP_OK
      if (count < 0_int64) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (p%frozen) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (count == 0_int64 .and. offset == 0_int64 .and. capnp_list_len(p) == 0_int64) return
      step = list_data_stride(p, 32)
      if (step < 0_int64) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (.not. slice_in_range(p%nelem, offset, count)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (size(arr, kind=int64) < count) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (count == 0_int64) return
      if (associated(p%msg)) then
         call capnp_seg_live(p, err)
         if (err /= CAPNP_OK) return
      end if
      bytes => slice_bytes(p)
      if (.not. associated(bytes)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      base = p%off + offset*step
      le = host_little()
      if (le .and. step == 4_int64 .and. is_contiguous(arr)) then
         nbytes = count*step
         call capnp_memcpy(c_loc(bytes(base)), c_loc(arr(0)), &
                           int(nbytes, c_size_t))
         ! A full overwrite of a list allocated with zero false. The body
         ! is the caller's bytes. Only the word tail still has to be clear.
         if (offset == 0_int64 .and. count == p%nelem) then
            pad = iand(8_int64 - iand(nbytes, 7_int64), 7_int64)
            if (pad > 0_int64) &
               call capnp_memset(c_loc(bytes(base + nbytes)), 0_c_int, &
                                 int(pad, c_size_t))
         end if
      else if (le .and. mod(step, 4_int64) == 0_int64) then
         block
            integer(int32), pointer :: view(:)
            integer :: span, j
            integer(int64) :: jump, span64
            view => null()
            jump = step/4_int64
            span64 = (count - 1_int64)*jump + 1_int64
            if (span64 <= int(huge(span), int64)) then
               span = int(span64)
               call c_f_pointer(c_loc(bytes(base)), view, [span])
               if (jump == 1_int64) then
                  view(1:span) = arr(0_int64:count - 1_int64)
               else
                  do i = 0_int64, count - 1_int64
                     j = 1 + int(i*jump)
                     view(j) = arr(i)
                  end do
               end if
            else
               do i = 0_int64, count - 1_int64
                  call cp_put_i32 (bytes, base + i*step, arr(i))
               end do
            end if
         end block
      else
         do i = 0_int64, count - 1_int64
            call cp_put_i32 (bytes, base + i*step, arr(i))
         end do
      end if
   end subroutine capnp_list_set_slice_i32

   !> Copy the whole list into arr.
   !> size(arr) must equal the length.
   module recursive subroutine capnp_list_get_items_i32 (p, arr, err)
      type(capnp_ptr_t), intent(in) :: p
      integer(int32), intent(inout), target :: arr(0:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      if (p%esize == unread_esize) then
         r = opened(p)
         call capnp_list_get_items_i32 (r, arr, err)
         return
      end if
      err = CAPNP_OK
      if (size(arr, kind=int64) == 0_int64 .and. capnp_list_len(p) == 0_int64) return
      if (list_data_stride(p, 32) < 0_int64) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (size(arr, kind=int64) /= p%nelem) then
         err = CAPNP_ERR_ARG
         return
      end if
      call capnp_list_get_slice_i32 (p, 0_int64, p%nelem, arr, err)
   end subroutine capnp_list_get_items_i32

   !> Copy the whole list from arr.
   !> size(arr) must equal the length.
   module recursive subroutine capnp_list_set_items_i32 (p, arr, err)
      type(capnp_ptr_t), intent(in) :: p
      integer(int32), intent(in), target :: arr(0:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      if (p%esize == unread_esize) then
         if (stale_handle(p)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         r = opened(p)
         call capnp_list_set_items_i32 (r, arr, err)
         return
      end if
      if (stale_handle(p)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      err = CAPNP_OK
      if (p%frozen) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (size(arr, kind=int64) == 0_int64 .and. capnp_list_len(p) == 0_int64) return
      if (list_data_stride(p, 32) < 0_int64) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (size(arr, kind=int64) /= p%nelem) then
         err = CAPNP_ERR_ARG
         return
      end if
      call capnp_list_set_slice_i32 (p, 0_int64, p%nelem, arr, err)
   end subroutine capnp_list_set_items_i32
   !> Copy count elements into arr, starting at offset.
   !> Kind, stride, and the slice bounds are checked once.
   !> A failed check leaves arr unchanged.
   module recursive subroutine capnp_list_get_slice_i64 (p, offset, count, arr, err)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: offset, count
      integer(int64), intent(inout), target :: arr(0:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      integer(int8), pointer :: bytes(:)
      integer(int64) :: step, base, i
      logical :: le
      if (p%esize == unread_esize) then
         r = opened(p)
         call capnp_list_get_slice_i64 (r, offset, count, arr, err)
         return
      end if
      err = CAPNP_OK
      if (count < 0_int64) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (count == 0_int64 .and. offset == 0_int64 .and. capnp_list_len(p) == 0_int64) return
      step = list_data_stride(p, 64)
      if (step < 0_int64) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (.not. slice_in_range(p%nelem, offset, count)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (size(arr, kind=int64) < count) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (count == 0_int64) return
      bytes => slice_bytes(p)
      if (.not. associated(bytes)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      base = p%off + offset*step
      if (base < 0_int64 .or. (count - 1_int64)*step > size(bytes, kind=int64) - 8_int64 - base) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      le = host_little()
      if (le .and. step == 8_int64 .and. is_contiguous(arr)) then
         call capnp_memcpy(c_loc(arr(0)), c_loc(bytes(base)), &
                           int(count*8_int64, c_size_t))
      else if (le .and. mod(step, 8_int64) == 0_int64) then
         block
            integer(int64), pointer :: view(:)
            integer :: span, j
            integer(int64) :: jump, span64
            view => null()
            jump = step/8_int64
            span64 = (count - 1_int64)*jump + 1_int64
            if (span64 <= int(huge(span), int64)) then
               span = int(span64)
               call c_f_pointer(c_loc(bytes(base)), view, [span])
               if (jump == 1_int64) then
                  arr(0_int64:count - 1_int64) = view(1:span)
               else
                  do i = 0_int64, count - 1_int64
                     j = 1 + int(i*jump)
                     arr(i) = view(j)
                  end do
               end if
            else
               do i = 0_int64, count - 1_int64
                  arr(i) = cp_get_i64 (bytes, base + i*step)
               end do
            end if
         end block
      else
         do i = 0_int64, count - 1_int64
            arr(i) = cp_get_i64 (bytes, base + i*step)
         end do
      end if
   end subroutine capnp_list_get_slice_i64

   !> Copy count elements from arr, starting at offset.
   !> Kind, stride, and the slice bounds are checked once.
   !> A failed check leaves the message bytes unchanged.
   module recursive subroutine capnp_list_set_slice_i64 (p, offset, count, arr, err)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: offset, count
      integer(int64), intent(in), target :: arr(0:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      integer(int8), pointer :: bytes(:)
      integer(int64) :: step, base, i, nbytes, pad
      logical :: le
      if (p%esize == unread_esize) then
         if (stale_handle(p)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         r = opened(p)
         call capnp_list_set_slice_i64 (r, offset, count, arr, err)
         return
      end if
      if (stale_handle(p)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      err = CAPNP_OK
      if (count < 0_int64) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (p%frozen) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (count == 0_int64 .and. offset == 0_int64 .and. capnp_list_len(p) == 0_int64) return
      step = list_data_stride(p, 64)
      if (step < 0_int64) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (.not. slice_in_range(p%nelem, offset, count)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (size(arr, kind=int64) < count) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (count == 0_int64) return
      if (associated(p%msg)) then
         call capnp_seg_live(p, err)
         if (err /= CAPNP_OK) return
      end if
      bytes => slice_bytes(p)
      if (.not. associated(bytes)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      base = p%off + offset*step
      le = host_little()
      if (le .and. step == 8_int64 .and. is_contiguous(arr)) then
         nbytes = count*step
         call capnp_memcpy(c_loc(bytes(base)), c_loc(arr(0)), &
                           int(nbytes, c_size_t))
         ! A full overwrite of a list allocated with zero false. The body
         ! is the caller's bytes. Only the word tail still has to be clear.
         if (offset == 0_int64 .and. count == p%nelem) then
            pad = iand(8_int64 - iand(nbytes, 7_int64), 7_int64)
            if (pad > 0_int64) &
               call capnp_memset(c_loc(bytes(base + nbytes)), 0_c_int, &
                                 int(pad, c_size_t))
         end if
      else if (le .and. mod(step, 8_int64) == 0_int64) then
         block
            integer(int64), pointer :: view(:)
            integer :: span, j
            integer(int64) :: jump, span64
            view => null()
            jump = step/8_int64
            span64 = (count - 1_int64)*jump + 1_int64
            if (span64 <= int(huge(span), int64)) then
               span = int(span64)
               call c_f_pointer(c_loc(bytes(base)), view, [span])
               if (jump == 1_int64) then
                  view(1:span) = arr(0_int64:count - 1_int64)
               else
                  do i = 0_int64, count - 1_int64
                     j = 1 + int(i*jump)
                     view(j) = arr(i)
                  end do
               end if
            else
               do i = 0_int64, count - 1_int64
                  call cp_put_i64 (bytes, base + i*step, arr(i))
               end do
            end if
         end block
      else
         do i = 0_int64, count - 1_int64
            call cp_put_i64 (bytes, base + i*step, arr(i))
         end do
      end if
   end subroutine capnp_list_set_slice_i64

   !> Copy the whole list into arr.
   !> size(arr) must equal the length.
   module recursive subroutine capnp_list_get_items_i64 (p, arr, err)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(inout), target :: arr(0:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      if (p%esize == unread_esize) then
         r = opened(p)
         call capnp_list_get_items_i64 (r, arr, err)
         return
      end if
      err = CAPNP_OK
      if (size(arr, kind=int64) == 0_int64 .and. capnp_list_len(p) == 0_int64) return
      if (list_data_stride(p, 64) < 0_int64) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (size(arr, kind=int64) /= p%nelem) then
         err = CAPNP_ERR_ARG
         return
      end if
      call capnp_list_get_slice_i64 (p, 0_int64, p%nelem, arr, err)
   end subroutine capnp_list_get_items_i64

   !> Copy the whole list from arr.
   !> size(arr) must equal the length.
   module recursive subroutine capnp_list_set_items_i64 (p, arr, err)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in), target :: arr(0:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      if (p%esize == unread_esize) then
         if (stale_handle(p)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         r = opened(p)
         call capnp_list_set_items_i64 (r, arr, err)
         return
      end if
      if (stale_handle(p)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      err = CAPNP_OK
      if (p%frozen) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (size(arr, kind=int64) == 0_int64 .and. capnp_list_len(p) == 0_int64) return
      if (list_data_stride(p, 64) < 0_int64) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (size(arr, kind=int64) /= p%nelem) then
         err = CAPNP_ERR_ARG
         return
      end if
      call capnp_list_set_slice_i64 (p, 0_int64, p%nelem, arr, err)
   end subroutine capnp_list_set_items_i64
   !> Copy count f32 elements into arr, starting at offset.
   !> Kind, stride, and the slice bounds are checked once.
   !> A failed check leaves arr unchanged.
   module recursive subroutine capnp_list_get_slice_f32 (p, offset, count, arr, err)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: offset, count
      real(real32), intent(inout), target :: arr(0:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      integer(int8), pointer :: bytes(:)
      integer(int64) :: step, base, i
      logical :: le
      if (p%esize == unread_esize) then
         r = opened(p)
         call capnp_list_get_slice_f32 (r, offset, count, arr, err)
         return
      end if
      err = CAPNP_OK
      if (count < 0_int64) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (count == 0_int64 .and. offset == 0_int64 .and. capnp_list_len(p) == 0_int64) return
      step = list_data_stride(p, 32)
      if (step < 0_int64) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (.not. slice_in_range(p%nelem, offset, count)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (size(arr, kind=int64) < count) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (count == 0_int64) return
      bytes => slice_bytes(p)
      if (.not. associated(bytes)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      base = p%off + offset*step
      if (base < 0_int64 .or. (count - 1_int64)*step > size(bytes, kind=int64) - 4_int64 - base) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      le = host_little()
      if (le .and. step == 4_int64 .and. is_contiguous(arr)) then
         call capnp_memcpy(c_loc(arr(0)), c_loc(bytes(base)), &
                           int(count*4_int64, c_size_t))
      else if (le .and. mod(step, 4_int64) == 0_int64) then
         block
            real(real32), pointer :: view(:)
            integer :: span, j
            integer(int64) :: jump, span64
            view => null()
            jump = step/4_int64
            span64 = (count - 1_int64)*jump + 1_int64
            if (span64 <= int(huge(span), int64)) then
               span = int(span64)
               call c_f_pointer(c_loc(bytes(base)), view, [span])
               if (jump == 1_int64) then
                  arr(0_int64:count - 1_int64) = view(1:span)
               else
                  do i = 0_int64, count - 1_int64
                     j = 1 + int(i*jump)
                     arr(i) = view(j)
                  end do
               end if
            else
               do i = 0_int64, count - 1_int64
                  arr(i) = cp_bits_f32 (cp_get_i32 (bytes, base + i*step))
               end do
            end if
         end block
      else
         do i = 0_int64, count - 1_int64
            arr(i) = cp_bits_f32 (cp_get_i32 (bytes, base + i*step))
         end do
      end if
   end subroutine capnp_list_get_slice_f32

   !> Copy count f32 elements from arr, starting at offset.
   !> Kind, stride, and the slice bounds are checked once.
   !> A failed check leaves the message bytes unchanged.
   module recursive subroutine capnp_list_set_slice_f32 (p, offset, count, arr, err)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: offset, count
      real(real32), intent(in), target :: arr(0:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      integer(int8), pointer :: bytes(:)
      integer(int64) :: step, base, i
      logical :: le
      if (p%esize == unread_esize) then
         if (stale_handle(p)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         r = opened(p)
         call capnp_list_set_slice_f32 (r, offset, count, arr, err)
         return
      end if
      if (stale_handle(p)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      err = CAPNP_OK
      if (count < 0_int64) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (p%frozen) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (count == 0_int64 .and. offset == 0_int64 .and. capnp_list_len(p) == 0_int64) return
      step = list_data_stride(p, 32)
      if (step < 0_int64) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (.not. slice_in_range(p%nelem, offset, count)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (size(arr, kind=int64) < count) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (count == 0_int64) return
      if (associated(p%msg)) then
         call capnp_seg_live(p, err)
         if (err /= CAPNP_OK) return
      end if
      bytes => slice_bytes(p)
      if (.not. associated(bytes)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      base = p%off + offset*step
      le = host_little()
      if (le .and. step == 4_int64 .and. is_contiguous(arr)) then
         call capnp_memcpy(c_loc(bytes(base)), c_loc(arr(0)), &
                           int(count*4_int64, c_size_t))
      else if (le .and. mod(step, 4_int64) == 0_int64) then
         block
            real(real32), pointer :: view(:)
            integer :: span, j
            integer(int64) :: jump, span64
            view => null()
            jump = step/4_int64
            span64 = (count - 1_int64)*jump + 1_int64
            if (span64 <= int(huge(span), int64)) then
               span = int(span64)
               call c_f_pointer(c_loc(bytes(base)), view, [span])
               if (jump == 1_int64) then
                  view(1:span) = arr(0_int64:count - 1_int64)
               else
                  do i = 0_int64, count - 1_int64
                     j = 1 + int(i*jump)
                     view(j) = arr(i)
                  end do
               end if
            else
               do i = 0_int64, count - 1_int64
                  call cp_put_i32 (bytes, base + i*step, cp_f32_bits(arr(i)))
               end do
            end if
         end block
      else
         do i = 0_int64, count - 1_int64
            call cp_put_i32 (bytes, base + i*step, cp_f32_bits(arr(i)))
         end do
      end if
   end subroutine capnp_list_set_slice_f32

   !> Copy the whole f32 list into arr.
   !> size(arr) must equal the length.
   module recursive subroutine capnp_list_get_items_f32 (p, arr, err)
      type(capnp_ptr_t), intent(in) :: p
      real(real32), intent(inout), target :: arr(0:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      if (p%esize == unread_esize) then
         r = opened(p)
         call capnp_list_get_items_f32 (r, arr, err)
         return
      end if
      err = CAPNP_OK
      if (size(arr, kind=int64) == 0_int64 .and. capnp_list_len(p) == 0_int64) return
      if (list_data_stride(p, 32) < 0_int64) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (size(arr, kind=int64) /= p%nelem) then
         err = CAPNP_ERR_ARG
         return
      end if
      call capnp_list_get_slice_f32 (p, 0_int64, p%nelem, arr, err)
   end subroutine capnp_list_get_items_f32

   !> Copy the whole f32 list from arr.
   !> size(arr) must equal the length.
   module recursive subroutine capnp_list_set_items_f32 (p, arr, err)
      type(capnp_ptr_t), intent(in) :: p
      real(real32), intent(in), target :: arr(0:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      if (p%esize == unread_esize) then
         if (stale_handle(p)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         r = opened(p)
         call capnp_list_set_items_f32 (r, arr, err)
         return
      end if
      if (stale_handle(p)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      err = CAPNP_OK
      if (p%frozen) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (size(arr, kind=int64) == 0_int64 .and. capnp_list_len(p) == 0_int64) return
      if (list_data_stride(p, 32) < 0_int64) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (size(arr, kind=int64) /= p%nelem) then
         err = CAPNP_ERR_ARG
         return
      end if
      call capnp_list_set_slice_f32 (p, 0_int64, p%nelem, arr, err)
   end subroutine capnp_list_set_items_f32
   !> Copy count f64 elements into arr, starting at offset.
   !> Kind, stride, and the slice bounds are checked once.
   !> A failed check leaves arr unchanged.
   module recursive subroutine capnp_list_get_slice_f64 (p, offset, count, arr, err)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: offset, count
      real(real64), intent(inout), target :: arr(0:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      integer(int8), pointer :: bytes(:)
      integer(int64) :: step, base, i
      logical :: le
      if (p%esize == unread_esize) then
         r = opened(p)
         call capnp_list_get_slice_f64 (r, offset, count, arr, err)
         return
      end if
      err = CAPNP_OK
      if (count < 0_int64) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (count == 0_int64 .and. offset == 0_int64 .and. capnp_list_len(p) == 0_int64) return
      step = list_data_stride(p, 64)
      if (step < 0_int64) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (.not. slice_in_range(p%nelem, offset, count)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (size(arr, kind=int64) < count) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (count == 0_int64) return
      bytes => slice_bytes(p)
      if (.not. associated(bytes)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      base = p%off + offset*step
      if (base < 0_int64 .or. (count - 1_int64)*step > size(bytes, kind=int64) - 8_int64 - base) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      le = host_little()
      if (le .and. step == 8_int64 .and. is_contiguous(arr)) then
         call capnp_memcpy(c_loc(arr(0)), c_loc(bytes(base)), &
                           int(count*8_int64, c_size_t))
      else if (le .and. mod(step, 8_int64) == 0_int64) then
         block
            real(real64), pointer :: view(:)
            integer :: span, j
            integer(int64) :: jump, span64
            view => null()
            jump = step/8_int64
            span64 = (count - 1_int64)*jump + 1_int64
            if (span64 <= int(huge(span), int64)) then
               span = int(span64)
               call c_f_pointer(c_loc(bytes(base)), view, [span])
               if (jump == 1_int64) then
                  arr(0_int64:count - 1_int64) = view(1:span)
               else
                  do i = 0_int64, count - 1_int64
                     j = 1 + int(i*jump)
                     arr(i) = view(j)
                  end do
               end if
            else
               do i = 0_int64, count - 1_int64
                  arr(i) = cp_bits_f64 (cp_get_i64 (bytes, base + i*step))
               end do
            end if
         end block
      else
         do i = 0_int64, count - 1_int64
            arr(i) = cp_bits_f64 (cp_get_i64 (bytes, base + i*step))
         end do
      end if
   end subroutine capnp_list_get_slice_f64

   !> Copy count f64 elements from arr, starting at offset.
   !> Kind, stride, and the slice bounds are checked once.
   !> A failed check leaves the message bytes unchanged.
   module recursive subroutine capnp_list_set_slice_f64 (p, offset, count, arr, err)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: offset, count
      real(real64), intent(in), target :: arr(0:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      integer(int8), pointer :: bytes(:)
      integer(int64) :: step, base, i
      logical :: le
      if (p%esize == unread_esize) then
         if (stale_handle(p)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         r = opened(p)
         call capnp_list_set_slice_f64 (r, offset, count, arr, err)
         return
      end if
      if (stale_handle(p)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      err = CAPNP_OK
      if (count < 0_int64) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (p%frozen) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (count == 0_int64 .and. offset == 0_int64 .and. capnp_list_len(p) == 0_int64) return
      step = list_data_stride(p, 64)
      if (step < 0_int64) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (.not. slice_in_range(p%nelem, offset, count)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (size(arr, kind=int64) < count) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (count == 0_int64) return
      if (associated(p%msg)) then
         call capnp_seg_live(p, err)
         if (err /= CAPNP_OK) return
      end if
      bytes => slice_bytes(p)
      if (.not. associated(bytes)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      base = p%off + offset*step
      le = host_little()
      if (le .and. step == 8_int64 .and. is_contiguous(arr)) then
         call capnp_memcpy(c_loc(bytes(base)), c_loc(arr(0)), &
                           int(count*8_int64, c_size_t))
      else if (le .and. mod(step, 8_int64) == 0_int64) then
         block
            real(real64), pointer :: view(:)
            integer :: span, j
            integer(int64) :: jump, span64
            view => null()
            jump = step/8_int64
            span64 = (count - 1_int64)*jump + 1_int64
            if (span64 <= int(huge(span), int64)) then
               span = int(span64)
               call c_f_pointer(c_loc(bytes(base)), view, [span])
               if (jump == 1_int64) then
                  view(1:span) = arr(0_int64:count - 1_int64)
               else
                  do i = 0_int64, count - 1_int64
                     j = 1 + int(i*jump)
                     view(j) = arr(i)
                  end do
               end if
            else
               do i = 0_int64, count - 1_int64
                  call cp_put_i64 (bytes, base + i*step, cp_f64_bits(arr(i)))
               end do
            end if
         end block
      else
         do i = 0_int64, count - 1_int64
            call cp_put_i64 (bytes, base + i*step, cp_f64_bits(arr(i)))
         end do
      end if
   end subroutine capnp_list_set_slice_f64

   !> Copy the whole f64 list into arr.
   !> size(arr) must equal the length.
   module recursive subroutine capnp_list_get_items_f64 (p, arr, err)
      type(capnp_ptr_t), intent(in) :: p
      real(real64), intent(inout), target :: arr(0:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      if (p%esize == unread_esize) then
         r = opened(p)
         call capnp_list_get_items_f64 (r, arr, err)
         return
      end if
      err = CAPNP_OK
      if (size(arr, kind=int64) == 0_int64 .and. capnp_list_len(p) == 0_int64) return
      if (list_data_stride(p, 64) < 0_int64) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (size(arr, kind=int64) /= p%nelem) then
         err = CAPNP_ERR_ARG
         return
      end if
      call capnp_list_get_slice_f64 (p, 0_int64, p%nelem, arr, err)
   end subroutine capnp_list_get_items_f64

   !> Copy the whole f64 list from arr.
   !> size(arr) must equal the length.
   module recursive subroutine capnp_list_set_items_f64 (p, arr, err)
      type(capnp_ptr_t), intent(in) :: p
      real(real64), intent(in), target :: arr(0:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      if (p%esize == unread_esize) then
         if (stale_handle(p)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         r = opened(p)
         call capnp_list_set_items_f64 (r, arr, err)
         return
      end if
      if (stale_handle(p)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      err = CAPNP_OK
      if (p%frozen) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (size(arr, kind=int64) == 0_int64 .and. capnp_list_len(p) == 0_int64) return
      if (list_data_stride(p, 64) < 0_int64) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (size(arr, kind=int64) /= p%nelem) then
         err = CAPNP_ERR_ARG
         return
      end if
      call capnp_list_set_slice_f64 (p, 0_int64, p%nelem, arr, err)
   end subroutine capnp_list_set_items_f64
   !> Copy count bool elements into arr, starting at offset.
   !> Kind and the slice bounds are checked once.
   !> A failed check leaves arr unchanged.
   !> Bit addresses match capnp_list_get_bool.
   module recursive subroutine capnp_list_get_slice_bool(p, offset, count, arr, err)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: offset, count
      logical, intent(inout) :: arr(0:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      integer(int8), pointer :: bytes(:)
      integer(int64) :: i, idx, byte
      if (p%esize == unread_esize) then
         r = opened(p)
         call capnp_list_get_slice_bool(r, offset, count, arr, err)
         return
      end if
      err = CAPNP_OK
      if (count < 0_int64) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (count == 0_int64 .and. offset == 0_int64 .and. capnp_list_len(p) == 0_int64) return
      if (.not. bool_list_readable(p)) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (.not. slice_in_range(p%nelem, offset, count)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (size(arr, kind=int64) < count) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (count == 0_int64) return
      bytes => slice_bytes(p)
      if (.not. associated(bytes)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (p%off < 0_int64 .or. p%off + (offset + count - 1_int64)/8_int64 >= size(bytes, kind=int64)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      do i = 0_int64, count - 1_int64
         idx = offset + i
         byte = p%off + idx/8_int64
         arr(i) = btest(bytes(byte), int(mod(idx, 8_int64)))
      end do
   end subroutine capnp_list_get_slice_bool

   !> Copy count bool elements from arr, starting at offset.
   !> Only a bit list is accepted, matching capnp_list_set_bool.
   !> A failed check leaves the message bytes unchanged.
   module recursive subroutine capnp_list_set_slice_bool(p, offset, count, arr, err)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: offset, count
      logical, intent(in) :: arr(0:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      integer(int8), pointer :: bytes(:)
      integer(int64) :: i, idx, byte
      integer :: bit
      if (p%esize == unread_esize) then
         if (stale_handle(p)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         r = opened(p)
         call capnp_list_set_slice_bool(r, offset, count, arr, err)
         return
      end if
      if (stale_handle(p)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      err = CAPNP_OK
      if (count < 0_int64) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (p%frozen) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (count == 0_int64 .and. offset == 0_int64 .and. capnp_list_len(p) == 0_int64) return
      if (p%kind /= CAPNP_PK_LIST .or. p%esize /= CAPNP_SZ_BIT .or. &
          .not. associated(p%msg)) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (.not. slice_in_range(p%nelem, offset, count)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (size(arr, kind=int64) < count) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (count == 0_int64) return
      if (associated(p%msg)) then
         call capnp_seg_live(p, err)
         if (err /= CAPNP_OK) return
      end if
      bytes => slice_bytes(p)
      if (.not. associated(bytes)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      do i = 0_int64, count - 1_int64
         idx = offset + i
         byte = p%off + idx/8_int64
         bit = int(mod(idx, 8_int64))
         if (arr(i)) then
            bytes(byte) = ibset(bytes(byte), bit)
         else
            bytes(byte) = ibclr(bytes(byte), bit)
         end if
      end do
   end subroutine capnp_list_set_slice_bool

   !> Copy the whole bool list into arr.
   !> size(arr) must equal the length.
   module recursive subroutine capnp_list_get_items_bool(p, arr, err)
      type(capnp_ptr_t), intent(in) :: p
      logical, intent(inout) :: arr(0:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      if (p%esize == unread_esize) then
         r = opened(p)
         call capnp_list_get_items_bool(r, arr, err)
         return
      end if
      err = CAPNP_OK
      if (size(arr, kind=int64) == 0_int64 .and. capnp_list_len(p) == 0_int64) return
      if (.not. bool_list_readable(p)) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (size(arr, kind=int64) /= p%nelem) then
         err = CAPNP_ERR_ARG
         return
      end if
      call capnp_list_get_slice_bool(p, 0_int64, p%nelem, arr, err)
   end subroutine capnp_list_get_items_bool

   !> Copy the whole bool list from arr.
   !> size(arr) must equal the length.
   module recursive subroutine capnp_list_set_items_bool(p, arr, err)
      type(capnp_ptr_t), intent(in) :: p
      logical, intent(in) :: arr(0:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      if (p%esize == unread_esize) then
         if (stale_handle(p)) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         r = opened(p)
         call capnp_list_set_items_bool(r, arr, err)
         return
      end if
      if (stale_handle(p)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      err = CAPNP_OK
      if (p%frozen) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (size(arr, kind=int64) == 0_int64 .and. capnp_list_len(p) == 0_int64) return
      if (p%kind /= CAPNP_PK_LIST .or. p%esize /= CAPNP_SZ_BIT .or. &
          .not. associated(p%msg)) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (size(arr, kind=int64) /= p%nelem) then
         err = CAPNP_ERR_ARG
         return
      end if
      call capnp_list_set_slice_bool(p, 0_int64, p%nelem, arr, err)
   end subroutine capnp_list_set_items_bool


   !> Continue a struct on the iterative walk. The handle lives in this
   !> frame, which runs once at the handoff.
   module recursive subroutine size_walk_struct(msg, seg, off, dw, pw, depth, words, err, note, &
                               budget)
      type(capnp_message_t), intent(inout), target :: msg
      integer, intent(in) :: seg, dw, pw, depth
      integer(int64), intent(in) :: off
      integer(int64), intent(inout) :: words
      integer, intent(out) :: err
      type(mark_t), pointer, optional :: note
      logical, intent(in), optional :: budget
      type(capnp_ptr_t) :: host
      host = capnp_ptr_t()
      host%msg => msg
      host%live_gen = msg%live_gen
      host%kind = CAPNP_PK_STRUCT
      host%seg = seg
      host%off = off
      host%dwords = dw
      host%pwords = pw
      host%depth = depth
      words = words + size_walk(host, depth, err, note, budget)
   end subroutine size_walk_struct

   !> Hand one slot to size_one. This procedure is compiled apart from
   !> size_struct_rec so the handle stays in this frame.
   !> gfortran 15.2.0 -fstack-usage reports size_one_slot at 240 bytes
   !> with -O0 and at 112 bytes with -O2 and with -O3.
   module recursive subroutine size_one_slot(msg, seg, off, dw, pw, depth, slot_i, words, err, &
                            note, budget)
      type(capnp_message_t), intent(inout), target :: msg
      integer, intent(in) :: seg, dw, pw, depth, slot_i
      integer(int64), intent(in) :: off
      integer(int64), intent(inout) :: words
      integer, intent(out) :: err
      type(mark_t), pointer, optional :: note
      logical, intent(in), optional :: budget
      type(capnp_ptr_t) :: host
      host = capnp_ptr_t()
      host%msg => msg
      host%live_gen = msg%live_gen
      host%kind = CAPNP_PK_STRUCT
      host%seg = seg
      host%off = off
      host%dwords = dw
      host%pwords = pw
      host%depth = depth
      call size_one(host, slot_i, depth, words, err, note, budget)
   end subroutine size_one_slot

   !> Success path for a single far whose landing pad is a struct or a
   !> scalar list. A struct with pointers returns the landing position in oseg,
   !> oat, odw, and opw. The caller counts that body, so this path adds
   !> those words only when opw is 0. Any other word returns false and
   !> leaves the error unset, so the general reader still reports it.
   module function size_far_plain(msg, w, depth, words, err, note, budget, &
                           oseg, oat, odw, opw) result(took)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_message_t), intent(inout), target :: msg
      integer(int64), intent(in) :: w
      integer, intent(in) :: depth
      integer(int64), intent(inout) :: words
      integer, intent(out) :: err
      type(mark_t), pointer, optional :: note
      logical, intent(in), optional :: budget
      integer, intent(out) :: oseg, odw, opw
      integer(int64), intent(out) :: oat
      logical :: took
      integer(int64) :: tseg64, pad, land, at, need, cnt
      integer :: tseg, k, cdw, cpw, es, sb
      logical :: do_budget
      err = CAPNP_OK
      took = .false.
      oseg = 0
      oat = 0_int64
      odw = 0
      opw = 0
      tseg64 = wp_far_seg(w)
      pad = wp_far_off(w)*8_int64
      if (tseg64 < 0_int64 .or. tseg64 >= int(msg%nsegs, int64)) return
      tseg = int(tseg64) + 1
      call capnp_message_table(msg, capnp__s1)
      if (capnp__s1(tseg)%len == 0_int64 .or. pad < 0_int64 .or. pad + 8_int64 > capnp__s1(tseg)%len) return
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(tseg), capnp__sb1, msg)
      land = cp_get_i64(capnp__sb1, pad)
      if (wp_kind(land) == CAPNP_WK_CAP .and. ibits(land, 2, 30) == 0_int64) return
      k = wp_kind(land)
      at = clamp_target(msg, tseg, pad + 8_int64 + int(wp_offset(land), int64)*8_int64)
      do_budget = .true.
      if (present(budget)) do_budget = budget
      if (k == CAPNP_WK_STRUCT) then
         cdw = wp_struct_dwords(land)
         cpw = wp_struct_pwords(land)
         need = int(cdw + cpw, int64)*8_int64
         call capnp_message_table(msg, capnp__s1)
         if (at < 0_int64 .or. at + need > capnp__s1(tseg)%len) return
         if (depth_exhausted(depth + 1, msg, err)) then

            took = .true.
            return
         end if
         if (do_budget) then
            if (.not. charge(msg, 8_int64, err)) then
               call set_mark(note, bop_read, ck_trav, 0_int64, 0_int64)
               took = .true.
               return
            end if
            if (.not. charge(msg, need, err)) then
               call set_mark(note, bop_read, ck_trav, 0_int64, 0_int64)
               took = .true.
               return
            end if
         end if
         oseg = tseg
         oat = at
         odw = cdw
         opw = cpw
         if (cpw == 0) words = words + int(cdw, int64)
         took = .true.
      else if (k == CAPNP_WK_LIST) then
         es = wp_list_esize(land)
         if (es <= CAPNP_SZ_VOID .or. es >= CAPNP_SZ_PTR) return
         sb = capnp_list_step_bits(es)
         cnt = wp_list_count(land)
         need = (int(sb, int64)*cnt + 7_int64)/8_int64
         call capnp_message_table(msg, capnp__s1)
         if (sb < 0 .or. at < 0_int64 .or. at + need > capnp__s1(tseg)%len) return
         if (depth_exhausted(depth + 1, msg, err)) then

            took = .true.
            return
         end if
         if (do_budget) then
            if (.not. charge(msg, 8_int64, err)) then
               call set_mark(note, bop_read, ck_trav, 0_int64, 0_int64)
               took = .true.
               return
            end if
            if (.not. charge(msg, word_round(need), err)) then
               call set_mark(note, bop_read, ck_trav, 0_int64, 0_int64)
               took = .true.
               return
            end if
         end if
         words = words + (cnt*int(sb, int64) + 63_int64)/64_int64
         took = .true.
      end if
   end function size_far_plain

   !> Success path for a double far whose tag is a struct or a scalar list.
   !> A struct with pointers returns the landing position in oseg, oat, odw,
   !> and opw. The caller counts that body, so this path adds those words
   !> only when opw is 0. Any other word returns false.
   module function size_dfar_plain(msg, w, depth, words, err, note, budget, &
                           oseg, oat, odw, opw) result(took)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_message_t), intent(inout), target :: msg
      integer(int64), intent(in) :: w
      integer, intent(in) :: depth
      integer(int64), intent(inout) :: words
      integer, intent(out) :: err
      type(mark_t), pointer, optional :: note
      logical, intent(in), optional :: budget
      integer, intent(out) :: oseg, odw, opw
      integer(int64), intent(out) :: oat
      logical :: took
      integer(int64) :: tseg64, pad, w0, tag, at, need, cnt, oseg64
      integer :: tseg, k, cdw, cpw, es, sb
      logical :: do_budget
      err = CAPNP_OK
      took = .false.
      oseg = 0
      oat = 0_int64
      odw = 0
      opw = 0
      tseg64 = wp_far_seg(w)
      pad = wp_far_off(w)*8_int64
      if (tseg64 < 0_int64 .or. tseg64 >= int(msg%nsegs, int64)) return
      tseg = int(tseg64) + 1
      call capnp_message_table(msg, capnp__s1)
      if (capnp__s1(tseg)%len == 0_int64 .or. pad < 0_int64 .or. pad + 16_int64 > capnp__s1(tseg)%len) return
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(tseg), capnp__sb1, msg)
      w0 = cp_get_i64(capnp__sb1, pad)
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(tseg), capnp__sb1, msg)
      tag = cp_get_i64(capnp__sb1, pad + 8_int64)
      if (wp_kind(tag) == CAPNP_WK_CAP .and. ibits(tag, 2, 30) == 0_int64) return
      if (wp_kind(w0) /= CAPNP_WK_FAR) return
      oseg64 = wp_far_seg(w0)
      if (oseg64 < 0_int64 .or. oseg64 >= int(msg%nsegs, int64)) return
      oseg = int(oseg64) + 1
      call capnp_message_table(msg, capnp__s1)
      if (capnp__s1(oseg)%len == 0_int64) return
      at = clamp_target(msg, oseg, wp_far_off(w0)*8_int64)
      do_budget = .true.
      if (present(budget)) do_budget = budget
      k = wp_kind(tag)
      if (k == CAPNP_WK_STRUCT) then
         cdw = wp_struct_dwords(tag)
         cpw = wp_struct_pwords(tag)
         need = int(cdw + cpw, int64)*8_int64
         call capnp_message_table(msg, capnp__s1)
         if (at < 0_int64 .or. at + need > capnp__s1(oseg)%len) return
         if (depth_exhausted(depth + 1, msg, err)) then
            took = .true.
            return
         end if
         if (do_budget) then
            if (.not. charge(msg, 16_int64, err)) then
               call set_mark(note, bop_read, ck_trav, 0_int64, 0_int64)
               took = .true.
               return
            end if
            if (.not. charge(msg, need, err)) then
               call set_mark(note, bop_read, ck_trav, 0_int64, 0_int64)
               took = .true.
               return
            end if
         end if
         oat = at
         odw = cdw
         opw = cpw
         if (cpw == 0) words = words + int(cdw, int64)
         took = .true.
      else if (k == CAPNP_WK_LIST) then
         es = wp_list_esize(tag)
         if (es <= CAPNP_SZ_VOID .or. es >= CAPNP_SZ_PTR) return
         sb = capnp_list_step_bits(es)
         cnt = wp_list_count(tag)
         need = (int(sb, int64)*cnt + 7_int64)/8_int64
         call capnp_message_table(msg, capnp__s1)
         if (sb < 0 .or. at < 0_int64 .or. at + need > capnp__s1(oseg)%len) return
         if (depth_exhausted(depth + 1, msg, err)) then

            took = .true.
            return
         end if
         if (do_budget) then
            if (.not. charge(msg, 16_int64, err)) then
               call set_mark(note, bop_read, ck_trav, 0_int64, 0_int64)
               took = .true.
               return
            end if
            if (.not. charge(msg, word_round(need), err)) then
               call set_mark(note, bop_read, ck_trav, 0_int64, 0_int64)
               took = .true.
               return
            end if
         end if
         words = words + (cnt*int(sb, int64) + 63_int64)/64_int64
         took = .true.
      end if
   end function size_dfar_plain

   !> One slot through copy_one. The two handles live in this frame.
   module recursive subroutine copy_one_slot(msg, srcmsg, sseg, soff, sdw, spw, dseg, doff, &
                            slot_i, depth, err, caps, src_ncaps, note)
      type(capnp_message_t), intent(inout), target :: msg, srcmsg
      integer, intent(in) :: sseg, sdw, spw, dseg, slot_i, depth
      integer(int64), intent(in) :: soff, doff
      integer, intent(out) :: err
      type(mark_t), pointer, optional :: note
      integer(int64), allocatable, intent(inout), optional :: caps(:)
      integer(int64), intent(in), optional :: src_ncaps
      type(capnp_ptr_t) :: src, dst
      src = capnp_ptr_t()
      src%msg => srcmsg
      src%live_gen = srcmsg%live_gen
      src%kind = CAPNP_PK_STRUCT
      src%seg = sseg
      src%off = soff
      src%dwords = sdw
      src%pwords = spw
      src%depth = depth
      dst = capnp_ptr_t()
      dst%msg => msg
      dst%live_gen = msg%live_gen
      dst%kind = CAPNP_PK_STRUCT
      dst%seg = dseg
      dst%off = doff
      dst%dwords = sdw
      dst%pwords = spw
      dst%depth = depth
      call copy_one(msg, src, dst, slot_i, depth, err, caps, src_ncaps, note)
   end subroutine copy_one_slot

   !> Copy one single-far pointer whose landing pad is a struct, or a
   !> scalar list of at most 8 bytes. A struct hit charges the landing
   !> pad and the struct body, copies the data words, and returns the
   !> source landing position in oseg, oat, odw and opw. The caller walks
   !> children when opw is greater than 0. A list hit copies the bytes
   !> and sets opw to 0. Any other word returns false and leaves the
   !> error unset.
   module function copy_far_struct_slot(msg, srcmsg, dst, slot_i, w, depth, err, &
                                 oseg, oat, odw, opw, made) result(took)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:), capnp__sb2(:), capnp__sb3(:)
      type(capnp_message_t), intent(inout), target :: msg, srcmsg
      type(capnp_ptr_t), intent(in) :: dst
      type(capnp_ptr_t), intent(inout) :: made
      integer, intent(in) :: slot_i, depth
      integer(int64), intent(in) :: w
      integer, intent(out) :: err
      integer, intent(out) :: oseg, odw, opw
      integer(int64), intent(out) :: oat
      logical :: took
      integer(int64) :: tseg64, pad, land, at, need, cnt
      integer :: tseg, dw, pw, es, sb
      err = CAPNP_OK
      took = .false.
      oseg = 0
      oat = 0_int64
      odw = 0
      opw = 0
      if (wp_kind(w) /= CAPNP_WK_FAR .or. wp_far_two(w)) return
      if (depth >= huge(0)) return
      if (.not. srcmsg%is_builder .and. depth + 1 >= srcmsg%depth_limit) return
      tseg64 = wp_far_seg(w)
      if (tseg64 < 0_int64 .or. tseg64 >= int(srcmsg%nsegs, int64)) return
      tseg = int(tseg64) + 1
      pad = wp_far_off(w)*8_int64
      call capnp_message_table(srcmsg, capnp__s1)
      if (capnp__s1(tseg)%len == 0_int64 .or. pad < 0_int64 .or. pad + 8_int64 > capnp__s1(tseg)%len) return
      call capnp_message_table(srcmsg, capnp__s1)
      call capnp_seg_view(capnp__s1(tseg), capnp__sb1, srcmsg)
      land = cp_get_i64(capnp__sb1, pad)
      if (wp_kind(land) == CAPNP_WK_STRUCT) then
         dw = wp_struct_dwords(land)
         pw = wp_struct_pwords(land)
         at = clamp_target(srcmsg, tseg, &
                           pad + 8_int64 + int(wp_offset(land), int64)*8_int64)
         need = int(dw + pw, int64)*8_int64
         call capnp_message_table(srcmsg, capnp__s1)
         if (at < 0_int64 .or. at + need > capnp__s1(tseg)%len) return
         if (.not. charge(srcmsg, 8_int64, err)) then
            took = .true.
            return
         end if
         if (.not. charge(srcmsg, need, err)) then
            took = .true.
            return
         end if
         made = capnp_new_struct(msg, dw, pw, err, dst%seg)
         if (err /= CAPNP_OK) then
            took = .true.
            return
         end if
         if (dw > 0) then
            call capnp_message_table(msg, capnp__s1)
            call capnp_seg_view(capnp__s1(made%seg), capnp__sb1, msg)
            call capnp_message_table(srcmsg, capnp__s1)
            call capnp_seg_view(capnp__s1(tseg), capnp__sb2, srcmsg)
            call capnp_memcpy(c_loc(capnp__sb1(made%off)), &
               c_loc(capnp__sb2(at)), &
               int(int(dw, int64)*8_int64, c_size_t))
         end if
         call capnp_setp(dst, slot_i, made, err)
         if (err /= CAPNP_OK) then
            took = .true.
            return
         end if
         oseg = tseg
         oat = at
         odw = dw
         opw = pw
         took = .true.
         return
      end if
      if (wp_kind(land) /= CAPNP_WK_LIST) return
      es = wp_list_esize(land)
      if (es < CAPNP_SZ_BYTE .or. es > CAPNP_SZ_EIGHT) return
      sb = capnp_list_step_bits(es)
      cnt = wp_list_count(land)
      if (sb < 0) return
      at = clamp_target(srcmsg, tseg, &
                        pad + 8_int64 + int(wp_offset(land), int64)*8_int64)
      need = (int(sb, int64)*cnt + 7_int64)/8_int64
      call capnp_message_table(srcmsg, capnp__s1)
      if (at < 0_int64 .or. at + need > capnp__s1(tseg)%len) return
      if (need > 8_int64) return
      if (.not. charge(srcmsg, 8_int64, err)) then
         took = .true.
         return
      end if
      if (.not. charge(srcmsg, word_round(need), err)) then
         took = .true.
         return
      end if
      made = capnp_new_list(msg, es, cnt, err, dst%seg)
      if (err /= CAPNP_OK) then
         took = .true.
         return
      end if
      if (need > 0_int64) then
         call capnp_message_table(made%msg, capnp__s1)
         call capnp_seg_view(capnp__s1(made%seg), capnp__sb3, made%msg)
         call capnp_message_table(srcmsg, capnp__s1)
         call capnp_seg_view(capnp__s1(tseg), capnp__sb2, srcmsg)
         capnp__sb3(made%off:made%off + need - 1_int64) = &
            capnp__sb2(at:at + need - 1_int64)
      end if
      call capnp_setp(dst, slot_i, made, err)
      if (err /= CAPNP_OK) then
         took = .true.
         return
      end if
      opw = 0
      took = .true.
   end function copy_far_struct_slot

end submodule capnp_message_walk

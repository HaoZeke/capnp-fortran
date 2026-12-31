!> Wire / codec unit tests using fortran-lang test-drive.
module test_wire
   use testdrive, only: unittest_type, error_type, check
   use, intrinsic :: iso_c_binding, only: c_associated, c_intptr_t, c_loc, c_ptr
   use capnp
   use capnp_codec, only: capnp_codec_new_struct, capnp_codec_alloc_list
   use capnp_dynamic, only: capnp_dyn_schema_t, capnp_dyn_load, capnp_dyn_find, &
                            capnp_dyn_field_schema, capnp_dyn_free, capnp_dyn_new_root, &
                            capnp_dyn_set_bool, capnp_dyn_setp, capnp_dyn_init_struct, &
                            capnp_dyn_init_list, capnp_dyn_getp, capnp_dyn_set_text, &
                            capnp_plan_field_t
   use rpc_capnp, only: message_t, message_new, message_unimplemented_init, &
                        payload_t, payload_new, payload_content_set, &
                        exception_t, exception_new, exception_reason_set
   use capnp_schema, only: type_list_element, TYPE_INT64
   use capnp_text, only: prefix_t, prefix_bind, prefix_struct, prefix_i64, &
                         prefix_f64, prefix_f32, prefix_bool, prefix_root, &
                         prefix_put_int, prefix_i32_list, prefix_text
   use capnp_union, only: capnp_set_which
   implicit none
   private

   public :: collect_wire, release_wire_tmp

   character(len=:), allocatable :: wire_root

contains

   subroutine collect_wire(testsuite)
      type(unittest_type), allocatable, intent(out) :: testsuite(:)
      allocate (testsuite(80))
      testsuite(1)%name = "endian"
      testsuite(1)%test => test_endian
      testsuite(2)%name = "pointer-words"
      testsuite(2)%test => test_pointer_words
      testsuite(3)%name = "empty-struct-offset-minus-one"
      testsuite(3)%test => test_empty_struct_offset
      testsuite(4)%name = "golden-single-struct"
      testsuite(4)%test => test_golden_single_struct
      testsuite(5)%name = "struct-fields-roundtrip"
      testsuite(5)%test => test_struct_fields_roundtrip
      testsuite(6)%name = "text-data"
      testsuite(6)%test => test_text_data
      testsuite(7)%name = "overwrite-text-zero"
      testsuite(7)%test => test_overwrite_text_zero
      testsuite(8)%name = "lists"
      testsuite(8)%test => test_lists
      testsuite(9)%name = "list-count-limit"
      testsuite(9)%test => test_list_count_limit
      testsuite(10)%name = "void-list-struct"
      testsuite(10)%test => test_void_list_struct
      testsuite(11)%name = "list-struct-depth"
      testsuite(11)%test => test_list_struct_depth
      testsuite(12)%name = "void-list-amplify"
      testsuite(12)%test => test_void_list_amplify
      testsuite(13)%name = "empty-list-amplify"
      testsuite(13)%test => test_empty_list_amplify
      testsuite(14)%name = "composite-list"
      testsuite(14)%test => test_composite_list
      testsuite(15)%name = "composite-count-unsigned"
      testsuite(15)%test => test_composite_count_unsigned
      testsuite(16)%name = "frozen-list-element"
      testsuite(16)%test => test_frozen_list_element
      testsuite(17)%name = "composite-list-adversarial"
      testsuite(17)%test => test_bad_composite
      testsuite(18)%name = "nested-struct"
      testsuite(18)%test => test_nested_struct
      testsuite(19)%name = "far-pointer"
      testsuite(19)%test => test_far_pointer
      testsuite(20)%name = "far-chain-rejected"
      testsuite(20)%test => test_far_chain_rejected
      testsuite(21)%name = "double-far-e2e"
      testsuite(21)%test => test_double_far_e2e
      testsuite(22)%name = "far-segment-overflow-zero"
      testsuite(22)%test => test_far_segment_overflow_zero
      testsuite(23)%name = "far-landing-pad-zero"
      testsuite(23)%test => test_far_landing_pad_zero
      testsuite(24)%name = "cross-message-copy-clears-slot"
      testsuite(24)%test => test_cross_message_copy_clears_slot
      testsuite(25)%name = "overwrite-zeroing"
      testsuite(25)%test => test_overwrite_zeroing
      testsuite(26)%name = "wire-capability"
      testsuite(26)%test => test_wire_capability
      testsuite(27)%name = "cap-reserved-bits"
      testsuite(27)%test => test_cap_reserved_bits
      testsuite(28)%name = "packed-spec-vectors"
      testsuite(28)%test => test_packed_spec_vectors
      testsuite(29)%name = "packed-roundtrip"
      testsuite(29)%test => test_packed_roundtrip
      testsuite(30)%name = "packed-incremental"
      testsuite(30)%test => test_packed_incremental
      testsuite(31)%name = "packed-unpack-finish"
      testsuite(31)%test => test_packed_unpack_finish
      testsuite(32)%name = "packed-size-limit"
      testsuite(32)%test => test_packed_size_limit
      testsuite(33)%name = "packed-segment-boundary"
      testsuite(33)%test => test_packed_segment_boundary
      testsuite(34)%name = "packed-header-boundary"
      testsuite(34)%test => test_packed_header_boundary
      testsuite(35)%name = "framing-errors"
      testsuite(35)%test => test_framing_errors
      testsuite(36)%name = "framing-many-segments"
      testsuite(36)%test => test_framing_many_segments
      testsuite(37)%name = "framing-file-limits"
      testsuite(37)%test => test_framing_file_limits
      testsuite(38)%name = "read-empty-file"
      testsuite(38)%test => test_read_empty_file
      testsuite(39)%name = "stream-reader-options"
      testsuite(39)%test => test_stream_reader_options
      testsuite(40)%name = "amplified-lists"
      testsuite(40)%test => test_amplified_lists
      testsuite(41)%name = "zero-size-target-clamp"
      testsuite(41)%test => test_zero_size_target_clamp
      testsuite(42)%name = "far-pointer-parity"
      testsuite(42)%test => test_far_pointer_parity
      testsuite(43)%name = "traversal-limit"
      testsuite(43)%test => test_traversal_limit
      testsuite(44)%name = "traversal-root-words"
      testsuite(44)%test => test_traversal_root_words
      testsuite(45)%name = "traversal-single-far"
      testsuite(45)%test => test_traversal_single_far
      testsuite(46)%name = "traversal-double-far"
      testsuite(46)%test => test_traversal_double_far
      testsuite(47)%name = "depth-limit"
      testsuite(47)%test => test_depth_limit
      testsuite(48)%name = "depth-limit-nested"
      testsuite(48)%test => test_depth_limit_nested
      testsuite(49)%name = "nest-limit-64"
      testsuite(49)%test => test_nest_limit_64
      testsuite(50)%name = "far-depth-one"
      testsuite(50)%test => test_far_depth_one
      testsuite(51)%name = "reader-options"
      testsuite(51)%test => test_reader_options
      testsuite(52)%name = "builder-options"
      testsuite(52)%test => test_builder_options
      testsuite(53)%name = "void-list-words"
      testsuite(53)%test => test_void_list_words
      testsuite(54)%name = "alloc-in-bounds"
      testsuite(54)%test => test_alloc_in_bounds
      testsuite(55)%name = "void-list-get-all"
      testsuite(55)%test => test_void_list_get_all
      testsuite(56)%name = "root-uninit"
      testsuite(56)%test => test_root_uninit
      testsuite(57)%name = "wide-list-get-all"
      testsuite(57)%test => test_wide_list_get_all
      testsuite(58)%name = "copy-empty-first-pointer"
      testsuite(58)%test => test_copy_empty_first_pointer
      testsuite(59)%name = "count-fits-bounds"
      testsuite(59)%test => test_count_fits_bounds
      testsuite(60)%name = "total-size-zero-lists"
      testsuite(60)%test => test_total_size_zero_lists
      testsuite(61)%name = "total-size-alias"
      testsuite(61)%test => test_total_size_alias
      testsuite(62)%name = "packed-empty-tail"
      testsuite(62)%test => test_packed_empty_tail
      testsuite(63)%name = "alloc-pad-cap"
      testsuite(63)%test => test_alloc_pad_cap
      testsuite(64)%name = "empty-deserialize-stale"
      testsuite(64)%test => test_empty_deserialize_stale
      testsuite(65)%name = "default-self-assign"
      testsuite(65)%test => test_default_self_assign
      testsuite(66)%name = "clear-assign-id"
      testsuite(66)%test => test_clear_assign_id
      testsuite(67)%name = "reinit-stale-segment"
      testsuite(67)%test => test_reinit_stale_segment
      testsuite(68)%name = "parent-view-assign"
      testsuite(68)%test => test_parent_view_assign
      testsuite(69)%name = "reinit-stale-stores"
      testsuite(69)%test => test_reinit_stale_stores
      testsuite(70)%name = "reinit-trunc-segment"
      testsuite(70)%test => test_reinit_trunc_segment
      testsuite(71)%name = "reinit-reuse-offset"
      testsuite(71)%test => test_reinit_reuse_offset
      testsuite(72)%name = "replace-live-gen"
      testsuite(72)%test => test_replace_live_gen
      testsuite(73)%name = "seg1-dead-span"
      testsuite(73)%test => test_seg1_dead_span
      testsuite(74)%name = "short-live-store"
      testsuite(74)%test => test_short_live_store
      testsuite(75)%name = "prefix-field-span"
      testsuite(75)%test => test_prefix_field_span
      testsuite(76)%name = "prefix-contract"
      testsuite(76)%test => test_prefix_contract
      testsuite(77)%name = "prefix-foreign-root"
      testsuite(77)%test => test_prefix_foreign_root
      testsuite(78)%name = "prefix-struct-view"
      testsuite(78)%test => test_prefix_struct_view
      testsuite(79)%name = "prefix-rewind-loose"
      testsuite(79)%test => test_prefix_rewind_loose
      testsuite(80)%name = "segment-view-strided"
      testsuite(80)%test => test_segment_view_strided
   end subroutine collect_wire

   subroutine test_endian(error)
      type(error_type), allocatable, intent(out) :: error
      integer(int8) :: buf(0:15)
      buf = 0_int8
      call cp_put_i32(buf, 0_int64, int(z'12345678', int32))
      call check(error, buf(0) == int(z'78', int8) .and. buf(1) == int(z'56', int8) .and. &
                  buf(2) == int(z'34', int8) .and. buf(3) == int(z'12', int8), 'endian: i32 LE bytes')
      if (allocated(error)) return
      call check(error, cp_get_i32(buf, 0_int64) == int(z'12345678', int32), 'endian: i32 round trip')
      if (allocated(error)) return
      call cp_put_i64(buf, 8_int64, -1_int64)
      call check(error, cp_get_i64(buf, 8_int64) == -1_int64, 'endian: i64 all-ones')
      if (allocated(error)) return
      call cp_put_i16(buf, 4_int64, -2_int16)
      call check(error, cp_get_i16(buf, 4_int64) == -2_int16, 'endian: i16 negative')
      if (allocated(error)) return
      call cp_put_f64(buf, 8_int64, 1.5_real64)
      call check(error, cp_get_f64(buf, 8_int64) == 1.5_real64, 'endian: f64 round trip')
      if (allocated(error)) return
   end subroutine test_endian
   subroutine test_pointer_words(error)
      type(error_type), allocatable, intent(out) :: error
      integer(int64) :: w
      w = wp_make_struct(0_int32, 1_int32, 0_int32)
      call check(error, w == int(z'0000000100000000', int64), 'ptr: struct C=1 D=0 golden')
      if (allocated(error)) return
      call check(error, wp_kind(w) == CAPNP_WK_STRUCT .and. wp_offset(w) == 0 .and. &
                  wp_struct_dwords(w) == 1 .and. wp_struct_pwords(w) == 0, 'ptr: struct decode')
      if (allocated(error)) return
      w = wp_make_struct(-2_int32, 3_int32, 4_int32)
      call check(error, wp_offset(w) == -2 .and. wp_struct_dwords(w) == 3 .and. &
                  wp_struct_pwords(w) == 4, 'ptr: negative offset')
      if (allocated(error)) return
      w = wp_make_list(5_int32, CAPNP_SZ_FOUR, 7_int64)
      call check(error, wp_kind(w) == CAPNP_WK_LIST .and. wp_offset(w) == 5 .and. &
                  wp_list_esize(w) == CAPNP_SZ_FOUR .and. wp_list_count(w) == 7_int64, &
                  'ptr: list decode')
      if (allocated(error)) return
      w = wp_make_far(.false., 3_int64, 1_int64)
      call check(error, wp_kind(w) == CAPNP_WK_FAR .and. .not. wp_far_two(w) .and. &
                  wp_far_off(w) == 3_int64 .and. wp_far_seg(w) == 1_int64, 'ptr: far decode')
      if (allocated(error)) return
      w = wp_make_far(.true., 0_int64, 2_int64)
      call check(error, wp_far_two(w), 'ptr: double-far flag')
      if (allocated(error)) return
      w = wp_make_cap(9_int64)
      call check(error, wp_kind(w) == CAPNP_WK_CAP .and. wp_cap_index(w) == 9_int64, 'ptr: cap decode')
      if (allocated(error)) return
      w = wp_make_struct(-1_int32, 0_int32, 0_int32)
      call check(error, wp_offset(w) == -1 .and. wp_struct_dwords(w) == 0 .and. &
                  wp_struct_pwords(w) == 0, 'ptr: empty struct B=-1')
      if (allocated(error)) return
   end subroutine test_pointer_words

   subroutine test_empty_struct_offset(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg, rmsg
      type(capnp_ptr_t) :: root, r
      integer(int8), allocatable :: bytes(:)
      integer :: err
      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 0, 0, err)
      call capnp_set_root(msg, root, err)
      call capnp_serialize_bytes(msg, bytes, err)
      call check(error, err == CAPNP_OK .and. size(bytes) >= 16, 'empty: framed')
      if (allocated(error)) return
      call check(error, bytes(8) == int(z'fc', int8) .and. bytes(9) == -1_int8 .and. &
                  bytes(10) == -1_int8 .and. bytes(11) == -1_int8, 'empty: 0xFFFFFFFC')
      if (allocated(error)) return
      call capnp_deserialize_bytes(bytes, rmsg, err)
      r = capnp_root(rmsg, err)
      call check(error, err == CAPNP_OK .and. r%kind == CAPNP_PK_STRUCT .and. &
                  r%dwords == 0 .and. r%pwords == 0, 'empty: read as struct not null')
      if (allocated(error)) return
      call capnp_message_free(msg)
      call capnp_message_free(rmsg)
   end subroutine test_empty_struct_offset
   !> Golden bytes: root struct with one data word holding u32 0x12345678.
   subroutine test_golden_single_struct(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root
      integer(int8), allocatable :: bytes(:)
      integer(int8) :: expect(0:23)
      integer :: err, i
      call capnp_message_init_builder(msg, err)
      call check(error, err == CAPNP_OK, 'golden: init')
      if (allocated(error)) return
      root = capnp_new_struct(msg, 1, 0, err)
      call capnp_set_u32(root, 0_int64, int(z'12345678', int64), err)
      call check(error, err == CAPNP_OK, 'golden: set field')
      if (allocated(error)) return
      call capnp_set_root(msg, root, err)
      call capnp_serialize_bytes(msg, bytes, err)
      call check(error, err == CAPNP_OK .and. size(bytes) == 24, 'golden: 24 bytes total')
      if (allocated(error)) return
      expect = 0_int8
      expect(4) = 2_int8                 ! segment size: 2 words
      expect(12) = 1_int8                ! root ptr: dwords=1 at byte 12
      expect(16) = int(z'78', int8)
      expect(17) = int(z'56', int8)
      expect(18) = int(z'34', int8)
      expect(19) = int(z'12', int8)
      do i = 0, 23
         if (bytes(i) /= expect(i)) then
            call check(error, .false., 'golden: byte mismatch')
            if (allocated(error)) return
            print '(a,i0,a,i0,a,i0)', '  byte ', i, ': got ', bytes(i), ' want ', expect(i)
            exit
         end if
      end do
      call capnp_message_free(msg)
   end subroutine test_golden_single_struct
   subroutine test_struct_fields_roundtrip(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg, rmsg
      type(capnp_ptr_t) :: root, r
      integer(int8), allocatable :: bytes(:)
      integer :: err
      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 4, 0, err)
      call capnp_set_i8(root, 0_int64, -5_int8, err)
      call capnp_set_i16(root, 2_int64, -300_int16, err)
      call capnp_set_i32(root, 4_int64, 123456_int32, err, default=7_int32)
      call capnp_set_i64(root, 8_int64, -9876543210_int64, err)
      call capnp_set_u8(root, 16_int64, 250_int16, err)
      call capnp_set_u16(root, 18_int64, 65500_int32, err)
      call capnp_set_u32(root, 20_int64, 4000000000_int64, err)
      call capnp_set_f32(root, 24_int64, 3.25_real32, err)
      call capnp_set_bool(root, 224_int64, .true., err)
      call capnp_set_bool(root, 225_int64, .true., err, default=.true.)
      call capnp_set_root(msg, root, err)
      call capnp_serialize_bytes(msg, bytes, err)
      call capnp_deserialize_bytes(bytes, rmsg, err)
      r = capnp_root(rmsg, err)
      call check(error, err == CAPNP_OK .and. r%kind == CAPNP_PK_STRUCT, 'fields: root resolves')
      if (allocated(error)) return
      call check(error, capnp_get_i8(r, 0_int64) == -5_int8, 'fields: i8')
      if (allocated(error)) return
      call check(error, capnp_get_i16(r, 2_int64) == -300_int16, 'fields: i16')
      if (allocated(error)) return
      call check(error, capnp_get_i32(r, 4_int64, default=7_int32) == 123456_int32, 'fields: i32+default')
      if (allocated(error)) return
      call check(error, capnp_get_i64(r, 8_int64) == -9876543210_int64, 'fields: i64')
      if (allocated(error)) return
      call check(error, capnp_get_u8(r, 16_int64) == 250_int16, 'fields: u8')
      if (allocated(error)) return
      call check(error, capnp_get_u16(r, 18_int64) == 65500_int32, 'fields: u16')
      if (allocated(error)) return
      call check(error, capnp_get_u32(r, 20_int64) == 4000000000_int64, 'fields: u32')
      if (allocated(error)) return
      call check(error, capnp_get_f32(r, 24_int64) == 3.25_real32, 'fields: f32')
      if (allocated(error)) return
      call check(error, capnp_get_bool(r, 224_int64), 'fields: bool set')
      if (allocated(error)) return
      call check(error, capnp_get_bool(r, 225_int64, default=.true.), 'fields: bool default XOR')
      if (allocated(error)) return
      ! Reads past the data section return defaults (older-schema semantics).
      call check(error, capnp_get_i32(r, 4096_int64, default=42_int32) == 42_int32, 'fields: OOB read -> default')
      if (allocated(error)) return
      call capnp_message_free(msg)
      call capnp_message_free(rmsg)
   end subroutine test_struct_fields_roundtrip
   subroutine test_text_data(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg, rmsg
      type(capnp_ptr_t) :: root, r, tl
      integer(int8), allocatable :: bytes(:), blob(:), rblob(:)
      character(len=:), allocatable :: s
      integer :: err
      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 0, 2, err)
      call capnp_set_text(root, 0, 'Hello, Cap''n Proto!', err)
      call check(error, err == CAPNP_OK, 'text: set')
      if (allocated(error)) return
      allocate (blob(0:4))
      blob = [0_int8, 1_int8, 2_int8, 3_int8, 4_int8]
      blob(0) = -34_int8 ! 0xde
      call capnp_set_data(root, 1, blob, err)
      call capnp_set_root(msg, root, err)
      call capnp_serialize_bytes(msg, bytes, err)
      call capnp_deserialize_bytes(bytes, rmsg, err)
      r = capnp_root(rmsg, err)
      call capnp_get_text(r, 0, s, err)
      call check(error, err == CAPNP_OK .and. s == 'Hello, Cap''n Proto!', 'text: round trip')
      if (allocated(error)) return
      ! Text wire shape: NUL included in element count.
      tl = capnp_getp(r, 0, err)
      call check(error, tl%kind == CAPNP_PK_LIST .and. tl%esize == CAPNP_SZ_BYTE .and. &
                  tl%nelem == 20_int64, 'text: count includes NUL')
      if (allocated(error)) return
      call capnp_get_data(r, 1, rblob, err)
      call check(error, err == CAPNP_OK .and. size(rblob) == 5 .and. all(rblob == blob), 'data: round trip')
      if (allocated(error)) return
      ! Absent pointer field reads as empty text, no error.
      call capnp_get_text(r, 5, s, err)
      call check(error, err == CAPNP_OK .and. len(s) == 0, 'text: absent -> empty')
      if (allocated(error)) return
      call capnp_message_free(msg)
      call capnp_message_free(rmsg)
   end subroutine test_text_data
   !> Overwriting Text must erase the previous bytes. Compared with the
   !> flat array from C++ 1.4.0 MallocMessageBuilder for Holder.text.
   subroutine test_overwrite_text_zero(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root
      integer(int8), allocatable :: bytes(:)
      integer(int8) :: expect(0:79)
      character(len=*), parameter :: hex = &
         '00000000090000000000000000000400' // &
         '00000000000000000000000000000000' // &
         '00000000000000000d0000001a000000' // &
         '00000000000000000000000000000000' // &
         '00000000000000006f6b000000000000'
      integer :: err, i
      do i = 0, 79
         expect(i) = int(hexdig(hex(2*i + 1:2*i + 1))*16 + &
                         hexdig(hex(2*i + 2:2*i + 2)), int8)
      end do
      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 0, 4, err)
      call capnp_set_root(msg, root, err)
      call capnp_set_text(root, 3, 'SECRET_PASSWORD_12345', err)
      call check(error, err == CAPNP_OK, 'overwrite: first text')
      if (allocated(error)) return
      call capnp_set_text(root, 3, 'ok', err)
      call check(error, err == CAPNP_OK, 'overwrite: second text')
      if (allocated(error)) return
      call capnp_serialize_bytes(msg, bytes, err)
      call check(error, err == CAPNP_OK .and. size(bytes) == 80, 'overwrite: 80 bytes')
      if (allocated(error)) return
      call check(error, all(bytes == expect), 'overwrite: matches C++ 1.4.0 bytes')
      if (allocated(error)) return
      call capnp_message_free(msg)
   contains
      pure function hexdig(ch) result(n)
         character(len=1), intent(in) :: ch
         integer :: n
         select case (ch)
         case ('0':'9')
            n = iachar(ch) - iachar('0')
         case ('a':'f')
            n = iachar(ch) - iachar('a') + 10
         case default
            n = 0
         end select
      end function hexdig
   end subroutine test_overwrite_text_zero
   subroutine test_lists(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg, rmsg
      type(capnp_ptr_t) :: root, lst, r, rl
      integer(int8), allocatable :: bytes(:)
      integer :: err, i
      integer(int32) :: v
      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 0, 2, err)
      lst = capnp_new_list(msg, CAPNP_SZ_FOUR, 5_int64, err)
      do i = 0, 4
         call capnp_list_set_i32(lst, int(i, int64), int(10*i + 1, int32), err)
      end do
      call capnp_setp(root, 0, lst, err)
      lst = capnp_new_list(msg, CAPNP_SZ_BIT, 10_int64, err)
      call capnp_list_set_bool(lst, 3_int64, .true., err)
      call capnp_list_set_bool(lst, 9_int64, .true., err)
      call capnp_setp(root, 1, lst, err)
      call capnp_set_root(msg, root, err)
      call capnp_serialize_bytes(msg, bytes, err)
      call capnp_deserialize_bytes(bytes, rmsg, err)
      r = capnp_root(rmsg, err)
      rl = capnp_getp(r, 0, err)
      call check(error, rl%kind == CAPNP_PK_LIST .and. capnp_list_len(rl) == 5_int64, 'list: i32 len')
      if (allocated(error)) return
      v = capnp_list_get_i32(rl, 3_int64, err)
      call check(error, err == CAPNP_OK .and. v == 31_int32, 'list: i32 element')
      if (allocated(error)) return
      rl = capnp_getp(r, 1, err)
      call check(error, capnp_list_len(rl) == 10_int64, 'list: bit len')
      if (allocated(error)) return
      call check(error, capnp_list_get_bool(rl, 3_int64, err) .and. .not. capnp_list_get_bool(rl, 4_int64, err), &
                  'list: bit elements')
      if (allocated(error)) return
      call check(error, capnp_list_get_bool(rl, 9_int64, err), 'list: last bit')
      if (allocated(error)) return
      call capnp_message_free(msg)
      call capnp_message_free(rmsg)
   end subroutine test_lists
   !> 2^29 elements is past LIST_ELEMENT_COUNT_BITS (common.h). C++ throws
   !> in initListPointer; 2^29-1 of List(Void) still allocates.
   subroutine test_list_count_limit(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: lst
      integer :: err
      call capnp_message_init_builder(msg, err)
      call check(error, err == CAPNP_OK, 'list-count: builder')
      if (allocated(error)) return
      lst = capnp_new_list(msg, CAPNP_SZ_VOID, 536870912_int64, err)
      call check(error, err == CAPNP_ERR_ARG, 'list-count: 2^29 void rejected')
      if (allocated(error)) return
      lst = capnp_new_composite_list(msg, 536870912_int64, 1, 0, err)
      call check(error, err == CAPNP_ERR_ARG, 'list-count: 2^29 composite rejected')
      if (allocated(error)) return
      lst = capnp_new_composite_list(msg, 536870912_int64, 0, 0, err)
      call check(error, err == CAPNP_ERR_ARG, 'list-count: 2^29 empty composite rejected')
      if (allocated(error)) return
      lst = capnp_new_list(msg, CAPNP_SZ_VOID, 536870911_int64, err)
      call check(error, err == CAPNP_OK .and. capnp_list_len(lst) == 536870911_int64, &
                  'list-count: 2^29-1 void accepted')
      if (allocated(error)) return
      call capnp_message_free(msg)
   end subroutine test_list_count_limit
   !> List(Void) upgrades to a struct list of zero-size elements. Field
   !> reads are defaults. layout.c++ readListPointer / getStructElement.
   subroutine test_void_list_struct(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root, lst, el
      integer(int8), allocatable :: buf(:)
      integer :: err
      allocate (buf(0:23))
      buf = 0_int8
      call cp_put_i32(buf, 0_int64, 0_int32)
      call cp_put_i32(buf, 4_int64, 2_int32)
      call cp_put_i64(buf, 8_int64, wp_make_struct(0_int32, 0_int32, 1_int32))
      call cp_put_i64(buf, 16_int64, wp_make_list(0_int32, CAPNP_SZ_VOID, 3_int64))
      call capnp_deserialize_bytes(buf, msg, err)
      call check(error, err == CAPNP_OK, 'void-struct: framing')
      if (allocated(error)) return
      root = capnp_root(msg, err)
      lst = capnp_getp(root, 0, err)
      call check(error, err == CAPNP_OK .and. lst%kind == CAPNP_PK_LIST .and. &
                  capnp_list_len(lst) == 3_int64, 'void-struct: list')
      if (allocated(error)) return
      el = capnp_list_get_struct(lst, 0, err)
      call check(error, err == CAPNP_OK .and. el%kind == CAPNP_PK_STRUCT, 'void-struct: element')
      if (allocated(error)) return
      call check(error, capnp_get_i64(el, 0_int64) == 0_int64, 'void-struct: default field')
      if (allocated(error)) return
      el = capnp_list_get_struct(lst, 2, err)
      call check(error, err == CAPNP_OK, 'void-struct: last element')
      if (allocated(error)) return
      call capnp_message_free(msg)
   end subroutine test_void_list_struct

   subroutine test_list_struct_depth(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg, rmsg
      type(capnp_ptr_t) :: root, list, el, child
      integer(int8), allocatable :: bytes(:)
      integer(int64) :: words
      integer :: err, i

      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 0, 1, err)
      list = capnp_new_composite_list(msg, 1_int64, 0, 1, err)
      el = capnp_list_get_struct(list, 0, err)
      child = capnp_new_struct(msg, 1, 0, err)
      call capnp_set_i64(child, 0_int64, 17_int64, err)
      call capnp_setp(el, 0, child, err)
      call capnp_setp(root, 0, list, err)
      call capnp_set_root(msg, root, err)
      call capnp_serialize_bytes(msg, bytes, err)

      ! Limit 2: ListReader::getStructElement itself fails nestingLimit > 0.
      call capnp_deserialize_bytes(bytes, rmsg, err, depth_limit=2)
      root = capnp_root(rmsg, err)
      list = capnp_getp(root, 0, err)
      call check(error, err == CAPNP_OK, 'list-depth: list resolves at limit 2')
      if (allocated(error)) then
         call capnp_message_free(msg)
         call capnp_message_free(rmsg)
         return
      end if
      el = capnp_list_get_struct(list, 0, err)
      call check(error, err == CAPNP_ERR_DEPTH, 'list-depth: get_struct fails at limit 2')
      call capnp_message_free(rmsg)
      if (allocated(error)) then
         call capnp_message_free(msg)
         return
      end if

      ! Limit 3: get_struct succeeds, child pointer fails at decremented depth.
      call capnp_deserialize_bytes(bytes, rmsg, err, depth_limit=3)
      root = capnp_root(rmsg, err)
      list = capnp_getp(root, 0, err)
      el = capnp_list_get_struct(list, 0, err)
      call check(error, err == CAPNP_OK, 'list-depth: get_struct succeeds at limit 3')
      if (allocated(error)) then
         call capnp_message_free(msg)
         call capnp_message_free(rmsg)
         return
      end if
      child = capnp_getp(el, 0, err)
      call check(error, err == CAPNP_ERR_DEPTH, 'list-depth: element consumes nesting level')
      call capnp_message_free(rmsg)
      if (allocated(error)) then
         call capnp_message_free(msg)
         return
      end if

      ! Limit 4: child resolves cleanly.
      call capnp_deserialize_bytes(bytes, rmsg, err, depth_limit=4)
      root = capnp_root(rmsg, err)
      list = capnp_getp(root, 0, err)
      el = capnp_list_get_struct(list, 0, err)
      child = capnp_getp(el, 0, err)
      call check(error, err == CAPNP_OK .and. capnp_get_i64(child, 0_int64) == 17_int64, &
                 'list-depth: child resolves at limit 4')
      call capnp_message_free(msg)
      call capnp_message_free(rmsg)
      if (allocated(error)) return

      ! Data-only composite list at limit 2: totalSize succeeds while get_struct fails.
      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 0, 1, err)
      list = capnp_new_composite_list(msg, 1_int64, 1, 0, err)
      call capnp_setp(root, 0, list, err)
      call capnp_set_root(msg, root, err)
      call capnp_serialize_bytes(msg, bytes, err)
      call capnp_deserialize_bytes(bytes, rmsg, err, depth_limit=2)
      root = capnp_root(rmsg, err)
      list = capnp_getp(root, 0, err)
      words = capnp_total_size(list, err)
      call check(error, err == CAPNP_OK .and. words == 2_int64, &
                 'list-depth: totalSize succeeds on data-only composite list at limit 2')
      if (allocated(error)) then
         call capnp_message_free(msg)
         call capnp_message_free(rmsg)
         return
      end if
      el = capnp_list_get_struct(list, 0, err)
      call check(error, err == CAPNP_ERR_DEPTH, &
                 'list-depth: data-only get_struct fails at limit 2')
      call capnp_message_free(msg)
      call capnp_message_free(rmsg)

      ! Builders carry no nesting limit in C++: a 40-level chain of struct
      ! lists reads back through the builder.
      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 0, 1, err)
      call capnp_set_root(msg, root, err)
      el = root
      do i = 1, 40
         list = capnp_new_composite_list(msg, 1_int64, 0, 1, err)
         call capnp_setp(el, 0, list, err)
         el = capnp_list_get_struct(list, 0, err)
      end do
      el = capnp_root(msg, err)
      do i = 1, 40
         list = capnp_getp(el, 0, err)
         if (err /= CAPNP_OK) exit
         el = capnp_list_get_struct(list, 0, err)
         if (err /= CAPNP_OK) exit
      end do
      call check(error, err == CAPNP_OK, 'list-depth: builder list chain reads back past 32 levels')
      call capnp_message_free(msg)
   end subroutine test_list_struct_depth
   !> List(Void) of 10^7 elements has no payload bytes but costs one word
   !> each (layout.c++ amplifiedRead). The default limit is 2^23 words.
   subroutine test_void_list_amplify(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root, lst
      integer(int8), allocatable :: buf(:)
      integer :: err
      allocate (buf(0:23))
      buf = 0_int8
      call cp_put_i32(buf, 0_int64, 0_int32)
      call cp_put_i32(buf, 4_int64, 2_int32)
      call cp_put_i64(buf, 8_int64, wp_make_struct(0_int32, 0_int32, 1_int32))
      call cp_put_i64(buf, 16_int64, wp_make_list(0_int32, CAPNP_SZ_VOID, 10000000_int64))
      call capnp_deserialize_bytes(buf, msg, err)
      call check(error, err == CAPNP_OK, 'void-amplify: framing')
      if (allocated(error)) return
      root = capnp_root(msg, err)
      call check(error, err == CAPNP_OK .and. root%kind == CAPNP_PK_STRUCT, 'void-amplify: root')
      if (allocated(error)) return
      lst = capnp_getp(root, 0, err)
      call check(error, err == CAPNP_ERR_TRAVERSAL, 'void-amplify: traversal')
      if (allocated(error)) return
      call check(error, lst%kind == CAPNP_PK_NULL, 'void-amplify: no list handle')
      if (allocated(error)) return
      call capnp_message_free(msg)
   end subroutine test_void_list_amplify
   !> Inline-composite list of 10^7 zero-word structs. The tag carries the
   !> count; the body is one word. layout.c++:2323 charges one word each.
   subroutine test_empty_list_amplify(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root, lst
      integer(int8), allocatable :: buf(:)
      integer(int64) :: tag
      integer :: err
      allocate (buf(0:31))
      buf = 0_int8
      call cp_put_i32(buf, 0_int64, 0_int32)
      call cp_put_i32(buf, 4_int64, 3_int32)
      call cp_put_i64(buf, 8_int64, wp_make_struct(0_int32, 0_int32, 1_int32))
      call cp_put_i64(buf, 16_int64, wp_make_list(0_int32, CAPNP_SZ_COMPOSITE, 0_int64))
      tag = shiftl(10000000_int64, 2)
      call cp_put_i64(buf, 24_int64, tag)
      call capnp_deserialize_bytes(buf, msg, err)
      call check(error, err == CAPNP_OK, 'empty-amplify: framing')
      if (allocated(error)) return
      root = capnp_root(msg, err)
      call check(error, err == CAPNP_OK .and. root%kind == CAPNP_PK_STRUCT, 'empty-amplify: root')
      if (allocated(error)) return
      lst = capnp_getp(root, 0, err)
      call check(error, err == CAPNP_ERR_TRAVERSAL, 'empty-amplify: traversal')
      if (allocated(error)) return
      call check(error, lst%kind == CAPNP_PK_NULL, 'empty-amplify: no list handle')
      if (allocated(error)) return
      call capnp_message_free(msg)
   end subroutine test_empty_list_amplify
   subroutine test_composite_list(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg, rmsg
      type(capnp_ptr_t) :: root, lst, el, r, rl
      integer(int8), allocatable :: bytes(:)
      character(len=:), allocatable :: s
      integer :: err, i
      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 0, 1, err)
      lst = capnp_new_composite_list(msg, 3_int64, 1, 1, err)
      call check(error, err == CAPNP_OK .and. lst%nelem == 3_int64, 'clist: new')
      if (allocated(error)) return
      do i = 0, 2
         el = capnp_list_get_struct(lst, i, err)
         call capnp_set_i32(el, 0_int64, int(100 + i, int32), err)
         call capnp_set_text(el, 0, 'element', err)
      end do
      call capnp_setp(root, 0, lst, err)
      call capnp_set_root(msg, root, err)
      call capnp_serialize_bytes(msg, bytes, err)
      call capnp_deserialize_bytes(bytes, rmsg, err)
      r = capnp_root(rmsg, err)
      rl = capnp_getp(r, 0, err)
      call check(error, err == CAPNP_OK .and. rl%esize == CAPNP_SZ_COMPOSITE .and. &
                  capnp_list_len(rl) == 3_int64, 'clist: read len')
      if (allocated(error)) return
      el = capnp_list_get_struct(rl, 2, err)
      call check(error, capnp_get_i32(el, 0_int64) == 102_int32, 'clist: element field')
      if (allocated(error)) return
      call capnp_get_text(el, 0, s, err)
      call check(error, s == 'element', 'clist: element text')
      if (allocated(error)) return
      call capnp_message_free(msg)
      call capnp_message_free(rmsg)
   end subroutine test_composite_list
   !> Tag word 0x0000000180000004 has bit 31 set and a 29-bit count of 1.
   !> layout.c++ inlineCompositeListElementCount returns 1, then [0] is 42.
   subroutine test_composite_count_unsigned(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root, lst, el
      integer(int8), allocatable :: buf(:)
      integer(int64) :: tag
      integer :: err
      allocate (buf(0:39))
      buf = 0_int8
      call cp_put_i32(buf, 0_int64, 0_int32)
      call cp_put_i32(buf, 4_int64, 4_int32)
      call cp_put_i64(buf, 8_int64, wp_make_struct(0_int32, 0_int32, 1_int32))
      call cp_put_i64(buf, 16_int64, wp_make_list(0_int32, CAPNP_SZ_COMPOSITE, 1_int64))
      tag = int(z'0000000180000004', int64)
      call cp_put_i64(buf, 24_int64, tag)
      call cp_put_i64(buf, 32_int64, 42_int64)
      call capnp_deserialize_bytes(buf, msg, err)
      call check(error, err == CAPNP_OK, 'composite-unsigned: framing')
      if (allocated(error)) return
      root = capnp_root(msg, err)
      lst = capnp_getp(root, 0, err)
      call check(error, err == CAPNP_OK .and. capnp_list_len(lst) == 1_int64, &
                  'composite-unsigned: length is 1')
      if (allocated(error)) return
      el = capnp_list_get_struct(lst, 0, err)
      call check(error, err == CAPNP_OK, 'composite-unsigned: element')
      if (allocated(error)) return
      call check(error, capnp_get_i64(el, 0_int64) == 42_int64, 'composite-unsigned: value')
      if (allocated(error)) return
      call capnp_message_free(msg)
   end subroutine test_composite_count_unsigned

   !> A struct element of a frozen list must refuse writes.
   subroutine test_frozen_list_element(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: lst, el
      integer :: err
      call capnp_message_init_builder(msg, err)
      call check(error, err == CAPNP_OK)
      if (allocated(error)) return
      lst = capnp_new_composite_list(msg, 1_int64, 1, 0, err)
      call check(error, err == CAPNP_OK)
      if (allocated(error)) return
      lst%frozen = .true.
      el = capnp_list_get_struct(lst, 0, err)
      call check(error, err == CAPNP_OK .and. el%frozen, 'frozen element carries the flag')
      if (allocated(error)) return
      call capnp_set_i32(el, 0_int64, 7_int32, err)
      call check(error, err == CAPNP_ERR_ARG .and. capnp_get_i32(el, 0_int64) == 0_int32, &
                 'frozen list element refuses a write')
      call capnp_message_free(msg)
   end subroutine test_frozen_list_element

   !> A composite list whose tag is not a struct, or whose element count
   !> does not fit the declared words, is rejected.
   subroutine test_bad_composite(error)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:), capnp__sb2(:)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg, rmsg
      type(capnp_ptr_t) :: root, lst, r, rl
      integer(int8), allocatable :: bytes(:)
      integer :: err

      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 0, 1, err)
      lst = capnp_new_composite_list(msg, 1_int64, 1, 0, err)
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(lst%seg), capnp__sb1, msg)
      call cp_put_i64(capnp__sb1, lst%off - 8_int64, &
                      wp_make_list(0_int32, CAPNP_SZ_BYTE, 1_int64))
      call capnp_setp(root, 0, lst, err)
      call capnp_set_root(msg, root, err)
      call capnp_serialize_bytes(msg, bytes, err)
      call capnp_deserialize_bytes(bytes, rmsg, err)
      r = capnp_root(rmsg, err)
      rl = capnp_getp(r, 0, err)
      call check(error, err == CAPNP_ERR_KIND, 'clist: non-struct tag')
      if (allocated(error)) return
      call capnp_message_free(msg)
      call capnp_message_free(rmsg)

      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 0, 1, err)
      lst = capnp_new_composite_list(msg, 1_int64, 1, 0, err)
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(lst%seg), capnp__sb1, msg)
      call cp_put_i64(capnp__sb1, lst%off - 8_int64, &
                      wp_make_struct(-1_int32, 1_int32, 0_int32))
      call capnp_setp(root, 0, lst, err)
      call capnp_set_root(msg, root, err)
      call capnp_serialize_bytes(msg, bytes, err)
      call capnp_deserialize_bytes(bytes, rmsg, err)
      r = capnp_root(rmsg, err)
      rl = capnp_getp(r, 0, err)
      call check(error, err == CAPNP_ERR_BOUNDS, 'clist: element count overruns words')
      if (allocated(error)) return
      call capnp_message_free(msg)
      call capnp_message_free(rmsg)

      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 0, 1, err)
      lst = capnp_new_composite_list(msg, 100_int64, 0, 0, err)
      call capnp_setp(root, 0, lst, err)
      call capnp_set_root(msg, root, err)
      call capnp_serialize_bytes(msg, bytes, err)
      call capnp_deserialize_bytes(bytes, rmsg, err, traversal_words=10_int64)
      r = capnp_root(rmsg, err)
      rl = capnp_getp(r, 0, err)
      call check(error, err == CAPNP_ERR_TRAVERSAL, 'clist: empty elements still count')
      if (allocated(error)) return
      call capnp_message_free(msg)
      call capnp_message_free(rmsg)

      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 0, 1, err)
      call capnp_set_root(msg, root, err)
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(root%seg), capnp__sb2, msg)
      call cp_put_i64(capnp__sb2, root%off, &
                      wp_make_struct(100000_int32, 1_int32, 0_int32))
      call capnp_serialize_bytes(msg, bytes, err)
      call capnp_deserialize_bytes(bytes, rmsg, err)
      r = capnp_root(rmsg, err)
      rl = capnp_getp(r, 0, err)
      call check(error, err == CAPNP_ERR_BOUNDS, 'wire: pointer past the segment')
      if (allocated(error)) return
      call capnp_message_free(msg)
      call capnp_message_free(rmsg)
   end subroutine test_bad_composite
   subroutine test_nested_struct(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg, rmsg
      type(capnp_ptr_t) :: root, kid, r, rk
      integer(int8), allocatable :: bytes(:)
      integer :: err
      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 1, 1, err)
      kid = capnp_new_struct(msg, 1, 0, err)
      call capnp_set_i64(kid, 0_int64, 777_int64, err)
      call capnp_setp(root, 0, kid, err)
      call capnp_set_i32(root, 0_int64, 1_int32, err)
      call capnp_set_root(msg, root, err)
      call capnp_serialize_bytes(msg, bytes, err)
      call capnp_deserialize_bytes(bytes, rmsg, err)
      r = capnp_root(rmsg, err)
      rk = capnp_getp(r, 0, err)
      call check(error, err == CAPNP_OK .and. rk%kind == CAPNP_PK_STRUCT, 'nested: resolves')
      if (allocated(error)) return
      call check(error, capnp_get_i64(rk, 0_int64) == 777_int64, 'nested: field')
      if (allocated(error)) return
      ! Out-of-range pointer index resolves null without error.
      rk = capnp_getp(r, 3, err)
      call check(error, err == CAPNP_OK .and. rk%kind == CAPNP_PK_NULL, 'nested: OOB ptr -> null')
      if (allocated(error)) return
      call capnp_message_free(msg)
      call capnp_message_free(rmsg)
   end subroutine test_nested_struct
   !> A tiny first segment forces the second object into a new segment, so
   !> the root's pointer field must become a far pointer.
   subroutine test_far_pointer(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg, rmsg
      type(capnp_ptr_t) :: root, kid, r, rk
      integer(int8), allocatable :: bytes(:)
      integer :: err
      call capnp_message_init_builder(msg, err, first_words=3_int64)
      root = capnp_new_struct(msg, 1, 1, err)   ! fills the first segment
      kid = capnp_new_struct(msg, 2, 0, err)    ! must spill to segment 2
      call check(error, msg%nsegs >= 2, 'far: second segment created')
      if (allocated(error)) return
      call check(error, root%seg /= kid%seg, 'far: objects in different segments')
      if (allocated(error)) return
      call capnp_set_i64(kid, 0_int64, 111_int64, err)
      call capnp_set_i64(kid, 8_int64, 222_int64, err)
      call capnp_setp(root, 0, kid, err)
      call check(error, err == CAPNP_OK, 'far: setp cross-segment')
      if (allocated(error)) return
      call capnp_set_root(msg, root, err)
      call capnp_serialize_bytes(msg, bytes, err)
      call capnp_deserialize_bytes(bytes, rmsg, err)
      r = capnp_root(rmsg, err)
      rk = capnp_getp(r, 0, err)
      call check(error, err == CAPNP_OK .and. rk%kind == CAPNP_PK_STRUCT, 'far: resolves through pad')
      if (allocated(error)) return
      call check(error, capnp_get_i64(rk, 0_int64) == 111_int64 .and. &
                  capnp_get_i64(rk, 8_int64) == 222_int64, 'far: fields intact')
      if (allocated(error)) return
      call capnp_message_free(msg)
      call capnp_message_free(rmsg)
   end subroutine test_far_pointer

   subroutine test_far_segment_overflow_zero(error)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root
      integer :: err

      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 2, 0, err)
      call capnp_set_root(msg, root, err)
      ! 2^31 - 1 overflows int32 addition `int(seg) + 1` before bounds checks.
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
      call cp_put_i64(capnp__sb1, 0_int64, &
                      wp_make_far(.false., 0_int64, 2147483647_int64))
      call capnp_set_root(msg, capnp_ptr_t(), err)
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
      call check(error, err == CAPNP_OK .and. &
                 cp_get_i64(capnp__sb1, 0_int64) == 0_int64, &
                 'far-segment: max int32 id is ignored while zeroing')
      if (allocated(error)) return

      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
      call cp_put_i64(capnp__sb1, 0_int64, &
                      wp_make_far(.false., 0_int64, 2147483648_int64))
      call capnp_set_root(msg, capnp_ptr_t(), err)
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
      call check(error, err == CAPNP_OK .and. &
                 cp_get_i64(capnp__sb1, 0_int64) == 0_int64, &
                 'far-segment: bit-31 id is ignored while zeroing')
      if (allocated(error)) return

      ! Double-far with out-of-range pad word 0 still zeroes its 16-byte pad.
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
      call cp_put_i64(capnp__sb1, 8_int64, &
                      wp_make_far(.false., 0_int64, 2147483647_int64))
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
      call cp_put_i64(capnp__sb1, 16_int64, &
                      wp_make_struct(0_int32, 1_int32, 0_int32))
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
      call cp_put_i64(capnp__sb1, 0_int64, &
                      wp_make_far(.true., 1_int64, 0_int64))
      call capnp_set_root(msg, capnp_ptr_t(), err)
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
      call check(error, err == CAPNP_OK .and. &
                 cp_get_i64(capnp__sb1, 0_int64) == 0_int64 .and. &
                 cp_get_i64(capnp__sb1, 8_int64) == 0_int64 .and. &
                 cp_get_i64(capnp__sb1, 16_int64) == 0_int64, &
                 'far-segment: double-far out-of-range id zeroes landing pad')
      call capnp_message_free(msg)
   end subroutine test_far_segment_overflow_zero

   subroutine test_far_landing_pad_zero(error)
      use capnp_arena, only: capnp_arena_alloc_in
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:), capnp__sb2(:), capnp__sb3(:)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root, cur, nxt
      integer :: err, i
      integer(int64) :: pad_off

      ! A chained landing pad is followed like C++ zeroObject: the body and
      ! every pad word in the chain are cleared.
      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 5, 0, err)
      call capnp_set_root(msg, root, err)
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
      call cp_put_i64(capnp__sb1, 8_int64, wp_make_far(.false., 2_int64, 0_int64))
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
      call cp_put_i64(capnp__sb1, 16_int64, wp_make_struct(0_int32, 1_int32, 0_int32))
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
      call cp_put_i64(capnp__sb1, 24_int64, 99_int64)
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
      call cp_put_i64(capnp__sb1, 0_int64, wp_make_far(.false., 1_int64, 0_int64))
      call capnp_set_root(msg, capnp_ptr_t(), err)
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
      call check(error, err == CAPNP_OK .and. &
                 cp_get_i64(capnp__sb1, 0_int64) == 0_int64 .and. &
                 cp_get_i64(capnp__sb1, 8_int64) == 0_int64 .and. &
                 cp_get_i64(capnp__sb1, 16_int64) == 0_int64 .and. &
                 cp_get_i64(capnp__sb1, 24_int64) == 0_int64, &
                 'far-pad-zero: far-to-far chain is cleared')
      call capnp_message_free(msg)
      if (allocated(error)) return

      ! Every hop of a 65-pad chain reaches the body.
      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 70, 0, err)
      call capnp_set_root(msg, root, err)
      do i = 1, 65
         call capnp_message_table(msg, capnp__s1)
         call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
         call cp_put_i64(capnp__sb1, int(i, int64)*8_int64, &
                         wp_make_far(.false., int(i + 1, int64), 0_int64))
      end do
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
      call cp_put_i64(capnp__sb1, 66_int64*8_int64, &
                      wp_make_struct(0_int32, 1_int32, 0_int32))
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
      call cp_put_i64(capnp__sb1, 67_int64*8_int64, 99_int64)
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
      call cp_put_i64(capnp__sb1, 0_int64, wp_make_far(.false., 1_int64, 0_int64))
      call capnp_set_root(msg, capnp_ptr_t(), err)
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
      call check(error, err == CAPNP_OK .and. &
                 cp_get_i64(capnp__sb1, 66_int64*8_int64) == 0_int64 .and. &
                 cp_get_i64(capnp__sb1, 67_int64*8_int64) == 0_int64, &
                 'far-pad-zero: every far hop reaches and zeroes the body')
      call capnp_message_free(msg)
      if (allocated(error)) return

      ! A self-looping pad and a two-pad cycle both terminate.
      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 2, 0, err)
      call capnp_set_root(msg, root, err)
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
      call cp_put_i64(capnp__sb1, 8_int64, wp_make_far(.false., 1_int64, 0_int64))
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
      call cp_put_i64(capnp__sb1, 0_int64, wp_make_far(.false., 1_int64, 0_int64))
      call capnp_set_root(msg, capnp_ptr_t(), err)
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
      call check(error, err == CAPNP_OK .and. &
                 cp_get_i64(capnp__sb1, 0_int64) == 0_int64 .and. &
                 cp_get_i64(capnp__sb1, 8_int64) == 0_int64, &
                 'far-pad-zero: self-looping far pad terminates cleanly')
      call capnp_message_free(msg)
      if (allocated(error)) return

      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 3, 0, err)
      call capnp_set_root(msg, root, err)
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
      call cp_put_i64(capnp__sb1, 8_int64, wp_make_far(.false., 2_int64, 0_int64))
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
      call cp_put_i64(capnp__sb1, 16_int64, wp_make_far(.false., 1_int64, 0_int64))
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
      call cp_put_i64(capnp__sb1, 0_int64, wp_make_far(.false., 1_int64, 0_int64))
      call capnp_set_root(msg, capnp_ptr_t(), err)
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
      call check(error, err == CAPNP_OK .and. &
                 cp_get_i64(capnp__sb1, 0_int64) == 0_int64 .and. &
                 cp_get_i64(capnp__sb1, 8_int64) == 0_int64 .and. &
                 cp_get_i64(capnp__sb1, 16_int64) == 0_int64, &
                 'far-pad-zero: two-pad far cycle terminates cleanly')
      call capnp_message_free(msg)
      if (allocated(error)) return

      ! Pad word 0 of a double-far may carry the double-far bit, as in C++.
      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 5, 0, err)
      call capnp_set_root(msg, root, err)
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
      call cp_put_i64(capnp__sb1, 8_int64, wp_make_far(.true., 3_int64, 0_int64))
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
      call cp_put_i64(capnp__sb1, 16_int64, wp_make_struct(0_int32, 1_int32, 0_int32))
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
      call cp_put_i64(capnp__sb1, 24_int64, 55_int64)
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
      call cp_put_i64(capnp__sb1, 0_int64, wp_make_far(.true., 1_int64, 0_int64))
      call capnp_set_root(msg, capnp_ptr_t(), err)
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
      call check(error, err == CAPNP_OK .and. &
                 cp_get_i64(capnp__sb1, 0_int64) == 0_int64 .and. &
                 cp_get_i64(capnp__sb1, 8_int64) == 0_int64 .and. &
                 cp_get_i64(capnp__sb1, 16_int64) == 0_int64 .and. &
                 cp_get_i64(capnp__sb1, 24_int64) == 0_int64, &
                 'far-pad-zero: double-far pad word 0 ignores the double-far bit')
      call capnp_message_free(msg)
      if (allocated(error)) return

      ! Valid single-far hop at depth = CAPNP_DEFAULT_DEPTH_LIMIT - 1 preserves depth.
      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 0, 1, err)
      call capnp_set_root(msg, root, err)
      cur = root
      do i = 2, CAPNP_DEFAULT_DEPTH_LIMIT - 1
         nxt = capnp_new_struct(msg, 0, 1, err)
         call capnp_setp(cur, 0, nxt, err)
         cur = nxt
      end do
      nxt = capnp_new_struct(msg, 1, 0, err)
      call capnp_set_i64(nxt, 0_int64, 77_int64, err)
      ! Place a valid single-far landing pad pointing to the 64th struct.
      call capnp_arena_alloc_in(msg, nxt%seg, 1_int64, pad_off, err)
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(nxt%seg), capnp__sb2, msg)
      call cp_put_i64(capnp__sb2, pad_off, &
                      wp_make_struct(int((nxt%off - (pad_off + 8_int64))/8_int64, int32), &
                                     1_int32, 0_int32))
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(cur%seg), capnp__sb3, msg)
      call cp_put_i64(capnp__sb3, cur%off, &
                      wp_make_far(.false., pad_off/8_int64, int(nxt%seg - 1, int64)))
      call capnp_set_root(msg, capnp_ptr_t(), err)
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(nxt%seg), capnp__sb2, msg)
      call check(error, err == CAPNP_OK .and. &
                 cp_get_i64(capnp__sb2, nxt%off) == 0_int64 .and. &
                 cp_get_i64(capnp__sb2, pad_off) == 0_int64, &
                 'far-pad-zero: valid single-far at max depth zeroes target')
      call capnp_message_free(msg)
   end subroutine test_far_landing_pad_zero

   subroutine test_cross_message_copy_clears_slot(error)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:), capnp__sb2(:)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: dst, src, rsrc
      type(capnp_ptr_t) :: old_root, sroot, schild, rroot
      integer(int8), allocatable :: bytes(:)
      integer :: err

      call capnp_message_init_builder(dst, err)
      old_root = capnp_new_struct(dst, 1, 0, err)
      call capnp_set_i64(old_root, 0_int64, 42_int64, err)
      call capnp_set_root(dst, old_root, err)

      call capnp_message_init_builder(src, err)
      sroot = capnp_new_struct(src, 0, 1, err)
      schild = capnp_new_struct(src, 1, 0, err)
      call capnp_set_i64(schild, 0_int64, 99_int64, err)
      call capnp_setp(sroot, 0, schild, err)
      call capnp_set_root(src, sroot, err)
      call capnp_serialize_bytes(src, bytes, err)
      call capnp_deserialize_bytes(bytes, rsrc, err, depth_limit=1)
      rroot = capnp_root(rsrc, err)
      call check(error, err == CAPNP_OK, 'cross-copy-clear: foreign root resolves at limit 1')
      if (allocated(error)) then
         call capnp_message_free(dst)
         call capnp_message_free(src)
         call capnp_message_free(rsrc)
         return
      end if

      call capnp_set_root(dst, rroot, err)
      call capnp_message_table(dst, capnp__s1)
      call capnp_seg_view(capnp__s1(old_root%seg), capnp__sb1, dst)
      call capnp_message_table(dst, capnp__s1)
      call capnp_seg_view(capnp__s1(1), capnp__sb2, dst)
      call check(error, err == CAPNP_ERR_DEPTH .and. &
                 cp_get_i64(capnp__sb1, old_root%off) == 0_int64 .and. &
                 cp_get_i64(capnp__sb2, 0_int64) == 0_int64, &
                 'cross-copy-clear: failed cross-message copy leaves slot zeroed')
      call capnp_message_free(dst)
      call capnp_message_free(src)
      call capnp_message_free(rsrc)
   end subroutine test_cross_message_copy_clears_slot

   subroutine test_overwrite_zeroing(error)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:), capnp__sb2(:), capnp__sb3(:)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root, old, child
      integer(int64) :: slot, far_w, pad_off
      integer :: err, pad_seg

      ! Recursive zeroing: overwriting root clears child body.
      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 1, 1, err)
      child = capnp_new_struct(msg, 1, 0, err)
      call capnp_set_i64(child, 0_int64, 123_int64, err)
      call capnp_setp(root, 0, child, err)
      call capnp_set_root(msg, root, err)
      call capnp_set_root(msg, capnp_ptr_t(), err)
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(child%seg), capnp__sb1, msg)
      call check(error, err == CAPNP_OK .and. &
                 cp_get_i64(capnp__sb1, child%off) == 0_int64, &
                 'overwrite: recursive target is zeroed')
      if (allocated(error)) then
         call capnp_message_free(msg)
         return
      end if

      ! Same-segment self-alias guard: writing the same target retains it.
      root = capnp_new_struct(msg, 1, 1, err)
      child = capnp_new_struct(msg, 1, 0, err)
      call capnp_set_i64(child, 0_int64, 456_int64, err)
      call capnp_setp(root, 0, child, err)
      call capnp_setp(root, 0, child, err)
      call check(error, err == CAPNP_OK .and. &
                 capnp_get_i64(child, 0_int64) == 456_int64, &
                 'overwrite: self-alias retains the target')
      call capnp_message_free(msg)
      if (allocated(error)) return

      ! The replacement can be a child of the object being replaced. Its
      ! body must survive while the old parent is cleared.
      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 0, 1, err)
      old = capnp_new_struct(msg, 0, 1, err)
      child = capnp_new_struct(msg, 1, 0, err)
      call capnp_set_i64(child, 0_int64, 654_int64, err)
      call capnp_setp(old, 0, child, err)
      call capnp_setp(root, 0, old, err)
      call capnp_setp(root, 0, child, err)
      call check(error, err == CAPNP_OK .and. capnp_get_i64(child, 0_int64) == 654_int64, &
                 'overwrite: replacement child is retained')
      call capnp_message_free(msg)
      if (allocated(error)) return

      ! Cross-segment far overwrite: zeroes both remote body and landing pad.
      call capnp_message_init_builder(msg, err, first_words=2_int64)
      root = capnp_new_struct(msg, 0, 1, err)
      call capnp_set_root(msg, root, err)
      child = capnp_new_struct(msg, 2, 0, err)
      call check(error, child%seg /= root%seg, 'overwrite: child on second segment')
      if (allocated(error)) then
         call capnp_message_free(msg)
         return
      end if
      call capnp_set_i64(child, 0_int64, 789_int64, err)
      call capnp_setp(root, 0, child, err)
      slot = root%off + int(root%dwords, int64)*8_int64
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(root%seg), capnp__sb2, msg)
      far_w = cp_get_i64(capnp__sb2, slot)
      call check(error, wp_kind(far_w) == CAPNP_WK_FAR .and. .not. wp_far_two(far_w), &
                 'overwrite: cross-segment slot encodes single far pointer')
      if (allocated(error)) then
         call capnp_message_free(msg)
         return
      end if
      pad_seg = int(wp_far_seg(far_w)) + 1
      pad_off = wp_far_off(far_w)*8_int64

      ! Cross-segment far self-alias guard retains remote target.
      call capnp_setp(root, 0, child, err)
      call check(error, err == CAPNP_OK .and. &
                 capnp_get_i64(child, 0_int64) == 789_int64, &
                 'overwrite: far self-alias retains the target')
      if (allocated(error)) then
         call capnp_message_free(msg)
         return
      end if

      ! Overwriting far slot with null zeroes landing pad and remote body.
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(root%seg), capnp__sb2, msg)
      far_w = cp_get_i64(capnp__sb2, slot)
      pad_seg = int(wp_far_seg(far_w)) + 1
      pad_off = wp_far_off(far_w)*8_int64
      call capnp_setp(root, 0, capnp_ptr_t(), err)
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(child%seg), capnp__sb1, msg)
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(pad_seg), capnp__sb3, msg)
      call check(error, err == CAPNP_OK .and. &
                 cp_get_i64(capnp__sb1, child%off) == 0_int64 .and. &
                 cp_get_i64(capnp__sb3, pad_off) == 0_int64, &
                 'overwrite: far overwrite zeroes target and landing pad')
      call capnp_message_free(msg)
   end subroutine test_overwrite_zeroing
   !> A single far whose landing pad is another far is not a struct.
   !> C++ 1.4.0 layout.c++ readStructPointer rejects kind FAR there.
   subroutine test_far_chain_rejected(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root
      integer(int8), allocatable :: buf(:)
      integer(int64) :: hdr
      integer :: err
      hdr = 16_int64
      allocate (buf(0:hdr + 32_int64 - 1))
      buf = 0_int8
      call cp_put_i32(buf, 0_int64, 2_int32)
      call cp_put_i32(buf, 4_int64, 1_int32)
      call cp_put_i32(buf, 8_int64, 1_int32)
      call cp_put_i32(buf, 12_int64, 2_int32)
      call cp_put_i64(buf, hdr, wp_make_far(.false., 0_int64, 1_int64))
      call cp_put_i64(buf, hdr + 8_int64, wp_make_far(.false., 0_int64, 2_int64))
      call cp_put_i64(buf, hdr + 16_int64, wp_make_struct(0_int32, 1_int32, 0_int32))
      call cp_put_i64(buf, hdr + 24_int64, 99_int64)
      call capnp_deserialize_bytes(buf, msg, err)
      call check(error, err == CAPNP_OK, 'far-chain: framing')
      if (allocated(error)) return
      root = capnp_root(msg, err)
      call check(error, err == CAPNP_ERR_KIND, 'far-chain: landing pad far is rejected')
      if (allocated(error)) return
      call check(error, root%kind /= CAPNP_PK_STRUCT, 'far-chain: not read as struct')
      if (allocated(error)) return
      call capnp_message_free(msg)
   end subroutine test_far_chain_rejected
   !> Multi-segment double-far: pointer on seg A, landing pad (single far +
   !> tag) on seg B, object on seg C. Serialize, deserialize, resolve through
   !> resolve_double_far and read the object's data word.
   subroutine test_double_far_e2e(error)
      use capnp_endian, only: cp_put_i64
      use capnp_arena, only: capnp_arena_alloc_in
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:), capnp__sb2(:)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg, rmsg
      type(capnp_ptr_t) :: root, obj, junk, r, rk
      integer(int8), allocatable :: bytes(:)
      integer :: err, i
      integer(int64) :: pad_off, slot, far_w, tag_w
      call capnp_message_init_builder(msg, err, first_words=2_int64)
      ! Root on seg 1: empty data, one pointer slot.
      root = capnp_new_struct(msg, 0, 1, err)
      call capnp_set_root(msg, root, err)
      ! Force at least three segments: fill remaining capacity, then allocate.
      do i = 1, 8
         junk = capnp_new_struct(msg, 4, 0, err)
         if (msg%nsegs >= 3) exit
      end do
      call check(error, msg%nsegs >= 3, 'dfar: three segments available')
      if (allocated(error)) return
      ! Object on the last segment: one data word.
      obj = capnp_new_struct(msg, 1, 0, err)
      call check(error, obj%seg == msg%nsegs, 'dfar: object on last segment')
      if (allocated(error)) return
      call capnp_set_i64(obj, 0_int64, 4242_int64, err)
      ! Landing pad (2 words) on segment 2, not the object's segment.
      call check(error, obj%seg /= 2, 'dfar: pad and object on different segs')
      if (allocated(error)) return
      call capnp_arena_alloc_in(msg, 2, 2_int64, pad_off, err)
      call check(error, err == CAPNP_OK, 'dfar: pad allocated on seg 2')
      if (allocated(error)) return
      ! Pad word 0: single far to object. Word 1: struct tag, offset 0.
      far_w = wp_make_far(.false., obj%off/8_int64, int(obj%seg - 1, int64))
      tag_w = wp_make_struct(0_int32, 1_int32, 0_int32)
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(2), capnp__sb1, msg)
      call cp_put_i64(capnp__sb1, pad_off, far_w)
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(2), capnp__sb1, msg)
      call cp_put_i64(capnp__sb1, pad_off + 8_int64, tag_w)
      ! Root pointer slot: double-far to the pad (segment id 1 = seg 2).
      slot = root%off + int(root%dwords, int64)*8_int64
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(root%seg), capnp__sb2, msg)
      call cp_put_i64(capnp__sb2, slot, &
                      wp_make_far(.true., pad_off/8_int64, 1_int64))
      call capnp_serialize_bytes(msg, bytes, err)
      call check(error, err == CAPNP_OK, 'dfar: serializes')
      if (allocated(error)) return
      call capnp_deserialize_bytes(bytes, rmsg, err)
      call check(error, err == CAPNP_OK, 'dfar: deserializes')
      if (allocated(error)) return
      r = capnp_root(rmsg, err)
      rk = capnp_getp(r, 0, err)
      call check(error, err == CAPNP_OK .and. rk%kind == CAPNP_PK_STRUCT, &
                  'dfar: resolves through double-far')
      if (allocated(error)) return
      call check(error, capnp_get_i64(rk, 0_int64) == 4242_int64, 'dfar: data intact')
      if (allocated(error)) return
      call capnp_message_free(msg)
      call capnp_message_free(rmsg)
   end subroutine test_double_far_e2e
   !> Pure-wire capability pointer: set a CAP pointer by index, serialize,
   !> deserialize, and read the same index back (no RPC connection).
   subroutine test_wire_capability(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg, rmsg
      type(capnp_ptr_t) :: root, cap, r, q
      integer(int8), allocatable :: bytes(:)
      integer :: err
      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 0, 1, err)
      cap%kind = CAPNP_PK_CAP
      cap%capidx = 7_int64
      cap%msg => msg
      cap%live_gen = msg%live_gen
      call capnp_setp(root, 0, cap, err)
      call check(error, err == CAPNP_OK, 'capwire: setp cap')
      if (allocated(error)) return
      call capnp_set_root(msg, root, err)
      call capnp_serialize_bytes(msg, bytes, err)
      call check(error, err == CAPNP_OK, 'capwire: serializes')
      if (allocated(error)) return
      call capnp_deserialize_bytes(bytes, rmsg, err)
      r = capnp_root(rmsg, err)
      q = capnp_getp(r, 0, err)
      call check(error, err == CAPNP_OK .and. q%kind == CAPNP_PK_CAP, 'capwire: kind CAP')
      if (allocated(error)) return
      call check(error, q%capidx == 7_int64, 'capwire: index 7 round-trips')
      if (allocated(error)) return
      call capnp_message_free(msg)
      call capnp_message_free(rmsg)
   end subroutine test_wire_capability
   !> Low word 0x7 is kind OTHER with reserved bits. isCapability() is false
   !> (layout.c++). A clean capability word still resolves.
   subroutine test_cap_reserved_bits(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root
      integer(int8), allocatable :: buf(:)
      integer :: err
      allocate (buf(0:15))
      buf = 0_int8
      call cp_put_i32(buf, 0_int64, 0_int32)
      call cp_put_i32(buf, 4_int64, 1_int32)
      call cp_put_i64(buf, 8_int64, 7_int64)
      call capnp_deserialize_bytes(buf, msg, err)
      call check(error, err == CAPNP_OK, 'cap-reserved: framing')
      if (allocated(error)) return
      root = capnp_root(msg, err)
      call check(error, err == CAPNP_ERR_KIND, 'cap-reserved: word 7 rejected')
      if (allocated(error)) return
      call check(error, root%kind /= CAPNP_PK_CAP, 'cap-reserved: not a capability')
      if (allocated(error)) return
      call capnp_message_free(msg)
      call cp_put_i64(buf, 8_int64, wp_make_cap(4_int64))
      call capnp_deserialize_bytes(buf, msg, err)
      root = capnp_root(msg, err)
      call check(error, err == CAPNP_OK .and. root%kind == CAPNP_PK_CAP .and. &
                  root%capidx == 4_int64, 'cap-reserved: clean cap still resolves')
      if (allocated(error)) return
      call capnp_message_free(msg)
   end subroutine test_cap_reserved_bits
   !> Vectors from https://capnproto.org/encoding.html#packing
   subroutine test_packed_spec_vectors(error)
      type(error_type), allocatable, intent(out) :: error
      integer(int8) :: unpacked(0:15)
      integer(int8), allocatable :: packed(:), back(:)
      integer(int8) :: expect(0:7)
      integer :: err, vals(16), i, ev(8)
      vals = [int(z'08'), 0, 0, 0, int(z'03'), 0, int(z'02'), 0, &
              int(z'19'), 0, 0, 0, int(z'aa'), int(z'01'), 0, 0]
      do i = 1, 16
         unpacked(i - 1) = int(merge(vals(i) - 256, vals(i), vals(i) > 127), int8)
      end do
      call capnp_pack(unpacked, packed, err)
      ev = [int(z'51'), int(z'08'), int(z'03'), int(z'02'), int(z'31'), int(z'19'), &
            int(z'aa'), int(z'01')]
      do i = 1, 8
         expect(i - 1) = int(merge(ev(i) - 256, ev(i), ev(i) > 127), int8)
      end do
      call check(error, err == CAPNP_OK .and. size(packed) == 8, 'packed: spec vector size')
      if (allocated(error)) return
      call check(error, all(packed == expect), 'packed: spec vector bytes')
      if (allocated(error)) return
      call capnp_unpack(packed, back, err)
      call check(error, err == CAPNP_OK .and. size(back) == 16 .and. all(back == unpacked), &
                  'packed: spec vector inverts')
      if (allocated(error)) return
      ! Two all-zero words -> 00 01.
      unpacked = 0_int8
      call capnp_pack(unpacked, packed, err)
      call check(error, size(packed) == 2 .and. packed(0) == 0_int8 .and. packed(1) == 1_int8, &
                  'packed: zero-run escape')
      if (allocated(error)) return
      call capnp_unpack(packed, back, err)
      call check(error, size(back) == 16 .and. all(back == 0_int8), 'packed: zero-run inverts')
      if (allocated(error)) return
      ! Two fully nonzero words -> ff <8> 01 <8>.
      unpacked = 1_int8
      call capnp_pack(unpacked, packed, err)
      call check(error, size(packed) == 18 .and. packed(0) == -1_int8 .and. packed(9) == 1_int8, &
                  'packed: literal-run escape')
      if (allocated(error)) return
      call capnp_unpack(packed, back, err)
      call check(error, size(back) == 16 .and. all(back == 1_int8), 'packed: literal-run inverts')
      if (allocated(error)) return
      ! C++ 0xFF extra: word with one trailing zero stays uncompressed.
      unpacked = 0_int8
      unpacked(0:7) = int(z'61', int8)
      unpacked(8:14) = int(z'62', int8)
      unpacked(15) = 0_int8
      call capnp_pack(unpacked, packed, err)
      call check(error, err == CAPNP_OK .and. size(packed) == 18, 'packed: one-zero size')
      if (allocated(error)) return
      call check(error, packed(0) == -1_int8 .and. packed(9) == 1_int8, 'packed: one-zero N=1')
      if (allocated(error)) return
      call check(error, all(packed(1:8) == int(z'61', int8)), 'packed: one-zero word0')
      if (allocated(error)) return
      call check(error, all(packed(10:16) == int(z'62', int8)) .and. packed(17) == 0_int8, &
                  'packed: one-zero word1 raw')
      if (allocated(error)) return
      call capnp_unpack(packed, back, err)
      call check(error, err == CAPNP_OK .and. size(back) == 16 .and. all(back == unpacked), &
                  'packed: one-zero inverts')
      if (allocated(error)) return
   end subroutine test_packed_spec_vectors
   subroutine test_packed_roundtrip(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root
      integer(int8), allocatable :: bytes(:), packed(:), back(:)
      integer :: err, i
      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 8, 1, err)
      do i = 0, 7
         call capnp_set_i64(root, int(8*i, int64), int(i, int64)*int(z'0101010101', int64), err)
      end do
      call capnp_set_text(root, 0, 'pack me', err)
      call capnp_set_root(msg, root, err)
      call capnp_serialize_bytes(msg, bytes, err)
      call capnp_pack(bytes, packed, err)
      call check(error, err == CAPNP_OK, 'packed: pack message')
      if (allocated(error)) return
      call capnp_unpack(packed, back, err)
      call check(error, err == CAPNP_OK .and. size(back) == size(bytes) .and. all(back == bytes), &
                  'packed: message round trip')
      if (allocated(error)) return
      call capnp_message_free(msg)
   end subroutine test_packed_roundtrip
   !> Incremental packer/unpacker must match whole-buffer pack across chunk
   !> sizes, and reject unfinished partial words on finish.
   subroutine test_packed_incremental(error)
      type(error_type), allocatable, intent(out) :: error
      integer(int8) :: plain(0:39)
      integer(int8), allocatable :: whole(:), incr(:), out(:), back(:)
      type(capnp_packer_t) :: pk
      type(capnp_unpacker_t) :: un
      integer(int64) :: outn, i, n, chunk
      integer :: err, csz
      ! Mix zero runs, sparse tags, and full-literal words.
      plain = 0_int8
      plain(0) = 7_int8
      plain(8:15) = 1_int8
      plain(16) = int(z'aa', int8)
      plain(24:31) = 0_int8
      plain(32) = 3_int8
      plain(39) = 9_int8
      call capnp_pack(plain, whole, err)
      call check(error, err == CAPNP_OK, 'packed-incr: whole pack ok')
      if (allocated(error)) return

      ! Pack in 1-byte chunks (stress partial-word carry).
      pk = capnp_packer_t()
      if (allocated(incr)) deallocate (incr)
      outn = 0_int64
      n = size(plain, kind=int64)
      do i = 0_int64, n - 1_int64
         call capnp_pack_push(pk, plain(i:i), incr, outn, err)
         if (err /= CAPNP_OK) exit
      end do
      call check(error, err == CAPNP_OK, 'packed-incr: 1-byte push ok')
      if (allocated(error)) return
      call capnp_pack_finish(pk, incr, outn, err)
      call check(error, err == CAPNP_OK, 'packed-incr: finish after 1-byte chunks')
      if (allocated(error)) return
      call check(error, outn == size(whole, kind=int64) .and. all(incr(0:outn - 1) == whole), &
                  'packed-incr: 1-byte chunks match whole pack')
      if (allocated(error)) return

      ! Pack in 3-byte chunks (cross word boundaries).
      pk = capnp_packer_t()
      if (allocated(incr)) deallocate (incr)
      outn = 0_int64
      i = 0_int64
      do while (i < n)
         chunk = min(3_int64, n - i)
         call capnp_pack_push(pk, plain(i:i + chunk - 1), incr, outn, err)
         if (err /= CAPNP_OK) exit
         i = i + chunk
      end do
      call check(error, err == CAPNP_OK, 'packed-incr: 3-byte push ok')
      if (allocated(error)) return
      call capnp_pack_finish(pk, incr, outn, err)
      call check(error, err == CAPNP_OK .and. outn == size(whole, kind=int64) .and. &
                  all(incr(0:outn - 1) == whole), &
                  'packed-incr: 3-byte chunks match whole pack')
      if (allocated(error)) return

      ! Unpack the packed stream in 2-byte chunks.
      un = capnp_unpacker_t()
      if (allocated(back)) deallocate (back)
      outn = 0_int64
      n = size(whole, kind=int64)
      i = 0_int64
      do while (i < n)
         chunk = min(2_int64, n - i)
         call capnp_unpack_push(un, whole(i:i + chunk - 1), back, outn, err)
         if (err /= CAPNP_OK) exit
         i = i + chunk
      end do
      call check(error, err == CAPNP_OK, 'packed-incr: unpack_push ok')
      if (allocated(error)) return
      call check(error, outn == size(plain, kind=int64) .and. all(back(0:outn - 1) == plain), &
                  'packed-incr: chunked unpack recovers plain')
      if (allocated(error)) return

      ! Whole pack rejects non-word-aligned length.
      call capnp_pack(plain(0:4), out, err)
      call check(error, err == CAPNP_ERR_ARG, 'packed-incr: non-aligned pack rejected')
      if (allocated(error)) return

      ! Finish with a hanging partial word is an error.
      pk = capnp_packer_t()
      if (allocated(incr)) deallocate (incr)
      outn = 0_int64
      call capnp_pack_push(pk, plain(0:2), incr, outn, err)
      call check(error, err == CAPNP_OK, 'packed-incr: partial push ok')
      if (allocated(error)) return
      call capnp_pack_finish(pk, incr, outn, err)
      call check(error, err == CAPNP_ERR_ARG, 'packed-incr: finish partial word rejected')
      if (allocated(error)) return
   end subroutine test_packed_incremental

   subroutine test_packed_unpack_finish(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_unpacker_t) :: unpacker
      integer(int8) :: truncated(0:2)
      integer(int8), allocatable :: out(:)
      integer(int64) :: outn
      integer :: err
      truncated = [-1_int8, 1_int8, 2_int8]
      outn = 0_int64
      call capnp_unpack_push(unpacker, truncated, out, outn, err)
      call check(error, err == CAPNP_OK .and. outn == 0_int64, 'packed-finish: partial push')
      if (allocated(error)) return
      call capnp_unpack_finish(unpacker, err)
      call check(error, err == CAPNP_ERR_PACKED, 'packed-finish: truncated input rejected')
   end subroutine test_packed_unpack_finish

   subroutine test_packed_size_limit(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      integer(int8), allocatable :: packed(:), flat(:)
      integer(int8) :: small_bomb(0:3), exact16(0:3), over17(0:3)
      integer :: err, i
      allocate (packed(0:402))
      packed = 0_int8
      packed(0:2) = [48_int8, -1_int8, -57_int8]
      do i = 3, 402, 2
         packed(i:i + 1) = [0_int8, -1_int8]
      end do
      call capnp_deserialize_packed_bytes(packed, msg, err, traversal_words=16_int64)
      call check(error, err == CAPNP_ERR_TRAVERSAL, 'packed-limit: expansion rejected before allocation')
      if (allocated(error)) return
      call capnp_message_free(msg)

      small_bomb = [16_int8, 100_int8, 0_int8, 99_int8]
      call capnp_deserialize_packed_bytes(small_bomb, msg, err, traversal_words=16_int64)
      call check(error, err == CAPNP_ERR_TRAVERSAL, 'packed-limit: 100-word payload rejected at limit 16')
      if (allocated(error)) return
      call capnp_message_free(msg)

      exact16 = [16_int8, 16_int8, 0_int8, 15_int8]
      call capnp_deserialize_packed_bytes(exact16, msg, err, traversal_words=16_int64)
      call check(error, err == CAPNP_OK, 'packed-limit: exact limit accepted')
      if (allocated(error)) return
      call capnp_message_free(msg)

      over17 = [16_int8, 17_int8, 0_int8, 16_int8]
      call capnp_deserialize_packed_bytes(over17, msg, err, traversal_words=16_int64)
      call check(error, err == CAPNP_ERR_TRAVERSAL, 'packed-limit: limit+1 rejected')
      if (allocated(error)) return
      call capnp_message_free(msg)

      call capnp_deserialize_packed_bytes(exact16, msg, err, traversal_words=huge(0_int64))
      call check(error, err == CAPNP_OK, 'packed-limit: huge traversal limit accepted')
      if (allocated(error)) return
      call capnp_message_free(msg)

      call capnp_unpack(exact16, flat, err, max_words=huge(0_int64))
      call check(error, err == CAPNP_OK .and. size(flat) == 136, 'packed-limit: huge unpack max_words accepted')
   end subroutine test_packed_size_limit

   !> A run that starts in the first word or the segment table must end
   !> there: C++ PackedInputStream bounds each read by its own end, so a
   !> run that leaks into the next region is rejected even when the total
   !> length would still add up.
   subroutine test_packed_header_boundary(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      integer(int8) :: zero_into_body(0:4), raw_into_body(0:27), raw_into_table(0:28)
      integer(int8) :: cases(0:28, 3)
      integer :: lens(3)
      integer :: err, unit, ios, k
      character(len=*), parameter :: path = 'packed-header-boundary.bin'
      zero_into_body = [17_int8, 1_int8, 1_int8, 0_int8, 1_int8]
      raw_into_body = [17_int8, 1_int8, 1_int8, -1_int8, 1_int8, 0_int8, 0_int8, 0_int8, 0_int8, 0_int8, 0_int8, 0_int8, &
                       1_int8, 1_int8, 2_int8, 3_int8, 4_int8, 5_int8, 6_int8, 7_int8, 8_int8, 0_int8, 0_int8, 0_int8, &
                       0_int8, 0_int8, 0_int8, 0_int8]
      raw_into_table = [-1_int8, 1_int8, 0_int8, 0_int8, 0_int8, 1_int8, 0_int8, 0_int8, 0_int8, 1_int8, &
                        1_int8, 0_int8, 0_int8, 0_int8, 0_int8, 0_int8, 0_int8, 0_int8, 0_int8, 1_int8, &
                        0_int8, 0_int8, 0_int8, 0_int8, 0_int8, 0_int8, 0_int8, 0_int8, 0_int8]
      cases = 0_int8
      cases(0:4, 1) = zero_into_body
      cases(0:27, 2) = raw_into_body
      cases(0:28, 3) = raw_into_table
      lens = [5, 23, 20]
      do k = 1, 3
         call capnp_deserialize_packed_bytes(cases(0:lens(k) - 1, k), msg, err)
         call check(error, err == CAPNP_ERR_PACKED, 'packed-header: bytes run crosses a region')
         if (allocated(error)) return
         call capnp_message_free(msg)

         open (newunit=unit, file=path, access='stream', form='unformatted', &
               status='replace', action='readwrite', iostat=ios)
         if (ios /= 0) then
            call check(error, .false., 'packed-header: fixture open')
            return
         end if
         write (unit) cases(0:lens(k) - 1, k)
         rewind (unit)
         call capnp_read_message_packed_unit(unit, msg, err)
         close (unit, status='delete')
         call check(error, err == CAPNP_ERR_PACKED, 'packed-header: unit run crosses a region')
         if (allocated(error)) return
         call capnp_message_free(msg)
      end do
   end subroutine test_packed_header_boundary

   subroutine test_packed_empty_tail(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      integer(int8), parameter :: expected(0:6) = [17_int8, 1_int8, 1_int8, 0_int8, 0_int8, 0_int8, 0_int8]
      integer(int8) :: flat(0:23)
      integer(int8), allocatable :: packed(:), recovered(:)
      integer :: err, unit, ios, reader

      ! Two segments of one and zero words. The last table word and the
      ! null root are both zero, but each belongs to a separate packed run.
      flat = 0_int8
      flat(0) = 1_int8
      flat(4) = 1_int8
      call capnp_deserialize_bytes(flat, msg, err)
      call check(error, err == CAPNP_OK, 'empty tail: read the flat message')
      if (allocated(error)) return
      call capnp_serialize_packed_bytes(msg, packed, err)
      call capnp_message_free(msg)
      call check(error, err == CAPNP_OK .and. allocated(packed), 'empty tail: write packed bytes')
      if (allocated(error)) return
      call check(error, size(packed) == size(expected), 'empty tail: packed length')
      if (allocated(error)) return
      call check(error, all(packed == expected), 'empty tail: distinct table and root runs')
      if (allocated(error)) return

      do reader = 1, 2
         if (reader == 1) then
            call capnp_deserialize_packed_bytes(packed, msg, err)
            call check(error, err == CAPNP_OK, 'empty tail: packed byte reader')
         else
            open (newunit=unit, status='scratch', access='stream', form='unformatted', &
                  action='readwrite', iostat=ios)
            call check(error, ios == 0, 'empty tail: open scratch stream')
            if (allocated(error)) return
            write (unit) packed
            rewind (unit)
            call capnp_read_message_packed_unit(unit, msg, err)
            close (unit)
            call check(error, err == CAPNP_OK, 'empty tail: packed stream reader')
         end if
         if (allocated(error)) return
         call check(error, msg%nsegs == 2, 'empty tail: retain both segments')
         if (allocated(error)) return
         call capnp_serialize_bytes(msg, recovered, err)
         call capnp_message_free(msg)
         call check(error, err == CAPNP_OK .and. allocated(recovered), 'empty tail: recover flat bytes')
         if (allocated(error)) return
         call check(error, size(recovered) == size(flat), 'empty tail: flat length')
         if (allocated(error)) return
         call check(error, all(recovered == flat), 'empty tail: recover table and root exactly')
         if (allocated(error)) return
      end do
   end subroutine test_packed_empty_tail

   subroutine test_packed_segment_boundary(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      integer(int8) :: packed(0:3), raw_overrun(0:27)
      integer :: err, unit, ios
      character(len=*), parameter :: path = 'packed-segment-boundary.bin'
      packed = [16_int8, 1_int8, 0_int8, 5_int8]
      open (newunit=unit, file=path, access='stream', form='unformatted', &
            status='replace', action='readwrite', iostat=ios)
      if (ios /= 0) then
         call check(error, .false., 'packed-boundary: fixture open')
         return
      end if
      write (unit) packed
      rewind (unit)
      call capnp_read_message_packed_unit(unit, msg, err)
      close (unit, status='delete')
      call check(error, err == CAPNP_ERR_PACKED, 'packed-boundary: unit zero run exceeds segment')
      if (allocated(error)) return
      call capnp_message_free(msg)

      call capnp_deserialize_packed_bytes(packed, msg, err)
      call check(error, err == CAPNP_ERR_PACKED, 'packed-boundary: bytes zero run exceeds segment')
      if (allocated(error)) return
      call capnp_message_free(msg)

      raw_overrun = [16_int8, 1_int8, -1_int8, 1_int8, 2_int8, 3_int8, 4_int8, 5_int8, 6_int8, 7_int8, 8_int8, 2_int8, &
                     1_int8, 1_int8, 1_int8, 1_int8, 1_int8, 1_int8, 1_int8, 1_int8, &
                     2_int8, 2_int8, 2_int8, 2_int8, 2_int8, 2_int8, 2_int8, 2_int8]
      call capnp_deserialize_packed_bytes(raw_overrun, msg, err)
      call check(error, err == CAPNP_ERR_PACKED, 'packed-boundary: bytes raw run exceeds segment')
      call capnp_message_free(msg)
   end subroutine test_packed_segment_boundary

   subroutine test_framing_errors(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: rmsg
      integer(int8) :: junk(0:6)
      integer(int8) :: hdr(0:15)
      integer :: err
      junk = 0_int8
      call capnp_deserialize_bytes(junk, rmsg, err)
      call check(error, err == CAPNP_ERR_FRAMING, 'framing: short buffer rejected')
      if (allocated(error)) return
      hdr = 0_int8
      hdr(4) = 100_int8 ! claims a 100-word segment that is not there
      call capnp_deserialize_bytes(hdr, rmsg, err)
      call check(error, err == CAPNP_ERR_FRAMING, 'framing: truncated segment rejected')
      if (allocated(error)) return
   end subroutine test_framing_errors

   subroutine test_framing_many_segments(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      integer(int8), allocatable :: frame(:)
      integer :: err, i
      allocate (frame(0:6159))
      frame = 0_int8
      frame(1) = 2_int8
      do i = 1, 513
         frame(4*i) = 1_int8
      end do
      call capnp_deserialize_bytes(frame, msg, err)
      call check(error, err == CAPNP_OK .and. msg%nsegs == 513, 'framing: 513 segments accepted')
      call capnp_message_free(msg)
   end subroutine test_framing_many_segments

   !> The file reader applies the stream reader limits (C++
   !> InputStreamMessageReader): `firstWord[0] < 511` so 511 segments pass
   !> and 512 do not, and the total size stays within the traversal limit.
   !> Both checks run before any body is read. Flat arrays have no such cap.
   subroutine test_framing_file_limits(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      integer(int8), allocatable :: frame(:)
      integer(int8) :: packed511(0:4), packed512(0:4)
      integer :: err, i, unit
      character(len=*), parameter :: path = 'framing-file-limits.bin'
      allocate (frame(0:6159))
      frame = 0_int8
      frame(1) = 2_int8
      do i = 1, 513
         frame(4*i) = 1_int8
      end do
      call capnp_write_file(path, frame, err)
      call capnp_read_message(path, msg, err)
      call check(error, err == CAPNP_ERR_FRAMING, 'file-limits: 513 segments rejected')
      if (allocated(error)) return
      call capnp_message_free(msg)
      deallocate (frame)

      call zero_sized_segments(frame, 511)
      call capnp_deserialize_bytes(frame, msg, err)
      call check(error, err == CAPNP_OK .and. msg%nsegs == 511, &
                 'file-limits: flat 511 segments accepted')
      if (allocated(error)) return
      call capnp_message_free(msg)
      call capnp_write_file(path, frame, err)
      call capnp_read_message(path, msg, err)
      call check(error, err == CAPNP_OK .and. msg%nsegs == 511, &
                 'file-limits: 511 segments accepted')
      if (allocated(error)) return
      call capnp_message_free(msg)
      open (newunit=unit, file=path, access='stream', form='unformatted', status='old')
      call capnp_read_message_unit(unit, msg, err)
      close (unit)
      call check(error, err == CAPNP_OK .and. msg%nsegs == 511, &
                 'file-limits: unit 511 segments accepted')
      if (allocated(error)) return
      call capnp_message_free(msg)

      call zero_sized_segments(frame, 512)
      call capnp_deserialize_bytes(frame, msg, err)
      call check(error, err == CAPNP_OK .and. msg%nsegs == 512, &
                 'file-limits: flat 512 segments accepted')
      if (allocated(error)) return
      call capnp_message_free(msg)
      call capnp_write_file(path, frame, err)
      call capnp_read_message(path, msg, err)
      call check(error, err == CAPNP_ERR_FRAMING, 'file-limits: 512 segments rejected')
      if (allocated(error)) return
      call capnp_message_free(msg)
      open (newunit=unit, file=path, access='stream', form='unformatted', status='old')
      call capnp_read_message_unit(unit, msg, err)
      close (unit)
      call check(error, err == CAPNP_ERR_FRAMING, 'file-limits: unit 512 segments rejected')
      if (allocated(error)) return
      ! 511 zero-size segments pack as one literal word plus 255 zero words.
      packed511 = [3_int8, -2_int8, 1_int8, 0_int8, -2_int8]
      call capnp_deserialize_packed_bytes(packed511, msg, err)
      call check(error, err == CAPNP_OK .and. msg%nsegs == 511, &
                 'file-limits: packed 511 segments accepted')
      if (allocated(error)) return
      call capnp_message_free(msg)
      call capnp_write_file(path, packed511, err)
      open (newunit=unit, file=path, access='stream', form='unformatted', status='old')
      call capnp_read_message_packed_unit(unit, msg, err)
      close (unit)
      call check(error, err == CAPNP_OK .and. msg%nsegs == 511, &
                 'file-limits: packed unit 511 segments accepted')
      if (allocated(error)) return
      call capnp_message_free(msg)
      ! 512 zero-size segments: literal word plus 256 zero words.
      packed512 = [3_int8, -1_int8, 1_int8, 0_int8, -1_int8]
      call capnp_deserialize_packed_bytes(packed512, msg, err)
      call check(error, err == CAPNP_ERR_FRAMING, 'file-limits: packed 512 segments rejected')
      if (allocated(error)) return
      call capnp_message_free(msg)
      call capnp_write_file(path, packed512, err)
      open (newunit=unit, file=path, access='stream', form='unformatted', status='old')
      call capnp_read_message_packed_unit(unit, msg, err)
      close (unit)
      call check(error, err == CAPNP_ERR_FRAMING, 'file-limits: packed unit 512 segments rejected')
      if (allocated(error)) return
      call capnp_message_free(msg)

      deallocate (frame)
      allocate (frame(0:7))
      frame = 0_int8
      frame(4) = 100_int8
      call capnp_write_file(path, frame, err)
      call capnp_read_message(path, msg, err, traversal_words=10_int64)
      call check(error, err == CAPNP_ERR_TRAVERSAL, 'file-limits: size above traversal limit')
      call capnp_message_free(msg)
      open (newunit=i, file=path, status='old')
      close (i, status='delete')
   end subroutine test_framing_file_limits

   !> Header for `nsegs` zero-sized segments and no body.
   subroutine zero_sized_segments(frame, nsegs)
      integer(int8), allocatable, intent(out) :: frame(:)
      integer, intent(in) :: nsegs
      integer(int64) :: nbytes
      nbytes = (int(1 + nsegs, int64)*4_int64 + 7_int64)/8_int64*8_int64
      if (allocated(frame)) deallocate (frame)
      allocate (frame(0:nbytes - 1))
      frame = 0_int8
      call cp_put_i32(frame, 0_int64, int(nsegs - 1, int32))
   end subroutine zero_sized_segments

   subroutine test_read_empty_file(error)
      type(error_type), allocatable, intent(out) :: error
      integer(int8), allocatable :: bytes(:)
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root
      integer :: err, efile, eclear, unit, ios
      logical :: canonical
      character(len=*), parameter :: path = 'empty-file.bin'
      open (newunit=unit, file=path, access='stream', form='unformatted', &
            status='replace', action='write', iostat=ios)
      if (ios /= 0) then
         call check(error, .false., 'empty-file: fixture open')
         return
      end if
      close (unit)
      call capnp_read_file(path, bytes, efile)
      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 1, 0, err)
      call capnp_set_root(msg, root, err)
      call capnp_read_message(path, msg, err)
      root = capnp_root(msg, eclear)
      call check(error, err == CAPNP_ERR_FRAMING .and. eclear == CAPNP_ERR_BOUNDS, &
                 'empty-file: stream reader clears a prior message')
      call capnp_message_free(msg)
      if (allocated(error)) return
      open (newunit=unit, file=path, status='old', iostat=ios)
      if (ios == 0) close (unit, status='delete')
      call check(error, efile == CAPNP_OK .and. size(bytes) == 0, 'empty-file: zero bytes returned')
      if (allocated(error)) return
      call capnp_deserialize_bytes(bytes, msg, err)
      call check(error, err == CAPNP_OK .and. msg%nsegs == 0, &
                 'empty-file: flat empty bytes are a message')
      if (allocated(error)) return
      canonical = capnp_is_canonical(msg, err)
      call check(error, err == CAPNP_OK .and. .not. canonical, &
                 'empty-file: flat empty message is non-canonical')
      call capnp_message_free(msg)
      if (allocated(error)) return
      call capnp_deserialize_view(bytes, msg, err)
      call check(error, err == CAPNP_OK .and. msg%nsegs == 0, &
                 'empty-file: flat empty view is a message')
      call capnp_message_free(msg)
   end subroutine test_read_empty_file

   subroutine test_stream_reader_options(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg, rmsg
      type(capnp_ptr_t) :: root, child, q
      integer(int8), allocatable :: bytes(:), packed(:)
      integer :: err, unit, ios
      character(len=*), parameter :: plain_path = 'stream-options.bin'
      character(len=*), parameter :: packed_path = 'stream-options-packed.bin'
      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 0, 1, err)
      child = capnp_new_struct(msg, 1, 0, err)
      call capnp_setp(root, 0, child, err)
      call capnp_set_root(msg, root, err)
      call capnp_serialize_bytes(msg, bytes, err)
      call capnp_serialize_packed_bytes(msg, packed, err)
      call capnp_write_file(plain_path, bytes, err)
      call capnp_write_file(packed_path, packed, err)

      call capnp_read_message(plain_path, rmsg, err, traversal_words=0_int64)
      call check(error, err == CAPNP_ERR_TRAVERSAL, 'stream-options: file traversal limit')
      if (allocated(error)) return
      call capnp_message_free(rmsg)

      call capnp_read_message_packed(packed_path, rmsg, err, traversal_words=0_int64)
      call check(error, err == CAPNP_ERR_TRAVERSAL, 'stream-options: packed file limit')
      if (allocated(error)) return
      call capnp_message_free(rmsg)

      call capnp_read_message_packed(packed_path, rmsg, err, depth_limit=0)
      call check(error, err == CAPNP_OK, 'stream-options: packed file read depth_limit=0')
      if (allocated(error)) return
      q = capnp_root(rmsg, err)
      call check(error, err == CAPNP_ERR_DEPTH, 'stream-options: packed file root depth limit')
      if (allocated(error)) return
      call capnp_message_free(rmsg)

      open (newunit=unit, file=plain_path, access='stream', form='unformatted', &
            status='old', action='read', iostat=ios)
      call capnp_read_message_unit(unit, rmsg, err, traversal_words=0_int64)
      close (unit)
      call check(error, err == CAPNP_ERR_TRAVERSAL, 'stream-options: unit traversal limit')
      if (allocated(error)) return
      call capnp_message_free(rmsg)

      open (newunit=unit, file=packed_path, access='stream', form='unformatted', &
            status='old', action='read', iostat=ios)
      call capnp_read_message_packed_unit(unit, rmsg, err, traversal_words=0_int64)
      close (unit, status='delete')
      open (newunit=unit, file=plain_path, status='old', iostat=ios)
      if (ios == 0) close (unit, status='delete')
      call check(error, err == CAPNP_ERR_TRAVERSAL, 'stream-options: packed unit limit')
      call capnp_message_free(msg)
      call capnp_message_free(rmsg)
   end subroutine test_stream_reader_options

   !> Lists of zero-sized elements cost nothing on the wire but are billed
   !> one word per element (C++ `amplifiedRead`), and a composite tag's
   !> element count is 29 bits wide.
   subroutine test_amplified_lists(error)
      type(error_type), allocatable, intent(out) :: error
      integer(int64), parameter :: one = 1_int64
      integer(int64) :: tag_count
      integer :: err

      ! Composite list of 5000 zero-sized structs, then a void list of 5000.
      call probe(ishft(5000_int64, 2), 0_int64, 7, 0_int64, 100000_int64, err)
      call check(error, err == CAPNP_OK, 'amplified: zero-size composite fits a large budget')
      if (allocated(error)) return
      call probe(ishft(5000_int64, 2), 0_int64, 7, 0_int64, 1000_int64, err)
      call check(error, err == CAPNP_ERR_TRAVERSAL, 'amplified: zero-size composite is billed')
      if (allocated(error)) return
      call probe(0_int64, 5000_int64, 0, 0_int64, 100000_int64, err)
      call check(error, err == CAPNP_OK, 'amplified: void list fits a large budget')
      if (allocated(error)) return
      call probe(0_int64, 5000_int64, 0, 0_int64, 1000_int64, err)
      call check(error, err == CAPNP_ERR_TRAVERSAL, 'amplified: void list is billed')
      if (allocated(error)) return

      ! Tag count 2**30 - 1 has bit 29 set; the 29-bit count is 2**29 - 1,
      ! which cannot fit one content word of one-word elements.
      tag_count = ishft(ishft(one, 30) - one, 2) + ishft(one, 32)
      call probe(tag_count, 0_int64, 7, 1_int64, 100000_int64, err)
      call check(error, err == CAPNP_ERR_BOUNDS, 'amplified: composite count wider than content')
   contains
      subroutine probe(tag_low, count, esize, content_words, limit, rc)
         integer(int64), intent(in) :: tag_low, count, content_words, limit
         integer, intent(in) :: esize
         integer, intent(out) :: rc
         type(capnp_message_t), target :: m
         type(capnp_ptr_t) :: r, c
         integer(int8) :: frame(0:63)
         integer(int64) :: words
         frame = 0_int8
         words = 3_int64 + content_words
         if (esize /= 7) words = 2_int64
         call cp_put_i32(frame, 4_int64, int(words, int32))
         call cp_put_i64(frame, 8_int64, ishft(1_int64, 48))
         if (esize == 7) then
            call cp_put_i64(frame, 16_int64, 1_int64 + ishft(7_int64, 32) + ishft(content_words, 35))
            call cp_put_i64(frame, 24_int64, tag_low)
         else
            call cp_put_i64(frame, 16_int64, 1_int64 + ishft(int(esize, int64), 32) + ishft(count, 35))
         end if
         call capnp_deserialize_bytes(frame(0:8 + words*8 - 1), m, rc, traversal_words=limit)
         if (rc /= CAPNP_OK) return
         r = capnp_root(m, rc)
         if (rc /= CAPNP_OK) return
         c = capnp_getp(r, 0, rc)
         call capnp_message_free(m)
      end subroutine probe
   end subroutine test_amplified_lists

   !> A pointer whose offset leaves the segment targets the segment's end
   !> (C++ `SegmentReader::checkOffset`), so an object of size zero reads
   !> fine there and anything larger is out of bounds.
   subroutine test_zero_size_target_clamp(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: m
      type(capnp_ptr_t) :: r, c
      integer(int8) :: frame(0:31)
      integer :: err
      frame = 0_int8
      call cp_put_i32(frame, 4_int64, 3_int32)
      call cp_put_i64(frame, 8_int64, ishft(2_int64, 48))
      call cp_put_i64(frame, 16_int64, wp_make_struct(500_int32, 0_int32, 0_int32))
      call capnp_deserialize_bytes(frame, m, err)
      r = capnp_root(m, err)
      c = capnp_getp(r, 0, err)
      call check(error, err == CAPNP_OK .and. c%kind == CAPNP_PK_STRUCT, 'clamp: empty struct far away')
      if (allocated(error)) return
      c = capnp_getp(r, 1, err)
      call check(error, err == CAPNP_OK, 'clamp: null second pointer')
      if (allocated(error)) return
      call capnp_message_free(m)

      call cp_put_i64(frame, 16_int64, wp_make_list(500_int32, 2_int32, 0_int64))
      call capnp_deserialize_bytes(frame, m, err)
      r = capnp_root(m, err)
      c = capnp_getp(r, 0, err)
      call check(error, err == CAPNP_OK .and. c%kind == CAPNP_PK_LIST .and. c%nelem == 0_int64, 'clamp: empty list far away')
      if (allocated(error)) return
      call capnp_message_free(m)

      call cp_put_i64(frame, 16_int64, wp_make_list(500_int32, 2_int32, 1_int64))
      call capnp_deserialize_bytes(frame, m, err)
      r = capnp_root(m, err)
      c = capnp_getp(r, 0, err)
      call check(error, err == CAPNP_ERR_BOUNDS, 'clamp: one byte far away is out of bounds')
      call capnp_message_free(m)
   end subroutine test_zero_size_target_clamp

   !> Far-pointer resolution matches C++ `WireHelpers::followFars`:
   !> zero landing pad is an empty struct, far hops do not consume depth,
   !> chained single-far pointers fail, double-far out-of-segment targets
   !> clamp for zero-sized objects, and `capnp_root` bills the root word.
   subroutine test_far_pointer_parity(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: m
      type(capnp_ptr_t) :: r, c
      integer(int8) :: frame(0:47), small(0:15)
      integer :: err

      ! Single-far to zero landing pad decodes as empty struct (0, 0), not null.
      frame = 0_int8
      call cp_put_i32(frame, 4_int64, 3_int32)
      call cp_put_i64(frame, 8_int64, wp_make_struct(0_int32, 0_int32, 1_int32))
      call cp_put_i64(frame, 16_int64, wp_make_far(.false., 2_int64, 0_int64))
      call cp_put_i64(frame, 24_int64, 0_int64)
      call capnp_deserialize_bytes(frame(0:31), m, err)
      r = capnp_root(m, err)
      c = capnp_getp(r, 0, err)
      call check(error, err == CAPNP_OK .and. c%kind == CAPNP_PK_STRUCT .and. &
                 c%dwords == 0 .and. c%pwords == 0, 'far-parity: zero pad is empty struct')
      call capnp_message_free(m)
      if (allocated(error)) return

      ! A far landing pad does not add a level, but the child object does.
      frame = 0_int8
      call cp_put_i32(frame, 4_int64, 4_int32)
      call cp_put_i64(frame, 8_int64, wp_make_struct(0_int32, 0_int32, 1_int32))
      call cp_put_i64(frame, 16_int64, wp_make_far(.false., 2_int64, 0_int64))
      call cp_put_i64(frame, 24_int64, wp_make_struct(0_int32, 1_int32, 0_int32))
      call cp_put_i64(frame, 32_int64, 7_int64)
      call capnp_deserialize_bytes(frame(0:39), m, err, depth_limit=1)
      r = capnp_root(m, err)
      c = capnp_getp(r, 0, err)
      call check(error, err == CAPNP_ERR_DEPTH, 'far-parity: child consumes depth after far')
      call capnp_message_free(m)
      if (allocated(error)) return
      call capnp_deserialize_bytes(frame(0:39), m, err, depth_limit=2)
      r = capnp_root(m, err)
      c = capnp_getp(r, 0, err)
      call check(error, err == CAPNP_OK .and. c%kind == CAPNP_PK_STRUCT .and. &
                 capnp_get_i64(c, 0_int64) == 7_int64, 'far-parity: far hop does not charge depth')
      call capnp_message_free(m)
      if (allocated(error)) return

      ! Chained single-far pointer (far -> far -> struct) is rejected.
      frame = 0_int8
      call cp_put_i32(frame, 4_int64, 5_int32)
      call cp_put_i64(frame, 8_int64, wp_make_struct(0_int32, 0_int32, 1_int32))
      call cp_put_i64(frame, 16_int64, wp_make_far(.false., 2_int64, 0_int64))
      call cp_put_i64(frame, 24_int64, wp_make_far(.false., 3_int64, 0_int64))
      call cp_put_i64(frame, 32_int64, wp_make_struct(0_int32, 1_int32, 0_int32))
      call cp_put_i64(frame, 40_int64, 9_int64)
      call capnp_deserialize_bytes(frame, m, err)
      r = capnp_root(m, err)
      c = capnp_getp(r, 0, err)
      call check(error, err == CAPNP_ERR_KIND, 'far-parity: chained single-far rejected')
      call capnp_message_free(m)
      if (allocated(error)) return

      ! Double-far with out-of-segment offset clamps to segment end for size 0.
      frame = 0_int8
      call cp_put_i32(frame, 4_int64, 4_int32)
      call cp_put_i64(frame, 8_int64, wp_make_struct(0_int32, 0_int32, 1_int32))
      call cp_put_i64(frame, 16_int64, wp_make_far(.true., 2_int64, 0_int64))
      call cp_put_i64(frame, 24_int64, wp_make_far(.false., 500_int64, 0_int64))
      call cp_put_i64(frame, 32_int64, wp_make_struct(0_int32, 0_int32, 0_int32))
      call capnp_deserialize_bytes(frame(0:39), m, err)
      r = capnp_root(m, err)
      c = capnp_getp(r, 0, err)
      call check(error, err == CAPNP_OK .and. c%kind == CAPNP_PK_STRUCT, &
                 'far-parity: double-far clamps empty target')
      call capnp_message_free(m)
      if (allocated(error)) return

      ! Double-far pad word 0 matches C++ followFars: double-far bit is ignored
      ! and segment bounds are checked before kind.
      frame = 0_int8
      call cp_put_i32(frame, 4_int64, 5_int32)
      call cp_put_i64(frame, 8_int64, wp_make_struct(0_int32, 0_int32, 1_int32))
      call cp_put_i64(frame, 16_int64, wp_make_far(.true., 2_int64, 0_int64))
      call cp_put_i64(frame, 24_int64, wp_make_far(.true., 4_int64, 0_int64))
      call cp_put_i64(frame, 32_int64, wp_make_struct(0_int32, 1_int32, 0_int32))
      call cp_put_i64(frame, 40_int64, 4660_int64)
      call capnp_deserialize_bytes(frame, m, err)
      r = capnp_root(m, err)
      c = capnp_getp(r, 0, err)
      call check(error, err == CAPNP_OK .and. c%kind == CAPNP_PK_STRUCT .and. &
                 capnp_get_i64(c, 0_int64) == 4660_int64, &
                 'far-parity: double-far pad ignores double-far bit')
      call capnp_message_free(m)
      if (allocated(error)) return

      frame = 0_int8
      call cp_put_i32(frame, 4_int64, 4_int32)
      call cp_put_i64(frame, 8_int64, wp_make_struct(0_int32, 0_int32, 1_int32))
      call cp_put_i64(frame, 16_int64, wp_make_far(.true., 2_int64, 0_int64))
      call cp_put_i64(frame, 24_int64, wp_make_struct(0_int32, 5_int32, 0_int32))
      call cp_put_i64(frame, 32_int64, wp_make_struct(0_int32, 0_int32, 0_int32))
      call capnp_deserialize_bytes(frame(0:39), m, err)
      r = capnp_root(m, err)
      c = capnp_getp(r, 0, err)
      call check(error, err == CAPNP_ERR_SEGMENT, &
                 'far-parity: double-far pad checks segment before kind')
      call capnp_message_free(m)
      if (allocated(error)) return

      ! Root pointer word itself is billed to traversal_words.
      small = 0_int8
      call cp_put_i32(small, 4_int64, 1_int32)
      call capnp_deserialize_bytes(small, m, err, traversal_words=0_int64)
      r = capnp_root(m, err)
      call check(error, err == CAPNP_ERR_TRAVERSAL, 'far-parity: root pointer billed')
      call capnp_message_free(m)
   end subroutine test_far_pointer_parity

   subroutine test_traversal_limit(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg, rmsg
      type(capnp_ptr_t) :: root
      integer(int8), allocatable :: bytes(:)
      integer :: err
      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 64, 0, err)
      call capnp_set_root(msg, root, err)
      call capnp_serialize_bytes(msg, bytes, err)
      ! A flat reader keeps the segment. The 64-word struct fails when the
      ! root is resolved, which is where the traversal budget is charged.
      call capnp_deserialize_bytes(bytes, rmsg, err, traversal_words=4_int64)
      call check(error, err == CAPNP_OK, 'guards: flat read keeps the segment')
      if (allocated(error)) return
      root = capnp_root(rmsg, err)
      call check(error, err == CAPNP_ERR_TRAVERSAL, 'guards: traversal limit enforced')
      if (allocated(error)) return
      call capnp_message_free(msg)
      call capnp_message_free(rmsg)
   end subroutine test_traversal_limit
   !> An 8-word struct costs 2 root words plus 8 body words. Limit 9 fails
   !> and limit 10 reads it (message.c++:100, layout.c++:2707).
   subroutine test_traversal_root_words(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root
      integer(int8), allocatable :: buf(:)
      integer :: err
      allocate (buf(0:79))
      buf = 0_int8
      call cp_put_i32(buf, 0_int64, 0_int32)
      call cp_put_i32(buf, 4_int64, 9_int32)
      call cp_put_i64(buf, 8_int64, wp_make_struct(0_int32, 8_int32, 0_int32))
      call capnp_deserialize_bytes(buf, msg, err, traversal_words=9_int64)
      call check(error, err == CAPNP_OK, 'trav-root: framing')
      if (allocated(error)) return
      root = capnp_root(msg, err)
      call check(error, err == CAPNP_ERR_TRAVERSAL, 'trav-root: limit 9 rejects')
      if (allocated(error)) return
      call capnp_message_free(msg)
      call capnp_deserialize_bytes(buf, msg, err, traversal_words=10_int64)
      root = capnp_root(msg, err)
      call check(error, err == CAPNP_OK .and. root%kind == CAPNP_PK_STRUCT, &
                  'trav-root: limit 10 reads the struct')
      if (allocated(error)) return
      call capnp_message_free(msg)
   end subroutine test_traversal_root_words
   !> Single-far 1-word struct costs 2 root + 1 pad + 1 body. Limit 3 fails,
   !> limit 4 yields 55 (layout.c++:586).
   subroutine test_traversal_single_far(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root
      integer(int8), allocatable :: buf(:)
      integer :: err
      allocate (buf(0:39))
      buf = 0_int8
      call cp_put_i32(buf, 0_int64, 1_int32)
      call cp_put_i32(buf, 4_int64, 1_int32)
      call cp_put_i32(buf, 8_int64, 2_int32)
      call cp_put_i64(buf, 16_int64, wp_make_far(.false., 0_int64, 1_int64))
      call cp_put_i64(buf, 24_int64, wp_make_struct(0_int32, 1_int32, 0_int32))
      call cp_put_i64(buf, 32_int64, 55_int64)
      call capnp_deserialize_bytes(buf, msg, err, traversal_words=3_int64)
      root = capnp_root(msg, err)
      call check(error, err == CAPNP_ERR_TRAVERSAL, 'trav-sfar: limit 3 rejects')
      if (allocated(error)) return
      call capnp_message_free(msg)
      call capnp_deserialize_bytes(buf, msg, err, traversal_words=4_int64)
      root = capnp_root(msg, err)
      call check(error, err == CAPNP_OK .and. capnp_get_i64(root, 0_int64) == 55_int64, &
                  'trav-sfar: limit 4 reads 55')
      if (allocated(error)) return
      call capnp_message_free(msg)
   end subroutine test_traversal_single_far
   !> Double-far 1-word struct costs 2 root + 2 pad + 1 body. Limit 4 fails,
   !> limit 5 yields 123 (layout.c++:586).
   subroutine test_traversal_double_far(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root
      integer(int8), allocatable :: buf(:)
      integer :: err
      allocate (buf(0:47))
      buf = 0_int8
      call cp_put_i32(buf, 0_int64, 2_int32)
      call cp_put_i32(buf, 4_int64, 1_int32)
      call cp_put_i32(buf, 8_int64, 2_int32)
      call cp_put_i32(buf, 12_int64, 1_int32)
      call cp_put_i64(buf, 16_int64, wp_make_far(.true., 0_int64, 1_int64))
      call cp_put_i64(buf, 24_int64, wp_make_far(.false., 0_int64, 2_int64))
      call cp_put_i64(buf, 32_int64, wp_make_struct(0_int32, 1_int32, 0_int32))
      call cp_put_i64(buf, 40_int64, 123_int64)
      call capnp_deserialize_bytes(buf, msg, err, traversal_words=4_int64)
      root = capnp_root(msg, err)
      call check(error, err == CAPNP_ERR_TRAVERSAL, 'trav-dfar: limit 4 rejects')
      if (allocated(error)) return
      call capnp_message_free(msg)
      call capnp_deserialize_bytes(buf, msg, err, traversal_words=5_int64)
      root = capnp_root(msg, err)
      call check(error, err == CAPNP_OK .and. capnp_get_i64(root, 0_int64) == 123_int64, &
                  'trav-dfar: limit 5 reads 123')
      if (allocated(error)) return
      call capnp_message_free(msg)
   end subroutine test_traversal_double_far
   !> List(Void) charges one traversal word per element. A count of three
   !> fits in a six-word budget (root pointer + root struct use three).
   !> One more element, or ten million under the default budget, is
   !> CAPNP_ERR_TRAVERSAL.
   subroutine test_void_list_words(error)
      type(error_type), allocatable, intent(out) :: error
      call void_list_case(error, 3_int64, 6_int64, CAPNP_OK)
      if (allocated(error)) return
      call void_list_case(error, 4_int64, 6_int64, CAPNP_ERR_TRAVERSAL)
      if (allocated(error)) return
      call void_list_case(error, 10000000_int64, CAPNP_DEFAULT_TRAVERSAL_WORDS, &
                          CAPNP_ERR_TRAVERSAL)
   end subroutine test_void_list_words

   !> A void list that fits in the traversal budget is still the wrong
   !> element kind for an integer bulk read. The kind check happens
   !> before the host array is allocated.
   subroutine test_void_list_get_all(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg, rmsg
      type(capnp_ptr_t) :: root, lst
      integer(int8), allocatable :: bytes(:)
      integer(int32), allocatable :: arr(:)
      integer :: err
      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 0, 1, err)
      lst = capnp_new_list(msg, CAPNP_SZ_VOID, 64_int64, err)
      call capnp_setp(root, 0, lst, err)
      call capnp_set_root(msg, root, err)
      call capnp_serialize_bytes(msg, bytes, err)
      call capnp_message_free(msg)
      call capnp_deserialize_bytes(bytes, rmsg, err, traversal_words=1000_int64)
      root = capnp_root(rmsg, err)
      lst = capnp_getp(root, 0, err)
      call check(error, err == CAPNP_OK .and. capnp_list_len(lst) == 64_int64, &
                 'void get-all: list is in budget')
      if (allocated(error)) then
         call capnp_message_free(rmsg)
         return
      end if
      call capnp_list_get_all_i32(lst, arr, err)
      call check(error, err == CAPNP_ERR_KIND .and. allocated(arr) .and. size(arr) == 0, &
                 'void get-all: kind error before a sized allocate')
      call capnp_message_free(rmsg)
   end subroutine test_void_list_get_all

   !> A bulk read accepts an element wider than the requested type.
   !> The low-order byte of each 16-bit element is the uint8 value.
   subroutine test_wide_list_get_all(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: lst
      integer(int8), allocatable :: arr(:)
      integer :: err
      call capnp_message_init_builder(msg, err)
      lst = capnp_new_list(msg, CAPNP_SZ_TWO, 2_int64, err)
      call capnp_list_set_i16(lst, 0_int64, 513_int16, err)
      call capnp_list_set_i16(lst, 1_int64, 772_int16, err)
      call capnp_list_get_all_i8(lst, arr, err)
      call check(error, err == CAPNP_OK .and. allocated(arr) .and. size(arr) == 2, &
                 'wide get-all: two bytes')
      if (.not. allocated(error) .and. allocated(arr)) then
         call check(error, arr(0) == 1_int8 .and. arr(1) == 4_int8, &
                    'wide get-all: low bytes')
      end if
      call capnp_message_free(msg)
   end subroutine test_wide_list_get_all

   !> An empty struct at offset -1 in the first pointer of a struct with no
   !> data section has the parent's address. That is not a cycle, so the
   !> copy and the size walk both accept it.
   subroutine test_copy_empty_first_pointer(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: src, dst
      type(capnp_ptr_t) :: parent, empty, copied, child
      integer(int64) :: words
      integer :: err
      call capnp_message_init_builder(src, err)
      call capnp_message_init_builder(dst, err)
      parent = capnp_new_struct(src, 0, 1, err)
      empty = capnp_new_struct(src, 0, 0, err)
      call capnp_setp(parent, 0, empty, err)
      child = capnp_getp(parent, 0, err)
      call check(error, err == CAPNP_OK .and. child%kind == CAPNP_PK_STRUCT .and. &
                 child%seg == parent%seg .and. child%off == parent%off, &
                 'empty first pointer: shares the parent address')
      if (.not. allocated(error)) then
         words = capnp_total_size(parent, err)
         call check(error, err == CAPNP_OK .and. words == 1_int64, &
                    'empty first pointer: size walk')
      end if
      if (.not. allocated(error)) then
         copied = capnp_copy(dst, parent, err)
         call check(error, err == CAPNP_OK .and. copied%kind == CAPNP_PK_STRUCT, &
                    'empty first pointer: copy is not a cycle')
      end if
      if (.not. allocated(error)) then
         child = capnp_getp(copied, 0, err)
         call check(error, err == CAPNP_OK .and. child%kind == CAPNP_PK_STRUCT .and. &
                    child%dwords == 0 .and. child%pwords == 0, &
                    'empty first pointer: copied child is an empty struct')
      end if
      call capnp_message_free(src)
      call capnp_message_free(dst)
   end subroutine test_copy_empty_first_pointer

   subroutine void_list_case(error, count, budget, expect)
      type(error_type), allocatable, intent(inout) :: error
      integer(int64), intent(in) :: count, budget
      integer, intent(in) :: expect
      type(capnp_message_t), target :: msg, rmsg
      type(capnp_ptr_t) :: root, lst
      integer(int8), allocatable :: bytes(:)
      integer :: err
      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 0, 1, err)
      lst = capnp_new_list(msg, CAPNP_SZ_VOID, count, err)
      call capnp_setp(root, 0, lst, err)
      call capnp_set_root(msg, root, err)
      call capnp_serialize_bytes(msg, bytes, err)
      call capnp_message_free(msg)
      call capnp_deserialize_bytes(bytes, rmsg, err, traversal_words=budget)
      if (err /= CAPNP_OK) then
         call check(error, .false., 'void list: framing')
         call capnp_message_free(rmsg)
         return
      end if
      root = capnp_root(rmsg, err)
      if (err /= CAPNP_OK) then
         call check(error, .false., 'void list: root')
         call capnp_message_free(rmsg)
         return
      end if
      lst = capnp_getp(root, 0, err)
      if (expect == CAPNP_OK) then
         call check(error, err == CAPNP_OK .and. capnp_list_len(lst) == count, &
                    'void list: small count is readable')
      else
         call check(error, err == expect, 'void list: element words hit the budget')
      end if
      call capnp_message_free(rmsg)
   end subroutine void_list_case

   !> nestingLimit must be greater than zero to read the root
   !> (layout.c++:2186). Limit 1 allows the root and rejects the first getp.
   subroutine test_depth_limit(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg, rmsg
      type(capnp_ptr_t) :: root, kid, q
      integer(int8), allocatable :: bytes(:)
      integer :: err
      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 0, 1, err)
      kid = capnp_new_struct(msg, 1, 0, err)
      call capnp_set_i32(kid, 0_int64, 7_int32, err)
      call capnp_setp(root, 0, kid, err)
      call capnp_set_root(msg, root, err)
      call capnp_serialize_bytes(msg, bytes, err)
      call capnp_deserialize_bytes(bytes, rmsg, err, depth_limit=1)
      root = capnp_root(rmsg, err)
      call check(error, err == CAPNP_OK .and. root%kind == CAPNP_PK_STRUCT, &
                  'guards: root within limit 1')
      if (allocated(error)) return
      q = capnp_getp(root, 0, err)
      call check(error, err == CAPNP_ERR_DEPTH, 'guards: depth limit on getp')
      if (allocated(error)) return
      call capnp_message_free(msg)
      call capnp_message_free(rmsg)
   end subroutine test_depth_limit
   !> With depth_limit=2 the first nested struct is readable and the next
   !> getp hits the limit. The root itself consumes one level.
   subroutine test_depth_limit_nested(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg, rmsg
      type(capnp_ptr_t) :: root, a, b, q
      integer(int8), allocatable :: bytes(:)
      integer :: err
      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 0, 1, err)
      a = capnp_new_struct(msg, 0, 1, err)
      b = capnp_new_struct(msg, 1, 0, err)
      call capnp_set_i32(b, 0_int64, 99_int32, err)
      call capnp_setp(a, 0, b, err)
      call capnp_setp(root, 0, a, err)
      call capnp_set_root(msg, root, err)
      call capnp_serialize_bytes(msg, bytes, err)
      call capnp_deserialize_bytes(bytes, rmsg, err, depth_limit=2)
      root = capnp_root(rmsg, err)
      call check(error, err == CAPNP_OK, 'guards: nested root ok')
      if (allocated(error)) return
      a = capnp_getp(root, 0, err)
      call check(error, err == CAPNP_OK .and. a%kind == CAPNP_PK_STRUCT, &
                  'guards: first hop within limit')
      if (allocated(error)) return
      call check(error, a%depth == 1, 'guards: first hop depth is 1')
      if (allocated(error)) return
      q = capnp_getp(a, 0, err)
      call check(error, err == CAPNP_ERR_DEPTH, 'guards: second hop exceeds limit')
      if (allocated(error)) return
      call capnp_message_free(msg)
      call capnp_message_free(rmsg)
   end subroutine test_depth_limit_nested
   !> Default nesting limit is 64. A chain of 64 structs is readable; the
   !> 65th struct is rejected (layout.c++:2186).
   subroutine test_nest_limit_64(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg, rmsg
      type(capnp_ptr_t) :: node, prev, p
      integer(int8), allocatable :: bytes(:)
      integer :: err, i, n, last, hops
      do n = 64, 65
         call capnp_message_init_builder(msg, err)
         prev = capnp_ptr_t()
         do i = n, 1, -1
            node = capnp_new_struct(msg, 1, 1, err)
            call capnp_set_i32(node, 0_int64, int(i, int32), err)
            if (i /= n) call capnp_setp(node, 0, prev, err)
            prev = node
         end do
         call capnp_set_root(msg, prev, err)
         call capnp_serialize_bytes(msg, bytes, err)
         call capnp_deserialize_bytes(bytes, rmsg, err, depth_limit=64)
         p = capnp_root(rmsg, err)
         last = 0
         hops = 0
         do
            if (err /= CAPNP_OK .or. p%kind /= CAPNP_PK_STRUCT) exit
            last = int(capnp_get_i32(p, 0_int64))
            hops = hops + 1
            p = capnp_getp(p, 0, err)
         end do
         if (n == 64) then
            call check(error, err == CAPNP_OK .and. last == 64 .and. hops == 64, &
                        'nest-64: chain of 64 is readable')
         else
            call check(error, err == CAPNP_ERR_DEPTH .and. last == 64, &
                        'nest-65: 65th struct is past the limit')
         end if
         if (allocated(error)) return
         call capnp_message_free(msg)
         call capnp_message_free(rmsg)
      end do
   end subroutine test_nest_limit_64
   !> A far landing pad does not consume a nesting level. With depth_limit=1
   !> the far root is depth 0 and its data is readable (layout.c++ followFars).
   subroutine test_far_depth_one(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root
      integer(int8), allocatable :: buf(:)
      integer :: err
      allocate (buf(0:39))
      buf = 0_int8
      call cp_put_i32(buf, 0_int64, 1_int32)
      call cp_put_i32(buf, 4_int64, 1_int32)
      call cp_put_i32(buf, 8_int64, 2_int32)
      call cp_put_i64(buf, 16_int64, wp_make_far(.false., 0_int64, 1_int64))
      call cp_put_i64(buf, 24_int64, wp_make_struct(0_int32, 1_int32, 0_int32))
      call cp_put_i64(buf, 32_int64, 77_int64)
      call capnp_deserialize_bytes(buf, msg, err, depth_limit=0)
      root = capnp_root(msg, err)
      call check(error, err == CAPNP_ERR_DEPTH, 'far-depth: limit 0 rejects the root')
      if (allocated(error)) return
      call capnp_message_free(msg)
      call capnp_deserialize_bytes(buf, msg, err, depth_limit=1)
      root = capnp_root(msg, err)
      call check(error, err == CAPNP_OK .and. root%depth == 0 .and. &
                  capnp_get_i64(root, 0_int64) == 77_int64, &
                  'far-depth: limit 1 reads val 77 at depth 0')
      if (allocated(error)) return
      call capnp_message_free(msg)
   end subroutine test_far_depth_one

   !> A segment table under the default eight mebiword budget is rejected
   !> when the caller passes a smaller reader budget, and accepted when the
   !> caller raises the budget past the default.
   subroutine test_reader_options(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg, rmsg
      type(capnp_ptr_t) :: root, kid, q
      type(capnp_reader_options_t) :: opt
      integer(int8) :: hdr(0:7)
      integer :: err, unit, ios
      integer(int64) :: total
      character(len=:), allocatable :: path

      total = 0_int64
      call capnp_add_segment_words(total, 100_int64, err, 50_int64)
      call check(error, err == CAPNP_ERR_TRAVERSAL, 'options: small budget rejects 100 words')
      if (allocated(error)) return
      total = 0_int64
      call capnp_add_segment_words(total, 100_int64, err, 100_int64)
      call check(error, err == CAPNP_OK .and. total == 100_int64, &
                  'options: budget equal to the sum is allowed')
      if (allocated(error)) return
      total = 0_int64
      call capnp_add_segment_words(total, 100_int64, err)
      call check(error, err == CAPNP_OK, 'options: default budget still accepts 100 words')
      if (allocated(error)) return

      path = reader_pid_path('reader')
      hdr = 0_int8
      hdr(4) = 100_int8
      open (newunit=unit, file=path, access='stream', form='unformatted', &
            status='replace', action='readwrite', iostat=ios)
      call check(error, ios == 0, 'options: open stream')
      if (allocated(error)) then
         call unlink_path(path)
         return
      end if
      write (unit) hdr
      rewind (unit)
      opt%traversal_words = 50_int64
      opt%nesting_limit = CAPNP_DEFAULT_DEPTH_LIMIT
      call capnp_read_message_unit(unit, rmsg, err, options=opt)
      call check(error, err == CAPNP_ERR_TRAVERSAL, 'options: stream honors a lower budget')
      if (allocated(error)) then
         call close_delete(unit, path)
         return
      end if
      rewind (unit)
      opt%traversal_words = 1000_int64
      call capnp_read_message_unit(unit, rmsg, err, options=opt)
      call check(error, err == CAPNP_ERR_FRAMING, 'options: raised budget reaches the body check')
      if (allocated(error)) then
         call close_delete(unit, path)
         return
      end if

      ! 8388609 words is one past the default budget and still a legal u32.
      hdr = 0_int8
      hdr(4) = 1_int8
      hdr(6) = int(-128, int8)
      rewind (unit)
      write (unit) hdr
      rewind (unit)
      call capnp_read_message_unit(unit, rmsg, err)
      call check(error, err == CAPNP_ERR_TRAVERSAL, &
                  'options: default still rejects eight mebiwords plus one')
      if (allocated(error)) then
         call close_delete(unit, path)
         return
      end if
      rewind (unit)
      opt%traversal_words = 8388609_int64
      call capnp_read_message_unit(unit, rmsg, err, options=opt)
      call check(error, err == CAPNP_ERR_FRAMING, 'options: a higher budget accepts the table')
      if (allocated(error)) then
         call close_delete(unit, path)
         return
      end if
      close (unit, status='delete')

      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 0, 1, err)
      kid = capnp_new_struct(msg, 1, 0, err)
      call capnp_set_i32(kid, 0_int64, 7_int32, err)
      call capnp_setp(root, 0, kid, err)
      call capnp_set_root(msg, root, err)
      call capnp_write_message(path, msg, err)
      call check(error, err == CAPNP_OK, 'options: wrote nested message')
      if (allocated(error)) then
         call unlink_path(path)
         return
      end if
      open (newunit=unit, file=path, access='stream', form='unformatted', &
            status='old', action='read', iostat=ios)
      opt%traversal_words = CAPNP_DEFAULT_TRAVERSAL_WORDS
      opt%nesting_limit = 1
      call capnp_read_message_unit(unit, rmsg, err, options=opt)
      call check(error, err == CAPNP_OK, 'options: nested message framed')
      if (allocated(error)) then
         call close_delete(unit, path)
         return
      end if
      root = capnp_root(rmsg, err)
      call check(error, err == CAPNP_OK .and. root%kind == CAPNP_PK_STRUCT, &
                  'options: root within nesting limit')
      if (allocated(error)) then
         call close_delete(unit, path)
         return
      end if
      q = capnp_getp(root, 0, err)
      call check(error, err == CAPNP_ERR_DEPTH, 'options: stream nesting limit is one')
      call close_delete(unit, path)
      if (allocated(error)) return
      call capnp_message_free(msg)
      call capnp_message_free(rmsg)
      call reader_flat_and_packed(error)
      if (allocated(error)) return
      call reader_over_default(error)
   end subroutine test_reader_options

   !> Fixed-size allocation repeats the first segment (or the object, if
   !> larger). Heuristic growth follows MallocMessageBuilder: the second
   !> segment repeats the first size, and each later one adds the size
   !> just allocated.
   subroutine test_builder_options(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_builder_options_t) :: opt
      type(capnp_ptr_t) :: a
      integer :: err
      call capnp_message_init_builder(msg, err)
      call check(error, err == CAPNP_OK .and. seg_words(msg, 1) == 1024_int64, &
                  'builder: default first segment is 1024 words')
      if (allocated(error)) return
      call capnp_message_free(msg)

      call capnp_message_init_builder(msg, err, first_words=4_int64)
      a = capnp_new_struct(msg, 2, 0, err)
      a = capnp_new_struct(msg, 2, 0, err)
      call check(error, err == CAPNP_OK .and. msg%nsegs == 2, 'builder: default spills')
      if (allocated(error)) return
      call check(error, seg_words(msg, 2) == 4_int64, 'builder: second segment repeats the first size')
      if (allocated(error)) return
      a = capnp_new_struct(msg, 2, 0, err)
      call check(error, msg%nsegs == 3 .and. seg_words(msg, 3) == 8_int64, &
                  'builder: third segment adds the previous size')
      if (allocated(error)) return
      call capnp_message_free(msg)

      opt%first_segment_words = 4_int64
      opt%allocation_strategy = CAPNP_ALLOC_GROW_HEURISTICALLY
      call capnp_message_init_builder(msg, err, options=opt)
      a = capnp_new_struct(msg, 2, 0, err)
      a = capnp_new_struct(msg, 2, 0, err)
      call check(error, seg_words(msg, 2) == 4_int64, 'builder: heuristic matches the default')
      if (allocated(error)) return
      call capnp_message_free(msg)

      opt%allocation_strategy = CAPNP_ALLOC_FIXED_SIZE
      call capnp_message_init_builder(msg, err, options=opt)
      a = capnp_new_struct(msg, 2, 0, err)
      a = capnp_new_struct(msg, 2, 0, err)
      call check(error, err == CAPNP_OK .and. msg%nsegs == 2, 'builder: fixed spills')
      if (allocated(error)) return
      call check(error, seg_words(msg, 2) == 4_int64, 'builder: fixed repeats the first size')
      if (allocated(error)) return
      a = capnp_new_struct(msg, 5, 0, err)
      ! The new segment holds the landing pad plus the five data words.
      call check(error, msg%nsegs == 3 .and. seg_words(msg, 3) == 6_int64, &
                  'builder: fixed grows to fit one object')
      if (allocated(error)) return
      call capnp_message_free(msg)

      opt%first_segment_words = 0_int64
      call capnp_message_init_builder(msg, err, options=opt)
      call check(error, err == CAPNP_OK .and. seg_words(msg, 1) == 1_int64, &
                  'builder: zero first segment keeps the root word')
      if (allocated(error)) return
      a = capnp_new_struct(msg, 1, 0, err)
      a = capnp_new_struct(msg, 3, 0, err)
      ! Each spill adds the landing pad, so the segments are 2 and 4 words.
      call check(error, seg_words(msg, 2) == 2_int64 .and. seg_words(msg, 3) == 4_int64, &
                  'builder: zero fixed size isolates each object')
      if (allocated(error)) return
      call capnp_message_free(msg)

      opt%first_segment_words = huge(0_int64)
      opt%allocation_strategy = CAPNP_ALLOC_GROW_HEURISTICALLY
      call capnp_message_init_builder(msg, err, options=opt)
      call check(error, err == CAPNP_ERR_ARG, 'builder: huge first segment is rejected')
      if (allocated(error)) return
      call capnp_message_init_builder(msg, err, first_words=huge(0_int64))
      call check(error, err == CAPNP_ERR_ARG, 'builder: huge first_words is rejected')
      if (allocated(error)) return
      ! A previous segment past half the cap must not double with a signed
      ! overflow. Both sizes sit above that half, so both saturate equal.
      call check(error, capnp_grown_segment_bytes(huge(0_int64)/2_int64 + 1_int64, 8_int64) == &
                 capnp_grown_segment_bytes(huge(0_int64), 8_int64), &
                 'builder: growth saturates instead of wrapping')
      if (allocated(error)) return
      call check(error, capnp_grown_segment_bytes(16_int64, 8_int64) == 32_int64, &
                 'builder: a small segment still doubles')
   end subroutine test_builder_options

   function seg_words(msg, idx) result(n)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_message_t), intent(in) :: msg
      integer, intent(in) :: idx
      integer(int64) :: n
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(idx), capnp__sb1, msg)
      n = size(capnp__sb1, kind=int64)/CAPNP_WORD_BYTES
   end function seg_words

   !> Flat deserialize and packed expansion both honor the traversal budget.
   !> A packed zero-run is rejected before the expanded buffer is allocated.
   subroutine reader_flat_and_packed(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg, rmsg
      type(capnp_ptr_t) :: root
      type(capnp_reader_options_t) :: opt
      integer(int8), allocatable :: bytes(:), bomb(:), packed(:)
      integer(int8) :: hdr(0:7)
      integer :: err, i, unit, ios
      character(len=:), allocatable :: path
      allocate (bytes(0:7))
      bytes = 0_int8
      bytes(4) = 100_int8
      opt%traversal_words = 50_int64
      opt%nesting_limit = CAPNP_DEFAULT_DEPTH_LIMIT
      call capnp_deserialize_bytes(bytes, rmsg, err, options=opt)
      call check(error, err == CAPNP_ERR_FRAMING, 'options: flat bytes check the body first')
      if (allocated(error)) return
      call capnp_deserialize_view(bytes, rmsg, err, options=opt)
      call check(error, err == CAPNP_ERR_FRAMING, 'options: flat view checks the body first')
      if (allocated(error)) return
      opt%traversal_words = 100_int64
      call capnp_deserialize_bytes(bytes, rmsg, err, options=opt)
      call check(error, err == CAPNP_ERR_FRAMING, 'options: flat bytes at the budget reach the body')
      if (allocated(error)) return
      call capnp_deserialize_view(bytes, rmsg, err, options=opt)
      call check(error, err == CAPNP_ERR_FRAMING, 'options: flat view at the budget reaches the body')
      if (allocated(error)) return

      call capnp_message_init_builder(msg, err, first_words=4_int64)
      root = capnp_new_struct(msg, 1, 0, err)
      call capnp_set_i32(root, 0_int64, 9_int32, err)
      call capnp_set_root(msg, root, err)
      call capnp_serialize_bytes(msg, bytes, err)
      call check(error, err == CAPNP_OK, 'options: serialized a small struct')
      if (allocated(error)) return
      opt%traversal_words = 0_int64
      call capnp_deserialize_bytes(bytes, rmsg, err, options=opt)
      call check(error, err == CAPNP_OK, 'options: zero budget still reads the table')
      if (allocated(error)) return
      root = capnp_root(rmsg, err)
      call check(error, err == CAPNP_ERR_TRAVERSAL, 'options: zero budget rejects a struct')
      if (allocated(error)) return
      opt%traversal_words = CAPNP_DEFAULT_TRAVERSAL_WORDS
      call capnp_deserialize_bytes(bytes, rmsg, err, options=opt)
      root = capnp_root(rmsg, err)
      call check(error, err == CAPNP_OK .and. capnp_get_i32(root, 0_int64) == 9_int32, &
                 'options: flat bytes keep the field')
      if (allocated(error)) return
      call capnp_deserialize_view(bytes, rmsg, err, options=opt)
      root = capnp_root(rmsg, err)
      call check(error, err == CAPNP_OK .and. capnp_get_i32(root, 0_int64) == 9_int32, &
                 'options: flat view keeps the field')
      if (allocated(error)) return
      call capnp_message_free(msg)
      call capnp_message_free(rmsg)

      ! A 1-segment header declaring 20*256 words followed by 20 zero-runs
      ! of 00 FF exceeds a 10-word budget before body allocation.
      allocate (bomb(0:41))
      bomb(0) = 32_int8
      bomb(1) = 20_int8
      do i = 0, 19
         bomb(2 + 2*i) = 0_int8
         bomb(3 + 2*i) = -1_int8
      end do
      opt%traversal_words = 10_int64
      opt%nesting_limit = CAPNP_DEFAULT_DEPTH_LIMIT
      call capnp_deserialize_packed_bytes(bomb, rmsg, err, options=opt)
      call check(error, err == CAPNP_ERR_TRAVERSAL, 'options: packed zero-run stops at the budget')
      if (allocated(error)) return
      path = reader_pid_path('packed')
      call capnp_write_file(path, bomb, err)
      call capnp_read_message_packed(path, rmsg, err, options=opt)
      call check(error, err == CAPNP_ERR_TRAVERSAL, 'options: packed file stops at the budget')
      call unlink_path(path)
      if (allocated(error)) return

      hdr = 0_int8
      hdr(4) = 100_int8
      call capnp_pack(hdr, packed, err)
      call check(error, err == CAPNP_OK, 'options: packed the segment table')
      if (allocated(error)) return
      path = reader_pid_path('punit')
      call capnp_write_file(path, packed, err)
      open (newunit=unit, file=path, access='stream', form='unformatted', &
            status='old', action='read', iostat=ios)
      call check(error, ios == 0, 'options: open packed stream')
      if (allocated(error)) then
         call unlink_path(path)
         return
      end if
      opt%traversal_words = 50_int64
      call capnp_read_message_packed_unit(unit, rmsg, err, options=opt)
      call check(error, err == CAPNP_ERR_TRAVERSAL, 'options: packed stream honors a lower budget')
      if (allocated(error)) then
         call close_delete(unit, path)
         return
      end if
      rewind (unit)
      opt%traversal_words = 100_int64
      call capnp_read_message_packed_unit(unit, rmsg, err, options=opt)
      call check(error, err == CAPNP_ERR_FRAMING .or. err == CAPNP_ERR_PACKED, &
                 'options: packed stream at the budget reaches the body')
      call close_delete(unit, path)
      call capnp_message_free(rmsg)
   end subroutine reader_flat_and_packed

   !> One word past the default 8 Mi budget. A flat reader accepts it and
   !> the root data word is readable. A two-word budget fails at the root.
   subroutine reader_over_default(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: rmsg
      type(capnp_ptr_t) :: root
      integer(int8), allocatable, target :: big(:)
      integer(int64), parameter :: nwords = 8388609_int64
      integer(int64) :: nbytes
      integer :: err
      nbytes = 8_int64 + nwords*CAPNP_WORD_BYTES
      allocate (big(0:nbytes - 1))
      big = 0_int8
      big(4) = 1_int8
      big(6) = int(-128, int8)
      call cp_put_i64(big, 8_int64, wp_make_struct(0_int32, 1_int32, 0_int32))
      call cp_put_i64(big, 16_int64, 42_int64)
      call capnp_deserialize_bytes(big, rmsg, err)
      call check(error, err == CAPNP_OK, 'options: flat bytes past eight mebiwords')
      if (allocated(error)) return
      root = capnp_root(rmsg, err)
      call check(error, err == CAPNP_OK .and. capnp_get_i64(root, 0_int64) == 42_int64, &
                 'options: root past eight mebiwords')
      if (allocated(error)) return
      call capnp_deserialize_view(big, rmsg, err)
      root = capnp_root(rmsg, err)
      call check(error, err == CAPNP_OK .and. capnp_get_i64(root, 0_int64) == 42_int64, &
                 'options: view past eight mebiwords')
      if (allocated(error)) return
      call capnp_deserialize_bytes(big, rmsg, err, traversal_words=2_int64)
      call check(error, err == CAPNP_OK, 'options: small budget keeps the large table')
      if (allocated(error)) return
      root = capnp_root(rmsg, err)
      call check(error, err == CAPNP_ERR_TRAVERSAL, 'options: two words stop the large root')
      if (allocated(error)) return
      call capnp_deserialize_bytes(big, rmsg, err, traversal_words=3_int64)
      root = capnp_root(rmsg, err)
      call check(error, err == CAPNP_OK .and. capnp_get_i64(root, 0_int64) == 42_int64, &
                 'options: three words read the large root')
      call capnp_message_free(rmsg)
   end subroutine reader_over_default

   function reader_pid_path(tag) result(path)
      character(len=*), intent(in) :: tag
      character(len=:), allocatable :: path
      path = wire_dir()//'/'//tag//'.bin'
   end function reader_pid_path

   !> One directory per process, under TMPDIR.
   function wire_dir() result(dir)
      character(len=:), allocatable :: dir
      character(len=512) :: env
      character(len=16) :: buf
      integer :: n, st, rc, cs
      interface
         function c_getpid() bind(c, name='getpid') result(pid)
            use iso_c_binding, only: c_int
            integer(c_int) :: pid
         end function c_getpid
      end interface
      if (allocated(wire_root)) then
         dir = wire_root
         return
      end if
      call get_environment_variable('TMPDIR', env, length=n, status=st)
      if (st /= 0 .or. n < 1) then
         wire_root = '/tmp'
      else
         wire_root = env(1:n)
         if (wire_root(len(wire_root):len(wire_root)) == '/') &
            wire_root = wire_root(:len(wire_root) - 1)
      end if
      write (buf, '(i0)') int(c_getpid())
      wire_root = wire_root//'/capnpf-wire-'//trim(buf)
      call execute_command_line('mkdir -p "'//wire_root//'"', exitstat=rc, cmdstat=cs)
      dir = wire_root
   end function wire_dir

   subroutine release_wire_tmp()
      integer :: rc, cs
      if (.not. allocated(wire_root)) return
      call execute_command_line('rm -rf "'//wire_root//'"', exitstat=rc, cmdstat=cs)
   end subroutine release_wire_tmp

   subroutine close_delete(unit, path)
      integer, intent(in) :: unit
      character(len=*), intent(in) :: path
      integer :: ios
      close (unit, status='delete', iostat=ios)
      if (ios /= 0) call unlink_path(path)
   end subroutine close_delete

   !> A non-empty segment must not grow by a negative count or by a count
   !> past the segment cap. The used length stays where it was.
   subroutine test_alloc_in_bounds(error)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: a
      integer(int64) :: off, len0
      integer :: err
      call capnp_message_init_builder(msg, err)
      a = capnp_new_struct(msg, 1, 0, err)
      call check(error, err == CAPNP_OK .and. msg%nsegs >= 1, 'alloc-in: builder')
      if (allocated(error)) return
      call capnp_message_table(msg, capnp__s1)
      len0 = capnp__s1(1)%len
      call capnp_arena_alloc_in(msg, 1, -1_int64, off, err)
      call capnp_message_table(msg, capnp__s1)
      call check(error, err == CAPNP_ERR_ARG .and. capnp__s1(1)%len == len0, 'alloc-in: negative count')
      if (allocated(error)) return
      call capnp_arena_alloc_in(msg, 1, 1152921504606846976_int64, off, err)
      call capnp_message_table(msg, capnp__s1)
      call check(error, err == CAPNP_ERR_ALLOC .and. capnp__s1(1)%len == len0, 'alloc-in: word count past the segment cap')
      if (allocated(error)) return
      ! 536870912 is 1 past the cap. 536870911 is the cap when an object is
      ! already in the segment. Both are refused before a 4 GiB allocation.
      call capnp_arena_alloc_in(msg, 1, 536870912_int64, off, err)
      call capnp_message_table(msg, capnp__s1)
      call check(error, err == CAPNP_ERR_ALLOC .and. capnp__s1(1)%len == len0, 'alloc-in: one past the segment cap')
      if (allocated(error)) return
      call capnp_arena_alloc_in(msg, 1, 536870911_int64, off, err)
      call capnp_message_table(msg, capnp__s1)
      call check(error, err == CAPNP_ERR_ALLOC .and. capnp__s1(1)%len == len0, 'alloc-in: full cap does not fit beside the object')
      call capnp_message_free(msg)
   end subroutine test_alloc_in_bounds

   !> An object that does not fit needs one landing-pad word.
   !> 536870912 words is past the 29-bit cap. 536870911 words would make
   !> the padded segment 536870912 words, so allocate() refuses it
   !> before any multi-gigabyte allocate. The used length stays put.
   subroutine test_alloc_pad_cap(error)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: lst
      integer(int64) :: off, len0
      integer :: err, seg, nsegs0
      call capnp_message_init_builder(msg, err)
      call check(error, err == CAPNP_OK, 'pad-cap: builder')
      if (allocated(error)) return
      call capnp_message_table(msg, capnp__s1)
      len0 = capnp__s1(1)%len
      nsegs0 = msg%nsegs
      call capnp_arena_alloc(msg, 536870912_int64, seg, off, err)
      call capnp_message_table(msg, capnp__s1)
      call check(error, err == CAPNP_ERR_ARG .and. msg%nsegs == nsegs0 .and. &
                 capnp__s1(1)%len == len0, 'pad-cap: 536870912 words is rejected')
      if (allocated(error)) return
      call capnp_arena_alloc(msg, 536870911_int64, seg, off, err)
      call capnp_message_table(msg, capnp__s1)
      call check(error, err == CAPNP_ERR_ALLOC .and. msg%nsegs == nsegs0 .and. &
                 capnp__s1(1)%len == len0, &
                 'pad-cap: 536870911 words is rejected before a new segment')
      if (allocated(error)) return
      lst = capnp_new_list(msg, CAPNP_SZ_EIGHT, 536870911_int64, err)
      call capnp_message_table(msg, capnp__s1)
      call check(error, err == CAPNP_ERR_ALLOC .and. msg%nsegs == nsegs0 .and. &
                 capnp__s1(1)%len == len0 .and. capnp_list_len(lst) == 0_int64, &
                 'pad-cap: 536870911 word elements are rejected')
      call capnp_message_free(msg)
   end subroutine test_alloc_pad_cap

   !> capnp_root must return CAPNP_ERR_BOUNDS on an uninitialized or empty
   !> message without indexing an unallocated segment table.
   subroutine test_root_uninit(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root
      integer :: err
      root = capnp_root(msg, err)
      call check(error, err == CAPNP_ERR_BOUNDS .and. root%kind == CAPNP_PK_NULL, &
                 'root-uninit: empty message returns bounds error')
   end subroutine test_root_uninit

   subroutine unlink_path(path)
      character(len=*), intent(in) :: path
      integer :: u, ios
      if (len(path) == 0) return
      open (newunit=u, file=path, status='old', iostat=ios)
      if (ios == 0) close (u, status='delete', iostat=ios)
   end subroutine unlink_path

   !> capnp_count_fits bounds non-zero lists by segment capacity and
   !> reader zero-sized lists by the message traversal budget while
   !> leaving builders exempt; fill_list charges void lists against that
   !> budget too (layout.c++ amplifiedRead).
   subroutine test_count_fits_bounds(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg, rmsg
      type(capnp_ptr_t) :: root, lst, got
      integer(int8), allocatable :: bytes(:)
      integer :: err

      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 0, 1, err)
      lst = capnp_new_list(msg, CAPNP_SZ_FOUR, 2_int64, err)
      call capnp_setp(root, 0, lst, err)
      call capnp_set_root(msg, root, err)
      call capnp_count_fits(lst, 2_int64, err)
      call check(error, err == CAPNP_OK, 'count-fits: actual four-byte count fits')
      if (allocated(error)) return
      call capnp_count_fits(lst, 1000000_int64, err)
      call check(error, err == CAPNP_ERR_BOUNDS, &
                 'count-fits: count past segment bytes rejected')
      if (allocated(error)) return
      call capnp_message_free(msg)

      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 0, 1, err)
      lst = capnp_new_list(msg, CAPNP_SZ_VOID, 10000000_int64, err)
      call capnp_setp(root, 0, lst, err)
      call capnp_set_root(msg, root, err)
      call capnp_count_fits(lst, 10000000_int64, err)
      call check(error, err == CAPNP_OK, &
                 'count-fits: builder void list is exempt from traversal limit')
      if (allocated(error)) return

      call capnp_serialize_bytes(msg, bytes, err)
      call capnp_deserialize_bytes(bytes, rmsg, err)
      got = capnp_root(rmsg, err)
      if (err == CAPNP_OK) got = capnp_getp(got, 0, err)
      call check(error, err == CAPNP_ERR_TRAVERSAL, &
                 'count-fits: void list reader enforces traversal budget')
      if (allocated(error)) return
      call capnp_message_free(msg)
      call capnp_message_free(rmsg)

      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 0, 1, err)
      lst = capnp_new_list(msg, CAPNP_SZ_VOID, 64_int64, err)
      call capnp_setp(root, 0, lst, err)
      call capnp_set_root(msg, root, err)
      call capnp_serialize_bytes(msg, bytes, err)
      call capnp_deserialize_bytes(bytes, rmsg, err)
      got = capnp_root(rmsg, err)
      if (err == CAPNP_OK) got = capnp_getp(got, 0, err)
      call check(error, err == CAPNP_OK, &
                 'count-fits: small void list fits default traversal budget')
      if (allocated(error)) return
      call capnp_count_fits(got, 64_int64, err)
      call check(error, err == CAPNP_OK, 'count-fits: small void list count fits')
      if (allocated(error)) return
      call capnp_message_free(rmsg)

      call capnp_deserialize_bytes(bytes, rmsg, err, traversal_words=20_int64)
      got = capnp_root(rmsg, err)
      if (err == CAPNP_OK) got = capnp_getp(got, 0, err)
      call check(error, err == CAPNP_ERR_TRAVERSAL, &
                 'count-fits: void list past custom traversal limit rejected')
      if (allocated(error)) return
      got = capnp_ptr_t()
      got%msg => rmsg
      got%live_gen = rmsg%live_gen
      got%kind = CAPNP_PK_LIST
      got%esize = CAPNP_SZ_VOID
      got%nelem = 64_int64
      call capnp_count_fits(got, 20_int64, err)
      call check(error, err == CAPNP_OK, &
                 'count-fits: reader void list within custom traversal limit fits')
      if (allocated(error)) return
      call capnp_count_fits(got, 64_int64, err)
      call check(error, err == CAPNP_ERR_BOUNDS, &
                 'count-fits: reader void list past custom traversal limit rejected')
      if (allocated(error)) return
      got%esize = CAPNP_SZ_COMPOSITE
      got%dwords = 0
      got%pwords = 0
      call capnp_count_fits(got, 64_int64, err)
      call check(error, err == CAPNP_ERR_BOUNDS, &
                 'count-fits: reader empty composite list past traversal limit rejected')
      if (allocated(error)) return
      call capnp_message_free(msg)
      call capnp_message_free(rmsg)
   end subroutine test_count_fits_bounds

   !> capnp_total_size skips only the zero-size amplification charge,
   !> matching C++ 1.4.0 totalSize() (layout.c++:776-898).
   subroutine test_total_size_zero_lists(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg, rmsg
      type(capnp_ptr_t) :: root, lst, got
      integer(int8), allocatable :: bytes(:)
      integer(int64) :: words
      integer :: err

      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 0, 1, err)
      lst = capnp_new_composite_list(msg, 9000000_int64, 0, 0, err)
      call capnp_setp(root, 0, lst, err)
      call capnp_set_root(msg, root, err)
      call capnp_serialize_bytes(msg, bytes, err)
      call capnp_deserialize_bytes(bytes, rmsg, err)
      got = capnp_root(rmsg, err)
      call check(error, err == CAPNP_OK, 'total-size-zero: composite root')
      if (allocated(error)) return
      words = capnp_total_size(got, err)
      call check(error, err == CAPNP_OK .and. words == 2_int64, &
                 'total-size-zero: 9M empty struct list total size is 2 words')
      if (allocated(error)) return
      got = capnp_getp(got, 0, err)
      call check(error, err == CAPNP_ERR_TRAVERSAL, &
                 'total-size-zero: getp on 9M empty struct list still hits traversal limit')
      if (allocated(error)) return
      call capnp_message_free(msg)
      call capnp_message_free(rmsg)

      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 0, 1, err)
      lst = capnp_new_list(msg, CAPNP_SZ_VOID, 9000000_int64, err)
      call capnp_setp(root, 0, lst, err)
      call capnp_set_root(msg, root, err)
      call capnp_serialize_bytes(msg, bytes, err)
      call capnp_deserialize_bytes(bytes, rmsg, err)
      got = capnp_root(rmsg, err)
      call check(error, err == CAPNP_OK, 'total-size-zero: void root')
      if (allocated(error)) return
      words = capnp_total_size(got, err)
      call check(error, err == CAPNP_OK .and. words == 1_int64, &
                 'total-size-zero: 9M void list total size is 1 word')
      if (allocated(error)) return
      got = capnp_getp(got, 0, err)
      call check(error, err == CAPNP_ERR_TRAVERSAL, &
                 'total-size-zero: getp on 9M void list still hits traversal limit')
      if (allocated(error)) return
      call capnp_message_free(msg)
      call capnp_message_free(rmsg)
   end subroutine test_total_size_zero_lists

   !> capnp_total_size still charges real object words on every visit, so
   !> pointer aliasing past the traversal budget fails with ERR_TRAVERSAL.
   subroutine test_total_size_alias(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg, rmsg
      type(capnp_ptr_t) :: root, lst, payload, cur, nxt, got
      integer(int8), allocatable :: bytes(:)
      integer(int64) :: words
      integer :: err, j

      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 0, 1, err)
      lst = capnp_new_list(msg, CAPNP_SZ_PTR, 10000_int64, err)
      payload = capnp_new_list(msg, CAPNP_SZ_BYTE, 8000_int64, err)
      do j = 0, 9999
         call capnp_setp(lst, j, payload, err)
         if (err /= CAPNP_OK) exit
      end do
      call capnp_setp(root, 0, lst, err)
      call capnp_set_root(msg, root, err)
      call capnp_serialize_bytes(msg, bytes, err)
      call capnp_deserialize_bytes(bytes, rmsg, err)
      got = capnp_root(rmsg, err)
      call check(error, err == CAPNP_OK, 'total-size-alias: ptr list root')
      if (allocated(error)) return
      words = capnp_total_size(got, err)
      call check(error, err == CAPNP_ERR_TRAVERSAL, &
                 'total-size-alias: aliased ptr list exceeds traversal budget')
      if (allocated(error)) return
      call capnp_message_free(msg)
      call capnp_message_free(rmsg)

      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 0, 2, err)
      cur = root
      do j = 1, 14
         nxt = capnp_new_struct(msg, 0, 2, err)
         call capnp_setp(cur, 0, nxt, err)
         call capnp_setp(cur, 1, nxt, err)
         cur = nxt
      end do
      payload = capnp_new_list(msg, CAPNP_SZ_BYTE, 8000_int64, err)
      call capnp_setp(cur, 0, payload, err)
      call capnp_setp(cur, 1, payload, err)
      call capnp_set_root(msg, root, err)
      call capnp_serialize_bytes(msg, bytes, err)
      call capnp_deserialize_bytes(bytes, rmsg, err)
      got = capnp_root(rmsg, err)
      call check(error, err == CAPNP_OK, 'total-size-alias: diamond root')
      if (allocated(error)) return
      words = capnp_total_size(got, err)
      call check(error, err == CAPNP_ERR_TRAVERSAL, &
                 'total-size-alias: bounded diamond chain exceeds traversal budget')
      if (allocated(error)) return
      call capnp_message_free(msg)
      call capnp_message_free(rmsg)

      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 0, 2, err)
      cur = root
      do j = 1, 39
         nxt = capnp_new_struct(msg, 0, 2, err)
         call capnp_setp(cur, 0, nxt, err)
         call capnp_setp(cur, 1, nxt, err)
         cur = nxt
      end do
      call capnp_set_root(msg, root, err)
      call capnp_serialize_bytes(msg, bytes, err)
      call check(error, size(bytes) == 656, 'total-size-alias: 40-struct chain is 656 bytes')
      if (allocated(error)) return
      call capnp_deserialize_bytes(bytes, rmsg, err)
      got = capnp_root(rmsg, err)
      call check(error, err == CAPNP_OK, 'total-size-alias: 40-struct chain root')
      if (allocated(error)) return
      words = capnp_total_size(got, err)
      call check(error, err == CAPNP_ERR_TRAVERSAL, &
                 'total-size-alias: 40-struct chain exceeds traversal budget')
      if (allocated(error)) return
      call capnp_message_free(msg)
      call capnp_message_free(rmsg)
   end subroutine test_total_size_alias

   !> A 0 byte decode replaces the builder with a size 0 table.
   !> A struct pointer from before that decode must not index the table.
   !> The load returns the caller default. The store returns a bounds error.
   !> The struct bit load returns the caller default, and the struct bit store returns a bounds error.
   !> A 1 element bit list load returns false, and the bit list store returns a bounds error.
   !> A copy of that struct, a word list, a bit list, or a composite list
   !> returns a bounds error.
   subroutine test_empty_deserialize_stale(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_message_t) :: copy_dst
      type(capnp_ptr_t) :: root, bits, copied, byte_list, comp_list, plist, elem
      integer(int8) :: none(0)
      integer :: err
      logical :: on
      character(len=:), allocatable :: text
      call capnp_message_init_builder(msg, err)
      call check(error, err == CAPNP_OK .and. msg%table_slot == 3 .and. &
                 msg%bump_cap == 8192_int64, 'stale: default builder')
      if (allocated(error)) return
      root = capnp_new_struct(msg, 1, 0, err)
      call check(error, err == CAPNP_OK .and. root%seg == 1, 'stale: struct on segment 1')
      if (allocated(error)) return
      call capnp_set_i64(root, 0_int64, 42_int64, err)
      call check(error, err == CAPNP_OK .and. capnp_get_i64(root, 0_int64) == 42_int64 .and. &
                 capnp_get_bool(root, 1_int64), 'stale: live load is 42')
      if (allocated(error)) return
      bits = capnp_new_list(msg, CAPNP_SZ_BIT, 1_int64, err)
      call check(error, err == CAPNP_OK .and. bits%seg == 1, 'stale: bit list on segment 1')
      if (allocated(error)) return
      call capnp_list_set_bool(bits, 0_int64, .true., err)
      call check(error, err == CAPNP_OK, 'stale: live bit store')
      if (allocated(error)) return
      on = capnp_list_get_bool(bits, 0_int64, err)
      call check(error, err == CAPNP_OK .and. on, 'stale: live bit is true')
      if (allocated(error)) return
      call capnp_deserialize_bytes(none, msg, err)
      call check(error, err == CAPNP_OK .and. msg%nsegs == 0 .and. &
                 msg%table_slot == 1 .and. allocated(msg%slot_a) .and. &
                 size(msg%slot_a) == 0, 'stale: empty decode leaves a size 0 table')
      if (allocated(error)) return
      call check(error, capnp_get_i64(root, 0_int64) == 0_int64, 'stale: load is the default')
      if (allocated(error)) return
      call check(error, capnp_get_i64(root, 0_int64, 7_int64) == 7_int64, &
                 'stale: load keeps the caller default')
      if (allocated(error)) return
      call capnp_set_i64(root, 0_int64, 99_int64, err)
      call check(error, err == CAPNP_ERR_BOUNDS, 'stale: store is an error')
      if (allocated(error)) return
      call check(error, capnp_get_i64(root, 0_int64) == 0_int64, &
                 'stale: failed store leaves the default')
      if (allocated(error)) return
      call check(error, .not. capnp_get_bool(root, 1_int64), 'stale: bool load is the default')
      if (allocated(error)) return
      call check(error, capnp_get_bool(root, 1_int64, .true.), &
                 'stale: bool load keeps the caller default')
      if (allocated(error)) return
      call capnp_set_bool(root, 1_int64, .true., err)
      call check(error, err == CAPNP_ERR_BOUNDS, 'stale: bool store is an error')
      if (allocated(error)) return
      on = capnp_list_get_bool(bits, 0_int64, err)
      call check(error, err == CAPNP_OK .and. .not. on, &
                 'stale: bit list load is the default')
      if (allocated(error)) return
      call capnp_list_set_bool(bits, 0_int64, .true., err)
      call check(error, err == CAPNP_ERR_BOUNDS, 'stale: bit list store is an error')
      if (allocated(error)) return
      call capnp_message_init_builder(copy_dst, err)
      call check(error, err == CAPNP_OK, 'stale: copy destination')
      if (allocated(error)) return
      copied = capnp_copy(copy_dst, root, err)
      call check(error, err == CAPNP_ERR_BOUNDS, 'stale: data struct copy is an error')
      if (allocated(error)) return
      call capnp_message_free(copy_dst)
      call capnp_message_free(msg)
      call capnp_message_init_builder(msg, err)
      call check(error, err == CAPNP_OK, 'stale copy: builder')
      if (allocated(error)) return
      root = capnp_new_struct(msg, 1, 1, err)
      call check(error, err == CAPNP_OK .and. root%seg == 1, 'stale copy: struct')
      if (allocated(error)) return
      call capnp_set_i64(root, 0_int64, 42_int64, err)
      byte_list = capnp_new_list(msg, CAPNP_SZ_EIGHT, 1_int64, err)
      call check(error, err == CAPNP_OK .and. byte_list%seg == 1, 'stale copy: word list')
      if (allocated(error)) return
      call capnp_list_set_i64(byte_list, 0_int64, 42_int64, err)
      bits = capnp_new_list(msg, CAPNP_SZ_BIT, 1_int64, err)
      call check(error, err == CAPNP_OK .and. bits%seg == 1, 'stale copy: bit list')
      if (allocated(error)) return
      comp_list = capnp_new_composite_list(msg, 1_int64, 1, 0, err)
      call check(error, err == CAPNP_OK .and. comp_list%seg == 1, &
                 'stale copy: composite')
      if (allocated(error)) return
      call capnp_message_init_builder(copy_dst, err)
      copied = capnp_copy(copy_dst, root, err)
      call check(error, err == CAPNP_OK .and. capnp_get_i64(copied, 0_int64) == 42_int64, &
                 'stale copy: live struct copy is 42')
      if (allocated(error)) return
      call capnp_message_free(copy_dst)
      call capnp_message_init_builder(copy_dst, err)
      copied = capnp_copy(copy_dst, byte_list, err)
      call check(error, err == CAPNP_OK, 'stale copy: live word list copy')
      if (allocated(error)) return
      call check(error, capnp_list_get_i64(copied, 0_int64, err) == 42_int64 .and. &
                 err == CAPNP_OK, 'stale copy: live word list value is 42')
      if (allocated(error)) return
      call capnp_message_free(copy_dst)
      call capnp_deserialize_bytes(none, msg, err)
      call check(error, err == CAPNP_OK .and. msg%nsegs == 0, 'stale copy: empty decode')
      if (allocated(error)) return
      call capnp_message_init_builder(copy_dst, err)
      copied = capnp_copy(copy_dst, root, err)
      call check(error, err == CAPNP_ERR_BOUNDS, 'stale: struct copy is an error')
      if (allocated(error)) return
      call capnp_message_free(copy_dst)
      call capnp_message_init_builder(copy_dst, err)
      copied = capnp_copy(copy_dst, byte_list, err)
      call check(error, err == CAPNP_ERR_BOUNDS, 'stale: word list copy is an error')
      if (allocated(error)) return
      call capnp_message_free(copy_dst)
      call capnp_message_init_builder(copy_dst, err)
      copied = capnp_copy(copy_dst, bits, err)
      call check(error, err == CAPNP_ERR_BOUNDS, 'stale: bit list copy is an error')
      if (allocated(error)) return
      call capnp_message_free(copy_dst)
      call capnp_message_init_builder(copy_dst, err)
      copied = capnp_copy(copy_dst, comp_list, err)
      call check(error, err == CAPNP_ERR_BOUNDS, 'stale: composite copy is an error')
      if (allocated(error)) return
      call capnp_message_free(copy_dst)
      call capnp_message_free(msg)
      call capnp_message_init_builder(msg, err)
      call check(error, err == CAPNP_OK, 'stale ptr: builder')
      if (allocated(error)) return
      root = capnp_new_struct(msg, 0, 1, err)
      call check(error, err == CAPNP_OK .and. root%seg == 1, 'stale ptr: struct')
      if (allocated(error)) return
      call capnp_set_text(root, 0, 'hi', err)
      call check(error, err == CAPNP_OK, 'stale ptr: text store')
      if (allocated(error)) return
      call capnp_message_init_builder(copy_dst, err)
      copied = capnp_copy(copy_dst, root, err)
      call capnp_get_text(copied, 0, text, err)
      call check(error, err == CAPNP_OK .and. text == 'hi', 'stale ptr: live copy is hi')
      if (allocated(error)) return
      call capnp_message_free(copy_dst)
      call capnp_deserialize_bytes(none, msg, err)
      call check(error, err == CAPNP_OK .and. msg%nsegs == 0, 'stale ptr: empty decode')
      if (allocated(error)) return
      call capnp_message_init_builder(copy_dst, err)
      copied = capnp_copy(copy_dst, root, err)
      call check(error, err == CAPNP_ERR_BOUNDS, 'stale: pointer struct copy is an error')
      if (allocated(error)) return
      call capnp_message_free(copy_dst)
      call capnp_message_free(msg)
      call capnp_message_init_builder(msg, err)
      plist = capnp_new_list(msg, CAPNP_SZ_PTR, 1_int64, err)
      call check(error, err == CAPNP_OK .and. plist%seg == 1, 'stale ptr: pointer list')
      if (allocated(error)) return
      call capnp_set_text(plist, 0, 'zz', err)
      call check(error, err == CAPNP_OK, 'stale ptr: pointer list text')
      if (allocated(error)) return
      call capnp_message_init_builder(copy_dst, err)
      copied = capnp_copy(copy_dst, plist, err)
      call capnp_get_text(copied, 0, text, err)
      call check(error, err == CAPNP_OK .and. text == 'zz', 'stale ptr: live pointer list is zz')
      if (allocated(error)) return
      call capnp_message_free(copy_dst)
      call capnp_deserialize_bytes(none, msg, err)
      call capnp_message_init_builder(copy_dst, err)
      copied = capnp_copy(copy_dst, plist, err)
      call check(error, err == CAPNP_ERR_BOUNDS, 'stale: pointer list copy is an error')
      if (allocated(error)) return
      call capnp_message_free(copy_dst)
      call capnp_message_free(msg)
      call capnp_message_init_builder(msg, err)
      comp_list = capnp_new_composite_list(msg, 1_int64, 0, 1, err)
      call check(error, err == CAPNP_OK .and. comp_list%seg == 1, &
                 'stale ptr: pointer composite')
      if (allocated(error)) return
      elem = capnp_list_get_struct(comp_list, 0, err)
      call capnp_set_text(elem, 0, 'yo', err)
      call check(error, err == CAPNP_OK, 'stale ptr: composite text')
      if (allocated(error)) return
      call capnp_message_init_builder(copy_dst, err)
      copied = capnp_copy(copy_dst, comp_list, err)
      elem = capnp_list_get_struct(copied, 0, err)
      call capnp_get_text(elem, 0, text, err)
      call check(error, err == CAPNP_OK .and. text == 'yo', 'stale ptr: live composite is yo')
      if (allocated(error)) return
      call capnp_message_free(copy_dst)
      call capnp_deserialize_bytes(none, msg, err)
      call capnp_message_init_builder(copy_dst, err)
      copied = capnp_copy(copy_dst, comp_list, err)
      call check(error, err == CAPNP_ERR_BOUNDS, 'stale: pointer composite copy is an error')
      call capnp_message_free(copy_dst)
      call capnp_message_free(msg)
   end subroutine test_empty_deserialize_stale

   !> A default builder keeps 2 inline segment slots with nsegs 1.
   !> A handle into segment 2 of the previous message names the second slot.
   subroutine test_reinit_stale_segment(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_message_t) :: copy_dst
      type(capnp_ptr_t) :: first, root, copied
      integer(int8) :: raw(1)
      integer(int64) :: before
      integer :: err
      call capnp_message_init_builder(msg, err, first_words=2_int64)
      first = capnp_new_struct(msg, 1, 0, err)
      root = capnp_new_struct(msg, 2, 1, err)
      call check(error, err == CAPNP_OK .and. first%seg == 1 .and. root%seg == 2 .and. &
                 msg%nsegs == 2, 'reinit: struct on segment 2')
      if (allocated(error)) return
      call capnp_set_i64(root, 0_int64, 42_int64, err)
      call capnp_set_bool(root, 64_int64, .true., err)
      call check(error, err == CAPNP_OK .and. capnp_get_i64(root, 0_int64) == 42_int64 .and. &
                 capnp_get_bool(root, 64_int64), 'reinit: live segment 2 fields')
      if (allocated(error)) return
      call capnp_message_init_builder(msg, err)
      call check(error, err == CAPNP_OK .and. msg%table_slot == 3 .and. msg%nsegs == 1, &
                 'reinit: default builder')
      if (allocated(error)) return
      call check(error, capnp_get_i64(root, 0_int64) == 0_int64 .and. &
                 capnp_get_i64(root, 0_int64, 5_int64) == 5_int64, 'reinit: load is the default')
      if (allocated(error)) return
      call capnp_set_i64(root, 0_int64, 7_int64, err)
      call check(error, err == CAPNP_ERR_BOUNDS, 'reinit: store is an error')
      if (allocated(error)) return
      call check(error, .not. capnp_get_bool(root, 64_int64), 'reinit: bool load is the default')
      if (allocated(error)) return
      call capnp_set_bool(root, 64_int64, .true., err)
      call check(error, err == CAPNP_ERR_BOUNDS, 'reinit: bool store is an error')
      if (allocated(error)) return
      call capnp_set_text(root, 0, 'hi', err)
      call check(error, err == CAPNP_ERR_BOUNDS, 'reinit: pointer store is an error')
      if (allocated(error)) return
      raw(1) = iachar('Q', int8)
      before = msg%bump_len
      call capnp_set_data(root, 0, raw, err)
      call check(error, err == CAPNP_ERR_BOUNDS .and. msg%nsegs == 1 .and. &
                 msg%bump_len == before, 'reinit: data store is an error')
      if (allocated(error)) return
      call capnp_message_init_builder(copy_dst, err)
      copied = capnp_copy(copy_dst, root, err)
      call check(error, err == CAPNP_ERR_BOUNDS, 'reinit: copy is an error')
      call capnp_message_free(copy_dst)
      call capnp_message_free(msg)
   end subroutine test_reinit_stale_segment

   !> msg = msg on a default builder keeps table_slot 3, bump_cap 8192, bump_gen 1, and arena_a.
   !> A decoded reader and a view keep assign_id, the segment object, and the byte pointer.
   subroutine test_default_self_assign(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg, dst, fresh, reader, viewed
      type(capnp_segment_t), pointer :: segs(:)
      type(capnp_ptr_t) :: root, got
      type(c_ptr) :: arena, dst_arena, fresh_arena, raw, seg_at
      integer(int8), allocatable :: bytes(:)
      integer(int8), allocatable, target :: owned(:)
      integer(int8), pointer :: view(:)
      integer(c_intptr_t) :: id, rid
      integer :: err
      call capnp_message_init_builder(msg, err)
      call check(error, err == CAPNP_OK .and. msg%table_slot == 3 .and. &
                 msg%bump_cap == 8192_int64 .and. msg%bump_gen == 1_int64 .and. &
                 msg%assign_id /= 0_c_intptr_t, 'self: default builder')
      if (allocated(error)) return
      root = capnp_new_struct(msg, 1, 0, err)
      if (err /= CAPNP_OK) then
         call check(error, .false., 'self: struct')
         return
      end if
      call capnp_set_i64(root, 0_int64, 42_int64, err)
      call capnp_set_root(msg, root, err)
      call check(error, err == CAPNP_OK, 'self: root')
      if (allocated(error)) return
      arena = c_loc(msg%arena_a)
      id = msg%assign_id
      msg = msg
      got = capnp_root(msg, err)
      call check(error, err == CAPNP_OK .and. msg%table_slot == 3 .and. &
                 msg%bump_cap == 8192_int64 .and. msg%bump_gen == 1_int64 .and. &
                 msg%fix_a(1)%bump_at == 1_int64 .and. bump_fast(msg) .and. &
                 msg%assign_id == id .and. &
                 c_associated(arena, c_loc(msg%arena_a)) .and. &
                 capnp_get_i64(got, 0_int64) == 42_int64, 'self: msg = msg')
      if (allocated(error)) return
      call capnp_message_init_builder(dst, err)
      call check(error, err == CAPNP_OK .and. dst%assign_id /= id, &
                 'self: second builder')
      if (allocated(error)) return
      dst = msg
      got = capnp_root(dst, err)
      call check(error, err == CAPNP_OK .and. &
                 capnp_get_i64(got, 0_int64) == 42_int64 .and. &
                 msg%table_slot == 3 .and. msg%bump_cap == 8192_int64 .and. &
                 c_associated(arena, c_loc(msg%arena_a)) .and. &
                 .not. c_associated(c_loc(dst%arena_a), c_loc(msg%arena_a)), &
                 'self: distinct messages copy')
      if (allocated(error)) return
      root = capnp_new_struct(dst, 1, 0, err)
      call capnp_set_i64(root, 0_int64, 7_int64, err)
      call capnp_set_root(dst, root, err)
      got = capnp_root(dst, err)
      call check(error, err == CAPNP_OK .and. capnp_get_i64(got, 0_int64) == 7_int64, &
                 'self: dst holds 7')
      if (allocated(error)) return
      dst%assign_id = msg%assign_id
      dst_arena = c_loc(dst%arena_a)
      dst = msg
      got = capnp_root(dst, err)
      call check(error, err == CAPNP_OK .and. capnp_get_i64(got, 0_int64) == 42_int64 .and. &
                 .not. c_associated(dst_arena, c_loc(dst%arena_a)) .and. &
                 .not. c_associated(c_loc(dst%arena_a), c_loc(msg%arena_a)), &
                 'self: same id with different bytes still copies')
      if (allocated(error)) return
      got = capnp_root(msg, err)
      call check(error, err == CAPNP_OK .and. capnp_get_i64(got, 0_int64) == 42_int64 .and. &
                 msg%table_slot == 3 .and. msg%bump_cap == 8192_int64, &
                 'self: source stays')
      if (allocated(error)) return
      fresh = msg
      got = capnp_root(fresh, err)
      call check(error, err == CAPNP_OK .and. capnp_get_i64(got, 0_int64) == 42_int64 .and. &
                 allocated(fresh%arena_a) .and. fresh%assign_id /= 0_c_intptr_t .and. &
                 fresh%assign_id /= msg%assign_id, 'self: fresh copy stamped')
      if (allocated(error)) return
      fresh_arena = c_loc(fresh%arena_a)
      fresh = fresh
      got = capnp_root(fresh, err)
      call check(error, err == CAPNP_OK .and. capnp_get_i64(got, 0_int64) == 42_int64 .and. &
                 allocated(fresh%arena_a) .and. &
                 c_associated(fresh_arena, c_loc(fresh%arena_a)), &
                 'self: fresh msg = msg')
      if (allocated(error)) return
      call capnp_serialize_bytes(msg, bytes, err)
      call check(error, err == CAPNP_OK .and. size(bytes) > 0, 'self: frame')
      if (allocated(error)) return
      call capnp_deserialize_bytes(bytes, reader, err)
      got = capnp_root(reader, err)
      rid = reader%assign_id
      call check(error, err == CAPNP_OK .and. capnp_get_i64(got, 0_int64) == 42_int64 .and. &
                 rid /= 0_c_intptr_t .and. rid /= msg%assign_id, &
                 'self: reader stamped')
      if (allocated(error)) return
      call capnp_message_table(reader, segs)
      call check(error, associated(segs), 'self: reader table')
      if (allocated(error)) return
      seg_at = c_loc(segs(1))
      call capnp_seg_view(segs(1), view, reader)
      call check(error, associated(view), 'self: reader bytes')
      if (allocated(error)) return
      raw = c_loc(view(0))
      reader = reader
      got = capnp_root(reader, err)
      call capnp_message_table(reader, segs)
      call capnp_seg_view(segs(1), view, reader)
      call check(error, err == CAPNP_OK .and. capnp_get_i64(got, 0_int64) == 42_int64 .and. &
                 reader%assign_id == rid .and. associated(segs) .and. associated(view) .and. &
                 c_associated(seg_at, c_loc(segs(1))) .and. &
                 c_associated(raw, c_loc(view(0))), 'self: reader msg = msg')
      if (allocated(error)) return
      owned = bytes
      call capnp_deserialize_view(owned, viewed, err)
      got = capnp_root(viewed, err)
      rid = viewed%assign_id
      call check(error, err == CAPNP_OK .and. capnp_get_i64(got, 0_int64) == 42_int64 .and. &
                 rid /= 0_c_intptr_t .and. rid /= reader%assign_id, &
                 'self: view stamped')
      if (allocated(error)) return
      call capnp_message_table(viewed, segs)
      call check(error, associated(segs), 'self: view table')
      if (allocated(error)) return
      seg_at = c_loc(segs(1))
      call capnp_seg_view(segs(1), view, viewed)
      call check(error, associated(view), 'self: view bytes')
      if (allocated(error)) return
      raw = c_loc(view(0))
      viewed = viewed
      got = capnp_root(viewed, err)
      call capnp_message_table(viewed, segs)
      call capnp_seg_view(segs(1), view, viewed)
      call check(error, err == CAPNP_OK .and. capnp_get_i64(got, 0_int64) == 42_int64 .and. &
                 viewed%assign_id == rid .and. associated(segs) .and. associated(view) .and. &
                 c_associated(seg_at, c_loc(segs(1))) .and. &
                 c_associated(raw, c_loc(view(0))), 'self: view msg = msg')
      call capnp_message_free(msg)
      call capnp_message_free(dst)
      call capnp_message_free(fresh)
      call capnp_message_free(reader)
      call capnp_message_free(viewed)
   end subroutine test_default_self_assign

   subroutine test_clear_assign_id(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: src, multi, fast, slow
      type(capnp_message_t), target :: packed_r, zero_r, multi_r, refill
      type(capnp_message_t), target :: file_r, unit_r, punit_r, arr(1)
      type(capnp_message_t), target :: empty, trunc_r, short_r, missing, pkempty
      integer(int8), allocatable :: bytes(:), packed(:)
      integer(int8) :: none(0), zframe(0:7), tframe(0:7), sframe(0:3)
      integer(c_intptr_t) :: id
      integer :: err, unit
      character(len=:), allocatable :: path, ppath, misspath
      path = wire_dir()//'/clear-assign.bin'
      ppath = wire_dir()//'/clear-assign.pk'
      misspath = wire_dir()//'/clear-assign-missing.bin'
      call capnp_message_init_builder(src, err)
      if (err /= CAPNP_OK) then
         call check(error, .false., 'clear: source')
         return
      end if
      call put_clear_i64(src, err)
      call capnp_serialize_bytes(src, bytes, err)
      call check(error, err == CAPNP_OK .and. size(bytes) > 0, 'clear: frame')
      if (allocated(error)) return
      call capnp_serialize_packed_bytes(src, packed, err)
      call check(error, err == CAPNP_OK .and. size(packed) > 0, 'clear: packed frame')
      if (allocated(error)) return
      call capnp_deserialize_packed_bytes(packed, packed_r, err)
      call keep_clear(error, 'clear: packed', packed_r, err, .true.)
      if (allocated(error)) return
      call capnp_deserialize_bytes(none, empty, err)
      id = empty%assign_id
      call check(error, err == CAPNP_OK .and. id /= 0_c_intptr_t .and. &
                 empty%nsegs == 0 .and. empty%table_slot == 1 .and. &
                 allocated(empty%slot_a) .and. size(empty%slot_a) == 0, &
                 'clear: empty stamped')
      if (allocated(error)) return
      empty = empty
      call check(error, empty%assign_id == id .and. empty%nsegs == 0 .and. &
                 empty%table_slot == 1 .and. allocated(empty%slot_a) .and. &
                 size(empty%slot_a) == 0, 'clear: empty msg = msg')
      if (allocated(error)) return
      zframe = 0_int8
      call capnp_deserialize_bytes(zframe, zero_r, err)
      call keep_clear(error, 'clear: zero segment', zero_r, err, .false.)
      if (allocated(error)) return
      tframe = 0_int8
      tframe(4) = 2_int8
      call capnp_deserialize_bytes(tframe, trunc_r, err)
      call check(error, err == CAPNP_ERR_FRAMING .and. &
                 trunc_r%assign_id /= 0_c_intptr_t .and. trunc_r%nsegs == 0 .and. &
                 .not. allocated(trunc_r%slot_a), 'clear: truncated body')
      if (allocated(error)) return
      sframe = 0_int8
      call capnp_deserialize_bytes(sframe, short_r, err)
      call check(error, err == CAPNP_ERR_FRAMING .and. &
                 short_r%assign_id /= 0_c_intptr_t .and. short_r%nsegs == 0 .and. &
                 short_r%table_slot == 0, 'clear: short header')
      if (allocated(error)) return
      call capnp_deserialize_packed_bytes(none, pkempty, err)
      call check(error, err == CAPNP_ERR_FRAMING .and. &
                 pkempty%assign_id /= 0_c_intptr_t .and. pkempty%nsegs == 0, &
                 'clear: empty packed')
      if (allocated(error)) return
      call capnp_message_init_builder(multi, err, first_words=1_int64)
      if (err /= CAPNP_OK) then
         call check(error, .false., 'clear: multi init')
         return
      end if
      call put_clear_i64(multi, err)
      call check(error, err == CAPNP_OK .and. multi%nsegs >= 2 .and. &
                 multi%assign_id /= 0_c_intptr_t, 'clear: multi builder')
      if (allocated(error)) return
      call capnp_serialize_bytes(multi, bytes, err)
      call capnp_deserialize_bytes(bytes, multi_r, err)
      call check(error, err == CAPNP_OK .and. multi_r%nsegs >= 2, 'clear: multi reader')
      if (allocated(error)) return
      call keep_clear(error, 'clear: multi', multi_r, err, .true.)
      if (allocated(error)) return
      id = multi%assign_id
      call capnp_message_free(multi)
      call check(error, multi%assign_id == id .and. multi%nsegs == 0, &
                 'clear: slow free')
      if (allocated(error)) return
      multi = multi
      call check(error, multi%assign_id == id .and. multi%nsegs == 0, &
                 'clear: slow free msg = msg')
      if (allocated(error)) return
      call capnp_message_init_builder(fast, err)
      id = fast%assign_id
      call check(error, err == CAPNP_OK .and. id /= 0_c_intptr_t .and. &
                 fast%table_slot == 3, 'clear: fast builder')
      if (allocated(error)) return
      call capnp_message_free(fast)
      call check(error, fast%assign_id == id .and. fast%nsegs == 0 .and. &
                 fast%table_slot == 0, 'clear: fast free')
      if (allocated(error)) return
      fast = fast
      call check(error, fast%assign_id == id .and. fast%nsegs == 0, &
                 'clear: fast free msg = msg')
      if (allocated(error)) return
      call capnp_message_init_builder(slow, err, first_words=4_int64)
      call put_clear_i64(slow, err)
      id = slow%assign_id
      call check(error, err == CAPNP_OK .and. id /= 0_c_intptr_t .and. &
                 slow%nsegs == 1 .and. slow%table_slot /= 3, 'clear: options builder')
      if (allocated(error)) return
      call capnp_message_free(slow)
      call check(error, slow%assign_id == id .and. slow%nsegs == 0, &
                 'clear: options free')
      if (allocated(error)) return
      call capnp_deserialize_bytes(bytes, refill, err)
      call capnp_deserialize_bytes(bytes, refill, err)
      call keep_clear(error, 'clear: refill', refill, err, .true.)
      if (allocated(error)) return
      call capnp_deserialize_bytes(bytes, arr(1), err)
      call keep_clear(error, 'clear: array', arr(1), err, .true.)
      if (allocated(error)) return
      call capnp_read_message(misspath, missing, err)
      call check(error, err == CAPNP_ERR_IO .and. missing%assign_id /= 0_c_intptr_t .and. &
                 missing%nsegs == 0, 'clear: missing file')
      if (allocated(error)) return
      call capnp_write_message(path, src, err)
      call check(error, err == CAPNP_OK, 'clear: write')
      if (allocated(error)) return
      call capnp_read_message(path, file_r, err)
      call keep_clear(error, 'clear: file', file_r, err, .true.)
      if (allocated(error)) return
      open (newunit=unit, file=path, access='stream', form='unformatted', status='old')
      call capnp_read_message_unit(unit, unit_r, err)
      close (unit)
      call keep_clear(error, 'clear: unit', unit_r, err, .true.)
      if (allocated(error)) return
      call capnp_write_file(ppath, packed, err)
      call check(error, err == CAPNP_OK, 'clear: write packed')
      if (allocated(error)) return
      open (newunit=unit, file=ppath, access='stream', form='unformatted', status='old')
      call capnp_read_message_packed_unit(unit, punit_r, err)
      close (unit)
      call keep_clear(error, 'clear: packed unit', punit_r, err, .true.)
      call capnp_message_free(src)
      call capnp_message_free(multi)
      call capnp_message_free(fast)
      call capnp_message_free(slow)
      call capnp_message_free(packed_r)
      call capnp_message_free(zero_r)
      call capnp_message_free(multi_r)
      call capnp_message_free(refill)
      call capnp_message_free(file_r)
      call capnp_message_free(unit_r)
      call capnp_message_free(punit_r)
      call capnp_message_free(arr(1))
      call capnp_message_free(empty)
      call capnp_message_free(trunc_r)
      call capnp_message_free(short_r)
      call capnp_message_free(missing)
      call capnp_message_free(pkempty)
   end subroutine test_clear_assign_id

   !> A parent copy shares assign_id. Two views of equal length then
   !> differ only in the caller buffer they address.
   subroutine test_parent_view_assign(error)
      type(error_type), allocatable, intent(out) :: error
      type :: holder_t
         type(capnp_message_t) :: m
      end type holder_t
      type(holder_t), target :: h1, h2
      type(capnp_message_t), target :: b
      type(capnp_ptr_t) :: r
      integer(int8), allocatable :: frame(:)
      integer(int8), allocatable, target :: buf42(:), buf7(:)
      integer :: err
      call capnp_message_init_builder(b, err)
      r = capnp_new_struct(b, 1, 0, err)
      call capnp_set_i64(r, 0_int64, 42_int64, err)
      call capnp_set_root(b, r, err)
      call capnp_serialize_bytes(b, frame, err)
      buf42 = frame
      call capnp_message_init_builder(b, err)
      r = capnp_new_struct(b, 1, 0, err)
      call capnp_set_i64(r, 0_int64, 7_int64, err)
      call capnp_set_root(b, r, err)
      call capnp_serialize_bytes(b, frame, err)
      buf7 = frame
      call check(error, err == CAPNP_OK .and. size(buf42) == size(buf7), 'view assign: frames')
      if (allocated(error)) return
      call capnp_deserialize_view(buf42, h1%m, err)
      h2 = h1
      call capnp_deserialize_view(buf7, h2%m, err)
      call check(error, err == CAPNP_OK .and. h1%m%assign_id == h2%m%assign_id, &
                 'view assign: parent copy shares the id')
      if (allocated(error)) return
      h1%m = h2%m
      r = capnp_root(h1%m, err)
      call check(error, err == CAPNP_OK .and. capnp_get_i64(r, 0_int64) == 7_int64, &
                 'view assign: destination views the source buffer')
      if (allocated(error)) return
      r = capnp_root(h2%m, err)
      call check(error, err == CAPNP_OK .and. capnp_get_i64(r, 0_int64) == 7_int64, &
                 'view assign: source stays')
      call capnp_message_free(h1%m)
      call capnp_message_free(h2%m)
      call capnp_message_free(b)
   end subroutine test_parent_view_assign

   subroutine put_clear_i64(msg, err)
      type(capnp_message_t), intent(inout), target :: msg
      integer, intent(out) :: err
      type(capnp_ptr_t) :: root
      root = capnp_new_struct(msg, 1, 0, err)
      if (err /= CAPNP_OK) return
      call capnp_set_i64(root, 0_int64, 42_int64, err)
      if (err /= CAPNP_OK) return
      call capnp_set_root(msg, root, err)
   end subroutine put_clear_i64

   subroutine keep_clear(error, tag, msg, err, want42)
      type(error_type), allocatable, intent(out) :: error
      character(len=*), intent(in) :: tag
      type(capnp_message_t), intent(inout), target :: msg
      integer, intent(in) :: err
      logical, intent(in) :: want42
      type(capnp_segment_t), pointer :: segs(:)
      integer(int8), pointer :: view(:)
      type(capnp_ptr_t) :: got
      type(c_ptr) :: seg_at, seg2, raw
      integer(c_intptr_t) :: id
      integer :: err2, nsegs
      logical :: has, has2, raw_has
      id = msg%assign_id
      nsegs = msg%nsegs
      has = .false.
      has2 = .false.
      raw_has = .false.
      call check(error, err == CAPNP_OK .and. id /= 0_c_intptr_t, tag // ' stamped')
      if (allocated(error)) return
      call capnp_message_table(msg, segs)
      if (associated(segs)) then
         if (size(segs) >= 1) then
            has = .true.
            seg_at = c_loc(segs(1))
            call capnp_seg_view(segs(1), view, msg)
            if (associated(view)) then
               raw_has = .true.
               raw = c_loc(view(0))
            end if
         end if
         if (size(segs) >= 2) then
            has2 = .true.
            seg2 = c_loc(segs(2))
         end if
      end if
      msg = msg
      got = capnp_root(msg, err2)
      call capnp_message_table(msg, segs)
      call check(error, msg%assign_id == id .and. msg%nsegs == nsegs, tag // ' id')
      if (allocated(error)) return
      if (has) then
         call check(error, associated(segs) .and. c_associated(seg_at, c_loc(segs(1))), &
                    tag // ' segment')
         if (allocated(error)) return
         if (raw_has) then
            call capnp_seg_view(segs(1), view, msg)
            call check(error, associated(view) .and. c_associated(raw, c_loc(view(0))), &
                       tag // ' bytes')
            if (allocated(error)) return
         end if
      end if
      if (has2) then
         call check(error, associated(segs) .and. size(segs) >= 2 .and. &
                    c_associated(seg2, c_loc(segs(2))), tag // ' segment 2')
         if (allocated(error)) return
      end if
      if (want42) then
         call check(error, err2 == CAPNP_OK .and. capnp_get_i64(got, 0_int64) == 42_int64, &
                    tag // ' value')
      end if
   end subroutine keep_clear

   subroutine test_reinit_stale_stores(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg, fresh, live
      type(capnp_dyn_schema_t) :: schema
      type(capnp_ptr_t) :: fill, host, plist, ilist, blist, comp, obj, built
      type(capnp_ptr_t) :: field_t, elem
      character(len=2), target :: texts(2)
      integer(int32), target :: ivals(0:1)
      integer(int64) :: nums(2), bump
      logical :: bits(0:7)
      integer(int8), allocatable :: stale_bytes(:), fresh_bytes(:), schema_bytes(:)
      integer(int8) :: raw(1)
      integer :: err, nsegs, sink_idx
      call capnp_message_init_builder(msg, err, first_words=2_int64)
      fill = capnp_new_struct(msg, 1, 0, err)
      host = capnp_new_struct(msg, 1, 1, err)
      plist = capnp_new_list(msg, CAPNP_SZ_PTR, 2_int64, err)
      ilist = capnp_new_list(msg, CAPNP_SZ_FOUR, 2_int64, err)
      blist = capnp_new_list(msg, CAPNP_SZ_BIT, 8_int64, err)
      comp = capnp_new_composite_list(msg, 2_int64, 1, 0, err)
      call check(error, err == CAPNP_OK .and. host%seg > 1 .and. plist%seg > 1 .and. &
                 ilist%seg > 1 .and. blist%seg > 1 .and. comp%seg > 1 .and. &
                 msg%nsegs > 1, 'stale stores: segment 2')
      if (allocated(error)) return
      call capnp_message_init_builder(msg, err)
      call check(error, err == CAPNP_OK .and. msg%nsegs == 1, 'stale stores: reinit')
      if (allocated(error)) return
      bump = msg%bump_len
      nsegs = msg%nsegs
      texts(1) = 'ab'
      texts(2) = 'cd'
      nums(1) = 3_int64
      nums(2) = 4_int64
      ivals(0) = 3_int32
      ivals(1) = 4_int32
      bits = .false.
      call capnp_set_text(host, 0, 'hi', err)
      call hold_store(error, err, msg, nsegs, bump, 'stale stores: text')
      if (allocated(error)) return
      raw(1) = iachar('Q', int8)
      call capnp_set_data(host, 0, raw, err)
      call hold_store(error, err, msg, nsegs, bump, 'stale stores: data')
      if (allocated(error)) return
      obj = capnp_codec_new_struct(host, 1, 0, err)
      call hold_store(error, err, msg, nsegs, bump, 'stale stores: codec struct')
      if (allocated(error)) return
      call capnp_read_file('test/fixtures/kitchen.cgr.bin', schema_bytes, err)
      call check(error, err == CAPNP_OK, 'stale stores: schema')
      if (allocated(error)) return
      call capnp_dyn_load(schema, schema_bytes, err)
      sink_idx = capnp_dyn_find(schema, 'Sink', err)
      field_t = capnp_dyn_field_schema(schema, sink_idx, 'scores', err)
      elem = type_list_element(field_t, err)
      call check(error, err == CAPNP_OK, 'stale stores: scores element')
      if (allocated(error)) return
      obj = capnp_codec_alloc_list(host, elem, 2, schema, err)
      call capnp_dyn_free(schema)
      call hold_store(error, err, msg, nsegs, bump, 'stale stores: codec list')
      if (allocated(error)) return
      call capnp_list_set_text(plist, 0, 'hi', err)
      call hold_store(error, err, msg, nsegs, bump, 'stale stores: list text')
      if (allocated(error)) return
      call capnp_list_set_texts(plist, texts, err)
      call hold_store(error, err, msg, nsegs, bump, 'stale stores: texts')
      if (allocated(error)) return
      call capnp_list_set_text_dec(plist, 0, 'n', 7_int64, 2, 'x', err)
      call hold_store(error, err, msg, nsegs, bump, 'stale stores: text dec')
      if (allocated(error)) return
      call capnp_list_set_text_decs(plist, 'n', nums, 2, 'x', err)
      call hold_store(error, err, msg, nsegs, bump, 'stale stores: text decs')
      if (allocated(error)) return
      call capnp_list_set_struct_i32(comp, 0_int64, ivals, err)
      call hold_store(error, err, msg, nsegs, bump, 'stale stores: struct i32')
      if (allocated(error)) return
      call capnp_list_set_slice_i32(ilist, 0_int64, 2_int64, ivals, err)
      call hold_store(error, err, msg, nsegs, bump, 'stale stores: slice i32')
      if (allocated(error)) return
      call capnp_list_set_items_i32(ilist, ivals, err)
      call hold_store(error, err, msg, nsegs, bump, 'stale stores: items i32')
      if (allocated(error)) return
      call capnp_list_set_all_i32(ilist, ivals, err)
      call hold_store(error, err, msg, nsegs, bump, 'stale stores: all i32')
      if (allocated(error)) return
      call capnp_list_set_slice_bool(blist, 0_int64, 8_int64, bits, err)
      call hold_store(error, err, msg, nsegs, bump, 'stale stores: slice bool')
      if (allocated(error)) return
      call capnp_list_set_items_bool(blist, bits, err)
      call hold_store(error, err, msg, nsegs, bump, 'stale stores: items bool')
      if (allocated(error)) return
      obj = capnp_ptr_t()
      obj%msg => msg
      obj%live_gen = msg%live_gen
      call capnp_upgrade(host, 0, obj, 1, 0, err)
      call check(error, err == CAPNP_ERR_SEGMENT .and. msg%nsegs == nsegs .and. &
                 msg%bump_len == bump, 'stale stores: upgrade')
      if (allocated(error)) return
      call capnp_upgrade(host, -1, host, 2, 0, err)
      call check(error, err == CAPNP_ERR_BOUNDS .and. msg%nsegs == nsegs .and. &
                 msg%bump_len == bump, 'stale stores: upgrade struct -1')
      if (allocated(error)) return
      call capnp_upgrade(ilist, -1, ilist, 1, 0, err, as_list=.true.)
      call check(error, err == CAPNP_ERR_BOUNDS .and. msg%nsegs == nsegs .and. &
                 msg%bump_len == bump, 'stale stores: upgrade list -1')
      if (allocated(error)) return
      built = capnp_new_struct(msg, 1, 0, err)
      call capnp_set_bool(built, 0_int64, .true., err)
      call capnp_set_root(msg, built, err)
      call capnp_serialize_bytes(msg, stale_bytes, err)
      call capnp_message_init_builder(fresh, err)
      built = capnp_new_struct(fresh, 1, 0, err)
      call capnp_set_bool(built, 0_int64, .true., err)
      call capnp_set_root(fresh, built, err)
      call capnp_serialize_bytes(fresh, fresh_bytes, err)
      call check(error, err == CAPNP_OK .and. size(stale_bytes) == size(fresh_bytes) .and. &
                 all(stale_bytes == fresh_bytes), 'stale stores: later struct matches')
      if (allocated(error)) return
      call capnp_message_init_builder(live, err)
      plist = capnp_new_list(live, CAPNP_SZ_PTR, 2_int64, err)
      call capnp_list_set_texts(plist, texts, err)
      call check(error, err == CAPNP_OK, 'stale stores: live texts')
      call capnp_message_free(msg)
      call capnp_message_free(fresh)
      call capnp_message_free(live)
   end subroutine test_reinit_stale_stores

   !> A handle whose bytes sit past a truncated segment 1 is not live.
   !> Stores, copies, and upgrades return before the builder grows.
   !> An empty composite list on a dropped segment is the same.
   subroutine test_reinit_trunc_segment(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg, fresh
      type(capnp_ptr_t) :: host, second, built, copied
      integer(int8) :: raw(1)
      integer(int8), allocatable :: stale_bytes(:), fresh_bytes(:)
      integer(int64) :: bump
      integer :: err, nsegs
      raw(1) = iachar('Q', int8)
      call capnp_message_init_builder(msg, err)
      host = capnp_new_struct(msg, 1, 1, err)
      call check(error, err == CAPNP_OK .and. host%seg == 1, 'trunc: setup')
      if (allocated(error)) return
      call capnp_message_init_builder(msg, err)
      call check(error, err == CAPNP_OK .and. msg%nsegs == 1, 'trunc: reinit')
      if (allocated(error)) return
      bump = msg%bump_len
      nsegs = msg%nsegs
      call capnp_seg_live(host, err)
      call hold_store(error, err, msg, nsegs, bump, 'trunc: seg live')
      if (allocated(error)) return
      call capnp_set_data(host, 0, raw, err)
      call hold_store(error, err, msg, nsegs, bump, 'trunc: set data')
      if (allocated(error)) return
      call capnp_set_text(host, 0, 'hi', err)
      call hold_store(error, err, msg, nsegs, bump, 'trunc: set text')
      if (allocated(error)) return
      copied = capnp_copy(msg, host, err)
      call hold_store(error, err, msg, nsegs, bump, 'trunc: copy')
      if (allocated(error)) return
      call capnp_upgrade(host, -1, host, 2, 0, err)
      call hold_store(error, err, msg, nsegs, bump, 'trunc: upgrade')
      if (allocated(error)) return
      call capnp_message_free(msg)
      call capnp_message_init_builder(msg, err)
      host = capnp_new_struct(msg, 2, 0, err)
      call capnp_message_init_builder(msg, err)
      bump = msg%bump_len
      nsegs = msg%nsegs
      call capnp_upgrade(host, -1, host, 2, 0, err)
      call hold_store(error, err, msg, nsegs, bump, 'trunc: upgrade already wide')
      if (allocated(error)) return
      built = capnp_new_struct(msg, 1, 0, err)
      call capnp_set_bool(built, 0_int64, .true., err)
      call capnp_set_root(msg, built, err)
      call capnp_serialize_bytes(msg, stale_bytes, err)
      call capnp_message_init_builder(fresh, err)
      built = capnp_new_struct(fresh, 1, 0, err)
      call capnp_set_bool(built, 0_int64, .true., err)
      call capnp_set_root(fresh, built, err)
      call capnp_serialize_bytes(fresh, fresh_bytes, err)
      call check(error, err == CAPNP_OK .and. allocated(stale_bytes) .and. &
                 allocated(fresh_bytes) .and. size(stale_bytes) == size(fresh_bytes) .and. &
                 all(stale_bytes == fresh_bytes), 'trunc: later struct matches fresh')
      if (allocated(error)) return
      call capnp_message_free(msg)
      call capnp_message_free(fresh)
      call capnp_message_init_builder(msg, err, first_words=2_int64)
      host = capnp_new_struct(msg, 1, 0, err)
      second = capnp_new_composite_list(msg, 0_int64, 2, 1, err)
      call check(error, err == CAPNP_OK .and. second%seg > 1, 'trunc: empty composite seg')
      if (allocated(error)) return
      call capnp_message_init_builder(msg, err)
      bump = msg%bump_len
      nsegs = msg%nsegs
      copied = capnp_copy(msg, second, err)
      call hold_store(error, err, msg, nsegs, bump, 'trunc: copy empty composite')
      call capnp_message_free(msg)
   end subroutine test_reinit_trunc_segment

   !> Reinit truncates segment 1, then the next struct is allocated at the
   !> old offset. The old handle stays stale. The new handle is live.
   subroutine test_reinit_reuse_offset(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: old, fresh, copied, unread, ilist, plist, q, nil
      type(capnp_dyn_schema_t) :: schema
      type(message_t) :: old_msg, live_msg, made
      type(payload_t) :: old_pay, live_pay
      type(exception_t) :: old_exc, live_exc
      integer(int8) :: raw(1)
      integer(int8), allocatable :: schema_bytes(:)
      integer(int32), target :: ivals(0:3)
      integer(int64) :: bump, old_off
      character(len=2), target :: texts(2)
      integer :: err, nsegs, sink_idx
      raw(1) = iachar('Q', int8)
      call capnp_message_init_builder(msg, err)
      old = capnp_new_struct(msg, 1, 1, err)
      call check(error, err == CAPNP_OK, 'reuse: first struct')
      if (allocated(error)) return
      old_off = old%off
      call capnp_seg_live(old, err)
      call check(error, err == CAPNP_OK, 'reuse: first handle is live')
      if (allocated(error)) return
      call capnp_message_init_builder(msg, err)
      fresh = capnp_new_struct(msg, 1, 1, err)
      call check(error, err == CAPNP_OK .and. fresh%off == old_off, &
                 'reuse: new struct takes the old offset')
      if (allocated(error)) return
      bump = msg%bump_len
      nsegs = msg%nsegs
      call capnp_seg_live(old, err)
      call hold_store(error, err, msg, nsegs, bump, 'reuse: old handle')
      if (allocated(error)) return
      call capnp_set_data(old, 0, raw, err)
      call hold_store(error, err, msg, nsegs, bump, 'reuse: old set data')
      if (allocated(error)) return
      call capnp_set_text(old, 0, 'hi', err)
      call hold_store(error, err, msg, nsegs, bump, 'reuse: old set text')
      if (allocated(error)) return
      copied = capnp_copy(msg, old, err)
      call hold_store(error, err, msg, nsegs, bump, 'reuse: old copy')
      if (allocated(error)) return
      call capnp_setp(old, 0, fresh, err)
      call hold_store(error, err, msg, nsegs, bump, 'reuse: old setp')
      if (allocated(error)) return
      copied = capnp_ptr_t()
      copied%msg => msg
      call capnp_upgrade(old, 0, copied, 1, 0, err)
      call hold_store(error, err, msg, nsegs, bump, 'reuse: old upgrade slot')
      if (allocated(error)) return
      call capnp_set_root(msg, old, err)
      call hold_store(error, err, msg, nsegs, bump, 'reuse: old set root')
      if (allocated(error)) return
      unread = capnp_ptr_t()
      unread%msg => msg
      unread%live_gen = old%live_gen
      unread%seg = old%seg
      unread%off = old%off
      unread%esize = -2
      call capnp_set_i32(unread, 0_int64, 1_int32, err)
      call hold_store(error, err, msg, nsegs, bump, 'reuse: unread set')
      if (allocated(error)) return
      unread%seg = nsegs + 1
      copied = capnp_ptr_t()
      copied%msg => msg
      call capnp_upgrade(unread, 0, copied, 1, 0, err)
      call check(error, err == CAPNP_ERR_SEGMENT .and. msg%nsegs == nsegs .and. &
                 msg%bump_len == bump, 'reuse: unread dropped upgrade')
      if (allocated(error)) return
      call capnp_seg_live(fresh, err)
      call check(error, err == CAPNP_OK .and. msg%bump_len == bump, &
                 'reuse: new handle is live')
      if (allocated(error)) return
      call capnp_set_bool(fresh, 0_int64, .true., err)
      call check(error, err == CAPNP_OK .and. msg%nsegs == nsegs, &
                 'reuse: new handle stores')
      if (allocated(error)) return
      nil = capnp_ptr_t()
      call capnp_set_root(msg, nil, err)
      call check(error, err == CAPNP_OK .and. msg%bump_len == bump, &
                 'reuse: null root has no message')
      if (allocated(error)) return
      call capnp_message_free(msg)

      call capnp_message_init_builder(msg, err)
      ilist = capnp_new_list(msg, CAPNP_SZ_FOUR, 4_int64, err)
      call check(error, err == CAPNP_OK, 'reuse bulk: i32 list')
      if (allocated(error)) return
      old_off = ilist%off
      call capnp_message_init_builder(msg, err)
      fresh = capnp_new_list(msg, CAPNP_SZ_FOUR, 4_int64, err)
      call check(error, err == CAPNP_OK .and. fresh%off == old_off, &
                 'reuse bulk: i32 offset')
      if (allocated(error)) return
      bump = msg%bump_len
      nsegs = msg%nsegs
      ivals = [9_int32, 8_int32, 7_int32, 6_int32]
      call capnp_list_set_items_i32(ilist, ivals, err)
      call hold_store(error, err, msg, nsegs, bump, 'reuse bulk: i32 items')
      if (allocated(error)) return
      call capnp_list_set_items_i32(fresh, ivals, err)
      call check(error, err == CAPNP_OK .and. msg%bump_len == bump, &
                 'reuse bulk: live i32 items')
      if (allocated(error)) return
      call capnp_message_free(msg)

      call capnp_message_init_builder(msg, err)
      plist = capnp_new_list(msg, CAPNP_SZ_PTR, 2_int64, err)
      call check(error, err == CAPNP_OK, 'reuse bulk: pointer list')
      if (allocated(error)) return
      old_off = plist%off
      call capnp_message_init_builder(msg, err)
      fresh = capnp_new_list(msg, CAPNP_SZ_PTR, 2_int64, err)
      call check(error, err == CAPNP_OK .and. fresh%off == old_off, &
                 'reuse bulk: pointer offset')
      if (allocated(error)) return
      bump = msg%bump_len
      nsegs = msg%nsegs
      texts(1) = 'ab'
      texts(2) = 'cd'
      call capnp_list_set_texts(plist, texts, err)
      call hold_store(error, err, msg, nsegs, bump, 'reuse bulk: texts')
      if (allocated(error)) return
      call capnp_list_set_texts(fresh, texts, err)
      call check(error, err == CAPNP_OK .and. msg%bump_len > bump, &
                 'reuse bulk: live texts grow')
      if (allocated(error)) return
      call capnp_message_free(msg)

      call capnp_message_init_builder(msg, err)
      old_msg = message_new(msg, err)
      call check(error, err == CAPNP_OK, 'reuse rpc: message')
      if (allocated(error)) return
      old_off = old_msg%p%off
      call capnp_message_init_builder(msg, err)
      live_msg = message_new(msg, err)
      call check(error, err == CAPNP_OK .and. live_msg%p%off == old_off, &
                 'reuse rpc: message offset')
      if (allocated(error)) return
      bump = msg%bump_len
      nsegs = msg%nsegs
      made = message_unimplemented_init(old_msg, err)
      call hold_store(error, err, msg, nsegs, bump, 'reuse rpc: unimplemented init')
      if (allocated(error)) return
      made = message_unimplemented_init(live_msg, err)
      call check(error, err == CAPNP_OK .and. msg%bump_len > bump, &
                 'reuse rpc: live unimplemented init')
      if (allocated(error)) return
      call capnp_message_free(msg)

      call capnp_message_init_builder(msg, err)
      old_pay = payload_new(msg, err)
      call check(error, err == CAPNP_OK, 'reuse rpc: payload')
      if (allocated(error)) return
      old_off = old_pay%p%off
      call capnp_message_init_builder(msg, err)
      live_pay = payload_new(msg, err)
      call check(error, err == CAPNP_OK .and. live_pay%p%off == old_off, &
                 'reuse rpc: payload offset')
      if (allocated(error)) return
      bump = msg%bump_len
      nsegs = msg%nsegs
      call payload_content_set(old_pay, nil, err)
      call hold_store(error, err, msg, nsegs, bump, 'reuse rpc: payload set')
      if (allocated(error)) return
      call payload_content_set(live_pay, nil, err)
      call check(error, err == CAPNP_OK .and. msg%bump_len == bump, &
                 'reuse rpc: live null payload')
      if (allocated(error)) return
      call capnp_message_free(msg)

      call capnp_message_init_builder(msg, err)
      old_exc = exception_new(msg, err)
      call check(error, err == CAPNP_OK, 'reuse rpc: exception')
      if (allocated(error)) return
      old_off = old_exc%p%off
      call capnp_message_init_builder(msg, err)
      live_exc = exception_new(msg, err)
      call check(error, err == CAPNP_OK .and. live_exc%p%off == old_off, &
                 'reuse rpc: exception offset')
      if (allocated(error)) return
      bump = msg%bump_len
      nsegs = msg%nsegs
      call exception_reason_set(old_exc, 'no', err)
      call hold_store(error, err, msg, nsegs, bump, 'reuse rpc: exception text')
      if (allocated(error)) return
      call exception_reason_set(live_exc, 'ok', err)
      call check(error, err == CAPNP_OK .and. msg%bump_len > bump, &
                 'reuse rpc: live exception text')
      if (allocated(error)) return
      call capnp_message_free(msg)

      call capnp_read_file('test/fixtures/kitchen.cgr.bin', schema_bytes, err)
      call check(error, err == CAPNP_OK, 'reuse dyn: schema')
      if (allocated(error)) return
      call capnp_dyn_load(schema, schema_bytes, err)
      sink_idx = capnp_dyn_find(schema, 'Sink', err)
      call check(error, err == CAPNP_OK .and. sink_idx > 0, 'reuse dyn: sink')
      if (allocated(error)) return
      call capnp_message_init_builder(msg, err)
      old = capnp_dyn_new_root(schema, sink_idx, msg, err)
      call check(error, err == CAPNP_OK, 'reuse dyn: root')
      if (allocated(error)) return
      old_off = old%off
      call capnp_message_init_builder(msg, err)
      fresh = capnp_dyn_new_root(schema, sink_idx, msg, err)
      call check(error, err == CAPNP_OK .and. fresh%off == old_off, 'reuse dyn: offset')
      if (allocated(error)) return
      bump = msg%bump_len
      nsegs = msg%nsegs
      call capnp_dyn_set_bool(schema, sink_idx, old, 'flag', .false., err)
      call hold_store(error, err, msg, nsegs, bump, 'reuse dyn: bool')
      if (allocated(error)) return
      q = capnp_dyn_init_struct(schema, sink_idx, old, 'origin', err)
      call hold_store(error, err, msg, nsegs, bump, 'reuse dyn: init struct')
      if (allocated(error)) return
      q = capnp_dyn_init_list(schema, sink_idx, old, 'tags', 1_int64, err)
      call hold_store(error, err, msg, nsegs, bump, 'reuse dyn: init list')
      if (allocated(error)) return
      call capnp_dyn_setp(schema, sink_idx, old, 'stuff', nil, err)
      call hold_store(error, err, msg, nsegs, bump, 'reuse dyn: setp')
      if (allocated(error)) return
      call capnp_dyn_set_bool(schema, sink_idx, fresh, 'flag', .false., err)
      call check(error, err == CAPNP_OK .and. msg%bump_len == bump, &
                 'reuse dyn: live bool')
      if (allocated(error)) return
      call capnp_dyn_setp(schema, sink_idx, fresh, 'stuff', nil, err)
      call check(error, err == CAPNP_OK .and. msg%bump_len == bump, &
                 'reuse dyn: live null setp')
      call capnp_dyn_free(schema)
      call capnp_message_free(msg)
   end subroutine test_reinit_reuse_offset

   !> Rewind, free plus deserialize, and assignment each replace the bytes.
   !> The old handle is rejected before the builder grows. A new handle works.
   subroutine test_replace_live_gen(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg, src
      type(capnp_ptr_t) :: old, fresh, root
      integer(int8) :: raw(1)
      integer(int8), allocatable :: bytes(:)
      integer(int64) :: bump, old_off
      integer :: err, nsegs
      logical :: bit
      raw(1) = iachar('Z', int8)
      call capnp_message_init_builder(msg, err)
      old = capnp_new_struct(msg, 1, 1, err)
      call check(error, err == CAPNP_OK, 'replace rewind: setup')
      if (allocated(error)) return
      old_off = old%off
      call check(error, capnp_builder_rewind(msg), 'replace rewind: rewind')
      if (allocated(error)) return
      fresh = capnp_new_struct(msg, 1, 1, err)
      call check(error, err == CAPNP_OK .and. fresh%off == old_off, &
                 'replace rewind: offset reused')
      if (allocated(error)) return
      bump = msg%bump_len
      nsegs = msg%nsegs
      call capnp_seg_live(old, err)
      call hold_store(error, err, msg, nsegs, bump, 'replace rewind: old live')
      if (allocated(error)) return
      call capnp_set_data(old, 0, raw, err)
      call hold_store(error, err, msg, nsegs, bump, 'replace rewind: old data')
      if (allocated(error)) return
      call capnp_set_bool(fresh, 0_int64, .true., err)
      call check(error, err == CAPNP_OK .and. msg%bump_len == bump, &
                 'replace rewind: fresh store')
      if (allocated(error)) return
      call capnp_set_root(msg, fresh, err)
      call capnp_serialize_bytes(msg, bytes, err)
      call check(error, err == CAPNP_OK .and. allocated(bytes), 'replace free: bytes')
      if (allocated(error)) return
      call capnp_message_free(msg)
      call capnp_deserialize_bytes(bytes, msg, err)
      call check(error, err == CAPNP_OK, 'replace free: deserialize')
      if (allocated(error)) return
      call capnp_seg_live(old, err)
      call check(error, err /= CAPNP_OK, 'replace free: old handle')
      if (allocated(error)) return
      root = capnp_root(msg, err)
      bit = capnp_get_bool(root, 0_int64)
      call check(error, err == CAPNP_OK .and. bit, 'replace free: fresh read')
      if (allocated(error)) return
      call capnp_message_free(msg)
      call capnp_message_init_builder(msg, err)
      old = capnp_new_struct(msg, 1, 1, err)
      call capnp_set_bool(old, 0_int64, .true., err)
      call capnp_message_init_builder(src, err)
      fresh = capnp_new_struct(src, 1, 0, err)
      call capnp_set_bool(fresh, 0_int64, .false., err)
      call capnp_set_root(src, fresh, err)
      msg = src
      bump = msg%bump_len
      nsegs = msg%nsegs
      call capnp_set_data(old, 0, raw, err)
      call hold_store(error, err, msg, nsegs, bump, 'replace assign: old data')
      if (allocated(error)) return
      fresh = capnp_new_struct(msg, 1, 0, err)
      call capnp_set_bool(fresh, 0_int64, .true., err)
      call check(error, err == CAPNP_OK, 'replace assign: fresh store')
      call capnp_message_free(msg)
      call capnp_message_free(src)
   end subroutine test_replace_live_gen

   !> A segment-1 handle is still inside 1..nsegs after builder init, and a
   !> shortened segment 1 keeps the current generation. Those handles return
   !> bounds before they allocate or write. A live handle still succeeds.
   subroutine test_seg1_dead_span(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg, src
      type(capnp_dyn_schema_t) :: schema, dyn
      type(capnp_ptr_t) :: host, live, obj, ilist, flist, blist, elem, field_t
      type(capnp_ptr_t) :: copied, grp, view, nil
      type(message_t) :: old_msg, made
      integer(int32), target :: ivals(0:1)
      real(real64), target :: fvals(0:1)
      logical :: bits(0:63)
      integer(int8), allocatable :: schema_bytes(:)
      integer(int64) :: bump, wide
      integer :: err, nsegs, sink_idx, nest_idx, gidx
      nil = capnp_ptr_t()
      ivals = [3_int32, 4_int32]
      fvals = [1.5_real64, 2.5_real64]
      bits = .true.
      call capnp_read_file('test/fixtures/kitchen.cgr.bin', schema_bytes, err)
      call check(error, err == CAPNP_OK, 'seg1: kitchen schema')
      if (allocated(error)) return
      call capnp_dyn_load(schema, schema_bytes, err)
      sink_idx = capnp_dyn_find(schema, 'Sink', err)
      field_t = capnp_dyn_field_schema(schema, sink_idx, 'scores', err)
      elem = type_list_element(field_t, err)
      call check(error, err == CAPNP_OK .and. sink_idx > 0, 'seg1: scores element')
      if (allocated(error)) return
      call capnp_message_init_builder(msg, err)
      host = capnp_new_struct(msg, 1, 0, err)
      call check(error, err == CAPNP_OK .and. host%seg == 1, 'seg1: host on segment 1')
      if (allocated(error)) return
      call capnp_message_init_builder(msg, err)
      call check(error, err == CAPNP_OK .and. msg%nsegs == 1 .and. host%seg == 1, &
                 'seg1: reinit keeps segment 1')
      if (allocated(error)) return
      bump = msg%bump_len
      nsegs = msg%nsegs
      obj = capnp_codec_new_struct(nil, 1, 0, err)
      call check(error, err == CAPNP_ERR_ARG .and. msg%bump_len == bump, 'seg1: null struct')
      if (allocated(error)) return
      obj = capnp_codec_new_struct(host, -1, 0, err)
      call check(error, err == CAPNP_ERR_ARG .and. msg%bump_len == bump, 'seg1: bad struct size')
      if (allocated(error)) return
      obj = capnp_codec_new_struct(host, 1, 0, err)
      call check(error, err == CAPNP_ERR_BOUNDS .and. msg%nsegs == nsegs .and. &
                 msg%bump_len == bump, 'seg1: stale codec struct')
      if (allocated(error)) return
      obj = capnp_codec_alloc_list(nil, elem, 2, schema, err)
      call check(error, err == CAPNP_ERR_ARG .and. msg%bump_len == bump, 'seg1: null list')
      if (allocated(error)) return
      obj = capnp_codec_alloc_list(host, elem, -1, schema, err)
      call check(error, err == CAPNP_ERR_ARG .and. msg%bump_len == bump, 'seg1: bad list size')
      if (allocated(error)) return
      obj = capnp_codec_alloc_list(host, elem, 2, schema, err)
      call check(error, err == CAPNP_ERR_BOUNDS .and. msg%nsegs == nsegs .and. &
                 msg%bump_len == bump, 'seg1: stale codec list')
      if (allocated(error)) return
      live = capnp_new_struct(msg, 1, 0, err)
      call check(error, err == CAPNP_OK .and. live%seg == 1, 'seg1: live struct')
      if (allocated(error)) return
      wide = msg%bump_len
      obj = capnp_codec_new_struct(live, 1, 0, err)
      call check(error, err == CAPNP_OK .and. msg%bump_len > wide, 'seg1: live codec struct')
      if (allocated(error)) return
      wide = msg%bump_len
      obj = capnp_codec_alloc_list(live, elem, 2, schema, err)
      call check(error, err == CAPNP_OK .and. msg%bump_len > wide, 'seg1: live codec list')
      if (allocated(error)) return
      call capnp_message_free(msg)

      call capnp_message_init_builder(msg, err)
      ilist = capnp_new_list(msg, CAPNP_SZ_FOUR, 4_int64, err)
      flist = capnp_new_list(msg, CAPNP_SZ_EIGHT, 2_int64, err)
      blist = capnp_new_list(msg, CAPNP_SZ_BIT, 64_int64, err)
      call check(error, err == CAPNP_OK .and. ilist%seg == 1 .and. flist%seg == 1 .and. &
                 blist%seg == 1 .and. msg%bump_len > 8_int64, 'seg1: slice lists')
      if (allocated(error)) return
      wide = msg%bump_len
      nsegs = msg%nsegs
      msg%bump_len = 8_int64
      call capnp_list_set_slice_i32(ilist, 0_int64, 2_int64, ivals, err)
      call check(error, err == CAPNP_ERR_BOUNDS .and. msg%bump_len == 8_int64 .and. &
                 msg%nsegs == nsegs, 'seg1: i32 slice past live length')
      if (allocated(error)) return
      call capnp_list_set_slice_f64(flist, 0_int64, 2_int64, fvals, err)
      call check(error, err == CAPNP_ERR_BOUNDS .and. msg%bump_len == 8_int64, &
                 'seg1: f64 slice past live length')
      if (allocated(error)) return
      call capnp_list_set_slice_bool(blist, 0_int64, 64_int64, bits, err)
      call check(error, err == CAPNP_ERR_BOUNDS .and. msg%bump_len == 8_int64, &
                 'seg1: bool slice past live length')
      if (allocated(error)) return
      msg%bump_len = wide
      call capnp_list_set_slice_i32(ilist, 0_int64, 2_int64, ivals, err)
      call check(error, err == CAPNP_OK .and. msg%bump_len == wide, 'seg1: live i32 slice')
      if (allocated(error)) return
      call capnp_message_free(msg)

      call capnp_message_init_builder(msg, err)
      old_msg = message_new(msg, err)
      call check(error, err == CAPNP_OK .and. old_msg%p%seg == 1 .and. msg%bump_len > 8_int64, &
                 'seg1: union host')
      if (allocated(error)) return
      wide = msg%bump_len
      nsegs = msg%nsegs
      msg%bump_len = 8_int64
      made = message_unimplemented_init(old_msg, err)
      call check(error, err == CAPNP_ERR_BOUNDS .and. msg%nsegs == nsegs .and. &
                 msg%bump_len == 8_int64, 'seg1: union init past live length')
      if (allocated(error)) return
      msg%bump_len = wide
      made = message_unimplemented_init(old_msg, err)
      call check(error, err == CAPNP_OK .and. msg%bump_len > wide, 'seg1: live union init')
      if (allocated(error)) return
      call capnp_message_free(msg)

      call capnp_message_init_builder(msg, err)
      host = capnp_dyn_new_root(schema, sink_idx, msg, err)
      call check(error, err == CAPNP_OK .and. host%seg == 1 .and. msg%bump_len > 8_int64, &
                 'seg1: sink root')
      if (allocated(error)) return
      wide = msg%bump_len
      nsegs = msg%nsegs
      msg%bump_len = 8_int64
      copied = capnp_dyn_getp(schema, sink_idx, host, 'label', err)
      call check(error, err == CAPNP_ERR_BOUNDS .and. msg%nsegs == nsegs .and. &
                 msg%bump_len == 8_int64, 'seg1: default copy past live length')
      if (allocated(error)) return
      msg%bump_len = wide
      copied = capnp_dyn_getp(schema, sink_idx, host, 'label', err)
      call check(error, err == CAPNP_OK .and. msg%bump_len > wide, 'seg1: live default copy')
      if (allocated(error)) return
      call capnp_dyn_free(schema)
      call capnp_message_free(msg)

      call capnp_read_file('test/fixtures/dynamic.cgr.bin', schema_bytes, err)
      call check(error, err == CAPNP_OK, 'seg1: dynamic schema')
      if (allocated(error)) return
      call capnp_dyn_load(dyn, schema_bytes, err)
      nest_idx = capnp_dyn_find(dyn, 'NestedUnion', err)
      gidx = capnp_dyn_find(dyn, 'NestedUnion.g', err)
      call check(error, err == CAPNP_OK .and. nest_idx > 0 .and. gidx > 0, 'seg1: nested group')
      if (allocated(error)) return
      call capnp_message_init_builder(src, err)
      grp = capnp_dyn_new_root(dyn, nest_idx, src, err)
      view = capnp_dyn_init_struct(dyn, nest_idx, grp, 'g', err)
      call capnp_dyn_set_text(dyn, gidx, grp, 'y', 'hi', err)
      call check(error, err == CAPNP_OK, 'seg1: source group text')
      if (allocated(error)) return
      view = capnp_dyn_getp(dyn, nest_idx, grp, 'g', err)
      call capnp_message_init_builder(msg, err)
      host = capnp_dyn_new_root(dyn, nest_idx, msg, err)
      call check(error, err == CAPNP_OK .and. msg%bump_len > 8_int64, 'seg1: dest group')
      if (allocated(error)) return
      wide = msg%bump_len
      nsegs = msg%nsegs
      msg%bump_len = 8_int64
      call capnp_dyn_setp(dyn, nest_idx, host, 'g', view, err)
      call check(error, err == CAPNP_ERR_BOUNDS .and. msg%nsegs == nsegs .and. &
                 msg%bump_len == 8_int64, 'seg1: member copy past live length')
      if (allocated(error)) return
      msg%bump_len = wide
      call capnp_dyn_setp(dyn, nest_idx, host, 'g', view, err)
      call check(error, err == CAPNP_OK .and. msg%bump_len > wide, 'seg1: live member copy')
      call capnp_dyn_free(dyn)
      call capnp_message_free(msg)
      call capnp_message_free(src)
   end subroutine test_seg1_dead_span

   subroutine test_short_live_store(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: host, ilist, root
      type(prefix_t) :: cur
      integer(int8) :: snap(0:31)
      integer(int64) :: wide, bump
      integer :: err
      call capnp_message_init_builder(msg, err)
      host = capnp_new_struct(msg, 1, 1, err)
      ilist = capnp_new_list(msg, CAPNP_SZ_FOUR, 4_int64, err)
      call check(error, err == CAPNP_OK .and. host%seg == 1 .and. ilist%seg == 1 .and. &
                 msg%bump_len > 8_int64, 'short: setup')
      if (allocated(error)) return
      wide = msg%bump_len
      call prefix_bind(msg, cur)
      msg%bump_len = 8_int64
      msg%fix_a(1)%len = 8_int64
      bump = msg%bump_len
      snap = msg%arena_a(0:31)
      call capnp_set_i32(host, 0_int64, 7_int32, err)
      call check(error, err == CAPNP_ERR_BOUNDS .and. msg%bump_len == bump .and. &
                 all(msg%arena_a(0:31) == snap), 'short: set i32')
      if (allocated(error)) return
      call capnp_list_set_i32(ilist, 0_int64, 7_int32, err)
      call check(error, err == CAPNP_ERR_BOUNDS .and. msg%bump_len == bump .and. &
                 all(msg%arena_a(0:31) == snap), 'short: list i32')
      if (allocated(error)) return
      call capnp_set_which(host, 0, 1, err)
      call check(error, err == CAPNP_ERR_BOUNDS .and. msg%bump_len == bump .and. &
                 all(msg%arena_a(0:31) == snap), 'short: which')
      if (allocated(error)) return
      call capnp_set_root(msg, host, err)
      call check(error, err == CAPNP_ERR_BOUNDS .and. msg%bump_len == bump .and. &
                 all(msg%arena_a(0:31) == snap), 'short: root')
      if (allocated(error)) return
      call prefix_i64(msg, cur, host, 0_int64, 9_int64, 0_int64, err)
      call check(error, err == CAPNP_ERR_BOUNDS .and. msg%bump_len == bump .and. &
                 all(msg%arena_a(0:31) == snap), 'short: prefix i64')
      if (allocated(error)) return
      msg%bump_len = wide
      msg%fix_a(1)%len = wide
      call capnp_set_i32(host, 0_int64, 7_int32, err)
      call check(error, err == CAPNP_OK .and. msg%bump_len == wide, 'short: live set i32')
      if (allocated(error)) return
      call capnp_message_free(msg)
      call capnp_message_init_builder(msg, err)
      host = capnp_ptr_t()
      host%msg => msg
      host%live_gen = msg%live_gen
      host%kind = CAPNP_PK_CAP
      host%capidx = 0_int64
      call capnp_set_root(msg, host, err)
      call check(error, err == CAPNP_OK, 'short: cap root')
      if (allocated(error)) return
      call capnp_message_init_builder(msg, err)
      call prefix_bind(msg, cur)
      call prefix_struct(msg, cur, root, 2, 1, err)
      call check(error, err == CAPNP_OK, 'short: prefix struct')
      if (allocated(error)) return
      call capnp_message_init_builder(msg, err)
      bump = msg%bump_len
      call prefix_struct(msg, cur, root, 0, 0, err)
      call check(error, err == CAPNP_OK .and. msg%bump_len == bump .and. root%off == bump, &
                 'short: empty prefix struct')
      call capnp_message_free(msg)
   end subroutine test_short_live_store

   !> A field that ends past the struct data section returns bounds before
   !> any arena byte changes. A field that fits still stores.
   subroutine test_prefix_field_span(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root, extra, got
      type(prefix_t) :: cur
      type(capnp_plan_field_t) :: pf
      integer(int8) :: snap(0:127), wide(0:255)
      integer(int32), target :: vals(0:0)
      integer(int64) :: bump, stale
      integer :: err, gerr
      call capnp_message_init_builder(msg, err)
      call check(error, err == CAPNP_OK .and. size(msg%arena_a) >= 128, 'field: init')
      if (allocated(error)) return
      call prefix_bind(msg, cur)
      call prefix_struct(msg, cur, root, 1, 0, err)
      call check(error, err == CAPNP_OK .and. cur%live .and. root%dwords == 1 .and. &
                 msg%bump_len == root%off + 8_int64, 'field: 1-word struct')
      if (allocated(error)) return
      bump = msg%bump_len
      snap = msg%arena_a(0:127)
      call prefix_i64(msg, cur, root, 8_int64, 9_int64, 0_int64, err)
      call field_hold(error, err, msg, bump, snap, 'field: i64 past 1 word')
      if (allocated(error)) return
      call prefix_f64(msg, cur, root, 8_int64, 1.5_real64, 0.0_real64, err)
      call field_hold(error, err, msg, bump, snap, 'field: f64 past 1 word')
      if (allocated(error)) return
      call prefix_f32(msg, cur, root, 8_int64, 1.5_real32, 0.0_real32, err)
      call field_hold(error, err, msg, bump, snap, 'field: f32 past 1 word')
      if (allocated(error)) return
      pf%tw = TYPE_INT64
      pf%off = 1_int64
      call prefix_put_int(msg, cur, root, pf, 9_int64, err)
      call field_hold(error, err, msg, bump, snap, 'field: int64 offset 1')
      if (allocated(error)) return
      call prefix_bool(msg, cur, root, 64_int64, .true., .false., err)
      call field_hold(error, err, msg, bump, snap, 'field: bool past 1 word')
      if (allocated(error)) return
      call prefix_i64(msg, cur, root, 0_int64, 9_int64, 0_int64, err)
      call check(error, err == CAPNP_OK .and. msg%bump_len == bump .and. &
                 any(msg%arena_a(0:127) /= snap), 'field: i64 in range')
      if (allocated(error)) return
      call prefix_f64(msg, cur, root, 0_int64, 1.5_real64, 0.0_real64, err)
      call check(error, err == CAPNP_OK .and. msg%bump_len == bump, 'field: f64 in range')
      if (allocated(error)) return
      call prefix_f32(msg, cur, root, 0_int64, 1.5_real32, 0.0_real32, err)
      call check(error, err == CAPNP_OK .and. msg%bump_len == bump, 'field: f32 in range')
      if (allocated(error)) return
      pf%off = 0_int64
      call prefix_put_int(msg, cur, root, pf, 4_int64, err)
      call check(error, err == CAPNP_OK .and. msg%bump_len == bump, 'field: int64 offset 0')
      if (allocated(error)) return
      call prefix_bool(msg, cur, root, 0_int64, .true., .false., err)
      call check(error, err == CAPNP_OK .and. msg%bump_len == bump, 'field: bool in range')
      if (allocated(error)) return
      call prefix_root(msg, cur, root, err)
      call check(error, err == CAPNP_OK .and. msg%bump_len == bump, 'field: root in range')
      if (allocated(error)) return
      call capnp_message_free(msg)

      call capnp_message_init_builder(msg, err)
      call prefix_bind(msg, cur)
      call prefix_struct(msg, cur, root, 0, 0, err)
      call check(error, err == CAPNP_OK .and. root%off == msg%bump_len .and. &
                 root%dwords == 0, 'field: empty struct')
      if (allocated(error)) return
      bump = msg%bump_len
      snap = msg%arena_a(0:127)
      call prefix_bool(msg, cur, root, 0_int64, .true., .false., err)
      call field_hold(error, err, msg, bump, snap, 'field: bool on empty struct')
      if (allocated(error)) return
      call prefix_bool(msg, cur, root, -1_int64, .true., .false., err)
      call field_hold(error, err, msg, bump, snap, 'field: negative bool')
      if (allocated(error)) return
      root%off = 0_int64
      msg%bump_len = 0_int64
      msg%fix_a(1)%len = 0_int64
      bump = 0_int64
      snap = msg%arena_a(0:127)
      call prefix_root(msg, cur, root, err)
      call field_hold(error, err, msg, bump, snap, 'field: root at bump 0')
      if (allocated(error)) return
      call capnp_message_free(msg)

      call capnp_message_init_builder(msg, err)
      call prefix_bind(msg, cur)
      call prefix_struct(msg, cur, root, 1, 0, err)
      call check(error, err == CAPNP_OK, 'field: struct before reinit')
      if (allocated(error)) return
      call capnp_message_init_builder(msg, err)
      call check(error, err == CAPNP_OK .and. size(msg%arena_a) >= 128, 'field: reinit')
      if (allocated(error)) return
      bump = msg%bump_len
      snap = msg%arena_a(0:127)
      call prefix_i64(msg, cur, root, 0_int64, 9_int64, 0_int64, err)
      call field_hold(error, err, msg, bump, snap, 'field: stale prefix i64')
      call capnp_message_free(msg)

      call capnp_message_init_builder(msg, err)
      call check(error, err == CAPNP_OK .and. size(msg%arena_a) >= 256, 'field: list init')
      if (allocated(error)) return
      call prefix_bind(msg, cur)
      call prefix_struct(msg, cur, root, 0, 0, err)
      call check(error, err == CAPNP_OK .and. root%off == 8_int64 .and. root%pwords == 0 .and. &
                 msg%bump_len == 8_int64, 'field: zero-pointer struct')
      if (allocated(error)) return
      msg%arena_a(8:255) = int(z'5A', int8)
      bump = msg%bump_len
      wide = msg%arena_a(0:255)
      vals(0) = 7_int32
      call prefix_i32_list(msg, cur, root, 0, 1_int64, vals, err)
      call check(error, err == CAPNP_ERR_BOUNDS .and. msg%bump_len == bump .and. &
                 msg%fix_a(1)%len == bump .and. all(msg%arena_a(0:255) == wide), &
                 'field: list slot past zero pointers')
      if (allocated(error)) return
      cur = prefix_t()
      call prefix_i32_list(msg, cur, root, 0, 1_int64, vals, err)
      call check(error, err == CAPNP_ERR_BOUNDS .and. msg%bump_len == bump .and. &
                 all(msg%arena_a(0:255) == wide), 'field: cold list slot')
      if (allocated(error)) return
      call capnp_message_free(msg)

      call capnp_message_init_builder(msg, err)
      call prefix_bind(msg, cur)
      call prefix_struct(msg, cur, root, 0, 1, err)
      call check(error, err == CAPNP_OK .and. msg%bump_len == 16_int64, 'field: one pointer')
      if (allocated(error)) return
      bump = msg%bump_len
      snap = msg%arena_a(0:127)
      call prefix_i32_list(msg, cur, root, -1, 1_int64, vals, err)
      call check(error, err == CAPNP_ERR_BOUNDS .and. msg%bump_len == bump .and. &
                 msg%fix_a(1)%len == bump .and. all(msg%arena_a(0:127) == snap), &
                 'field: negative list slot')
      if (allocated(error)) return
      call prefix_i32_list(msg, cur, root, 0, 1_int64, vals, err)
      call check(error, err == CAPNP_OK .and. msg%bump_len == bump + 8_int64, &
                 'field: fitting list slot')
      if (allocated(error)) return
      call capnp_message_free(msg)

      call capnp_message_init_builder(msg, err)
      call prefix_bind(msg, cur)
      call prefix_struct(msg, cur, root, 0, 1, err)
      cur = prefix_t()
      bump = msg%bump_len
      call prefix_i32_list(msg, cur, root, 0, 1_int64, vals, err)
      call check(error, err == CAPNP_OK .and. msg%bump_len == bump + 8_int64, &
                 'field: cold fitting list slot')
      if (allocated(error)) return
      call capnp_message_free(msg)

      call capnp_message_init_builder(msg, err)
      root = capnp_new_list(msg, CAPNP_SZ_FOUR, 1_int64, err)
      call check(error, err == CAPNP_OK .and. root%kind /= CAPNP_PK_STRUCT, 'field: list host')
      if (allocated(error)) return
      call prefix_bind(msg, cur)
      bump = msg%bump_len
      snap = msg%arena_a(0:127)
      call prefix_i32_list(msg, cur, root, 0, 1_int64, vals, err)
      call check(error, err == CAPNP_ERR_KIND .and. msg%bump_len == bump .and. &
                 msg%fix_a(1)%len == bump .and. all(msg%arena_a(0:127) == snap), &
                 'field: list host rejected')
      call capnp_message_free(msg)

      call capnp_message_init_builder(msg, err)
      call prefix_bind(msg, cur)
      call prefix_struct(msg, cur, root, 0, 1, err)
      call check(error, err == CAPNP_OK .and. root%off == 8_int64 .and. &
                 msg%bump_len == 16_int64, 'field: list host before stale cursor')
      if (allocated(error)) return
      call prefix_struct(msg, cur, extra, 0, 1, err)
      call check(error, err == CAPNP_OK .and. msg%bump_len == 24_int64 .and. &
                 cur%len == 24_int64, 'field: cursor past the shortened end')
      if (allocated(error)) return
      msg%bump_len = 16_int64
      msg%fix_a(1)%len = 16_int64
      stale = cur%len
      vals(0) = 0_int32
      call prefix_i32_list(msg, cur, root, 0, 0_int64, vals, err)
      got = capnp_getp(root, 0, gerr)
      call check(error, err == CAPNP_OK .and. gerr == CAPNP_OK .and. &
                 msg%bump_len == 16_int64 .and. msg%fix_a(1)%len == 16_int64 .and. &
                 got%off <= msg%bump_len .and. got%off /= stale, &
                 'field: stale zero-length list')
      call capnp_message_free(msg)
   end subroutine test_prefix_field_span

   !> Each prefix store against the ordinary setter, live and cold.
   subroutine test_prefix_contract(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: amsg, bmsg
      type(capnp_ptr_t) :: aroot, broot, blst
      type(prefix_t) :: acur, bcur
      type(capnp_segment_t), pointer :: asegs(:), bsegs(:)
      type(capnp_plan_field_t) :: pf
      integer(int32), target :: vals(0:0)
      integer(int8), target :: abuf(0:63), bbuf(0:63)
      integer(int8), pointer :: aptr(:), bptr(:)
      integer(int64) :: off
      integer :: err, ea, eb
      vals(0) = 7_int32
      call pair_open(amsg, bmsg, acur, bcur, aroot, broot, 1, 0, err)
      call check(error, err == CAPNP_OK .and. acur%live, 'contract: open')
      if (allocated(error)) return
      call prefix_i64(amsg, acur, aroot, 0_int64, 9_int64, 0_int64, ea)
      call capnp_set_i64(broot, 0_int64, 9_int64, eb, default=0_int64)
      call contract_same(error, ea, eb, amsg, bmsg, 'contract: live i64')
      if (allocated(error)) return
      call capnp_message_free(amsg)
      call capnp_message_free(bmsg)

      call pair_open(amsg, bmsg, acur, bcur, aroot, broot, 1, 0, err)
      call prefix_i64(amsg, acur, aroot, 8_int64, 9_int64, 0_int64, ea)
      call capnp_set_i64(broot, 8_int64, 9_int64, eb, default=0_int64)
      call contract_same(error, ea, eb, amsg, bmsg, 'contract: i64 past word')
      if (allocated(error)) return
      call prefix_f64(amsg, acur, aroot, 8_int64, 1.5_real64, 0.0_real64, ea)
      call capnp_set_f64(broot, 8_int64, 1.5_real64, eb, default=0.0_real64)
      call contract_same(error, ea, eb, amsg, bmsg, 'contract: f64 past word')
      if (allocated(error)) return
      call prefix_f32(amsg, acur, aroot, 8_int64, 1.5_real32, 0.0_real32, ea)
      call capnp_set_f32(broot, 8_int64, 1.5_real32, eb, default=0.0_real32)
      call contract_same(error, ea, eb, amsg, bmsg, 'contract: f32 past word')
      if (allocated(error)) return
      call prefix_bool(amsg, acur, aroot, 64_int64, .true., .false., ea)
      call capnp_set_bool(broot, 64_int64, .true., eb, default=.false.)
      call contract_same(error, ea, eb, amsg, bmsg, 'contract: bool past word')
      if (allocated(error)) return
      pf%tw = TYPE_INT64
      pf%off = 1_int64
      call prefix_put_int(amsg, acur, aroot, pf, 9_int64, ea)
      call capnp_set_i64(broot, 8_int64, 9_int64, eb, default=0_int64)
      call contract_same(error, ea, eb, amsg, bmsg, 'contract: put int64 past')
      if (allocated(error)) return
      call capnp_message_free(amsg)
      call capnp_message_free(bmsg)

      call pair_open(amsg, bmsg, acur, bcur, aroot, broot, 1, 0, err)
      call prefix_f64(amsg, acur, aroot, 0_int64, 1.5_real64, 0.0_real64, ea)
      call capnp_set_f64(broot, 0_int64, 1.5_real64, eb, default=0.0_real64)
      call contract_same(error, ea, eb, amsg, bmsg, 'contract: live f64')
      if (allocated(error)) return
      call prefix_f32(amsg, acur, aroot, 4_int64, 1.5_real32, 0.0_real32, ea)
      call capnp_set_f32(broot, 4_int64, 1.5_real32, eb, default=0.0_real32)
      call contract_same(error, ea, eb, amsg, bmsg, 'contract: live f32')
      if (allocated(error)) return
      call prefix_bool(amsg, acur, aroot, 0_int64, .true., .false., ea)
      call capnp_set_bool(broot, 0_int64, .true., eb, default=.false.)
      call contract_same(error, ea, eb, amsg, bmsg, 'contract: live bool')
      if (allocated(error)) return
      pf%off = 0_int64
      call prefix_put_int(amsg, acur, aroot, pf, 4_int64, ea)
      call capnp_set_i64(broot, 0_int64, 4_int64, eb, default=0_int64)
      call contract_same(error, ea, eb, amsg, bmsg, 'contract: live put int64')
      if (allocated(error)) return
      call prefix_root(amsg, acur, aroot, ea)
      call capnp_set_root(bmsg, broot, eb)
      call contract_same(error, ea, eb, amsg, bmsg, 'contract: live root')
      if (allocated(error)) return
      call capnp_message_free(amsg)
      call capnp_message_free(bmsg)

      call pair_open(amsg, bmsg, acur, bcur, aroot, broot, 0, 1, err)
      call check(error, err == CAPNP_OK, 'contract: text host')
      if (allocated(error)) return
      call prefix_text(amsg, acur, aroot, 0, 'Q', ea)
      call capnp_set_text(broot, 0, 'Q', eb)
      call contract_same(error, ea, eb, amsg, bmsg, 'contract: live text')
      if (allocated(error)) return
      call capnp_message_free(amsg)
      call capnp_message_free(bmsg)

      call pair_open(amsg, bmsg, acur, bcur, aroot, broot, 0, 1, err)
      vals(0) = 3_int32
      call prefix_i32_list(amsg, acur, aroot, 0, 1_int64, vals, ea)
      blst = capnp_new_list(bmsg, CAPNP_SZ_FOUR, 1_int64, eb, zero=.false.)
      if (eb == CAPNP_OK) call capnp_setp(broot, 0, blst, eb)
      if (eb == CAPNP_OK) call capnp_list_set_slice_i32(blst, 0_int64, 1_int64, vals, eb)
      call contract_same(error, ea, eb, amsg, bmsg, 'contract: live list')
      if (allocated(error)) return
      call capnp_message_free(amsg)
      call capnp_message_free(bmsg)

      call capnp_message_init_builder(amsg, err)
      call capnp_message_init_builder(bmsg, err)
      aroot = capnp_new_composite_list(amsg, 1_int64, 0, 1, err)
      broot = capnp_new_composite_list(bmsg, 1_int64, 0, 1, err)
      call check(error, err == CAPNP_OK .and. aroot%kind /= CAPNP_PK_STRUCT, &
                 'contract: composite host')
      if (allocated(error)) return
      call prefix_bind(amsg, acur)
      call prefix_bind(bmsg, bcur)
      call prefix_i64(amsg, acur, aroot, 0_int64, 9_int64, 0_int64, ea)
      call capnp_set_i64(broot, 0_int64, 9_int64, eb, default=0_int64)
      call contract_same(error, ea, eb, amsg, bmsg, 'contract: composite i64')
      if (allocated(error)) return
      call prefix_text(amsg, acur, aroot, 0, 'Q', ea)
      call capnp_set_text(broot, 0, 'Q', eb)
      call contract_same(error, ea, eb, amsg, bmsg, 'contract: composite text')
      if (allocated(error)) return
      blst = capnp_ptr_t()
      call prefix_i32_list(amsg, acur, aroot, 0, 1_int64, vals, ea)
      call capnp_setp(broot, 0, blst, eb)
      call contract_same(error, ea, eb, amsg, bmsg, 'contract: composite list')
      if (allocated(error)) return
      call capnp_message_free(amsg)
      call capnp_message_free(bmsg)

      call pair_open(amsg, bmsg, acur, bcur, aroot, broot, 0, 1, err)
      call capnp_message_init_builder(amsg, err)
      call capnp_message_init_builder(bmsg, err)
      acur = prefix_t()
      bcur = prefix_t()
      blst = capnp_ptr_t()
      call prefix_i32_list(amsg, acur, aroot, 0, 1_int64, vals, ea)
      call capnp_setp(broot, 0, blst, eb)
      call contract_same(error, ea, eb, amsg, bmsg, 'contract: cold stale list')
      if (allocated(error)) return
      call prefix_i64(amsg, acur, aroot, 0_int64, 9_int64, 0_int64, ea)
      call capnp_set_i64(broot, 0_int64, 9_int64, eb, default=0_int64)
      call contract_same(error, ea, eb, amsg, bmsg, 'contract: cold stale i64')
      if (allocated(error)) return
      call prefix_text(amsg, acur, aroot, 0, 'ab', ea)
      call capnp_set_text(broot, 0, 'ab', eb)
      call contract_same(error, ea, eb, amsg, bmsg, 'contract: cold stale text')
      if (allocated(error)) return
      call capnp_message_free(amsg)
      call capnp_message_free(bmsg)

      call pair_open(amsg, bmsg, acur, bcur, aroot, broot, 0, 2, err)
      call check(error, err == CAPNP_OK .and. amsg%bump_len == 24_int64, &
                 'contract: two pointers')
      if (allocated(error)) return
      amsg%bump_len = 16_int64
      amsg%fix_a(1)%len = 16_int64
      bmsg%bump_len = 16_int64
      bmsg%fix_a(1)%len = 16_int64
      acur = prefix_t()
      ! Slot 0 still fits in 16 bytes, so capnp_setp accepts it. Placing the
      ! list would grow 16 to 24. capnp_seg_live rejects the short struct
      ! first, and the prefix list does too.
      call capnp_seg_live(aroot, ea)
      call prefix_i32_list(amsg, acur, aroot, 0, 1_int64, vals, eb)
      call check(error, ea == CAPNP_ERR_BOUNDS .and. eb == ea .and. &
                 amsg%bump_len == 16_int64 .and. amsg%fix_a(1)%len == 16_int64 .and. &
                 bmsg%bump_len == 16_int64, 'contract: cold short list')
      if (allocated(error)) return
      call capnp_message_free(amsg)
      call capnp_message_free(bmsg)

      call pair_open(amsg, bmsg, acur, bcur, aroot, broot, 1, 0, err)
      amsg%nsegs = 0
      bmsg%nsegs = 0
      call prefix_i64(amsg, acur, aroot, 0_int64, 9_int64, 0_int64, ea)
      call capnp_set_i64(broot, 0_int64, 9_int64, eb, default=0_int64)
      call contract_same(error, ea, eb, amsg, bmsg, 'contract: nsegs 0')
      if (allocated(error)) return
      call capnp_message_free(amsg)
      call capnp_message_free(bmsg)

      call pair_open(amsg, bmsg, acur, bcur, aroot, broot, 1, 0, err)
      amsg%fix_a(1)%bump_at = 0_int64
      amsg%fix_a(1)%len = 8_int64
      bmsg%fix_a(1)%bump_at = 0_int64
      bmsg%fix_a(1)%len = 8_int64
      call prefix_i64(amsg, acur, aroot, 0_int64, 9_int64, 0_int64, ea)
      call capnp_set_i64(broot, 0_int64, 9_int64, eb, default=0_int64)
      call contract_same(error, ea, eb, amsg, bmsg, 'contract: cleared bump')
      if (allocated(error)) return
      call capnp_message_free(amsg)
      call capnp_message_free(bmsg)

      call pair_open(amsg, bmsg, acur, bcur, aroot, broot, 1, 0, err)
      call capnp_arena_alloc_in(amsg, 1, 1_int64, off, ea)
      call capnp_arena_alloc_in(bmsg, 1, 1_int64, off, eb)
      call check(error, ea == CAPNP_OK .and. eb == CAPNP_OK, 'contract: alloc in seg 1')
      if (allocated(error)) return
      call prefix_i64(amsg, acur, aroot, 0_int64, 11_int64, 0_int64, ea)
      call capnp_set_i64(broot, 0_int64, 11_int64, eb, default=0_int64)
      call contract_same(error, ea, eb, amsg, bmsg, 'contract: after alloc in')
      if (allocated(error)) return
      call capnp_message_free(amsg)
      call capnp_message_free(bmsg)

      call capnp_message_init_builder(amsg, err)
      call capnp_message_init_builder(bmsg, err)
      aroot = capnp_new_composite_list(amsg, 1_int64, 0, 1, err)
      broot = capnp_new_composite_list(bmsg, 1_int64, 0, 1, err)
      call capnp_message_init_builder(amsg, err)
      call capnp_message_init_builder(bmsg, err)
      acur = prefix_t()
      blst = capnp_ptr_t()
      call prefix_i32_list(amsg, acur, aroot, 0, 1_int64, vals, ea)
      call capnp_setp(broot, 0, blst, eb)
      call contract_same(error, ea, eb, amsg, bmsg, 'contract: stale composite')
      if (allocated(error)) return
      call capnp_message_free(amsg)
      call capnp_message_free(bmsg)

      call pair_open(amsg, bmsg, acur, bcur, aroot, broot, 0, 1, err)
      aroot%frozen = .true.
      broot%frozen = .true.
      blst = capnp_ptr_t()
      call prefix_i32_list(amsg, acur, aroot, 0, 1_int64, vals, ea)
      call capnp_setp(broot, 0, blst, eb)
      call contract_same(error, ea, eb, amsg, bmsg, 'contract: frozen list')
      if (allocated(error)) return
      call capnp_message_free(amsg)
      call capnp_message_free(bmsg)

      call capnp_message_init_builder(amsg, err)
      call capnp_message_init_builder(bmsg, err)
      call prefix_bind(amsg, acur)
      call prefix_struct(amsg, acur, aroot, 1, 0, ea)
      call capnp_place_struct(broot, bmsg, 1, 0, eb)
      call contract_same(error, ea, eb, amsg, bmsg, 'contract: struct vs place')
      if (allocated(error)) return
      call prefix_struct(amsg, acur, aroot, -1, 0, ea)
      call capnp_place_struct(broot, bmsg, -1, 0, eb)
      call contract_same(error, ea, eb, amsg, bmsg, 'contract: struct arg')
      if (allocated(error)) return
      acur = prefix_t()
      call prefix_struct(amsg, acur, aroot, 1, 1, ea)
      call capnp_place_struct(broot, bmsg, 1, 1, eb)
      call contract_same(error, ea, eb, amsg, bmsg, 'contract: cold struct')
      if (allocated(error)) return
      call capnp_message_free(amsg)
      call capnp_message_free(bmsg)

      call pair_open(amsg, bmsg, acur, bcur, aroot, broot, 1, 0, err)
      call capnp_message_table(amsg, asegs)
      call capnp_message_table(bmsg, bsegs)
      ! Bytes past the live prefix are uninitialized. The view starts from
      ! that prefix and a shared sentinel, so a wild store is visible.
      abuf = int(z'A5', int8)
      bbuf = int(z'A5', int8)
      off = amsg%fix_a(1)%len
      abuf(0:off - 1) = amsg%arena_a(0:off - 1)
      bbuf(0:off - 1) = bmsg%arena_a(0:off - 1)
      aptr => abuf
      bptr => bbuf
      call capnp_segment_view(asegs(1), aptr, 64_int64)
      call capnp_segment_view(bsegs(1), bptr, 64_int64)
      call prefix_i64(amsg, acur, aroot, 0_int64, 9_int64, 0_int64, ea)
      call capnp_set_i64(broot, 0_int64, 9_int64, eb, default=0_int64)
      call check(error, ea == eb .and. ea == CAPNP_OK .and. all(abuf == bbuf), &
                 'contract: segment view')
      if (allocated(error)) return
      call prefix_bind(amsg, acur)
      call check(error, .not. acur%live, 'contract: view is not a prefix')
      if (allocated(error)) return
      call capnp_message_free(amsg)
      call capnp_message_free(bmsg)

      call pair_open(amsg, bmsg, acur, bcur, aroot, broot, 1, 0, err)
      call capnp_message_table(amsg, asegs)
      call capnp_message_table(bmsg, bsegs)
      abuf = int(z'A5', int8)
      bbuf = int(z'A5', int8)
      off = amsg%fix_a(1)%len
      abuf(0:off - 1) = amsg%arena_a(0:off - 1)
      bbuf(0:off - 1) = bmsg%arena_a(0:off - 1)
      aptr => abuf
      bptr => bbuf
      call capnp_segment_view(asegs(1), aptr, 8_int64)
      call capnp_segment_view(bsegs(1), bptr, 8_int64)
      call prefix_i64(amsg, acur, aroot, 0_int64, 9_int64, 0_int64, ea)
      call capnp_set_i64(broot, 0_int64, 9_int64, eb, default=0_int64)
      call check(error, ea == eb .and. ea == CAPNP_ERR_BOUNDS .and. all(abuf == bbuf), &
                 'contract: short segment view')
      call capnp_message_free(amsg)
      call capnp_message_free(bmsg)
   end subroutine test_prefix_contract

   !> A handle on another message takes the ordinary setter, not the cursor.
   subroutine test_prefix_foreign_root(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: amsg, bmsg, cmsg, dmsg
      type(capnp_ptr_t) :: aroot, broot, croot, droot, lst, dlst
      type(prefix_t) :: acur, bcur, ccur, dcur
      type(capnp_plan_field_t) :: pf
      integer(int8), allocatable :: snap(:)
      integer(int32) :: vals(0:1), i0, i1, j0, j1
      integer :: err, ea, eb
      logical :: list_ok
      vals = [5_int32, 6_int32]
      call pair_open(amsg, bmsg, acur, bcur, aroot, broot, 1, 1, err)
      call pair_open(cmsg, dmsg, ccur, dcur, croot, droot, 1, 1, err)
      call check(error, err == CAPNP_OK, 'foreign: open')
      if (allocated(error)) return
      snap = amsg%arena_a(0:amsg%fix_a(1)%len - 1)
      call prefix_i64(amsg, acur, broot, 0_int64, 77_int64, 0_int64, ea)
      call capnp_set_i64(droot, 0_int64, 77_int64, eb, default=0_int64)
      call check(error, ea == eb .and. ea == CAPNP_OK .and. wire_same(bmsg, dmsg) .and. &
                 capnp_get_i64(broot, 0_int64) == 77_int64 .and. foreign_quiet(amsg, snap), &
                 'foreign: i64')
      if (allocated(error)) return
      ! Bit 64 is past a 1-word struct. A later text store overwrites that
      ! pointer word, so this result has to be checked before that store.
      call prefix_bool(amsg, acur, broot, 64_int64, .true., .false., ea)
      call capnp_set_bool(droot, 64_int64, .true., eb, default=.false.)
      call check(error, ea == eb .and. ea == CAPNP_ERR_BOUNDS .and. &
                 capnp_get_i64(broot, 0_int64) == 77_int64 .and. &
                 wire_same(bmsg, dmsg) .and. foreign_quiet(amsg, snap), &
                 'foreign: bool bit 64')
      if (allocated(error)) return
      call prefix_f64(amsg, acur, broot, 0_int64, 1.5_real64, 0.0_real64, ea)
      call capnp_set_f64(droot, 0_int64, 1.5_real64, eb, default=0.0_real64)
      call check(error, ea == eb .and. ea == CAPNP_OK .and. wire_same(bmsg, dmsg) .and. &
                 capnp_get_f64(broot, 0_int64) == 1.5_real64 .and. foreign_quiet(amsg, snap), &
                 'foreign: f64')
      if (allocated(error)) return
      call prefix_f32(amsg, acur, broot, 4_int64, 2.5_real32, 0.0_real32, ea)
      call capnp_set_f32(droot, 4_int64, 2.5_real32, eb, default=0.0_real32)
      call check(error, ea == eb .and. ea == CAPNP_OK .and. wire_same(bmsg, dmsg) .and. &
                 capnp_get_f32(broot, 4_int64) == 2.5_real32 .and. foreign_quiet(amsg, snap), &
                 'foreign: f32')
      if (allocated(error)) return
      pf%tw = TYPE_INT64
      pf%off = 0_int64
      call prefix_put_int(amsg, acur, broot, pf, 78_int64, ea)
      call capnp_set_i64(droot, 0_int64, 78_int64, eb, default=0_int64)
      call check(error, ea == eb .and. ea == CAPNP_OK .and. wire_same(bmsg, dmsg) .and. &
                 capnp_get_i64(broot, 0_int64) == 78_int64 .and. foreign_quiet(amsg, snap), &
                 'foreign: put int')
      if (allocated(error)) return
      call prefix_text(amsg, acur, broot, 0, 'hi', ea)
      call capnp_set_text(droot, 0, 'hi', eb)
      call check(error, ea == eb .and. ea == CAPNP_OK .and. wire_same(bmsg, dmsg) .and. &
                 foreign_quiet(amsg, snap), 'foreign: text')
      if (allocated(error)) return
      call prefix_i32_list(amsg, acur, broot, 0, 2_int64, vals, ea)
      dlst = capnp_new_list(cmsg, CAPNP_SZ_FOUR, 2_int64, eb, zero=.false.)
      if (eb == CAPNP_OK) call capnp_list_set_slice_i32(dlst, 0_int64, 2_int64, vals, eb)
      if (eb == CAPNP_OK) call capnp_setp(droot, 0, dlst, eb)
      i0 = 0_int32
      i1 = 0_int32
      j0 = 0_int32
      j1 = 0_int32
      if (ea == CAPNP_OK) then
         lst = capnp_getp(broot, 0, err)
         if (err == CAPNP_OK) i0 = capnp_list_get_i32(lst, 0_int64, err)
         if (err == CAPNP_OK) i1 = capnp_list_get_i32(lst, 1_int64, err)
         if (err /= CAPNP_OK) ea = err
      end if
      if (eb == CAPNP_OK) then
         dlst = capnp_getp(droot, 0, err)
         if (err == CAPNP_OK) j0 = capnp_list_get_i32(dlst, 0_int64, err)
         if (err == CAPNP_OK) j1 = capnp_list_get_i32(dlst, 1_int64, err)
         if (err /= CAPNP_OK) eb = err
      end if
      list_ok = ea == eb .and. ea == CAPNP_OK
      if (list_ok) list_ok = capnp_list_len(lst) == 2_int64 .and. &
         capnp_list_len(dlst) == 2_int64 .and. i0 == 5_int32 .and. i1 == 6_int32 .and. &
         j0 == 5_int32 .and. j1 == 6_int32
      call check(error, list_ok .and. all(amsg%arena_a(0:23) == snap), &
                 'foreign: list values')
      if (allocated(error)) return
      call prefix_root(amsg, acur, broot, ea)
      call capnp_set_root(cmsg, droot, eb)
      croot = capnp_root(amsg, err)
      droot = capnp_root(cmsg, err)
      call check(error, ea == eb .and. ea == CAPNP_OK .and. err == CAPNP_OK .and. &
                 capnp_get_i64(croot, 0_int64) == 78_int64 .and. &
                 capnp_get_i64(droot, 0_int64) == 78_int64, 'foreign: root copies')
      call capnp_message_free(amsg)
      call capnp_message_free(bmsg)
      call capnp_message_free(cmsg)
      call capnp_message_free(dmsg)
   end subroutine test_prefix_foreign_root

   !> A cursor kept across a segment view does not place past the view.
   subroutine test_prefix_struct_view(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: amsg, bmsg
      type(capnp_ptr_t) :: aroot, broot
      type(prefix_t) :: acur, bcur
      type(capnp_segment_t), pointer :: segs(:)
      integer(int8), target :: abuf(0:15), bbuf(0:15)
      integer(int8), pointer :: aptr(:), bptr(:)
      integer :: err, ea, eb
      call pair_open(amsg, bmsg, acur, bcur, aroot, broot, 1, 0, err)
      call check(error, err == CAPNP_OK .and. amsg%fix_a(1)%len == 16_int64, 'view: open')
      if (allocated(error)) return
      abuf = amsg%arena_a(0:15)
      bbuf = bmsg%arena_a(0:15)
      aptr => abuf
      bptr => bbuf
      call capnp_message_table(amsg, segs)
      call capnp_segment_view(segs(1), aptr, 16_int64)
      call capnp_message_table(bmsg, segs)
      call capnp_segment_view(segs(1), bptr, 16_int64)
      call prefix_struct(amsg, acur, aroot, 4, 0, ea)
      call capnp_place_struct(broot, bmsg, 4, 0, eb)
      call check(error, ea == eb .and. aroot%seg == broot%seg .and. &
                 amsg%nsegs == bmsg%nsegs .and. amsg%fix_a(1)%len == 16_int64, &
                 'view: struct placed like capnp_place_struct')
      call capnp_message_free(amsg)
      call capnp_message_free(bmsg)
   end subroutine test_prefix_struct_view

   !> A cursor bound while segment 1 is the arena must not write that arena
   !> after the segment moves to loose storage and the builder is rewound.
   subroutine test_prefix_rewind_loose(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: amsg, bmsg
      type(prefix_t) :: acur
      type(capnp_ptr_t) :: aroot, broot
      type(capnp_segment_t), pointer :: segs(:)
      integer(int8), pointer :: abytes(:), bbytes(:)
      integer :: err, ea, eb
      integer(int64) :: n, cap
      logical :: same
      nullify (abytes, bbytes)
      call capnp_message_init_builder(amsg, err)
      call capnp_message_init_builder(bmsg, ea)
      call check(error, err == CAPNP_OK .and. ea == CAPNP_OK, 'loose: open')
      if (allocated(error)) return
      call prefix_bind(amsg, acur)
      call capnp_message_table(amsg, segs)
      cap = segs(1)%cap
      call capnp_seg_reserve(segs(1), cap + 64_int64, err)
      call capnp_message_table(bmsg, segs)
      call capnp_seg_reserve(segs(1), cap + 64_int64, ea)
      call check(error, acur%live .and. acur%len == 8_int64 .and. &
                 err == CAPNP_OK .and. ea == CAPNP_OK, 'loose: detached')
      if (allocated(error)) then
         call capnp_message_free(amsg)
         call capnp_message_free(bmsg)
         return
      end if
      call check(error, capnp_builder_rewind(amsg) .and. capnp_builder_rewind(bmsg), &
                 'loose: rewind')
      if (allocated(error)) then
         call capnp_message_free(amsg)
         call capnp_message_free(bmsg)
         return
      end if
      call prefix_struct(amsg, acur, aroot, 1, 0, ea)
      call prefix_i64(amsg, acur, aroot, 0_int64, 77_int64, 0_int64, eb)
      call capnp_place_struct(broot, bmsg, 1, 0, err)
      if (err == CAPNP_OK) call capnp_set_i64(broot, 0_int64, 77_int64, err, default=0_int64)
      call capnp_message_table(amsg, segs)
      call capnp_seg_view(segs(1), abytes, amsg)
      call capnp_message_table(bmsg, segs)
      call capnp_seg_view(segs(1), bbytes, bmsg)
      same = associated(abytes) .and. associated(bbytes)
      n = amsg%fix_a(1)%len
      if (same) same = n == bmsg%fix_a(1)%len .and. n >= 16_int64
      if (same) same = n <= size(abytes, kind=int64)
      if (same) same = n <= size(bbytes, kind=int64)
      if (same) same = all(abytes(0:n - 1) == bbytes(0:n - 1))
      call check(error, ea == CAPNP_OK .and. eb == CAPNP_OK .and. err == CAPNP_OK .and. &
                 same .and. capnp_get_i64(aroot, 0_int64) == 77_int64, &
                 'loose: store is in the segment')
      call capnp_message_free(amsg)
      call capnp_message_free(bmsg)
   end subroutine test_prefix_rewind_loose

   subroutine pair_open(amsg, bmsg, acur, bcur, aroot, broot, dw, pw, err)
      type(capnp_message_t), intent(inout), target :: amsg, bmsg
      type(prefix_t), intent(out) :: acur, bcur
      type(capnp_ptr_t), intent(out) :: aroot, broot
      integer, intent(in) :: dw, pw
      integer, intent(out) :: err
      integer :: eb
      call capnp_message_init_builder(amsg, err)
      if (err /= CAPNP_OK) return
      call capnp_message_init_builder(bmsg, eb)
      if (eb /= CAPNP_OK) then
         err = eb
         return
      end if
      call prefix_bind(amsg, acur)
      call prefix_bind(bmsg, bcur)
      call prefix_struct(amsg, acur, aroot, dw, pw, err)
      if (err /= CAPNP_OK) return
      call prefix_struct(bmsg, bcur, broot, dw, pw, eb)
      err = eb
   end subroutine pair_open

   subroutine contract_same(error, ea, eb, amsg, bmsg, tag)
      type(error_type), allocatable, intent(inout) :: error
      integer, intent(in) :: ea, eb
      type(capnp_message_t), intent(in) :: amsg, bmsg
      character(len=*), intent(in) :: tag
      if (allocated(error)) return
      ! The used prefix is the wire image. Capacity past len is not.
      call check(error, ea == eb .and. amsg%bump_len == bmsg%bump_len .and. &
                 amsg%fix_a(1)%len == bmsg%fix_a(1)%len .and. &
                 amsg%fix_a(1)%len >= 0_int64 .and. &
                 amsg%fix_a(1)%len <= size(amsg%arena_a, kind=int64) .and. &
                 bmsg%fix_a(1)%len <= size(bmsg%arena_a, kind=int64) .and. &
                 (amsg%fix_a(1)%len == 0_int64 .or. &
                  all(amsg%arena_a(0:amsg%fix_a(1)%len - 1) == &
                      bmsg%arena_a(0:bmsg%fix_a(1)%len - 1))), tag)
   end subroutine contract_same

   subroutine field_hold(error, err, msg, bump, snap, tag)
      type(error_type), allocatable, intent(inout) :: error
      integer, intent(in) :: err
      type(capnp_message_t), intent(in) :: msg
      integer(int64), intent(in) :: bump
      integer(int8), intent(in) :: snap(0:127)
      character(len=*), intent(in) :: tag
      if (allocated(error)) return
      call check(error, err == CAPNP_ERR_BOUNDS .and. msg%bump_len == bump .and. &
                 all(msg%arena_a(0:127) == snap), tag)
   end subroutine field_hold

   logical function foreign_quiet(msg, snap) result(ok)
      type(capnp_message_t), intent(in) :: msg
      integer(int8), intent(in) :: snap(:)
      integer(int64) :: n
      n = size(snap, kind=int64)
      ok = msg%fix_a(1)%len == n .and. n > 0_int64 .and. &
           all(msg%arena_a(0:n - 1) == snap)
   end function foreign_quiet

   logical function wire_same(a, b) result(ok)
      type(capnp_message_t), intent(in) :: a, b
      integer(int64) :: n
      n = a%fix_a(1)%len
      ok = a%bump_len == b%bump_len .and. n == b%fix_a(1)%len .and. n >= 0_int64 .and. &
           n <= size(a%arena_a, kind=int64) .and. n <= size(b%arena_a, kind=int64) .and. &
           (n == 0_int64 .or. all(a%arena_a(0:n - 1) == b%arena_a(0:n - 1)))
   end function wire_same

   subroutine hold_store(error, err, msg, nsegs, bump, tag)
      type(error_type), allocatable, intent(inout) :: error
      integer, intent(in) :: err, nsegs
      type(capnp_message_t), intent(in) :: msg
      integer(int64), intent(in) :: bump
      character(len=*), intent(in) :: tag
      if (allocated(error)) return
      call check(error, err /= CAPNP_OK .and. msg%nsegs == nsegs .and. &
                 msg%bump_len == bump, tag)
   end subroutine hold_store

   !> A segment view of a non-contiguous buffer is empty, so the root read
   !> touches no byte outside the array, and capnp_deserialize_view refuses
   !> such a buffer. A strided buffer of 0 or 1 elements is accepted.
   subroutine test_segment_view_strided(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      integer(int8), allocatable, target :: wire(:), a(:)
      integer(int8), pointer :: bp(:)
      type(capnp_segment_t), pointer :: segs(:)
      type(capnp_ptr_t) :: root, box
      integer :: err, err0
      integer(int64) :: x
      call capnp_message_init_builder(msg, err)
      box = capnp_new_struct(msg, 2, 0, err)
      call capnp_set_i64(box, 0_int64, 77_int64, err)
      call capnp_set_root(msg, box, err)
      call capnp_serialize_bytes(msg, wire, err)
      call capnp_message_free(msg)
      call capnp_deserialize_view(wire, msg, err)
      call check(error, err == CAPNP_OK, 'strided: reader')
      if (allocated(error)) return
      allocate (a(64))
      a(1:24) = wire(lbound(wire, 1) + 8:lbound(wire, 1) + 31)
      a(25:64) = 0_int8
      bp => a(1:47:2)
      call capnp_message_table(msg, segs)
      call capnp_segment_view(segs(1), bp, 24_int64)
      call check(error, segs(1)%len == 0_int64 .and. segs(1)%cap == 0_int64, 'strided: empty segment')
      if (allocated(error)) return
      root = capnp_root(msg, err)
      x = capnp_get_i64(root, 0_int64)
      call check(error, err /= CAPNP_OK .and. x == 0_int64, 'strided: root')
      if (allocated(error)) return
      bp => a(24:1:-1)
      call capnp_segment_view(segs(1), bp, 24_int64)
      call check(error, segs(1)%len == 0_int64 .and. segs(1)%cap == 0_int64, 'strided: reversed')
      if (allocated(error)) return
      bp => a(1:24)
      call capnp_segment_view(segs(1), bp, 24_int64)
      root = capnp_root(msg, err)
      x = capnp_get_i64(root, 0_int64)
      call check(error, err == CAPNP_OK .and. x == 77_int64, 'strided: contiguous')
      if (allocated(error)) return
      call capnp_message_free(msg)
      a(1:63:2) = wire
      call capnp_deserialize_view(a(1:63:2), msg, err)
      call check(error, err == CAPNP_ERR_ARG, 'strided: deserialize_view')
      if (allocated(error)) return
      call capnp_message_free(msg)
      call capnp_deserialize_view(wire, msg, err)
      call capnp_message_table(msg, segs)
      bp => a(1:1:2)
      call capnp_segment_view(segs(1), bp, 1_int64)
      call check(error, segs(1)%len == 1_int64 .and. segs(1)%cap == 1_int64, 'strided: one element')
      if (allocated(error)) return
      bp => a(1:0:2)
      call capnp_segment_view(segs(1), bp, 0_int64)
      call check(error, segs(1)%len == 0_int64 .and. segs(1)%cap == 0_int64, 'strided: no element')
      if (allocated(error)) return
      call capnp_message_free(msg)
      call capnp_deserialize_view(a(1:1), msg, err0)
      call capnp_message_free(msg)
      call capnp_deserialize_view(a(1:1:2), msg, err)
      call check(error, err == err0 .and. err /= CAPNP_ERR_ARG, 'strided: deserialize_view of one element')
      call capnp_message_free(msg)
   end subroutine test_segment_view_strided

end module test_wire

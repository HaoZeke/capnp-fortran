!> Parity semantics: deep copy across messages, cross-message setp, list
!> upgrade/downgrade views, u64 surface, List(Text).
module test_parity
   use testdrive, only: unittest_type, error_type, check, test_failed, skip_test
   use, intrinsic :: iso_c_binding, only: c_loc, c_associated, c_ptr
   use capnp
   implicit none


   private
   public :: collect_parity

contains

   subroutine collect_parity(testsuite)
      type(unittest_type), allocatable, intent(out) :: testsuite(:)
      allocate (testsuite(19))
      testsuite(1)%name = "deep-copy"
      testsuite(1)%test => t_deep_copy
      testsuite(2)%name = "cross-message-setp"
      testsuite(2)%test => t_cross_message_setp
      testsuite(3)%name = "list-upgrade-views"
      testsuite(3)%test => t_list_upgrade_views
      testsuite(4)%name = "list-downgrade-views"
      testsuite(4)%test => t_list_downgrade_views
      testsuite(5)%name = "u64"
      testsuite(5)%test => t_u64
      testsuite(6)%name = "list-of-text"
      testsuite(6)%test => t_list_of_text
      testsuite(7)%name = "bulk-accessors"
      testsuite(7)%test => t_bulk_accessors
      testsuite(8)%name = "incremental-unpack"
      testsuite(8)%test => t_incremental_unpack
      testsuite(9)%name = "zero-copy-view"
      testsuite(9)%test => t_zero_copy_view
      testsuite(10)%name = "disown-adopt"
      testsuite(10)%test => t_disown_adopt
      testsuite(11)%name = "incremental-pack"
      testsuite(11)%test => t_incremental_pack
      testsuite(12)%name = "views-and-lengths"
      testsuite(12)%test => t_views_and_lengths
      testsuite(13)%name = "stream-unit"
      testsuite(13)%test => t_stream_unit
      testsuite(14)%name = "packed-stream-unit"
      testsuite(14)%test => t_packed_stream_unit
      testsuite(15)%name = "total-size"
      testsuite(15)%test => t_total_size
      testsuite(16)%name = "bit-list-copy-mask"
      testsuite(16)%test => t_bit_list_copy_mask
      testsuite(17)%name = "bulk-list-copy"
      testsuite(17)%test => t_bulk_list_copy
      testsuite(18)%name = "exact-width-bytes"
      testsuite(18)%test => t_exact_width_bytes
      testsuite(19)%name = "wide-helper-bytes"
      testsuite(19)%test => t_wide_helper_bytes
   end subroutine collect_parity

   subroutine check_(error, cond, name)
      type(error_type), allocatable, intent(inout) :: error
      logical, intent(in) :: cond
      character(len=*), intent(in) :: name
      if (allocated(error)) return
      call check(error, cond, name)
   end subroutine check_


   !> Build a small tree in one message, deep-copy into another, serialize
   !> both, verify the copy field-by-field after a round trip.
   subroutine t_deep_copy(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: a, b, r
      type(capnp_ptr_t) :: root, kid, lst, croot, q
      integer(int8), allocatable :: bytes(:)
      character(len=:), allocatable :: s
      integer :: err, i

      call capnp_message_init_builder(a, err)
      root = capnp_new_struct(a, 1, 3, err)
      call capnp_set_i64(root, 0_int64, 41_int64, err)
      call capnp_set_text(root, 0, 'copy me', err)
      kid = capnp_new_struct(a, 1, 0, err)
      call capnp_set_i32(kid, 0_int64, 7_int32, err)
      call capnp_setp(root, 1, kid, err)
      lst = capnp_new_list(a, CAPNP_SZ_FOUR, 3_int64, err)
      do i = 0, 2
         call capnp_list_set_i32(lst, int(i, int64), int(i*11, int32), err)
      end do
      call capnp_setp(root, 2, lst, err)
      call capnp_set_root(a, root, err)
      call check_(error, err == CAPNP_OK, 'copy: source built')

      call capnp_message_init_builder(b, err)
      croot = capnp_copy(b, root, err)
      call check_(error, err == CAPNP_OK, 'copy: deep copy ok')
      call capnp_set_root(b, croot, err)

      call capnp_serialize_bytes(b, bytes, err)
      call capnp_deserialize_bytes(bytes, r, err)
      q = capnp_root(r, err)
      call check_(error, capnp_get_i64(q, 0_int64) == 41_int64, 'copy: data word')
      call capnp_get_text(q, 0, s, err)
      call check_(error, s == 'copy me', 'copy: text')
      q = capnp_getp(q, 1, err)
      call check_(error, capnp_get_i32(q, 0_int64) == 7_int32, 'copy: nested struct')
      q = capnp_root(r, err)
      q = capnp_getp(q, 2, err)
      call check_(error, capnp_list_len(q) == 3_int64, 'copy: list len')
      call check_(error, capnp_list_get_i32(q, 2_int64, err) == 22_int32, 'copy: list elem')
      call capnp_message_free(a)
      call capnp_message_free(b)
      call capnp_message_free(r)
   end subroutine t_deep_copy

   !> setp with an object from another message must clone, not error.
   subroutine t_cross_message_setp(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: a, b, r
      type(capnp_ptr_t) :: aroot, broot, q
      integer(int8), allocatable :: bytes(:)
      character(len=:), allocatable :: s
      integer :: err

      call capnp_message_init_builder(a, err)
      aroot = capnp_new_struct(a, 0, 1, err)
      call capnp_set_text(aroot, 0, 'foreign', err)
      call capnp_set_root(a, aroot, err)

      call capnp_message_init_builder(b, err)
      broot = capnp_new_struct(b, 0, 1, err)
      call capnp_set_root(b, broot, err)
      call capnp_setp(broot, 0, aroot, err)
      call check_(error, err == CAPNP_OK, 'xmsg: setp clones')

      call capnp_serialize_bytes(b, bytes, err)
      call capnp_deserialize_bytes(bytes, r, err)
      q = capnp_root(r, err)
      q = capnp_getp(q, 0, err)
      call capnp_get_text(q, 0, s, err)
      call check_(error, s == 'foreign', 'xmsg: cloned text intact')
      call capnp_message_free(a)
      call capnp_message_free(b)
      call capnp_message_free(r)
   end subroutine t_cross_message_setp

   !> Old writer encoded List(UInt32); new reader wants List(Struct) where
   !> the value is field @0. Also List(Text) elements as one-pointer structs.
   subroutine t_list_upgrade_views(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: lst, el
      character(len=:), allocatable :: s
      integer :: err

      call capnp_message_init_builder(msg, err)
      lst = capnp_new_list(msg, CAPNP_SZ_FOUR, 2_int64, err)
      call capnp_list_set_i32(lst, 0_int64, 100_int32, err)
      call capnp_list_set_i32(lst, 1_int64, 200_int32, err)

      el = capnp_list_get_struct(lst, 1, err)
      call check_(error, err == CAPNP_OK .and. el%kind == CAPNP_PK_STRUCT, 'upgrade: view exists')
      call check_(error, capnp_get_i32(el, 0_int64) == 200_int32, 'upgrade: field @0 reads value')
      ! Beyond the element's bits reads default, never a neighbour.
      call check_(error, capnp_get_i64(el, 0_int64, default=5_int64) == 5_int64, &
                  'upgrade: oversize read yields default')

      lst = capnp_new_list(msg, CAPNP_SZ_PTR, 1_int64, err)
      call capnp_list_set_text(lst, 0, 'elem', err)
      el = capnp_list_get_struct(lst, 0, err)
      call check_(error, err == CAPNP_OK .and. el%pwords == 1, 'upgrade: ptr-list view')
      call capnp_get_text(el, 0, s, err)
      call check_(error, s == 'elem', 'upgrade: ptr view field @0')
      call capnp_message_free(msg)
   end subroutine t_list_upgrade_views

   !> Old writer encoded List(Struct); new reader wants primitives (field
   !> @0) or the first pointer.
   subroutine t_list_downgrade_views(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: lst, el, q
      character(len=:), allocatable :: s
      integer :: err, i

      call capnp_message_init_builder(msg, err)
      lst = capnp_new_composite_list(msg, 2_int64, 1, 1, err)
      do i = 0, 1
         el = capnp_list_get_struct(lst, i, err)
         call capnp_set_i32(el, 0_int64, int(1000 + i, int32), err)
         call capnp_set_text(el, 0, 'hello', err)
      end do

      call check_(error, capnp_list_get_i32(lst, 1_int64, err) == 1001_int32, &
                  'downgrade: composite as List(u32)')
      q = capnp_getp(lst, 0, err)
      call check_(error, err == CAPNP_OK .and. q%kind == CAPNP_PK_LIST, 'downgrade: first pointer')
      call capnp_get_text(lst, 0, s, err)
      call check_(error, s == 'hello', 'downgrade: composite as List(Text)')
      call capnp_message_free(msg)
   end subroutine t_list_downgrade_views

   subroutine t_u64(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root
      integer :: err
      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 1, 0, err)
      ! 0xDEADBEEFCAFEBABE as a two's-complement int64 bit pattern.
      call capnp_set_u64(root, 0_int64, -2401053089206453570_int64, err)
      call check_(error, err == CAPNP_OK, 'u64: set')
      call check_(error, capnp_get_u64(root, 0_int64) == -2401053089206453570_int64, 'u64: get')
      call capnp_message_free(msg)
   end subroutine t_u64

   subroutine t_list_of_text(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg, r
      type(capnp_ptr_t) :: root, lst
      integer(int8), allocatable :: bytes(:)
      character(len=:), allocatable :: s
      integer :: err

      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 0, 1, err)
      lst = capnp_new_list(msg, CAPNP_SZ_PTR, 3_int64, err)
      call capnp_list_set_text(lst, 0, 'alpha', err)
      call capnp_list_set_text(lst, 1, 'beta', err)
      call capnp_list_set_text(lst, 2, 'gamma', err)
      call capnp_setp(root, 0, lst, err)
      call capnp_set_root(msg, root, err)
      call capnp_serialize_bytes(msg, bytes, err)
      call capnp_deserialize_bytes(bytes, r, err)
      root = capnp_root(r, err)
      lst = capnp_getp(root, 0, err)
      call check_(error, capnp_list_len(lst) == 3_int64, 'ltext: len')
      call capnp_list_get_text(lst, 1, s, err)
      call check_(error, s == 'beta', 'ltext: element')
      call capnp_list_get_text(lst, 2, s, err)
      call check_(error, s == 'gamma', 'ltext: last element')
      call capnp_message_free(msg)
      call capnp_message_free(r)
   end subroutine t_list_of_text

   subroutine t_bulk_accessors(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: lst
      integer(int32), allocatable :: got(:)
      integer(int32) :: put(0:3)
      integer :: err
      call capnp_message_init_builder(msg, err)
      lst = capnp_new_list(msg, CAPNP_SZ_FOUR, 4_int64, err)
      put = [11_int32, 22_int32, 33_int32, 44_int32]
      call capnp_list_set_all_i32(lst, put, err)
      call check_(error, err == CAPNP_OK, 'bulk: set_all')
      call capnp_list_get_all_i32(lst, got, err)
      call check_(error, err == CAPNP_OK .and. size(got) == 4, 'bulk: get_all size')
      call check_(error, all(got == put), 'bulk: values round trip')
      ! Size mismatch is an argument error.
      call capnp_list_set_all_i32(lst, put(0:2), err)
      call check_(error, err == CAPNP_ERR_ARG, 'bulk: size mismatch rejected')
      call capnp_message_free(msg)
   end subroutine t_bulk_accessors

   !> Disown detaches a subtree (slot zeroed, storage intact); re-linking it
   !> elsewhere in the same message is adoption without copy.
   subroutine t_disown_adopt(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root, kid, orphan, back
      integer :: err
      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 0, 2, err)
      kid = capnp_new_struct(msg, 1, 0, err)
      call capnp_set_i64(kid, 0_int64, 555_int64, err)
      call capnp_setp(root, 0, kid, err)
      call capnp_set_root(msg, root, err)

      orphan = capnp_disown(root, 0, err)
      call check_(error, err == CAPNP_OK .and. orphan%kind == CAPNP_PK_STRUCT, 'orphan: disowned')
      back = capnp_getp(root, 0, err)
      call check_(error, err == CAPNP_OK .and. back%kind == CAPNP_PK_NULL, 'orphan: slot cleared')
      call capnp_setp(root, 1, orphan, err)
      call check_(error, err == CAPNP_OK, 'orphan: adopted in new slot')
      back = capnp_getp(root, 1, err)
      call check_(error, capnp_get_i64(back, 0_int64) == 555_int64, 'orphan: contents intact')
      call capnp_message_free(msg)
   end subroutine t_disown_adopt

   !> A view reader aliases the caller's buffer: mutating the buffer after
   !> capnp_deserialize_view must show through the reader (proof of no copy).
   subroutine t_zero_copy_view(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg, vr
      type(capnp_ptr_t) :: root, r
      integer(int8), allocatable, target :: bytes(:)
      integer :: err
      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 1, 0, err)
      call capnp_set_i32(root, 0_int64, 100_int32, err)
      call capnp_set_root(msg, root, err)
      call capnp_serialize_bytes(msg, bytes, err)
      call capnp_deserialize_view(bytes, vr, err)
      call check_(error, err == CAPNP_OK, 'view: deserializes')
      r = capnp_root(vr, err)
      call check_(error, capnp_get_i32(r, 0_int64) == 100_int32, 'view: reads value')
      ! Data word starts at byte 16 (8 header + 8 root pointer).
      bytes(16) = 101_int8
      call check_(error, capnp_get_i32(r, 0_int64) == 101_int32, 'view: aliases caller buffer')
      call capnp_message_free(vr) ! must not free the caller's buffer
      call check_(error, allocated(bytes) .and. bytes(16) == 101_int8, 'view: free leaves buffer')
      call capnp_message_free(msg)
   end subroutine t_zero_copy_view

   !> The incremental unpacker must reproduce whole-buffer capnp_unpack for
   !> every chunk split position of the spec vector plus escape runs.
   subroutine t_incremental_unpack(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_unpacker_t) :: u
      integer(int8), allocatable :: whole(:), inc(:), packed(:)
      integer(int8) :: src(0:31)
      integer(int64) :: outn, cut
      integer :: err, i
      ! Mixed content: spec-vector words, a zero run, a raw run.
      src = 0_int8
      src(0) = 8_int8
      src(4) = 3_int8
      src(6) = 2_int8
      do i = 16, 31
         src(i) = int(mod(i*7, 127) + 1, int8) ! fully nonzero -> raw run
      end do
      call capnp_pack(src, packed, err)
      call check_(error, err == CAPNP_OK, 'inc: packed source')
      call capnp_unpack(packed, whole, err)
      call check_(error, err == CAPNP_OK .and. size(whole) == 32 .and. &
                  all(whole == src), 'inc: whole-buffer reference')
      do cut = 1_int64, size(packed, kind=int64) - 1_int64
         u = capnp_unpacker_t()
         if (allocated(inc)) deallocate (inc)
         outn = 0_int64
         call capnp_unpack_push(u, packed(0:cut - 1), inc, outn, err)
         call check_(error, err == CAPNP_OK, 'inc: first chunk ok')
         call capnp_unpack_push(u, packed(cut:), inc, outn, err)
         call check_(error, err == CAPNP_OK, 'inc: second chunk ok')
         if (outn /= 32_int64 .or. .not. all(inc(0:outn - 1) == src)) then
            call check_(error, .false., 'inc: split reproduces source')
            print '(a,i0)', '  failing split at byte ', cut
            return
         end if
      end do
      call check_(error, .true., 'inc: all splits reproduce source')
   end subroutine t_incremental_unpack

   !> The incremental packer must equal whole-buffer capnp_pack for every
   !> split position over mixed content (zero runs, literal runs, sparse).
   subroutine t_incremental_pack(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_packer_t) :: pk
      integer(int8) :: src(0:47)
      integer(int8), allocatable :: whole(:), inc(:)
      integer(int64) :: outn, cut
      integer :: err, i
      src = 0_int8
      src(0) = 8_int8
      src(4) = 3_int8 ! sparse word
      do i = 16, 31
         src(i) = int(mod(i*5, 126) + 1, int8) ! two fully nonzero words
      end do
      ! words 4-5 stay zero (zero run at the tail)
      call capnp_pack(src, whole, err)
      call check_(error, err == CAPNP_OK, 'ipack: whole reference')
      do cut = 1_int64, 47_int64
         pk = capnp_packer_t()
         if (allocated(inc)) deallocate (inc)
         outn = 0_int64
         call capnp_pack_push(pk, src(0:cut - 1), inc, outn, err)
         call capnp_pack_push(pk, src(cut:), inc, outn, err)
         call capnp_pack_finish(pk, inc, outn, err)
         if (err /= CAPNP_OK .or. outn /= size(whole, kind=int64)) then
            call check_(error, .false., 'ipack: split size equals whole')
            print '(a,i0)', '  failing split at ', cut
            return
         end if
         if (.not. all(inc(0:outn - 1) == whole)) then
            call check_(error, .false., 'ipack: split bytes equal whole')
            print '(a,i0)', '  failing split at ', cut
            return
         end if
      end do
      call check_(error, .true., 'ipack: all splits byte-identical')
   end subroutine t_incremental_pack

   subroutine t_views_and_lengths(error)
      type(capnp_segment_t), pointer :: segs(:)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root
      integer(int8), pointer :: view(:), again(:)
      integer(int8) :: blob(0:3)
      integer(int8), allocatable :: later(:)
      integer(int64) :: byte_off
      integer :: err, n, seg_idx
      type(c_ptr) :: held
      type(capnp_builder_options_t) :: opt
      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 0, 2, err)
      call capnp_set_text(root, 0, 'hello', err)
      blob = [1_int8, 2_int8, 3_int8, 4_int8]
      call capnp_set_data(root, 1, blob, err)
      call check_(error, capnp_text_len(root, 0, err) == 5_int64, 'view: text_len')
      call capnp_get_text_view(root, 0, view, err)
      call check_(error, err == CAPNP_OK .and. associated(view), 'view: text view exists')
      call check_(error, size(view) == 5 .and. view(0) == int(iachar('h'), int8) .and. &
                  view(4) == int(iachar('o'), int8), 'view: text view chars')
      call capnp_get_data_view(root, 1, view, err)
      call check_(error, err == CAPNP_OK .and. associated(view), 'view: data view exists')
      call check_(error, size(view) == 4 .and. all(view == blob), 'view: data view bytes')
      allocate (later(0:19999))
      later = 7_int8
      do n = 1, 8
         call capnp_set_data(root, 0, later, err)
         call check_(error, err == CAPNP_OK, 'view: later segment')
      end do
      call check_(error, associated(view), 'view: data view survives later segments')
      if (associated(view)) then
         call check_(error, size(view) == 4 .and. all(view == blob), &
                     'view: data view bytes after later segments')
      end if
      deallocate (later)
      call capnp_message_free(msg)

      opt%first_segment_words = 1_int64
      opt%allocation_strategy = CAPNP_ALLOC_FIXED_SIZE
      call capnp_message_init_builder(msg, err, options=opt)
      call capnp_message_table(msg, segs)
      call capnp_seg_reserve(segs(1), 32_int64, err)
      call check_(error, err == CAPNP_OK, 'view: loose storage')
      call capnp_message_table(msg, segs)
      call capnp_seg_view(segs(1), view, msg)
      call check_(error, associated(view), 'view: loose view exists')
      if (associated(view)) then
         view(0) = 9_int8
         held = c_loc(view(0))
      end if
      do n = 1, 16
         call capnp_arena_alloc(msg, 1_int64, seg_idx, byte_off, err)
         call check_(error, err == CAPNP_OK, 'view: later loose-table segment')
         if (allocated(error)) exit
      end do
      call check_(error, msg%nsegs > 4, 'view: descriptor table grew')
      call check_(error, associated(view), 'view: loose view survives table growth')
      if (associated(view)) then
         call check_(error, view(0) == 9_int8, 'view: loose bytes after table growth')
         call capnp_message_table(msg, segs)
         call capnp_seg_view(segs(1), again, msg)
         if (associated(again)) then
            call check_(error, c_associated(held, c_loc(again(0))), &
                        'view: loose address after table growth')
         end if
      end if
      call capnp_message_free(msg)
   end subroutine t_views_and_lengths

   !> Two messages written back-to-back on one stream unit read in sequence
   !> without over-consuming.
   subroutine t_stream_unit(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: a, b, r1, r2
      type(capnp_ptr_t) :: root, q
      integer(int8), allocatable :: ba(:), bb(:)
      integer :: err, unit, ios
      call capnp_message_init_builder(a, err)
      root = capnp_new_struct(a, 1, 0, err)
      call capnp_set_i64(root, 0_int64, 111_int64, err)
      call capnp_set_root(a, root, err)
      call capnp_serialize_bytes(a, ba, err)
      call capnp_message_init_builder(b, err)
      root = capnp_new_struct(b, 1, 0, err)
      call capnp_set_i64(root, 0_int64, 222_int64, err)
      call capnp_set_root(b, root, err)
      call capnp_serialize_bytes(b, bb, err)
      open (newunit=unit, access='stream', form='unformatted', status='scratch', &
            action='readwrite', iostat=ios)
      call check_(error, ios == 0, 'stream: scratch file opens')
      if (ios /= 0) then
         call capnp_message_free(a)
         call capnp_message_free(b)
         return
      end if
      write (unit) ba, bb
      rewind (unit)
      call capnp_read_message_unit(unit, r1, err)
      call check_(error, err == CAPNP_OK, 'stream: first message reads')
      q = capnp_root(r1, err)
      call check_(error, capnp_get_i64(q, 0_int64) == 111_int64, 'stream: first value')
      call capnp_read_message_unit(unit, r2, err)
      call check_(error, err == CAPNP_OK, 'stream: second message reads')
      q = capnp_root(r2, err)
      call check_(error, capnp_get_i64(q, 0_int64) == 222_int64, 'stream: second value')
      close (unit, status='delete')
      call capnp_message_free(a)
      call capnp_message_free(b)
      call capnp_message_free(r1)
      call capnp_message_free(r2)
   end subroutine t_stream_unit

   !> Two packed messages back-to-back on one stream unit; the packed
   !> reader must stop at each message's exact last byte. The second
   !> message carries text so the packed stream mixes zero runs, partial
   !> tags, and literal runs across the boundary.
   subroutine t_packed_stream_unit(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: a, b, r1, r2
      type(capnp_ptr_t) :: root, q
      integer(int8), allocatable :: pa(:), pb(:)
      character(len=:), allocatable :: s
      integer :: err, unit, ios
      call capnp_message_init_builder(a, err)
      root = capnp_new_struct(a, 1, 0, err)
      call capnp_set_i64(root, 0_int64, 333_int64, err)
      call capnp_set_root(a, root, err)
      call capnp_serialize_packed_bytes(a, pa, err)
      call capnp_message_init_builder(b, err)
      root = capnp_new_struct(b, 1, 1, err)
      call capnp_set_i64(root, 0_int64, 444_int64, err)
      call capnp_set_text(root, 0, 'packed across the stream', err)
      call capnp_set_root(b, root, err)
      call capnp_serialize_packed_bytes(b, pb, err)
      call check_(error, err == CAPNP_OK, 'packed stream: built')
      open (newunit=unit, access='stream', form='unformatted', status='scratch', &
            action='readwrite', iostat=ios)
      call check_(error, ios == 0, 'packed stream: scratch file opens')
      if (ios /= 0) then
         call capnp_message_free(a)
         call capnp_message_free(b)
         return
      end if
      write (unit) pa, pb
      rewind (unit)
      call capnp_read_message_packed_unit(unit, r1, err)
      call check_(error, err == CAPNP_OK, 'packed stream: first message reads')
      q = capnp_root(r1, err)
      call check_(error, capnp_get_i64(q, 0_int64) == 333_int64, 'packed stream: first value')
      call capnp_read_message_packed_unit(unit, r2, err)
      call check_(error, err == CAPNP_OK, 'packed stream: second message reads')
      q = capnp_root(r2, err)
      call check_(error, capnp_get_i64(q, 0_int64) == 444_int64, 'packed stream: second value')
      call capnp_get_text(q, 0, s, err)
      call check_(error, err == CAPNP_OK .and. s == 'packed across the stream', &
                  'packed stream: second text')
      close (unit, status='delete')
      call capnp_message_free(a)
      call capnp_message_free(b)
      call capnp_message_free(r1)
      call capnp_message_free(r2)
   end subroutine t_packed_stream_unit

   !> totalSize accounting: root (1+3) + 'copy me' text (1 word incl NUL)
   !> + kid struct (1+0) + List(Int32) x3 (2 words) = 8 words.
   subroutine t_total_size(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: a
      type(capnp_ptr_t) :: root, kid, lst
      integer(int64) :: words
      integer :: err, i

      call capnp_message_init_builder(a, err)
      root = capnp_new_struct(a, 1, 3, err)
      call capnp_set_i64(root, 0_int64, 41_int64, err)
      call capnp_set_text(root, 0, 'copy me', err)
      kid = capnp_new_struct(a, 1, 0, err)
      call capnp_set_i32(kid, 0_int64, 7_int32, err)
      call capnp_setp(root, 1, kid, err)
      lst = capnp_new_list(a, CAPNP_SZ_FOUR, 3_int64, err)
      do i = 0, 2
         call capnp_list_set_i32(lst, int(i, int64), int(i*11, int32), err)
      end do
      call capnp_setp(root, 2, lst, err)
      call capnp_set_root(a, root, err)
      call check_(error, err == CAPNP_OK, 'total size: built')

      words = capnp_total_size(root, err)
      call check_(error, err == CAPNP_OK .and. words == 8_int64, 'total size: 8 words')
      words = capnp_total_size(kid, err)
      call check_(error, words == 1_int64, 'total size: leaf struct')
      words = capnp_total_size(lst, err)
      call check_(error, words == 2_int64, 'total size: primitive list')
      call capnp_message_free(a)
   end subroutine t_total_size

   !> Bit-list copy clears bits past the element count. The source body is
   !> all ones, so the tail of a partial last byte is ones. The copy keeps
   !> the data bits and writes zero in the rest of that byte, and in any
   !> padding past it. Framed source and copy bytes are what Cap'n Proto
   !> 1.4.0 writes for the same messages (layout.c++ setListPointer,
   !> lines 1868-1874).
   subroutine t_bit_list_copy_mask(error)
      type(error_type), allocatable, intent(out) :: error
      integer(int64) :: counts(9)
      integer :: k

      counts = [0_int64, 1_int64, 3_int64, 7_int64, 8_int64, 9_int64, &
                63_int64, 64_int64, 65_int64]
      do k = 1, size(counts)
         call check_bit_copy(error, counts(k))
         if (allocated(error)) return
      end do
      call check_other_lists_unmasked(error)
   end subroutine t_bit_list_copy_mask

   subroutine check_bit_copy(error, n)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:), capnp__sb2(:)
      type(error_type), allocatable, intent(inout) :: error
      integer(int64), intent(in) :: n
      type(capnp_message_t), target :: src, dst
      type(capnp_ptr_t) :: lst, copied
      integer(int8), allocatable :: src_bytes(:), dst_bytes(:)
      integer(int64) :: nwords, nb, j, i, rem
      integer :: err, bit, tail
      character(len=4) :: tag
      logical :: sb, cb

      write (tag, '(i0)') n
      call capnp_message_init_builder(src, err)
      lst = capnp_new_list(src, CAPNP_SZ_BIT, n, err)
      call check_(error, err == CAPNP_OK, 'bit-list '//trim(tag)//' alloc')
      if (allocated(error)) then
         call capnp_message_free(src)
         return
      end if
      nwords = (n + 63_int64)/64_int64
      nb = (n + 7_int64)/8_int64
      if (nwords > 0_int64) then
         call capnp_message_table(src, capnp__s1)
         call capnp_seg_view(capnp__s1(lst%seg), capnp__sb1, src)
         capnp__sb1(lst%off:lst%off + nwords*8_int64 - 1_int64) = -1_int8
      end if
      call capnp_set_root(src, lst, err)
      call capnp_serialize_bytes(src, src_bytes, err)
      call check_(error, err == CAPNP_OK, 'bit-list '//trim(tag)//' source framed')
      if (.not. allocated(error)) then
         call check_(error, wire_is(src_bytes, ref_hex(n, .false.)), &
                     'bit-list '//trim(tag)//' source matches 1.4.0')
      end if
      if (allocated(error)) then
         call capnp_message_free(src)
         return
      end if
      ! Trailing bits of the source, past the element count, are ones.
      rem = mod(n, 8_int64)
      if (rem /= 0_int64) then
         call capnp_message_table(src, capnp__s1)
         call capnp_seg_view(capnp__s1(lst%seg), capnp__sb1, src)
         tail = cp_u8(capnp__sb1(lst%off + nb - 1_int64))
         do bit = int(rem), 7
            call check_(error, btest(tail, bit), &
                        'bit-list '//trim(tag)//' source tail bit')
         end do
      end if
      if (nwords > 0_int64) then
         do j = nb, nwords*8_int64 - 1_int64
            call capnp_message_table(src, capnp__s1)
            call capnp_seg_view(capnp__s1(lst%seg), capnp__sb1, src)
            call check_(error, cp_u8(capnp__sb1(lst%off + j)) == 255, &
                        'bit-list '//trim(tag)//' source pad is ones')
         end do
      end if
      if (allocated(error)) then
         call capnp_message_free(src)
         return
      end if

      call capnp_message_init_builder(dst, err)
      copied = capnp_copy(dst, lst, err)
      call check_(error, err == CAPNP_OK, 'bit-list '//trim(tag)//' copy')
      if (allocated(error)) then
         call capnp_message_free(src)
         call capnp_message_free(dst)
         return
      end if
      call capnp_set_root(dst, copied, err)
      do i = 0_int64, n - 1_int64
         sb = capnp_list_get_bool(lst, i, err)
         cb = capnp_list_get_bool(copied, i, err)
         call check_(error, err == CAPNP_OK .and. sb .and. (sb .eqv. cb), &
                     'bit-list '//trim(tag)//' data bit')
         if (allocated(error)) exit
      end do
      if (rem /= 0_int64) then
         call capnp_message_table(dst, capnp__s1)
         call capnp_seg_view(capnp__s1(copied%seg), capnp__sb2, dst)
         tail = cp_u8(capnp__sb2(copied%off + nb - 1_int64))
         do bit = int(rem), 7
            call check_(error, .not. btest(tail, bit), &
                        'bit-list '//trim(tag)//' copy tail bit')
         end do
         do bit = 0, int(rem) - 1
            call check_(error, btest(tail, bit), &
                        'bit-list '//trim(tag)//' copy data bit in tail byte')
         end do
      end if
      if (nwords > 0_int64) then
         do j = nb, nwords*8_int64 - 1_int64
            call capnp_message_table(dst, capnp__s1)
            call capnp_seg_view(capnp__s1(copied%seg), capnp__sb2, dst)
            call check_(error, cp_u8(capnp__sb2(copied%off + j)) == 0, &
                        'bit-list '//trim(tag)//' copy pad is zero')
         end do
      end if
      call capnp_serialize_bytes(dst, dst_bytes, err)
      call check_(error, err == CAPNP_OK, 'bit-list '//trim(tag)//' copy framed')
      if (.not. allocated(error)) then
         call check_(error, wire_is(dst_bytes, ref_hex(n, .true.)), &
                     'bit-list '//trim(tag)//' copy matches 1.4.0')
      end if
      call capnp_message_free(src)
      call capnp_message_free(dst)
   end subroutine check_bit_copy

   !> A non-bit list whose element count is not a multiple of eight keeps
   !> every byte. The bit-list mask does not apply to it.
   subroutine check_other_lists_unmasked(error)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:), capnp__sb2(:)
      type(error_type), allocatable, intent(inout) :: error
      type(capnp_message_t), target :: src, dst
      type(capnp_ptr_t) :: lst, copied
      integer :: err, i

      call capnp_message_init_builder(src, err)
      lst = capnp_new_list(src, CAPNP_SZ_BYTE, 3_int64, err)
      call capnp_message_table(src, capnp__s1)
      call capnp_seg_view(capnp__s1(lst%seg), capnp__sb1, src)
      capnp__sb1(lst%off:lst%off + 2_int64) = -1_int8
      call capnp_message_init_builder(dst, err)
      copied = capnp_copy(dst, lst, err)
      call check_(error, err == CAPNP_OK, 'byte-list copy')
      if (.not. allocated(error)) then
         do i = 0, 2
            call capnp_message_table(dst, capnp__s1)
            call capnp_seg_view(capnp__s1(copied%seg), capnp__sb2, dst)
            call check_(error, &
                        cp_u8(capnp__sb2(copied%off + int(i, int64))) == 255, &
                        'byte-list copy keeps 255')
         end do
      end if
      call capnp_message_free(src)
      call capnp_message_free(dst)
      if (allocated(error)) return

      call capnp_message_init_builder(src, err)
      lst = capnp_new_list(src, CAPNP_SZ_FOUR, 1_int64, err)
      call capnp_list_set_i32(lst, 0_int64, -1_int32, err)
      call capnp_message_init_builder(dst, err)
      copied = capnp_copy(dst, lst, err)
      call check_(error, err == CAPNP_OK, 'i32-list copy')
      if (.not. allocated(error)) then
         call check_(error, capnp_list_get_i32(copied, 0_int64, err) == -1_int32, &
                     'i32-list copy keeps all bits')
      end if
      call capnp_message_free(src)
      call capnp_message_free(dst)
   end subroutine check_other_lists_unmasked

   !> Framed bytes from Cap'n Proto 1.4.0 for a root bit list of `n`
   !> elements. `copied` selects the masked copy; otherwise the source,
   !> whose list body is all ones.
   pure function ref_hex(n, copied) result(hex)
      integer(int64), intent(in) :: n
      logical, intent(in) :: copied
      character(len=:), allocatable :: hex
      hex = ''
      select case (n)
      case (0_int64)
         hex = '00000000010000000100000001000000'
      case (1_int64)
         if (copied) then
            hex = '000000000200000001000000090000000100000000000000'
         else
            hex = '00000000020000000100000009000000ffffffffffffffff'
         end if
      case (3_int64)
         if (copied) then
            hex = '000000000200000001000000190000000700000000000000'
         else
            hex = '00000000020000000100000019000000ffffffffffffffff'
         end if
      case (7_int64)
         if (copied) then
            hex = '000000000200000001000000390000007f00000000000000'
         else
            hex = '00000000020000000100000039000000ffffffffffffffff'
         end if
      case (8_int64)
         if (copied) then
            hex = '00000000020000000100000041000000ff00000000000000'
         else
            hex = '00000000020000000100000041000000ffffffffffffffff'
         end if
      case (9_int64)
         if (copied) then
            hex = '00000000020000000100000049000000ff01000000000000'
         else
            hex = '00000000020000000100000049000000ffffffffffffffff'
         end if
      case (63_int64)
         if (copied) then
            hex = '000000000200000001000000f9010000ffffffffffffff7f'
         else
            hex = '000000000200000001000000f9010000ffffffffffffffff'
         end if
      case (64_int64)
         if (copied) then
            hex = '00000000020000000100000001020000ffffffffffffffff'
         else
            hex = '00000000020000000100000001020000ffffffffffffffff'
         end if
      case (65_int64)
         if (copied) then
            hex = '00000000030000000100000009020000' // &
                  'ffffffffffffffff0100000000000000'
         else
            hex = '00000000030000000100000009020000' // &
                  'ffffffffffffffffffffffffffffffff'
         end if
      end select
   end function ref_hex

   pure function wire_is(got, hex) result(ok)
      integer(int8), intent(in) :: got(:)
      character(len=*), intent(in) :: hex
      logical :: ok
      integer :: i, b, hi, lo
      character(len=*), parameter :: digits = '0123456789abcdef'
      ok = size(got)*2 == len(hex)
      if (.not. ok) return
      do i = 1, size(got)
         b = cp_u8(got(lbound(got, 1) + i - 1))
         hi = index(digits, hex(2*i - 1:2*i - 1)) - 1
         lo = index(digits, hex(2*i:2*i)) - 1
         if (hi < 0 .or. lo < 0 .or. b /= hi*16 + lo) then
            ok = .false.
            return
         end if
      end do
   end function wire_is

   subroutine t_bulk_list_copy(error)
      type(error_type), allocatable, intent(out) :: error
      call bulk_round_ints(error)
      call bulk_round_floats(error)
      call bulk_round_bool(error)
      call bulk_slices(error)
      call bulk_stride_views(error)
      call bulk_reject(error)
      call bulk_empty_lists(error)
      call bulk_far_and_limit(error)
      call bulk_ten_million(error)
   end subroutine t_bulk_list_copy

   subroutine save_wire(msg, snap)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_message_t), intent(in) :: msg
      integer(int8), allocatable, intent(out) :: snap(:)
      integer(int64) :: n, at
      integer :: k
      n = 0_int64
      call capnp_message_table(msg, capnp__s1)
      if (associated(capnp__s1)) then
         do k = 1, msg%nsegs
            call capnp_message_table(msg, capnp__s1)
            n = n + max(0_int64, capnp__s1(k)%len)
         end do
      end if
      if (n == 0_int64) then
         allocate (snap(0:-1))
         return
      end if
      allocate (snap(0:n - 1))
      at = 0_int64
      do k = 1, msg%nsegs
         call capnp_message_table(msg, capnp__s1)
         if (capnp__s1(k)%len <= 0_int64) cycle
         call capnp_message_table(msg, capnp__s1)
         call capnp_seg_view(capnp__s1(k), capnp__sb1, msg)
         call capnp_message_table(msg, capnp__s1)
         snap(at:at + capnp__s1(k)%len - 1) = capnp__sb1(0:capnp__s1(k)%len - 1)
         call capnp_message_table(msg, capnp__s1)
         at = at + capnp__s1(k)%len
      end do
   end subroutine save_wire

   function wire_same(msg, snap) result(ok)
      type(capnp_message_t), intent(in) :: msg
      integer(int8), intent(in) :: snap(0:)
      logical :: ok
      integer(int8), allocatable :: now(:)
      call save_wire(msg, now)
      ok = size(now) == size(snap)
      if (ok .and. size(snap) > 0) ok = all(now == snap)
   end function wire_same

   subroutine unread_at(msg, seg, off, p)
      type(capnp_message_t), intent(inout), target :: msg
      integer, intent(in) :: seg
      integer(int64), intent(in) :: off
      type(capnp_ptr_t), intent(out) :: p
      p = capnp_ptr_t()
      p%msg => msg
      p%live_gen = msg%live_gen
      p%seg = seg
      p%off = off
      p%depth = 0
      ! -2 marks a wire word that the next read opens.
      p%esize = -2
   end subroutine unread_at

   subroutine bulk_round_ints(error)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:), capnp__sb2(:)
      type(error_type), allocatable, intent(inout) :: error
      type(capnp_message_t), target :: msg, elem
      type(capnp_ptr_t) :: lst, other, st
      integer(int64) :: s64(0:3), g64(0:3), one(0:0), none(0:-1)
      integer(int32) :: s32(0:3), g32(0:3)
      integer(int16) :: s16(0:3), g16(0:3)
      integer(int8) :: s8(0:3), g8(0:3)
      integer(int8) :: body_a(0:31), body_b(0:31)
      integer :: err, i
      s64 = [-2_int64, 0_int64, 1_int64, 4294967299_int64]
      s32 = [-2147483647_int32, -2_int32, 0_int32, 2147483647_int32]
      s16 = [-huge(0_int16) - 1_int16, -2_int16, 257_int16, huge(0_int16)]
      s8 = [-huge(0_int8) - 1_int8, -1_int8, 0_int8, huge(0_int8)]

      call capnp_message_init_builder(elem, err)
      other = capnp_new_list(elem, CAPNP_SZ_EIGHT, 4_int64, err)
      do i = 0, 3
         call capnp_list_set_i64(other, int(i, int64), s64(i), err)
      end do
      call capnp_message_init_builder(msg, err)
      lst = capnp_new_list(msg, CAPNP_SZ_EIGHT, 4_int64, err)
      call capnp_list_set_items_i64(lst, s64, err)
      call check_(error, err == CAPNP_OK, 'i64: set items')
      call capnp_message_table(elem, capnp__s1)
      call capnp_seg_view(capnp__s1(other%seg), capnp__sb1, elem)
      body_a = capnp__sb1(other%off:other%off + 31)
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(lst%seg), capnp__sb2, msg)
      body_b = capnp__sb2(lst%off:lst%off + 31)
      call check_(error, all(body_a == body_b), 'i64: bytes match element sets')
      call capnp_list_get_items_i64(lst, g64, err)
      call check_(error, err == CAPNP_OK .and. all(g64 == s64), 'i64: get items')
      call check_(error, capnp_list_get_i64(lst, 3_int64, err) == s64(3), &
                  'i64: element read after bulk set')
      call capnp_list_set_all_i64(lst, s64, err)
      call check_(error, err == CAPNP_OK, 'i64: set_all')
      call capnp_message_free(elem)

      call capnp_message_free(msg)
      call capnp_message_init_builder(msg, err)
      lst = capnp_new_list(msg, CAPNP_SZ_FOUR, 4_int64, err)
      call capnp_list_set_items_i32(lst, s32, err)
      call capnp_list_get_items_i32(lst, g32, err)
      call check_(error, err == CAPNP_OK .and. all(g32 == s32), 'i32: round trip')
      call check_(error, capnp_list_get_i32(lst, 0_int64, err) == s32(0), &
                  'i32: element read')

      call capnp_message_free(msg)
      call capnp_message_init_builder(msg, err)
      lst = capnp_new_list(msg, CAPNP_SZ_TWO, 4_int64, err)
      call capnp_list_set_items_i16(lst, s16, err)
      call capnp_list_get_items_i16(lst, g16, err)
      call check_(error, err == CAPNP_OK .and. all(g16 == s16), 'i16: round trip')
      call check_(error, capnp_list_get_i16(lst, 1_int64, err) == s16(1), &
                  'i16: element read')

      call capnp_message_free(msg)
      call capnp_message_init_builder(msg, err)
      lst = capnp_new_list(msg, CAPNP_SZ_BYTE, 4_int64, err)
      call capnp_list_set_items_i8(lst, s8, err)
      call capnp_list_get_items_i8(lst, g8, err)
      call check_(error, err == CAPNP_OK .and. all(g8 == s8), 'i8: round trip')
      call check_(error, capnp_list_get_i8(lst, 0_int64, err) == s8(0), &
                  'i8: element read')

      call capnp_message_free(msg)
      call capnp_message_init_builder(msg, err)
      lst = capnp_new_list(msg, CAPNP_SZ_EIGHT, 0_int64, err)
      call capnp_list_get_items_i64(lst, none, err)
      call check_(error, err == CAPNP_OK, 'i64: empty get')
      call capnp_list_set_items_i64(lst, none, err)
      call check_(error, err == CAPNP_OK, 'i64: empty set')
      call capnp_list_set_all_i64(lst, none, err)
      call check_(error, err == CAPNP_OK, 'i64: empty set_all')
      st = capnp_new_struct(msg, 1, 0, err)
      call capnp_list_set_all_i64(st, none, err)
      call check_(error, err == CAPNP_OK, 'i64: empty set_all on a struct')
      one = -9_int64
      call capnp_list_get_slice_i64(lst, 0_int64, 0_int64, one, err)
      call check_(error, err == CAPNP_OK .and. one(0) == -9_int64, &
                  'i64: count 0 leaves the caller array')
      call capnp_message_free(msg)
   end subroutine bulk_round_ints

   subroutine bulk_round_floats(error)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:), capnp__sb2(:)
      type(error_type), allocatable, intent(inout) :: error
      type(capnp_message_t), target :: msg, elem
      type(capnp_ptr_t) :: lst, other
      real(real64) :: s64(0:3), g64(0:3)
      real(real32) :: s32(0:3), g32(0:3)
      integer(int8) :: body_a(0:31), body_b(0:31)
      integer :: err, i
      s64 = [-1.5_real64, 0.0_real64, 2.25_real64, 1099511627776.0_real64]
      s32 = [-1.5_real32, 0.0_real32, 2.25_real32, -0.5_real32]
      call capnp_message_init_builder(elem, err)
      other = capnp_new_list(elem, CAPNP_SZ_EIGHT, 4_int64, err)
      do i = 0, 3
         call capnp_list_set_f64(other, int(i, int64), s64(i), err)
      end do
      call capnp_message_init_builder(msg, err)
      lst = capnp_new_list(msg, CAPNP_SZ_EIGHT, 4_int64, err)
      call capnp_list_set_items_f64(lst, s64, err)
      call check_(error, err == CAPNP_OK, 'f64: set items')
      call capnp_message_table(elem, capnp__s1)
      call capnp_seg_view(capnp__s1(other%seg), capnp__sb1, elem)
      body_a = capnp__sb1(other%off:other%off + 31)
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(lst%seg), capnp__sb2, msg)
      body_b = capnp__sb2(lst%off:lst%off + 31)
      call check_(error, all(body_a == body_b), 'f64: bytes match element sets')
      call capnp_list_get_items_f64(lst, g64, err)
      call check_(error, err == CAPNP_OK .and. all(g64 == s64), 'f64: get items')
      call check_(error, capnp_list_get_f64(lst, 3_int64, err) == s64(3), &
                  'f64: element read after bulk set')
      call capnp_message_free(elem)
      call capnp_message_free(msg)

      call capnp_message_init_builder(msg, err)
      lst = capnp_new_list(msg, CAPNP_SZ_FOUR, 4_int64, err)
      call capnp_list_set_items_f32(lst, s32, err)
      call capnp_list_get_items_f32(lst, g32, err)
      call check_(error, err == CAPNP_OK .and. all(g32 == s32), 'f32: round trip')
      call check_(error, capnp_list_get_f32(lst, 0_int64, err) == s32(0), &
                  'f32: element read')
      call capnp_message_free(msg)
   end subroutine bulk_round_floats

   subroutine bulk_round_bool(error)
      type(error_type), allocatable, intent(inout) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: lst
      logical :: src(0:15), got(0:15), mid(0:3), hold(0:15)
      integer :: err, i
      logical :: bit
      src = .false.
      src(0) = .true.
      src(1) = .true.
      src(7) = .true.
      src(8) = .true.
      src(15) = .true.
      call capnp_message_init_builder(msg, err)
      lst = capnp_new_list(msg, CAPNP_SZ_BIT, 16_int64, err)
      call capnp_list_set_items_bool(lst, src, err)
      call check_(error, err == CAPNP_OK, 'bool: set items')
      call capnp_list_get_items_bool(lst, got, err)
      call check_(error, err == CAPNP_OK .and. all(got .eqv. src), 'bool: get items')
      call check_(error, capnp_list_get_bool(lst, 8_int64, err) .eqv. .true., &
                  'bool: element read')
      mid = [.false., .true., .true., .false.]
      call capnp_list_set_slice_bool(lst, 4_int64, 4_int64, mid, err)
      call check_(error, err == CAPNP_OK, 'bool: set slice')
      call check_(error, capnp_list_get_bool(lst, 3_int64, err) .eqv. src(3), &
                  'bool: bit before the slice stays')
      call check_(error, capnp_list_get_bool(lst, 5_int64, err) .eqv. .true., &
                  'bool: slice bit')
      call check_(error, capnp_list_get_bool(lst, 8_int64, err) .eqv. .true., &
                  'bool: bit after the slice stays')
      call capnp_list_set_all_bool(lst, src, err)
      call check_(error, err == CAPNP_OK, 'bool: set_all')
      call capnp_message_free(msg)

      call capnp_message_init_builder(msg, err)
      lst = capnp_new_list(msg, CAPNP_SZ_BYTE, 16_int64, err)
      call capnp_list_set_i8(lst, 0_int64, -91_int8, err)
      call capnp_list_set_i8(lst, 1_int64, 60_int8, err)
      call capnp_list_get_items_bool(lst, hold, err)
      call check_(error, err == CAPNP_OK, 'bool: byte list get')
      do i = 0, 15
         bit = capnp_list_get_bool(lst, int(i, int64), err)
         if (err /= CAPNP_OK .or. (hold(i) .neqv. bit)) then
            call check_(error, .false., 'bool: byte list matches element get')
            exit
         end if
      end do
      call capnp_message_free(msg)
   end subroutine bulk_round_bool

   subroutine bulk_slices(error)
      type(error_type), allocatable, intent(inout) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: lst
      integer(int64) :: src(0:4), got(0:1), wide(0:6), back(0:3)
      integer(int64) :: pad(0:3)
      integer :: err
      src = [10_int64, 20_int64, 30_int64, 40_int64, 50_int64]
      call capnp_message_init_builder(msg, err)
      lst = capnp_new_list(msg, CAPNP_SZ_EIGHT, 5_int64, err)
      call capnp_list_set_items_i64(lst, src, err)
      call capnp_list_get_slice_i64(lst, 1_int64, 2_int64, got, err)
      call check_(error, err == CAPNP_OK .and. all(got == [20_int64, 30_int64]), &
                  'slice: get middle')
      pad = [-9_int64, -9_int64, -9_int64, -9_int64]
      call capnp_list_get_slice_i64(lst, 4_int64, 1_int64, pad, err)
      call check_(error, err == CAPNP_OK .and. pad(0) == 50_int64, 'slice: count 1')
      call check_(error, all(pad(1:3) == -9_int64), 'slice: tail of the caller array stays')
      pad = [-9_int64, -9_int64, -9_int64, -9_int64]
      call capnp_list_get_slice_i64(lst, 5_int64, 0_int64, pad, err)
      call check_(error, err == CAPNP_OK .and. all(pad == -9_int64), &
                  'slice: count 0 at the length')
      call capnp_list_get_slice_i64(lst, 0_int64, 0_int64, pad, err)
      call check_(error, err == CAPNP_OK .and. all(pad == -9_int64), &
                  'slice: count 0 at the start')
      wide = [1_int64, 9_int64, 2_int64, 9_int64, 3_int64, 9_int64, 4_int64]
      call capnp_message_free(msg)
      call capnp_message_init_builder(msg, err)
      lst = capnp_new_list(msg, CAPNP_SZ_EIGHT, 4_int64, err)
      call capnp_list_set_slice_i64(lst, 0_int64, 4_int64, wide(0:6:2), err)
      call check_(error, err == CAPNP_OK, 'slice: noncontiguous set')
      call capnp_list_get_items_i64(lst, back, err)
      call check_(error, all(back == [1_int64, 2_int64, 3_int64, 4_int64]), &
                  'slice: noncontiguous values')
      call capnp_message_free(msg)
   end subroutine bulk_slices

   subroutine bulk_stride_views(error)
      type(error_type), allocatable, intent(inout) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: lst, el, kid
      integer(int64) :: s64(0:2)
      integer(int32) :: g32(0:2), lo(0:2)
      integer :: err, i
      integer(int32) :: elem
      s64 = [1_int64, -2_int64, 4294967299_int64]
      call capnp_message_init_builder(msg, err)
      lst = capnp_new_list(msg, CAPNP_SZ_EIGHT, 3_int64, err)
      call capnp_list_set_items_i64(lst, s64, err)
      call capnp_list_get_items_i32(lst, g32, err)
      call check_(error, err == CAPNP_OK, 'wide: i32 get from i64 list')
      do i = 0, 2
         elem = capnp_list_get_i32(lst, int(i, int64), err)
         if (err /= CAPNP_OK .or. g32(i) /= elem) then
            call check_(error, .false., 'wide: i32 bulk matches element get')
            exit
         end if
      end do
      call capnp_message_free(msg)

      call capnp_message_init_builder(msg, err)
      lst = capnp_new_composite_list(msg, 3_int64, 2, 1, err)
      do i = 0, 2
         call capnp_list_set_i64(lst, int(i, int64), s64(i), err)
         el = capnp_list_get_struct(lst, i, err)
         kid = capnp_new_struct(msg, 1, 0, err)
         call capnp_set_i32(kid, 0_int64, int(100 + i, int32), err)
         call capnp_setp(el, 0, kid, err)
      end do
      lo = [7_int32, 8_int32, 9_int32]
      call capnp_list_set_items_i32(lst, lo, err)
      call check_(error, err == CAPNP_OK, 'composite: set i32 items')
      call check_(error, capnp_list_get_i32(lst, 1_int64, err) == 8_int32, &
                  'composite: low word')
      el = capnp_list_get_struct(lst, 1, err)
      kid = capnp_getp(el, 0, err)
      call check_(error, err == CAPNP_OK .and. capnp_get_i32(kid, 0_int64) == 101_int32, &
                  'composite: pointer word stays')
      call capnp_message_free(msg)
   end subroutine bulk_stride_views

   subroutine bulk_empty_lists(error)
      type(error_type), allocatable, intent(inout) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: st, nul, vd
      integer(int64), allocatable :: all64(:)
      integer(int64) :: none(0:-1), one(0:0)
      real(real64) :: nonef(0:-1)
      logical :: noneb(0:-1), oneb(0:0)
      integer :: err, e1
      call capnp_message_init_builder(msg, err)
      st = capnp_new_struct(msg, 1, 1, err)
      nul = capnp_getp(st, 0, err)
      call check_(error, err == CAPNP_OK .and. capnp_list_len(nul) == 0_int64, &
                  'empty: unset pointer has length 0')
      call capnp_list_get_all_i64(nul, all64, e1)
      call capnp_list_get_items_i64(nul, none, err)
      call check_(error, e1 == CAPNP_OK .and. err == CAPNP_OK, 'empty: null get_items matches get_all')
      call capnp_list_set_items_i64(nul, none, err)
      call check_(error, err == CAPNP_OK, 'empty: null set_items')
      call capnp_list_get_items_f64(nul, nonef, err)
      call check_(error, err == CAPNP_OK, 'empty: null get_items f64')
      call capnp_list_get_items_bool(nul, noneb, err)
      call check_(error, err == CAPNP_OK, 'empty: null get_items bool')
      call capnp_list_set_items_bool(nul, noneb, err)
      call check_(error, err == CAPNP_OK, 'empty: null set_items bool')
      one = -4_int64
      call capnp_list_get_slice_i64(nul, 0_int64, 0_int64, one, err)
      call check_(error, err == CAPNP_OK .and. one(0) == -4_int64, 'empty: null zero slice')
      call capnp_list_set_slice_i64(nul, 0_int64, 0_int64, one, err)
      call check_(error, err == CAPNP_OK, 'empty: null zero set slice')
      oneb = .true.
      call capnp_list_get_slice_bool(nul, 0_int64, 0_int64, oneb, err)
      call check_(error, err == CAPNP_OK .and. oneb(0), 'empty: null zero bool slice')
      call capnp_list_get_slice_i64(nul, 0_int64, 1_int64, one, err)
      call check_(error, err == CAPNP_ERR_KIND .and. one(0) == -4_int64, &
                  'empty: null positive count is a kind error')
      call capnp_list_get_items_i64(nul, one, err)
      call check_(error, err == CAPNP_ERR_KIND, 'empty: null with a nonempty array')
      vd = capnp_new_list(msg, CAPNP_SZ_VOID, 0_int64, err)
      call capnp_list_get_all_i64(vd, all64, e1)
      call capnp_list_get_items_i64(vd, none, err)
      call check_(error, e1 == CAPNP_OK .and. err == CAPNP_OK, 'empty: void list matches get_all')
      call capnp_message_free(msg)
   end subroutine bulk_empty_lists

   subroutine bulk_reject(error)
      type(error_type), allocatable, intent(inout) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: lst, st, ptrs
      integer(int64) :: keep(0:3), short1(0:0), three(0:2)
      integer(int8), allocatable :: before(:)
      integer :: err, e1
      integer(int64) :: v
      keep = [4_int64, 5_int64, 6_int64, 7_int64]
      call capnp_message_init_builder(msg, err)
      lst = capnp_new_list(msg, CAPNP_SZ_EIGHT, 4_int64, err)
      call capnp_list_set_items_i64(lst, keep, err)
      st = capnp_new_struct(msg, 1, 0, err)
      three = [-3_int64, -3_int64, -3_int64]
      call save_wire(msg, before)
      call capnp_list_get_items_i64(st, three, err)
      v = capnp_list_get_i64(st, 0_int64, e1)
      call check_(error, err == e1 .and. err == CAPNP_ERR_KIND, 'reject: struct kind')
      call check_(error, all(three == -3_int64) .and. wire_same(msg, before), &
                  'reject: struct leaves arrays and bytes')
      ptrs = capnp_new_list(msg, CAPNP_SZ_PTR, 3_int64, err)
      call save_wire(msg, before)
      three = [-3_int64, -3_int64, -3_int64]
      call capnp_list_set_items_i64(ptrs, three, err)
      call capnp_list_set_i64(ptrs, 0_int64, 1_int64, e1)
      call check_(error, err == e1 .and. err == CAPNP_ERR_KIND, 'reject: pointer list')
      call check_(error, wire_same(msg, before), 'reject: pointer list bytes')
      short1 = -5_int64
      call save_wire(msg, before)
      call capnp_list_get_slice_i64(lst, 0_int64, 3_int64, short1, err)
      v = capnp_list_get_i64(lst, 0_int64, e1)
      call check_(error, err == CAPNP_ERR_ARG .and. e1 == CAPNP_OK, &
                  'reject: short array')
      call check_(error, short1(0) == -5_int64 .and. wire_same(msg, before), &
                  'reject: short array writes nothing')
      call save_wire(msg, before)
      call capnp_list_set_slice_i64(lst, 2_int64, 3_int64, three, err)
      v = capnp_list_get_i64(lst, 4_int64, e1)
      call check_(error, err == CAPNP_ERR_BOUNDS .and. e1 == CAPNP_ERR_BOUNDS, &
                  'reject: slice past the end')
      call check_(error, wire_same(msg, before), 'reject: past-end bytes')
      call check_(error, capnp_list_get_i64(lst, 2_int64, e1) == keep(2), &
                  'reject: earlier element stays')
      call capnp_list_get_slice_i64(lst, -1_int64, 1_int64, three, err)
      v = capnp_list_get_i64(lst, -1_int64, e1)
      call check_(error, err == e1 .and. err == CAPNP_ERR_BOUNDS, 'reject: negative offset')
      call capnp_list_get_slice_i64(lst, 0_int64, -1_int64, three, err)
      call check_(error, err == CAPNP_ERR_ARG, 'reject: negative count')
      call capnp_list_get_slice_i64(lst, 5_int64, 0_int64, three, err)
      call check_(error, err == CAPNP_ERR_BOUNDS, 'reject: count 0 past the length')
      lst%frozen = .true.
      call save_wire(msg, before)
      call capnp_list_set_items_i64(lst, keep, err)
      call capnp_list_set_i64(lst, 0_int64, 1_int64, e1)
      call check_(error, err == e1 .and. err == CAPNP_ERR_ARG, 'reject: frozen')
      call check_(error, wire_same(msg, before), 'reject: frozen bytes')
      call capnp_message_free(msg)
   end subroutine bulk_reject

   subroutine bulk_far_and_limit(error)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(error_type), allocatable, intent(inout) :: error
      type(capnp_message_t), target :: msg, rd
      type(capnp_ptr_t) :: root, lst, unread
      integer(int64) :: src(0:3), got(0:3), probe(0:0)
      integer(int8), allocatable :: bytes(:), before(:)
      integer :: err, e1, e2
      integer(int64) :: v
      src = [11_int64, 22_int64, 33_int64, 44_int64]
      call capnp_message_init_builder(msg, err, first_words=2_int64)
      root = capnp_new_struct(msg, 0, 1, err)
      lst = capnp_new_list(msg, CAPNP_SZ_EIGHT, 4_int64, err)
      call capnp_list_set_items_i64(lst, src, err)
      call capnp_setp(root, 0, lst, err)
      call check_(error, err == CAPNP_OK .and. lst%seg /= root%seg, 'far: list is in another segment')
      call unread_at(msg, root%seg, root%off, unread)
      call capnp_list_get_items_i64(unread, got, err)
      v = capnp_list_get_i64(unread, 0_int64, e1)
      call check_(error, err == CAPNP_OK .and. e1 == CAPNP_OK .and. all(got == src), &
                  'far: opened list matches')
      call check_(error, v == src(0), 'far: element value')
      call capnp_message_free(msg)

      call capnp_message_init_builder(msg, err, first_words=4_int64)
      call capnp_message_table(msg, capnp__s1)
      capnp__s1(1)%len = 32_int64
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
      capnp__sb1 = 0_int8
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
      call cp_put_i64(capnp__sb1, 0_int64, wp_make_far(.false., 0_int64, 9_int64))
      msg%is_builder = .false.
      msg%traversal_words = 1000_int64
      call unread_at(msg, 1, 0_int64, unread)
      probe = 42_int64
      call save_wire(msg, before)
      v = capnp_list_get_i64(unread, 0_int64, e1)
      msg%traversal_words = 1000_int64
      call capnp_list_get_slice_i64(unread, 0_int64, 1_int64, probe, e2)
      call check_(error, e2 == e1 .and. e1 == CAPNP_ERR_KIND, 'far: bad segment matches one element')
      call check_(error, probe(0) == 42_int64 .and. wire_same(msg, before), &
                  'far: bad segment writes nothing')
      call capnp_message_free(msg)

      call capnp_message_init_builder(msg, err, first_words=8_int64)
      call capnp_message_table(msg, capnp__s1)
      capnp__s1(1)%len = 64_int64
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
      capnp__sb1 = 0_int8
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
      call cp_put_i64(capnp__sb1, 0_int64, wp_make_far(.true., 2_int64, 0_int64))
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
      call cp_put_i64(capnp__sb1, 16_int64, wp_make_far(.false., 0_int64, 9_int64))
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
      call cp_put_i64(capnp__sb1, 24_int64, &
                      wp_make_list(0_int32, CAPNP_SZ_EIGHT, 1_int64))
      msg%is_builder = .false.
      msg%traversal_words = 1000_int64
      call unread_at(msg, 1, 0_int64, unread)
      probe = 42_int64
      call save_wire(msg, before)
      v = capnp_list_get_i64(unread, 0_int64, e1)
      msg%traversal_words = 1000_int64
      call capnp_list_set_slice_i64(unread, 0_int64, 1_int64, probe, e2)
      call check_(error, e2 == e1 .and. e1 == CAPNP_ERR_KIND, 'dfar: same error as one element')
      call check_(error, probe(0) == 42_int64 .and. wire_same(msg, before), &
                  'dfar: writes nothing')
      call capnp_message_free(msg)

      call capnp_message_init_builder(msg, err)
      lst = capnp_new_list(msg, CAPNP_SZ_EIGHT, 8_int64, err)
      call capnp_list_set_i64(lst, 0_int64, 7_int64, err)
      call capnp_set_root(msg, lst, err)
      call capnp_serialize_bytes(msg, bytes, err)
      call capnp_deserialize_bytes(bytes, rd, err)
      call check_(error, err == CAPNP_OK, 'limit: deserialized')
      rd%traversal_words = 0_int64
      call unread_at(rd, 1, 0_int64, unread)
      probe = 42_int64
      call save_wire(rd, before)
      v = capnp_list_get_i64(unread, 0_int64, e1)
      rd%traversal_words = 0_int64
      call capnp_list_get_items_i64(unread, probe, e2)
      call check_(error, e2 == e1 .and. e1 == CAPNP_ERR_KIND, 'limit: same error as one element')
      call check_(error, probe(0) == 42_int64 .and. wire_same(rd, before), &
                  'limit: writes nothing')
      call capnp_message_free(msg)
      call capnp_message_free(rd)
   end subroutine bulk_far_and_limit

   subroutine bulk_ten_million(error)
      type(error_type), allocatable, intent(inout) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: lst
      integer(int64), parameter :: n = 10000000_int64
      integer(int64), allocatable :: src(:), got(:)
      integer(int64) :: one(0:0), spot
      integer :: err, stat
      integer(int64) :: i
      allocate (src(0:n - 1), got(0:n - 1), stat=stat)
      call check_(error, stat == 0, '1e7: allocate')
      if (stat /= 0) return
      do i = 0_int64, n - 1_int64
         src(i) = i*3_int64 + 1_int64
      end do
      call capnp_message_init_builder(msg, err, first_words=n + 8_int64)
      lst = capnp_new_list(msg, CAPNP_SZ_EIGHT, n, err)
      call check_(error, err == CAPNP_OK, '1e7: list')
      call capnp_list_set_items_i64(lst, src, err)
      call check_(error, err == CAPNP_OK, '1e7: set')
      spot = capnp_list_get_i64(lst, 0_int64, err)
      call check_(error, err == CAPNP_OK .and. spot == src(0), '1e7: first element')
      spot = capnp_list_get_i64(lst, 1_int64, err)
      call check_(error, spot == src(1), '1e7: count 1 neighbour')
      spot = capnp_list_get_i64(lst, n/2_int64, err)
      call check_(error, spot == src(n/2_int64), '1e7: middle element')
      spot = capnp_list_get_i64(lst, n - 1_int64, err)
      call check_(error, spot == src(n - 1), '1e7: last element')
      one = -9_int64
      call capnp_list_get_slice_i64(lst, n, 0_int64, one, err)
      call check_(error, err == CAPNP_OK .and. one(0) == -9_int64, '1e7: count 0')
      call capnp_list_get_slice_i64(lst, n - 1_int64, 1_int64, one, err)
      call check_(error, err == CAPNP_OK .and. one(0) == src(n - 1), '1e7: count 1')
      call capnp_list_get_items_i64(lst, got, err)
      call check_(error, err == CAPNP_OK .and. all(got == src), '1e7: get items')
      call capnp_message_free(msg)
      deallocate (src, got)
   end subroutine bulk_ten_million

   !> Expected wire bytes are a right shift of the host bit pattern.
   !> The formula does not depend on which accessor stored the value.
   subroutine t_exact_width_bytes(error)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:), capnp__sb2(:), capnp__sb3(:)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root, lst, q
      real(real64) :: xs(0:3), got
      integer(int64) :: bits
      integer(int8) :: wire(0:7), b4(0:3)
      integer(int32) :: back, expect, seen
      character(len=:), allocatable :: text
      character(len=3) :: sample
      integer :: err, i, k
      xs(0) = 0.0_real64
      xs(1) = 1.5_real64
      xs(2) = -2.25_real64
      xs(3) = -0.0_real64
      call capnp_message_init_builder(msg, err)
      lst = capnp_new_list(msg, CAPNP_SZ_EIGHT, 4_int64, err)
      call check_(error, err == CAPNP_OK, 'f64 list')
      do i = 0, 3
         call capnp_list_set_f64(lst, int(i, int64), xs(i), err)
         call check_(error, err == CAPNP_OK, 'f64 set')
         bits = transfer(xs(i), 0_int64)
         call capnp_message_table(msg, capnp__s1)
         call capnp_seg_view(capnp__s1(lst%seg), capnp__sb1, msg)
         wire = capnp__sb1(lst%off + int(i, int64)*8_int64: &
                                         lst%off + int(i, int64)*8_int64 + 7_int64)
         do k = 0, 7
            expect = int(iand(shiftr(bits, 8*k), 255_int64), int32)
            seen = iand(int(wire(k), int32), 255_int32)
            call check_(error, seen == expect, 'f64 wire byte')
         end do
      end do
      got = capnp_list_get_f64(lst, 3_int64, err)
      call check_(error, err == CAPNP_OK, 'f64 get')
      call check_(error, transfer(got, 0_int64) == transfer(xs(3), 0_int64), &
                  'negative zero bits')
      call capnp_list_set_f64(lst, -1_int64, 1.0_real64, err)
      call check_(error, err == CAPNP_ERR_BOUNDS, 'index below zero')
      call capnp_list_set_f64(lst, 4_int64, 1.0_real64, err)
      call check_(error, err == CAPNP_ERR_BOUNDS, 'index past the end')
      bits = transfer(xs(0), 0_int64)
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(lst%seg), capnp__sb1, msg)
      wire = capnp__sb1(lst%off:lst%off + 7_int64)
      call check_(error, iand(int(wire(0), int32), 255_int32) == &
                  int(iand(bits, 255_int64), int32), 'first element stays')
      root = capnp_new_struct(msg, 1, 1, err)
      call check_(error, err == CAPNP_OK, 'struct')
      call capnp_set_i32(root, 0_int64, 7_int32, err, default=3_int32)
      call check_(error, err == CAPNP_OK, 'i32 set')
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(root%seg), capnp__sb2, msg)
      b4 = capnp__sb2(root%off:root%off + 3_int64)
      call check_(error, iand(int(b4(0), int32), 255_int32) == 4, 'xor low byte')
      call check_(error, iand(int(b4(1), int32), 255_int32) == 0, 'xor byte 1')
      call check_(error, iand(int(b4(2), int32), 255_int32) == 0, 'xor byte 2')
      call check_(error, iand(int(b4(3), int32), 255_int32) == 0, 'xor byte 3')
      back = capnp_get_i32(root, 0_int64, default=3_int32)
      call check_(error, back == 7_int32, 'read with the default')
      back = capnp_get_i32(root, 0_int64)
      call check_(error, back == 4_int32, 'read of the stored field')
      sample = achar(0)//achar(200)//'A'
      call capnp_set_text(root, 0, sample, err)
      call check_(error, err == CAPNP_OK, 'text set')
      call capnp_get_text(root, 0, text, err)
      call check_(error, err == CAPNP_OK .and. text == sample, 'text round trip')
      q = capnp_getp(root, 0, err)
      call check_(error, err == CAPNP_OK, 'text pointer')
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(q%seg), capnp__sb3, msg)
      call check_(error, iand(int(capnp__sb3(q%off), int32), 255_int32) == 0, &
                  'text byte 0')
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(q%seg), capnp__sb3, msg)
      call check_(error, iand(int(capnp__sb3(q%off + 1), int32), 255_int32) == 200, &
                  'text byte 1')
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(q%seg), capnp__sb3, msg)
      call check_(error, iand(int(capnp__sb3(q%off + 2), int32), 255_int32) == 65, &
                  'text byte 2')
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(q%seg), capnp__sb3, msg)
      call check_(error, iand(int(capnp__sb3(q%off + 3), int32), 255_int32) == 0, &
                  'text trailing nul')
      call capnp_message_free(msg)
   end subroutine t_exact_width_bytes

   !> Every byte of each pattern differs, so a swapped byte changes the result.
   !> The stride-2 section is not contiguous and takes the byte loops.
   subroutine t_wide_helper_bytes(error)
      type(error_type), allocatable, intent(out) :: error
      integer(int8), target :: buf(0:47)
      integer(int64) :: pats(2), v, bits
      integer :: k, j
      pats(1) = int(z'0102030405060708', int64)
      pats(2) = not(int(z'0E1D2C3B4A596877', int64))
      do k = 1, 2
         v = pats(k)
         buf = 0_int8
         call cp_put_i64(buf, 3_int64, v)
         call check_(error, wire_ok(buf(3:10), v), 'i64 put bytes')
         call check_(error, cp_get_i64(buf, 3_int64) == v, 'i64 get')
         call cp_put_f64(buf, 13_int64, transfer(v, 1.0_real64))
         call check_(error, wire_ok(buf(13:20), v), 'f64 put bytes')
         bits = transfer(cp_get_f64(buf, 13_int64), 0_int64)
         call check_(error, bits == v, 'f64 get bits')
         buf = 0_int8
         call cp_put_i64(buf(0::2), 2_int64, v)
         call check_(error, wire_ok(buf(4:18:2), v), 'strided i64 put bytes')
         call check_(error, cp_get_i64(buf(0::2), 2_int64) == v, 'strided i64 get')
         call cp_put_f64(buf(1::2), 11_int64, transfer(v, 1.0_real64))
         call check_(error, wire_ok(buf(23:37:2), v), 'strided f64 put bytes')
         bits = transfer(cp_get_f64(buf(1::2), 11_int64), 0_int64)
         call check_(error, bits == v, 'strided f64 get bits')
         do j = 0, 47, 2
            if (j >= 4 .and. j <= 18) cycle
            call check_(error, buf(j) == 0_int8, 'strided put stays in its slots')
         end do
      end do
   contains
      pure logical function wire_ok(b, val)
         integer(int8), intent(in) :: b(0:)
         integer(int64), intent(in) :: val
         integer :: i
         wire_ok = size(b) == 8
         do i = 0, 7
            wire_ok = wire_ok .and. iand(int(b(i), int64), 255_int64) == &
                      iand(shiftr(val, 8*i), 255_int64)
         end do
      end function wire_ok
   end subroutine t_wide_helper_bytes

end module test_parity

!> Depth and first-segment parity with Cap'n Proto C++ 1.4.0.
!> Word counts and the 1026-chain copy bytes come from tools/depth-parity.cpp.
module test_depth
   use testdrive, only: unittest_type, error_type, check, test_failed
   use capnp
   implicit none
   private
   public :: collect_depth

   character(len=*), parameter :: long_nest = &
      "expected nestingLimit > 0 [0 > 0]; Message is too deeply-nested " // &
      "or contains cycles.  See capnp::ReaderOptions."
   character(len=*), parameter :: short_nest = &
      "expected nestingLimit > 0 [0 > 0]; Message is too deeply-nested."
   character(len=*), parameter :: no_root = &
      "expected segment != nullptr && " // &
      "segment->checkObject(segment->getStartPtr(), ONE * WORDS); " // &
      "Message did not contain a root pointer."
   character(len=*), parameter :: far_bounds = &
      "expected boundsCheck(segment, ptr, padWords); " // &
      "Message contains out-of-bounds far pointer." // &
      " This usually indicates that the input data was corrupted, " // &
      "used a different encoding than specified (e.g. packed vs. " // &
      "non-packed), or was not a Cap'n Proto message to begin with. " // &
      "Note that this error is NOT due to a schema mismatch; the input " // &
      "is invalid regardless of schema."
   character(len=*), parameter :: unknown_seg = &
      "expected segment != nullptr [0 != nullptr]; " // &
      "Message contains far pointer to unknown segment."
   character(len=*), parameter :: bounds_note = &
      " This usually indicates that the input data was corrupted, " // &
      "used a different encoding than specified (e.g. packed vs. " // &
      "non-packed), or was not a Cap'n Proto message to begin with. " // &
      "Note that this error is NOT due to a schema mismatch; the input " // &
      "is invalid regardless of schema."
   character(len=*), parameter :: list_bounds = &
      "expected boundsCheck(segment, ptr, totalWords); " // &
      "Message contained out-of-bounds list pointer." // bounds_note
   character(len=*), parameter :: list_read_bounds = &
      "expected boundsCheck(segment, ptr, wordCount); " // &
      "Message contains out-of-bounds list pointer." // bounds_note
   character(len=*), parameter :: list_copy_bounds = &
      "expected boundsCheck(srcSegment, ptr, wordCount); " // &
      "Message contains out-of-bounds list pointer." // bounds_note
   character(len=*), parameter :: trav_text = &
      "Exceeded message traversal limit.  See capnp::ReaderOptions."
   character(len=*), parameter :: dfar_kind = &
      "expected pad->kind() == WirePointer::FAR [0 == 2]; " // &
      "Second word of double-far pad must be far pointer."

contains

   subroutine collect_depth(testsuite)
      type(unittest_type), allocatable, intent(out) :: testsuite(:)
      allocate (testsuite(30))
      testsuite(1)%name = "chain-totals"
      testsuite(1)%test => test_chain_totals
      testsuite(2)%name = "chain-copy"
      testsuite(2)%test => test_chain_copy
      testsuite(3)%name = "nest-zero"
      testsuite(3)%test => test_nest_zero
      testsuite(4)%name = "nest-one"
      testsuite(4)%test => test_nest_one
      testsuite(5)%name = "first-segment"
      testsuite(5)%test => test_first_segment
      testsuite(6)%name = "oracle"
      testsuite(6)%test => test_oracle
      testsuite(7)%name = "huge-reader"
      testsuite(7)%test => test_huge_reader
      testsuite(8)%name = "nonroot"
      testsuite(8)%test => test_nonroot
      testsuite(9)%name = "cap-handle"
      testsuite(9)%test => test_cap_handle
      testsuite(10)%name = "zero-list"
      testsuite(10)%test => test_zero_list
      testsuite(11)%name = "far-order"
      testsuite(11)%test => test_far_order
      testsuite(12)%name = "root-why"
      testsuite(12)%test => test_root_why
      testsuite(13)%name = "dfar-cap-copy"
      testsuite(13)%test => test_dfar_cap_copy
      testsuite(14)%name = "check-text"
      testsuite(14)%test => test_check_text
      testsuite(15)%name = "precedence"
      testsuite(15)%test => test_precedence
      testsuite(16)%name = "why-diff"
      testsuite(16)%test => test_why_diff
      testsuite(17)%name = "size-refund"
      testsuite(17)%test => test_size_refund
      testsuite(18)%name = "copy-root-bytes"
      testsuite(18)%test => test_copy_root_bytes
      testsuite(19)%name = "default-depth-64"
      testsuite(19)%test => test_default_depth
      testsuite(20)%name = "budget-flag"
      testsuite(20)%test => test_budget_flag
      testsuite(21)%name = "deep-bit-mask"
      testsuite(21)%test => test_deep_bit_mask
      testsuite(22)%name = "blob-nest"
      testsuite(22)%test => test_blob_nest
      testsuite(23)%name = "walk-bit-mask"
      testsuite(23)%test => test_walk_bit_mask
      testsuite(24)%name = "far-struct-chain"
      testsuite(24)%test => test_far_struct_chain
      testsuite(25)%name = "pad-facts"
      testsuite(25)%test => test_pad_facts
      testsuite(26)%name = "cycle-stack"
      testsuite(26)%test => test_cycle_stack
      testsuite(27)%name = "assign-unpooled"
      testsuite(27)%test => test_assign_unpooled
      testsuite(28)%name = "prefix-detach"
      testsuite(28)%test => test_prefix_detach
      testsuite(29)%name = "view-bump"
      testsuite(29)%test => test_view_bump
      testsuite(30)%name = "from-seg-cap"
      testsuite(30)%test => test_from_seg_cap
   end subroutine collect_depth

   subroutine check_(error, cond, name)
      type(error_type), allocatable, intent(inout) :: error
      logical, intent(in) :: cond
      character(len=*), intent(in) :: name
      if (allocated(error)) return
      call check(error, cond, name)
   end subroutine check_

   subroutine note(error, name)
      type(error_type), allocatable, intent(inout) :: error
      character(len=*), intent(in) :: name
      if (allocated(error)) return
      call test_failed(error, name)
   end subroutine note

   logical function same_bytes(a, b)
      integer(int8), intent(in) :: a(:), b(:)
      same_bytes = size(a) == size(b)
      if (same_bytes .and. size(a) > 0) same_bytes = all(a == b)
   end function same_bytes

   !> Little-endian int64 at a byte index. The index is 0-based.
   pure function load_i64(b, off) result(v)
      integer(int8), intent(in) :: b(0:)
      integer, intent(in) :: off
      integer(int64) :: v
      integer :: k
      v = 0_int64
      do k = 0, 7
         v = ior(v, ishft(int(iand(int(b(off + k), int32), 255_int32), int64), 8*k))
      end do
   end function load_i64

   !> Root-first chain. Node i holds int32 i and one pointer. The leaf
   !> pointer is null. This is the layout AnyStruct(1, 1) builds.
   subroutine build_chain(msg, n, root, err)
      type(capnp_message_t), intent(inout), target :: msg
      integer, intent(in) :: n
      type(capnp_ptr_t), intent(out) :: root
      integer, intent(out) :: err
      type(capnp_ptr_t) :: cur, nxt
      integer :: i
      call capnp_message_init_builder(msg, err)
      if (err /= CAPNP_OK) return
      root = capnp_new_struct(msg, 1, 1, err)
      if (err /= CAPNP_OK) return
      call capnp_set_i32(root, 0_int64, 1_int32, err)
      if (err /= CAPNP_OK) return
      call capnp_set_root(msg, root, err)
      if (err /= CAPNP_OK) return
      cur = root
      do i = 2, n
         nxt = capnp_new_struct(msg, 1, 1, err)
         if (err /= CAPNP_OK) return
         call capnp_set_i32(nxt, 0_int64, int(i, int32), err)
         if (err /= CAPNP_OK) return
         call capnp_setp(cur, 0, nxt, err)
         if (err /= CAPNP_OK) return
         cur = nxt
      end do
   end subroutine build_chain

   subroutine walk_chain(root, nodes, follows, leaf, err)
      type(capnp_ptr_t), intent(in) :: root
      integer, intent(out) :: nodes, follows
      integer(int32), intent(out) :: leaf
      integer, intent(out) :: err
      type(capnp_ptr_t) :: p, c
      nodes = 0
      follows = 0
      leaf = 0_int32
      err = CAPNP_OK
      p = root
      do
         if (p%kind /= CAPNP_PK_STRUCT) exit
         nodes = nodes + 1
         leaf = capnp_get_i32(p, 0_int64)
         if (p%pwords < 1) exit
         c = capnp_getp(p, 0, err)
         if (err /= CAPNP_OK) exit
         if (c%kind == CAPNP_PK_NULL) exit
         follows = follows + 1
         p = c
      end do
   end subroutine walk_chain

   !> totalSize of builder chains of 1024, 1025, 1026, and 5000 nodes.
   subroutine test_chain_totals(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root
      integer(int8), allocatable :: raw(:)
      integer(int64) :: words, want
      integer :: err, i
      integer, parameter :: depths(4) = [1024, 1025, 1026, 5000]
      call capnp_read_file('test/fixtures/depth-totals.bin', raw, err)
      call check_(error, err == CAPNP_OK .and. allocated(raw) .and. size(raw) == 32, &
                  'totals: oracle file')
      if (allocated(error)) return
      do i = 1, 4
         call build_chain(msg, depths(i), root, err)
         call check_(error, err == CAPNP_OK, 'totals: build')
         if (allocated(error)) then
            call capnp_message_free(msg)
            return
         end if
         words = capnp_total_size(root, err)
         want = load_i64(raw, (i - 1)*8)
         call check_(error, err == CAPNP_OK .and. words == want, 'totals: word count')
         call capnp_message_free(msg)
         if (allocated(error)) return
      end do
   end subroutine test_chain_totals

   !> Copy of a 1026-node builder chain: 1025 hops, leaf 1026, flat bytes
   !> match the 1.4.0 copy.
   subroutine test_chain_copy(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: src, dst
      type(capnp_ptr_t) :: root, copied
      integer(int8), allocatable :: got(:), want(:)
      integer(int64) :: words
      integer(int32) :: leaf
      integer :: err, nodes, follows
      call build_chain(src, 1026, root, err)
      call check_(error, err == CAPNP_OK, 'copy: build')
      if (allocated(error)) then
         call capnp_message_free(src)
         return
      end if
      call capnp_message_init_builder(dst, err)
      copied = capnp_copy(dst, root, err)
      call check_(error, err == CAPNP_OK .and. copied%kind == CAPNP_PK_STRUCT, &
                  'copy: 1026-node chain')
      if (allocated(error)) then
         call capnp_message_free(src)
         call capnp_message_free(dst)
         return
      end if
      call capnp_set_root(dst, copied, err)
      call walk_chain(copied, nodes, follows, leaf, err)
      call check_(error, err == CAPNP_OK .and. nodes == 1026 .and. follows == 1025 .and. &
                  leaf == 1026_int32, 'copy: 1025 hops, leaf 1026')
      if (allocated(error)) then
         call capnp_message_free(src)
         call capnp_message_free(dst)
         return
      end if
      words = capnp_total_size(copied, err)
      call check_(error, err == CAPNP_OK .and. words == 2052_int64, 'copy: totalSize 2052')
      if (allocated(error)) then
         call capnp_message_free(src)
         call capnp_message_free(dst)
         return
      end if
      call capnp_serialize_bytes(dst, got, err)
      call check_(error, err == CAPNP_OK, 'copy: serialize')
      if (allocated(error)) then
         call capnp_message_free(src)
         call capnp_message_free(dst)
         return
      end if
      call capnp_read_file('test/fixtures/depth-copy-1026.bin', want, err)
      if (err /= CAPNP_OK) then
         call note(error, 'copy: missing depth-copy-1026.bin')
      else if (.not. same_bytes(got, want)) then
         call note(error, 'copy: flat bytes differ from 1.4.0')
      end if
      call capnp_message_free(src)
      call capnp_message_free(dst)
   end subroutine test_chain_copy

   !> Two different limit-0 rows from Cap'n Proto 1.4.0.
   !> (a) A data-only struct read at nestingLimit 1 is already in hand, so
   !>     its remaining limit is 0. totalSize is 1 and the copy reads back
   !>     7 (24 flat bytes). Setting depth_limit to 0 is that remaining
   !>     limit: the body is copied and only children would be checked.
   !>     Size and copy both succeed.
   !> (b) Reading the root pointer at nestingLimit 0 fails with the long
   !>     text. Size and copy fail on that same read, before either sees
   !>     a body. That is the case a limit of zero rejects.
   subroutine test_nest_zero(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: rmsg, dst
      type(capnp_ptr_t) :: root, copied
      integer(int8), allocatable :: bytes(:)
      character(len=:), allocatable :: why
      integer(int64) :: words
      integer :: err

      call shape_data(bytes, err)
      call check_(error, err == CAPNP_OK, 'nest0: build data-only struct')
      if (allocated(error)) return

      call open_at(bytes, 0, rmsg, root, err, why)
      call check_(error, err == CAPNP_ERR_DEPTH .and. why == long_nest, &
                  'read limit 0: pointer read is rejected')
      call capnp_message_free(rmsg)
      if (allocated(error)) return

      call open_at(bytes, 1, rmsg, root, err, why)
      call check_(error, err == CAPNP_OK .and. capnp_get_i32(root, 0_int64) == 7_int32, &
                  'in-hand: limit 1 reads value 7')
      if (allocated(error)) then
         call capnp_message_free(rmsg)
         return
      end if
      why = ''
      words = capnp_total_size(root, err, why)
      call check_(error, err == CAPNP_OK .and. words == 1_int64, &
                  'in-hand: limit 1 totalSize is 1')
      if (allocated(error)) then
         call capnp_message_free(rmsg)
         return
      end if
      call expect_copy_struct(error, root, 24, 7_int32, &
                              'in-hand: limit 1 copies value 7')
      if (allocated(error)) then
         call capnp_message_free(rmsg)
         return
      end if

      rmsg%depth_limit = 0
      why = ''
      words = capnp_total_size(root, err, why)
      call check_(error, err == CAPNP_OK .and. words == 1_int64, &
                  'in-hand remaining 0: totalSize is 1')
      if (allocated(error)) then
         call capnp_message_free(rmsg)
         return
      end if
      call expect_copy_struct(error, root, 24, 7_int32, &
                              'in-hand remaining 0: copy of the struct body')
      if (allocated(error)) then
         call capnp_message_free(rmsg)
         return
      end if

      call capnp_message_init_builder(dst, err)
      copied = capnp_copy(dst, capnp_ptr_t(), err)
      call check_(error, err == CAPNP_OK .and. copied%kind == CAPNP_PK_NULL, &
                  'nest0: null copy does not read the limit')
      call capnp_message_free(dst)
      call capnp_message_free(rmsg)
   end subroutine test_nest_zero

   !> Limit 1 reads the root of a two-node chain. totalSize of the child
   !> uses the short text. The copy uses the long read/copy text.
   subroutine test_nest_one(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg, rmsg, dst
      type(capnp_ptr_t) :: root, copied
      integer(int8), allocatable :: bytes(:)
      character(len=:), allocatable :: why
      integer(int64) :: words
      integer :: err

      call build_chain(msg, 2, root, err)
      call capnp_serialize_bytes(msg, bytes, err)
      call capnp_message_free(msg)
      call capnp_deserialize_bytes(bytes, rmsg, err, depth_limit=1)
      root = capnp_root(rmsg, err)
      call check_(error, err == CAPNP_OK, 'nest1: root resolves')
      if (allocated(error)) then
         call capnp_message_free(rmsg)
         return
      end if
      call capnp_message_init_builder(dst, err)
      why = ''
      copied = capnp_copy(dst, root, err, why=why)
      call check_(error, err == CAPNP_ERR_DEPTH .and. why == long_nest, &
                  'nest1: copy of the child uses the cycles text')
      call capnp_message_free(dst)
      if (allocated(error)) then
         call capnp_message_free(rmsg)
         return
      end if
      why = ''
      words = capnp_total_size(root, err, why)
      call check_(error, err == CAPNP_ERR_DEPTH .and. why == short_nest, &
                  'nest1: totalSize uses the short nesting text')
      call capnp_message_free(rmsg)
   end subroutine test_nest_one

   !> 536870911 words is the last legal first segment. 536870912 is not.
   subroutine test_first_segment(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_builder_options_t) :: opt
      integer :: err
      opt%allocation_strategy = CAPNP_ALLOC_GROW_HEURISTICALLY
      opt%first_segment_words = 536870911_int64
      call capnp_message_init_builder(msg, err, options=opt)
      call check_(error, err == CAPNP_OK, 'segment: 536870911 words is accepted')
      call capnp_message_free(msg)
      if (allocated(error)) return
      opt%first_segment_words = 536870912_int64
      call capnp_message_init_builder(msg, err, options=opt)
      call check_(error, err == CAPNP_ERR_ARG, 'segment: 536870912 words is rejected')
      call capnp_message_free(msg)
      if (allocated(error)) return
      call capnp_message_init_builder(msg, err, first_words=536870911_int64)
      call check_(error, err == CAPNP_OK, 'segment: keyword 536870911 words is accepted')
      call capnp_message_free(msg)
      if (allocated(error)) return
      call capnp_message_init_builder(msg, err, first_words=536870912_int64)
      call check_(error, err == CAPNP_ERR_ARG, 'segment: keyword 536870912 words is rejected')
      call capnp_message_free(msg)
   end subroutine test_first_segment

   !> Differential rows against a real Cap'n Proto 1.4.0 run.
   !> Data, pointer, list, far, and a composite list whose element points
   !> at a struct. Limits 0, 1, 2, and the max int. The list-pointer row
   !> also includes limit 3. Limit 0 on a fresh read is row (b). The
   !> in-hand remaining-0 copy is row (a), covered in nest-zero and again
   !> here after the data-only read.
   subroutine test_oracle(error)
      type(error_type), allocatable, intent(out) :: error
      integer(int8), allocatable :: bytes(:)
      integer :: err

      call shape_data(bytes, err)
      call check_(error, err == CAPNP_OK, 'oracle: data build')
      if (allocated(error)) return
      call row_read_fail(error, bytes, 'data limit 0')
      if (allocated(error)) return
      call row_struct_ok(error, bytes, 1, 1_int64, 24, 7_int32, 'data limit 1')
      if (allocated(error)) return
      call row_struct_ok(error, bytes, 2, 1_int64, 24, 7_int32, 'data limit 2')
      if (allocated(error)) return
      call row_struct_ok(error, bytes, huge(0), 1_int64, 24, 7_int32, 'data limit max')
      if (allocated(error)) return
      call row_remaining_zero(error, bytes)
      if (allocated(error)) return

      call shape_pointer(bytes, err)
      call check_(error, err == CAPNP_OK, 'oracle: pointer build')
      if (allocated(error)) return
      call row_read_fail(error, bytes, 'pointer limit 0')
      if (allocated(error)) return
      call row_struct_fail(error, bytes, 1, 1_int32, 'pointer limit 1')
      if (allocated(error)) return
      call row_struct_ok(error, bytes, 2, 3_int64, 40, 1_int32, 'pointer limit 2')
      if (allocated(error)) return
      call row_struct_ok(error, bytes, huge(0), 3_int64, 40, 1_int32, 'pointer limit max')
      if (allocated(error)) return

      call shape_list(bytes, err)
      call check_(error, err == CAPNP_OK, 'oracle: list build')
      if (allocated(error)) return
      call row_read_fail(error, bytes, 'list limit 0')
      if (allocated(error)) return
      call row_list_ok(error, bytes, 1, 2_int64, 32, 'list limit 1')
      if (allocated(error)) return
      call row_list_ok(error, bytes, 2, 2_int64, 32, 'list limit 2')
      if (allocated(error)) return
      call row_list_ok(error, bytes, huge(0), 2_int64, 32, 'list limit max')
      if (allocated(error)) return

      call shape_far(bytes, err)
      call check_(error, err == CAPNP_OK, 'oracle: far build')
      if (allocated(error)) return
      call row_read_fail(error, bytes, 'far limit 0')
      if (allocated(error)) return
      call row_struct_ok(error, bytes, 1, 1_int64, 24, 7_int32, 'far limit 1')
      if (allocated(error)) return
      call row_struct_ok(error, bytes, 2, 1_int64, 24, 7_int32, 'far limit 2')
      if (allocated(error)) return
      call row_struct_ok(error, bytes, huge(0), 1_int64, 24, 7_int32, 'far limit max')
      if (allocated(error)) return

      call shape_listptr(bytes, err)
      call check_(error, err == CAPNP_OK, 'oracle: listptr build')
      if (allocated(error)) return
      call row_read_fail(error, bytes, 'listptr limit 0')
      if (allocated(error)) return
      call row_list_fail(error, bytes, 1, 'listptr limit 1')
      if (allocated(error)) return
      call row_list_ok(error, bytes, 2, 3_int64, 40, 'listptr limit 2')
      if (allocated(error)) return
      call row_list_ok(error, bytes, 3, 3_int64, 40, 'listptr limit 3')
      if (allocated(error)) return
      call row_list_ok(error, bytes, huge(0), 3_int64, 40, 'listptr limit max')
      if (allocated(error)) return

      call shape_cap(bytes, err)
      call check_(error, err == CAPNP_OK, 'oracle: cap build')
      if (allocated(error)) return
      call row_cap_copy(error, bytes)
   end subroutine test_oracle

   !> A reader whose limit is the max int sizes and copies a 5000-node
   !> chain. 1.4.0 returns 10000 words. The library keeps that configured
   !> limit: 64 and 1024 both reject the chain, and huge(0) accepts it.
   !> There is no hidden cap at 1024. message.h defaults nestingLimit to
   !> 64, and compiler/capnp.c++ sets the tool limit to kj::maxValue.
   subroutine test_huge_reader(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg, rmsg, dst
      type(capnp_ptr_t) :: root, copied
      integer(int8), allocatable :: bytes(:)
      integer(int64) :: words
      integer :: err

      call build_chain(msg, 5000, root, err)
      call check_(error, err == CAPNP_OK, 'huge: build')
      if (allocated(error)) then
         call capnp_message_free(msg)
         return
      end if
      call capnp_serialize_bytes(msg, bytes, err)
      call capnp_message_free(msg)
      call row_chain_capped(error, bytes, 64, 'limit 64')
      if (allocated(error)) return
      call row_chain_capped(error, bytes, 1024, 'limit 1024')
      if (allocated(error)) return
      call capnp_deserialize_bytes(bytes, rmsg, err, depth_limit=huge(0))
      root = capnp_root(rmsg, err)
      call check_(error, err == CAPNP_OK, 'huge: root resolves')
      if (allocated(error)) then
         call capnp_message_free(rmsg)
         return
      end if
      words = capnp_total_size(root, err)
      call check_(error, err == CAPNP_OK .and. words == 10000_int64, &
                  'huge: 5000-node reader totalSize is 10000')
      if (allocated(error)) then
         call capnp_message_free(rmsg)
         return
      end if
      call capnp_message_init_builder(dst, err)
      copied = capnp_copy(dst, root, err)
      call check_(error, err == CAPNP_OK .and. copied%kind == CAPNP_PK_STRUCT, &
                  'huge: 5000-node reader copy')
      if (allocated(error)) then
         call capnp_message_free(rmsg)
         call capnp_message_free(dst)
         return
      end if
      words = capnp_total_size(copied, err)
      call check_(error, err == CAPNP_OK .and. words == 10000_int64, &
                  'huge: copied chain totalSize is 10000')
      call capnp_message_free(rmsg)
      call capnp_message_free(dst)
   end subroutine test_huge_reader

   !> Size and copy a struct that is not the root, at reader limits 1, 2
   !> and 3. The grandchild is data-only, pointer-bearing, a capability,
   !> an Int32 list, or a single far pad. Limit 2 on B (data word 7, one
   !> pointer to data word 9) is the row where total size must throw and
   !> copy already returns a depth error. The list and far-pad children
   !> throw at limit 2 as well. That far pad is in bounds, so copy follows
   !> it and then rejects the nesting.
   subroutine test_nonroot(error)
      type(error_type), allocatable, intent(out) :: error
      integer(int8), allocatable :: bytes(:)
      integer :: err, limit

      call shape_grand_data(bytes, err)
      call check_(error, err == CAPNP_OK, 'nonroot: data grandchild build')
      if (allocated(error)) return
      do limit = 1, 3
         call row_grand(error, bytes, limit, 'data', 2_int64, 7_int32)
         if (allocated(error)) return
      end do

      call shape_grand_ptr(bytes, err)
      call check_(error, err == CAPNP_OK, 'nonroot: pointer grandchild build')
      if (allocated(error)) return
      do limit = 1, 3
         call row_grand(error, bytes, limit, 'ptr', 3_int64, 9_int32)
         if (allocated(error)) return
      end do

      call shape_grand_cap(bytes, err)
      call check_(error, err == CAPNP_OK, 'nonroot: capability grandchild build')
      if (allocated(error)) return
      do limit = 1, 3
         call row_grand_cap(error, bytes, limit)
         if (allocated(error)) return
      end do

      call shape_grand_list(bytes, err)
      call check_(error, err == CAPNP_OK, 'nonroot: scalar-list child build')
      if (allocated(error)) return
      do limit = 1, 3
         call row_grand_leaf(error, bytes, limit, 'list', 3_int64)
         if (allocated(error)) return
      end do

      call shape_grand_far(bytes, err)
      call check_(error, err == CAPNP_OK, 'nonroot: far-pad child build')
      if (allocated(error)) return
      do limit = 1, 3
         call row_grand_leaf(error, bytes, limit, 'far', 2_int64)
         if (allocated(error)) return
      end do

      call shape_b_data_ptr(bytes, err)
      call check_(error, err == CAPNP_OK, 'nonroot: B build')
      if (allocated(error)) return
      call row_b_limit2(error, bytes)
   end subroutine test_nonroot

   !> A capability handle is sized with PointerReader::targetSize: the
   !> nesting check runs before the kind. Copy leaves a capability unchecked.
   !> Rows: the root capability at limit 0, and the capability child of a
   !> struct read at limit 1.
   subroutine test_cap_handle(error)
      type(error_type), allocatable, intent(out) :: error
      integer(int8), allocatable :: bytes(:)
      integer :: err

      call shape_root_cap(bytes, err)
      call check_(error, err == CAPNP_OK, 'caph: root build')
      if (allocated(error)) return
      call row_cap_handle(error, bytes, 0, .true., 'root cap limit 0')

      call shape_cap(bytes, err)
      call check_(error, err == CAPNP_OK, 'caph: child build')
      if (allocated(error)) return
      call row_cap_handle(error, bytes, 1, .false., 'child cap limit 1')
   end subroutine test_cap_handle

   subroutine shape_data(bytes, err)
      integer(int8), allocatable, intent(out) :: bytes(:)
      integer, intent(out) :: err
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root
      call capnp_message_init_builder(msg, err)
      if (err /= CAPNP_OK) return
      root = capnp_new_struct(msg, 1, 0, err)
      if (err == CAPNP_OK) call capnp_set_i32(root, 0_int64, 7_int32, err)
      if (err == CAPNP_OK) call capnp_set_root(msg, root, err)
      if (err == CAPNP_OK) call capnp_serialize_bytes(msg, bytes, err)
      call capnp_message_free(msg)
   end subroutine shape_data

   subroutine shape_pointer(bytes, err)
      integer(int8), allocatable, intent(out) :: bytes(:)
      integer, intent(out) :: err
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root, child
      call capnp_message_init_builder(msg, err)
      if (err /= CAPNP_OK) return
      root = capnp_new_struct(msg, 1, 1, err)
      if (err == CAPNP_OK) call capnp_set_i32(root, 0_int64, 1_int32, err)
      if (err == CAPNP_OK) child = capnp_new_struct(msg, 1, 0, err)
      if (err == CAPNP_OK) call capnp_set_i32(child, 0_int64, 7_int32, err)
      if (err == CAPNP_OK) call capnp_setp(root, 0, child, err)
      if (err == CAPNP_OK) call capnp_set_root(msg, root, err)
      if (err == CAPNP_OK) call capnp_serialize_bytes(msg, bytes, err)
      call capnp_message_free(msg)
   end subroutine shape_pointer

   subroutine shape_list(bytes, err)
      integer(int8), allocatable, intent(out) :: bytes(:)
      integer, intent(out) :: err
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: list, elem
      call capnp_message_init_builder(msg, err)
      if (err /= CAPNP_OK) return
      list = capnp_new_composite_list(msg, 1_int64, 1, 0, err)
      if (err == CAPNP_OK) elem = capnp_list_get_struct(list, 0, err)
      if (err == CAPNP_OK) call capnp_set_i32(elem, 0_int64, 7_int32, err)
      if (err == CAPNP_OK) call capnp_set_root(msg, list, err)
      if (err == CAPNP_OK) call capnp_serialize_bytes(msg, bytes, err)
      call capnp_message_free(msg)
   end subroutine shape_list

   subroutine shape_listptr(bytes, err)
      integer(int8), allocatable, intent(out) :: bytes(:)
      integer, intent(out) :: err
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: list, elem, child
      call capnp_message_init_builder(msg, err)
      if (err /= CAPNP_OK) return
      list = capnp_new_composite_list(msg, 1_int64, 0, 1, err)
      if (err == CAPNP_OK) elem = capnp_list_get_struct(list, 0, err)
      if (err == CAPNP_OK) child = capnp_new_struct(msg, 1, 0, err)
      if (err == CAPNP_OK) call capnp_set_i32(child, 0_int64, 7_int32, err)
      if (err == CAPNP_OK) call capnp_setp(elem, 0, child, err)
      if (err == CAPNP_OK) call capnp_set_root(msg, list, err)
      if (err == CAPNP_OK) call capnp_serialize_bytes(msg, bytes, err)
      call capnp_message_free(msg)
   end subroutine shape_listptr

   !> One data word (value 7) and one capability pointer, index 0.
   subroutine shape_cap(bytes, err)
      integer(int8), allocatable, intent(out) :: bytes(:)
      integer, intent(out) :: err
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root, cap
      call capnp_message_init_builder(msg, err)
      if (err /= CAPNP_OK) return
      root = capnp_new_struct(msg, 1, 1, err)
      if (err == CAPNP_OK) call capnp_set_i32(root, 0_int64, 7_int32, err)
      if (err == CAPNP_OK) then
         cap = capnp_ptr_t()
         cap%msg => msg
         cap%live_gen = msg%live_gen
         cap%kind = CAPNP_PK_CAP
         cap%capidx = 0_int64
         call capnp_setp(root, 0, cap, err)
      end if
      if (err == CAPNP_OK) call capnp_set_root(msg, root, err)
      if (err == CAPNP_OK) call capnp_serialize_bytes(msg, bytes, err)
      call capnp_message_free(msg)
   end subroutine shape_cap

   !> Read at nesting limit 1 against a one-entry cap table. totalSize
   !> rejects the pointer. copyPointer copies the capability, and the
   !> copy keeps value 7 and cap index 0.
   subroutine row_cap_copy(error, bytes)
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), intent(in) :: bytes(:)
      type(capnp_message_t), target :: msg, dst
      type(capnp_ptr_t) :: root, copied, child
      character(len=:), allocatable :: why
      integer(int64) :: got
      integer :: err
      if (allocated(error)) return
      call open_at(bytes, 1, msg, root, err, why)
      call check_(error, err == CAPNP_OK .and. capnp_get_i32(root, 0_int64) == 7_int32, &
                  'cap limit 1: read')
      if (.not. allocated(error)) then
         why = ''
         got = capnp_total_size(root, err, why)
         call check_(error, err == CAPNP_ERR_DEPTH .and. why == short_nest, &
                     'cap limit 1: totalSize')
      end if
      if (.not. allocated(error)) then
         call capnp_message_init_builder(dst, err)
         why = ''
         copied = capnp_copy(dst, root, err, src_ncaps=1_int64, why=why)
         call check_(error, err == CAPNP_OK .and. copied%kind == CAPNP_PK_STRUCT .and. &
                     capnp_get_i32(copied, 0_int64) == 7_int32, 'cap limit 1: copy')
         if (.not. allocated(error)) then
            child = capnp_getp(copied, 0, err)
            call check_(error, err == CAPNP_OK .and. child%kind == CAPNP_PK_CAP .and. &
                        child%capidx == 0_int64, 'cap limit 1: copied index 0')
         end if
         call capnp_message_free(dst)
      end if
      call capnp_message_free(msg)
   end subroutine row_cap_copy

   subroutine shape_far(bytes, err)
      integer(int8), allocatable, intent(out) :: bytes(:)
      integer, intent(out) :: err
      type(capnp_message_t), target :: msg
      type(capnp_builder_options_t) :: opt
      type(capnp_ptr_t) :: root
      opt%first_segment_words = 1_int64
      opt%allocation_strategy = CAPNP_ALLOC_GROW_HEURISTICALLY
      call capnp_message_init_builder(msg, err, options=opt)
      if (err /= CAPNP_OK) return
      root = capnp_new_struct(msg, 1, 0, err)
      if (err == CAPNP_OK) call capnp_set_i32(root, 0_int64, 7_int32, err)
      if (err == CAPNP_OK) call capnp_set_root(msg, root, err)
      if (err == CAPNP_OK) call capnp_serialize_bytes(msg, bytes, err)
      call capnp_message_free(msg)
   end subroutine shape_far

   subroutine open_at(bytes, limit, msg, root, err, why)
      integer(int8), intent(in) :: bytes(:)
      integer, intent(in) :: limit
      type(capnp_message_t), intent(inout), target :: msg
      type(capnp_ptr_t), intent(out) :: root
      integer, intent(out) :: err
      character(len=:), allocatable, intent(inout) :: why
      root = capnp_ptr_t()
      why = ''
      call capnp_deserialize_bytes(bytes, msg, err, depth_limit=limit)
      if (err /= CAPNP_OK) return
      root = capnp_root_why(msg, err, why)
   end subroutine open_at

   subroutine row_read_fail(error, bytes, tag)
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), intent(in) :: bytes(:)
      character(len=*), intent(in) :: tag
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root
      character(len=:), allocatable :: why
      integer :: err
      if (allocated(error)) return
      call open_at(bytes, 0, msg, root, err, why)
      call check_(error, err == CAPNP_ERR_DEPTH .and. why == long_nest, &
                  tag // ': pointer read is rejected')
      call capnp_message_free(msg)
   end subroutine row_read_fail

   subroutine row_remaining_zero(error, bytes)
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), intent(in) :: bytes(:)
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root
      character(len=:), allocatable :: why
      integer(int64) :: words
      integer :: err
      if (allocated(error)) return
      call open_at(bytes, 1, msg, root, err, why)
      if (err /= CAPNP_OK) then
         call check_(error, .false., 'in-hand remaining 0: read')
         call capnp_message_free(msg)
         return
      end if
      msg%depth_limit = 0
      why = ''
      words = capnp_total_size(root, err, why)
      call check_(error, err == CAPNP_OK .and. words == 1_int64, &
                  'in-hand remaining 0: totalSize is 1')
      if (.not. allocated(error)) then
         call expect_copy_struct(error, root, 24, 7_int32, &
                                 'in-hand remaining 0: copy of the struct body')
      end if
      call capnp_message_free(msg)
   end subroutine row_remaining_zero

   subroutine row_struct_ok(error, bytes, limit, words, flat, value, tag)
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), intent(in) :: bytes(:)
      integer, intent(in) :: limit, flat
      integer(int64), intent(in) :: words
      integer(int32), intent(in) :: value
      character(len=*), intent(in) :: tag
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root
      character(len=:), allocatable :: why
      integer(int64) :: got
      integer :: err
      if (allocated(error)) return
      call open_at(bytes, limit, msg, root, err, why)
      call check_(error, err == CAPNP_OK .and. capnp_get_i32(root, 0_int64) == value, &
                  tag // ': read')
      if (.not. allocated(error)) then
         why = ''
         got = capnp_total_size(root, err, why)
         call check_(error, err == CAPNP_OK .and. got == words, tag // ': totalSize')
      end if
      if (.not. allocated(error)) then
         call expect_copy_struct(error, root, flat, value, tag // ': copy')
      end if
      call capnp_message_free(msg)
   end subroutine row_struct_ok

   subroutine row_struct_fail(error, bytes, limit, value, tag)
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), intent(in) :: bytes(:)
      integer, intent(in) :: limit
      integer(int32), intent(in) :: value
      character(len=*), intent(in) :: tag
      type(capnp_message_t), target :: msg, dst
      type(capnp_ptr_t) :: root, copied
      character(len=:), allocatable :: why
      integer(int64) :: got
      integer :: err
      if (allocated(error)) return
      call open_at(bytes, limit, msg, root, err, why)
      call check_(error, err == CAPNP_OK .and. capnp_get_i32(root, 0_int64) == value, &
                  tag // ': read')
      if (.not. allocated(error)) then
         why = ''
         got = capnp_total_size(root, err, why)
         call check_(error, err == CAPNP_ERR_DEPTH .and. why == short_nest, &
                     tag // ': totalSize')
      end if
      if (.not. allocated(error)) then
         call capnp_message_init_builder(dst, err)
         why = ''
         copied = capnp_copy(dst, root, err, why=why)
         call check_(error, err == CAPNP_ERR_DEPTH .and. why == long_nest .and. &
                     copied%kind == CAPNP_PK_STRUCT .and. &
                     capnp_get_i32(copied, 0_int64) == value, tag // ': copy')
         call capnp_message_free(dst)
      end if
      call capnp_message_free(msg)
   end subroutine row_struct_fail

   subroutine row_list_ok(error, bytes, limit, words, flat, tag)
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), intent(in) :: bytes(:)
      integer, intent(in) :: limit, flat
      integer(int64), intent(in) :: words
      character(len=*), intent(in) :: tag
      type(capnp_message_t), target :: msg, dst
      type(capnp_ptr_t) :: root, copied
      integer(int8), allocatable :: gotb(:)
      character(len=:), allocatable :: why
      integer(int64) :: got
      integer :: err
      if (allocated(error)) return
      call open_at(bytes, limit, msg, root, err, why)
      call check_(error, err == CAPNP_OK .and. root%kind == CAPNP_PK_LIST, tag // ': read')
      if (.not. allocated(error)) then
         why = ''
         got = capnp_total_size(root, err, why)
         call check_(error, err == CAPNP_OK .and. got == words, tag // ': totalSize')
      end if
      if (.not. allocated(error)) then
         call capnp_message_init_builder(dst, err)
         why = ''
         copied = capnp_copy(dst, root, err, why=why)
         call check_(error, err == CAPNP_OK, tag // ': copy')
         if (.not. allocated(error)) then
            got = capnp_total_size(copied, err)
            call check_(error, err == CAPNP_OK .and. got == words, tag // ': copy size')
         end if
         if (.not. allocated(error)) then
            call capnp_set_root(dst, copied, err)
            call capnp_serialize_bytes(dst, gotb, err)
            call check_(error, err == CAPNP_OK .and. allocated(gotb) .and. size(gotb) == flat, &
                        tag // ': flat')
         end if
         call capnp_message_free(dst)
      end if
      call capnp_message_free(msg)
   end subroutine row_list_ok

   subroutine row_list_fail(error, bytes, limit, tag)
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), intent(in) :: bytes(:)
      integer, intent(in) :: limit
      character(len=*), intent(in) :: tag
      type(capnp_message_t), target :: msg, dst
      type(capnp_ptr_t) :: root, copied
      character(len=:), allocatable :: why
      integer(int64) :: got
      integer :: err
      if (allocated(error)) return
      call open_at(bytes, limit, msg, root, err, why)
      call check_(error, err == CAPNP_OK .and. root%kind == CAPNP_PK_LIST, tag // ': read')
      if (.not. allocated(error)) then
         why = ''
         got = capnp_total_size(root, err, why)
         call check_(error, err == CAPNP_ERR_DEPTH .and. why == short_nest, &
                     tag // ': totalSize')
      end if
      if (.not. allocated(error)) then
         call capnp_message_init_builder(dst, err)
         why = ''
         copied = capnp_copy(dst, root, err, why=why)
         call check_(error, err == CAPNP_ERR_DEPTH .and. why == long_nest, tag // ': copy')
         call capnp_message_free(dst)
      end if
      call capnp_message_free(msg)
   end subroutine row_list_fail

   subroutine expect_copy_struct(error, src, flat, value, tag)
      type(error_type), allocatable, intent(inout) :: error
      type(capnp_ptr_t), intent(in) :: src
      integer, intent(in) :: flat
      integer(int32), intent(in) :: value
      character(len=*), intent(in) :: tag
      type(capnp_message_t), target :: dst
      type(capnp_ptr_t) :: copied
      integer(int8), allocatable :: got(:)
      character(len=:), allocatable :: why
      integer :: err
      if (allocated(error)) return
      call capnp_message_init_builder(dst, err)
      why = ''
      copied = capnp_copy(dst, src, err, why=why)
      call check_(error, err == CAPNP_OK .and. capnp_get_i32(copied, 0_int64) == value, tag)
      if (.not. allocated(error)) then
         call capnp_set_root(dst, copied, err)
         call capnp_serialize_bytes(dst, got, err)
         call check_(error, err == CAPNP_OK .and. allocated(got) .and. size(got) == flat, &
                     tag // ' flat')
      end if
      call capnp_message_free(dst)
   end subroutine expect_copy_struct

   subroutine shape_grand_data(bytes, err)
      integer(int8), allocatable, intent(out) :: bytes(:)
      integer, intent(out) :: err
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root, mid, leaf
      call capnp_message_init_builder(msg, err)
      if (err /= CAPNP_OK) return
      root = capnp_new_struct(msg, 0, 1, err)
      if (err == CAPNP_OK) mid = capnp_new_struct(msg, 0, 1, err)
      if (err == CAPNP_OK) leaf = capnp_new_struct(msg, 1, 0, err)
      if (err == CAPNP_OK) call capnp_set_i32(leaf, 0_int64, 7_int32, err)
      if (err == CAPNP_OK) call capnp_setp(mid, 0, leaf, err)
      if (err == CAPNP_OK) call capnp_setp(root, 0, mid, err)
      if (err == CAPNP_OK) call capnp_set_root(msg, root, err)
      if (err == CAPNP_OK) call capnp_serialize_bytes(msg, bytes, err)
      call capnp_message_free(msg)
   end subroutine shape_grand_data

   subroutine shape_grand_ptr(bytes, err)
      integer(int8), allocatable, intent(out) :: bytes(:)
      integer, intent(out) :: err
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root, mid, grand, leaf
      call capnp_message_init_builder(msg, err)
      if (err /= CAPNP_OK) return
      root = capnp_new_struct(msg, 0, 1, err)
      if (err == CAPNP_OK) mid = capnp_new_struct(msg, 0, 1, err)
      if (err == CAPNP_OK) grand = capnp_new_struct(msg, 0, 1, err)
      if (err == CAPNP_OK) leaf = capnp_new_struct(msg, 1, 0, err)
      if (err == CAPNP_OK) call capnp_set_i32(leaf, 0_int64, 9_int32, err)
      if (err == CAPNP_OK) call capnp_setp(grand, 0, leaf, err)
      if (err == CAPNP_OK) call capnp_setp(mid, 0, grand, err)
      if (err == CAPNP_OK) call capnp_setp(root, 0, mid, err)
      if (err == CAPNP_OK) call capnp_set_root(msg, root, err)
      if (err == CAPNP_OK) call capnp_serialize_bytes(msg, bytes, err)
      call capnp_message_free(msg)
   end subroutine shape_grand_ptr

   subroutine shape_grand_cap(bytes, err)
      integer(int8), allocatable, intent(out) :: bytes(:)
      integer, intent(out) :: err
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root, mid, cap
      call capnp_message_init_builder(msg, err)
      if (err /= CAPNP_OK) return
      root = capnp_new_struct(msg, 0, 1, err)
      if (err == CAPNP_OK) mid = capnp_new_struct(msg, 0, 1, err)
      if (err == CAPNP_OK) then
         cap = capnp_ptr_t()
         cap%msg => msg
         cap%live_gen = msg%live_gen
         cap%kind = CAPNP_PK_CAP
         cap%capidx = 0_int64
         call capnp_setp(mid, 0, cap, err)
      end if
      if (err == CAPNP_OK) call capnp_setp(root, 0, mid, err)
      if (err == CAPNP_OK) call capnp_set_root(msg, root, err)
      if (err == CAPNP_OK) call capnp_serialize_bytes(msg, bytes, err)
      call capnp_message_free(msg)
   end subroutine shape_grand_cap

   !> Root points at a struct whose only child is a near Int32 list of four.
   subroutine shape_grand_list(bytes, err)
      integer(int8), allocatable, intent(out) :: bytes(:)
      integer, intent(out) :: err
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root, mid, list
      call capnp_message_init_builder(msg, err)
      if (err /= CAPNP_OK) return
      root = capnp_new_struct(msg, 0, 1, err)
      if (err == CAPNP_OK) mid = capnp_new_struct(msg, 0, 1, err)
      if (err == CAPNP_OK) list = capnp_new_list(msg, CAPNP_SZ_FOUR, 4_int64, err)
      if (err == CAPNP_OK) call capnp_list_set_i32(list, 0_int64, 7_int32, err)
      if (err == CAPNP_OK .and. (list%kind /= CAPNP_PK_LIST .or. list%seg /= mid%seg)) &
         err = CAPNP_ERR_KIND
      if (err == CAPNP_OK) call capnp_setp(mid, 0, list, err)
      if (err == CAPNP_OK) call capnp_setp(root, 0, mid, err)
      if (err == CAPNP_OK) call capnp_set_root(msg, root, err)
      if (err == CAPNP_OK) call capnp_serialize_bytes(msg, bytes, err)
      call capnp_message_free(msg)
   end subroutine shape_grand_list

   !> Root points at a struct whose only child is a single far pad to data word 7.
   subroutine shape_grand_far(bytes, err)
      integer(int8), allocatable, intent(out) :: bytes(:)
      integer, intent(out) :: err
      type(capnp_message_t), target :: msg
      type(capnp_builder_options_t) :: opt
      type(capnp_ptr_t) :: root, mid, leaf
      opt%first_segment_words = 3_int64
      opt%allocation_strategy = CAPNP_ALLOC_GROW_HEURISTICALLY
      call capnp_message_init_builder(msg, err, options=opt)
      if (err /= CAPNP_OK) return
      root = capnp_new_struct(msg, 0, 1, err)
      if (err == CAPNP_OK) mid = capnp_new_struct(msg, 0, 1, err)
      if (err == CAPNP_OK) leaf = capnp_new_struct(msg, 1, 0, err)
      if (err == CAPNP_OK) call capnp_set_i32(leaf, 0_int64, 7_int32, err)
      if (err == CAPNP_OK .and. leaf%seg == mid%seg) err = CAPNP_ERR_KIND
      if (err == CAPNP_OK) call capnp_setp(mid, 0, leaf, err)
      if (err == CAPNP_OK) call capnp_setp(root, 0, mid, err)
      if (err == CAPNP_OK) call capnp_set_root(msg, root, err)
      if (err == CAPNP_OK) call capnp_serialize_bytes(msg, bytes, err)
      call capnp_message_free(msg)
   end subroutine shape_grand_far

   !> Root points at B. B holds data word 7 and one pointer to data word 9.
   subroutine shape_b_data_ptr(bytes, err)
      integer(int8), allocatable, intent(out) :: bytes(:)
      integer, intent(out) :: err
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root, bee, leaf
      call capnp_message_init_builder(msg, err)
      if (err /= CAPNP_OK) return
      root = capnp_new_struct(msg, 0, 1, err)
      if (err == CAPNP_OK) bee = capnp_new_struct(msg, 1, 1, err)
      if (err == CAPNP_OK) call capnp_set_i32(bee, 0_int64, 7_int32, err)
      if (err == CAPNP_OK) leaf = capnp_new_struct(msg, 1, 0, err)
      if (err == CAPNP_OK) call capnp_set_i32(leaf, 0_int64, 9_int32, err)
      if (err == CAPNP_OK) call capnp_setp(bee, 0, leaf, err)
      if (err == CAPNP_OK) call capnp_setp(root, 0, bee, err)
      if (err == CAPNP_OK) call capnp_set_root(msg, root, err)
      if (err == CAPNP_OK) call capnp_serialize_bytes(msg, bytes, err)
      call capnp_message_free(msg)
   end subroutine shape_b_data_ptr

   subroutine shape_root_cap(bytes, err)
      integer(int8), allocatable, intent(out) :: bytes(:)
      integer, intent(out) :: err
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: cap
      call capnp_message_init_builder(msg, err)
      if (err /= CAPNP_OK) return
      cap = capnp_ptr_t()
      cap%msg => msg
      cap%live_gen = msg%live_gen
      cap%kind = CAPNP_PK_CAP
      cap%capidx = 0_int64
      call capnp_set_root(msg, cap, err)
      if (err == CAPNP_OK) call capnp_serialize_bytes(msg, bytes, err)
      call capnp_message_free(msg)
   end subroutine shape_root_cap

   subroutine row_grand(error, bytes, limit, tag, words, value)
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), intent(in) :: bytes(:)
      integer, intent(in) :: limit
      character(len=*), intent(in) :: tag
      integer(int64), intent(in) :: words
      integer(int32), intent(in) :: value
      type(capnp_message_t), target :: msg, dst
      type(capnp_ptr_t) :: root, mid, copied, leaf
      character(len=:), allocatable :: why
      character(len=32) :: lab
      integer(int64) :: got
      integer :: err
      logical :: allow
      if (allocated(error)) return
      write (lab, '(a,1x,i0)') tag, limit
      call open_at(bytes, limit, msg, root, err, why)
      call check_(error, err == CAPNP_OK .and. root%kind == CAPNP_PK_STRUCT, &
                  trim(lab) // ': root')
      if (allocated(error)) then
         call capnp_message_free(msg)
         return
      end if
      mid = capnp_getp(root, 0, err)
      if (limit == 1) then
         call check_(error, err == CAPNP_ERR_DEPTH, trim(lab) // ': non-root read')
         call capnp_message_free(msg)
         return
      end if
      call check_(error, err == CAPNP_OK .and. mid%kind == CAPNP_PK_STRUCT, &
                  trim(lab) // ': struct in hand')
      if (allocated(error)) then
         call capnp_message_free(msg)
         return
      end if
      ! Data-only grandchild is readable once the limit reaches 3.
      ! A pointer-bearing grandchild still has a child past that limit.
      allow = tag == 'data' .and. limit >= 3
      why = ''
      got = capnp_total_size(mid, err, why)
      if (allow) then
         call check_(error, err == CAPNP_OK .and. got == words, trim(lab) // ': totalSize')
      else
         call check_(error, err == CAPNP_ERR_DEPTH .and. why == short_nest, &
                     trim(lab) // ': totalSize')
      end if
      if (.not. allocated(error)) then
         call capnp_message_init_builder(dst, err)
         why = ''
         copied = capnp_copy(dst, mid, err, why=why)
         if (allow) then
            call check_(error, err == CAPNP_OK .and. copied%kind == CAPNP_PK_STRUCT, &
                        trim(lab) // ': copy')
            if (.not. allocated(error)) then
               leaf = capnp_getp(copied, 0, err)
               call check_(error, err == CAPNP_OK .and. capnp_get_i32(leaf, 0_int64) == value, &
                           trim(lab) // ': copied value')
            end if
         else
            call check_(error, err == CAPNP_ERR_DEPTH .and. why == long_nest, &
                        trim(lab) // ': copy')
         end if
         call capnp_message_free(dst)
      end if
      call capnp_message_free(msg)
   end subroutine row_grand

   !> The struct in hand has one child: an Int32 list, or a far pad to a data word.
   !> Limit 2 throws. Limit 3 counts the child and skips the landing pad.
   subroutine row_grand_leaf(error, bytes, limit, tag, words)
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), intent(in) :: bytes(:)
      integer, intent(in) :: limit
      character(len=*), intent(in) :: tag
      integer(int64), intent(in) :: words
      type(capnp_message_t), target :: msg, dst
      type(capnp_ptr_t) :: root, mid, copied, leaf
      character(len=:), allocatable :: why
      character(len=32) :: lab
      integer(int64) :: got
      integer :: err, cerr
      logical :: allow, child_ok
      if (allocated(error)) return
      write (lab, '(a,1x,i0)') tag, limit
      call open_at(bytes, limit, msg, root, err, why)
      call check_(error, err == CAPNP_OK .and. root%kind == CAPNP_PK_STRUCT, &
                  trim(lab) // ': root')
      if (allocated(error)) then
         call capnp_message_free(msg)
         return
      end if
      mid = capnp_getp(root, 0, err)
      if (limit == 1) then
         call check_(error, err == CAPNP_ERR_DEPTH, trim(lab) // ': non-root read')
         call capnp_message_free(msg)
         return
      end if
      call check_(error, err == CAPNP_OK .and. mid%kind == CAPNP_PK_STRUCT, &
                  trim(lab) // ': struct in hand')
      if (allocated(error)) then
         call capnp_message_free(msg)
         return
      end if
      allow = limit >= 3
      why = ''
      got = capnp_total_size(mid, err, why)
      if (allow) then
         call check_(error, err == CAPNP_OK .and. got == words, trim(lab) // ': totalSize')
      else
         call check_(error, err == CAPNP_ERR_DEPTH .and. why == short_nest .and. got /= words, &
                     trim(lab) // ': totalSize')
      end if
      if (.not. allocated(error)) then
         call capnp_message_init_builder(dst, err)
         why = ''
         copied = capnp_copy(dst, mid, err, why=why)
         if (allow) then
            call check_(error, err == CAPNP_OK .and. copied%kind == CAPNP_PK_STRUCT, &
                        trim(lab) // ': copy')
            if (.not. allocated(error)) then
               leaf = capnp_getp(copied, 0, err)
               if (tag == 'list') then
                  child_ok = err == CAPNP_OK .and. leaf%kind == CAPNP_PK_LIST .and. &
                             capnp_list_get_i32(leaf, 0_int64, cerr) == 7_int32
               else
                  child_ok = err == CAPNP_OK .and. leaf%kind == CAPNP_PK_STRUCT .and. &
                             capnp_get_i32(leaf, 0_int64) == 7_int32
               end if
               call check_(error, child_ok, trim(lab) // ': copied child')
            end if
         else
            call check_(error, err == CAPNP_ERR_DEPTH .and. why == long_nest, &
                        trim(lab) // ': copy')
         end if
         call capnp_message_free(dst)
      end if
      call capnp_message_free(msg)
   end subroutine row_grand_leaf

   subroutine row_grand_cap(error, bytes, limit)
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), intent(in) :: bytes(:)
      integer, intent(in) :: limit
      type(capnp_message_t), target :: msg, dst
      type(capnp_ptr_t) :: root, mid, child, copied
      character(len=:), allocatable :: why
      character(len=32) :: lab
      integer(int64) :: got
      integer :: err
      if (allocated(error)) return
      write (lab, '(a,1x,i0)') 'cap', limit
      call open_at(bytes, limit, msg, root, err, why)
      call check_(error, err == CAPNP_OK, trim(lab) // ': root')
      if (allocated(error)) then
         call capnp_message_free(msg)
         return
      end if
      mid = capnp_getp(root, 0, err)
      if (limit == 1) then
         call check_(error, err == CAPNP_ERR_DEPTH, trim(lab) // ': non-root read')
         call capnp_message_free(msg)
         return
      end if
      call check_(error, err == CAPNP_OK .and. mid%kind == CAPNP_PK_STRUCT, &
                  trim(lab) // ': struct in hand')
      if (.not. allocated(error)) then
         child = capnp_getp(mid, 0, err)
         call check_(error, err == CAPNP_OK .and. child%kind == CAPNP_PK_CAP, &
                     trim(lab) // ': capability read')
      end if
      if (.not. allocated(error)) then
         why = ''
         got = capnp_total_size(mid, err, why)
         if (limit >= 3) then
            call check_(error, err == CAPNP_OK .and. got == 1_int64, trim(lab) // ': totalSize')
         else
            call check_(error, err == CAPNP_ERR_DEPTH .and. why == short_nest, &
                        trim(lab) // ': totalSize')
         end if
      end if
      if (.not. allocated(error)) then
         call capnp_message_init_builder(dst, err)
         why = ''
         copied = capnp_copy(dst, mid, err, src_ncaps=1_int64, why=why)
         call check_(error, err == CAPNP_OK .and. copied%kind == CAPNP_PK_STRUCT, &
                     trim(lab) // ': copy')
         if (.not. allocated(error)) then
            child = capnp_getp(copied, 0, err)
            call check_(error, err == CAPNP_OK .and. child%kind == CAPNP_PK_CAP .and. &
                        child%capidx == 0_int64, trim(lab) // ': copied index')
         end if
         call capnp_message_free(dst)
      end if
      call capnp_message_free(msg)
   end subroutine row_grand_cap

   !> Limit 2. B is in hand with data word 7 and a pointer to data word 9.
   !> totalSize throws. The copy returns a depth error.
   subroutine row_b_limit2(error, bytes)
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), intent(in) :: bytes(:)
      type(capnp_message_t), target :: msg, dst
      type(capnp_ptr_t) :: root, bee, copied
      character(len=:), allocatable :: why
      integer(int64) :: got
      integer :: err
      if (allocated(error)) return
      call open_at(bytes, 2, msg, root, err, why)
      call check_(error, err == CAPNP_OK, 'B limit 2: root')
      if (allocated(error)) then
         call capnp_message_free(msg)
         return
      end if
      bee = capnp_getp(root, 0, err)
      call check_(error, err == CAPNP_OK .and. bee%kind == CAPNP_PK_STRUCT .and. &
                  capnp_get_i32(bee, 0_int64) == 7_int32, 'B limit 2: data word 7')
      if (.not. allocated(error)) then
         why = ''
         got = capnp_total_size(bee, err, why)
         call check_(error, err == CAPNP_ERR_DEPTH .and. why == short_nest .and. got /= 3_int64, &
                     'B limit 2: totalSize')
      end if
      if (.not. allocated(error)) then
         call capnp_message_init_builder(dst, err)
         why = ''
         copied = capnp_copy(dst, bee, err, why=why)
         call check_(error, err == CAPNP_ERR_DEPTH .and. why == long_nest, 'B limit 2: copy')
         call capnp_message_free(dst)
      end if
      call capnp_message_free(msg)
   end subroutine row_b_limit2

   subroutine row_cap_handle(error, bytes, limit, is_root, tag)
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), intent(in) :: bytes(:)
      integer, intent(in) :: limit
      logical, intent(in) :: is_root
      character(len=*), intent(in) :: tag
      type(capnp_message_t), target :: msg, dst
      type(capnp_ptr_t) :: root, cap, copied
      character(len=:), allocatable :: why
      integer(int64) :: got
      integer :: err
      if (allocated(error)) return
      call open_at(bytes, limit, msg, root, err, why)
      if (is_root) then
         call check_(error, err == CAPNP_OK .and. root%kind == CAPNP_PK_CAP .and. &
                     root%capidx == 0_int64, tag // ': read')
         cap = root
      else
         call check_(error, err == CAPNP_OK .and. capnp_get_i32(root, 0_int64) == 7_int32, &
                     tag // ': struct')
         if (.not. allocated(error)) then
            cap = capnp_getp(root, 0, err)
            call check_(error, err == CAPNP_OK .and. cap%kind == CAPNP_PK_CAP .and. &
                        cap%capidx == 0_int64, tag // ': read')
         end if
      end if
      if (allocated(error)) then
         call capnp_message_free(msg)
         return
      end if
      why = ''
      got = capnp_total_size(cap, err, why)
      call check_(error, err == CAPNP_ERR_DEPTH .and. why == short_nest .and. got == 0_int64, &
                  tag // ': totalSize')
      if (.not. allocated(error)) then
         call capnp_message_init_builder(dst, err)
         why = ''
         copied = capnp_copy(dst, cap, err, src_ncaps=1_int64, why=why)
         call check_(error, err == CAPNP_OK .and. copied%kind == CAPNP_PK_CAP .and. &
                     copied%capidx == 0_int64, tag // ': copy')
         call capnp_message_free(dst)
      end if
      call capnp_message_free(msg)
   end subroutine row_cap_handle

   !> A zero-word list whose offset lies past the segment. 1.4.0 clamps the
   !> target to the segment end, so totalSize and copy count only the struct.
   subroutine test_zero_list(error)
      type(error_type), allocatable, intent(out) :: error
      call row_zero_near(error, wp_make_list(5_int32, CAPNP_SZ_BYTE, 0_int64), &
                         CAPNP_SZ_BYTE, 0_int64, 'byte0')
      if (allocated(error)) return
      call row_zero_near(error, wp_make_list(5_int32, CAPNP_SZ_VOID, 10_int64), &
                         CAPNP_SZ_VOID, 10_int64, 'void10')
      if (allocated(error)) return
      call row_zero_far(error)
   end subroutine test_zero_list

   subroutine row_zero_near(error, listw, esize, nelem, tag)
      type(error_type), allocatable, intent(inout) :: error
      integer(int64), intent(in) :: listw, nelem
      integer, intent(in) :: esize
      character(len=*), intent(in) :: tag
      integer(int8), allocatable :: bytes(:)
      allocate (bytes(0:23))
      bytes = 0_int8
      call cp_put_i32(bytes, 0_int64, 0_int32)
      call cp_put_i32(bytes, 4_int64, 2_int32)
      call cp_put_i64(bytes, 8_int64, wp_make_struct(0_int32, 0_int32, 1_int32))
      call cp_put_i64(bytes, 16_int64, listw)
      call check_zero(error, bytes, esize, nelem, tag)
   end subroutine row_zero_near

   subroutine row_zero_far(error)
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), allocatable :: bytes(:)
      allocate (bytes(0:39))
      bytes = 0_int8
      call cp_put_i32(bytes, 0_int64, 1_int32)
      call cp_put_i32(bytes, 4_int64, 2_int32)
      call cp_put_i32(bytes, 8_int64, 1_int32)
      call cp_put_i64(bytes, 16_int64, wp_make_struct(0_int32, 0_int32, 1_int32))
      call cp_put_i64(bytes, 24_int64, wp_make_far(.false., 0_int64, 1_int64))
      call cp_put_i64(bytes, 32_int64, wp_make_list(5_int32, CAPNP_SZ_BYTE, 0_int64))
      call check_zero(error, bytes, CAPNP_SZ_BYTE, 0_int64, 'far0')
   end subroutine row_zero_far

   subroutine check_zero(error, bytes, esize, nelem, tag)
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), intent(in) :: bytes(:)
      integer, intent(in) :: esize
      integer(int64), intent(in) :: nelem
      character(len=*), intent(in) :: tag
      type(capnp_message_t), target :: msg, dst
      type(capnp_ptr_t) :: root, child, copied
      character(len=:), allocatable :: why
      integer(int64) :: got
      integer :: err
      if (allocated(error)) return
      call open_at(bytes, 64, msg, root, err, why)
      call check_(error, err == CAPNP_OK .and. root%kind == CAPNP_PK_STRUCT, tag // ': root')
      if (allocated(error)) then
         call capnp_message_free(msg)
         return
      end if
      child = capnp_getp(root, 0, err)
      call check_(error, err == CAPNP_OK .and. child%kind == CAPNP_PK_LIST .and. &
                  child%esize == esize .and. child%nelem == nelem, tag // ': getp')
      if (.not. allocated(error)) then
         why = ''
         got = capnp_total_size(root, err, why)
         call check_(error, err == CAPNP_OK .and. got == 1_int64, tag // ': totalSize')
      end if
      if (.not. allocated(error)) then
         call capnp_message_init_builder(dst, err)
         why = ''
         copied = capnp_copy(dst, root, err, why=why)
         if (err == CAPNP_OK) got = capnp_total_size(copied, err)
         call check_(error, err == CAPNP_OK .and. got == 1_int64, tag // ': copy')
         call capnp_message_free(dst)
      end if
      call capnp_message_free(msg)
   end subroutine check_zero

   !> An untyped root follows a far pad before nesting, so an out-of-bounds
   !> pad is a bounds error at every limit. getPointerType on a child far
   !> does the same. totalSize and a struct or list read nest before follow.
   subroutine test_far_order(error)
      type(error_type), allocatable, intent(out) :: error
      integer(int8), allocatable :: bytes(:)
      call row_far_pad(error, .false., 'far')
      if (allocated(error)) return
      call row_far_pad(error, .true., 'dfar')
      if (allocated(error)) return
      call frame_words([wp_make_struct(0_int32, 0_int32, 1_int32), &
                        wp_make_far(.false., 5_int64, 0_int64)], bytes)
      call row_child_far(error, bytes, 'childfar')
      if (allocated(error)) return
      call frame_words([wp_make_struct(0_int32, 0_int32, 1_int32), &
                        wp_make_far(.true., 5_int64, 0_int64)], bytes)
      call row_child_far(error, bytes, 'childdfar')
      if (allocated(error)) return
      call frame_words([wp_make_struct(0_int32, 0_int32, 1_int32), &
                        wp_make_far(.false., 0_int64, 7_int64)], bytes)
      call row_child_seg(error, bytes, 'childmiss')
      if (allocated(error)) return
      call frame_zero_seg(bytes)
      call row_child_seg(error, bytes, 'childzero')
      if (allocated(error)) return
      call frame_words([wp_make_struct(0_int32, 0_int32, 1_int32), &
                        wp_make_list(0_int32, CAPNP_SZ_BYTE, 100_int64)], bytes)
      call row_child_list(error, bytes, 'nearlist')
      if (allocated(error)) return
      call frame_words([wp_make_struct(0_int32, 0_int32, 1_int32), &
                        wp_make_struct(0_int32, 0_int32, 1_int32), &
                        wp_make_far(.false., 5_int64, 0_int64)], bytes)
      call row_mid_far(error, bytes, 'midfar')
      if (allocated(error)) return
      call frame_words([wp_make_struct(0_int32, 0_int32, 1_int32), &
                        wp_make_far(.false., 2_int64, 0_int64), &
                        wp_make_struct(0_int32, 1_int32, 0_int32), 0_int64], bytes)
      call row_far_ok(error, bytes, 'farok')
      if (allocated(error)) return
      call row_dfar_cap(error, 1, 'dfarcap1')
      if (allocated(error)) return
      call row_dfar_cap(error, 2, 'dfarcap2')
      if (allocated(error)) return
      call row_dfar_root(error, 0, 'dfarroot0')
      if (allocated(error)) return
      call row_dfar_root(error, 1, 'dfarroot1')
      if (allocated(error)) return
      call row_dfar_root(error, 2, 'dfarroot2')
      if (allocated(error)) return
      call row_inhand_cap(error)
      if (allocated(error)) return
      call row_null_lists(error)
      if (allocated(error)) return
      call row_far_cap_budget(error)
      if (allocated(error)) return
      call row_unknown_child(error)
      if (allocated(error)) return
      call row_void_budget(error)
      if (allocated(error)) return
      call row_plist_far(error)
   end subroutine test_far_order

   subroutine row_far_pad(error, two, tag)
      type(error_type), allocatable, intent(inout) :: error
      logical, intent(in) :: two
      character(len=*), intent(in) :: tag
      integer(int8), allocatable :: bytes(:)
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root
      character(len=:), allocatable :: why
      integer :: err
      if (allocated(error)) return
      allocate (bytes(0:15))
      bytes = 0_int8
      call cp_put_i32(bytes, 0_int64, 0_int32)
      call cp_put_i32(bytes, 4_int64, 1_int32)
      call cp_put_i64(bytes, 8_int64, wp_make_far(two, 5_int64, 0_int64))
      call open_at(bytes, 0, msg, root, err, why)
      call check_(error, err == CAPNP_ERR_BOUNDS .and. why == far_bounds, tag // ' limit 0')
      call capnp_message_free(msg)
      if (allocated(error)) return
      call open_at(bytes, 1, msg, root, err, why)
      call check_(error, err == CAPNP_ERR_BOUNDS .and. why == far_bounds, tag // ' limit 1')
      call capnp_message_free(msg)
      if (allocated(error)) return
      call open_at(bytes, 2, msg, root, err, why)
      call check_(error, err == CAPNP_ERR_BOUNDS .and. why == far_bounds, tag // ' limit 2')
      call capnp_message_free(msg)
   end subroutine row_far_pad

   !> Reader limits 0, 1, and 2 on a struct whose child is an OOB far.
   !> Limit 0 rejects the root read. Limit 1 sizes and reads as depth
   !> and copies as bounds. Limit 2 is bounds on all three.
   subroutine row_child_far(error, bytes, tag)
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), intent(in) :: bytes(:)
      character(len=*), intent(in) :: tag
      if (allocated(error)) return
      call row_root_depth(error, bytes, tag)
      if (allocated(error)) return
      call row_ops(error, bytes, 1, CAPNP_ERR_DEPTH, CAPNP_ERR_BOUNDS, &
                   CAPNP_ERR_BOUNDS, short_nest, far_bounds, tag // ' 1', far_bounds)
      if (allocated(error)) return
      call row_ops(error, bytes, 2, CAPNP_ERR_BOUNDS, CAPNP_ERR_BOUNDS, &
                   CAPNP_ERR_BOUNDS, far_bounds, far_bounds, tag // ' 2', far_bounds)
   end subroutine row_child_far

   !> Unknown or zero-length segment. getPointerType and copy follow the
   !> far first, so limit 1 reports the segment. totalSize nests first.
   subroutine row_child_seg(error, bytes, tag)
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), intent(in) :: bytes(:)
      character(len=*), intent(in) :: tag
      if (allocated(error)) return
      call row_root_depth(error, bytes, tag)
      if (allocated(error)) return
      call row_ops(error, bytes, 1, CAPNP_ERR_DEPTH, CAPNP_ERR_SEGMENT, &
                   CAPNP_ERR_SEGMENT, short_nest, unknown_seg, tag // ' 1', &
                   unknown_seg)
      if (allocated(error)) return
      call row_ops(error, bytes, 2, CAPNP_ERR_SEGMENT, CAPNP_ERR_SEGMENT, &
                   CAPNP_ERR_SEGMENT, unknown_seg, unknown_seg, tag // ' 2', &
                   unknown_seg)
   end subroutine row_child_seg

   !> Near truncated list. Nesting stays ahead of the bounds check.
   subroutine row_child_list(error, bytes, tag)
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), intent(in) :: bytes(:)
      character(len=*), intent(in) :: tag
      if (allocated(error)) return
      call row_root_depth(error, bytes, tag)
      if (allocated(error)) return
      call row_ops(error, bytes, 1, CAPNP_ERR_DEPTH, CAPNP_ERR_DEPTH, &
                   CAPNP_ERR_DEPTH, short_nest, long_nest, tag // ' 1', long_nest)
      if (allocated(error)) return
      call row_ops(error, bytes, 2, CAPNP_ERR_BOUNDS, CAPNP_ERR_BOUNDS, &
                   CAPNP_ERR_BOUNDS, list_bounds, list_copy_bounds, tag // ' 2', &
                   list_read_bounds)
   end subroutine row_child_list

   subroutine row_root_depth(error, bytes, tag)
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), intent(in) :: bytes(:)
      character(len=*), intent(in) :: tag
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root
      character(len=:), allocatable :: why
      integer :: err
      if (allocated(error)) return
      call open_at(bytes, 0, msg, root, err, why)
      call check_(error, err == CAPNP_ERR_DEPTH .and. why == long_nest, tag // ' 0')
      call capnp_message_free(msg)
   end subroutine row_root_depth

   subroutine row_ops(error, bytes, limit, sz, cp, gp, szwhy, cpwhy, tag, gpwhy)
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), intent(in) :: bytes(:)
      integer, intent(in) :: limit, sz, cp, gp
      character(len=*), intent(in) :: szwhy, cpwhy, tag
      character(len=*), intent(in), optional :: gpwhy
      type(capnp_message_t), target :: msg, dst
      type(capnp_ptr_t) :: root, child, copied
      character(len=:), allocatable :: why
      integer(int64) :: words
      integer :: err
      if (allocated(error)) return
      call open_at(bytes, limit, msg, root, err, why)
      call check_(error, err == CAPNP_OK, tag // ': root')
      if (allocated(error)) then
         call capnp_message_free(msg)
         return
      end if
      if (present(gpwhy)) then
         why = ''
         child = capnp_getp_why(root, 0, err, why)
         call check_(error, err == gp .and. why == gpwhy .and. child%kind >= 0, &
                     tag // ': getp')
      else
         child = capnp_getp(root, 0, err)
         call check_(error, err == gp .and. child%kind >= 0, tag // ': getp')
      end if
      if (.not. allocated(error)) then
         why = ''
         words = capnp_total_size(root, err, why)
         call check_(error, err == sz .and. why == szwhy .and. words >= 0_int64, tag // ': size')
      end if
      if (.not. allocated(error)) then
         call capnp_message_init_builder(dst, err)
         why = ''
         copied = capnp_copy(dst, root, err, why=why)
         call check_(error, err == cp .and. why == cpwhy .and. copied%kind >= 0, tag // ': copy')
         call capnp_message_free(dst)
      end if
      call capnp_message_free(msg)
   end subroutine row_ops

   !> Struct already in hand at reader limit 2. Its child far is out of
   !> bounds. Copy of that struct is bounds. Its total size stays depth.
   subroutine row_mid_far(error, bytes, tag)
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), intent(in) :: bytes(:)
      character(len=*), intent(in) :: tag
      type(capnp_message_t), target :: msg, dst
      type(capnp_ptr_t) :: root, mid, copied
      character(len=:), allocatable :: why
      integer(int64) :: words
      integer :: err
      if (allocated(error)) return
      call open_at(bytes, 2, msg, root, err, why)
      call check_(error, err == CAPNP_OK, tag // ': root')
      if (allocated(error)) then
         call capnp_message_free(msg)
         return
      end if
      mid = capnp_getp(root, 0, err)
      call check_(error, err == CAPNP_OK .and. mid%kind == CAPNP_PK_STRUCT, tag // ': mid')
      if (.not. allocated(error)) then
         why = ''
         words = capnp_total_size(mid, err, why)
         call check_(error, err == CAPNP_ERR_DEPTH .and. why == short_nest, tag // ': size')
      end if
      if (.not. allocated(error)) then
         call capnp_message_init_builder(dst, err)
         why = ''
         copied = capnp_copy(dst, mid, err, why=why)
         call check_(error, err == CAPNP_ERR_BOUNDS .and. why == far_bounds, tag // ': copy')
         call capnp_message_free(dst)
      end if
      if (.not. allocated(error)) then
         why = ''
         words = capnp_total_size(root, err, why)
         call check_(error, err == CAPNP_ERR_DEPTH .and. why == short_nest, tag // ': root size')
      end if
      if (.not. allocated(error)) then
         call capnp_message_init_builder(dst, err)
         why = ''
         copied = capnp_copy(dst, root, err, why=why)
         call check_(error, err == CAPNP_ERR_BOUNDS .and. why == far_bounds, tag // ': root copy')
         call capnp_message_free(dst)
      end if
      call capnp_message_free(msg)
   end subroutine row_mid_far

   !> A far that lands on a one-word struct. Limit 3 sizes and copies it.
   subroutine row_far_ok(error, bytes, tag)
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), intent(in) :: bytes(:)
      character(len=*), intent(in) :: tag
      type(capnp_message_t), target :: msg, dst
      type(capnp_ptr_t) :: root, child, copied
      character(len=:), allocatable :: why
      integer(int64) :: words
      integer :: err
      if (allocated(error)) return
      call open_at(bytes, 3, msg, root, err, why)
      call check_(error, err == CAPNP_OK, tag // ': root')
      if (allocated(error)) then
         call capnp_message_free(msg)
         return
      end if
      child = capnp_getp(root, 0, err)
      call check_(error, err == CAPNP_OK .and. child%kind == CAPNP_PK_STRUCT .and. &
                  child%dwords == 1, tag // ': getp')
      if (.not. allocated(error)) then
         words = capnp_total_size(root, err)
         call check_(error, err == CAPNP_OK .and. words == 2_int64, tag // ': size')
      end if
      if (.not. allocated(error)) then
         call capnp_message_init_builder(dst, err)
         copied = capnp_copy(dst, root, err)
         if (err == CAPNP_OK) words = capnp_total_size(copied, err)
         call check_(error, err == CAPNP_OK .and. words == 2_int64, tag // ': copy')
         call capnp_message_free(dst)
      end if
      call capnp_message_free(msg)
   end subroutine row_far_ok

   !> Double-far whose tag is capability 0. The struct is in hand, so getp
   !> is a capability at limits 1 and 2. totalSize still nests first.
   subroutine row_dfar_cap(error, limit, tag)
      type(error_type), allocatable, intent(inout) :: error
      integer, intent(in) :: limit
      character(len=*), intent(in) :: tag
      integer(int8), allocatable :: bytes(:)
      type(capnp_message_t), target :: msg, dst
      type(capnp_ptr_t) :: root, child, copied
      character(len=:), allocatable :: why
      integer(int64), allocatable :: caps(:)
      integer(int64) :: words
      integer :: err
      if (allocated(error)) return
      call frame_words([wp_make_struct(0_int32, 0_int32, 1_int32), &
                        wp_make_far(.true., 2_int64, 0_int64), &
                        wp_make_far(.false., 0_int64, 0_int64), &
                        wp_make_cap(0_int64)], bytes)
      call open_at(bytes, limit, msg, root, err, why)
      call check_(error, err == CAPNP_OK, tag // ': root')
      if (allocated(error)) then
         call capnp_message_free(msg)
         return
      end if
      child = capnp_getp(root, 0, err)
      call check_(error, err == CAPNP_OK .and. child%kind == CAPNP_PK_CAP .and. &
                  child%capidx == 0_int64, tag // ': getp')
      if (.not. allocated(error)) then
         why = ''
         words = capnp_total_size(root, err, why)
         if (limit == 1) then
            call check_(error, err == CAPNP_ERR_DEPTH .and. why == short_nest, tag // ': size')
         else
            call check_(error, err == CAPNP_OK .and. words == 1_int64, tag // ': size')
         end if
      end if
      if (.not. allocated(error)) then
         call capnp_message_init_builder(dst, err)
         allocate (caps(0))
         why = ''
         copied = capnp_copy(dst, root, err, caps=caps, src_ncaps=1_int64, why=why)
         call check_(error, err == CAPNP_OK .and. size(caps) == 1 .and. caps(1) == 0_int64, &
                     tag // ': ncaps')
         if (.not. allocated(error)) call check_copied_cap(error, dst, copied, tag)
         if (.not. allocated(error)) then
            child = capnp_getp(copied, 0, err)
            call check_(error, err == CAPNP_OK .and. child%kind == CAPNP_PK_CAP .and. &
                        child%capidx == 0_int64, tag // ': copied cap')
         end if
         call capnp_message_free(dst)
      end if
      call capnp_message_free(msg)
   end subroutine row_dfar_cap

   !> The copy of a double-far capability is a one-pointer struct whose
   !> pointer word is capability 0. That is the 1.4.0 wire image.
   subroutine check_copied_cap(error, dst, copied, tag)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(error_type), allocatable, intent(inout) :: error
      type(capnp_message_t), intent(in) :: dst
      type(capnp_ptr_t), intent(in) :: copied
      character(len=*), intent(in) :: tag
      type(capnp_ptr_t) :: child
      integer(int64) :: word, words
      integer :: err
      call check_(error, copied%kind == CAPNP_PK_STRUCT .and. copied%dwords == 0 .and. &
                  copied%pwords == 1, tag // ': copied struct')
      if (allocated(error)) return
      call capnp_message_table(dst, capnp__s1)
      call capnp_seg_view(capnp__s1(copied%seg), capnp__sb1, dst)
      word = cp_get_i64(capnp__sb1, copied%off)
      call check_(error, word == wp_make_cap(0_int64), tag // ': cap word')
      if (allocated(error)) return
      child = capnp_getp(copied, 0, err)
      call check_(error, err == CAPNP_OK .and. child%kind == CAPNP_PK_CAP .and. &
                  child%capidx == 0_int64, tag // ': copied cap')
      if (allocated(error)) return
      words = capnp_total_size(copied, err)
      call check_(error, err == CAPNP_OK .and. words == 1_int64, tag // ': copied size')
   end subroutine check_copied_cap

   !> One segment, struct of one pointer, double-far at offset 2, far pad,
   !> capability 0, nesting limit 1. gfortran -fcheck=recursion used to abort
   !> in copy_depth before the cap was recorded. The flat copy is the 1.4.0
   !> two-word message: a near struct and capability index 0.
   subroutine test_dfar_cap_copy(error)
      type(error_type), allocatable, intent(out) :: error
      integer(int8), allocatable :: bytes(:), flat(:)
      integer(int8) :: want(0:23)
      type(capnp_message_t), target :: msg, dst
      type(capnp_ptr_t) :: root, copied
      character(len=:), allocatable :: why
      integer(int64), allocatable :: caps(:)
      integer :: err, i
      want = 0_int8
      call cp_put_i32(want, 4_int64, 2_int32)
      call cp_put_i64(want, 8_int64, wp_make_struct(0_int32, 0_int32, 1_int32))
      call cp_put_i64(want, 16_int64, wp_make_cap(0_int64))
      call frame_words([wp_make_struct(0_int32, 0_int32, 1_int32), &
                        wp_make_far(.true., 2_int64, 0_int64), &
                        wp_make_far(.false., 0_int64, 0_int64), &
                        wp_make_cap(0_int64)], bytes)
      call open_at(bytes, 1, msg, root, err, why)
      call check_(error, err == CAPNP_OK .and. root%kind == CAPNP_PK_STRUCT, 'dfar copy: root')
      if (allocated(error)) then
         call capnp_message_free(msg)
         return
      end if
      call capnp_message_init_builder(dst, err, first_words=2_int64)
      call check_(error, err == CAPNP_OK, 'dfar copy: builder')
      if (allocated(error)) then
         call capnp_message_free(msg)
         return
      end if
      allocate (caps(0))
      why = ''
      copied = capnp_copy(dst, root, err, caps=caps, src_ncaps=1_int64, why=why)
      call check_(error, err == CAPNP_OK .and. size(caps) == 1 .and. caps(1) == 0_int64, &
                  'dfar copy: once')
      if (.not. allocated(error)) call check_copied_cap(error, dst, copied, 'dfar copy')
      if (.not. allocated(error)) then
         call capnp_set_root(dst, copied, err)
         call check_(error, err == CAPNP_OK, 'dfar copy: set root')
      end if
      if (.not. allocated(error)) then
         call capnp_serialize_bytes(dst, flat, err)
         call check_(error, err == CAPNP_OK .and. size(flat) == size(want), 'dfar copy: length')
      end if
      if (.not. allocated(error)) then
         do i = 0, size(want) - 1
            if (flat(i) /= want(i)) then
               call note(error, 'dfar copy: flat bytes differ from 1.4.0')
               exit
            end if
         end do
      end if
      call capnp_message_free(dst)
      call capnp_message_free(msg)
   end subroutine test_dfar_cap_copy

   !> Double-far capability at the root. Limits 0, 1, and 2 all read it.
   !> totalSize nests first, so limit 0 is depth and limits 1 and 2 are 0 words.
   subroutine row_dfar_root(error, limit, tag)
      type(error_type), allocatable, intent(inout) :: error
      integer, intent(in) :: limit
      character(len=*), intent(in) :: tag
      integer(int8), allocatable :: bytes(:)
      type(capnp_message_t), target :: msg, dst
      type(capnp_ptr_t) :: root, copied
      character(len=:), allocatable :: why
      integer(int64) :: words
      integer :: err
      if (allocated(error)) return
      call frame_words([wp_make_far(.true., 1_int64, 0_int64), &
                        wp_make_far(.false., 0_int64, 0_int64), &
                        wp_make_cap(0_int64)], bytes)
      call open_at(bytes, limit, msg, root, err, why)
      call check_(error, err == CAPNP_OK .and. root%kind == CAPNP_PK_CAP .and. &
                  root%capidx == 0_int64, tag // ': read')
      if (allocated(error)) then
         call capnp_message_free(msg)
         return
      end if
      why = ''
      words = capnp_total_size(root, err, why)
      if (limit == 0) then
         call check_(error, err == CAPNP_ERR_DEPTH .and. why == short_nest .and. &
                     words == 0_int64, tag // ': size')
      else
         call check_(error, err == CAPNP_OK .and. words == 0_int64, tag // ': size')
      end if
      if (.not. allocated(error)) then
         call capnp_message_init_builder(dst, err)
         why = ''
         copied = capnp_copy(dst, root, err, src_ncaps=1_int64, why=why)
         call check_(error, err == CAPNP_OK .and. copied%kind == CAPNP_PK_CAP .and. &
                     copied%capidx == 0_int64, tag // ': copy')
         call capnp_message_free(dst)
      end if
      call capnp_message_free(msg)
   end subroutine row_dfar_root

   !> Struct read at limit 1, then the limit is set to 0 while it stays in
   !> hand. The child double-far capability is still a capability.
   subroutine row_inhand_cap(error)
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), allocatable :: bytes(:)
      type(capnp_message_t), target :: msg, dst
      type(capnp_ptr_t) :: root, child, copied
      character(len=:), allocatable :: why
      integer(int64), allocatable :: caps(:)
      integer(int64) :: words
      integer :: err
      if (allocated(error)) return
      call frame_words([wp_make_struct(0_int32, 0_int32, 1_int32), &
                        wp_make_far(.true., 2_int64, 0_int64), &
                        wp_make_far(.false., 0_int64, 0_int64), &
                        wp_make_cap(0_int64)], bytes)
      call open_at(bytes, 1, msg, root, err, why)
      call check_(error, err == CAPNP_OK .and. root%kind == CAPNP_PK_STRUCT, 'inhand: root')
      if (allocated(error)) then
         call capnp_message_free(msg)
         return
      end if
      msg%depth_limit = 0
      child = capnp_getp(root, 0, err)
      call check_(error, err == CAPNP_OK .and. child%kind == CAPNP_PK_CAP .and. &
                  child%capidx == 0_int64, 'inhand: getp')
      if (.not. allocated(error)) then
         why = ''
         words = capnp_total_size(root, err, why)
         call check_(error, err == CAPNP_ERR_DEPTH .and. why == short_nest, 'inhand: size')
      end if
      if (.not. allocated(error)) then
         call capnp_message_init_builder(dst, err)
         allocate (caps(0))
         why = ''
         copied = capnp_copy(dst, root, err, caps=caps, src_ncaps=1_int64, why=why)
         call check_(error, err == CAPNP_OK .and. size(caps) == 1 .and. caps(1) == 0_int64, &
                     'inhand: copy')
         call capnp_message_free(dst)
      end if
      call capnp_message_free(msg)
   end subroutine row_inhand_cap

   !> Null element pointers return before the nesting check. Limits 1 and 2
   !> both count and copy a one-null list, an eight-null list, and a
   !> composite whose only pointer is null.
   subroutine row_null_lists(error)
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), allocatable :: bytes(:)
      integer(int64) :: eight(8)
      integer :: limit
      if (allocated(error)) return
      eight = 0_int64
      call frame_words([wp_make_list(0_int32, CAPNP_SZ_PTR, 1_int64), 0_int64], bytes)
      do limit = 1, 2
         call row_null_one(error, bytes, limit, 1_int64, 'plist1')
         if (allocated(error)) return
      end do
      call frame_words([wp_make_list(0_int32, CAPNP_SZ_PTR, 8_int64), eight], bytes)
      do limit = 1, 2
         call row_null_one(error, bytes, limit, 8_int64, 'plist8')
         if (allocated(error)) return
      end do
      call frame_words([wp_make_list(0_int32, CAPNP_SZ_COMPOSITE, 1_int64), &
                        wp_make_struct(1_int32, 0_int32, 1_int32), 0_int64], bytes)
      do limit = 1, 2
         call row_null_one(error, bytes, limit, 2_int64, 'compnull')
         if (allocated(error)) return
      end do
   end subroutine row_null_lists

   subroutine row_null_one(error, bytes, limit, expect, tag)
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), intent(in) :: bytes(:)
      integer, intent(in) :: limit
      integer(int64), intent(in) :: expect
      character(len=*), intent(in) :: tag
      type(capnp_message_t), target :: msg, dst
      type(capnp_ptr_t) :: root, child, copied
      character(len=:), allocatable :: why
      character(len=8) :: lim
      integer(int64) :: words
      integer :: err
      if (allocated(error)) return
      write (lim, '(i0)') limit
      call open_at(bytes, limit, msg, root, err, why)
      call check_(error, err == CAPNP_OK .and. root%kind == CAPNP_PK_LIST, &
                  tag // ' ' // trim(lim) // ': root')
      if (allocated(error)) then
         call capnp_message_free(msg)
         return
      end if
      child = capnp_getp(root, 0, err)
      call check_(error, err == CAPNP_OK .and. child%kind == CAPNP_PK_NULL, &
                  tag // ' ' // trim(lim) // ': getp')
      if (.not. allocated(error)) then
         words = capnp_total_size(root, err)
         call check_(error, err == CAPNP_OK .and. words == expect, &
                     tag // ' ' // trim(lim) // ': size')
      end if
      if (.not. allocated(error)) then
         call capnp_message_init_builder(dst, err)
         copied = capnp_copy(dst, root, err)
         if (err == CAPNP_OK) words = capnp_total_size(copied, err)
         call check_(error, err == CAPNP_OK .and. words == expect, &
                     tag // ' ' // trim(lim) // ': copy')
         call capnp_message_free(dst)
      end if
      call capnp_message_free(msg)
   end subroutine row_null_one

   subroutine frame_words(words, bytes)
      integer(int64), intent(in) :: words(:)
      integer(int8), allocatable, intent(out) :: bytes(:)
      integer :: i, n
      n = size(words)
      allocate (bytes(0:(n + 1)*8 - 1))
      bytes = 0_int8
      call cp_put_i32(bytes, 0_int64, 0_int32)
      call cp_put_i32(bytes, 4_int64, int(n, int32))
      do i = 1, n
         call cp_put_i64(bytes, int(i, int64)*8_int64, words(i))
      end do
   end subroutine frame_words

   !> One live segment and a zero-length second segment.
   subroutine frame_zero_seg(bytes)
      integer(int8), allocatable, intent(out) :: bytes(:)
      allocate (bytes(0:31))
      bytes = 0_int8
      call cp_put_i32(bytes, 0_int64, 1_int32)
      call cp_put_i32(bytes, 4_int64, 2_int32)
      call cp_put_i32(bytes, 8_int64, 0_int32)
      call cp_put_i64(bytes, 16_int64, wp_make_struct(0_int32, 0_int32, 1_int32))
      call cp_put_i64(bytes, 24_int64, wp_make_far(.false., 0_int64, 1_int64))
   end subroutine frame_zero_seg

   !> 64 and 1024 both stop a 5000-node reader chain. The reader's configured limit is the cap on this read.
   subroutine row_chain_capped(error, bytes, limit, tag)
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), intent(in) :: bytes(:)
      integer, intent(in) :: limit
      character(len=*), intent(in) :: tag
      type(capnp_message_t), target :: msg, dst
      type(capnp_ptr_t) :: root, copied
      character(len=:), allocatable :: why
      integer(int64) :: words
      integer :: err
      if (allocated(error)) return
      call capnp_deserialize_bytes(bytes, msg, err, depth_limit=limit)
      root = capnp_root(msg, err)
      call check_(error, err == CAPNP_OK, tag // ': root')
      if (allocated(error)) then
         call capnp_message_free(msg)
         return
      end if
      why = ''
      words = capnp_total_size(root, err, why)
      call check_(error, err == CAPNP_ERR_DEPTH .and. why == short_nest, tag // ': size')
      if (.not. allocated(error)) then
         call capnp_message_init_builder(dst, err)
         why = ''
         copied = capnp_copy(dst, root, err, why=why)
         call check_(error, err == CAPNP_ERR_DEPTH .and. why == long_nest, tag // ': copy')
         call capnp_message_free(dst)
      end if
      call capnp_message_free(msg)
   end subroutine row_chain_capped

   !> Every failure of capnp_root_why stores the 1.4.0 text.
   subroutine test_root_why(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root
      character(len=:), allocatable :: why
      integer(int8), allocatable :: bytes(:)
      integer :: err
      why = 'unchanged'
      root = capnp_root_why(msg, err, why)
      call check_(error, err == CAPNP_ERR_BOUNDS .and. why == no_root, 'empty message')
      if (allocated(error)) return
      allocate (bytes(0:7))
      bytes = 0_int8
      call capnp_deserialize_bytes(bytes, msg, err)
      why = 'unchanged'
      root = capnp_root_why(msg, err, why)
      call check_(error, err == CAPNP_ERR_BOUNDS .and. why == no_root, 'zero-word segment')
      call capnp_message_free(msg)
      if (allocated(error)) return
      call frame_words([0_int64], bytes)
      call capnp_deserialize_bytes(bytes, msg, err, traversal_words=0_int64)
      why = 'unchanged'
      root = capnp_root_why(msg, err, why)
      call check_(error, err == CAPNP_ERR_TRAVERSAL .and. why == trav_text, 'traversal')
      call capnp_message_free(msg)
   end subroutine test_root_why

   !> readStructPointer nests before followFars. A far capability at nesting
   !> 0 is a nesting error at a 2-word budget and at a 3-word budget.
   subroutine row_far_cap_budget(error)
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), allocatable :: bytes(:)
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root
      character(len=:), allocatable :: why
      integer :: err, budget
      if (allocated(error)) return
      call frame_words([wp_make_far(.false., 1_int64, 0_int64), &
                        wp_make_cap(0_int64)], bytes)
      do budget = 2, 3
         call capnp_deserialize_bytes(bytes, msg, err, depth_limit=0, &
                                      traversal_words=int(budget, int64))
         why = ''
         root = capnp_root_struct_why(msg, err, why)
         call check_(error, err == CAPNP_ERR_DEPTH .and. why == long_nest .and. &
                     root%kind == CAPNP_PK_NULL, 'far cap budget')
         call capnp_message_free(msg)
         if (allocated(error)) return
      end do
   end subroutine row_far_cap_budget

   !> totalSize nests before the kind switch. An unknown child at limit 1
   !> is the short nesting sentence.
   subroutine row_unknown_child(error)
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), allocatable :: bytes(:)
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root
      character(len=:), allocatable :: why
      integer(int64) :: words
      integer :: err
      if (allocated(error)) return
      call frame_words([wp_make_struct(0_int32, 0_int32, 1_int32), 7_int64], bytes)
      call open_at(bytes, 1, msg, root, err, why)
      call check_(error, err == CAPNP_OK, 'unknown child: root')
      if (allocated(error)) then
         call capnp_message_free(msg)
         return
      end if
      why = ''
      words = capnp_total_size(root, err, why)
      call check_(error, err == CAPNP_ERR_DEPTH .and. why == short_nest .and. &
                  words == 0_int64, 'unknown child: size')
      call capnp_message_free(msg)
   end subroutine row_unknown_child

   !> totalSize of a 5-element void list at a 4-word budget is 0 words.
   subroutine row_void_budget(error)
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), allocatable :: bytes(:)
      type(capnp_message_t), target :: msg
      character(len=:), allocatable :: why
      integer(int64) :: words
      integer :: err
      if (allocated(error)) return
      call frame_words([wp_make_list(0_int32, CAPNP_SZ_VOID, 5_int64)], bytes)
      call capnp_deserialize_bytes(bytes, msg, err, depth_limit=8, &
                                   traversal_words=4_int64)
      why = ''
      words = capnp_target_size(msg, err, why)
      call check_(error, err == CAPNP_OK .and. words == 0_int64, 'void budget: size')
      call capnp_message_free(msg)
   end subroutine row_void_budget

   !> getPointerType follows a pointer-list element's far pad before nesting.
   subroutine row_plist_far(error)
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), allocatable :: bytes(:)
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root, child
      character(len=:), allocatable :: why
      integer :: err
      if (allocated(error)) return
      call frame_words([wp_make_list(0_int32, CAPNP_SZ_PTR, 1_int64), &
                        wp_make_far(.false., 50_int64, 0_int64)], bytes)
      call capnp_deserialize_bytes(bytes, msg, err, depth_limit=1)
      why = ''
      root = capnp_root_list_why(msg, -1, err, why)
      call check_(error, err == CAPNP_OK .and. root%kind == CAPNP_PK_LIST, &
                  'plist far: list')
      if (allocated(error)) then
         call capnp_message_free(msg)
         return
      end if
      why = ''
      child = capnp_getp_why(root, 0, err, why)
      call check_(error, err == CAPNP_ERR_BOUNDS .and. why == far_bounds, &
                  'plist far: element')
      call capnp_message_free(msg)
   end subroutine row_plist_far

   !> Every check-text row, through each operation that can reach it.
   !> test/fixtures/check-text.txt is the 1.4.0 kind and full description.
   subroutine test_check_text(error)
      type(error_type), allocatable, intent(out) :: error
      integer :: u, ios, i, site, limit, expect, kind, nwords, ntext, err
      integer :: nrows, npairs, covered, nbad
      integer(int64) :: trav
      character(len=32) :: op, name
      character(len=1024) :: header, wline
      character(len=512) :: tline
      character(len=:), allocatable :: text, why
      character(len=180) :: bad
      integer(int64), allocatable :: words(:)
      logical :: seen(26)
      open (newunit=u, file='test/fixtures/check-text.txt', status='old', &
            action='read', iostat=ios)
      if (ios /= 0) then
         call note(error, 'check-text: open')
         return
      end if
      read (u, *, iostat=ios) nrows, npairs
      if (ios /= 0 .or. nrows /= 26 .or. npairs < 1) then
         call note(error, 'check-text: header')
         close (u)
         return
      end if
      seen = .false.
      covered = 0
      nbad = 0
      bad = ''
      do i = 1, npairs
         read (u, '(a)', iostat=ios) header
         if (ios /= 0) exit
         read (header, *, iostat=ios) site, op, limit, trav, expect, kind, &
            nwords, ntext, name
         if (ios /= 0) exit
         read (u, '(a)', iostat=ios) tline
         if (ios /= 0) exit
         read (u, '(a)', iostat=ios) wline
         if (ios /= 0) exit
         if (site < 1 .or. site > 26 .or. ntext < 0 .or. ntext > len(tline) &
             .or. nwords < 0 .or. nwords > 64) then
            call note(error, 'check-text: bad record ' // trim(name))
            exit
         end if
         if (ntext == 0) then
            text = ''
         else
            text = tline(1:ntext)
         end if
         if (allocated(words)) deallocate (words)
         allocate (words(nwords))
         if (nwords > 0) read (wline, *, iostat=ios) words
         if (ios /= 0) then
            call note(error, 'check-text: words ' // trim(name))
            exit
         end if
         call play_row(error, words, trim(op), limit, trav, expect, &
                       trim(name), err, why)
         if (allocated(error)) exit
         if (err /= kind .or. why /= text) then
            if (nbad == 0) then
               write (bad, '(a,1x,a,a,i0,a,i0)') trim(name), trim(op), &
                  ' kind ', err, ' want ', kind
            end if
            nbad = nbad + 1
            cycle
         end if
         seen(site) = .true.
         covered = covered + 1
      end do
      close (u)
      if (nbad > 0) then
         call note(error, trim(bad))
         return
      end if
      if (allocated(error)) return
      if (covered /= npairs .or. .not. all(seen)) then
         call note(error, 'check-text: incomplete')
      end if
   end subroutine test_check_text

   !> Drive one fixture row. size is totalSize of the root word. copy is
   !> copyPointer of that word. A field read follows getPointerType.
   subroutine play_row(error, words, op, limit, trav, expect, name, err, why)
      type(error_type), allocatable, intent(inout) :: error
      integer(int64), intent(in) :: words(:)
      character(len=*), intent(in) :: op, name
      integer, intent(in) :: limit, expect
      integer(int64), intent(in) :: trav
      integer, intent(out) :: err
      character(len=:), allocatable, intent(out) :: why
      type(capnp_message_t), target :: msg, dst
      type(capnp_ptr_t) :: root, child, copied
      integer(int8), allocatable :: bytes(:)
      integer(int64) :: nwords
      logical :: have
      err = CAPNP_OK
      why = ''
      if (allocated(error)) return
      call frame_words(words, bytes)
      if (trav >= 0_int64) then
         call capnp_deserialize_bytes(bytes, msg, err, depth_limit=limit, &
                                      traversal_words=trav)
      else
         call capnp_deserialize_bytes(bytes, msg, err, depth_limit=limit)
      end if
      if (err /= CAPNP_OK) then
         call note(error, 'check-text: deserialize ' // name)
         return
      end if
      have = .true.
      select case (op)
      case ('root')
         root = capnp_root_why(msg, err, why)
      case ('rstruct')
         root = capnp_root_struct_why(msg, err, why)
      case ('rlist')
         root = capnp_root_list_why(msg, expect, err, why)
      case ('size')
         why = ''
         nwords = capnp_target_size(msg, err, why)
      case ('copy')
         call capnp_message_init_builder(dst, err)
         if (err == CAPNP_OK) then
            why = ''
            copied = capnp_copy_root(dst, msg, err, why)
         end if
         call capnp_message_free(dst)
      case ('getp', 'gstruct', 'glist')
         root = capnp_root_why(msg, err, why)
         have = err == CAPNP_OK
         if (have .and. op == 'getp') then
            child = capnp_getp_why(root, 0, err, why)
         else if (have .and. op == 'gstruct') then
            child = capnp_getp_struct_why(root, 0, err, why)
         else if (have) then
            child = capnp_getp_list_why(root, 0, expect, err, why)
         end if
      case default
         call note(error, 'check-text: op ' // name)
      end select
      call capnp_message_free(msg)
      if (.not. allocated(why)) why = ''
   end subroutine play_row

   !> Every operation, pointer shape, nesting limit, and traversal budget
   !> from test/fixtures/check-precedence.txt, which a 1.4.0 build wrote.
   subroutine test_precedence(error)
      type(error_type), allocatable, intent(out) :: error
      integer :: u, ios, nest, kind, ntext, err, ncell, nbad, i
      integer(int64) :: trav, wantw, gotw
      character(len=16) :: op, shape
      character(len=160) :: header
      character(len=1024) :: tline
      character(len=180) :: bad
      character(len=:), allocatable :: text, why
      integer(int8), allocatable :: bytes(:)
      open (newunit=u, file='test/fixtures/check-precedence.txt', status='old', &
            action='read', iostat=ios)
      if (ios /= 0) then
         call note(error, 'precedence: open')
         return
      end if
      read (u, *, iostat=ios) ncell
      if (ios /= 0 .or. ncell < 1) then
         call note(error, 'precedence: header')
         close (u)
         return
      end if
      nbad = 0
      bad = ''
      do i = 1, ncell
         read (u, '(a)', iostat=ios) header
         if (ios /= 0) exit
         read (header, *, iostat=ios) op, shape, nest, trav, kind, wantw, ntext
         if (ios /= 0) exit
         read (u, '(a)', iostat=ios) tline
         if (ios /= 0) exit
         if (ntext < 0 .or. ntext > len(tline)) then
            call note(error, 'precedence: bad record')
            exit
         end if
         if (ntext == 0) then
            text = ''
         else
            text = tline(1:ntext)
         end if
         call play_prec(trim(op), trim(shape), nest, trav, err, why, gotw, bytes)
         if (err /= kind .or. why /= text .or. &
             (trim(op) == 'size' .and. gotw /= wantw)) then
            if (nbad == 0) then
               write (bad, '(a,1x,a,1x,i0,1x,i0,a,i0,a,i0)') trim(op), &
                  trim(shape), nest, int(trav), ' kind ', err, ' want ', kind
            end if
            nbad = nbad + 1
         end if
      end do
      close (u)
      if (allocated(error)) return
      if (i <= ncell) then
         call note(error, 'precedence: short file')
         return
      end if
      if (nbad > 0) call note(error, trim(bad))
   end subroutine test_precedence

   !> One precedence cell. words is the totalSize count, or -1 on failure.
   subroutine play_prec(op, shape, nest, trav, err, why, words, bytes)
      character(len=*), intent(in) :: op, shape
      integer, intent(in) :: nest
      integer(int64), intent(in) :: trav
      integer, intent(out) :: err
      character(len=:), allocatable, intent(out) :: why
      integer(int64), intent(out) :: words
      integer(int8), allocatable, intent(out) :: bytes(:)
      type(capnp_message_t), target :: msg, dst
      type(capnp_ptr_t) :: root, child, copied
      logical :: field
      err = CAPNP_OK
      why = ''
      words = -1_int64
      field = op == 'getp' .or. op == 'gstruct' .or. op == 'glist'
      call frame_prec(shape, field, bytes)
      call capnp_deserialize_bytes(bytes, msg, err, depth_limit=nest, &
                                   traversal_words=trav)
      if (err /= CAPNP_OK) then
         why = 'deserialize'
         call capnp_message_free(msg)
         return
      end if
      select case (op)
      case ('root')
         root = capnp_root_why(msg, err, why)
      case ('rstruct')
         root = capnp_root_struct_why(msg, err, why)
      case ('rlist')
         root = capnp_root_list_why(msg, -1, err, why)
      case ('size')
         why = ''
         words = capnp_target_size(msg, err, why)
      case ('copy')
         call capnp_message_init_builder(dst, err)
         if (err == CAPNP_OK) then
            why = ''
            copied = capnp_copy_root(dst, msg, err, why)
         end if
         call capnp_message_free(dst)
      case ('getp')
         root = capnp_root_why(msg, err, why)
         if (err == CAPNP_OK) child = capnp_getp_why(root, 0, err, why)
      case ('gstruct')
         root = capnp_root_why(msg, err, why)
         if (err == CAPNP_OK) child = capnp_getp_struct_why(root, 0, err, why)
      case ('glist')
         root = capnp_root_why(msg, err, why)
         if (err == CAPNP_OK) child = capnp_getp_list_why(root, 0, -1, err, why)
      case default
         err = CAPNP_ERR_KIND
         why = 'bad op'
      end select
      if (err /= CAPNP_OK) words = -1_int64
      if (.not. allocated(why)) why = ''
      call capnp_message_free(msg)
   end subroutine play_prec

   !> Build the precedence image. Field reads wrap the shape in a struct.
   subroutine frame_prec(shape, field, bytes)
      character(len=*), intent(in) :: shape
      logical, intent(in) :: field
      integer(int8), allocatable, intent(out) :: bytes(:)
      integer(int64) :: w(8)
      integer :: n
      n = 0
      select case (shape)
      case ('near')
         if (field) then
            w(1) = wp_make_struct(0_int32, 0_int32, 1_int32)
            w(2) = wp_make_struct(0_int32, 1_int32, 0_int32)
            w(3) = 0_int64
            n = 3
         else
            w(1) = wp_make_struct(0_int32, 1_int32, 0_int32)
            w(2) = 0_int64
            n = 2
         end if
      case ('far')
         if (field) then
            w(1) = wp_make_struct(0_int32, 0_int32, 1_int32)
            w(2) = wp_make_far(.false., 50_int64, 0_int64)
            n = 2
         else
            w(1) = wp_make_far(.false., 50_int64, 0_int64)
            n = 1
         end if
      case ('dfar')
         if (field) then
            w(1) = wp_make_struct(0_int32, 0_int32, 1_int32)
            w(2) = wp_make_far(.true., 2_int64, 0_int64)
            w(3) = wp_make_far(.false., 4_int64, 0_int64)
            w(4) = wp_make_cap(0_int64)
            w(5) = 0_int64
            n = 5
         else
            w(1) = wp_make_far(.true., 1_int64, 0_int64)
            w(2) = wp_make_far(.false., 3_int64, 0_int64)
            w(3) = wp_make_cap(0_int64)
            w(4) = 0_int64
            n = 4
         end if
      case ('badpad')
         if (field) then
            w(1) = wp_make_struct(0_int32, 0_int32, 1_int32)
            w(2) = wp_make_far(.true., 2_int64, 0_int64)
            w(3) = 0_int64
            w(4) = 0_int64
            n = 4
         else
            w(1) = wp_make_far(.true., 1_int64, 0_int64)
            w(2) = 0_int64
            w(3) = 0_int64
            n = 3
         end if
      case ('unkseg')
         if (field) then
            w(1) = wp_make_struct(0_int32, 0_int32, 1_int32)
            w(2) = wp_make_far(.false., 0_int64, 3_int64)
            n = 2
         else
            w(1) = wp_make_far(.false., 0_int64, 3_int64)
            n = 1
         end if
      case ('cap')
         if (field) then
            w(1) = wp_make_struct(0_int32, 0_int32, 1_int32)
            w(2) = wp_make_cap(0_int64)
            n = 2
         else
            w(1) = wp_make_cap(0_int64)
            n = 1
         end if
      case ('unk')
         if (field) then
            w(1) = wp_make_struct(0_int32, 0_int32, 1_int32)
            w(2) = 7_int64
            n = 2
         else
            w(1) = 7_int64
            n = 1
         end if
      case ('void')
         if (field) then
            w(1) = wp_make_struct(0_int32, 0_int32, 1_int32)
            w(2) = wp_make_list(0_int32, CAPNP_SZ_VOID, 5_int64)
            n = 2
         else
            w(1) = wp_make_list(0_int32, CAPNP_SZ_VOID, 5_int64)
            n = 1
         end if
      case ('zseg')
         call frame_zseg(field, bytes)
         return
      case default
         n = 1
         w(1) = 0_int64
      end select
      call frame_words(w(1:n), bytes)
   end subroutine frame_prec

   !> One live segment and a zero-length second segment. The far targets it.
   subroutine frame_zseg(field, bytes)
      logical, intent(in) :: field
      integer(int8), allocatable, intent(out) :: bytes(:)
      if (field) then
         allocate (bytes(0:31))
      else
         allocate (bytes(0:23))
      end if
      bytes = 0_int8
      call cp_put_i32(bytes, 0_int64, 1_int32)
      if (field) then
         call cp_put_i32(bytes, 4_int64, 2_int32)
      else
         call cp_put_i32(bytes, 4_int64, 1_int32)
      end if
      call cp_put_i32(bytes, 8_int64, 0_int32)
      if (field) then
         call cp_put_i64(bytes, 16_int64, wp_make_struct(0_int32, 0_int32, 1_int32))
         call cp_put_i64(bytes, 24_int64, wp_make_far(.false., 0_int64, 1_int64))
      else
         call cp_put_i64(bytes, 16_int64, wp_make_far(.false., 0_int64, 1_int64))
      end if
   end subroutine frame_zseg

   !> Each *_why entry point against source-built 1.4.0. The fixture's
   !> first field is the layout.c++ line (arena.c++:152 for traversal).
   !> layout.c++:2773 is getPointerType's far-to-far sentence.
   subroutine test_why_diff(error)
      type(error_type), allocatable, intent(out) :: error
      integer :: u, ios, line, nest, expect, kind, nwords, ntext, err, ncell, nbad, i
      integer(int64) :: trav
      character(len=16) :: op
      character(len=32) :: name
      character(len=160) :: header
      character(len=1024) :: tline
      character(len=32) :: first
      character(len=120) :: bad
      character(len=:), allocatable :: text, why
      integer(int64), allocatable :: words(:)
      open (newunit=u, file='test/fixtures/check-why.txt', status='old', &
            action='read', iostat=ios)
      if (ios /= 0) then
         call note(error, 'why-diff: open')
         return
      end if
      read (u, *, iostat=ios) ncell
      if (ios /= 0 .or. ncell < 1) then
         call note(error, 'why-diff: header')
         close (u)
         return
      end if
      nbad = 0
      first = ''
      do i = 1, ncell
         read (u, '(a)', iostat=ios) header
         if (ios /= 0) exit
         read (header, *, iostat=ios) line, op, nest, trav, expect, kind, &
            nwords, ntext, name
         if (ios /= 0) exit
         read (u, '(a)', iostat=ios) tline
         if (ios /= 0) exit
         if (ntext < 0 .or. ntext > len(tline) .or. nwords < 0 .or. nwords > 8) then
            call note(error, 'why-diff: bad record')
            exit
         end if
         if (ntext == 0) then
            text = ''
         else
            text = tline(1:ntext)
         end if
         if (allocated(words)) deallocate (words)
         allocate (words(nwords))
         if (nwords > 0) then
            read (u, *, iostat=ios) words
         else
            read (u, *, iostat=ios)
         end if
         if (ios /= 0) exit
         call play_row(error, words, trim(op), nest, trav, expect, &
                       trim(name), err, why)
         if (allocated(error)) exit
         if (err /= kind .or. why /= text) then
            nbad = nbad + 1
            if (nbad == 1) first = trim(name)
         end if
      end do
      close (u)
      if (allocated(error)) return
      if (i <= ncell) then
         call note(error, 'why-diff: short file')
         return
      end if
      if (nbad > 0) then
         write (bad, '(a,i0,1x,a)') 'why-diff mismatches ', nbad, trim(first)
         call note(error, trim(bad))
      end if
   end subroutine test_why_diff

   !> StructReader::totalSize unreads result.wordCount (layout.c++:2986).
   !> Nesting 8, traversal 4, a 1-pointer struct whose child is a 1-word
   !> struct holding int32 7: size 2, then the child reads 7.
   !> PointerReader::targetSize (layout.c++:2758) leaves the counter spent.
   subroutine test_size_refund(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root, child
      integer(int8), allocatable :: bytes(:)
      integer(int32) :: value
      integer(int64) :: words, left_size, left_target
      integer :: err
      call frame_words([wp_make_struct(0_int32, 0_int32, 1_int32), &
                        wp_make_struct(0_int32, 1_int32, 0_int32), 7_int64], bytes)
      call capnp_deserialize_bytes(bytes, msg, err, depth_limit=8, &
                                   traversal_words=4_int64)
      root = capnp_root(msg, err)
      call check_(error, err == CAPNP_OK, 'size-refund: root')
      if (allocated(error)) then
         call capnp_message_free(msg)
         return
      end if
      words = capnp_total_size(root, err)
      left_size = msg%traversal_words
      call check_(error, err == CAPNP_OK .and. words == 2_int64, 'size-refund: words')
      if (.not. allocated(error)) then
         child = capnp_getp(root, 0, err)
         value = 0_int32
         if (err == CAPNP_OK) value = capnp_get_i32(child, 0_int64)
         call check_(error, err == CAPNP_OK .and. value == 7_int32, 'size-refund: child 7')
      end if
      call capnp_message_free(msg)
      if (allocated(error)) return
      call capnp_deserialize_bytes(bytes, msg, err, depth_limit=8, &
                                   traversal_words=4_int64)
      words = capnp_target_size(msg, err)
      left_target = msg%traversal_words
      call check_(error, err == CAPNP_OK .and. words == 2_int64 .and. &
                  left_size == left_target + words, 'size-refund: target keeps the count')
      call capnp_message_free(msg)
   end subroutine test_size_refund

   !> setRoot bytes from a 1.4.0 build. The 24-byte struct's byte 12 is 1.
   !> The 3-element bit list root word is 0x0000001900000001.
   subroutine test_copy_root_bytes(error)
      type(error_type), allocatable, intent(out) :: error
      integer :: u, ios, nbytes, nwords, ncell, i, k, err
      integer :: raw(0:63)
      character(len=32) :: name
      integer(int64) :: words(8)
      integer(int8), allocatable :: bytes(:), expect(:), got(:)
      type(capnp_message_t), target :: msg, dst
      type(capnp_ptr_t) :: copied
      open (newunit=u, file='test/fixtures/check-copy-bytes.txt', status='old', &
            action='read', iostat=ios)
      if (ios /= 0) then
         call note(error, 'copy-root-bytes: open')
         return
      end if
      read (u, *, iostat=ios) ncell
      if (ios /= 0 .or. ncell < 1) then
         call note(error, 'copy-root-bytes: header')
         close (u)
         return
      end if
      do i = 1, ncell
         read (u, *, iostat=ios) name, nbytes, nwords
         if (ios /= 0) exit
         if (nbytes < 1 .or. nbytes > 64 .or. nwords < 1 .or. nwords > 8) then
            call note(error, 'copy-root-bytes: bad record')
            exit
         end if
         read (u, *, iostat=ios) raw(0:nbytes - 1)
         if (ios /= 0) exit
         read (u, *, iostat=ios) words(1:nwords)
         if (ios /= 0) exit
         allocate (expect(0:nbytes - 1))
         do k = 0, nbytes - 1
            expect(k) = int(raw(k), int8)
         end do
         call frame_words(words(1:nwords), bytes)
         call capnp_deserialize_bytes(bytes, msg, err, depth_limit=64)
         call capnp_message_init_builder(dst, err)
         if (err == CAPNP_OK) copied = capnp_copy_root(dst, msg, err)
         if (err == CAPNP_OK) call capnp_serialize_bytes(dst, got, err)
         if (err /= CAPNP_OK .or. .not. allocated(got) .or. .not. same_bytes(got, expect)) then
            call note(error, 'copy-root-bytes ' // trim(name))
         end if
         call capnp_message_free(msg)
         call capnp_message_free(dst)
         deallocate (expect)
         if (allocated(got)) deallocate (got)
         if (allocated(error)) exit
      end do
      close (u)
      if (allocated(error)) return
      if (i <= ncell) call note(error, 'copy-root-bytes: short file')
   end subroutine test_copy_root_bytes

   !> Omitting depth_limit uses CAPNP_DEFAULT_DEPTH_LIMIT, which is 64.
   !> A 64-node chain is read. A 65-node chain is rejected, so a default
   !> of 1024 would fail this test.
   subroutine test_default_depth(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg, reader
      type(capnp_ptr_t) :: root
      integer(int8), allocatable :: bytes(:)
      integer(int32) :: leaf
      integer :: err, nodes, follows
      call build_chain(msg, 64, root, err)
      call check_(error, err == CAPNP_OK, 'default-depth: build 64')
      if (allocated(error)) then
         call capnp_message_free(msg)
         return
      end if
      call capnp_serialize_bytes(msg, bytes, err)
      call capnp_message_free(msg)
      call capnp_deserialize_bytes(bytes, reader, err)
      root = capnp_root(reader, err)
      nodes = 0
      if (err == CAPNP_OK) call walk_chain(root, nodes, follows, leaf, err)
      call check_(error, err == CAPNP_OK .and. nodes == 64, 'default-depth: 64 nodes')
      call capnp_message_free(reader)
      if (allocated(error)) return
      call build_chain(msg, 65, root, err)
      call check_(error, err == CAPNP_OK, 'default-depth: build 65')
      if (allocated(error)) then
         call capnp_message_free(msg)
         return
      end if
      call capnp_serialize_bytes(msg, bytes, err)
      call capnp_message_free(msg)
      call capnp_deserialize_bytes(bytes, reader, err)
      root = capnp_root(reader, err)
      nodes = 0
      if (err == CAPNP_OK) call walk_chain(root, nodes, follows, leaf, err)
      call check_(error, err == CAPNP_ERR_DEPTH .and. nodes == 64, &
                  'default-depth: 65th node')
      call capnp_message_free(reader)
   end subroutine test_default_depth

   !> budget=.false. leaves traversal_words alone. The default unreads the
   !> counted words (layout.c++:2986), so a 1-word struct set at 97 finishes
   !> at 98. A child pointer must not move the counter when budget is false.
   subroutine test_budget_flag(error)
      type(error_type), allocatable, intent(out) :: error
      call budget_case(error, [wp_make_struct(0_int32, 1_int32, 0_int32), 0_int64], &
                       1_int64, 1_int64, 'plain')
      if (allocated(error)) return
      call budget_case(error, [wp_make_struct(0_int32, 0_int32, 1_int32), &
                               wp_make_struct(0_int32, 1_int32, 0_int32), 7_int64], &
                       2_int64, 1_int64, 'child')
   end subroutine test_budget_flag

   subroutine budget_case(error, words_in, expect, unread, tag)
      type(error_type), allocatable, intent(inout) :: error
      integer(int64), intent(in) :: words_in(:)
      integer(int64), intent(in) :: expect, unread
      character(len=*), intent(in) :: tag
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root
      integer(int8), allocatable :: bytes(:)
      integer(int64) :: words, before
      integer :: err
      call frame_words(words_in, bytes)
      call capnp_deserialize_bytes(bytes, msg, err, depth_limit=8)
      root = capnp_root(msg, err)
      call check_(error, err == CAPNP_OK, 'budget '//trim(tag)//': root')
      if (allocated(error)) then
         call capnp_message_free(msg)
         return
      end if
      before = 97_int64
      msg%traversal_words = before
      words = capnp_total_size(root, err, budget=.false.)
      call check_(error, err == CAPNP_OK .and. words == expect .and. &
                  msg%traversal_words == before, 'budget '//trim(tag)//': false')
      if (.not. allocated(error)) then
         msg%traversal_words = before
         words = capnp_total_size(root, err, budget=.true.)
         call check_(error, err == CAPNP_OK .and. words == expect .and. &
                     msg%traversal_words == before + unread, &
                     'budget '//trim(tag)//': true')
      end if
      call capnp_message_free(msg)
   end subroutine budget_case

   !> A 3-element bit list under 64 structs is copied by the deep walk.
   !> The in-hand list copy is a different path. The source tail bits are
   !> ones; the copy clears them.
   subroutine test_deep_bit_mask(error)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:), capnp__sb2(:)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: src, dst
      type(capnp_ptr_t) :: root, cur, nxt, lst, copied, p
      integer :: err, i, bits, tail
      logical :: bit
      call capnp_message_init_builder(src, err)
      root = capnp_new_struct(src, 0, 1, err)
      call check_(error, err == CAPNP_OK, 'deep-bit: root')
      if (allocated(error)) then
         call capnp_message_free(src)
         return
      end if
      call capnp_set_root(src, root, err)
      cur = root
      do i = 2, 64
         nxt = capnp_new_struct(src, 0, 1, err)
         if (err /= CAPNP_OK) exit
         call capnp_setp(cur, 0, nxt, err)
         if (err /= CAPNP_OK) exit
         cur = nxt
      end do
      lst = capnp_new_list(src, CAPNP_SZ_BIT, 3_int64, err)
      if (err == CAPNP_OK) then
         call capnp_message_table(src, capnp__s1)
         call capnp_seg_view(capnp__s1(lst%seg), capnp__sb1, src)
         capnp__sb1(lst%off:lst%off + 7_int64) = -1_int8
         call capnp_setp(cur, 0, lst, err)
      end if
      call check_(error, err == CAPNP_OK, 'deep-bit: build')
      if (allocated(error)) then
         call capnp_message_free(src)
         return
      end if
      call capnp_message_init_builder(dst, err)
      copied = capnp_copy(dst, root, err)
      call check_(error, err == CAPNP_OK, 'deep-bit: copy')
      if (allocated(error)) then
         call capnp_message_free(src)
         call capnp_message_free(dst)
         return
      end if
      p = copied
      do i = 1, 64
         p = capnp_getp(p, 0, err)
         if (err /= CAPNP_OK) exit
      end do
      call check_(error, err == CAPNP_OK .and. p%kind == CAPNP_PK_LIST .and. &
                  p%esize == CAPNP_SZ_BIT, 'deep-bit: list')
      if (.not. allocated(error)) then
         do i = 0, 2
            bit = capnp_list_get_bool(p, int(i, int64), err)
            call check_(error, err == CAPNP_OK .and. bit, 'deep-bit: data')
            if (allocated(error)) exit
         end do
      end if
      if (.not. allocated(error)) then
         call capnp_message_table(dst, capnp__s1)
         call capnp_seg_view(capnp__s1(p%seg), capnp__sb2, dst)
         tail = cp_u8(capnp__sb2(p%off))
         bits = 0
         do i = 3, 7
            if (btest(tail, i)) bits = bits + 1
         end do
         call check_(error, bits == 0 .and. iand(tail, 7) == 7, 'deep-bit: tail')
      end if
      call capnp_message_free(src)
      call capnp_message_free(dst)
   end subroutine test_deep_bit_mask

   !> A 3-element bit list under 1024 structs is copied by copy_walk.
   !> The source tail bits are ones. The copy clears them. A wrong mask
   !> in that walk leaves one of bits 3 through 7 set.
   subroutine test_walk_bit_mask(error)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:), capnp__sb2(:)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: src, dst
      type(capnp_ptr_t) :: root, cur, nxt, lst, copied, p
      integer :: err, i, bits, tail
      logical :: bit
      call capnp_message_init_builder(src, err)
      root = capnp_new_struct(src, 0, 1, err)
      call check_(error, err == CAPNP_OK, 'walk-bit: root')
      if (allocated(error)) then
         call capnp_message_free(src)
         return
      end if
      call capnp_set_root(src, root, err)
      cur = root
      do i = 2, 1024
         nxt = capnp_new_struct(src, 0, 1, err)
         if (err /= CAPNP_OK) exit
         call capnp_setp(cur, 0, nxt, err)
         if (err /= CAPNP_OK) exit
         cur = nxt
      end do
      lst = capnp_new_list(src, CAPNP_SZ_BIT, 3_int64, err)
      if (err == CAPNP_OK) then
         call capnp_message_table(src, capnp__s1)
         call capnp_seg_view(capnp__s1(lst%seg), capnp__sb1, src)
         capnp__sb1(lst%off:lst%off + 7_int64) = -1_int8
         call capnp_setp(cur, 0, lst, err)
      end if
      call check_(error, err == CAPNP_OK, 'walk-bit: build')
      if (allocated(error)) then
         call capnp_message_free(src)
         return
      end if
      call capnp_message_init_builder(dst, err)
      copied = capnp_copy(dst, root, err)
      call check_(error, err == CAPNP_OK, 'walk-bit: copy')
      if (allocated(error)) then
         call capnp_message_free(src)
         call capnp_message_free(dst)
         return
      end if
      p = copied
      do i = 1, 1024
         p = capnp_getp(p, 0, err)
         if (err /= CAPNP_OK) exit
      end do
      call check_(error, err == CAPNP_OK .and. p%kind == CAPNP_PK_LIST .and. &
                  p%esize == CAPNP_SZ_BIT, 'walk-bit: list')
      if (.not. allocated(error)) then
         do i = 0, 2
            bit = capnp_list_get_bool(p, int(i, int64), err)
            call check_(error, err == CAPNP_OK .and. bit, 'walk-bit: data')
            if (allocated(error)) exit
         end do
      end if
      if (.not. allocated(error)) then
         call capnp_message_table(dst, capnp__s1)
         call capnp_seg_view(capnp__s1(p%seg), capnp__sb2, dst)
         tail = cp_u8(capnp__sb2(p%off))
         bits = 0
         do i = 3, 7
            if (btest(tail, i)) bits = bits + 1
         end do
         call check_(error, bits == 0 .and. iand(tail, 7) == 7, 'walk-bit: tail')
      end if
      call capnp_message_free(src)
      call capnp_message_free(dst)
   end subroutine test_walk_bit_mask

   !> getAs<Text> and getAs<Data> at nesting limits 1 and 2. The golden
   !> is depth-blob.txt from source-built 1.4.0. readTextPointer and
   !> readDataPointer do not check nesting, so limit 1 returns both.
   subroutine test_blob_nest(error)
      type(error_type), allocatable, intent(out) :: error
      integer :: u, ios, limit
      character(len=64) :: line, expect
      open (newunit=u, file='test/fixtures/depth-blob.txt', status='old', &
            action='read', iostat=ios)
      if (ios /= 0) then
         call note(error, 'blob-nest: open golden')
         return
      end if
      do limit = 1, 2
         read (u, '(a)', iostat=ios) line
         write (expect, '(i0,a)') limit, ' ok hi 3 1 2 3'
         if (ios /= 0 .or. trim(line) /= trim(expect)) then
            call note(error, 'blob-nest: golden '//trim(line))
            close (u)
            return
         end if
         call blob_at(error, limit)
         if (allocated(error)) then
            close (u)
            return
         end if
      end do
      close (u)
   end subroutine test_blob_nest

   subroutine blob_at(error, limit)
      type(error_type), allocatable, intent(inout) :: error
      integer, intent(in) :: limit
      type(capnp_message_t), target :: msg, reader
      type(capnp_ptr_t) :: root
      character(len=:), allocatable :: text
      integer(int8), allocatable :: raw(:), got(:)
      integer(int8), allocatable :: bytes(:)
      integer :: err
      character(len=32) :: tag
      write (tag, '(a,i0)') 'blob-nest ', limit
      call capnp_message_init_builder(msg, err)
      if (err == CAPNP_OK) root = capnp_new_struct(msg, 0, 2, err)
      if (err == CAPNP_OK) call capnp_set_root(msg, root, err)
      if (err == CAPNP_OK) call capnp_set_text(root, 0, 'hi', err)
      if (err == CAPNP_OK) then
         allocate (raw(3))
         raw = [1_int8, 2_int8, 3_int8]
         call capnp_set_data(root, 1, raw, err)
      end if
      if (err == CAPNP_OK) call capnp_serialize_bytes(msg, bytes, err)
      call capnp_message_free(msg)
      call check_(error, err == CAPNP_OK, trim(tag)//' build')
      if (allocated(error)) return
      call capnp_deserialize_bytes(bytes, reader, err, depth_limit=limit)
      if (err == CAPNP_OK) root = capnp_root(reader, err)
      call check_(error, err == CAPNP_OK, trim(tag)//' root')
      if (allocated(error)) then
         call capnp_message_free(reader)
         return
      end if
      call capnp_get_text(root, 0, text, err)
      call check_(error, err == CAPNP_OK .and. text == 'hi', trim(tag)//' text')
      if (.not. allocated(error)) then
         call capnp_get_data(root, 1, got, err)
         call check_(error, err == CAPNP_OK .and. size(got) == 3, trim(tag)//' data n')
      end if
      if (.not. allocated(error)) then
         call check_(error, all(got == [1_int8, 2_int8, 3_int8]), trim(tag)//' data')
      end if
      call capnp_message_free(reader)
   end subroutine blob_at

   !> Each node is struct(1,1) in its own 4-word segment, reached by a
   !> single far pointer. 16 nodes count 32 words. 64 nodes count 128.
   subroutine test_far_struct_chain(error)
      type(error_type), allocatable, intent(out) :: error
      call row_far_struct_chain(error, 16)
      if (allocated(error)) return
      call row_far_struct_chain(error, 64)
   end subroutine test_far_struct_chain

   subroutine row_far_struct_chain(error, n)
      type(error_type), allocatable, intent(inout) :: error
      integer, intent(in) :: n
      type(capnp_message_t), target :: msg, dst
      type(capnp_ptr_t) :: root, copied
      character(len=:), allocatable :: why
      integer(int8), allocatable :: bytes(:)
      integer(int64) :: words, expect
      integer :: err
      character(len=16) :: tag
      if (allocated(error)) return
      write (tag, '(a,i0)') 'fc', n
      expect = int(n, int64)*2_int64
      call build_far_struct_chain(n, bytes)
      call open_at(bytes, huge(0), msg, root, err, why)
      words = -1_int64
      if (err == CAPNP_OK) words = capnp_total_size(root, err)
      call check_(error, err == CAPNP_OK .and. words == expect, trim(tag)//' size')
      if (.not. allocated(error)) then
         call capnp_message_init_builder(dst, err)
         if (err == CAPNP_OK) copied = capnp_copy(dst, root, err)
         if (err == CAPNP_OK) words = capnp_total_size(copied, err)
         call check_(error, err == CAPNP_OK .and. words == expect, trim(tag)//' copy')
         call capnp_message_free(dst)
      end if
      call capnp_message_free(msg)
   end subroutine row_far_struct_chain

   !> Kind error on a double-far pad of another pointer kind when a level
   !> remains, and the landing-pad charge of a far void list.
   subroutine test_pad_facts(error)
      type(error_type), allocatable, intent(out) :: error
      call row_pad_kind(error, 2, CAPNP_ERR_KIND, dfar_kind, 'level')
      if (allocated(error)) return
      call row_pad_kind(error, 1, CAPNP_ERR_DEPTH, long_nest, 'nest')
      if (allocated(error)) return
      call row_void_pad(error)
   end subroutine test_pad_facts

   !> Struct and list field reads of a double-far pad whose locator is a
   !> zero word (kind 0). limit 2 leaves a level; limit 1 nests first.
   subroutine row_pad_kind(error, limit, expect, text, tag)
      type(error_type), allocatable, intent(inout) :: error
      integer, intent(in) :: limit, expect
      character(len=*), intent(in) :: text, tag
      integer(int8), allocatable :: bytes(:)
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root, child
      character(len=:), allocatable :: why
      integer :: err
      if (allocated(error)) return
      call frame_badpad_field(bytes)
      call capnp_deserialize_bytes(bytes, msg, err, depth_limit=limit, &
                                   traversal_words=32_int64)
      why = ''
      root = capnp_ptr_t()
      child = capnp_ptr_t()
      if (err == CAPNP_OK) root = capnp_root_why(msg, err, why)
      if (err == CAPNP_OK) child = capnp_getp_struct_why(root, 0, err, why)
      call check_(error, err == expect .and. why == text .and. &
                  (err /= CAPNP_OK .or. child%kind == CAPNP_PK_STRUCT), &
                  'pad-facts: ' // tag // ' struct')
      call capnp_message_free(msg)
      if (allocated(error)) return
      call capnp_deserialize_bytes(bytes, msg, err, depth_limit=limit, &
                                   traversal_words=32_int64)
      why = ''
      root = capnp_ptr_t()
      child = capnp_ptr_t()
      if (err == CAPNP_OK) root = capnp_root_why(msg, err, why)
      if (err == CAPNP_OK) child = capnp_getp_list_why(root, 0, -1, err, why)
      call check_(error, err == expect .and. why == text .and. &
                  (err /= CAPNP_OK .or. child%kind == CAPNP_PK_LIST), &
                  'pad-facts: ' // tag // ' list')
      call capnp_message_free(msg)
   end subroutine row_pad_kind

   !> A near void list matches a null root. A single far spends one pad
   !> word and a double far spends two. Each returned count is zero.
   subroutine row_void_pad(error)
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), allocatable :: bytes(:)
      integer(int64) :: words, null_left, near_left, far_left, dfar_left
      integer :: err
      if (allocated(error)) return
      call frame_words([0_int64], bytes)
      call take_target(bytes, words, null_left, err)
      call check_(error, err == CAPNP_OK .and. words == 0_int64, &
                  'pad-facts: null size')
      if (allocated(error)) return
      call frame_words([wp_make_list(0_int32, CAPNP_SZ_VOID, 5_int64)], bytes)
      call take_target(bytes, words, near_left, err)
      call check_(error, err == CAPNP_OK .and. words == 0_int64 .and. &
                  near_left == null_left, 'pad-facts: near void charges zero')
      if (allocated(error)) return
      call frame_far_void(.false., bytes)
      call take_target(bytes, words, far_left, err)
      call check_(error, err == CAPNP_OK .and. words == 0_int64 .and. &
                  far_left == near_left - 1_int64, &
                  'pad-facts: single-far void charges one pad word')
      if (allocated(error)) return
      call frame_far_void(.true., bytes)
      call take_target(bytes, words, dfar_left, err)
      call check_(error, err == CAPNP_OK .and. words == 0_int64 .and. &
                  dfar_left == near_left - 2_int64, &
                  'pad-facts: double-far void charges two pad words')
   end subroutine row_void_pad

   subroutine take_target(bytes, words, left, err)
      integer(int8), intent(in) :: bytes(:)
      integer(int64), intent(out) :: words, left
      integer, intent(out) :: err
      type(capnp_message_t), target :: msg
      character(len=:), allocatable :: why
      why = ''
      words = -1_int64
      left = -1_int64
      call capnp_deserialize_bytes(bytes, msg, err, depth_limit=8, &
                                   traversal_words=32_int64)
      if (err == CAPNP_OK) words = capnp_target_size(msg, err, why)
      if (err == CAPNP_OK) left = msg%traversal_words
      call capnp_message_free(msg)
   end subroutine take_target

   subroutine frame_badpad_field(bytes)
      integer(int8), allocatable, intent(out) :: bytes(:)
      call frame_words([wp_make_struct(0_int32, 0_int32, 1_int32), &
                        wp_make_far(.true., 2_int64, 0_int64), &
                        0_int64, 0_int64], bytes)
   end subroutine frame_badpad_field

   !> Single-far or double-far root whose landing tag is a void list.
   subroutine frame_far_void(double, bytes)
      logical, intent(in) :: double
      integer(int8), allocatable, intent(out) :: bytes(:)
      if (double) then
         allocate (bytes(0:39))
      else
         allocate (bytes(0:31))
      end if
      bytes = 0_int8
      call cp_put_i32(bytes, 0_int64, 1_int32)
      call cp_put_i32(bytes, 4_int64, 1_int32)
      if (double) then
         call cp_put_i32(bytes, 8_int64, 2_int32)
         call cp_put_i64(bytes, 16_int64, wp_make_far(.true., 0_int64, 1_int64))
         call cp_put_i64(bytes, 24_int64, wp_make_far(.false., 0_int64, 1_int64))
         call cp_put_i64(bytes, 32_int64, &
                         wp_make_list(0_int32, CAPNP_SZ_VOID, 5_int64))
      else
         call cp_put_i32(bytes, 8_int64, 1_int32)
         call cp_put_i64(bytes, 16_int64, wp_make_far(.false., 0_int64, 1_int64))
         call cp_put_i64(bytes, 24_int64, &
                         wp_make_list(0_int32, CAPNP_SZ_VOID, 5_int64))
      end if
   end subroutine frame_far_void

   subroutine build_far_struct_chain(n, bytes)
      integer, intent(in) :: n
      integer(int8), allocatable, intent(out) :: bytes(:)
      integer :: nsegs, header, i
      integer(int64) :: off
      nsegs = n + 1
      header = (1 + nsegs)*4
      if (mod(header, 8) /= 0) header = header + 4
      allocate (bytes(0:header + (1 + n*4)*8 - 1))
      bytes = 0_int8
      call cp_put_i32(bytes, 0_int64, int(nsegs - 1, int32))
      call cp_put_i32(bytes, 4_int64, 1_int32)
      do i = 1, n
         call cp_put_i32(bytes, int(4*(1 + i), int64), 4_int32)
      end do
      off = int(header, int64)
      call cp_put_i64(bytes, off, wp_make_far(.false., 0_int64, 1_int64))
      do i = 1, n
         off = int(header, int64) + 8_int64 + int(i - 1, int64)*32_int64
         call cp_put_i64(bytes, off, wp_make_struct(0_int32, 1_int32, 1_int32))
         if (i < n) then
            call cp_put_i64(bytes, off + 16_int64, &
                            wp_make_far(.false., 0_int64, int(i + 1, int64)))
         end if
      end do
   end subroutine build_far_struct_chain

   !> RSS rises when a later slot of the same struct or list is still pending
   !> while the walk follows a pointer into the cycle. A cycle taken only as
   !> the last slot of that struct or list stays within 12000 KiB. An
   !> instrumented allocator can add several megabytes on that flat walk.
   !> Both walks are sampled every 50 ms for up to 5 s from the lowest sample,
   !> after a child releases memory it inherited. A growing walk passes once
   !> the rise is more than 15000 KiB. A flat walk fails once the rise reaches
   !> 12000 KiB. A slow host only takes longer. Each walk is then killed. A
   !> missing VmRSS fails this check, and so does a walk that ends.
   subroutine test_cycle_stack(error)
      type(error_type), allocatable, intent(out) :: error
      integer(int8), allocatable :: bytes(:)
      call frame_words([wp_make_struct(0_int32, 0_int32, 2_int32), &
                        wp_make_struct(-1_int32, 0_int32, 2_int32), &
                        wp_make_struct(-2_int32, 0_int32, 2_int32)], bytes)
      call expect_cycle(error, bytes, .true., 'two pointers')
      if (allocated(error)) return
      call frame_words([wp_make_struct(0_int32, 0_int32, 1_int32), &
                        wp_make_struct(-1_int32, 0_int32, 1_int32)], bytes)
      call expect_cycle(error, bytes, .false., 'one pointer')
      if (allocated(error)) return
      call frame_words([wp_make_struct(0_int32, 0_int32, 2_int32), &
                        wp_make_struct(-1_int32, 0_int32, 2_int32), &
                        wp_make_struct(0_int32, 1_int32, 0_int32), &
                        0_int64], bytes)
      call expect_cycle(error, bytes, .true., 'later slot')
      if (allocated(error)) return
      call frame_words([wp_make_struct(0_int32, 0_int32, 2_int32), &
                        wp_make_struct(1_int32, 1_int32, 0_int32), &
                        wp_make_struct(-2_int32, 0_int32, 2_int32), &
                        0_int64], bytes)
      call expect_cycle(error, bytes, .false., 'last slot')
      if (allocated(error)) return
      call frame_words([wp_make_list(0_int32, CAPNP_SZ_PTR, 2_int64), &
                        wp_make_list(-1_int32, CAPNP_SZ_PTR, 2_int64), &
                        0_int64], bytes)
      call expect_cycle(error, bytes, .true., 'list later slot')
      if (allocated(error)) return
      call frame_words([wp_make_list(0_int32, CAPNP_SZ_PTR, 2_int64), &
                        0_int64, &
                        wp_make_list(-2_int32, CAPNP_SZ_PTR, 2_int64)], bytes)
      call expect_cycle(error, bytes, .false., 'list last slot')
      if (allocated(error)) return
      call frame_two([wp_make_struct(0_int32, 0_int32, 2_int32), &
                      wp_make_far(.false., 0_int64, 1_int64), &
                      wp_make_struct(0_int32, 1_int32, 0_int32), &
                      0_int64, &
                      wp_make_struct(-4_int32, 0_int32, 2_int32)], &
                     [wp_make_struct(0_int32, 0_int32, 1_int32), &
                      wp_make_far(.false., 4_int64, 0_int64)], bytes)
      call expect_cycle(error, bytes, .true., 'far later slot')
      if (allocated(error)) return
      call frame_two([wp_make_struct(0_int32, 0_int32, 2_int32), &
                      wp_make_struct(1_int32, 1_int32, 0_int32), &
                      wp_make_far(.false., 0_int64, 1_int64), &
                      0_int64, &
                      wp_make_struct(-4_int32, 0_int32, 2_int32)], &
                     [wp_make_struct(0_int32, 0_int32, 1_int32), &
                      wp_make_far(.false., 4_int64, 0_int64)], bytes)
      call expect_cycle(error, bytes, .false., 'far last slot')
      if (allocated(error)) return
      ! The pending slot is a double-far pointer back to the root struct.
      call frame_two([wp_make_struct(0_int32, 0_int32, 2_int32), &
                      wp_make_far(.true., 0_int64, 1_int64), &
                      wp_make_struct(0_int32, 1_int32, 0_int32), &
                      0_int64], &
                     [wp_make_far(.false., 1_int64, 0_int64), &
                      wp_make_struct(0_int32, 0_int32, 2_int32)], bytes)
      call expect_cycle(error, bytes, .true., 'double-far later slot')
      if (allocated(error)) return
      call frame_words([wp_make_list(0_int32, CAPNP_SZ_PTR, 1_int64), &
                        wp_make_list(-1_int32, CAPNP_SZ_PTR, 1_int64)], bytes)
      call expect_cycle(error, bytes, .false., 'list one slot')
      if (allocated(error)) return
      call frame_two([wp_make_list(0_int32, CAPNP_SZ_PTR, 1_int64), &
                      wp_make_far(.false., 0_int64, 1_int64), &
                      wp_make_list(-2_int32, CAPNP_SZ_PTR, 1_int64)], &
                     [wp_make_list(0_int32, CAPNP_SZ_PTR, 1_int64), &
                      wp_make_far(.false., 2_int64, 0_int64)], bytes)
      call expect_cycle(error, bytes, .false., 'far list one slot')
      if (allocated(error)) return
      call frame_two([wp_make_list(0_int32, CAPNP_SZ_PTR, 1_int64), &
                      wp_make_far(.true., 0_int64, 1_int64)], &
                     [wp_make_far(.false., 1_int64, 0_int64), &
                      wp_make_list(0_int32, CAPNP_SZ_PTR, 1_int64)], bytes)
      call expect_cycle(error, bytes, .false., 'double-far list one slot')
      if (allocated(error)) return
      call expect_cycle(error, bytes, .true., 'builder later slot', builder_slot=0)
      if (allocated(error)) return
      call expect_cycle(error, bytes, .false., 'builder last slot', builder_slot=1)
   end subroutine test_cycle_stack

   !> builder_slot names the root slot that points back at the root on a
   !> builder; the other slot holds a data struct. bytes is then unused.
   subroutine expect_cycle(error, bytes, grow, tag, builder_slot)
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), intent(in) :: bytes(0:)
      logical, intent(in) :: grow
      character(len=*), intent(in) :: tag
      integer, intent(in), optional :: builder_slot
      integer :: before, after, slot
      character(len=96) :: msg
      slot = -1
      if (present(builder_slot)) slot = builder_slot
      call sample_cycle(bytes, grow, slot, before, after)
      if (before <= 0 .or. after <= 0) then
         write (msg, '(a,a)') 'cycle-stack: VmRSS unreadable or walk ended ', tag
         call check_(error, .false., trim(msg))
         return
      end if
      write (msg, '(a,a,a,i0,a,i0)') 'cycle-stack: ', tag, ' ', before, ' -> ', after
      if (grow) then
         call check_(error, after - before > 15000, trim(msg))
      else
         call check_(error, after - before < 12000, trim(msg))
      end if
   end subroutine expect_cycle

   !> Two segments. The stream header is one count word plus one size word
   !> per segment, padded to a word boundary, then the segment bodies.
   subroutine frame_two(first, second, bytes)
      integer(int64), intent(in) :: first(:), second(:)
      integer(int8), allocatable, intent(out) :: bytes(:)
      integer :: i
      integer(int64) :: pos
      allocate (bytes(0:16 + (size(first) + size(second))*8 - 1))
      bytes = 0_int8
      call cp_put_i32(bytes, 0_int64, 1_int32)
      call cp_put_i32(bytes, 4_int64, int(size(first), int32))
      call cp_put_i32(bytes, 8_int64, int(size(second), int32))
      pos = 16_int64
      do i = 1, size(first)
         call cp_put_i64(bytes, pos, first(i))
         pos = pos + 8_int64
      end do
      do i = 1, size(second)
         call cp_put_i64(bytes, pos, second(i))
         pos = pos + 8_int64
      end do
   end subroutine frame_two

   !> slot >= 0 walks a builder from builder_cycle with the default budget.
   !> Otherwise the child reads bytes with depth huge(0) and budget=.false.
   subroutine sample_cycle(bytes, grow, slot, before, after)
      use, intrinsic :: iso_c_binding, only: c_int, c_ptr, c_loc
      integer(int8), intent(in) :: bytes(0:)
      logical, intent(in) :: grow
      integer, intent(in) :: slot
      integer, intent(out) :: before, after
      interface
         function c_fork() bind(c, name='fork') result(pid)
            import c_int
            integer(c_int) :: pid
         end function c_fork
         function c_kill(pid, sig) bind(c, name='kill') result(rc)
            import c_int
            integer(c_int), value :: pid, sig
            integer(c_int) :: rc
         end function c_kill
         function c_waitpid(pid, status, flags) bind(c, name='waitpid') result(rc)
            import c_int, c_ptr
            integer(c_int), value :: pid, flags
            type(c_ptr), value :: status
            integer(c_int) :: rc
         end function c_waitpid
         subroutine c_usleep(usec) bind(c, name='usleep')
            import c_int
            integer(c_int), value :: usec
         end subroutine c_usleep
         subroutine c_exit(code) bind(c, name='_exit')
            import c_int
            integer(c_int), value :: code
         end subroutine c_exit
      end interface
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root
      integer(c_int), target :: pid, st, rc
      integer(int64) :: words
      integer :: err, k
      before = -1
      after = -1
      pid = c_fork()
      if (pid < 0_c_int) return
      if (pid == 0_c_int) then
         call c_usleep(200000_c_int)
         if (slot >= 0) then
            call builder_cycle(msg, slot, root, err)
            if (err /= 0) call c_exit(1_c_int)
            words = capnp_total_size(root, err)
         else
            call capnp_deserialize_bytes(bytes, msg, err, depth_limit=huge(0))
            if (err /= 0) call c_exit(1_c_int)
            root = capnp_root(msg, err)
            if (err /= 0) call c_exit(1_c_int)
            words = capnp_total_size(root, err, budget=.false.)
         end if
         if (err /= 0) call c_exit(1_c_int)
         call c_exit(0_c_int)
      end if
      call c_usleep(80000_c_int)
      call read_rss(pid, before)
      do k = 1, 100
         call c_usleep(50000_c_int)
         call read_rss(pid, after)
         if (after <= 0) exit
         if (after < before) before = after
         if (grow .and. after - before > 15000) exit
         if (.not. grow .and. after - before >= 12000) exit
      end do
      rc = c_kill(pid, 9_c_int)
      rc = c_waitpid(pid, c_loc(st), 0_c_int)
   end subroutine sample_cycle

   !> A builder root struct with two pointers. Root slot `slot` points back
   !> at the root and the other slot points at a one-word data struct.
   subroutine builder_cycle(msg, slot, root, err)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_message_t), intent(inout), target :: msg
      integer, intent(in) :: slot
      type(capnp_ptr_t), intent(out) :: root
      integer, intent(out) :: err
      type(capnp_ptr_t) :: child
      call capnp_message_init_builder(msg, err)
      if (err /= CAPNP_OK) return
      root = capnp_new_struct(msg, 0, 2, err)
      if (err == CAPNP_OK) call capnp_set_root(msg, root, err)
      if (err == CAPNP_OK) child = capnp_new_struct(msg, 1, 0, err)
      if (err == CAPNP_OK) call capnp_setp(root, 1 - slot, child, err)
      if (err /= CAPNP_OK) return
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(root%seg), capnp__sb1, msg)
      call cp_put_i64(capnp__sb1, root%off + int(slot, int64)*8_int64, &
                      wp_make_struct(-1_int32 - int(slot, int32), 0_int32, 2_int32))
   end subroutine builder_cycle

   subroutine read_rss(pid, kb)
      use, intrinsic :: iso_c_binding, only: c_int
      integer(c_int), intent(in) :: pid
      integer, intent(out) :: kb
      integer :: u, ios, n
      character(len=80) :: path, line
      kb = -1
      write (path, '(a,i0,a)') '/proc/', pid, '/status'
      open (newunit=u, file=trim(path), status='old', action='read', iostat=ios)
      if (ios /= 0) return
      do
         read (u, '(a)', iostat=ios) line
         if (ios /= 0) exit
         if (line(1:6) == 'VmRSS:') then
            read (line(7:), *, iostat=ios) n
            if (ios == 0) kb = n
            exit
         end if
      end do
      close (u)
   end subroutine read_rss

   !> An unpooled owned segment is duplicated. Freeing the copy leaves the
   !> source byte in place, and the copy does not alias the source.
   subroutine test_assign_unpooled(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t) :: src, dst
      type(capnp_segment_t), pointer :: segs(:)
      integer(int8), target :: storage(0:7)
      integer(int8), pointer :: view(:), bytes(:)
      integer :: err
      integer(int8) :: mark

      storage = 7_int8
      view => storage
      call capnp_message_init_builder(src, err, first_words=1_int64)
      call check_(error, err == CAPNP_OK, 'assign-unpooled: builder starts')
      if (allocated(error)) return
      call capnp_message_table(src, segs)
      call check_(error, associated(segs), 'assign-unpooled: table')
      if (allocated(error)) return
      call capnp_segment_view(segs(1), view, 8_int64)
      call capnp_seg_reserve(segs(1), 16_int64, err)
      call check_(error, err == CAPNP_OK, 'assign-unpooled: reserve')
      if (allocated(error)) then
         call capnp_message_free(src)
         return
      end if
      call capnp_message_table(src, segs)
      call check_(error, segs(1)%owned, 'assign-unpooled: owned')
      if (allocated(error)) then
         call capnp_message_free(src)
         return
      end if
      call check_(error, segs(1)%pool_at < 0_int64, 'assign-unpooled: not pooled')
      if (allocated(error)) then
         call capnp_message_free(src)
         return
      end if
      call capnp_seg_view(segs(1), bytes, src)
      call check_(error, associated(bytes), 'assign-unpooled: source has bytes')
      if (allocated(error)) then
         call capnp_message_free(src)
         return
      end if
      bytes(0) = 21_int8
      dst = src
      call capnp_message_table(dst, segs)
      call capnp_seg_view(segs(1), bytes, dst)
      call check_(error, associated(bytes), 'assign-unpooled: copy has bytes')
      if (allocated(error)) then
         call capnp_message_free(dst)
         call capnp_message_free(src)
         return
      end if
      bytes(0) = 22_int8
      call capnp_message_table(src, segs)
      call capnp_seg_view(segs(1), bytes, src)
      call check_(error, associated(bytes), 'assign-unpooled: source view after copy write')
      if (allocated(error)) then
         call capnp_message_free(dst)
         call capnp_message_free(src)
         return
      end if
      mark = bytes(0)
      call check_(error, mark == 21_int8, 'assign-unpooled: copy does not alias')
      call capnp_message_free(dst)
      call capnp_message_table(src, segs)
      call capnp_seg_view(segs(1), bytes, src)
      call check_(error, associated(bytes), 'assign-unpooled: source view after free')
      if (allocated(error)) then
         call capnp_message_free(src)
         return
      end if
      mark = bytes(0)
      call check_(error, mark == 21_int8, 'assign-unpooled: source survives free of the copy')
      dst = src
      dst = dst
      call capnp_message_table(dst, segs)
      call capnp_seg_view(segs(1), bytes, dst)
      call check_(error, associated(bytes), 'assign-unpooled: direct self has bytes')
      if (allocated(error)) then
         call capnp_message_free(dst)
         call capnp_message_free(src)
         return
      end if
      mark = bytes(0)
      call check_(error, mark == 21_int8, 'assign-unpooled: direct self keeps the byte')
      call capnp_message_free(dst)
      call capnp_message_free(src)
   end subroutine test_assign_unpooled

   subroutine test_prefix_detach(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root
      type(capnp_segment_t), pointer :: segs(:)
      integer(int8), target :: storage(0:15)
      integer(int8), pointer :: buf(:), view(:)
      integer(int8), allocatable :: framed(:)
      integer :: err, seg
      integer(int64) :: off, n, got
      storage = 7_int8
      buf => storage
      call capnp_message_init_builder(msg, err)
      call check_(error, err == CAPNP_OK, 'prefix: builder')
      if (allocated(error)) return
      root = capnp_new_struct(msg, 1, 0, err)
      call check_(error, err == CAPNP_OK .and. root%seg == 1 .and. &
                  root%off == 8_int64, 'prefix: struct sits at byte 8')
      if (allocated(error)) return
      call capnp_set_i64(root, 0_int64, 42_int64, err)
      got = capnp_get_i64(root, 0_int64)
      call check_(error, err == CAPNP_OK .and. got == 42_int64, &
                  'prefix: fast store reads back')
      if (allocated(error)) return
      n = capnp_seg_len(msg, 1)
      call check_(error, n == 16_int64, 'prefix: used length is 16 bytes')
      if (allocated(error)) return
      call capnp_message_table(msg, segs)
      call capnp_segment_view(segs(1), buf, 8_int64)
      n = capnp_seg_len(msg, 1)
      call check_(error, n == 8_int64, 'prefix: view length is 8 bytes')
      if (allocated(error)) return
      call capnp_arena_alloc(msg, 1_int64, seg, off, err)
      call check_(error, err == CAPNP_OK .and. seg == 1 .and. off == 8_int64, &
                  'prefix: next word uses the view tail')
      if (allocated(error)) return
      n = capnp_seg_len(msg, 1)
      call check_(error, n == 16_int64, 'prefix: view used length is 16 bytes')
      call check_(error, buf(0) == 7_int8 .and. all(buf(8:15) == 0_int8), &
                  'prefix: the new word is zeroed in the view')
      call capnp_message_free(msg)
      if (allocated(error)) return

      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 1, 0, err)
      call capnp_set_i64(root, 0_int64, 42_int64, err)
      call capnp_message_table(msg, segs)
      call capnp_seg_reserve(segs(1), 64_int64, err)
      call check_(error, err == CAPNP_OK, 'prefix: unpooled reserve')
      call capnp_message_table(msg, segs)
      call check_(error, segs(1)%bump_at == 0_int64, &
                  'prefix: reserve clears the arena prefix')
      if (allocated(error)) return
      call capnp_set_i64(root, 0_int64, 99_int64, err)
      got = capnp_get_i64(root, 0_int64)
      call check_(error, err == CAPNP_OK .and. got == 99_int64, &
                  'prefix: store after reserve')
      if (allocated(error)) return
      call capnp_message_table(msg, segs)
      call capnp_seg_view(segs(1), view, msg)
      call check_(error, associated(view), 'prefix: loose view')
      if (allocated(error)) return
      call check_(error, view(8) == 99_int8 .and. all(view(9:15) == 0_int8), &
                  'prefix: reserved bytes hold 99')
      if (allocated(error)) return
      call capnp_serialize_bytes(msg, framed, err)
      call check_(error, err == CAPNP_OK .and. size(framed, kind=int64) >= 24_int64 &
                  .and. framed(16) == 99_int8, 'prefix: framed byte 16 is 99')
      call capnp_message_free(msg)
   end subroutine test_prefix_detach

   subroutine test_view_bump(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_segment_t), pointer :: segs(:)
      type(capnp_ptr_t) :: p
      integer(int8), target :: storage(0:31)
      integer(int8), pointer :: view(:)
      integer :: err
      integer(int32) :: got

      storage = 9_int8
      view => storage
      call capnp_message_init_builder(msg, err)
      call check_(error, err == CAPNP_OK, "view-bump: builder")
      if (allocated(error)) return
      call capnp_message_table(msg, segs)
      call check_(error, associated(segs), "view-bump: table")
      if (allocated(error)) return
      call capnp_segment_view(segs(1), view, 16_int64)
      call check_(error, segs(1)%bump_at == 0_int64, &
                  "view-bump: view clears the prefix")
      call check_(error, segs(1)%len == 16_int64, "view-bump: descriptor length")
      call check_(error, capnp_seg_len(msg, 1) == 16_int64, &
                  "view-bump: length follows the view")
      if (allocated(error)) return
      call capnp_message_free(msg)

      storage = 9_int8
      call capnp_message_init_builder(msg, err)
      call check_(error, err == CAPNP_OK, "view-bump: second builder")
      if (allocated(error)) return
      call capnp_message_table(msg, segs)
      call check_(error, associated(segs), "view-bump: second table")
      if (allocated(error)) return
      call capnp_segment_view(segs(1), view, 8_int64)
      p = capnp_new_struct(msg, 1, 0, err)
      call check_(error, err == CAPNP_OK, "view-bump: struct")
      if (allocated(error)) return
      call capnp_set_i32(p, 0_int64, 42_int32, err)
      call check_(error, err == CAPNP_OK, "view-bump: store")
      if (allocated(error)) return
      got = capnp_get_i32(p, 0_int64)
      call check_(error, got == 42_int32, "view-bump: load")
      call check_(error, storage(8) == 42_int8, "view-bump: byte landed in the view")
      call check_(error, storage(9) == 0_int8, &
                  "view-bump: the rest of the word was cleared")
      call capnp_message_free(msg)
   end subroutine test_view_bump

   !> A from-segment fill stops at 536870911 words when the buffer is larger.
   !> A zero-word request does not move that length. One more word opens
   !> another segment and leaves the view bytes alone.
   subroutine test_from_seg_cap(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_segment_t), pointer :: segs(:)
      integer(int8), target :: storage(0:15)
      integer(int8), pointer :: buf(:)
      integer :: err, seg
      integer(int64) :: off, n
      integer(int64), parameter :: max_bytes = 536870911_int64*8_int64

      storage = 7_int8
      buf => storage
      call capnp_message_init_builder(msg, err)
      call check_(error, err == CAPNP_OK, 'from-seg-cap: builder')
      if (allocated(error)) return
      call capnp_arena_alloc(msg, 1_int64, seg, off, err, from_seg=1)
      call check_(error, err == CAPNP_OK .and. seg == 1, &
                  'from-seg-cap: one word fits')
      if (allocated(error)) return
      n = capnp_seg_len(msg, 1)
      call check_(error, n == 16_int64, 'from-seg-cap: used length is 16 bytes')
      call capnp_message_free(msg)
      if (allocated(error)) return

      storage = 7_int8
      call capnp_message_init_builder(msg, err)
      call check_(error, err == CAPNP_OK, 'from-seg-cap: second builder')
      if (allocated(error)) return
      call capnp_message_table(msg, segs)
      call capnp_segment_view(segs(1), buf, 8_int64)
      segs(1)%len = max_bytes
      segs(1)%cap = max_bytes + 8_int64
      call capnp_arena_alloc(msg, 0_int64, seg, off, err, from_seg=1)
      call capnp_message_table(msg, segs)
      call check_(error, err == CAPNP_OK .and. seg == 1 .and. &
                  segs(1)%len == max_bytes, &
                  'from-seg-cap: zero words stay on the full segment')
      if (allocated(error)) return
      call capnp_arena_alloc(msg, 1_int64, seg, off, err, from_seg=1)
      call capnp_message_table(msg, segs)
      call check_(error, err == CAPNP_OK .and. seg == 2 .and. &
                  segs(1)%len == max_bytes, &
                  'from-seg-cap: one word opens another segment')
      call check_(error, all(storage == 7_int8), &
                  'from-seg-cap: the view is not written')
      call capnp_message_free(msg)
   end subroutine test_from_seg_cap

end module test_depth

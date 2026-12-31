!> Canonical form, per https://capnproto.org/encoding.html#canonicalization:
!> a single segment with no far pointers, objects laid out in preorder
!> (pointers within a struct in slot order), struct data and pointer
!> sections truncated of trailing zero words / null pointers, and composite
!> list elements all truncated to the same minimal size.
module capnp_canonical
   use capnp_kinds
   use capnp_endian
   use capnp_pointer
   use capnp_arena
   use capnp_message
   use capnp_serialize, only: capnp_serialize_bytes
   implicit none
   private

   public :: capnp_canonicalize, capnp_is_canonical

   !> State of one canonicalize call, so concurrent calls share nothing.
   type :: canon_walk_t
      !> Objects entered by the current walk. A path, so a DAG is visited
      !> twice and a cycle stops with an error.
      integer :: n = 0
      integer, allocatable :: seg(:)
      integer(int64), allocatable :: off(:)
      !> Copy a capability as null and note it. A trailing capability still
      !> counts when the pointer section is truncated, as in layout.c++.
      logical :: caps_null = .false.
      logical :: caps_seen = .false.
   end type canon_walk_t

contains

   subroutine release_walk(wk)
      type(canon_walk_t), intent(inout) :: wk
      wk%n = 0
      if (allocated(wk%seg)) deallocate (wk%seg)
      if (allocated(wk%off)) deallocate (wk%off)
   end subroutine release_walk

   !> Canonical bytes of a message's root object: one raw segment starting
   !> with the root pointer, no segment table (`capnp convert
   !> binary:canonical` output format).
   subroutine capnp_canonicalize(msg, bytes, err, null_caps, saw_cap)
      type(capnp_message_t), intent(inout), target :: msg
      integer(int8), allocatable, intent(out) :: bytes(:)
      integer, intent(out) :: err
      !> Write each capability as a null pointer, as capnp 1.4.0 does
      !> after it reports one, and set saw_cap.
      logical, intent(in), optional :: null_caps
      logical, intent(out), optional :: saw_cap
      type(canon_walk_t) :: wk
      if (present(null_caps)) wk%caps_null = null_caps
      call canonicalize_root(wk, msg, bytes, err)
      if (present(saw_cap)) saw_cap = wk%caps_seen
      call release_walk(wk)
   end subroutine capnp_canonicalize

   subroutine canonicalize_root(wk, msg, bytes, err)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(canon_walk_t), intent(inout) :: wk
      type(capnp_message_t), intent(inout), target :: msg
      integer(int8), allocatable, intent(out) :: bytes(:)
      integer, intent(out) :: err
      type(capnp_message_t), target :: canon
      type(capnp_ptr_t) :: root, croot
      integer(int64) :: need, n, remaining, after
      integer :: stat
      character(len=:), allocatable :: why

      ! AnyStruct::canonicalize reads the root with getRoot<AnyStruct>, so a
      ! list or capability root is a kind error, as in readStructPointer.
      root = capnp_root_struct_why(msg, err, why)
      if (err /= CAPNP_OK) return

      ! A null root is still a struct. capnp 1.6.1 canonicalizes it to an
      ! empty struct pointer whose offset is -1, which is distinct from null.
      if (root%kind == CAPNP_PK_NULL) then
         allocate (bytes(0:7), stat=stat)
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            return
         end if
         bytes(0) = -4_int8
         bytes(1) = -1_int8
         bytes(2) = -1_int8
         bytes(3) = -1_int8
         bytes(4) = 0_int8
         bytes(5) = 0_int8
         bytes(6) = 0_int8
         bytes(7) = 0_int8
         return
      end if

      ! Measure with the live traversal budget so amplified DAGs abort immediately.
      remaining = msg%traversal_words
      call release_walk(wk)
      need = 1_int64 + measure(wk, root, 0, err) ! + root pointer word
      call release_walk(wk)
      if (err /= CAPNP_OK) return
      after = msg%traversal_words
      msg%traversal_words = remaining

      call capnp_message_init_builder(canon, err, first_words=need)
      if (err /= CAPNP_OK) then
         call capnp_message_free(canon)
         msg%traversal_words = after
         return
      end if
      call release_walk(wk)
      croot = canon_copy(wk, canon, root, 0, err)
      call release_walk(wk)
      if (err /= CAPNP_OK) then
         call capnp_message_free(canon)
         msg%traversal_words = after
         return
      end if
      call capnp_set_root(canon, croot, err)
      if (err /= CAPNP_OK) then
         call capnp_message_free(canon)
         msg%traversal_words = after
         return
      end if
      if (canon%nsegs /= 1) then
         call capnp_message_free(canon)
         msg%traversal_words = after
         err = CAPNP_ERR_BOUNDS ! measurement bug; never canonical
         return
      end if
      call capnp_message_table(canon, capnp__s1)
      n = capnp__s1(1)%len
      allocate (bytes(0:n - 1), stat=stat)
      if (stat /= 0) then
         call capnp_message_free(canon)
         msg%traversal_words = after
         err = CAPNP_ERR_ALLOC
         return
      end if
      call capnp_message_table(canon, capnp__s1)
      call capnp_seg_view(capnp__s1(1), capnp__sb1, canon)
      bytes = capnp__sb1(0:n - 1)
      call capnp_message_free(canon)
      msg%traversal_words = after
   end subroutine canonicalize_root

   !> Whether the message is already in canonical form. A lazy walk in
   !> the shape of C++ `MessageReader::isCanonical`: the first mismatch
   !> answers false, so only the part of the message that was visited is
   !> billed to the traversal budget, and only a malformed or over-limit
   !> prefix is an error. Capabilities and far pointers are not canonical.
   logical function capnp_is_canonical(msg, err) result(is_canonical)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_message_t), intent(inout), target :: msg
      integer, intent(out) :: err
      integer(int64) :: heads(1), nwords
      integer :: i, level
      logical :: root_ok, has_extra_data
      is_canonical = .false.
      err = CAPNP_OK
      call capnp_message_table(msg, capnp__s1)
      if (msg%nsegs < 1 .or. .not. associated(capnp__s1)) return
      call capnp_message_table(msg, capnp__s1)
      if (msg%nsegs > size(capnp__s1)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
      if (.not. associated(capnp__sb1)) return
      call capnp_message_table(msg, capnp__s1)
      if (capnp__s1(1)%len < CAPNP_WORD_BYTES) return
      call capnp_message_table(msg, capnp__s1)
      if (mod(capnp__s1(1)%len, CAPNP_WORD_BYTES) /= 0_int64) return
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
      call capnp_message_table(msg, capnp__s1)
      if (capnp__s1(1)%len > size(capnp__sb1, kind=int64)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      ! Check the root and its landing pads even if other segments contain data.
      has_extra_data = .false.
      if (msg%nsegs >= 2) then
         do i = 2, msg%nsegs
            call capnp_message_table(msg, capnp__s1)
            if (capnp__s1(i)%len < 0_int64) then
               err = CAPNP_ERR_BOUNDS
               return
            end if
            call capnp_message_table(msg, capnp__s1)
            if (capnp__s1(i)%len > 0_int64) has_extra_data = .true.
         end do
      end if
      call capnp_message_table(msg, capnp__s1)
      nwords = capnp__s1(1)%len/CAPNP_WORD_BYTES
      if (.not. bill(msg, 1_int64, err)) return
      heads(1) = 1_int64
      ! Builders store depth_limit = huge(0). A pointer cycle would recurse
      ! until the C stack dies; readers are already capped at 64.
      level = msg%depth_limit
      if (msg%is_builder .and. level > CAPNP_DEFAULT_DEPTH_LIMIT) &
         level = CAPNP_DEFAULT_DEPTH_LIMIT
      root_ok = walk_ptr(msg, nwords, 0_int64, heads, 1, level, err)
      if (err /= CAPNP_OK) return
      is_canonical = root_ok .and. heads(1) == nwords .and. .not. has_extra_data
   end function capnp_is_canonical

   !> Bill `words` against a reader's traversal budget (builders are exempt).
   logical function bill(msg, words, err)
      type(capnp_message_t), intent(inout) :: msg
      integer(int64), intent(in) :: words
      integer, intent(out) :: err
      err = CAPNP_OK
      bill = .true.
      if (words < 0_int64) then
         err = CAPNP_ERR_ARG
         bill = .false.
         return
      end if
      if (msg%is_builder) return
      if (msg%traversal_words < words) then
         err = CAPNP_ERR_TRAVERSAL
         bill = .false.
         if (msg%traversal_words > 0_int64) &
            msg%traversal_words = msg%traversal_words - words
         return
      end if
      msg%traversal_words = msg%traversal_words - words
   end function bill

   !> Bounds-check an object of `size` words at word `tgt`, then bill it.
   logical function claim(msg, nwords, tgt, size, err)
      type(capnp_message_t), intent(inout) :: msg
      integer(int64), intent(in) :: nwords, tgt, size
      integer, intent(out) :: err
      err = CAPNP_OK
      claim = .false.
      if (size < 0_int64 .or. tgt < 0_int64 .or. tgt > nwords) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (size > nwords - tgt) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      claim = bill(msg, size, err)
   end function claim

   !> Word index a pointer in word `slot` targets; an offset outside the
   !> segment resolves to its end, as `SegmentReader::checkOffset` does.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function target_word(w, slot, nwords) result(tgt)
      integer(int64), intent(in) :: w, slot, nwords
      integer(int64) :: tgt, off
      off = int(wp_offset(w), int64)
      tgt = nwords
      if (slot < 0_int64 .or. slot >= nwords) return
      if (off >= 0_int64) then
         if (slot + 1_int64 > nwords - off) return
      else if (off < -(slot + 1_int64)) then
         return
      end if
      tgt = slot + 1_int64 + off
   end function target_word

   !> `PointerReader::isCanonical` for the pointer in word `slot` of
   !> segment 1. `heads(ih)` is the next word the preorder layout expects.
   !> `level` is the remaining nesting limit; on an error `err` is set.
   recursive logical function walk_ptr(msg, nwords, slot, heads, ih, level, err) result(ok)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_message_t), intent(inout), target :: msg
      integer(int64), intent(in) :: nwords, slot
      integer(int64), intent(inout) :: heads(:)
      integer, intent(in) :: ih, level
      integer, intent(out) :: err
      integer(int64) :: w
      ok = .false.
      err = CAPNP_OK
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
      if (slot < 0_int64 .or. .not. associated(capnp__sb1)) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
      if (slot >= size(capnp__sb1, kind=int64)/CAPNP_WORD_BYTES) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
      w = cp_get_i64(capnp__sb1, slot*CAPNP_WORD_BYTES)
      if (w == 0_int64) then
         ok = .true.
         return
      end if
      select case (wp_kind(w))
      case (CAPNP_WK_STRUCT)
         ok = walk_struct_ptr(msg, nwords, slot, w, heads, ih, level, err)
      case (CAPNP_WK_LIST)
         ok = walk_list_ptr(msg, nwords, slot, w, heads, ih, level, err)
      case default
         ok = .false.
      end select
   end function walk_ptr

   recursive logical function walk_struct_ptr(msg, nwords, slot, w, heads, ih, level, err) result(ok)
      type(capnp_message_t), intent(inout), target :: msg
      integer(int64), intent(in) :: nwords, slot, w
      integer(int64), intent(inout) :: heads(:)
      integer, intent(in) :: ih, level
      integer, intent(out) :: err
      integer(int64) :: tgt
      integer :: dw, pw
      logical :: data_trunc, ptr_trunc
      ok = .false.
      err = CAPNP_OK
      if (level <= 0) then
         err = CAPNP_ERR_DEPTH
         return
      end if
      tgt = target_word(w, slot, nwords)
      dw = wp_struct_dwords(w)
      pw = wp_struct_pwords(w)
      if (.not. claim(msg, nwords, tgt, int(dw + pw, int64), err)) return
      if (dw == 0 .and. pw == 0) then
         ok = tgt == slot
         return
      end if
      ok = walk_struct_body(msg, nwords, tgt, dw, pw, heads, ih, ih, level - 1, &
                            data_trunc, ptr_trunc, err)
      ok = ok .and. data_trunc .and. ptr_trunc
   end function walk_struct_ptr

   !> `StructReader::isCanonical`: the struct at word `loc` must sit at
   !> `heads(ih)`; its pointer fields are walked against `heads(ip)`.
   recursive logical function walk_struct_body(msg, nwords, loc, dw, pw, heads, ih, ip, level, &
                                               data_trunc, ptr_trunc, err) result(ok)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_message_t), intent(inout), target :: msg
      integer(int64), intent(in) :: nwords, loc
      integer, intent(in) :: dw, pw, ih, ip, level
      integer(int64), intent(inout) :: heads(:)
      logical, intent(out) :: data_trunc, ptr_trunc
      integer, intent(out) :: err
      integer :: k
      ok = .false.
      err = CAPNP_OK
      data_trunc = .false.
      ptr_trunc = .false.
      if (loc /= heads(ih)) return
      if (dw == 0) then
         data_trunc = .true.
      else
         call capnp_message_table(msg, capnp__s1)
         call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
         data_trunc = cp_get_i64(capnp__sb1, (loc + dw - 1)*CAPNP_WORD_BYTES) /= 0_int64
      end if
      if (pw == 0) then
         ptr_trunc = .true.
      else
         ptr_trunc = pointer_is_set(msg, loc + dw + pw - 1, err)
         if (err /= CAPNP_OK) return
      end if
      heads(ih) = heads(ih) + dw + pw
      do k = 0, pw - 1
         if (.not. walk_ptr(msg, nwords, loc + dw + k, heads, ip, level, err)) return
      end do
      ok = .true.
   end function walk_struct_body

   !> `!PointerReader::isNull()` for the pointer in word `slot`. C++ asks
   !> the pointer for its type, which follows a far pointer to its landing
   !> pad and rejects an unknown kind, so those errors surface here even
   !> though a far pointer is never canonical.
   function pointer_is_set(msg, slot, err) result(is_set)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:), capnp__sb2(:)
      type(capnp_message_t), intent(inout), target :: msg
      integer(int64), intent(in) :: slot
      integer, intent(out) :: err
      logical :: is_set
      integer(int64) :: w, pad, tag, seg_words
      integer :: tseg, oseg
      logical :: two
      err = CAPNP_OK
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
      w = cp_get_i64(capnp__sb1, slot*CAPNP_WORD_BYTES)
      is_set = w /= 0_int64
      if (.not. is_set) return
      select case (wp_kind(w))
      case (CAPNP_WK_CAP)
         if (iand(w, 4294967295_int64) /= int(CAPNP_WK_CAP, int64)) err = CAPNP_ERR_KIND
      case (CAPNP_WK_FAR)
         two = wp_far_two(w)
         if (.not. segment_present(msg, wp_far_seg(w), tseg)) then
            err = CAPNP_ERR_SEGMENT
            return
         end if
         call capnp_message_table(msg, capnp__s1)
         seg_words = capnp__s1(tseg)%len/CAPNP_WORD_BYTES
         pad = wp_far_off(w)
         if (pad < 0_int64 .or. seg_words < 1_int64 + merge(1_int64, 0_int64, two) .or. &
             pad > seg_words - (1_int64 + merge(1_int64, 0_int64, two))) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         if (.not. bill(msg, 1_int64 + merge(1_int64, 0_int64, two), err)) return
         call capnp_message_table(msg, capnp__s1)
         call capnp_seg_view(capnp__s1(tseg), capnp__sb2, msg)
         tag = cp_get_i64(capnp__sb2, pad*CAPNP_WORD_BYTES)
         if (two) then
            if (.not. segment_present(msg, wp_far_seg(tag), oseg)) then
               err = CAPNP_ERR_SEGMENT
               return
            end if
            if (wp_kind(tag) /= CAPNP_WK_FAR) then
               err = CAPNP_ERR_KIND
               return
            end if
            call capnp_message_table(msg, capnp__s1)
            call capnp_seg_view(capnp__s1(tseg), capnp__sb2, msg)
            tag = cp_get_i64(capnp__sb2, (pad + 1_int64)*CAPNP_WORD_BYTES)
         end if
         if (wp_kind(tag) == CAPNP_WK_FAR) then
            err = CAPNP_ERR_KIND
         else if (wp_kind(tag) == CAPNP_WK_CAP .and. &
                  iand(tag, 4294967295_int64) /= int(CAPNP_WK_CAP, int64)) then
            err = CAPNP_ERR_KIND
         end if
      end select
   end function pointer_is_set

   !> Segment `id` (0-based) as a 1-based index; a missing or empty segment
   !> is absent, as in `ReaderArena::tryGetSegment`.
   logical function segment_present(msg, id, idx)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_message_t), intent(in) :: msg
      integer(int64), intent(in) :: id
      integer, intent(out) :: idx
      idx = 0
      segment_present = .false.
      if (id < 0_int64 .or. id >= int(msg%nsegs, int64)) return
      idx = int(id) + 1
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(idx), capnp__sb1, msg)
      if (.not. associated(capnp__sb1)) return
      call capnp_message_table(msg, capnp__s1)
      if (capnp__s1(idx)%len < 0_int64) return
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(idx), capnp__sb1, msg)
      call capnp_message_table(msg, capnp__s1)
      if (capnp__s1(idx)%len > size(capnp__sb1, kind=int64)) return
      call capnp_message_table(msg, capnp__s1)
      segment_present = capnp__s1(idx)%len > 0_int64
   end function segment_present

   recursive logical function walk_list_ptr(msg, nwords, slot, w, heads, ih, level, err) result(ok)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_message_t), intent(inout), target :: msg
      integer(int64), intent(in) :: nwords, slot, w
      integer(int64), intent(inout) :: heads(:)
      integer, intent(in) :: ih, level
      integer, intent(out) :: err
      integer(int64) :: tgt, tag, count, total, per, bits, bitsize, end_word, pos, i
      integer :: es, dw, pw, lvl, sub
      logical :: data_trunc, ptr_trunc, list_data, list_ptr
      integer(int64) :: pheads(2)
      ok = .false.
      err = CAPNP_OK
      if (level <= 0) then
         err = CAPNP_ERR_DEPTH
         return
      end if
      lvl = level - 1
      tgt = target_word(w, slot, nwords)
      es = wp_list_esize(w)
      select case (es)
      case (CAPNP_SZ_COMPOSITE)
         total = wp_list_count(w)
         if (.not. claim(msg, nwords, tgt, total + 1_int64, err)) return
         call capnp_message_table(msg, capnp__s1)
         call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
         tag = cp_get_i64(capnp__sb1, tgt*CAPNP_WORD_BYTES)
         if (wp_kind(tag) /= CAPNP_WK_STRUCT) then
            err = CAPNP_ERR_KIND
            return
         end if
         count = ibits(tag, 2, 29)
         dw = wp_struct_dwords(tag)
         pw = wp_struct_pwords(tag)
         per = int(dw + pw, int64)
         if (count*per > total) then
            err = CAPNP_ERR_BOUNDS
            return
         end if
         if (per == 0_int64) then
            if (.not. bill(msg, count, err)) return
         end if
         heads(ih) = heads(ih) + 1_int64
         if (tgt + 1_int64 /= heads(ih)) return
         if (count*per /= total) return
         if (per == 0_int64) then
            ok = .true.
            return
         end if
         end_word = heads(ih) + total
         pheads(1) = heads(ih)
         pheads(2) = end_word
         list_data = .false.
         list_ptr = .false.
         do i = 0_int64, count - 1_int64
            if (lvl <= 0) then
               err = CAPNP_ERR_DEPTH
               return
            end if
            if (.not. walk_struct_body(msg, nwords, tgt + 1_int64 + i*per, dw, pw, pheads, 1, 2, &
                                       lvl - 1, data_trunc, ptr_trunc, err)) return
            list_data = list_data .or. data_trunc
            list_ptr = list_ptr .or. ptr_trunc
         end do
         heads(ih) = pheads(2)
         ok = list_data .and. list_ptr
      case (CAPNP_SZ_PTR)
         count = wp_list_count(w)
         if (.not. claim(msg, nwords, tgt, count, err)) return
         if (tgt /= heads(ih)) return
         heads(ih) = heads(ih) + count
         do i = 0_int64, count - 1_int64
            if (.not. walk_ptr(msg, nwords, tgt + i, heads, ih, lvl, err)) return
         end do
         ok = .true.
      case default
         count = wp_list_count(w)
         bits = int(capnp_list_step_bits(es), int64)
         bitsize = count*bits
         end_word = (bitsize + 63_int64)/64_int64
         if (.not. claim(msg, nwords, tgt, end_word, err)) return
         if (es == CAPNP_SZ_VOID) then
            if (.not. bill(msg, count, err)) return
         end if
         if (tgt /= heads(ih)) return
         pos = tgt*CAPNP_WORD_BYTES + bitsize/8_int64
         sub = int(mod(bitsize, 8_int64))
         if (sub > 0 .or. pos /= (tgt + end_word)*CAPNP_WORD_BYTES) then
            call capnp_message_table(msg, capnp__s1)
            call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
         end if
         if (sub > 0) then
            if (iand(int(capnp__sb1(pos), int32), not(ishft(1_int32, sub) - 1_int32)) /= 0_int32) return
            pos = pos + 1_int64
         end if
         do while (pos /= (tgt + end_word)*CAPNP_WORD_BYTES)
            if (capnp__sb1(pos) /= 0_int8) return
            pos = pos + 1_int64
         end do
         heads(ih) = tgt + end_word
         ok = .true.
      end select
   end function walk_list_ptr

   ! --- truncation measures ---------------------------------------------

   !> Trailing zero words dropped from a struct's data section.
   function trimmed_dwords(p) result(nd)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer :: nd
      integer(int64) :: w
      nd = p%dwords
      if (nd <= 0) return
      call capnp_message_table(p%msg, capnp__s1)
      call capnp_seg_view(capnp__s1(p%seg), capnp__sb1, p%msg)
      do while (nd > 0)
         w = cp_get_i64(capnp__sb1, p%off + int(nd - 1, int64)*8_int64)
         if (w /= 0_int64) return
         nd = nd - 1
      end do
   end function trimmed_dwords

   !> Trailing null pointers dropped from a struct's pointer section.
   function trimmed_pwords(p, err) result(np)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(out) :: err
      integer :: np
      err = CAPNP_OK
      np = p%pwords
      if (np <= 0) return
      call capnp_message_table(p%msg, capnp__s1)
      call capnp_seg_view(capnp__s1(p%seg), capnp__sb1, p%msg)
      do while (np > 0)
         if (cp_get_i64(capnp__sb1, p%off + &
                        int(p%dwords + np - 1, int64)*8_int64) /= 0_int64) return
         np = np - 1
      end do
   end function trimmed_pwords

   !> Length getp consults before it decides a pointer word is null.
   !> The bump prefix uses bump_len. Every other slot uses the segment table.
   function slot_limit(msg, seg) result(n)
      type(capnp_message_t), intent(in) :: msg
      integer, intent(in) :: seg
      integer(int64) :: n
      n = -1_int64
      if (seg < 1 .or. seg > msg%nsegs) return
      if (seg == 1 .and. msg%table_slot == 3 .and. msg%bump_gen /= 0_int64 .and. &
          msg%fix_a(1)%bump_at == msg%bump_gen .and. msg%arena_slot == 1 .and. &
          allocated(msg%arena_a) .and. msg%bump_len >= 0_int64) then
         n = msg%bump_len
         return
      end if
      if (msg%table_slot == 3) then
         if (seg > size(msg%fix_a)) return
         n = msg%fix_a(seg)%len
         return
      end if
      if (msg%table_slot == 1) then
         if (.not. allocated(msg%slot_a)) return
         if (seg > size(msg%slot_a)) return
         n = msg%slot_a(seg)%len
         return
      end if
      if (msg%table_slot == 2) then
         if (.not. allocated(msg%slot_b)) return
         if (seg > size(msg%slot_b)) return
         n = msg%slot_b(seg)%len
      end if
   end function slot_limit

   !> True when capnp_getp would return a null pointer and leave the
   !> traversal budget alone. Any other word, or a slot getp would reject,
   !> returns false so the caller still calls capnp_getp.
   logical function null_ptr_slot(msg, seg, byte_off, depth) result(yes)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_message_t), pointer, intent(in) :: msg
      integer, intent(in) :: seg, depth
      integer(int64), intent(in) :: byte_off
      integer(int64) :: n
      yes = .false.
      if (.not. associated(msg)) return
      if (depth >= huge(0)) return
      n = slot_limit(msg, seg)
      if (n < 8_int64) return
      if (byte_off < 0_int64 .or. byte_off > n - 8_int64) return
      if (seg == 1 .and. msg%table_slot == 3 .and. msg%bump_gen /= 0_int64 .and. &
          msg%fix_a(1)%bump_at == msg%bump_gen .and. msg%arena_slot == 1 .and. &
          allocated(msg%arena_a)) then
         if (lbound(msg%arena_a, 1) == 0) then
            if (byte_off <= size(msg%arena_a, kind=int64) - 8_int64) then
               yes = cp_get_i64(msg%arena_a, byte_off) == 0_int64
               return
            end if
         end if
      end if
      call capnp_message_table(msg, capnp__s1)
      if (.not. associated(capnp__s1)) return
      call capnp_seg_view(capnp__s1(seg), capnp__sb1, msg)
      if (.not. associated(capnp__sb1)) return
      yes = cp_get_i64(capnp__sb1, byte_off) == 0_int64
   end function null_ptr_slot

   !> Uniform trimmed element sizes for a composite list: the maximum over
   !> all elements (canonical lists share one tag).
   subroutine composite_trim(p, nd, np, err)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(out) :: nd, np
      integer, intent(out) :: err
      integer(int64) :: i, stride, off
      integer :: d, t
      err = CAPNP_OK
      nd = 0
      np = 0
      if (p%dwords + p%pwords == 0) then
         if (p%nelem > 0_int64) then
            block
               type(capnp_ptr_t) :: el
               el = capnp_list_get_struct(p, 0, err)
            end block
         end if
         return
      end if
      ! An empty list never asks for an element, so the depth test stays off.
      ! The two comparisons stay separate so depth + 1 cannot overflow.
      if (p%nelem > 0_int64 .and. .not. p%msg%is_builder) then
         if (p%depth >= huge(0)) then
            err = CAPNP_ERR_DEPTH
            return
         end if
         if (p%depth + 1 >= p%msg%depth_limit) then
            err = CAPNP_ERR_DEPTH
            return
         end if
      end if
      call capnp_message_table(p%msg, capnp__s1)
      call capnp_seg_view(capnp__s1(p%seg), capnp__sb1, p%msg)
      stride = int(p%dwords + p%pwords, int64)*8_int64
      do i = 0_int64, p%nelem - 1_int64
         off = p%off + i*stride
         d = p%dwords
         do while (d > 0)
            if (cp_get_i64(capnp__sb1, off + int(d - 1, int64)*8_int64) /= 0_int64) exit
            d = d - 1
         end do
         if (d > nd) nd = d
         t = p%pwords
         do while (t > 0)
            if (cp_get_i64(capnp__sb1, off + int(p%dwords + t - 1, int64)*8_int64) &
                /= 0_int64) exit
            t = t - 1
         end do
         if (t > np) np = t
      end do
   end subroutine composite_trim

   ! --- measuring pass ----------------------------------------------------

   !> Canonical word count of an object (its own storage plus everything it
   !> references, tags and landing-free).
   recursive function measure(wk, p, depth, err) result(words)
      type(canon_walk_t), intent(inout) :: wk
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: depth
      integer, intent(out) :: err
      integer(int64) :: words
      type(capnp_ptr_t) :: q
      integer(int64) :: i
      integer :: nd, np, k
      logical :: tracked
      err = CAPNP_OK
      words = 0_int64
      tracked = .false.
      select case (p%kind)
      case (CAPNP_PK_NULL)
         return
      case (CAPNP_PK_CAP)
         if (.not. wk%caps_null) err = CAPNP_ERR_KIND
         return
      end select
      if (depth >= p%msg%depth_limit) then
         err = CAPNP_ERR_DEPTH
         return
      end if
      ! A zero-word object has no address of its own. The next object in
      ! the segment starts at the same offset, so tracking it looks like
      ! a cycle. It also has no pointer to follow.
      if (walk_body(p)) then
         if (walk_on(wk, p)) then
            err = CAPNP_ERR_DEPTH
            return
         end if
         call walk_push(wk, p, err)
         if (err /= CAPNP_OK) return
         tracked = .true.
      end if
      meas: block
      select case (p%kind)
      case (CAPNP_PK_STRUCT)
         nd = trimmed_dwords(p)
         np = trimmed_pwords(p, err)
         if (err /= CAPNP_OK) exit meas
         words = int(nd + np, int64)
         do k = 0, np - 1
            if (null_ptr_slot(p%msg, p%seg, p%off + int(p%dwords + k, int64)*8_int64, &
                              p%depth)) cycle
            q = capnp_getp(p, k, err)
            if (err /= CAPNP_OK) exit meas
            words = words + measure(wk, q, depth + 1, err)
            if (err /= CAPNP_OK) exit meas
         end do
      case (CAPNP_PK_LIST)
         select case (p%esize)
         case (CAPNP_SZ_COMPOSITE)
            if (p%nelem > 0_int64 .and. depth + 1 >= p%msg%depth_limit) then
               err = CAPNP_ERR_DEPTH
               exit meas
            end if
            call composite_trim(p, nd, np, err)
            if (err /= CAPNP_OK) exit meas
            words = 1_int64 + p%nelem*int(nd + np, int64) ! tag + elements
            if (np == 0) exit meas
            if (p%nelem > 0_int64 .and. .not. p%msg%is_builder) then
               if (p%depth >= huge(0)) then
                  err = CAPNP_ERR_DEPTH
                  exit meas
               end if
               if (p%depth + 1 >= p%msg%depth_limit) then
                  err = CAPNP_ERR_DEPTH
                  exit meas
               end if
            end if
            block
               integer(int64) :: stride, eoff
               stride = int(p%dwords + p%pwords, int64)*8_int64
               do i = 0_int64, p%nelem - 1_int64
                  eoff = p%off + i*stride
                  do k = 0, np - 1
                     if (null_ptr_slot(p%msg, p%seg, &
                                       eoff + int(p%dwords + k, int64)*8_int64, &
                                       p%depth)) cycle
                     q = capnp_list_get_struct(p, int(i), err)
                     if (err /= CAPNP_OK) exit meas
                     ! A null word is a null pointer. Only a set word is followed.
                     ! layout.c++ copies element pointers at the list's depth.
                     q%depth = p%depth
                     block
                        type(capnp_ptr_t) :: r
                        r = capnp_getp(q, k, err)
                        if (err /= CAPNP_OK) exit meas
                        words = words + measure(wk, r, depth + 1, err)
                        if (err /= CAPNP_OK) exit meas
                     end block
                  end do
               end do
            end block
         case (CAPNP_SZ_PTR)
            words = p%nelem
            do i = 0_int64, p%nelem - 1_int64
               if (null_ptr_slot(p%msg, p%seg, p%off + i*8_int64, p%depth)) cycle
               q = capnp_getp(p, int(i), err)
               if (err /= CAPNP_OK) exit meas
               words = words + measure(wk, q, depth + 1, err)
               if (err /= CAPNP_OK) exit meas
            end do
         case default
            words = (int(capnp_list_step_bits(p%esize), int64)*p%nelem + 63_int64)/64_int64
         end select
      end select
      end block meas
      if (tracked) call walk_pop(wk)
   end function measure

   ! --- canonical copy ------------------------------------------------------

   !> Copy p into the canonical arena with truncation; allocation order is
   !> preorder because children are allocated in slot order right after
   !> their parent.
   recursive function canon_copy(wk, canon, p, depth, err) result(q)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:), capnp__sb2(:), capnp__sb3(:), capnp__sb4(:)
      type(canon_walk_t), intent(inout) :: wk
      type(capnp_message_t), intent(inout), target :: canon
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: depth
      integer, intent(out) :: err
      type(capnp_ptr_t) :: q
      type(capnp_ptr_t) :: r, c, del, sel
      integer(int64) :: i, nb
      integer :: nd, np, k
      logical :: tracked
      err = CAPNP_OK
      tracked = .false.
      select case (p%kind)
      case (CAPNP_PK_NULL)
         return
      case (CAPNP_PK_CAP)
         ! Capabilities have no canonical form in a data message.
         if (wk%caps_null) then
            wk%caps_seen = .true.
         else
            err = CAPNP_ERR_KIND
         end if
         return
      end select
      if (depth >= p%msg%depth_limit) then
         err = CAPNP_ERR_DEPTH
         return
      end if
      if (walk_body(p)) then
         if (walk_on(wk, p)) then
            err = CAPNP_ERR_DEPTH
            return
         end if
         call walk_push(wk, p, err)
         if (err /= CAPNP_OK) return
         tracked = .true.
      end if
      copyc: block
      select case (p%kind)
      case (CAPNP_PK_STRUCT)
         nd = trimmed_dwords(p)
         np = trimmed_pwords(p, err)
         if (err /= CAPNP_OK) exit copyc
         q = capnp_new_struct(canon, nd, np, err)
         if (err /= CAPNP_OK) exit copyc
         nb = min(int(nd, int64)*8_int64, (data_bits_of(p) + 7_int64)/8_int64)
         call capnp_message_table(q%msg, capnp__s1)
         call capnp_seg_view(capnp__s1(q%seg), capnp__sb1, q%msg)
         call capnp_message_table(p%msg, capnp__s1)
         call capnp_seg_view(capnp__s1(p%seg), capnp__sb2, p%msg)
         if (nb > 0_int64) capnp__sb1(q%off:q%off + nb - 1) = &
            capnp__sb2(p%off:p%off + nb - 1)
         do k = 0, np - 1
            if (null_ptr_slot(p%msg, p%seg, p%off + int(p%dwords + k, int64)*8_int64, &
                              p%depth)) cycle
            r = capnp_getp(p, k, err)
            if (err /= CAPNP_OK) exit copyc
            if (r%kind == CAPNP_PK_NULL) cycle
            c = canon_copy(wk, canon, r, depth + 1, err)
            if (err /= CAPNP_OK) exit copyc
            call capnp_setp(q, k, c, err)
            if (err /= CAPNP_OK) exit copyc
         end do
      case (CAPNP_PK_LIST)
         select case (p%esize)
         case (CAPNP_SZ_COMPOSITE)
            if (p%nelem > 0_int64 .and. depth + 1 >= p%msg%depth_limit) then
               err = CAPNP_ERR_DEPTH
               exit copyc
            end if
            call composite_trim(p, nd, np, err)
            if (err /= CAPNP_OK) exit copyc
            q = capnp_new_composite_list(canon, p%nelem, nd, np, err)
            if (err /= CAPNP_OK) exit copyc
            if (nd + np == 0) exit copyc
            if (p%nelem > 0_int64 .and. .not. p%msg%is_builder) then
               if (p%depth >= huge(0)) then
                  err = CAPNP_ERR_DEPTH
                  exit copyc
               end if
               if (p%depth + 1 >= p%msg%depth_limit) then
                  err = CAPNP_ERR_DEPTH
                  exit copyc
               end if
            end if
            block
               integer(int64) :: ssrc, sdst, soff, doff
               ssrc = int(p%dwords + p%pwords, int64)*8_int64
               sdst = int(nd + np, int64)*8_int64
               nb = int(nd, int64)*8_int64
               ! Source bytes stay put. A child allocate takes a new view.
               call capnp_message_table(p%msg, capnp__s1)
               call capnp_seg_view(capnp__s1(p%seg), capnp__sb4, p%msg)
               call capnp_message_table(q%msg, capnp__s1)
               call capnp_seg_view(capnp__s1(q%seg), capnp__sb3, q%msg)
               do i = 0_int64, p%nelem - 1_int64
                  soff = p%off + i*ssrc
                  doff = q%off + i*sdst
                  if (nb > 0_int64) capnp__sb3(doff:doff + nb - 1_int64) = &
                     capnp__sb4(soff:soff + nb - 1_int64)
                  do k = 0, np - 1
                     if (null_ptr_slot(p%msg, p%seg, &
                                       soff + int(p%dwords + k, int64)*8_int64, &
                                       p%depth)) cycle
                     sel = capnp_list_get_struct(p, int(i), err)
                     if (err /= CAPNP_OK) exit copyc
                     sel%depth = p%depth
                     del = capnp_list_get_struct(q, int(i), err)
                     if (err /= CAPNP_OK) exit copyc
                     r = capnp_getp(sel, k, err)
                     if (err /= CAPNP_OK) exit copyc
                     if (r%kind == CAPNP_PK_NULL) cycle
                     c = canon_copy(wk, canon, r, depth + 1, err)
                     if (err /= CAPNP_OK) exit copyc
                     call capnp_setp(del, k, c, err)
                     if (err /= CAPNP_OK) exit copyc
                     call capnp_message_table(q%msg, capnp__s1)
                     call capnp_seg_view(capnp__s1(q%seg), capnp__sb3, q%msg)
                  end do
               end do
            end block
         case (CAPNP_SZ_PTR)
            q = capnp_new_list(canon, CAPNP_SZ_PTR, p%nelem, err)
            if (err /= CAPNP_OK) exit copyc
            do i = 0_int64, p%nelem - 1_int64
               if (null_ptr_slot(p%msg, p%seg, p%off + i*8_int64, p%depth)) cycle
               r = capnp_getp(p, int(i), err)
               if (err /= CAPNP_OK) exit copyc
               if (r%kind == CAPNP_PK_NULL) cycle
               c = canon_copy(wk, canon, r, depth + 1, err)
               if (err /= CAPNP_OK) exit copyc
               call capnp_setp(q, int(i), c, err)
               if (err /= CAPNP_OK) exit copyc
            end do
         case default
            q = capnp_new_list(canon, p%esize, p%nelem, err)
            if (err /= CAPNP_OK) exit copyc
            nb = (int(capnp_list_step_bits(p%esize), int64)*p%nelem + 7_int64)/8_int64
            call capnp_message_table(q%msg, capnp__s1)
            call capnp_seg_view(capnp__s1(q%seg), capnp__sb1, q%msg)
            call capnp_message_table(p%msg, capnp__s1)
            call capnp_seg_view(capnp__s1(p%seg), capnp__sb2, p%msg)
            if (nb > 0_int64) capnp__sb1(q%off:q%off + nb - 1) = &
               capnp__sb2(p%off:p%off + nb - 1)
            if (p%esize == CAPNP_SZ_BIT .and. p%nelem > 0_int64 .and. &
                mod(p%nelem, 8_int64) /= 0_int64) then
               capnp__sb1(q%off + nb - 1_int64) = int(iand( &
                  int(capnp__sb1(q%off + nb - 1_int64), int32), &
                  ishft(1_int32, int(mod(p%nelem, 8_int64))) - 1_int32), int8)
            end if
         end select
      end select
      end block copyc
      if (tracked) call walk_pop(wk)
   end function canon_copy

   subroutine walk_key(p, seg, off)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(out) :: seg
      integer(int64), intent(out) :: off
      seg = p%seg
      off = p%off
      if (p%kind == CAPNP_PK_LIST .and. p%esize == CAPNP_SZ_COMPOSITE) then
         off = p%off - 8_int64
      end if
   end subroutine walk_key

   !> An object that occupies at least one word. Zero-word structs and
   !> empty lists share their offset with whatever is allocated next.
   logical function walk_body(p)
      type(capnp_ptr_t), intent(in) :: p
      walk_body = .false.
      select case (p%kind)
      case (CAPNP_PK_STRUCT)
         walk_body = p%dwords > 0 .or. p%pwords > 0
      case (CAPNP_PK_LIST)
         if (p%esize == CAPNP_SZ_COMPOSITE) then
            walk_body = .true.
         else
            walk_body = p%nelem > 0_int64
         end if
      end select
   end function walk_body

   logical function walk_on(wk, p)
      type(canon_walk_t), intent(in) :: wk
      type(capnp_ptr_t), intent(in) :: p
      integer :: i, seg
      integer(int64) :: off
      call walk_key(p, seg, off)
      walk_on = .false.
      do i = 1, wk%n
         if (wk%seg(i) == seg .and. wk%off(i) == off) then
            walk_on = .true.
            return
         end if
      end do
   end function walk_on

   subroutine walk_push(wk, p, err)
      type(canon_walk_t), intent(inout) :: wk
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(out) :: err
      integer, allocatable :: grown_seg(:)
      integer(int64), allocatable :: grown_off(:)
      integer :: n, stat, seg
      integer(int64) :: off
      err = CAPNP_OK
      if (.not. allocated(wk%seg)) then
         allocate (wk%seg(64), wk%off(64), stat=stat)
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            return
         end if
      end if
      if (wk%n >= size(wk%seg)) then
         n = size(wk%seg)*2
         allocate (grown_seg(n), grown_off(n), stat=stat)
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            return
         end if
         grown_seg(1:wk%n) = wk%seg(1:wk%n)
         grown_off(1:wk%n) = wk%off(1:wk%n)
         call move_alloc(grown_seg, wk%seg)
         call move_alloc(grown_off, wk%off)
      end if
      call walk_key(p, seg, off)
      wk%n = wk%n + 1
      wk%seg(wk%n) = seg
      wk%off(wk%n) = off
   end subroutine walk_push

   subroutine walk_pop(wk)
      type(canon_walk_t), intent(inout) :: wk
      if (wk%n > 0) wk%n = wk%n - 1
   end subroutine walk_pop

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function data_bits_of(p) result(b)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64) :: b
      if (p%dbits >= 0_int64) then
         b = p%dbits
      else
         b = int(p%dwords, int64)*64_int64
      end if
   end function data_bits_of

end module capnp_canonical

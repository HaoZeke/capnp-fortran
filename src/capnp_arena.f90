!> Segments and the message arena. A message owns a set of flat byte
!> segments; builders allocate zeroed word runs from them, readers either
!> copy received bytes or view them in place (zero-copy, capn_init_mem
!> parity). Pooled segment bytes live in the message arena. Unpooled owned
!> bytes live in `loose`.
!> A caller view aliases caller memory, and `owned` records who deallocates.
module capnp_arena
   use, intrinsic :: iso_c_binding, only: c_ptr, c_null_ptr, c_associated, &
                                         c_f_pointer, c_loc, c_int64_t, &
                                         c_intptr_t, c_int8_t
   use capnp_kinds, only: int8, int64, CAPNP_OK, CAPNP_ERR_ALLOC, CAPNP_ERR_ARG, &
                          CAPNP_ERR_SEGMENT, &
                          CAPNP_WORD_BYTES, CAPNP_DEFAULT_TRAVERSAL_WORDS, &
                          CAPNP_DEFAULT_DEPTH_LIMIT, CAPNP_ALLOC_FIXED_SIZE, &
                          CAPNP_ALLOC_GROW_HEURISTICALLY, &
                          CAPNP_SUGGESTED_FIRST_SEGMENT_WORDS, &
                          capnp_builder_options_t
   implicit none
   private

   interface
      subroutine capnp_bytes_free(p) bind(c, name="capnp_bytes_free")
         import :: c_ptr
         type(c_ptr), value :: p
      end subroutine capnp_bytes_free
      subroutine capnp_desc_move(dst, src, n) bind(c, name="capnp_desc_move")
         import :: c_ptr, c_int64_t
         type(c_ptr), value :: dst, src
         integer(c_int64_t), value :: n
      end subroutine capnp_desc_move
   end interface

   public :: capnp_segment_t, capnp_message_t
   public :: capnp_message_init_builder, capnp_message_free
   public :: capnp_arena_alloc, capnp_arena_alloc_in
   public :: capnp_arena_take_pad
   public :: capnp_segment_view
   public :: capnp_seg_bytes
   public :: capnp_seg_view
   public :: capnp_message_table
   public :: capnp_seg_len
   public :: capnp_seg_reserve
   public :: capnp_builder_options_t
   public :: capnp_grown_segment_bytes
   public :: capnp_message_nbytes, capnp_host_count_ok

   integer(int64), parameter :: DEFAULT_FIRST_WORDS = CAPNP_SUGGESTED_FIRST_SEGMENT_WORDS
   integer(int64), parameter :: MAX_SEGMENT_WORDS = 536870912_int64
   ! Last legal first-segment word count. One below the segment cap.
   integer(int64), parameter :: LAST_LEGAL_SEGMENT_WORDS = MAX_SEGMENT_WORDS - 1_int64
   ! Overflow banks are flat word arrays that are components of the message.
   ! A parent assignment copies those arrays. Each bank is allocated once and
   ! never resized, so an earlier chunk stays at the address where it was
   ! allocated.
   integer, parameter :: overflow_bank_cap = 8
   integer(int64), parameter :: overflow_bank_words = 1024_int64

   type :: capnp_segment_t
      !> Storage, 0-based. `cap` is the byte capacity; len is the used prefix.
      !> owned segments are deallocated by capnp_message_free; views alias
      !> caller memory, which must outlive the message.
      !> Pooled bytes live in the message arena. Unpooled owned bytes live in
      !> `loose`. A view
      !> aliases caller memory. A rank-1
      !> pointer component would make ALLOCATE of an array of segments allocate
      !> one heap descriptor per element, and LFortran 0.71.0 does not check
      !> that allocation. `capnp_seg_bytes` rebuilds the 0-based pointer view.
      type(c_ptr) :: raw = c_null_ptr
      integer(int64) :: cap = 0_int64
      integer(int64) :: len = 0_int64
      logical :: owned = .false.
      !> Word 0 of a segment opened for an object that did not fit in the
      !> previous one. The far pointer's landing pad is that word, and the
      !> object starts at word 1, matching capnp 1.4.0.
      logical :: far_pad = .false.
      !> Byte offset of this segment in the message byte arena, or -1
      !> when the bytes are a view or a block that is not pooled.
      integer(int64) :: pool_at = -1_int64
      !> Zero when the pooled bytes are in arena_a or arena_b.
      !> A positive value is the overflow chunk that holds them.
      integer :: pool_chunk = 0
      !> Unpooled owned bytes. A parent assignment does not call the module
      !> assignment, so these bytes have to be an allocatable component.
      !> Intrinsic assignment then copies them. raw stays null for this case,
      !> and a C block is not shared with the source.
      integer(int8), allocatable :: loose(:)
   end type capnp_segment_t

   type :: capnp_message_t
      ! The descriptor table lives in one of two allocatable slots, so
      ! leaving scope releases it. Growth allocates the other slot once.
      ! table_slot selects the live slot. A pointer component would be
      ! pointer-assigned when a parent value is assigned, so the table is
      ! not a pointer. capnp_message_table associates a local pointer with
      ! the live slot. move_alloc is not used: on LFortran it can stop
      ! when the array move's own allocation fails.
      type(capnp_segment_t), allocatable :: slot_a(:), slot_b(:)
      integer :: table_slot = 0
      ! Owned segment bytes live in an allocatable arena, also released
      ! at scope exit. Once that arena exists, a later segment that needs
      ! new storage gets its own overflow chunk.
      integer(c_int64_t), allocatable :: arena_a(:), arena_b(:)
      integer :: arena_slot = 0
      integer(int64) :: arena_end = 0_int64
      integer(c_int64_t), allocatable :: overflow_1(:), overflow_2(:), &
                                         overflow_3(:), overflow_4(:), &
                                         overflow_5(:), overflow_6(:), &
                                         overflow_7(:), overflow_8(:)
      integer :: overflow_n = 0
      integer(int64) :: overflow_used = 0_int64
      integer :: nsegs = 0
      logical :: is_builder = .false.
      !> Reader guards; builders leave them untouched.
      integer(int64) :: traversal_words = CAPNP_DEFAULT_TRAVERSAL_WORDS
      integer(int64) :: traversal_limit = CAPNP_DEFAULT_TRAVERSAL_WORDS
      integer :: depth_limit = CAPNP_DEFAULT_DEPTH_LIMIT
      !> How later segments are sized. The first segment stays first_words.
      integer :: alloc_strategy = CAPNP_ALLOC_GROW_HEURISTICALLY
      !> Preferred later-segment size in words. Zero means "exactly the request"
      !> when the strategy is fixed size. Heuristic growth does not read this.
      integer(int64) :: segment_words = CAPNP_SUGGESTED_FIRST_SEGMENT_WORDS
      !> Next heuristic segment size in words. MallocMessageBuilder starts
      !> this at the first segment's size and adds each later segment's
      !> allocated size, so the series is 1024, 1024, 2048, 4096, ...
      integer(int64) :: next_words = CAPNP_SUGGESTED_FIRST_SEGMENT_WORDS
      !> Landing pads reserved immediately before an object, for a far
      !> pointer that has not been written yet. Word indexes, 0-based.
      integer, allocatable :: pad_seg(:)
      integer(int64), allocatable :: pad_word(:)
      integer :: npad = 0
   end type capnp_message_t

   ! Direct assignment uses this procedure. A parent assignment does not:
   ! gfortran, flang 18, flang 20, and LFortran 0.71 leave a component on
   ! the intrinsic path. The loose component and the overflow pages cover
   ! that path. This procedure covers a distinct dst = src, including a
   ! failed duplicate that must not free a C block the source still owns.
   ! gfortran 13 turns dst = dst into a shallow temporary, calls this
   ! procedure, then reads the allocatable components that procedure freed.
   ! The passed object is type(capnp_message_t), not class, so flang 18
   ! does not need a polymorphic type.
   interface assignment(=)
      module procedure capnp_message_assign
   end interface assignment(=)

   public :: assignment(=)

contains

   !> Start a builder message. Word 0 of segment 1 is reserved and zeroed for
   !> the root pointer. first_words bounds the first segment's capacity; a
   !> small value forces multi-segment messages (and thus far pointers) early.
   !> options selects the same first-segment size and the allocation strategy.
   !> An explicit first_words overrides the size in options. The default is
   !> still 1024 words and heuristic doubling of later segments.
   subroutine capnp_message_init_builder(msg, err, first_words, options)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_message_t), intent(inout) :: msg
      integer, intent(out) :: err
      integer(int64), intent(in), optional :: first_words
      type(capnp_builder_options_t), intent(in), optional :: options
      integer(int64) :: cap, preferred
      integer :: strategy, stat
      err = CAPNP_OK
      call capnp_message_free(msg)
      preferred = DEFAULT_FIRST_WORDS
      strategy = CAPNP_ALLOC_GROW_HEURISTICALLY
      if (present(options)) then
         if (options%first_segment_words < 0_int64 .or. &
             (options%allocation_strategy /= CAPNP_ALLOC_FIXED_SIZE .and. &
              options%allocation_strategy /= CAPNP_ALLOC_GROW_HEURISTICALLY)) then
            err = CAPNP_ERR_ARG
            return
         end if
         ! An explicit first_words replaces the size, so only the size that
         ! is actually used has to sit inside the segment cap. The 29-bit
         ! segment count stops at LAST_LEGAL_SEGMENT_WORDS. Compare with
         ! that count so 536870912 is rejected and 536870911 is kept.
         if (.not. present(first_words) .and. &
            options%first_segment_words > LAST_LEGAL_SEGMENT_WORDS) then
            err = CAPNP_ERR_ARG
            return
         end if
         preferred = options%first_segment_words
         strategy = options%allocation_strategy
      end if
      ! The historical keyword still means "at least one word".
      ! The same last legal count as the options path: 536870912 is
      ! rejected and 536870911 is kept.
      if (present(first_words)) then
         if (first_words > LAST_LEGAL_SEGMENT_WORDS) then
            err = CAPNP_ERR_ARG
            return
         end if
         preferred = max(0_int64, first_words)
      end if
      cap = preferred
      if (cap < 1_int64) cap = 1_int64
      if (cap > MAX_SEGMENT_WORDS) then
         err = CAPNP_ERR_ARG
         return
      end if
      msg%is_builder = .true.
      ! Builders match MallocMessageBuilder: no nesting cap. Readers keep
      ! the default of 64 unless the caller passes a reader option.
      msg%depth_limit = huge(0)
      msg%alloc_strategy = strategy
      msg%segment_words = preferred
      msg%next_words = cap
      call table_alloc(msg, 4, stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         call capnp_message_free(msg)
         return
      end if
      msg%nsegs = 1
      call capnp_message_table(msg, capnp__s1)
      call seg_reserve(capnp__s1(1), cap*CAPNP_WORD_BYTES, err, msg)
      if (err /= CAPNP_OK) then
         call capnp_message_free(msg)
         return
      end if
      call capnp_message_table(msg, capnp__s1)
      capnp__s1(1)%len = CAPNP_WORD_BYTES
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
      capnp__sb1(0:CAPNP_WORD_BYTES - 1) = 0_int8
   end subroutine capnp_message_init_builder

   !> Alias a caller buffer slice as a read-only segment (zero-copy). The
   !> buffer must stay allocated, unmoved, and targeted for the message's
   !> lifetime.
   subroutine capnp_segment_view(seg, buf, nbytes)
      type(capnp_segment_t), intent(inout) :: seg
      integer(int8), intent(in), pointer :: buf(:)
      integer(int64), intent(in) :: nbytes
      integer(int64) :: n, buf_n
      if (allocated(seg%loose)) deallocate (seg%loose)
      if (seg%owned .and. seg%pool_at < 0_int64 .and. seg%pool_chunk == 0 .and. c_associated(seg%raw)) &
         call capnp_bytes_free(seg%raw)
      seg%owned = .false.
      seg%pool_at = -1_int64
      seg%pool_chunk = 0
      seg%far_pad = .false.
      seg%raw = c_null_ptr
      seg%cap = 0_int64
      if (.not. associated(buf)) then
         seg%len = 0_int64
         return
      end if
      ! size without a kind is a default integer. The last legal first
      ! segment is 4294967288 bytes, which that kind stores as -8, so the
      ! address test has to use the same 64-bit length as cap and len.
      buf_n = size(buf, kind=int64)
      n = nbytes
      if (n < 0_int64) n = 0_int64
      if (n > buf_n) n = buf_n
      if (buf_n > 0_int64) seg%raw = c_loc(buf(lbound(buf, 1)))
      seg%cap = buf_n
      seg%len = n
   end subroutine capnp_segment_view


   subroutine capnp_message_table(msg, segs)
      type(capnp_message_t), intent(in), target :: msg
      type(capnp_segment_t), pointer, intent(out) :: segs(:)
      if (msg%table_slot == 1 .and. allocated(msg%slot_a)) then
         segs => msg%slot_a
      else if (msg%table_slot == 2 .and. allocated(msg%slot_b)) then
         segs => msg%slot_b
      else
         segs => null()
      end if
   end subroutine capnp_message_table

   subroutine capnp_message_assign(dst, src)
      type(capnp_message_t), intent(inout), target :: dst
      type(capnp_message_t), intent(in), target :: src
      type(capnp_message_t) :: tmp
      integer :: stat
      if (c_associated(c_loc(dst), c_loc(src))) return
      ! gfortran 13 passes a shallow temporary for dst = dst.
      if (dst%table_slot == 1 .and. src%table_slot == 1) then
         if (allocated(dst%slot_a) .and. allocated(src%slot_a)) then
            if (c_associated(c_loc(dst%slot_a), c_loc(src%slot_a))) return
         end if
      else if (dst%table_slot == 2 .and. src%table_slot == 2) then
         if (allocated(dst%slot_b) .and. allocated(src%slot_b)) then
            if (c_associated(c_loc(dst%slot_b), c_loc(src%slot_b))) return
         end if
      end if
      call message_duplicate(tmp, src, stat)
      if (stat /= 0) then
         call capnp_message_free(tmp)
         return
      end if
      call capnp_message_free(dst)
      call message_install(dst, tmp, stat)
      call capnp_message_free(tmp)
   end subroutine capnp_message_assign

   subroutine message_duplicate(dst, src, stat)
      type(capnp_message_t), intent(out) :: dst
      type(capnp_message_t), intent(in) :: src
      integer, intent(out) :: stat
      dst%nsegs = src%nsegs
      dst%is_builder = src%is_builder
      dst%traversal_words = src%traversal_words
      dst%traversal_limit = src%traversal_limit
      dst%depth_limit = src%depth_limit
      dst%alloc_strategy = src%alloc_strategy
      dst%segment_words = src%segment_words
      dst%next_words = src%next_words
      dst%npad = src%npad
      call copy_live_fields(dst, src, stat)
      if (stat /= 0) return
      ! The field copy still holds the source's unpooled C addresses.
      ! Null them before any later allocation or free of this duplicate.
      call null_shared_unpooled(dst)
      call copy_pads(dst, src, stat)
      if (stat /= 0) return
      call copy_arena(dst, src, stat)
      if (stat /= 0) return
      call duplicate_unpooled_bytes(dst, src, stat)
      if (stat /= 0) return
      call arena_rebind(dst)
   end subroutine message_duplicate

   subroutine copy_live_fields(dst, src, stat)
      type(capnp_message_t), intent(inout) :: dst
      type(capnp_message_t), intent(in) :: src
      integer, intent(out) :: stat
      type(capnp_segment_t), pointer :: ss(:)
      integer :: i, n
      stat = 0
      call capnp_message_table(src, ss)
      if (.not. associated(ss)) then
         dst%table_slot = 0
         return
      end if
      n = size(ss)
      if (src%table_slot == 2) then
         allocate (dst%slot_b(n), stat=stat)
         if (stat /= 0 .or. .not. allocated(dst%slot_b)) then
            stat = 1
            return
         end if
         do i = 1, n
            call capnp_message_table(src, ss)
            dst%slot_b(i)%raw = ss(i)%raw
            dst%slot_b(i)%cap = ss(i)%cap
            dst%slot_b(i)%len = ss(i)%len
            dst%slot_b(i)%owned = ss(i)%owned
            dst%slot_b(i)%far_pad = ss(i)%far_pad
            dst%slot_b(i)%pool_at = ss(i)%pool_at
            dst%slot_b(i)%pool_chunk = ss(i)%pool_chunk
         end do
         dst%table_slot = 2
      else
         allocate (dst%slot_a(n), stat=stat)
         if (stat /= 0 .or. .not. allocated(dst%slot_a)) then
            stat = 1
            return
         end if
         do i = 1, n
            call capnp_message_table(src, ss)
            dst%slot_a(i)%raw = ss(i)%raw
            dst%slot_a(i)%cap = ss(i)%cap
            dst%slot_a(i)%len = ss(i)%len
            dst%slot_a(i)%owned = ss(i)%owned
            dst%slot_a(i)%far_pad = ss(i)%far_pad
            dst%slot_a(i)%pool_at = ss(i)%pool_at
            dst%slot_a(i)%pool_chunk = ss(i)%pool_chunk
         end do
         dst%table_slot = 1
      end if
   end subroutine copy_live_fields

   subroutine null_shared_unpooled(msg)
      type(capnp_message_t), intent(inout) :: msg
      type(capnp_segment_t), pointer :: segs(:)
      integer :: i
      call capnp_message_table(msg, segs)
      if (.not. associated(segs)) return
      do i = 1, size(segs)
         call capnp_message_table(msg, segs)
         if (segs(i)%owned .and. segs(i)%pool_at < 0_int64) segs(i)%raw = c_null_ptr
      end do
   end subroutine null_shared_unpooled

   subroutine copy_pads(dst, src, stat)
      type(capnp_message_t), intent(inout) :: dst
      type(capnp_message_t), intent(in) :: src
      integer, intent(out) :: stat
      integer(int64) :: n64
      stat = 0
      if (allocated(src%pad_seg)) then
         n64 = size(src%pad_seg, kind=int64)
         if (n64 > 0_int64) then
            allocate (dst%pad_seg(n64), stat=stat)
            if (stat /= 0 .or. .not. allocated(dst%pad_seg)) then
               stat = 1
               return
            end if
            dst%pad_seg = src%pad_seg
         end if
      end if
      if (allocated(src%pad_word)) then
         n64 = size(src%pad_word, kind=int64)
         if (n64 > 0_int64) then
            allocate (dst%pad_word(n64), stat=stat)
            if (stat /= 0 .or. .not. allocated(dst%pad_word)) then
               stat = 1
               return
            end if
            dst%pad_word = src%pad_word
         end if
      end if
   end subroutine copy_pads

   subroutine copy_arena(dst, src, stat)
      type(capnp_message_t), intent(inout) :: dst
      type(capnp_message_t), intent(in) :: src
      integer, intent(out) :: stat
      integer(int64) :: n64
      stat = 0
      dst%arena_slot = src%arena_slot
      dst%arena_end = src%arena_end
      if (allocated(src%arena_a)) then
         n64 = size(src%arena_a, kind=int64)
         if (n64 > 0_int64) then
            allocate (dst%arena_a(n64), stat=stat)
            if (stat /= 0 .or. .not. allocated(dst%arena_a)) then
               stat = 1
               return
            end if
            dst%arena_a = src%arena_a
         end if
      end if
      if (allocated(src%arena_b)) then
         n64 = size(src%arena_b, kind=int64)
         if (n64 > 0_int64) then
            allocate (dst%arena_b(n64), stat=stat)
            if (stat /= 0 .or. .not. allocated(dst%arena_b)) then
               stat = 1
               return
            end if
            dst%arena_b = src%arena_b
         end if
      end if
      call overflow_copy(dst, src, stat)
   end subroutine copy_arena

   subroutine duplicate_unpooled_bytes(dst, src, stat)
      type(capnp_message_t), intent(inout) :: dst
      type(capnp_message_t), intent(in) :: src
      integer, intent(out) :: stat
      type(capnp_segment_t), pointer :: ds(:), ss(:)
      type(c_ptr) :: grown
      integer(int8), pointer :: blk(:), old(:)
      integer(int64) :: extent(1), cap, ncopy, k
      integer :: i, n
      stat = 0
      call capnp_message_table(dst, ds)
      call capnp_message_table(src, ss)
      if (.not. associated(ds) .or. .not. associated(ss)) return
      n = size(ds)
      if (size(ss) < n) n = size(ss)
      do i = 1, n
         call capnp_message_table(src, ss)
         if (.not. ss(i)%owned) cycle
         if (ss(i)%pool_at >= 0_int64 .or. ss(i)%pool_chunk > 0) cycle
         cap = ss(i)%cap
         if (cap < 1_int64) cycle
         if (.not. allocated(ss(i)%loose) .and. .not. c_associated(ss(i)%raw)) cycle
         ! cap is the byte count the duplicate requests. A preload can
         ! reject this exact size. The destination raw was already cleared,
         ! so a failure here does not free the source block.
         call capnp_message_table(dst, ds)
         if (allocated(ds(i)%loose)) deallocate (ds(i)%loose)
         call capnp_message_table(dst, ds)
         allocate (ds(i)%loose(0:cap - 1), stat=stat)
         if (stat /= 0) return
         call capnp_message_table(dst, ds)
         if (.not. allocated(ds(i)%loose)) then
            stat = 1
            return
         end if
         ncopy = 0_int64
         call capnp_message_table(src, ss)
         if (allocated(ss(i)%loose)) then
            ncopy = size(ss(i)%loose, kind=int64)
         else if (c_associated(ss(i)%raw)) then
            ncopy = cap
         end if
         if (ncopy > cap) ncopy = cap
         if (ncopy > 0_int64 .and. allocated(ss(i)%loose)) then
            do k = 0_int64, ncopy - 1_int64
               ds(i)%loose(k) = ss(i)%loose(k)
            end do
         else if (ncopy > 0_int64 .and. c_associated(ss(i)%raw)) then
            extent(1) = cap
            call c_f_pointer(ss(i)%raw, old, extent)
            do k = 1_int64, ncopy
               ds(i)%loose(k - 1_int64) = old(k)
            end do
         end if
         call capnp_message_table(dst, ds)
         ds(i)%raw = c_null_ptr
         ds(i)%pool_chunk = 0
      end do
   end subroutine duplicate_unpooled_bytes

   subroutine message_install(dst, src, stat)
      type(capnp_message_t), intent(inout) :: dst
      type(capnp_message_t), intent(in) :: src
      integer, intent(out) :: stat
      integer(int64) :: n64
      stat = 0
      dst%nsegs = src%nsegs
      dst%is_builder = src%is_builder
      dst%traversal_words = src%traversal_words
      dst%traversal_limit = src%traversal_limit
      dst%depth_limit = src%depth_limit
      dst%alloc_strategy = src%alloc_strategy
      dst%segment_words = src%segment_words
      dst%next_words = src%next_words
      dst%npad = src%npad
      dst%arena_slot = src%arena_slot
      dst%arena_end = src%arena_end
      dst%table_slot = src%table_slot
      if (allocated(src%slot_a)) then
         n64 = size(src%slot_a, kind=int64)
         allocate (dst%slot_a(n64), stat=stat)
         if (stat /= 0 .or. .not. allocated(dst%slot_a)) then
            stat = 1
            return
         end if
         dst%slot_a = src%slot_a
      end if
      if (allocated(src%slot_b)) then
         n64 = size(src%slot_b, kind=int64)
         allocate (dst%slot_b(n64), stat=stat)
         if (stat /= 0 .or. .not. allocated(dst%slot_b)) then
            stat = 1
            return
         end if
         dst%slot_b = src%slot_b
      end if
      if (allocated(src%arena_a)) then
         n64 = size(src%arena_a, kind=int64)
         if (n64 > 0_int64) then
            allocate (dst%arena_a(n64), stat=stat)
            if (stat /= 0 .or. .not. allocated(dst%arena_a)) then
               stat = 1
               return
            end if
            dst%arena_a = src%arena_a
         end if
      end if
      if (allocated(src%arena_b)) then
         n64 = size(src%arena_b, kind=int64)
         if (n64 > 0_int64) then
            allocate (dst%arena_b(n64), stat=stat)
            if (stat /= 0 .or. .not. allocated(dst%arena_b)) then
               stat = 1
               return
            end if
            dst%arena_b = src%arena_b
         end if
      end if
      call overflow_copy(dst, src, stat)
      if (stat /= 0) return
      if (allocated(src%pad_seg)) then
         n64 = size(src%pad_seg, kind=int64)
         if (n64 > 0_int64) then
            allocate (dst%pad_seg(n64), stat=stat)
            if (stat /= 0 .or. .not. allocated(dst%pad_seg)) then
               stat = 1
               return
            end if
            dst%pad_seg = src%pad_seg
         end if
      end if
      if (allocated(src%pad_word)) then
         n64 = size(src%pad_word, kind=int64)
         if (n64 > 0_int64) then
            allocate (dst%pad_word(n64), stat=stat)
            if (stat /= 0 .or. .not. allocated(dst%pad_word)) then
               stat = 1
               return
            end if
            dst%pad_word = src%pad_word
         end if
      end if
      call arena_rebind(dst)
   end subroutine message_install

   subroutine capnp_message_free(msg)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_message_t), intent(inout) :: msg
      integer :: i
      call capnp_message_table(msg, capnp__s1)
      if (associated(capnp__s1)) then
         call capnp_message_table(msg, capnp__s1)
         do i = 1, size(capnp__s1)
            call capnp_message_table(msg, capnp__s1)
            if (allocated(capnp__s1(i)%loose)) deallocate (capnp__s1(i)%loose)
            call capnp_message_table(msg, capnp__s1)
            if (capnp__s1(i)%owned .and. capnp__s1(i)%pool_at < 0_int64 .and. &
                capnp__s1(i)%pool_chunk == 0 .and. c_associated(capnp__s1(i)%raw)) then
               call capnp_message_table(msg, capnp__s1)
               call capnp_bytes_free(capnp__s1(i)%raw)
            end if
            call capnp_message_table(msg, capnp__s1)
            capnp__s1(i)%raw = c_null_ptr
            call capnp_message_table(msg, capnp__s1)
            capnp__s1(i)%cap = 0_int64
            call capnp_message_table(msg, capnp__s1)
            capnp__s1(i)%pool_at = -1_int64
            call capnp_message_table(msg, capnp__s1)
            capnp__s1(i)%pool_chunk = 0
         end do
      end if
      call table_drop(msg)
      call arena_drop(msg)
      msg%nsegs = 0
      msg%is_builder = .false.
      msg%traversal_words = CAPNP_DEFAULT_TRAVERSAL_WORDS
      msg%traversal_limit = CAPNP_DEFAULT_TRAVERSAL_WORDS
      msg%depth_limit = CAPNP_DEFAULT_DEPTH_LIMIT
      msg%alloc_strategy = CAPNP_ALLOC_GROW_HEURISTICALLY
      msg%segment_words = DEFAULT_FIRST_WORDS
      msg%next_words = DEFAULT_FIRST_WORDS
      if (allocated(msg%pad_seg)) deallocate (msg%pad_seg)
      if (allocated(msg%pad_word)) deallocate (msg%pad_word)
      msg%npad = 0
   end subroutine capnp_message_free

   !> Allocate nwords zeroed words. Without from_seg, tries the last
   !> segment and otherwise appends one. With from_seg, follows
   !> MallocMessageBuilder: the pointer's own segment first (a near
   !> pointer), then the latest segment with a landing-pad word in front
   !> of the object, then a new segment whose first word is that pad.
   !> Returns the segment index and byte offset of the object.
   subroutine capnp_arena_alloc(msg, nwords, seg_idx, byte_off, err, from_seg)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:), capnp__sb2(:)
      type(capnp_message_t), intent(inout) :: msg
      integer(int64), intent(in) :: nwords
      integer, intent(out) :: seg_idx
      integer(int64), intent(out) :: byte_off
      integer, intent(out) :: err
      integer, intent(in), optional :: from_seg
      integer(int64) :: need, cap
      logical :: force_new
      err = CAPNP_OK
      seg_idx = 0
      byte_off = 0_int64
      force_new = .false.
      if (.not. msg%is_builder .or. nwords < 0_int64 .or. nwords > MAX_SEGMENT_WORDS) then
         err = CAPNP_ERR_ARG
         return
      end if
      need = nwords*CAPNP_WORD_BYTES
      if (present(from_seg)) then
         if (from_seg < 1 .or. from_seg > msg%nsegs) then
            err = CAPNP_ERR_SEGMENT
            return
         end if
         call capnp_message_table(msg, capnp__s1)
         if (seg_try(capnp__s1(from_seg), nwords, byte_off)) then
            seg_idx = from_seg
            return
         end if
         ! The object did not fit beside the pointer. The next try is one
         ! extra word so the landing pad can sit immediately in front.
         if (nwords < MAX_SEGMENT_WORDS .and. msg%nsegs >= 1) then
            call capnp_message_table(msg, capnp__s1)
            if (seg_try(capnp__s1(msg%nsegs), nwords + 1_int64, byte_off)) then
               seg_idx = msg%nsegs
               call note_pad(msg, seg_idx, byte_off/CAPNP_WORD_BYTES, err)
               if (err /= CAPNP_OK) then
                  call capnp_message_table(msg, capnp__s1)
                  capnp__s1(seg_idx)%len = byte_off
                  return
               end if
               byte_off = byte_off + CAPNP_WORD_BYTES
               return
            end if
         end if
         force_new = .true.
      end if
      if (.not. force_new) then
         call capnp_message_table(msg, capnp__s1)
         associate (last => capnp__s1(msg%nsegs))
            call capnp_seg_view(last, capnp__sb1, msg)
            if (last%len + need <= size(capnp__sb1, kind=int64)) then
               byte_off = last%len
               call capnp_seg_view(last, capnp__sb1, msg)
               if (need > 0_int64) capnp__sb1(last%len:last%len + need - 1) = 0_int8
               last%len = last%len + need
               seg_idx = msg%nsegs
               return
            end if
         end associate
      end if
      ! The new segment leads with the far-pointer landing pad, then the
      ! object. The segment is sized for both, as capnp 1.4.0 does.
      if (nwords < MAX_SEGMENT_WORDS) then
         cap = next_segment_bytes(msg, need + CAPNP_WORD_BYTES)
      else
         cap = next_segment_bytes(msg, need)
      end if
      call msg_append_segment(msg, cap, err)
      if (err /= CAPNP_OK) return
      if (msg%alloc_strategy /= CAPNP_ALLOC_FIXED_SIZE) then
         call bump_next_words(msg, cap/CAPNP_WORD_BYTES)
      end if
      seg_idx = msg%nsegs
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(seg_idx), capnp__sb2, msg)
      if (nwords < MAX_SEGMENT_WORDS .and. &
          size(capnp__sb2, kind=int64) >= need + CAPNP_WORD_BYTES) then
         byte_off = CAPNP_WORD_BYTES
         call capnp_message_table(msg, capnp__s1)
         call capnp_seg_view(capnp__s1(seg_idx), capnp__sb2, msg)
         capnp__sb2(0:need + CAPNP_WORD_BYTES - 1) = 0_int8
         call capnp_message_table(msg, capnp__s1)
         capnp__s1(seg_idx)%len = need + CAPNP_WORD_BYTES
         call capnp_message_table(msg, capnp__s1)
         capnp__s1(seg_idx)%far_pad = .true.
      else
         byte_off = 0_int64
         call capnp_message_table(msg, capnp__s1)
         call capnp_seg_view(capnp__s1(seg_idx), capnp__sb2, msg)
         capnp__sb2(0:need - 1) = 0_int8
         call capnp_message_table(msg, capnp__s1)
         capnp__s1(seg_idx)%len = need
      end if
   end subroutine capnp_arena_alloc

   !> Allocate nwords zeroed words inside a specific segment, growing it when
   !> needed. Used for far-pointer landing pads, which must live in the
   !> segment of the object they describe.
   subroutine capnp_arena_alloc_in(msg, seg_idx, nwords, byte_off, err)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_message_t), intent(inout) :: msg
      integer, intent(in) :: seg_idx
      integer(int64), intent(in) :: nwords
      integer(int64), intent(out) :: byte_off
      integer, intent(out) :: err
      integer(int64) :: need, used
      err = CAPNP_OK
      byte_off = 0_int64
      if (.not. msg%is_builder .or. seg_idx < 1 .or. seg_idx > msg%nsegs) then
         err = CAPNP_ERR_ARG
         return
      end if
      ! message.c++ refuses a segment above MAX_SEGMENT_WORDS before it
      ! allocates. A negative count is not a size.
      if (nwords < 0_int64) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (nwords > MAX_SEGMENT_WORDS) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      call capnp_message_table(msg, capnp__s1)
      associate (seg => capnp__s1(seg_idx))
         used = (max(seg%len, 0_int64) + CAPNP_WORD_BYTES - 1_int64)/CAPNP_WORD_BYTES
         if (used > MAX_SEGMENT_WORDS - nwords) then
            err = CAPNP_ERR_ALLOC
            return
         end if
         need = nwords*CAPNP_WORD_BYTES
         call capnp_seg_view(seg, capnp__sb1, msg)
         if (seg%len + need > size(capnp__sb1, kind=int64)) then
            if (msg%alloc_strategy == CAPNP_ALLOC_FIXED_SIZE) then
               call seg_reserve(seg, seg%len + need, err, msg)
            else
               call capnp_seg_view(seg, capnp__sb1, msg)
               call seg_reserve(seg, capnp_grown_segment_bytes( &
                  size(capnp__sb1, kind=int64), seg%len + need), err, msg)
            end if
            if (err /= CAPNP_OK) return
         end if
         call capnp_seg_view(seg, capnp__sb1, msg)
         if (need > 0_int64 .and. seg%len + need > size(capnp__sb1, kind=int64)) then
            err = CAPNP_ERR_ALLOC
            return
         end if
         byte_off = seg%len
         if (need > 0_int64) then
            call capnp_seg_view(seg, capnp__sb1, msg)
            capnp__sb1(seg%len:seg%len + need - 1) = 0_int8
            seg%len = seg%len + need
         end if
      end associate
   end subroutine capnp_arena_alloc_in

   subroutine msg_append_segment(msg, cap_bytes, err)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_message_t), intent(inout) :: msg
      integer(int64), intent(in) :: cap_bytes
      integer, intent(out) :: err
      integer :: stat
      err = CAPNP_OK
      call capnp_message_table(msg, capnp__s1)
      if (msg%nsegs == size(capnp__s1)) then
         call table_grow(msg, stat)
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            return
         end if
      end if
      msg%nsegs = msg%nsegs + 1
      call capnp_message_table(msg, capnp__s1)
      call seg_reserve(capnp__s1(msg%nsegs), cap_bytes, err, msg)
      if (err /= CAPNP_OK) msg%nsegs = msg%nsegs - 1
   end subroutine msg_append_segment

   !> Bytes for a segment that does not fit in the previous one.
   !> Fixed size repeats the preferred first-segment size (C++ 1.4.0),
   !> or the request when that preferred size is zero or too small.
   !> Heuristic growth keeps the historical default: at least twice the
   !> previous capacity, and at least the request, and never past the
   !> segment cap. The doubling is done in capnp_grown_segment_bytes so a
   !> large previous segment cannot overflow the signed size.
   pure function next_segment_bytes(msg, need) result(cap)
      type(capnp_message_t), intent(in) :: msg
      integer(int64), intent(in) :: need
      integer(int64) :: cap, preferred
      if (msg%alloc_strategy == CAPNP_ALLOC_FIXED_SIZE) then
         preferred = msg%segment_words
         if (preferred < 0_int64) preferred = 0_int64
         if (preferred > MAX_SEGMENT_WORDS) preferred = MAX_SEGMENT_WORDS
         cap = max(need, preferred*CAPNP_WORD_BYTES)
         if (cap > MAX_SEGMENT_WORDS*CAPNP_WORD_BYTES) cap = MAX_SEGMENT_WORDS*CAPNP_WORD_BYTES
      else
         cap = heuristic_segment_bytes(msg%next_words, need)
      end if
   end function next_segment_bytes

   !> Bytes for the next heuristic segment. preferred_words is the running
   !> nextSize; need is the request in bytes. The allocated size is the
   !> larger of the two, and it never passes the segment cap.
   pure function heuristic_segment_bytes(preferred_words, need) result(cap)
      integer(int64), intent(in) :: preferred_words, need
      integer(int64) :: cap, words, req
      words = preferred_words
      if (words < 0_int64) words = 0_int64
      if (words > MAX_SEGMENT_WORDS) words = MAX_SEGMENT_WORDS
      if (need > 0_int64) then
         req = (need + CAPNP_WORD_BYTES - 1_int64)/CAPNP_WORD_BYTES
      else
         req = 0_int64
      end if
      if (req > words) words = req
      if (words > MAX_SEGMENT_WORDS) words = MAX_SEGMENT_WORDS
      if (words < 1_int64) words = 1_int64
      cap = words*CAPNP_WORD_BYTES
   end function heuristic_segment_bytes

   !> nextSize += allocated, saturating at the segment cap. This is the
   !> step MallocMessageBuilder takes after every segment except the first.
   subroutine bump_next_words(msg, allocated_words)
      type(capnp_message_t), intent(inout) :: msg
      integer(int64), intent(in) :: allocated_words
      integer(int64) :: add
      add = allocated_words
      if (add < 0_int64) add = 0_int64
      if (msg%next_words < 0_int64) msg%next_words = 0_int64
      if (add >= MAX_SEGMENT_WORDS .or. msg%next_words > MAX_SEGMENT_WORDS - add) then
         msg%next_words = MAX_SEGMENT_WORDS
      else
         msg%next_words = msg%next_words + add
      end if
   end subroutine bump_next_words

   !> Next heuristic segment size in bytes. prev_bytes is the previous
   !> capacity and need is the request. The result is at least need when
   !> need fits in a segment, and it never exceeds the segment cap. The
   !> doubling is skipped when prev_bytes is already more than half the
   !> cap, which is the overflow case for a signed 64-bit size.
   pure function capnp_grown_segment_bytes(prev_bytes, need) result(cap)
      integer(int64), intent(in) :: prev_bytes, need
      integer(int64) :: cap, doubled, max_bytes, prev
      max_bytes = MAX_SEGMENT_WORDS*CAPNP_WORD_BYTES
      prev = prev_bytes
      if (prev < 0_int64) prev = 0_int64
      if (prev > max_bytes/2_int64) then
         doubled = max_bytes
      else
         doubled = prev*2_int64
      end if
      if (need > doubled) then
         cap = need
      else
         cap = doubled
      end if
      if (cap > max_bytes) cap = max_bytes
   end function capnp_grown_segment_bytes

   !> Grow (or create) a segment's storage to at least cap_bytes, preserving
   !> contents. Indices stay valid: offsets are array indices, not addresses.
   !> Growing a view copies it into owned storage first. A failed allocate
   !> leaves the previous storage in place and returns CAPNP_ERR_ALLOC.
   subroutine seg_reserve(seg, cap_bytes, err, msg)
      type(capnp_segment_t), intent(inout), target :: seg
      integer(int64), intent(in) :: cap_bytes
      integer, intent(out) :: err
      type(capnp_message_t), intent(inout), optional :: msg
      if (present(msg)) then
         call arena_reserve(msg, seg, cap_bytes, err)
      else
         call seg_set_storage(seg, cap_bytes, err)
      end if
   end subroutine seg_reserve

   subroutine capnp_seg_reserve(seg, cap_bytes, err, msg)
      type(capnp_segment_t), intent(inout), target :: seg
      integer(int64), intent(in) :: cap_bytes
      integer, intent(out) :: err
      type(capnp_message_t), intent(inout), optional :: msg
      if (present(msg)) then
         call seg_reserve(seg, cap_bytes, err, msg)
      else
         call seg_set_storage(seg, cap_bytes, err)
      end if
   end subroutine capnp_seg_reserve

   !> Take nwords from the unused tail of seg. A zero-word request
   !> succeeds without moving the tail, including when the segment is full.
   function seg_try(seg, nwords, byte_off) result(ok)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_segment_t), intent(inout) :: seg
      integer(int64), intent(in) :: nwords
      integer(int64), intent(out) :: byte_off
      logical :: ok
      integer(int64) :: need, cap
      ok = .false.
      byte_off = 0_int64
      call capnp_seg_view(seg, capnp__sb1)
      if (.not. associated(capnp__sb1) .or. nwords < 0_int64) return
      need = nwords*CAPNP_WORD_BYTES
      call capnp_seg_view(seg, capnp__sb1)
      cap = size(capnp__sb1, kind=int64)
      if (seg%len < 0_int64 .or. seg%len > cap) return
      if (need > cap - seg%len) return
      byte_off = seg%len
      call capnp_seg_view(seg, capnp__sb1)
      if (need > 0_int64) capnp__sb1(seg%len:seg%len + need - 1) = 0_int8
      seg%len = seg%len + need
      ok = .true.
   end function seg_try

   subroutine note_pad(msg, seg, word, err)
      type(capnp_message_t), intent(inout) :: msg
      integer, intent(in) :: seg
      integer(int64), intent(in) :: word
      integer, intent(out) :: err
      integer, allocatable :: snew(:)
      integer(int64), allocatable :: wnew(:)
      integer :: n, stat
      err = CAPNP_OK
      if (.not. allocated(msg%pad_seg)) then
         allocate (msg%pad_seg(8), msg%pad_word(8), stat=stat)
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            return
         end if
         msg%npad = 0
      else if (msg%npad >= size(msg%pad_seg)) then
         n = size(msg%pad_seg)*2
         allocate (snew(n), wnew(n), stat=stat)
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            return
         end if
         snew(1:msg%npad) = msg%pad_seg(1:msg%npad)
         wnew(1:msg%npad) = msg%pad_word(1:msg%npad)
         call move_alloc(snew, msg%pad_seg)
         call move_alloc(wnew, msg%pad_word)
      end if
      msg%npad = msg%npad + 1
      msg%pad_seg(msg%npad) = seg
      msg%pad_word(msg%npad) = word
   end subroutine note_pad

   !> Claim a landing pad recorded in front of an object. found is false
   !> when no such pad is waiting.
   function capnp_arena_take_pad(msg, seg, word, pad_off) result(found)
      type(capnp_message_t), intent(inout) :: msg
      integer, intent(in) :: seg
      integer(int64), intent(in) :: word
      integer(int64), intent(out) :: pad_off
      logical :: found
      integer :: i
      found = .false.
      pad_off = 0_int64
      if (word < 0_int64 .or. msg%npad < 1) return
      do i = 1, msg%npad
         if (msg%pad_seg(i) == seg .and. msg%pad_word(i) == word) then
            pad_off = word*CAPNP_WORD_BYTES
            msg%pad_seg(i) = msg%pad_seg(msg%npad)
            msg%pad_word(i) = msg%pad_word(msg%npad)
            msg%npad = msg%npad - 1
            found = .true.
            return
         end if
      end do
   end function capnp_arena_take_pad

   !> Sum of segment lengths. Saturates at huge(int64) if the sum overflows.
   pure function capnp_seg_len(msg, seg) result(n)
      type(capnp_message_t), intent(in) :: msg
      integer, intent(in) :: seg
      integer(int64) :: n
      n = 0_int64
      if (seg < 1) return
      if (msg%table_slot == 1) then
         if (.not. allocated(msg%slot_a)) return
         if (seg > size(msg%slot_a)) return
         n = msg%slot_a(seg)%len
      else if (msg%table_slot == 2) then
         if (.not. allocated(msg%slot_b)) return
         if (seg > size(msg%slot_b)) return
         n = msg%slot_b(seg)%len
      end if
   end function capnp_seg_len

   pure function capnp_message_nbytes(msg) result(n)
      type(capnp_message_t), intent(in) :: msg
      integer(int64) :: n, piece
      integer :: i
      n = 0_int64
      if (msg%nsegs < 1) return
      do i = 1, msg%nsegs
         piece = capnp_seg_len(msg, i)
         if (piece <= 0_int64) cycle
         if (n > huge(n) - piece) then
            n = huge(n)
            return
         end if
         n = n + piece
      end do
   end function capnp_message_nbytes

   !> True when n is a count that can be stored. A real element is at least
   !> one byte, so a count past the message size is zero-size amplification.
   pure function capnp_host_count_ok(n, nbytes) result(ok)
      integer(int64), intent(in) :: n, nbytes
      logical :: ok
      ok = n >= 0_int64 .and. nbytes >= 0_int64 .and. n <= nbytes
   end function capnp_host_count_ok


   !> 0-based view of a segment's bytes. The result is disassociated when the
   !> segment has no storage. The lower bound is 0.
   function capnp_seg_bytes(seg, msg) result(bytes)
      type(capnp_segment_t), intent(in) :: seg
      type(capnp_message_t), intent(in), optional :: msg
      integer(int8), pointer :: bytes(:)
      call capnp_seg_view(seg, bytes, msg)
   end function capnp_seg_bytes

   !> Associate bytes with the segment's 0-based storage. bytes is
   !> disassociated when the segment has no storage.
   subroutine capnp_seg_view(seg, bytes, msg)
      type(capnp_segment_t), intent(in), target :: seg
      integer(int8), pointer, intent(out) :: bytes(:)
      type(capnp_message_t), intent(in), optional, target :: msg
      integer(int8), pointer :: one(:)
      integer(int64) :: extent(1)
      type(c_ptr) :: raw, base
      integer(int64) :: nbytes
      bytes => null()
      if (seg%owned .and. seg%pool_at < 0_int64 .and. allocated(seg%loose)) then
         if (size(seg%loose, kind=int64) >= 1_int64) bytes(0_int64:) => seg%loose
         return
      end if
      raw = seg%raw
      ! A copied message owns a new arena. The descriptor still holds the
      ! source address. Pooled bytes are addressed from this message.
      if (present(msg)) then
         if (seg%owned .and. seg%pool_at >= 0_int64) then
            call pooled_base(msg, seg%pool_chunk, base, nbytes)
            raw = c_null_ptr
            if (c_associated(base) .and. seg%pool_at < nbytes) &
               call raw_from(base, seg%pool_at, raw)
         else if (seg%owned .and. seg%pool_chunk > 0) then
            call pooled_base(msg, seg%pool_chunk, base, nbytes)
            raw = base
         end if
      end if
      if (.not. c_associated(raw)) return
      if (seg%cap < 1_int64) return
      ! The byte count can exceed the default integer, so the shape stays int64.
      extent(1) = seg%cap
      call c_f_pointer(raw, one, extent)
      bytes(0_int64:seg%cap - 1_int64) => one
   end subroutine capnp_seg_view

   !> Give a segment at least cap_bytes.
   !> Owned storage moves into loose.
   !> A view is copied into that owned storage.
   !> Failure leaves the previous storage in place.
   !> The new bytes are not cleared.
   subroutine seg_set_storage(seg, cap_bytes, err)
      type(capnp_segment_t), intent(inout), target :: seg
      integer(int64), intent(in) :: cap_bytes
      integer, intent(out) :: err
      type(capnp_segment_t), target :: held
      type(c_ptr) :: old_raw
      integer(int8), pointer :: src(:)
      integer(int64) :: extent(1), ncopy, k, old_cap
      integer :: stat
      logical :: free_old
      err = CAPNP_OK
      if (cap_bytes < 1_int64) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (cap_bytes > huge(0_int64)) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      if (seg%owned .and. allocated(seg%loose) .and. seg%cap >= cap_bytes .and. &
          .not. c_associated(seg%raw)) return
      if (seg%owned .and. seg%pool_at < 0_int64 .and. c_associated(seg%raw) .and. &
          seg%cap >= cap_bytes) return
      if (.not. seg%owned .and. c_associated(seg%raw) .and. seg%cap >= cap_bytes .and. &
          .not. allocated(seg%loose)) return
      allocate (held%loose(0:cap_bytes - 1), stat=stat)
      if (stat /= 0 .or. .not. allocated(held%loose)) then
         if (allocated(held%loose)) deallocate (held%loose)
         err = CAPNP_ERR_ALLOC
         return
      end if
      ncopy = 0_int64
      if (allocated(seg%loose)) then
         ncopy = size(seg%loose, kind=int64)
      else if (c_associated(seg%raw)) then
         if (seg%owned) then
            ncopy = seg%cap
         else
            ncopy = seg%len
         end if
      end if
      if (ncopy < 0_int64) ncopy = 0_int64
      if (ncopy > cap_bytes) ncopy = cap_bytes
      if (ncopy > 0_int64 .and. allocated(seg%loose)) then
         do k = 0_int64, ncopy - 1_int64
            held%loose(k) = seg%loose(k)
         end do
      else if (ncopy > 0_int64 .and. c_associated(seg%raw)) then
         old_cap = seg%cap
         if (old_cap < ncopy) old_cap = ncopy
         extent(1) = old_cap
         call c_f_pointer(seg%raw, src, extent)
         do k = 1_int64, ncopy
            held%loose(k - 1_int64) = src(k)
         end do
      end if
      free_old = seg%owned .and. seg%pool_at < 0_int64 .and. seg%pool_chunk == 0 .and. c_associated(seg%raw)
      old_raw = seg%raw
      held%raw = c_null_ptr
      held%len = seg%len
      held%far_pad = seg%far_pad
      if (allocated(seg%loose)) deallocate (seg%loose)
      call desc_move(seg, held)
      seg%raw = c_null_ptr
      seg%owned = .true.
      seg%pool_at = -1_int64
      seg%pool_chunk = 0
      seg%cap = cap_bytes
      if (free_old) call capnp_bytes_free(old_raw)
   end subroutine seg_set_storage


   pure function round_words(nbytes) result(n)
      integer(int64), intent(in) :: nbytes
      integer(int64) :: n
      if (nbytes <= 0_int64) then
         n = 0_int64
      else
         n = (nbytes + 7_int64)/8_int64
      end if
   end function round_words

   subroutine table_bind(msg)
      type(capnp_message_t), intent(inout) :: msg
      if (msg%table_slot < 0) msg%table_slot = 0
   end subroutine table_bind

   subroutine table_drop(msg)
      type(capnp_message_t), intent(inout) :: msg
      if (allocated(msg%slot_a)) deallocate (msg%slot_a)
      if (allocated(msg%slot_b)) deallocate (msg%slot_b)
      msg%table_slot = 0
   end subroutine table_drop

   subroutine table_alloc(msg, n, stat)
      type(capnp_message_t), intent(inout) :: msg
      integer, intent(in) :: n
      integer, intent(out) :: stat
      call table_drop(msg)
      allocate (msg%slot_a(n), stat=stat)
      if (stat /= 0 .or. .not. allocated(msg%slot_a)) then
         if (allocated(msg%slot_a)) deallocate (msg%slot_a)
         if (stat == 0) stat = 1
         msg%table_slot = 0
         return
      end if
      msg%table_slot = 1
      call table_bind(msg)
   end subroutine table_alloc

   ! The descriptor bits swap, so an allocatable loose array stays where it is.
   ! The source receives the destination's unallocated descriptor, so dropping
   ! the old table does not free that array.
   subroutine desc_move(dst, src)
      type(capnp_segment_t), intent(inout), target :: dst, src
      call capnp_desc_move(c_loc(dst), c_loc(src), int(storage_size(src)/8, c_int64_t))
   end subroutine desc_move

   subroutine table_grow(msg, stat)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_message_t), intent(inout) :: msg
      integer, intent(out) :: stat
      integer :: i, nseg, nnew
      stat = 0
      call capnp_message_table(msg, capnp__s1)
      if (.not. associated(capnp__s1)) then
         stat = 1
         return
      end if
      call capnp_message_table(msg, capnp__s1)
      nseg = size(capnp__s1)
      nnew = 2*nseg
      if (msg%table_slot == 1) then
         if (allocated(msg%slot_b)) deallocate (msg%slot_b)
         allocate (msg%slot_b(nnew), stat=stat)
         if (stat /= 0 .or. .not. allocated(msg%slot_b)) then
            if (allocated(msg%slot_b)) deallocate (msg%slot_b)
            if (stat == 0) stat = 1
            return
         end if
         do i = 1, msg%nsegs
            call capnp_message_table(msg, capnp__s1)
            call desc_move(msg%slot_b(i), capnp__s1(i))
         end do
         msg%table_slot = 2
         call table_bind(msg)
         if (allocated(msg%slot_a)) deallocate (msg%slot_a)
      else
         if (allocated(msg%slot_a)) deallocate (msg%slot_a)
         allocate (msg%slot_a(nnew), stat=stat)
         if (stat /= 0 .or. .not. allocated(msg%slot_a)) then
            if (allocated(msg%slot_a)) deallocate (msg%slot_a)
            if (stat == 0) stat = 1
            return
         end if
         do i = 1, msg%nsegs
            call capnp_message_table(msg, capnp__s1)
            call desc_move(msg%slot_a(i), capnp__s1(i))
         end do
         msg%table_slot = 1
         call table_bind(msg)
         if (allocated(msg%slot_b)) deallocate (msg%slot_b)
      end if
   end subroutine table_grow

   subroutine overflow_drop(msg)
      type(capnp_message_t), intent(inout) :: msg
      if (allocated(msg%overflow_1)) deallocate (msg%overflow_1)
      if (allocated(msg%overflow_2)) deallocate (msg%overflow_2)
      if (allocated(msg%overflow_3)) deallocate (msg%overflow_3)
      if (allocated(msg%overflow_4)) deallocate (msg%overflow_4)
      if (allocated(msg%overflow_5)) deallocate (msg%overflow_5)
      if (allocated(msg%overflow_6)) deallocate (msg%overflow_6)
      if (allocated(msg%overflow_7)) deallocate (msg%overflow_7)
      if (allocated(msg%overflow_8)) deallocate (msg%overflow_8)
      msg%overflow_n = 0
      msg%overflow_used = 0_int64
   end subroutine overflow_drop

   subroutine arena_drop(msg)
      type(capnp_message_t), intent(inout) :: msg
      if (allocated(msg%arena_a)) deallocate (msg%arena_a)
      if (allocated(msg%arena_b)) deallocate (msg%arena_b)
      call overflow_drop(msg)
      msg%arena_slot = 0
      msg%arena_end = 0_int64
   end subroutine arena_drop

   subroutine overflow_bank(msg, bank, base, nbytes)
      type(capnp_message_t), intent(in) :: msg
      integer, intent(in) :: bank
      type(c_ptr), intent(out) :: base
      integer(int64), intent(out) :: nbytes
      base = c_null_ptr
      nbytes = 0_int64
      select case (bank)
      case (1)
         if (allocated(msg%overflow_1)) then
            nbytes = 8_int64*size(msg%overflow_1, kind=int64)
            call arena_slot_base(msg%overflow_1, base)
         end if
      case (2)
         if (allocated(msg%overflow_2)) then
            nbytes = 8_int64*size(msg%overflow_2, kind=int64)
            call arena_slot_base(msg%overflow_2, base)
         end if
      case (3)
         if (allocated(msg%overflow_3)) then
            nbytes = 8_int64*size(msg%overflow_3, kind=int64)
            call arena_slot_base(msg%overflow_3, base)
         end if
      case (4)
         if (allocated(msg%overflow_4)) then
            nbytes = 8_int64*size(msg%overflow_4, kind=int64)
            call arena_slot_base(msg%overflow_4, base)
         end if
      case (5)
         if (allocated(msg%overflow_5)) then
            nbytes = 8_int64*size(msg%overflow_5, kind=int64)
            call arena_slot_base(msg%overflow_5, base)
         end if
      case (6)
         if (allocated(msg%overflow_6)) then
            nbytes = 8_int64*size(msg%overflow_6, kind=int64)
            call arena_slot_base(msg%overflow_6, base)
         end if
      case (7)
         if (allocated(msg%overflow_7)) then
            nbytes = 8_int64*size(msg%overflow_7, kind=int64)
            call arena_slot_base(msg%overflow_7, base)
         end if
      case (8)
         if (allocated(msg%overflow_8)) then
            nbytes = 8_int64*size(msg%overflow_8, kind=int64)
            call arena_slot_base(msg%overflow_8, base)
         end if
      end select
   end subroutine overflow_bank

   subroutine pooled_base(msg, chunk, base, nbytes)
      type(capnp_message_t), intent(in) :: msg
      integer, intent(in) :: chunk
      type(c_ptr), intent(out) :: base
      integer(int64), intent(out) :: nbytes
      base = c_null_ptr
      nbytes = 0_int64
      if (chunk <= 0) then
         call arena_bytes(msg, base, nbytes)
         return
      end if
      if (chunk > msg%overflow_n) return
      call overflow_bank(msg, chunk, base, nbytes)
   end subroutine pooled_base

   subroutine overflow_bank_alloc(msg, bank, nw, stat)
      type(capnp_message_t), intent(inout) :: msg
      integer, intent(in) :: bank
      integer(int64), intent(in) :: nw
      integer, intent(out) :: stat
      integer(int64) :: cap
      integer :: i
      stat = 0
      cap = overflow_bank_words
      do i = 2, bank
         if (cap > huge(0_int64)/2_int64) exit
         cap = 2_int64*cap
      end do
      if (cap < nw) cap = nw
      select case (bank)
      case (1)
         allocate (msg%overflow_1(cap), stat=stat)
      case (2)
         allocate (msg%overflow_2(cap), stat=stat)
      case (3)
         allocate (msg%overflow_3(cap), stat=stat)
      case (4)
         allocate (msg%overflow_4(cap), stat=stat)
      case (5)
         allocate (msg%overflow_5(cap), stat=stat)
      case (6)
         allocate (msg%overflow_6(cap), stat=stat)
      case (7)
         allocate (msg%overflow_7(cap), stat=stat)
      case (8)
         allocate (msg%overflow_8(cap), stat=stat)
      case default
         stat = 1
      end select
   end subroutine overflow_bank_alloc

   subroutine overflow_copy(dst, src, stat)
      type(capnp_message_t), intent(inout) :: dst
      type(capnp_message_t), intent(in) :: src
      integer, intent(out) :: stat
      integer(int64) :: n64
      stat = 0
      call overflow_drop(dst)
      if (src%overflow_n <= 0) return
      if (allocated(src%overflow_1)) then
         n64 = size(src%overflow_1, kind=int64)
         allocate (dst%overflow_1(n64), stat=stat)
         if (stat /= 0 .or. .not. allocated(dst%overflow_1)) then
            call overflow_drop(dst)
            stat = 1
            return
         end if
         dst%overflow_1 = src%overflow_1
      end if
      if (allocated(src%overflow_2)) then
         n64 = size(src%overflow_2, kind=int64)
         allocate (dst%overflow_2(n64), stat=stat)
         if (stat /= 0 .or. .not. allocated(dst%overflow_2)) then
            call overflow_drop(dst)
            stat = 1
            return
         end if
         dst%overflow_2 = src%overflow_2
      end if
      if (allocated(src%overflow_3)) then
         n64 = size(src%overflow_3, kind=int64)
         allocate (dst%overflow_3(n64), stat=stat)
         if (stat /= 0 .or. .not. allocated(dst%overflow_3)) then
            call overflow_drop(dst)
            stat = 1
            return
         end if
         dst%overflow_3 = src%overflow_3
      end if
      if (allocated(src%overflow_4)) then
         n64 = size(src%overflow_4, kind=int64)
         allocate (dst%overflow_4(n64), stat=stat)
         if (stat /= 0 .or. .not. allocated(dst%overflow_4)) then
            call overflow_drop(dst)
            stat = 1
            return
         end if
         dst%overflow_4 = src%overflow_4
      end if
      if (allocated(src%overflow_5)) then
         n64 = size(src%overflow_5, kind=int64)
         allocate (dst%overflow_5(n64), stat=stat)
         if (stat /= 0 .or. .not. allocated(dst%overflow_5)) then
            call overflow_drop(dst)
            stat = 1
            return
         end if
         dst%overflow_5 = src%overflow_5
      end if
      if (allocated(src%overflow_6)) then
         n64 = size(src%overflow_6, kind=int64)
         allocate (dst%overflow_6(n64), stat=stat)
         if (stat /= 0 .or. .not. allocated(dst%overflow_6)) then
            call overflow_drop(dst)
            stat = 1
            return
         end if
         dst%overflow_6 = src%overflow_6
      end if
      if (allocated(src%overflow_7)) then
         n64 = size(src%overflow_7, kind=int64)
         allocate (dst%overflow_7(n64), stat=stat)
         if (stat /= 0 .or. .not. allocated(dst%overflow_7)) then
            call overflow_drop(dst)
            stat = 1
            return
         end if
         dst%overflow_7 = src%overflow_7
      end if
      if (allocated(src%overflow_8)) then
         n64 = size(src%overflow_8, kind=int64)
         allocate (dst%overflow_8(n64), stat=stat)
         if (stat /= 0 .or. .not. allocated(dst%overflow_8)) then
            call overflow_drop(dst)
            stat = 1
            return
         end if
         dst%overflow_8 = src%overflow_8
      end if
      dst%overflow_n = src%overflow_n
      dst%overflow_used = src%overflow_used
   end subroutine overflow_copy

   subroutine overflow_place(msg, seg, cap_bytes, need, view, view_len, err)
      type(capnp_message_t), intent(inout) :: msg
      type(capnp_segment_t), intent(inout), target :: seg
      integer(int64), intent(in) :: cap_bytes, need, view_len
      logical, intent(in) :: view
      integer, intent(out) :: err
      type(c_ptr) :: base, grown
      integer(int8), pointer :: srcb(:), dstb(:)
      integer(int64) :: extent_old(1), extent_new(1)
      integer(int64) :: nw, copy_n, k, nbytes
      integer :: stat, chunk
      integer(int64) :: at
      err = CAPNP_OK
      nw = round_words(need)
      if (nw < 1_int64) nw = 1_int64
      chunk = msg%overflow_n
      at = 0_int64
      if (chunk > 0) then
         call overflow_bank(msg, chunk, base, nbytes)
         if (c_associated(base) .and. msg%overflow_used + nw <= nbytes/8_int64) then
            at = msg%overflow_used
         else
            chunk = chunk + 1
         end if
      else
         chunk = 1
      end if
      if (chunk > overflow_bank_cap) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      if (chunk /= msg%overflow_n) then
         ! The bank is a flat word array of the message. LFortran 0.71.0
         ! does not allocate a nested descriptor for it.
         call overflow_bank_alloc(msg, chunk, nw, stat)
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            return
         end if
         call overflow_bank(msg, chunk, base, nbytes)
         if (.not. c_associated(base)) then
            err = CAPNP_ERR_ALLOC
            return
         end if
         at = 0_int64
      end if
      call raw_from(base, 8_int64*at, base)
      copy_n = 0_int64
      if (seg%owned .and. seg%pool_at >= 0_int64) then
         copy_n = min(seg%cap, need)
      else if (view) then
         copy_n = min(view_len, need)
      else if (seg%owned .and. seg%pool_chunk > 0) then
         copy_n = min(seg%cap, need)
      else if (seg%owned .and. allocated(seg%loose)) then
         copy_n = min(size(seg%loose, kind=int64), need)
         if (seg%cap >= 0_int64) copy_n = min(copy_n, seg%cap)
      else if (seg%owned .and. c_associated(seg%raw)) then
         copy_n = min(seg%cap, need)
      end if
      if (copy_n > 0_int64) then
         extent_new(1) = 8_int64*nw
         call c_f_pointer(base, dstb, extent_new)
         if (seg%owned .and. seg%pool_at >= 0_int64) then
            call pooled_base(msg, seg%pool_chunk, grown, nbytes)
            if (c_associated(grown)) then
               extent_old(1) = nbytes
               call c_f_pointer(grown, srcb, extent_old)
               do k = 1_int64, copy_n
                  dstb(k) = srcb(seg%pool_at + k)
               end do
            end if
         else if (seg%owned .and. seg%pool_chunk > 0) then
            call pooled_base(msg, seg%pool_chunk, grown, nbytes)
            if (c_associated(grown)) then
               extent_old(1) = nbytes
               call c_f_pointer(grown, srcb, extent_old)
               do k = 1_int64, copy_n
                  dstb(k) = srcb(k)
               end do
            end if
         else if (allocated(seg%loose)) then
            do k = 1_int64, copy_n
               dstb(k) = seg%loose(k - 1_int64)
            end do
         else if (c_associated(seg%raw)) then
            extent_old(1) = max(seg%cap, 1_int64)
            call c_f_pointer(seg%raw, srcb, extent_old)
            do k = 1_int64, copy_n
               dstb(k) = srcb(k)
            end do
         end if
      end if
      grown = c_null_ptr
      if (seg%owned .and. seg%pool_at < 0_int64 .and. seg%pool_chunk == 0 .and. c_associated(seg%raw)) grown = seg%raw
      seg%pool_chunk = chunk
      msg%overflow_n = chunk
      msg%overflow_used = at + nw
      seg%pool_at = 8_int64*at
      seg%raw = base
      if (seg%cap < cap_bytes) seg%cap = cap_bytes
      seg%owned = .true.
      if (allocated(seg%loose)) deallocate (seg%loose)
      if (c_associated(grown)) call capnp_bytes_free(grown)
   end subroutine overflow_place

   subroutine arena_bytes(msg, base, nbytes)
      type(capnp_message_t), intent(in) :: msg
      type(c_ptr), intent(out) :: base
      integer(int64), intent(out) :: nbytes
      base = c_null_ptr
      nbytes = 0_int64
      if (msg%arena_slot == 1 .and. allocated(msg%arena_a)) then
         nbytes = 8_int64*size(msg%arena_a, kind=int64)
         call arena_slot_base(msg%arena_a, base)
      else if (msg%arena_slot == 2 .and. allocated(msg%arena_b)) then
         nbytes = 8_int64*size(msg%arena_b, kind=int64)
         call arena_slot_base(msg%arena_b, base)
      end if
   end subroutine arena_bytes

   subroutine raw_from(base, off, raw)
      type(c_ptr), intent(in) :: base
      integer(int64), intent(in) :: off
      type(c_ptr), intent(out) :: raw
      integer(c_intptr_t) :: addr
      addr = transfer(base, addr)
      addr = addr + int(off, c_intptr_t)
      raw = transfer(addr, raw)
   end subroutine raw_from

   ! Address of a segment descriptor. The argument is a target dummy, so
   ! c_loc is legal even when the actual is an array element that cannot
   ! itself carry the target attribute. The address is turned into an
   ! integer because LFortran does not compare c_ptr values with ==.
   function seg_addr(seg) result(addr)
      type(capnp_segment_t), intent(in), target :: seg
      integer(c_intptr_t) :: addr
      type(c_ptr) :: cp
      cp = c_loc(seg)
      addr = transfer(cp, addr)
   end function seg_addr

   function same_segment(a, b) result(same)
      type(capnp_segment_t), intent(in), target :: a, b
      logical :: same
      same = seg_addr(a) == seg_addr(b)
   end function same_segment


   subroutine arena_slot_base(arr, base)
      integer(c_int64_t), intent(in), target :: arr(:)
      type(c_ptr), intent(out) :: base
      base = c_null_ptr
      ! The element count is the arena word count. A default integer
      ! narrows a count past huge(0) and then drops the base.
      if (size(arr, kind=int64) > 0_int64) base = c_loc(arr(1))
   end subroutine arena_slot_base

   subroutine arena_rebind(msg)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_message_t), intent(inout) :: msg
      type(c_ptr) :: base
      integer(int64) :: nbytes
      integer :: i, stat
      call capnp_message_table(msg, capnp__s1)
      if (.not. associated(capnp__s1)) return
      call arena_bytes(msg, base, nbytes)
      if (.not. c_associated(base)) return
      call capnp_message_table(msg, capnp__s1)
      do i = 1, size(capnp__s1)
         call capnp_message_table(msg, capnp__s1)
         if (capnp__s1(i)%owned .and. capnp__s1(i)%pool_at >= 0_int64) then
            call capnp_message_table(msg, capnp__s1)
            call pooled_base(msg, capnp__s1(i)%pool_chunk, base, nbytes)
            call capnp_message_table(msg, capnp__s1)
            if (c_associated(base)) call raw_from(base, capnp__s1(i)%pool_at, capnp__s1(i)%raw)
         else if (capnp__s1(i)%owned .and. capnp__s1(i)%pool_chunk > 0) then
            call capnp_message_table(msg, capnp__s1)
            call pooled_base(msg, capnp__s1(i)%pool_chunk, base, nbytes)
            call capnp_message_table(msg, capnp__s1)
            if (c_associated(base)) capnp__s1(i)%raw = base
         end if
      end do
   end subroutine arena_rebind

   !> Put an owned segment into the message byte arena. The arena is
   !> allocatable, so it is released when the message leaves scope.
   !> Once the arena exists, a segment that needs new storage gets its own
   !> overflow chunk.
   !> Earlier segments stay where they are.
   subroutine arena_reserve(msg, seg, cap_bytes, err)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_message_t), intent(inout) :: msg
      type(capnp_segment_t), intent(inout), target :: seg
      integer(int64), intent(in) :: cap_bytes
      integer, intent(out) :: err
      integer :: i, stat
      integer(int64) :: need, live, pos, old_off, copy_n, cap_i, view_len
      integer(int64) :: nw
      integer(int64) :: nbytes
      integer(int64) :: k
      type(c_ptr) :: base, old_base, dest_raw
      logical :: found, last, view
      integer(int8), pointer :: srcb(:), dstb(:)
      integer(int64) :: extent_old(1), extent_new(1)
      type(c_ptr) :: grown

      err = CAPNP_OK
      if (cap_bytes < 1_int64) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (cap_bytes > huge(0_int64)) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      need = 8_int64*round_words(cap_bytes)

      if (seg%owned .and. seg%pool_at >= 0_int64 .and. seg%cap >= cap_bytes) return
      if (seg%owned .and. seg%pool_at < 0_int64 .and. allocated(seg%loose) .and. &
          seg%cap >= cap_bytes) return
      if (seg%owned .and. seg%pool_at < 0_int64 .and. c_associated(seg%raw) .and. &
          seg%cap >= cap_bytes) return
      if (.not. seg%owned .and. c_associated(seg%raw) .and. seg%cap >= cap_bytes) return

      view = c_associated(seg%raw) .and. .not. seg%owned
      view_len = seg%len
      if (view_len > seg%cap) view_len = seg%cap

      call arena_bytes(msg, old_base, nbytes)

      if (c_associated(old_base)) then
         if (.not. (seg%owned .and. seg%pool_at >= 0_int64 .and. seg%pool_chunk == 0)) then
            call overflow_place(msg, seg, cap_bytes, need, view, view_len, err)
            return
         end if
      end if

      if (seg%owned .and. seg%pool_at >= 0_int64 .and. seg%pool_chunk == 0 .and. &
          c_associated(old_base)) then
         last = .true.
         call capnp_message_table(msg, capnp__s1)
         if (associated(capnp__s1)) then
            call capnp_message_table(msg, capnp__s1)
            do i = 1, size(capnp__s1)
               call capnp_message_table(msg, capnp__s1)
               if (same_segment(capnp__s1(i), seg)) cycle
               call capnp_message_table(msg, capnp__s1)
               if (capnp__s1(i)%owned .and. capnp__s1(i)%pool_chunk == 0 .and. &
                   capnp__s1(i)%pool_at > seg%pool_at) last = .false.
            end do
         end if
         if (last .and. nbytes >= seg%pool_at + need) then
            if (seg%cap < cap_bytes) seg%cap = cap_bytes
            msg%arena_end = seg%pool_at + need
            return
         end if
      end if

      if (c_associated(old_base)) then
         call overflow_place(msg, seg, cap_bytes, need, view, view_len, err)
         return
      end if

      live = 0_int64
      found = .false.
      call capnp_message_table(msg, capnp__s1)
      if (associated(capnp__s1)) then
         call capnp_message_table(msg, capnp__s1)
         do i = 1, size(capnp__s1)
            call capnp_message_table(msg, capnp__s1)
            if (same_segment(capnp__s1(i), seg)) then
               found = .true.
               live = live + need
            else if (capnp__s1(i)%owned .and. capnp__s1(i)%pool_at >= 0_int64) then
               call capnp_message_table(msg, capnp__s1)
               live = live + 8_int64*round_words(capnp__s1(i)%cap)
            end if
         end do
      end if
      if (.not. found) live = live + need
      ! round_words is already 64-bit. Storing it in a default integer
      ! narrows a word count past huge(0) before the arena is allocated.
      nw = round_words(live)
      if (nw < 1_int64) nw = 1_int64

      if (msg%arena_slot == 1) then
         if (allocated(msg%arena_b)) deallocate (msg%arena_b)
         allocate (msg%arena_b(nw), stat=stat)
         if (stat /= 0 .or. .not. allocated(msg%arena_b)) then
            if (allocated(msg%arena_b)) deallocate (msg%arena_b)
            err = CAPNP_ERR_ALLOC
            return
         end if
         call arena_slot_base(msg%arena_b, base)
      else
         if (allocated(msg%arena_a)) deallocate (msg%arena_a)
         allocate (msg%arena_a(nw), stat=stat)
         if (stat /= 0 .or. .not. allocated(msg%arena_a)) then
            if (allocated(msg%arena_a)) deallocate (msg%arena_a)
            err = CAPNP_ERR_ALLOC
            return
         end if
         call arena_slot_base(msg%arena_a, base)
      end if

      pos = 0_int64
      call capnp_message_table(msg, capnp__s1)
      if (associated(capnp__s1)) then
         call capnp_message_table(msg, capnp__s1)
         do i = 1, size(capnp__s1)
            call capnp_message_table(msg, capnp__s1)
            if (same_segment(capnp__s1(i), seg)) cycle
            call capnp_message_table(msg, capnp__s1)
            if (.not. (capnp__s1(i)%owned .and. capnp__s1(i)%pool_at >= 0_int64)) cycle
            call capnp_message_table(msg, capnp__s1)
            cap_i = 8_int64*round_words(capnp__s1(i)%cap)
            copy_n = cap_i
            if (c_associated(old_base) .and. copy_n > 0_int64) then
               extent_old(1) = nbytes
               extent_new(1) = 8_int64*nw
               call c_f_pointer(old_base, srcb, extent_old)
               call c_f_pointer(base, dstb, extent_new)
               ! A section assignment can allocate a temporary. When the
               ! allocation hook fails that allocation, LFortran stops
               ! instead of returning the failure. Copy one byte at a time.
               do k = 1_int64, copy_n
                  call capnp_message_table(msg, capnp__s1)
                  dstb(pos + k) = srcb(capnp__s1(i)%pool_at + k)
               end do
            end if
            call capnp_message_table(msg, capnp__s1)
            capnp__s1(i)%pool_at = pos
            call capnp_message_table(msg, capnp__s1)
            call raw_from(base, pos, capnp__s1(i)%raw)
            pos = pos + cap_i
         end do
      end if

      ! The segment being reserved is written last so its old bytes are
      ! still at the old offset while the other segments are copied.
      old_off = seg%pool_at
      copy_n = 0_int64
      if (seg%owned .and. old_off >= 0_int64) then
         copy_n = seg%cap
         if (copy_n > need) copy_n = need
      else if (view) then
         copy_n = view_len
         if (copy_n > need) copy_n = need
      else if (seg%owned .and. old_off < 0_int64 .and. allocated(seg%loose)) then
         copy_n = size(seg%loose, kind=int64)
         if (copy_n > need) copy_n = need
         if (seg%cap >= 0_int64 .and. copy_n > seg%cap) copy_n = seg%cap
      else if (seg%owned .and. old_off < 0_int64 .and. c_associated(seg%raw)) then
         copy_n = seg%cap
         if (copy_n > need) copy_n = need
      end if
      if (copy_n > 0_int64) then
         extent_new(1) = 8_int64*nw
         call c_f_pointer(base, dstb, extent_new)
         if (seg%owned .and. old_off >= 0_int64 .and. c_associated(old_base)) then
            extent_old(1) = nbytes
            call c_f_pointer(old_base, srcb, extent_old)
            do k = 1_int64, copy_n
               dstb(pos + k) = srcb(old_off + k)
            end do
         else if (allocated(seg%loose)) then
            do k = 1_int64, copy_n
               dstb(pos + k) = seg%loose(k - 1_int64)
            end do
         else if (c_associated(seg%raw)) then
            extent_old(1) = max(seg%cap, 1_int64)
            call c_f_pointer(seg%raw, srcb, extent_old)
            do k = 1_int64, copy_n
               dstb(pos + k) = srcb(k)
            end do
         end if
      end if
      if (seg%owned .and. old_off < 0_int64 .and. c_associated(seg%raw)) then
         grown = seg%raw
      else
         grown = c_null_ptr
      end if
      seg%pool_at = pos
      seg%pool_chunk = 0
      call raw_from(base, pos, dest_raw)
      seg%raw = dest_raw
      if (seg%cap < cap_bytes) seg%cap = cap_bytes
      seg%owned = .true.
      pos = pos + need
      msg%arena_end = pos
      if (msg%arena_slot == 1) then
         msg%arena_slot = 2
         if (allocated(msg%arena_a)) deallocate (msg%arena_a)
      else
         msg%arena_slot = 1
         if (allocated(msg%arena_b)) deallocate (msg%arena_b)
      end if
      if (allocated(seg%loose)) deallocate (seg%loose)
      if (c_associated(grown)) call capnp_bytes_free(grown)
   end subroutine arena_reserve

end module capnp_arena

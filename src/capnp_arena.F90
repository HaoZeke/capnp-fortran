!> Segments and the message arena. A message owns a set of flat byte
!> segments; builders allocate zeroed word runs from them, readers either
!> copy received bytes or view them in place (zero-copy, capn_init_mem
!> parity). Pooled segment bytes live in the message arena. Unpooled owned
!> bytes live in `loose`.
!> A caller view aliases caller memory, and `owned` records who deallocates.
module capnp_arena
   use, intrinsic :: iso_c_binding, only: c_ptr, c_null_ptr, c_associated, &
                                         c_f_pointer, c_loc, c_int64_t, &
                                         c_intptr_t, c_int8_t, c_int, c_size_t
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
      subroutine capnp_desc_span(a, a_off, b, b_off, n) bind(c, name="capnp_desc_span")
         import :: c_ptr, c_int64_t
         type(c_ptr), value :: a, b
         integer(c_int64_t), value :: a_off, b_off, n
      end subroutine capnp_desc_span
      ! 0 when slot already has a descriptor, or when slot_n is not a pointer.
      ! 1 when a missing heap descriptor could not be allocated.
      function capnp_seed_slot(slot, slot_n) bind(c, name="capnp_seed_slot") result(rc)
         import :: c_ptr, c_int64_t, c_int
         type(c_ptr), value :: slot
         integer(c_int64_t), value :: slot_n
         integer(c_int) :: rc
      end function capnp_seed_slot
      function capnp_ptr_add(base, off) bind(c, name="capnp_ptr_add") result(raw)
         import :: c_ptr, c_int64_t
         type(c_ptr), value :: base
         integer(c_int64_t), value :: off
         type(c_ptr) :: raw
      end function capnp_ptr_add
      function capnp_ptr_delta(hi, lo) bind(c, name="capnp_ptr_delta") result(n)
         import :: c_ptr, c_int64_t
         type(c_ptr), value :: hi, lo
         integer(c_int64_t) :: n
      end function capnp_ptr_delta
      subroutine capnp_memset(dst, c, n) bind(c, name="memset")
         import :: c_ptr, c_int, c_size_t
         type(c_ptr), value :: dst
         integer(c_int), value :: c
         integer(c_size_t), value :: n
      end subroutine capnp_memset
      subroutine capnp_memcpy(dst, src, n) bind(c, name="memcpy")
         import :: c_ptr, c_size_t
         type(c_ptr), value :: dst, src
         integer(c_size_t), value :: n
      end subroutine capnp_memcpy
   end interface

   public :: capnp_segment_t, capnp_message_t
   public :: capnp_message_init_builder, capnp_message_free
   public :: capnp_builder_rewind
   public :: capnp_arena_alloc, capnp_arena_alloc_in
   public :: capnp_arena_bump
   public :: capnp_arena_take_pad
   public :: capnp_segment_view
   public :: capnp_seg_bytes
   public :: capnp_seg_view
   public :: capnp_message_table
   public :: capnp_seg_len
   public :: bump_live, bump_fast
   public :: capnp_seg_reserve
   public :: capnp_builder_options_t
   public :: capnp_grown_segment_bytes
   public :: capnp_message_nbytes, capnp_host_count_ok
   public :: MAX_SEGMENT_WORDS

   integer(int64), parameter :: DEFAULT_FIRST_WORDS = CAPNP_SUGGESTED_FIRST_SEGMENT_WORDS
   ! 536870911 is the largest 29-bit count in Cap'n Proto 1.4.0 common.h.
   ! 536870912 words is 4294967296 bytes. common.h rejects that count.
   integer(int64), parameter :: MAX_SEGMENT_WORDS = 536870911_int64
   integer(int64), parameter :: LAST_LEGAL_SEGMENT_WORDS = MAX_SEGMENT_WORDS
   type :: capnp_segment_t
      !> Storage, 0-based. `cap` is the byte capacity; len is the used prefix.
      !> owned segments are deallocated by capnp_message_free; views alias
      !> caller memory, which must outlive the message.
      !> Pooled bytes live in the message arena. Unpooled owned bytes live in
      !> `loose`. A rank-1 pointer component would make ALLOCATE of an array
      !> of segments allocate 1 heap descriptor per element. LFortran 0.71.0
      !> skips the check on that allocation. `capnp_seg_bytes` rebuilds the
      !> 0-based pointer view.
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
      !> Zero when this segment is not an overflow segment.
      !> A positive value marks an overflow segment whose bytes live in loose.
      integer :: pool_chunk = 0
      ! Generation recorded for the arena prefix.
      ! A view or a reserve that moves segment 1 stores 0 in bump_gen.
      ! A reserve that leaves segment 1 at byte 0 keeps this value.
      ! A parent assignment copies this integer with the segment.
      integer(int64) :: bump_at = 0_int64
      !> Unpooled owned bytes. A parent assignment does not call the module
      !> assignment, so these bytes have to be an allocatable component.
      !> Intrinsic assignment then copies them. raw stays null for this case,
      !> and a C block is not shared with the source.
      !> Every writer allocates loose with lower bound 0 and keeps
      !> size(loose) >= len. The direct list and field paths index it
      !> without testing either.
      integer(int8), allocatable :: loose(:)
      ! Follows loose so the loose descriptor can be found from this scalar.
      integer(c_int64_t) :: loose_tail = 0_c_int64_t
   end type capnp_segment_t

   type :: capnp_message_t
      ! slot_a and slot_b are the heap tables, so leaving scope releases
      ! them. Growth from slot 1 allocates slot_b once, and growth from
      ! slot 2 or from fix_a allocates slot_a once.
      ! table_slot selects the live slot. A pointer component would be
      ! pointer-assigned when a parent value is assigned, so the table is
      ! not a pointer. capnp_message_table associates a local pointer with
      ! the live slot. move_alloc is not used: on LFortran it can stop
      ! when the array move's own allocation fails.
      type(capnp_segment_t), allocatable :: slot_a(:), slot_b(:)
      ! 1 selects slot_a and 2 selects slot_b.
      ! 3 selects fix_a, the inline table of a default builder.
      ! That table is part of this value, so a parent copy has its own
      ! segment 1 and a view of the copy does not write the source.
      integer :: table_slot = 0
      type(capnp_segment_t) :: fix_a(2)
      ! Owned segment bytes live in an allocatable arena, also released
      ! at scope exit. The arena is a 0-based byte array so a field store
      ! can index it. Once that arena exists, a later segment that needs
      ! new storage gets its own overflow chunk.
      integer(int8), allocatable :: arena_a(:), arena_b(:)
      integer :: arena_slot = 0
      integer(int64) :: arena_end = 0_int64
      ! bump_len is the byte length and bump_cap is the byte capacity of
      ! segment 1 while that segment is arena_a at byte 0.
      ! bump_gen is the generation of that prefix.
      ! The fast path is live only while bump_gen is not 0 and segment 1's
      ! bump_at equals bump_gen. Any storage change clears one of them.
      ! A stamp requires arena_slot 1 and size(arena_a) >= bump_cap with
      ! lower bound 0. The direct paths index arena_a without testing it.
      integer(int64) :: bump_len = -1_int64
      integer(int64) :: bump_cap = -1_int64
      integer(int64) :: bump_gen = 0_int64
      ! Advanced once per builder init. Handles keep the value from the
      ! bind, so a reused offset after reinit is still stale.
      integer :: live_gen = 0
      ! Flat spare for an overflow loose array. The new bytes are allocated
      ! here, and the descriptor of this array is swapped with loose.
      integer(int8), allocatable :: overflow_spare(:)
      integer(c_int64_t) :: spare_tail = 0_c_int64_t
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
      ! Address of this value. flang 20 and LFortran 0.71 copy dst = dst,
      ! so the arena address differs and the shallow return does not run.
      ! The copy includes this integer. The same integer returns before
      ! the duplicate only when same_snapshot is true.
      integer(c_intptr_t) :: assign_id = 0_c_intptr_t
   end type capnp_message_t

   ! Scalar fields and allocation flags around an overflow allocate.
   ! A byte image of the message also covers padding and the unset tail of
   ! an unallocated descriptor. Those bytes are not defined, and comparing
   ! them fails the valgrind gate. These fields are defined.
   type :: spare_fields_t
      integer :: table_slot = 0
      integer :: arena_slot = 0
      integer(int64) :: arena_end = 0_int64
      integer(int64) :: bump_len = 0_int64
      integer(int64) :: bump_cap = 0_int64
      integer(int64) :: bump_gen = 0_int64
      integer(c_int64_t) :: spare_tail = 0_c_int64_t
      integer :: nsegs = 0
      logical :: is_builder = .false.
      integer(int64) :: traversal_words = 0_int64
      integer(int64) :: traversal_limit = 0_int64
      integer :: depth_limit = 0
      integer :: alloc_strategy = 0
      integer(int64) :: segment_words = 0_int64
      integer(int64) :: next_words = 0_int64
      integer :: npad = 0
      logical :: has_slot_a = .false.
      logical :: has_slot_b = .false.
      logical :: has_arena_a = .false.
      logical :: has_arena_b = .false.
      logical :: has_pad_seg = .false.
      logical :: has_pad_word = .false.
      integer(c_intptr_t) :: assign_id = 0_c_intptr_t
   end type spare_fields_t


   ! Direct assignment uses this procedure. A parent assignment does not:
   ! gfortran, flang 18, flang 20, and LFortran 0.71 leave a component on
   ! the intrinsic path. Unpooled owned bytes on that path live in loose.
   ! This procedure covers a distinct dst = src, including a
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

   subroutine init_default_builder(msg, err)
      type(capnp_message_t), intent(inout), target :: msg
      integer, intent(out) :: err
      integer(int64) :: nbytes
      integer :: stat
      err = CAPNP_OK
      ! A fresh message has nothing to release. Freeing it stamps assign_id
      ! and then runs release before this builder exists.
      if (.not. (msg%assign_id == 0_c_intptr_t .and. msg%nsegs == 0 .and. &
                 .not. msg%is_builder .and. .not. allocated(msg%arena_a) .and. &
                 .not. allocated(msg%arena_b) .and. .not. allocated(msg%slot_a) .and. &
                 .not. allocated(msg%slot_b) .and. .not. allocated(msg%overflow_spare))) &
         call capnp_message_free(msg)
      msg%is_builder = .true.
      msg%depth_limit = huge(0)
      msg%alloc_strategy = CAPNP_ALLOC_GROW_HEURISTICALLY
      msg%segment_words = DEFAULT_FIRST_WORDS
      msg%next_words = DEFAULT_FIRST_WORDS
      nbytes = DEFAULT_FIRST_WORDS*CAPNP_WORD_BYTES
      ! 2 inline slots, so segment 2 is reserved before nsegs grows.
      ! No heap table: segment 1's bump_at is a fixed offset.
      msg%table_slot = 3
      msg%nsegs = 1
      allocate (msg%arena_a(0_int64:nbytes - 1_int64), stat=stat)
      if (stat /= 0 .or. .not. allocated(msg%arena_a)) then
         err = CAPNP_ERR_ALLOC
         call capnp_message_free(msg)
         return
      end if
      msg%arena_slot = 1
      msg%arena_end = nbytes
      call arena_slot_base(msg%arena_a, msg%fix_a(1)%raw)
      msg%fix_a(1)%cap = nbytes
      msg%fix_a(1)%len = CAPNP_WORD_BYTES
      msg%fix_a(1)%owned = .true.
      msg%fix_a(1)%pool_at = 0_int64
      msg%fix_a(1)%pool_chunk = 0
      msg%fix_a(1)%far_pad = .false.
      msg%bump_cap = nbytes
      msg%bump_len = CAPNP_WORD_BYTES
      call note_bump(msg)
      call capnp_memset(c_loc(msg%arena_a(0_int64)), 0_c_int, &
                        int(CAPNP_WORD_BYTES, c_size_t))
      call stamp_assign_id(msg)
      call advance_live_gen(msg)
   end subroutine init_default_builder

   !> Start a builder message. Word 0 of segment 1 is reserved and zeroed for
   !> the root pointer. first_words bounds the first segment's capacity; a
   !> small value forces multi-segment messages (and thus far pointers) early.
   !> options selects the same first-segment size and the allocation strategy.
   !> An explicit first_words overrides the size in options. The default is
   !> still 1024 words and heuristic doubling of later segments.
   subroutine capnp_message_init_builder(msg, err, first_words, options)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_message_t), intent(inout), target :: msg
      integer, intent(out) :: err
      integer(int64), intent(in), optional :: first_words
      type(capnp_builder_options_t), intent(in), optional :: options
      integer(int64) :: cap, preferred
      integer :: strategy, stat
      err = CAPNP_OK
      if (.not. present(options) .and. .not. present(first_words)) then
         call init_default_builder(msg, err)
         return
      end if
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
      ! 2 slots, so segment 2 is reserved before nsegs grows.
      call table_alloc(msg, 2, stat)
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
      ! The arena allocate can move the table pointer on LFortran.
      call capnp_message_table(msg, capnp__s1)
      capnp__s1(1)%len = CAPNP_WORD_BYTES
      msg%bump_cap = -1_int64
      msg%bump_len = -1_int64
      if (msg%arena_slot == 1 .and. allocated(msg%arena_a) .and. &
          capnp__s1(1)%pool_chunk == 0 .and. capnp__s1(1)%pool_at == 0_int64 .and. &
          capnp__s1(1)%cap >= CAPNP_WORD_BYTES) then
         msg%bump_cap = capnp__s1(1)%cap
         msg%bump_len = CAPNP_WORD_BYTES
         call note_bump(msg)
         msg%arena_a(0_int64:CAPNP_WORD_BYTES - 1_int64) = 0_int8
      else if (.not. fill_pooled(msg, 1, 0_int64, CAPNP_WORD_BYTES)) then
         call capnp_seg_view(capnp__s1(1), capnp__sb1, msg)
         capnp__sb1(0:CAPNP_WORD_BYTES - 1) = 0_int8
      end if
      call stamp_assign_id(msg)
      call advance_live_gen(msg)
   end subroutine capnp_message_init_builder

   !> Keep an owned segment's bytes and drop it from the live message.
   !> A view is released. The next append can use the stored capacity.
   subroutine park_segment(seg)
      type(capnp_segment_t), intent(inout) :: seg
      if (seg%owned .and. allocated(seg%loose)) then
         seg%len = 0_int64
         seg%far_pad = .false.
         seg%bump_at = 0_int64
         return
      end if
      call release_segment(seg)
   end subroutine park_segment

   subroutine release_segment(seg)
      type(capnp_segment_t), intent(inout) :: seg
      if (allocated(seg%loose)) deallocate (seg%loose)
      if (seg%owned .and. seg%pool_at < 0_int64 .and. seg%pool_chunk == 0 .and. &
          c_associated(seg%raw)) call capnp_bytes_free(seg%raw)
      seg%raw = c_null_ptr
      seg%len = 0_int64
      seg%cap = 0_int64
      seg%owned = .false.
      seg%far_pad = .false.
      seg%pool_at = -1_int64
      seg%pool_chunk = 0
      seg%bump_at = 0_int64
   end subroutine release_segment

   !> Empty an owned builder and keep its first segment.
   !> Segments after the first are released. Their bytes are not a view
   !> of a pool this function frees. False asks for a new builder.
   logical function capnp_builder_rewind(msg) result(ok)
      type(capnp_message_t), intent(inout), target :: msg
      type(capnp_segment_t), pointer :: segs(:)
      integer(int8), pointer :: bytes(:)
      integer :: i, k
      ok = .false.
      if (.not. msg%is_builder .or. msg%nsegs < 1) return
      ! table_slot 3 keeps segment 1 in arena_a. Word 0 is cleared in one
      ! move, and a second inline segment is released without a view.
      if (msg%table_slot == 3 .and. msg%nsegs <= 2 .and. &
          msg%fix_a(1)%owned .and. msg%fix_a(1)%cap >= CAPNP_WORD_BYTES .and. &
          msg%arena_slot == 1 .and. allocated(msg%arena_a) .and. &
          msg%fix_a(1)%pool_chunk == 0 .and. msg%fix_a(1)%pool_at == 0_int64) then
         if (msg%nsegs == 2) call park_segment(msg%fix_a(2))
         msg%nsegs = 1
         msg%next_words = msg%fix_a(1)%cap/CAPNP_WORD_BYTES
         msg%fix_a(1)%len = CAPNP_WORD_BYTES
         msg%fix_a(1)%far_pad = .false.
         call capnp_memset(c_loc(msg%arena_a(0_int64)), 0_c_int, &
                           int(CAPNP_WORD_BYTES, c_size_t))
         msg%npad = 0
         if (allocated(msg%pad_seg)) deallocate (msg%pad_seg)
         if (allocated(msg%pad_word)) deallocate (msg%pad_word)
         msg%depth_limit = huge(0)
         msg%bump_cap = msg%fix_a(1)%cap
         msg%bump_len = CAPNP_WORD_BYTES
         call note_bump(msg)
         call advance_live_gen(msg)
         ok = .true.
         return
      end if
      call capnp_message_table(msg, segs)
      if (.not. associated(segs)) return
      if (msg%nsegs > size(segs)) return
      if (.not. segs(1)%owned) return
      if (segs(1)%cap < CAPNP_WORD_BYTES) return
      do i = 2, msg%nsegs
         if (i == 2) then
            call park_segment(segs(i))
         else
            call release_segment(segs(i))
         end if
      end do
      msg%nsegs = 1
      msg%next_words = segs(1)%cap/CAPNP_WORD_BYTES
      call capnp_seg_view(segs(1), bytes, msg)
      if (.not. associated(bytes)) return
      if (size(bytes, kind=int64) < CAPNP_WORD_BYTES) return
      segs(1)%len = CAPNP_WORD_BYTES
      segs(1)%far_pad = .false.
      do k = 0, CAPNP_WORD_BYTES - 1
         bytes(int(k, int64)) = 0_int8
      end do
      msg%npad = 0
      if (allocated(msg%pad_seg)) deallocate (msg%pad_seg)
      if (allocated(msg%pad_word)) deallocate (msg%pad_word)
      msg%depth_limit = huge(0)
      if (msg%arena_slot == 1 .and. allocated(msg%arena_a) .and. &
          segs(1)%pool_chunk == 0 .and. segs(1)%pool_at == 0_int64) then
         msg%bump_cap = segs(1)%cap
         msg%bump_len = CAPNP_WORD_BYTES
         call note_bump(msg)
      else
         ! Segment 1 is not arena_a. A bump stamp would let a cursor write
         ! that arena while readers still see this segment.
         call drop_prefix(msg)
      end if
      call advance_live_gen(msg)
      ok = .true.
   end function capnp_builder_rewind

   ! capnp_segment_view has no message argument.
   ! This stores 0 in bump_at and leaves bump_gen alone.
   ! A parent copy holds its own bump_at, so this store does not change
   ! the source.
   subroutine forget_bump(seg)
      type(capnp_segment_t), intent(inout) :: seg
      seg%bump_at = 0_int64
   end subroutine forget_bump

   subroutine advance_live_gen(msg)
      type(capnp_message_t), intent(inout) :: msg
      msg%live_gen = msg%live_gen + 1
      if (msg%live_gen == 0) msg%live_gen = 1
   end subroutine advance_live_gen

   subroutine note_bump(msg)
      type(capnp_message_t), intent(inout) :: msg
      msg%bump_gen = msg%bump_gen + 1_int64
      if (msg%bump_gen <= 0_int64) msg%bump_gen = 1_int64
      if (msg%table_slot == 3) then
         msg%fix_a(1)%bump_at = msg%bump_gen
      else if (msg%table_slot == 1 .and. allocated(msg%slot_a)) then
         if (size(msg%slot_a) >= 1) msg%slot_a(1)%bump_at = msg%bump_gen
      else if (msg%table_slot == 2 .and. allocated(msg%slot_b)) then
         if (size(msg%slot_b) >= 1) msg%slot_b(1)%bump_at = msg%bump_gen
      end if
   end subroutine note_bump

   !> Alias a caller buffer slice as a read-only segment (zero-copy). The
   !> buffer must stay allocated, unmoved, and targeted for the message's
   !> lifetime. A non-contiguous buffer leaves the segment empty.
   subroutine capnp_segment_view(seg, buf, nbytes)
      type(capnp_segment_t), intent(inout) :: seg
      integer(int8), intent(in), pointer :: buf(:)
      integer(int64), intent(in) :: nbytes
      integer(int64) :: n, buf_n
      call forget_bump(seg)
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
      ! The segment is raw plus cap bytes, which holds the elements of buf
      ! only when they are contiguous. A buffer of 0 or 1 elements always
      ! is, which some compilers report only for a unit stride.
      if (size(buf, kind=int64) > 1_int64 .and. .not. is_contiguous(buf)) then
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
      if (msg%table_slot == 3) then
         segs => msg%fix_a
      else if (msg%table_slot == 1 .and. allocated(msg%slot_a)) then
         segs => msg%slot_a
      else if (msg%table_slot == 2 .and. allocated(msg%slot_b)) then
         segs => msg%slot_b
      else
         segs => null()
      end if
   end subroutine capnp_message_table

   subroutine stamp_assign_id(msg)
#if defined(__GNUC__) && (__GNUC__ >= 13)
      !GCC$ ATTRIBUTES NOINLINE :: stamp_assign_id
#endif
      type(capnp_message_t), intent(inout), target :: msg
      type(c_ptr) :: p
      integer(c_intptr_t) :: id
      if (msg%assign_id /= 0_c_intptr_t) return
      p = c_loc(msg)
      if (storage_size(p) /= storage_size(id)) then
         id = 1_c_intptr_t
      else
         id = transfer(p, id)
      end if
      if (id == 0_c_intptr_t) id = 1_c_intptr_t
      msg%assign_id = id
   end subroutine stamp_assign_id

   function bytes_same(a, b) result(yes)
      integer(int8), allocatable, intent(in) :: a(:), b(:)
      logical :: yes
      integer(int64) :: i
      yes = allocated(a) .eqv. allocated(b)
      if (.not. yes .or. .not. allocated(a)) return
      if (size(a, kind=int64) /= size(b, kind=int64)) then
         yes = .false.
         return
      end if
      if (lbound(a, 1) /= lbound(b, 1)) then
         yes = .false.
         return
      end if
      do i = lbound(a, 1, kind=int64), ubound(a, 1, kind=int64)
         if (a(i) /= b(i)) then
            yes = .false.
            return
         end if
      end do
   end function bytes_same

   function seg_same(a, b) result(yes)
      type(capnp_segment_t), intent(in) :: a, b
      logical :: yes
      yes = a%len == b%len .and. a%cap == b%cap .and. &
            (a%owned .eqv. b%owned) .and. a%pool_at == b%pool_at .and. &
            a%pool_chunk == b%pool_chunk .and. a%bump_at == b%bump_at .and. &
            (a%far_pad .eqv. b%far_pad) .and. bytes_same(a%loose, b%loose)
      if (.not. yes .or. a%pool_at >= 0_int64) return
      if (c_associated(a%raw)) then
         yes = c_associated(a%raw, b%raw)
      else
         yes = .not. c_associated(b%raw)
      end if
   end function seg_same

   function table_same(dst, src) result(yes)
      type(capnp_message_t), intent(in) :: dst, src
      logical :: yes
      integer :: i
      yes = .false.
      if (dst%table_slot == 3 .and. src%table_slot == 3) then
         yes = seg_same(dst%fix_a(1), src%fix_a(1)) .and. &
               seg_same(dst%fix_a(2), src%fix_a(2))
      else if (dst%table_slot == 1 .and. src%table_slot == 1) then
         if (.not. allocated(dst%slot_a) .or. .not. allocated(src%slot_a)) return
         if (size(dst%slot_a) /= size(src%slot_a)) return
         yes = .true.
         do i = 1, size(dst%slot_a)
            if (.not. seg_same(dst%slot_a(i), src%slot_a(i))) then
               yes = .false.
               return
            end if
         end do
      else if (dst%table_slot == 2 .and. src%table_slot == 2) then
         if (.not. allocated(dst%slot_b) .or. .not. allocated(src%slot_b)) return
         if (size(dst%slot_b) /= size(src%slot_b)) return
         yes = .true.
         do i = 1, size(dst%slot_b)
            if (.not. seg_same(dst%slot_b(i), src%slot_b(i))) then
               yes = .false.
               return
            end if
         end do
      else if (dst%table_slot == 0 .and. src%table_slot == 0) then
         yes = .true.
      end if
   end function table_same

   function pads_same(dst, src) result(yes)
      type(capnp_message_t), intent(in) :: dst, src
      logical :: yes
      yes = bytes_same_pad(dst%pad_seg, src%pad_seg) .and. &
            bytes_same_i64(dst%pad_word, src%pad_word)
   end function pads_same

   function bytes_same_pad(a, b) result(yes)
      integer, allocatable, intent(in) :: a(:), b(:)
      logical :: yes
      integer :: i
      yes = allocated(a) .eqv. allocated(b)
      if (.not. yes .or. .not. allocated(a)) return
      if (size(a) /= size(b) .or. lbound(a, 1) /= lbound(b, 1)) then
         yes = .false.
         return
      end if
      do i = lbound(a, 1), ubound(a, 1)
         if (a(i) /= b(i)) then
            yes = .false.
            return
         end if
      end do
   end function bytes_same_pad

   function bytes_same_i64(a, b) result(yes)
      integer(int64), allocatable, intent(in) :: a(:), b(:)
      logical :: yes
      integer(int64) :: i
      yes = allocated(a) .eqv. allocated(b)
      if (.not. yes .or. .not. allocated(a)) return
      if (size(a, kind=int64) /= size(b, kind=int64)) then
         yes = .false.
         return
      end if
      if (lbound(a, 1) /= lbound(b, 1)) then
         yes = .false.
         return
      end if
      do i = lbound(a, 1, kind=int64), ubound(a, 1, kind=int64)
         if (a(i) /= b(i)) then
            yes = .false.
            return
         end if
      end do
   end function bytes_same_i64

   function same_snapshot(dst, src) result(yes)
      type(capnp_message_t), intent(in) :: dst, src
      logical :: yes
      yes = dst%table_slot == src%table_slot .and. &
            dst%arena_slot == src%arena_slot .and. &
            dst%arena_end == src%arena_end .and. &
            dst%bump_len == src%bump_len .and. &
            dst%bump_cap == src%bump_cap .and. &
            dst%bump_gen == src%bump_gen .and. &
            dst%live_gen == src%live_gen .and. &
            dst%nsegs == src%nsegs .and. dst%npad == src%npad .and. &
            (dst%is_builder .eqv. src%is_builder) .and. &
            dst%depth_limit == src%depth_limit .and. &
            dst%alloc_strategy == src%alloc_strategy .and. &
            dst%segment_words == src%segment_words .and. &
            dst%next_words == src%next_words .and. &
            dst%traversal_words == src%traversal_words .and. &
            dst%traversal_limit == src%traversal_limit
      if (.not. yes) return
      yes = table_same(dst, src) .and. pads_same(dst, src) .and. &
            bytes_same(dst%arena_a, src%arena_a) .and. &
            bytes_same(dst%arena_b, src%arena_b) .and. &
            bytes_same(dst%overflow_spare, src%overflow_spare)
   end function same_snapshot

   subroutine capnp_message_assign(dst, src)
      type(capnp_message_t), intent(inout), target :: dst
      type(capnp_message_t), intent(in), target :: src
      type(capnp_message_t), target :: tmp
      integer :: stat
      integer(c_intptr_t) :: kept_id
      integer :: kept_gen
      kept_id = dst%assign_id
      kept_gen = dst%live_gen
      if (c_associated(c_loc(dst), c_loc(src))) return
      ! gfortran 13 passes a shallow temporary for dst = dst.
      ! fix_a is a component, so that temporary has a different address.
      ! The temporary still addresses the source arena allocation.
      if (dst%table_slot == 3 .and. src%table_slot == 3) then
         if (c_associated(c_loc(dst%fix_a), c_loc(src%fix_a))) return
         if (allocated(dst%arena_a) .and. allocated(src%arena_a)) then
            if (size(dst%arena_a, kind=int64) > 0_int64 .and. &
                size(src%arena_a, kind=int64) > 0_int64) then
               if (c_associated(c_loc(dst%arena_a), c_loc(src%arena_a))) return
            end if
         end if
         if (allocated(dst%arena_b) .and. allocated(src%arena_b)) then
            if (size(dst%arena_b, kind=int64) > 0_int64 .and. &
                size(src%arena_b, kind=int64) > 0_int64) then
               if (c_associated(c_loc(dst%arena_b), c_loc(src%arena_b))) return
            end if
         end if
      else if (dst%table_slot == 1 .and. src%table_slot == 1) then
         if (allocated(dst%slot_a) .and. allocated(src%slot_a)) then
            if (c_associated(c_loc(dst%slot_a), c_loc(src%slot_a))) return
         end if
      else if (dst%table_slot == 2 .and. src%table_slot == 2) then
         if (allocated(dst%slot_b) .and. allocated(src%slot_b)) then
            if (c_associated(c_loc(dst%slot_b), c_loc(src%slot_b))) return
         end if
      end if
      ! flang 20 and LFortran 0.71 pass a deep temporary for dst = dst.
      ! The temporary copies assign_id and the arena bytes, not the address.
      if (kept_id /= 0_c_intptr_t .and. kept_id == src%assign_id) then
         if (same_snapshot(dst, src)) return
      end if
      call message_duplicate(tmp, src, stat)
      if (stat /= 0) then
         call capnp_message_free(tmp)
         return
      end if
      ! The copy replaces dst before the previous value is freed.
      ! When the duplicate fails, the return above leaves dst unchanged.
      call capnp_desc_move(c_loc(dst), c_loc(tmp), int(storage_size(dst)/8, c_int64_t))
      call capnp_message_free(tmp)
      dst%assign_id = kept_id
      dst%live_gen = kept_gen
      call advance_live_gen(dst)
      if (dst%assign_id == 0_c_intptr_t) call stamp_assign_id(dst)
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
            allocate (dst%arena_a(0_int64:n64 - 1_int64), stat=stat)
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
            allocate (dst%arena_b(0_int64:n64 - 1_int64), stat=stat)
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
         if (ss(i)%pool_at >= 0_int64) cycle
         if (ss(i)%pool_chunk > 0 .and. .not. allocated(ss(i)%loose)) cycle
         cap = ss(i)%cap
         if (cap < 1_int64) cycle
         if (.not. allocated(ss(i)%loose) .and. .not. c_associated(ss(i)%raw)) cycle
         ! cap is the byte count the duplicate requests. A preload can
         ! reject this exact size. The destination raw was already cleared,
         ! so a failure here does not free the source block.
         call capnp_message_table(dst, ds)
         if (allocated(ds(i)%loose)) deallocate (ds(i)%loose)
         call capnp_message_table(dst, ds)
         ! The segment array element has no heap descriptor on LFortran
         ! 0.71.0. ALLOCATE of that null slot mallocs one and does not
         ! check the malloc. Seed it first so the byte allocate is the
         ! request that STAT can refuse.
         call loose_seed(ds(i), stat)
         if (stat /= 0) return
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

   subroutine capnp_message_free(msg)
      type(capnp_message_t), intent(inout) :: msg
      ! Deserialize calls this and does not call init.
      ! While assign_id is 0, flang 20 and LFortran 0.71 replace the segment table on reader = reader.
      if (msg%assign_id == 0_c_intptr_t) call stamp_assign_id(msg)
      call release_message(msg)
   end subroutine capnp_message_free

   ! gfortran 15 at -O3 inlines this body into capnp_message_free when the directive is absent.
   ! The assign_id test then moves the builder fast path 16 bytes off a 64 byte boundary.
   ! That build runs large build_scalars 4% slower.
   subroutine release_message(msg)
#if defined(__GNUC__) && (__GNUC__ >= 13)
      !GCC$ ATTRIBUTES NOINLINE :: release_message
#endif
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_message_t), intent(inout) :: msg
      integer :: i, nseg
      if (bump_fast(msg) .and. msg%npad == 0 .and. msg%nsegs <= 1) then
         if (msg%table_slot == 3) call reset_fix(msg)
         if (allocated(msg%slot_a)) deallocate (msg%slot_a)
         if (allocated(msg%slot_b)) deallocate (msg%slot_b)
         if (allocated(msg%arena_a)) deallocate (msg%arena_a)
         if (allocated(msg%arena_b)) deallocate (msg%arena_b)
         if (allocated(msg%overflow_spare)) deallocate (msg%overflow_spare)
         if (allocated(msg%pad_seg)) deallocate (msg%pad_seg)
         if (allocated(msg%pad_word)) deallocate (msg%pad_word)
         msg%npad = 0
         msg%table_slot = 0
         msg%arena_slot = 0
         msg%arena_end = 0_int64
         msg%bump_cap = -1_int64
         msg%bump_len = -1_int64
         msg%bump_gen = 0_int64
         msg%nsegs = 0
         msg%is_builder = .false.
         msg%traversal_words = CAPNP_DEFAULT_TRAVERSAL_WORDS
         msg%traversal_limit = CAPNP_DEFAULT_TRAVERSAL_WORDS
         msg%depth_limit = CAPNP_DEFAULT_DEPTH_LIMIT
         msg%alloc_strategy = CAPNP_ALLOC_GROW_HEURISTICALLY
         msg%segment_words = DEFAULT_FIRST_WORDS
         msg%next_words = DEFAULT_FIRST_WORDS
         call advance_live_gen(msg)
         return
      end if
      call capnp_message_table(msg, capnp__s1)
      if (associated(capnp__s1)) then
         nseg = size(capnp__s1)
         do i = 1, nseg
            if (allocated(capnp__s1(i)%loose)) then
               deallocate (capnp__s1(i)%loose)
               call capnp_message_table(msg, capnp__s1)
               if (.not. associated(capnp__s1)) exit
               if (i > size(capnp__s1)) exit
            end if
            if (capnp__s1(i)%owned .and. capnp__s1(i)%pool_at < 0_int64 .and. &
                capnp__s1(i)%pool_chunk == 0 .and. c_associated(capnp__s1(i)%raw)) &
               call capnp_bytes_free(capnp__s1(i)%raw)
         end do
      end if
      if (msg%table_slot == 3) call reset_fix(msg)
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
      msg%bump_cap = -1_int64
      msg%bump_len = -1_int64
      msg%bump_gen = 0_int64
      if (allocated(msg%pad_seg)) deallocate (msg%pad_seg)
      if (allocated(msg%pad_word)) deallocate (msg%pad_word)
      msg%npad = 0
      call advance_live_gen(msg)
   end subroutine release_message

   ! Zero nbytes at byte_off when the segment is a pooled arena run.
   ! Loose bytes, views, and overflow chunks return false.
   function fill_pooled(msg, seg_idx, byte_off, nbytes, zero) result(ok)
      type(capnp_message_t), intent(inout) :: msg
      integer, intent(in) :: seg_idx
      integer(int64), intent(in) :: byte_off, nbytes
      logical, intent(in), optional :: zero
      logical :: ok, do_zero
      integer(int64) :: at, cap, base, narena
      ok = .false.
      do_zero = .true.
      if (present(zero)) do_zero = zero
      if (seg_idx < 1 .or. byte_off < 0_int64 .or. nbytes < 0_int64) return
      if (msg%table_slot == 3) then
         if (seg_idx > size(msg%fix_a)) return
         if (.not. msg%fix_a(seg_idx)%owned) return
         if (msg%fix_a(seg_idx)%pool_chunk /= 0) return
         at = msg%fix_a(seg_idx)%pool_at
         cap = msg%fix_a(seg_idx)%cap
      else if (msg%table_slot == 1) then
         if (.not. allocated(msg%slot_a)) return
         if (seg_idx > size(msg%slot_a)) return
         if (.not. msg%slot_a(seg_idx)%owned) return
         if (msg%slot_a(seg_idx)%pool_chunk /= 0) return
         at = msg%slot_a(seg_idx)%pool_at
         cap = msg%slot_a(seg_idx)%cap
      else if (msg%table_slot == 2) then
         if (.not. allocated(msg%slot_b)) return
         if (seg_idx > size(msg%slot_b)) return
         if (.not. msg%slot_b(seg_idx)%owned) return
         if (msg%slot_b(seg_idx)%pool_chunk /= 0) return
         at = msg%slot_b(seg_idx)%pool_at
         cap = msg%slot_b(seg_idx)%cap
      else
         return
      end if
      if (at < 0_int64 .or. cap < nbytes) return
      if (byte_off > cap - nbytes) return
      base = at + byte_off
      if (msg%arena_slot == 1 .and. allocated(msg%arena_a)) then
         narena = size(msg%arena_a, kind=int64)
         if (nbytes > narena .or. base > narena - nbytes) return
         if (do_zero .and. nbytes > 0_int64) &
            call memset_arr(msg%arena_a, base, nbytes)
         ok = .true.
      else if (msg%arena_slot == 2 .and. allocated(msg%arena_b)) then
         narena = size(msg%arena_b, kind=int64)
         if (nbytes > narena .or. base > narena - nbytes) return
         if (do_zero .and. nbytes > 0_int64) &
            call memset_arr(msg%arena_b, base, nbytes)
         ok = .true.
      end if
   end function fill_pooled

   !> Allocate nwords words. Without from_seg, tries the last
   !> segment and otherwise appends one. With from_seg, follows
   !> MallocMessageBuilder: the pointer's own segment first (a near
   !> pointer), then the latest segment with a landing-pad word in front
   !> of the object, then a new segment whose first word is that pad.
   !> Returns the segment index and byte offset of the object.
   !> The object is zeroed unless zero is present and false.
   !> A false zero still leaves the landing pad zero.
   subroutine capnp_arena_alloc(msg, nwords, seg_idx, byte_off, err, from_seg, zero)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:), capnp__sb2(:)
      type(capnp_message_t), intent(inout) :: msg
      integer(int64), intent(in) :: nwords
      integer, intent(out) :: seg_idx
      integer(int64), intent(out) :: byte_off
      integer, intent(out) :: err
      integer, intent(in), optional :: from_seg
      logical, intent(in), optional :: zero
      integer(int64) :: need, cap, used, max_bytes
      logical :: force_new, do_zero, near_prefix, reused
      err = CAPNP_OK
      seg_idx = 0
      byte_off = 0_int64
      force_new = .false.
      do_zero = .true.
      if (present(zero)) do_zero = zero
      if (.not. msg%is_builder .or. nwords < 0_int64 .or. nwords > MAX_SEGMENT_WORDS) then
         err = CAPNP_ERR_ARG
         return
      end if
      need = nwords*CAPNP_WORD_BYTES
      max_bytes = MAX_SEGMENT_WORDS*CAPNP_WORD_BYTES
      ! from_seg 1 is this prefix. Both sides of .and. are evaluated,
      ! so an absent from_seg must not be read. A miss leaves the
      ! prefix in place when the object goes to a later segment.
      near_prefix = .false.
      if (bump_fast(msg) .and. msg%arena_slot == 1 .and. allocated(msg%arena_a)) then
         if (present(from_seg)) then
            near_prefix = from_seg == 1
         else
            near_prefix = msg%nsegs == 1
         end if
      end if
      if (near_prefix .and. msg%bump_len >= 0_int64 .and. &
          msg%bump_len <= msg%bump_cap) then
         if (msg%bump_len <= max_bytes .and. &
             need <= max_bytes - msg%bump_len .and. &
             need <= msg%bump_cap - msg%bump_len) then
            if (do_zero .and. need > 0_int64) &
               call memset_arr(msg%arena_a, msg%bump_len, need)
            byte_off = msg%bump_len
            msg%bump_len = msg%bump_len + need
            if (msg%table_slot == 3) then
               msg%fix_a(1)%len = msg%bump_len
            else if (msg%table_slot == 1 .and. allocated(msg%slot_a)) then
               msg%slot_a(1)%len = msg%bump_len
            else if (msg%table_slot == 2 .and. allocated(msg%slot_b)) then
               msg%slot_b(1)%len = msg%bump_len
            end if
            seg_idx = 1
            return
         end if
      end if
      if (present(from_seg)) then
         if (from_seg < 1 .or. from_seg > msg%nsegs) then
            err = CAPNP_ERR_SEGMENT
            return
         end if
         if (seg_try(msg, from_seg, nwords, byte_off, do_zero)) then
            seg_idx = from_seg
            return
         end if
         ! The object did not fit beside the pointer. The next try is one
         ! extra word so the landing pad can sit immediately in front.
         if (nwords < MAX_SEGMENT_WORDS .and. msg%nsegs >= 1) then
            if (seg_try(msg, msg%nsegs, nwords + 1_int64, byte_off, do_zero)) then
               seg_idx = msg%nsegs
               if (.not. do_zero) call zero_indexed(msg, seg_idx, byte_off, &
                                                     CAPNP_WORD_BYTES)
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
         if (associated(capnp__s1) .and. msg%nsegs >= 1 .and. &
             msg%nsegs <= size(capnp__s1)) then
            used = capnp__s1(msg%nsegs)%len
            if (used >= 0_int64 .and. used <= max_bytes .and. &
                need <= max_bytes - used .and. &
                fill_pooled(msg, msg%nsegs, used, need, do_zero)) then
               byte_off = used
               capnp__s1(msg%nsegs)%len = used + need
               seg_idx = msg%nsegs
               return
            end if
            associate (last => capnp__s1(msg%nsegs))
               call capnp_seg_view(last, capnp__sb1, msg)
               if (associated(capnp__sb1)) then
                  if (last%len >= 0_int64 .and. last%len <= max_bytes .and. &
                      need <= max_bytes - last%len .and. &
                      last%len + need <= size(capnp__sb1, kind=int64)) then
                     byte_off = last%len
                     if (do_zero .and. need > 0_int64) &
                        call capnp_memset(c_loc(capnp__sb1(byte_off)), 0_c_int, &
                                           int(need, c_size_t))
                     last%len = byte_off + need
                     seg_idx = msg%nsegs
                     return
                  end if
               end if
            end associate
         end if
      end if
      ! The new segment leads with the far-pointer landing pad, then the
      ! object. layout.c++ allocate() checks amount + 1 against the 29-bit
      ! cap and refuses it before calloc. 536870911 words would need
      ! 536870912 words with that pad.
      if (nwords >= MAX_SEGMENT_WORDS) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      cap = next_segment_bytes(msg, need + CAPNP_WORD_BYTES)
      call msg_append_segment(msg, cap, err, reused, clear=do_zero)
      if (err /= CAPNP_OK) return
      if (msg%alloc_strategy /= CAPNP_ALLOC_FIXED_SIZE) then
         call bump_next_words(msg, cap/CAPNP_WORD_BYTES)
      end if
      seg_idx = msg%nsegs
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(seg_idx), capnp__sb2, msg)
      if (.not. associated(capnp__sb2)) then
         msg%nsegs = msg%nsegs - 1
         seg_idx = 0
         err = CAPNP_ERR_ALLOC
         return
      end if
      if (size(capnp__sb2, kind=int64) < need + CAPNP_WORD_BYTES) then
         msg%nsegs = msg%nsegs - 1
         seg_idx = 0
         err = CAPNP_ERR_ALLOC
         return
      end if
      byte_off = CAPNP_WORD_BYTES
      if (reused) then
         if (do_zero) then
            call capnp_memset(c_loc(capnp__sb2(0_int64)), 0_c_int, &
                               int(need + CAPNP_WORD_BYTES, c_size_t))
         else
            call capnp_memset(c_loc(capnp__sb2(0_int64)), 0_c_int, &
                               int(CAPNP_WORD_BYTES, c_size_t))
         end if
      else if (.not. do_zero) then
         call capnp_memset(c_loc(capnp__sb2(0_int64)), 0_c_int, &
                           int(CAPNP_WORD_BYTES, c_size_t))
         if (size(capnp__sb2, kind=int64) > need + CAPNP_WORD_BYTES) &
            call capnp_memset(c_loc(capnp__sb2(need + CAPNP_WORD_BYTES)), 0_c_int, &
                              int(size(capnp__sb2, kind=int64) - need - CAPNP_WORD_BYTES, &
                                  c_size_t))
      end if
      capnp__s1(seg_idx)%len = need + CAPNP_WORD_BYTES
      capnp__s1(seg_idx)%far_pad = .true.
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
      integer(int64) :: need, used, cur_cap
      err = CAPNP_OK
      byte_off = 0_int64
      ! Growing a later segment does not move segment 1.
      if (seg_idx == 1) call drop_prefix(msg)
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
         cur_cap = 0_int64
         if (associated(capnp__sb1)) cur_cap = size(capnp__sb1, kind=int64)
         if (seg%len + need > cur_cap) then
            if (msg%alloc_strategy == CAPNP_ALLOC_FIXED_SIZE) then
               call seg_reserve(seg, seg%len + need, err, msg)
            else
               call seg_reserve(seg, capnp_grown_segment_bytes( &
                  cur_cap, seg%len + need), err, msg)
            end if
            if (err /= CAPNP_OK) return
         end if
         call capnp_seg_view(seg, capnp__sb1, msg)
         cur_cap = 0_int64
         if (associated(capnp__sb1)) cur_cap = size(capnp__sb1, kind=int64)
         if (need > 0_int64 .and. seg%len + need > cur_cap) then
            err = CAPNP_ERR_ALLOC
            return
         end if
         byte_off = seg%len
         if (need > 0_int64) then
            call capnp_seg_view(seg, capnp__sb1, msg)
            call capnp_memset(c_loc(capnp__sb1(seg%len)), 0_c_int, &
                               int(need, c_size_t))
            seg%len = seg%len + need
         end if
      end associate
   end subroutine capnp_arena_alloc_in


   !> Take nwords from the unused tail of segment seg_idx.
   !> ok is false when the tail is short. zero false leaves the bytes
   !> for a caller that overwrites them before a read.
   function capnp_arena_bump(msg, seg_idx, nwords, byte_off, zero) result(ok)
      type(capnp_message_t), intent(inout) :: msg
      integer, intent(in) :: seg_idx
      integer(int64), intent(in) :: nwords
      integer(int64), intent(out) :: byte_off
      logical, intent(in), optional :: zero
      logical :: ok, do_zero
      integer(int64) :: need, max_bytes
      ok = .false.
      byte_off = 0_int64
      do_zero = .true.
      if (present(zero)) do_zero = zero
      if (.not. msg%is_builder .or. seg_idx < 1 .or. seg_idx > msg%nsegs) return
      if (nwords < 0_int64 .or. nwords > MAX_SEGMENT_WORDS) return
      need = nwords*CAPNP_WORD_BYTES
      max_bytes = MAX_SEGMENT_WORDS*CAPNP_WORD_BYTES
      if (seg_idx == 1 .and. bump_fast(msg) .and. msg%arena_slot == 1 .and. &
          allocated(msg%arena_a) .and. msg%bump_len >= 0_int64 .and. &
          msg%bump_len <= msg%bump_cap .and. msg%bump_len <= max_bytes .and. &
          need <= max_bytes - msg%bump_len .and. &
          need <= msg%bump_cap - msg%bump_len) then
         if (do_zero .and. need > 0_int64) &
            call memset_arr(msg%arena_a, msg%bump_len, need)
         byte_off = msg%bump_len
         msg%bump_len = msg%bump_len + need
         if (msg%table_slot == 3) then
            msg%fix_a(1)%len = msg%bump_len
         else if (msg%table_slot == 1 .and. allocated(msg%slot_a)) then
            msg%slot_a(1)%len = msg%bump_len
         else if (msg%table_slot == 2 .and. allocated(msg%slot_b)) then
            msg%slot_b(1)%len = msg%bump_len
         end if
         ok = .true.
         return
      end if
      ok = seg_try(msg, seg_idx, nwords, byte_off, do_zero)
   end function capnp_arena_bump

   subroutine memset_arr(arr, off, nbytes)
      integer(int8), intent(inout), target :: arr(:)
      integer(int64), intent(in) :: off, nbytes
      integer(int64) :: at
      if (nbytes <= 0_int64) return
      ! off is a byte offset from the first element. An assumed-shape
      ! dummy does not keep a 0 lower bound, so arr(off) is the previous byte.
      at = int(lbound(arr, 1), int64) + off
      call capnp_memset(c_loc(arr(at)), 0_c_int, int(nbytes, c_size_t))
   end subroutine memset_arr

   subroutine zero_indexed(msg, seg_idx, off, nbytes)
      type(capnp_segment_t), pointer :: segs(:)
      integer(int8), pointer :: bytes(:)
      type(capnp_message_t), intent(inout) :: msg
      integer, intent(in) :: seg_idx
      integer(int64), intent(in) :: off, nbytes
      if (nbytes <= 0_int64) return
      call capnp_message_table(msg, segs)
      if (.not. associated(segs)) return
      if (seg_idx < 1 .or. seg_idx > size(segs)) return
      call capnp_seg_view(segs(seg_idx), bytes, msg)
      if (.not. associated(bytes)) return
      if (off < 0_int64) return
      if (nbytes > size(bytes, kind=int64)) return
      if (off > size(bytes, kind=int64) - nbytes) return
      call capnp_memset(c_loc(bytes(off)), 0_c_int, int(nbytes, c_size_t))
   end subroutine zero_indexed

   subroutine msg_append_segment(msg, cap_bytes, err, reused, clear)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_message_t), intent(inout) :: msg
      integer(int64), intent(in) :: cap_bytes
      integer, intent(out) :: err
      logical, intent(out), optional :: reused
      logical, intent(in), optional :: clear
      integer :: stat
      logical :: kept
      err = CAPNP_OK
      kept = .false.
      call capnp_message_table(msg, capnp__s1)
      if (.not. associated(capnp__s1)) then
         err = CAPNP_ERR_ALLOC
         if (present(reused)) reused = .false.
         return
      end if
      if (msg%nsegs < size(capnp__s1)) then
         associate (nxt => capnp__s1(msg%nsegs + 1))
            kept = nxt%owned .and. allocated(nxt%loose) .and. nxt%cap >= cap_bytes
         end associate
      end if
      if (msg%nsegs == size(capnp__s1)) then
         call table_grow(msg, stat)
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            if (present(reused)) reused = .false.
            return
         end if
         kept = .false.
      end if
      msg%nsegs = msg%nsegs + 1
      call capnp_message_table(msg, capnp__s1)
      call seg_reserve(capnp__s1(msg%nsegs), cap_bytes, err, msg, clear)
      if (err /= CAPNP_OK) then
         msg%nsegs = msg%nsegs - 1
         kept = .false.
      end if
      if (present(reused)) reused = kept
   end subroutine msg_append_segment

   !> Bytes for a segment that does not fit in the previous one.
   !> Fixed size repeats the preferred first-segment size (C++ 1.4.0),
   !> or the request when that preferred size is zero or too small.
   !> Heuristic growth keeps the historical default: at least twice the
   !> previous capacity, and at least the request, and never past the
   !> segment cap. The doubling is done in capnp_grown_segment_bytes so a
   !> large previous segment cannot overflow the signed size.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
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
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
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
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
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
   subroutine seg_reserve(seg, cap_bytes, err, msg, clear)
      type(capnp_segment_t), intent(inout), target :: seg
      integer(int64), intent(in) :: cap_bytes
      integer, intent(out) :: err
      type(capnp_message_t), intent(inout), optional :: msg
      logical, intent(in), optional :: clear
      if (present(msg)) then
         call arena_reserve(msg, seg, cap_bytes, err, clear)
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

   !> Take nwords from the unused tail of segment seg_idx. A zero-word
   !> request succeeds without moving the tail, including when the
   !> segment is full.
   !> The bytes are viewed from msg. A parent assignment copies the arena
   !> and leaves raw aimed at the source, so a view without msg writes
   !> that source, including after the source has been released.
   !> The segment is reached through msg, which this function updates.
   function seg_try(msg, seg_idx, nwords, byte_off, zero) result(ok)
      type(capnp_segment_t), pointer :: segs(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_message_t), intent(inout), target :: msg
      integer, intent(in) :: seg_idx
      integer(int64), intent(in) :: nwords
      integer(int64), intent(out) :: byte_off
      logical, intent(in) :: zero
      logical :: ok
      integer(int64) :: need, cap, used, max_bytes
      ok = .false.
      byte_off = 0_int64
      ! A miss must leave segment 1's prefix alone. The caller then
      ! opens another segment, and the first segment's bytes do not move.
      if (seg_idx == 1 .and. bump_fast(msg) .and. msg%arena_slot == 1 .and. &
          allocated(msg%arena_a) .and. nwords >= 0_int64 .and. &
          nwords <= MAX_SEGMENT_WORDS) then
         need = nwords*CAPNP_WORD_BYTES
         max_bytes = MAX_SEGMENT_WORDS*CAPNP_WORD_BYTES
         if (msg%bump_len >= 0_int64 .and. msg%bump_len <= msg%bump_cap .and. &
             msg%bump_len <= max_bytes .and. &
             (need == 0_int64 .or. &
              (need <= max_bytes - msg%bump_len .and. &
               need <= msg%bump_cap - msg%bump_len))) then
            if (zero .and. need > 0_int64) &
               call memset_arr(msg%arena_a, msg%bump_len, need)
            byte_off = msg%bump_len
            msg%bump_len = msg%bump_len + need
            if (msg%table_slot == 3) then
               msg%fix_a(1)%len = msg%bump_len
            else if (msg%table_slot == 1 .and. allocated(msg%slot_a)) then
               msg%slot_a(1)%len = msg%bump_len
            else if (msg%table_slot == 2 .and. allocated(msg%slot_b)) then
               msg%slot_b(1)%len = msg%bump_len
            end if
            ok = .true.
            return
         end if
      end if
      call capnp_message_table(msg, segs)
      if (.not. associated(segs)) return
      if (seg_idx < 1 .or. seg_idx > size(segs)) return
      call capnp_seg_view(segs(seg_idx), capnp__sb1, msg)
      if (.not. associated(capnp__sb1) .or. nwords < 0_int64) return
      need = nwords*CAPNP_WORD_BYTES
      call capnp_seg_view(segs(seg_idx), capnp__sb1, msg)
      cap = size(capnp__sb1, kind=int64)
      used = segs(seg_idx)%len
      if (used < 0_int64 .or. used > cap) return
      if (need > 0_int64) then
         max_bytes = MAX_SEGMENT_WORDS*CAPNP_WORD_BYTES
         if (used > max_bytes) return
         if (need > max_bytes - used) return
      end if
      if (need > cap - used) return
      byte_off = used
      call capnp_seg_view(segs(seg_idx), capnp__sb1, msg)
      if (zero .and. need > 0_int64) &
         call capnp_memset(c_loc(capnp__sb1(used)), 0_c_int, int(need, c_size_t))
      segs(seg_idx)%len = used + need
      if (seg_idx == 1 .and. bump_fast(msg)) msg%bump_len = segs(seg_idx)%len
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

   ! True when segment 1 still carries this message's prefix generation.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function bump_fast(msg) result(ok)
      type(capnp_message_t), intent(in) :: msg
      logical :: ok
      ok = .false.
      if (msg%bump_gen == 0_int64 .or. msg%bump_cap < 0_int64) return
      if (msg%table_slot == 3) then
         ok = msg%fix_a(1)%bump_at == msg%bump_gen
         return
      end if
      if (msg%table_slot == 1) then
         if (.not. allocated(msg%slot_a)) return
         if (size(msg%slot_a) < 1) return
         ok = msg%slot_a(1)%bump_at == msg%bump_gen
      else if (msg%table_slot == 2) then
         if (.not. allocated(msg%slot_b)) return
         if (size(msg%slot_b) < 1) return
         ok = msg%slot_b(1)%bump_at == msg%bump_gen
      end if
   end function bump_fast

   ! True when segment 1 is still arena_a at byte 0 with this length
   ! and capacity. A view or a loose block is not that prefix.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function bump_live(msg) result(ok)
      type(capnp_message_t), intent(in) :: msg
      logical :: ok
      integer(int64) :: n
      ok = .false.
      if (msg%bump_cap < CAPNP_WORD_BYTES .or. msg%bump_len < 0_int64) return
      if (msg%bump_len > msg%bump_cap) return
      if (msg%nsegs < 1) return
      if (msg%arena_slot /= 1 .or. .not. allocated(msg%arena_a)) return
      n = size(msg%arena_a, kind=int64)
      if (n < msg%bump_cap) return
      if (msg%table_slot == 3) then
         if (.not. msg%fix_a(1)%owned) return
         if (msg%fix_a(1)%pool_chunk /= 0) return
         if (msg%fix_a(1)%pool_at /= 0_int64) return
         if (msg%fix_a(1)%cap /= msg%bump_cap) return
         if (msg%fix_a(1)%len /= msg%bump_len) return
         ok = .true.
      else if (msg%table_slot == 1) then
         if (.not. allocated(msg%slot_a)) return
         if (size(msg%slot_a, kind=int64) < 1_int64) return
         if (.not. msg%slot_a(1)%owned) return
         if (msg%slot_a(1)%pool_chunk /= 0) return
         if (msg%slot_a(1)%pool_at /= 0_int64) return
         if (msg%slot_a(1)%cap /= msg%bump_cap) return
         if (msg%slot_a(1)%len /= msg%bump_len) return
         ok = .true.
      else if (msg%table_slot == 2) then
         if (.not. allocated(msg%slot_b)) return
         if (size(msg%slot_b, kind=int64) < 1_int64) return
         if (.not. msg%slot_b(1)%owned) return
         if (msg%slot_b(1)%pool_chunk /= 0) return
         if (msg%slot_b(1)%pool_at /= 0_int64) return
         if (msg%slot_b(1)%cap /= msg%bump_cap) return
         if (msg%slot_b(1)%len /= msg%bump_len) return
         ok = .true.
      end if
   end function bump_live

   !> Sum of segment lengths. Saturates at huge(int64) if the sum overflows.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function capnp_seg_len(msg, seg) result(n)
      type(capnp_message_t), intent(in) :: msg
      integer, intent(in) :: seg
      integer(int64) :: n
      n = 0_int64
      if (seg < 1) return
      if (seg == 1 .and. bump_fast(msg) .and. msg%bump_len >= 0_int64) then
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
      else if (msg%table_slot == 2) then
         if (.not. allocated(msg%slot_b)) return
         if (seg > size(msg%slot_b)) return
         n = msg%slot_b(seg)%len
      end if
   end function capnp_seg_len

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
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
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function capnp_host_count_ok(n, nbytes) result(ok)
      integer(int64), intent(in) :: n, nbytes
      logical :: ok
      ok = n >= 0_int64 .and. nbytes >= 0_int64 .and. n <= nbytes
   end function capnp_host_count_ok


   ! 0-based view of cap bytes at a byte offset. bytes is null when the
   ! slice does not fit in arr.
   subroutine arena_span(arr, off, cap, bytes)
      integer(int8), intent(in), target :: arr(:)
      integer(int64), intent(in) :: off, cap
      integer(int8), pointer, intent(out) :: bytes(:)
      integer(int64) :: n, lb, first
      bytes => null()
      if (cap < 1_int64 .or. off < 0_int64) return
      n = size(arr, kind=int64)
      if (off > n - cap) return
      lb = lbound(arr, dim=1, kind=int64)
      first = lb + off
      bytes(0_int64:cap - 1_int64) => arr(first:first + cap - 1_int64)
   end subroutine arena_span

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
      if (seg%pool_at < 0_int64 .and. allocated(seg%loose)) then
         if (size(seg%loose, kind=int64) >= 1_int64) bytes(0_int64:) => seg%loose
         return
      end if
      if (present(msg)) then
         if (seg%owned .and. seg%pool_at >= 0_int64 .and. seg%pool_chunk == 0) then
            if (msg%arena_slot == 1 .and. allocated(msg%arena_a)) then
               call arena_span(msg%arena_a, seg%pool_at, seg%cap, bytes)
               return
            else if (msg%arena_slot == 2 .and. allocated(msg%arena_b)) then
               call arena_span(msg%arena_b, seg%pool_at, seg%cap, bytes)
               return
            end if
         end if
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
      call loose_seed(held, stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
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
      seg%bump_at = 0_int64
      seg%raw = c_null_ptr
      seg%owned = .true.
      seg%pool_at = -1_int64
      seg%pool_chunk = 0
      seg%cap = cap_bytes
      if (free_old) call capnp_bytes_free(old_raw)
   end subroutine seg_set_storage


   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function round_words(nbytes) result(n)
      integer(int64), intent(in) :: nbytes
      integer(int64) :: n
      if (nbytes <= 0_int64) then
         n = 0_int64
      else
         n = (nbytes + 7_int64)/8_int64
      end if
   end function round_words

   ! Drop inline-table ownership. The slots themselves stay in the message.
   subroutine reset_fix(msg)
      type(capnp_message_t), intent(inout) :: msg
      integer :: i
      do i = 1, 2
         if (allocated(msg%fix_a(i)%loose)) deallocate (msg%fix_a(i)%loose)
         msg%fix_a(i)%raw = c_null_ptr
         msg%fix_a(i)%owned = .false.
         msg%fix_a(i)%cap = 0_int64
         msg%fix_a(i)%len = 0_int64
         msg%fix_a(i)%pool_at = -1_int64
         msg%fix_a(i)%pool_chunk = 0
         msg%fix_a(i)%far_pad = .false.
         msg%fix_a(i)%bump_at = 0_int64
      end do
   end subroutine reset_fix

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
      if (msg%bump_cap >= 0_int64) then
         if (.not. bump_live(msg)) then
            msg%bump_cap = -1_int64
            msg%bump_len = -1_int64
            msg%bump_gen = 0_int64
         end if
      end if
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
      if (allocated(msg%overflow_spare)) deallocate (msg%overflow_spare)
   end subroutine overflow_drop

   subroutine arena_drop(msg)
      type(capnp_message_t), intent(inout) :: msg
      if (allocated(msg%arena_a)) deallocate (msg%arena_a)
      if (allocated(msg%arena_b)) deallocate (msg%arena_b)
      call overflow_drop(msg)
      msg%arena_slot = 0
      msg%arena_end = 0_int64
   end subroutine arena_drop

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
   end subroutine pooled_base

   subroutine overflow_copy(dst, src, stat)
      type(capnp_message_t), intent(inout) :: dst
      type(capnp_message_t), intent(in) :: src
      integer, intent(out) :: stat
      stat = 0
      call overflow_drop(dst)
   end subroutine overflow_copy

   ! Bytes from an int8 allocatable to the scalar that follows it.
   ! That is the descriptor slot of overflow_spare and of loose.
   ! The measurement builds one local allocatable, so it is cached.
   function loose_desc_bytes() result(n)
      integer(c_int64_t) :: n
      integer(c_int64_t), save :: known = -1_c_int64_t
      if (known < 0_c_int64_t) known = loose_desc_measure()
      n = known
   end function loose_desc_bytes

   function loose_desc_measure() result(n)
      integer(c_int64_t) :: n
      type :: pair_t
         integer(int8), allocatable :: item(:)
         integer(c_int64_t) :: tail
      end type pair_t
      type(pair_t), target :: pair
      n = capnp_ptr_delta(c_loc(pair%tail), c_loc(pair))
   end function loose_desc_measure

   ! Seed the loose descriptor of one segment. A null pointer-sized slot
   ! gets an empty descriptor. A wider slot, or one that already holds a
   ! descriptor, is left untouched.
   subroutine loose_seed(seg, stat)
      type(capnp_segment_t), intent(inout), target :: seg
      integer, intent(out) :: stat
      integer(c_int64_t) :: desc_n
      type(c_ptr) :: slot
      integer(c_int) :: rc
      stat = 0
      desc_n = loose_desc_bytes()
      if (desc_n <= 0_c_int64_t) return
      if (desc_n /= int(storage_size(slot)/8, c_int64_t)) return
      slot = capnp_ptr_add(c_loc(seg%loose_tail), -desc_n)
      rc = capnp_seed_slot(slot, desc_n)
      if (rc /= 0) stat = 1
   end subroutine loose_seed

   ! Keep a descriptor in the spare. A null pointer-sized slot has none.
   ! A wider slot already holds one, so this leaves it untouched.
   subroutine spare_seed(msg, required, err)
      type(capnp_message_t), intent(inout), target :: msg
      logical, intent(in) :: required
      integer, intent(inout) :: err
      integer(c_int64_t) :: desc_n
      type(c_ptr) :: slot
      integer(c_int) :: rc
      desc_n = loose_desc_bytes()
      if (desc_n <= 0_c_int64_t) return
      if (desc_n /= int(storage_size(slot)/8, c_int64_t)) return
      slot = capnp_ptr_add(c_loc(msg%spare_tail), -desc_n)
      rc = capnp_seed_slot(slot, desc_n)
      if (required .and. rc /= 0) err = CAPNP_ERR_ALLOC
   end subroutine spare_seed

   subroutine spare_fields_save(msg, snap)
      type(capnp_message_t), intent(in) :: msg
      type(spare_fields_t), intent(out) :: snap
      snap%table_slot = msg%table_slot
      snap%arena_slot = msg%arena_slot
      snap%arena_end = msg%arena_end
      snap%bump_len = msg%bump_len
      snap%bump_cap = msg%bump_cap
      snap%bump_gen = msg%bump_gen
      snap%spare_tail = msg%spare_tail
      snap%nsegs = msg%nsegs
      snap%is_builder = msg%is_builder
      snap%traversal_words = msg%traversal_words
      snap%traversal_limit = msg%traversal_limit
      snap%depth_limit = msg%depth_limit
      snap%alloc_strategy = msg%alloc_strategy
      snap%segment_words = msg%segment_words
      snap%next_words = msg%next_words
      snap%npad = msg%npad
      snap%has_slot_a = allocated(msg%slot_a)
      snap%has_slot_b = allocated(msg%slot_b)
      snap%has_arena_a = allocated(msg%arena_a)
      snap%has_arena_b = allocated(msg%arena_b)
      snap%has_pad_seg = allocated(msg%pad_seg)
      snap%has_pad_word = allocated(msg%pad_word)
      snap%assign_id = msg%assign_id
   end subroutine spare_fields_save

   ! True when allocate of overflow_spare left every other field alone.
   ! overflow_spare itself is the component that becomes allocated.
   function spare_fields_same(msg, snap) result(same)
      type(capnp_message_t), intent(in) :: msg
      type(spare_fields_t), intent(in) :: snap
      logical :: same
      same = snap%table_slot == msg%table_slot .and. &
             snap%arena_slot == msg%arena_slot .and. &
             snap%arena_end == msg%arena_end .and. &
             snap%bump_len == msg%bump_len .and. &
             snap%bump_cap == msg%bump_cap .and. &
             snap%bump_gen == msg%bump_gen .and. &
             snap%spare_tail == msg%spare_tail .and. &
             snap%nsegs == msg%nsegs .and. &
             (snap%is_builder .eqv. msg%is_builder) .and. &
             snap%traversal_words == msg%traversal_words .and. &
             snap%traversal_limit == msg%traversal_limit .and. &
             snap%depth_limit == msg%depth_limit .and. &
             snap%alloc_strategy == msg%alloc_strategy .and. &
             snap%segment_words == msg%segment_words .and. &
             snap%next_words == msg%next_words .and. &
             snap%npad == msg%npad .and. &
             (snap%has_slot_a .eqv. allocated(msg%slot_a)) .and. &
             (snap%has_slot_b .eqv. allocated(msg%slot_b)) .and. &
             (snap%has_arena_a .eqv. allocated(msg%arena_a)) .and. &
             (snap%has_arena_b .eqv. allocated(msg%arena_b)) .and. &
             (snap%has_pad_seg .eqv. allocated(msg%pad_seg)) .and. &
             (snap%has_pad_word .eqv. allocated(msg%pad_word)) .and. &
             snap%assign_id == msg%assign_id
   end function spare_fields_same

   ! Swap the whole descriptor of msg%overflow_spare with the whole
   ! descriptor of seg%loose. The slot ends at spare_tail and at loose_tail.
   ! A pointer-sized heap descriptor does not change the slot when the
   ! allocatable is allocated, so the swap is not gated on a byte difference.
   subroutine loose_swap(msg, seg, ok)
      type(capnp_message_t), intent(inout), target :: msg
      type(capnp_segment_t), intent(inout), target :: seg
      logical, intent(out) :: ok
      integer(c_int64_t) :: spare_at, seg_at, desc_n
      integer(c_int64_t) :: spare_off, loose_off
      ok = .false.
      desc_n = loose_desc_bytes()
      if (desc_n <= 0_c_int64_t) return
      spare_off = capnp_ptr_delta(c_loc(msg%spare_tail), c_loc(msg))
      loose_off = capnp_ptr_delta(c_loc(seg%loose_tail), c_loc(seg))
      spare_at = spare_off - desc_n
      seg_at = loose_off - desc_n
      if (spare_at < 0_c_int64_t .or. seg_at < 0_c_int64_t) return
      call capnp_desc_span(c_loc(msg), spare_at, c_loc(seg), seg_at, desc_n)
      ok = .true.
   end subroutine loose_swap

   !> Copy n bytes. A Fortran section assignment allocates a temporary.
   subroutine copy_span(dst, dst_off, src, src_off, n)
      type(c_ptr), intent(in) :: dst, src
      integer(int64), intent(in) :: dst_off, src_off, n
      if (n < 1_int64) return
      if (.not. c_associated(dst) .or. .not. c_associated(src)) return
      call capnp_memcpy(capnp_ptr_add(dst, dst_off), capnp_ptr_add(src, src_off), &
                        int(n, c_size_t))
   end subroutine copy_span

   subroutine overflow_place(msg, seg, cap_bytes, need, view, view_len, err, clear)
      type(capnp_message_t), intent(inout), target :: msg
      type(capnp_segment_t), intent(inout), target :: seg
      integer(int64), intent(in) :: cap_bytes, need, view_len
      logical, intent(in) :: view
      integer, intent(out) :: err
      logical, intent(in), optional :: clear
      type(c_ptr) :: grown
      type(spare_fields_t) :: snap
      integer(int64) :: nw, copy_n, nbytes
      integer :: stat
      logical :: ok, do_clear
      err = CAPNP_OK
      do_clear = .true.
      if (present(clear)) do_clear = clear
      nw = round_words(need)
      if (nw < 1_int64) nw = 1_int64
      call overflow_drop(msg)
      call spare_seed(msg, .true., err)
      if (err /= CAPNP_OK) return
      call spare_fields_save(msg, snap)
      allocate (msg%overflow_spare(0:8_int64*nw - 1_int64), stat=stat)
      if (stat /= 0 .or. .not. allocated(msg%overflow_spare)) then
         call overflow_drop(msg)
         err = CAPNP_ERR_ALLOC
         return
      end if
      ! The allocate is the step the snapshot watches. Compare before
      ! this routine reads or writes any other component.
      if (.not. spare_fields_same(msg, snap)) then
         call overflow_drop(msg)
         err = CAPNP_ERR_ALLOC
         return
      end if
      copy_n = 0_int64
      if (seg%owned .and. seg%pool_at >= 0_int64) then
         copy_n = min(seg%cap, 8_int64*nw)
      else if (view) then
         copy_n = min(view_len, 8_int64*nw)
      else if (seg%owned .and. seg%pool_at < 0_int64 .and. allocated(seg%loose)) then
         copy_n = min(size(seg%loose, kind=int64), 8_int64*nw)
         if (seg%cap >= 0_int64) copy_n = min(copy_n, seg%cap)
         ! A parked segment has len 0. Copying its old capacity would
         ! put those bytes back on top of the cleared block.
         if (seg%len > 0_int64) then
            copy_n = min(copy_n, seg%len)
         else
            copy_n = 0_int64
         end if
      else if (seg%owned .and. c_associated(seg%raw)) then
         copy_n = min(seg%cap, 8_int64*nw)
      end if
      if (do_clear .or. copy_n > 0_int64) &
         call capnp_memset(c_loc(msg%overflow_spare(0_int64)), 0_c_int, &
                           int(8_int64*nw, c_size_t))
      if (copy_n > 0_int64) then
         if (seg%owned .and. seg%pool_at >= 0_int64) then
            call pooled_base(msg, seg%pool_chunk, grown, nbytes)
            if (c_associated(grown)) &
               call capnp_memcpy(c_loc(msg%overflow_spare(0_int64)), &
                                 capnp_ptr_add(grown, seg%pool_at), int(copy_n, c_size_t))
         else if (allocated(seg%loose)) then
            call capnp_memcpy(c_loc(msg%overflow_spare(0_int64)), &
                              c_loc(seg%loose(0_int64)), int(copy_n, c_size_t))
         else if (c_associated(seg%raw)) then
            call capnp_memcpy(c_loc(msg%overflow_spare(0_int64)), seg%raw, &
                              int(copy_n, c_size_t))
         end if
      end if
      grown = c_null_ptr
      if (seg%owned .and. seg%pool_at < 0_int64 .and. c_associated(seg%raw)) grown = seg%raw
      if (.not. spare_fields_same(msg, snap)) then
         call overflow_drop(msg)
         err = CAPNP_ERR_ALLOC
         return
      end if
      call loose_swap(msg, seg, ok)
      if (.not. ok) then
         call overflow_drop(msg)
         err = CAPNP_ERR_ALLOC
         return
      end if
      seg%raw = c_null_ptr
      seg%pool_chunk = 1
      seg%pool_at = -1_int64
      if (seg%cap < cap_bytes) seg%cap = cap_bytes
      seg%owned = .true.
      call overflow_drop(msg)
      ! The swap may have moved the only descriptor onto the segment.
      ! Replace it so the next allocate does not build one unchecked.
      ! The bytes are already in loose, so a failed replacement is not
      ! an allocation failure of this segment.
      call spare_seed(msg, .false., err)
      if (c_associated(grown)) call capnp_bytes_free(grown)
   end subroutine overflow_place

   subroutine arena_bytes(msg, base, nbytes)
      type(capnp_message_t), intent(in) :: msg
      type(c_ptr), intent(out) :: base
      integer(int64), intent(out) :: nbytes
      base = c_null_ptr
      nbytes = 0_int64
      if (msg%arena_slot == 1 .and. allocated(msg%arena_a)) then
         nbytes = size(msg%arena_a, kind=int64)
         call arena_slot_base(msg%arena_a, base)
      else if (msg%arena_slot == 2 .and. allocated(msg%arena_b)) then
         nbytes = size(msg%arena_b, kind=int64)
         call arena_slot_base(msg%arena_b, base)
      end if
   end subroutine arena_bytes

   subroutine raw_from(base, off, raw)
      type(c_ptr), intent(in) :: base
      integer(int64), intent(in) :: off
      type(c_ptr), intent(out) :: raw
      raw = capnp_ptr_add(base, int(off, c_int64_t))
   end subroutine raw_from

   ! Address of a segment descriptor. The argument is a target dummy, so
   ! c_loc is legal even when the actual is an array element that cannot
   ! itself carry the target attribute. The address is turned into an
   ! integer because LFortran does not compare c_ptr values with ==.
   function seg_addr(seg) result(addr)
      type(capnp_segment_t), intent(in), target :: seg
      integer(c_intptr_t) :: addr
      addr = int(capnp_ptr_delta(c_loc(seg), c_null_ptr), c_intptr_t)
   end function seg_addr

   function same_segment(a, b) result(same)
      type(capnp_segment_t), intent(in), target :: a, b
      logical :: same
      same = seg_addr(a) == seg_addr(b)
   end function same_segment


   subroutine arena_slot_base(arr, base)
      integer(int8), intent(in), target :: arr(:)
      type(c_ptr), intent(out) :: base
      integer(int64) :: n
      base = c_null_ptr
      ! The element count is the byte count. A default integer narrows a
      ! count past huge(0) and then drops the base.
      n = size(arr, kind=int64)
      if (n > 0_int64) base = c_loc(arr(lbound(arr, 1)))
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
   subroutine arena_reserve(msg, seg, cap_bytes, err, clear)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_message_t), intent(inout) :: msg
      type(capnp_segment_t), intent(inout), target :: seg
      integer(int64), intent(in) :: cap_bytes
      integer, intent(out) :: err
      logical, intent(in), optional :: clear
      integer :: i, stat
      integer(int64) :: need, live, pos, old_off, copy_n, cap_i, view_len
      integer(int64) :: nw
      integer(int64) :: nbytes
      type(c_ptr) :: base, old_base, dest_raw
      logical :: found, last, view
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

      ! First owned segment: nothing to copy and no arena to scan.
      if (.not. c_associated(old_base) .and. msg%arena_slot == 0 .and. &
          .not. view .and. seg%pool_at < 0_int64 .and. &
          .not. allocated(seg%loose) .and. .not. c_associated(seg%raw)) then
         nw = round_words(need)
         if (nw < 1_int64) nw = 1_int64
         allocate (msg%arena_a(0_int64:8_int64*nw - 1_int64), stat=stat)
         if (stat /= 0 .or. .not. allocated(msg%arena_a)) then
            if (allocated(msg%arena_a)) deallocate (msg%arena_a)
            err = CAPNP_ERR_ALLOC
            return
         end if
         call arena_slot_base(msg%arena_a, base)
         seg%pool_at = 0_int64
         seg%pool_chunk = 0
         seg%raw = base
         if (seg%cap < cap_bytes) seg%cap = cap_bytes
         seg%owned = .true.
         msg%arena_end = need
         msg%arena_slot = 1
         call drop_prefix(msg)
         return
      end if

      if (c_associated(old_base)) then
         if (.not. (seg%owned .and. seg%pool_at >= 0_int64 .and. seg%pool_chunk == 0)) then
            if (reserves_seg1(msg, seg)) call drop_prefix(msg)
            call overflow_place(msg, seg, cap_bytes, need, view, view_len, err, clear)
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
            if (reserves_seg1(msg, seg) .and. seg%pool_at == 0_int64 .and. &
                msg%bump_gen /= 0_int64) msg%bump_cap = seg%cap
            return
         end if
      end if

      if (c_associated(old_base)) then
         if (reserves_seg1(msg, seg)) call drop_prefix(msg)
         call overflow_place(msg, seg, cap_bytes, need, view, view_len, err, clear)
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
         allocate (msg%arena_b(0_int64:8_int64*nw - 1_int64), stat=stat)
         if (stat /= 0 .or. .not. allocated(msg%arena_b)) then
            if (allocated(msg%arena_b)) deallocate (msg%arena_b)
            err = CAPNP_ERR_ALLOC
            return
         end if
         call arena_slot_base(msg%arena_b, base)
      else
         if (allocated(msg%arena_a)) deallocate (msg%arena_a)
         allocate (msg%arena_a(0_int64:8_int64*nw - 1_int64), stat=stat)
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
            if (c_associated(old_base) .and. copy_n > 0_int64) &
               call copy_span(base, pos, old_base, capnp__s1(i)%pool_at, copy_n)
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
         if (seg%owned .and. old_off >= 0_int64 .and. c_associated(old_base)) then
            call copy_span(base, pos, old_base, old_off, copy_n)
         else if (allocated(seg%loose)) then
            call capnp_memcpy(capnp_ptr_add(base, pos), c_loc(seg%loose(0_int64)), &
                              int(copy_n, c_size_t))
         else if (c_associated(seg%raw)) then
            call copy_span(base, pos, seg%raw, 0_int64, copy_n)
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
      if (reserves_seg1(msg, seg)) then
         if (seg%pool_at == 0_int64 .and. seg%pool_chunk == 0 .and. &
             msg%bump_gen /= 0_int64) then
            msg%bump_cap = seg%cap
            if (msg%bump_len > seg%cap) msg%bump_len = seg%len
         else
            call drop_prefix(msg)
         end if
      end if
   end subroutine arena_reserve

   subroutine drop_prefix(msg)
      type(capnp_message_t), intent(inout) :: msg
      msg%bump_cap = -1_int64
      msg%bump_len = -1_int64
      msg%bump_gen = 0_int64
   end subroutine drop_prefix

   logical function reserves_seg1(msg, seg) result(yes)
      type(capnp_segment_t), pointer :: segs(:)
      type(capnp_message_t), intent(in) :: msg
      type(capnp_segment_t), intent(in), target :: seg
      yes = .false.
      if (msg%nsegs < 1) return
      call capnp_message_table(msg, segs)
      if (.not. associated(segs)) return
      if (size(segs) < 1) return
      yes = same_segment(segs(1), seg)
   end function reserves_seg1

end module capnp_arena

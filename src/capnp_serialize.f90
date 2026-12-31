!> Stream framing: the segment table followed by segment contents, per
!> https://capnproto.org/encoding.html#serialization-over-a-stream
!>
!>   u32          segment count - 1
!>   u32 x count  segment sizes in words
!>   (u32 pad to an 8-byte boundary when count is even)
!>   segments, concatenated
module capnp_serialize
   use, intrinsic :: iso_c_binding, only: c_ptr, c_loc, c_null_ptr, c_associated, c_int, &
                                         c_size_t
   use capnp_kinds
   use capnp_endian, only: cp_get_i32, cp_put_i32
   use capnp_arena, only: capnp_message_t, capnp_segment_t, &
                          capnp_message_free, capnp_message_table, &
                          capnp_seg_bytes, capnp_seg_view, capnp_seg_reserve, &
                          capnp_seg_len
   implicit none
   private

   interface
      subroutine capnp_bytes_free(p) bind(c, name="capnp_bytes_free")
         import :: c_ptr
         type(c_ptr), value :: p
      end subroutine capnp_bytes_free

      function capnp_empty_count() bind(c, name="capnp_empty_count") result(n)
         import :: c_int
         integer(c_int) :: n
      end function capnp_empty_count

      subroutine capnp_unit_lock() bind(c, name="capnp_unit_lock")
      end subroutine capnp_unit_lock

      subroutine capnp_unit_unlock() bind(c, name="capnp_unit_unlock")
      end subroutine capnp_unit_unlock

      subroutine capnp_memcpy(dst, src, n) bind(c, name="memcpy")
         import :: c_ptr, c_size_t
         type(c_ptr), value :: dst, src
         integer(c_size_t), value :: n
      end subroutine capnp_memcpy
   end interface

   public :: capnp_serialize_bytes, capnp_deserialize_bytes
   public :: capnp_deserialize_view
   public :: capnp_write_file, capnp_read_file

contains

   !> Frame a message into a flat byte buffer.
   subroutine capnp_serialize_bytes(msg, bytes, err)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_message_t), intent(in) :: msg
      integer(int8), allocatable, intent(out), target :: bytes(:)
      integer, intent(out) :: err
      integer(int64) :: header_bytes, total, pos, n, nsegs64
      integer :: i, stat
      err = CAPNP_OK
      nsegs64 = int(msg%nsegs, int64)
      if (nsegs64 < 1_int64 .or. nsegs64 > 4294967296_int64) then
         err = CAPNP_ERR_ARG
         return
      end if
      header_bytes = ((nsegs64 + 1_int64)*4_int64 + 7_int64)/8_int64*8_int64
      total = header_bytes
      do i = 1, msg%nsegs
         n = capnp_seg_len(msg, i)
         if (n < 0_int64 .or. mod(n, CAPNP_WORD_BYTES) /= 0_int64) then
            err = CAPNP_ERR_ARG
            return
         end if
         if (n/CAPNP_WORD_BYTES > 4294967295_int64) then
            err = CAPNP_ERR_FRAMING
            return
         end if
         if (n > 0_int64) then
            call capnp_message_table(msg, capnp__s1)
            call capnp_seg_view(capnp__s1(i), capnp__sb1, msg)
            if (.not. associated(capnp__sb1) .or. &
                lbound(capnp__sb1, 1, kind=int64) > 0_int64 .or. &
                ubound(capnp__sb1, 1, kind=int64) < n - 1_int64) then
               err = CAPNP_ERR_ARG
               return
            end if
         end if
         if (n > huge(0_int64) - total) then
            err = CAPNP_ERR_ALLOC
            return
         end if
         total = total + n
      end do
      allocate (bytes(0:total - 1), stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      ! An even segment count leaves four zero bytes after the sizes.
      ! An odd segment count fills the header exactly.
      ! The loop below assigns each segment's bytes.
      bytes(0:header_bytes - 1) = 0_int8
      call cp_put_i32(bytes, 0_int64, u32_wire(nsegs64 - 1_int64))
      do i = 1, msg%nsegs
         call cp_put_i32(bytes, int(i, int64)*4_int64, &
                         u32_wire(capnp_seg_len(msg, i)/CAPNP_WORD_BYTES))
      end do
      pos = header_bytes
      do i = 1, msg%nsegs
         n = capnp_seg_len(msg, i)
         call capnp_message_table(msg, capnp__s1)
         call capnp_seg_view(capnp__s1(i), capnp__sb1, msg)
         if (n > 0_int64) &
            call capnp_memcpy(c_loc(bytes(pos)), c_loc(capnp__sb1(0_int64)), &
                              int(n, c_size_t))
         pos = pos + n
      end do
   end subroutine capnp_serialize_bytes

   !> Parse a framed byte buffer into a reader message (segments copied).
   !> options sets the traversal budget and nesting limit. Explicit
   !> traversal_words and depth_limit override the matching field.
   subroutine capnp_deserialize_bytes(bytes, msg, err, traversal_words, depth_limit, options)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      integer(int8), intent(in) :: bytes(0:)
      type(capnp_message_t), intent(inout) :: msg
      integer, intent(out) :: err
      integer(int64), intent(in), optional :: traversal_words
      integer, intent(in), optional :: depth_limit
      type(capnp_reader_options_t), intent(in), optional :: options
      integer(int64) :: pos, n, nwords
      integer :: i, nsegs, stat
      integer(c_int) :: n_empty
      call capnp_message_free(msg)
      if (size(bytes, kind=int64) == 0_int64) then
         if (present(options)) then
            msg%traversal_words = options%traversal_words
            msg%depth_limit = options%nesting_limit
         end if
         if (present(traversal_words)) msg%traversal_words = traversal_words
         msg%traversal_limit = msg%traversal_words
         if (present(depth_limit)) msg%depth_limit = depth_limit
         msg%is_builder = .false.
         msg%nsegs = 0
         n_empty = capnp_empty_count()
         allocate (msg%slot_a(n_empty), stat=stat)
         ! A failed zero-length allocate can leave the table
         ! unallocated and still report stat 0.
         if (stat /= 0 .or. .not. allocated(msg%slot_a)) then
            err = CAPNP_ERR_ALLOC
            return
         end if
         msg%table_slot = 1
         call bind_live_table(msg)
         call capnp_message_table(msg, capnp__s1)
         if (.not. associated(capnp__s1)) then
            err = CAPNP_ERR_ALLOC
            return
         end if
         err = CAPNP_OK
         return
      end if
      call parse_header(bytes, nsegs, pos, err)
      if (err /= CAPNP_OK) return
      if (present(options)) then
         msg%traversal_words = options%traversal_words
         msg%depth_limit = options%nesting_limit
      end if
      if (present(traversal_words)) msg%traversal_words = traversal_words
      msg%traversal_limit = msg%traversal_words
      if (present(depth_limit)) msg%depth_limit = depth_limit
      msg%is_builder = .false.
      msg%nsegs = nsegs
      allocate (msg%slot_a(nsegs), stat=stat)
      if (stat /= 0 .or. .not. allocated(msg%slot_a)) then
         err = CAPNP_ERR_ALLOC
         msg%nsegs = 0
         return
      end if
      msg%table_slot = 1
      call bind_live_table(msg)
      call capnp_message_table(msg, capnp__s1)
      if (.not. associated(capnp__s1)) then
         err = CAPNP_ERR_ALLOC
         call release_partial(msg, 0)
         return
      end if
      do i = 1, nsegs
         nwords = wire_u32(cp_get_i32(bytes, int(i, int64)*4_int64))
         n = nwords*CAPNP_WORD_BYTES
         if (pos > size(bytes, kind=int64) .or. n > size(bytes, kind=int64) - pos) then
            err = CAPNP_ERR_FRAMING
            call release_partial(msg, i - 1)
            return
         end if
         call capnp_message_table(msg, capnp__s1)
         call capnp_seg_reserve(capnp__s1(i), max(n, 8_int64), err, msg)
         if (err /= CAPNP_OK) then
            call release_partial(msg, i - 1)
            return
         end if
         call capnp_message_table(msg, capnp__s1)
         call capnp_seg_view(capnp__s1(i), capnp__sb1, msg)
         capnp__sb1 = 0_int8
         call capnp_message_table(msg, capnp__s1)
         call capnp_seg_view(capnp__s1(i), capnp__sb1, msg)
         if (n > 0_int64) capnp__sb1(0:n - 1) = bytes(pos:pos + n - 1)
         call capnp_message_table(msg, capnp__s1)
         capnp__s1(i)%len = n
         pos = pos + n
      end do
      ! A single owned prefix is the same arena word the builder fast path uses.
      call capnp_message_table(msg, capnp__s1)
      if (associated(capnp__s1) .and. msg%nsegs >= 1 .and. msg%arena_slot == 1 .and. &
          allocated(msg%arena_a)) then
         if (capnp__s1(1)%owned .and. capnp__s1(1)%pool_chunk == 0 .and. &
             capnp__s1(1)%pool_at == 0_int64) then
            msg%bump_cap = capnp__s1(1)%cap
            msg%bump_len = capnp__s1(1)%len
            msg%bump_gen = 1_int64
            capnp__s1(1)%bump_at = 1_int64
         end if
      end if
   end subroutine capnp_deserialize_bytes

   !> Zero-copy variant (capn_init_mem parity): segments alias slices of the
   !> caller's buffer. The actual argument must be a whole target array
   !> (not an array section) and must outlive the message; a section actual
   !> leaves the segment pointers undefined on return (Fortran 2018 15.5.2.4).
   !> A non-contiguous actual gives CAPNP_ERR_ARG.
   !> The message is a reader; builders always own their storage.
   subroutine capnp_deserialize_view(bytes, msg, err, traversal_words, depth_limit, options)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), intent(in), target :: bytes(0:)
      type(capnp_message_t), intent(inout) :: msg
      integer, intent(out) :: err
      integer(int64), intent(in), optional :: traversal_words
      integer, intent(in), optional :: depth_limit
      type(capnp_reader_options_t), intent(in), optional :: options
      integer(int64) :: pos, n, nwords
      integer :: i, nsegs, stat
      integer(c_int) :: n_empty
      call capnp_message_free(msg)
      ! Each segment is an address in bytes plus a length, which holds the
      ! elements of bytes only when they are contiguous. A buffer of 0 or 1
      ! elements always is, which some compilers report only for a unit stride.
      if (size(bytes, kind=int64) > 1_int64 .and. .not. is_contiguous(bytes)) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (size(bytes, kind=int64) == 0_int64) then
         if (present(options)) then
            msg%traversal_words = options%traversal_words
            msg%depth_limit = options%nesting_limit
         end if
         if (present(traversal_words)) msg%traversal_words = traversal_words
         msg%traversal_limit = msg%traversal_words
         if (present(depth_limit)) msg%depth_limit = depth_limit
         msg%is_builder = .false.
         msg%nsegs = 0
         n_empty = capnp_empty_count()
         allocate (msg%slot_a(n_empty), stat=stat)
         ! A failed zero-length allocate can leave the table
         ! unallocated and still report stat 0.
         if (stat /= 0 .or. .not. allocated(msg%slot_a)) then
            err = CAPNP_ERR_ALLOC
            return
         end if
         msg%table_slot = 1
         call bind_live_table(msg)
         call capnp_message_table(msg, capnp__s1)
         if (.not. associated(capnp__s1)) then
            err = CAPNP_ERR_ALLOC
            return
         end if
         err = CAPNP_OK
         return
      end if
      call parse_header(bytes, nsegs, pos, err)
      if (err /= CAPNP_OK) return
      if (present(options)) then
         msg%traversal_words = options%traversal_words
         msg%depth_limit = options%nesting_limit
      end if
      if (present(traversal_words)) msg%traversal_words = traversal_words
      msg%traversal_limit = msg%traversal_words
      if (present(depth_limit)) msg%depth_limit = depth_limit
      msg%is_builder = .false.
      msg%nsegs = nsegs
      allocate (msg%slot_a(nsegs), stat=stat)
      if (stat /= 0 .or. .not. allocated(msg%slot_a)) then
         err = CAPNP_ERR_ALLOC
         msg%nsegs = 0
         return
      end if
      msg%table_slot = 1
      call bind_live_table(msg)
      call capnp_message_table(msg, capnp__s1)
      if (.not. associated(capnp__s1)) then
         err = CAPNP_ERR_ALLOC
         call release_partial(msg, 0)
         return
      end if
      do i = 1, nsegs
         nwords = wire_u32(cp_get_i32(bytes, int(i, int64)*4_int64))
         n = nwords*CAPNP_WORD_BYTES
         if (pos > size(bytes, kind=int64) .or. n > size(bytes, kind=int64) - pos) then
            err = CAPNP_ERR_FRAMING
            call release_partial(msg, i - 1)
            return
         end if
         if (n > 0_int64) then
            call capnp_message_table(msg, capnp__s1)
            capnp__s1(i)%raw = c_loc(bytes(pos))
            call capnp_message_table(msg, capnp__s1)
            capnp__s1(i)%cap = n
         else
            call capnp_message_table(msg, capnp__s1)
            capnp__s1(i)%raw = c_null_ptr
            call capnp_message_table(msg, capnp__s1)
            capnp__s1(i)%cap = 0_int64
         end if
         call capnp_message_table(msg, capnp__s1)
         capnp__s1(i)%owned = .false.
         call capnp_message_table(msg, capnp__s1)
         capnp__s1(i)%len = n
         pos = pos + n
      end do
   end subroutine capnp_deserialize_view

   !> Validate the segment table; nsegs and the first content byte out.
   subroutine parse_header(bytes, nsegs, content_pos, err)
      integer(int8), intent(in) :: bytes(0:)
      integer, intent(out) :: nsegs
      integer(int64), intent(out) :: content_pos
      integer, intent(out) :: err
      integer(int64) :: nsegs64
      err = CAPNP_OK
      nsegs = 0
      content_pos = 0_int64
      if (size(bytes, kind=int64) < 8_int64) then
         err = CAPNP_ERR_FRAMING
         return
      end if
      nsegs64 = wire_u32(cp_get_i32(bytes, 0_int64)) + 1_int64
      if (nsegs64 < 1_int64 .or. nsegs64 > int(huge(nsegs), int64)) then
         err = CAPNP_ERR_FRAMING
         return
      end if
      nsegs = int(nsegs64)
      content_pos = ((1_int64 + nsegs64)*4_int64 + 7_int64)/8_int64*8_int64
      if (size(bytes, kind=int64) < content_pos) then
         err = CAPNP_ERR_FRAMING
         nsegs = 0
      end if
   end subroutine parse_header

   subroutine capnp_write_file(path, bytes, err)
      character(len=*), intent(in) :: path
      integer(int8), intent(in) :: bytes(:)
      integer, intent(out) :: err
      integer :: unit, ios
      err = CAPNP_OK
      call capnp_unit_lock()
      open (newunit=unit, file=path, access='stream', form='unformatted', &
            status='replace', action='write', iostat=ios)
      if (ios /= 0) then
         err = CAPNP_ERR_IO
         call capnp_unit_unlock()
         return
      end if
      write (unit, iostat=ios) bytes
      close (unit)
      call capnp_unit_unlock()
      if (ios /= 0) err = CAPNP_ERR_IO
   end subroutine capnp_write_file

   subroutine capnp_read_file(path, bytes, err)
      character(len=*), intent(in) :: path
      integer(int8), allocatable, intent(out) :: bytes(:)
      integer, intent(out) :: err
      integer :: unit, ios
      integer(int64) :: sz
      integer :: stat
      err = CAPNP_OK
      call capnp_unit_lock()
      open (newunit=unit, file=path, access='stream', form='unformatted', &
            status='old', action='read', iostat=ios)
      if (ios /= 0) then
         err = CAPNP_ERR_IO
         call capnp_unit_unlock()
         return
      end if
      inquire (unit=unit, size=sz, iostat=ios)
      if (ios /= 0 .or. sz < 0_int64) then
         close (unit)
         err = CAPNP_ERR_IO
         call capnp_unit_unlock()
         return
      end if
      allocate (bytes(0:max(sz, 0_int64) - 1), stat=stat)
      if (stat /= 0) then
         close (unit)
         err = CAPNP_ERR_ALLOC
         call capnp_unit_unlock()
         return
      end if
      if (sz > 0_int64) read (unit, iostat=ios) bytes(0:sz - 1)
      close (unit)
      call capnp_unit_unlock()
      if (ios /= 0) then
         deallocate (bytes)
         err = CAPNP_ERR_IO
      end if
   end subroutine capnp_read_file

   !> Drop a half-built reader. Pointer segments are nullified, not freed.
   subroutine release_partial(msg, nfilled)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_message_t), intent(inout) :: msg
      integer, intent(in) :: nfilled
      integer :: k
      call capnp_message_table(msg, capnp__s1)
      if (associated(capnp__s1)) then
         do k = 1, nfilled
            call capnp_message_table(msg, capnp__s1)
            if (allocated(capnp__s1(k)%loose)) deallocate (capnp__s1(k)%loose)
            call capnp_message_table(msg, capnp__s1)
            if (capnp__s1(k)%owned .and. capnp__s1(k)%pool_at < 0_int64 .and. &
                capnp__s1(k)%pool_chunk == 0 .and. c_associated(capnp__s1(k)%raw)) then
               call capnp_message_table(msg, capnp__s1)
               call capnp_bytes_free(capnp__s1(k)%raw)
            end if
            call capnp_message_table(msg, capnp__s1)
            capnp__s1(k)%raw = c_null_ptr
            call capnp_message_table(msg, capnp__s1)
            capnp__s1(k)%cap = 0_int64
            call capnp_message_table(msg, capnp__s1)
            capnp__s1(k)%owned = .false.
            call capnp_message_table(msg, capnp__s1)
            capnp__s1(k)%len = 0_int64
            call capnp_message_table(msg, capnp__s1)
            capnp__s1(k)%pool_at = -1_int64
            call capnp_message_table(msg, capnp__s1)
            capnp__s1(k)%pool_chunk = 0
         end do
      end if
      call capnp_message_table(msg, capnp__s1)
      nullify (capnp__s1)
      if (allocated(msg%slot_a)) deallocate (msg%slot_a)
      if (allocated(msg%slot_b)) deallocate (msg%slot_b)
      msg%table_slot = 0
      if (allocated(msg%arena_a)) deallocate (msg%arena_a)
      if (allocated(msg%arena_b)) deallocate (msg%arena_b)
      if (allocated(msg%overflow_spare)) deallocate (msg%overflow_spare)
      msg%arena_slot = 0
      msg%arena_end = 0_int64
      msg%nsegs = 0
   end subroutine release_partial

   !> Unsigned u32 wire value from a signed int32 container.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function wire_u32(v) result(u)
      integer(int32), intent(in) :: v
      integer(int64) :: u
      u = iand(int(v, int64), 4294967295_int64)
   end function wire_u32

   !> Signed int32 container for an unsigned u32 wire value.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function u32_wire(u) result(v)
      integer(int64), intent(in) :: u
      integer(int32) :: v
      integer(int64) :: x
      x = iand(u, 4294967295_int64)
      if (x > 2147483647_int64) x = x - 4294967296_int64
      v = int(x, int32)
   end function u32_wire


   subroutine bind_live_table(msg)
      type(capnp_message_t), intent(inout) :: msg
      if (msg%table_slot < 0) msg%table_slot = 0
   end subroutine bind_live_table

end module capnp_serialize

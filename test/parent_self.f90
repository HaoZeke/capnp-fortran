!> Parent assignment must deep-copy a message, and parent self-assignment
!> must leave the segment view in place. The loop is one process. Run the
!> program again to see that the result does not depend on the process.
program parent_self
   use capnp
   implicit none
   type :: hold_t
      type(capnp_message_t) :: msg
   end type hold_t
   type(hold_t) :: ha, hb
   type(capnp_message_t) :: src, dst
   type(capnp_segment_t), pointer :: segs(:)
   integer(int8), pointer :: bytes(:)
   integer :: err, i, nfail

   call capnp_message_init_builder(ha%msg, err, first_words=1_int64)
   if (err /= CAPNP_OK) stop 1
   call capnp_message_table(ha%msg, segs)
   if (.not. associated(segs)) stop 2
   call capnp_seg_view(segs(1), bytes, ha%msg)
   if (.not. associated(bytes)) stop 3
   bytes(0) = 31_int8

   hb = ha
   call capnp_message_table(hb%msg, segs)
   if (.not. associated(segs)) stop 4
   call capnp_seg_view(segs(1), bytes, hb%msg)
   if (.not. associated(bytes)) stop 5
   bytes(0) = 32_int8
   call capnp_message_table(ha%msg, segs)
   call capnp_seg_view(segs(1), bytes, ha%msg)
   if (.not. associated(bytes)) stop 6
   if (bytes(0) /= 31_int8) stop 7
   call capnp_message_free(hb%msg)
   call capnp_message_table(ha%msg, segs)
   call capnp_seg_view(segs(1), bytes, ha%msg)
   if (.not. associated(bytes)) stop 8
   if (bytes(0) /= 31_int8) stop 9

   nfail = 0
   do i = 1, 50
      ha = ha
      call capnp_message_table(ha%msg, segs)
      if (.not. associated(segs)) then
         nfail = nfail + 1
         cycle
      end if
      call capnp_seg_view(segs(1), bytes, ha%msg)
      if (.not. associated(bytes)) then
         nfail = nfail + 1
      else if (bytes(0) /= 31_int8) then
         nfail = nfail + 1
      end if
   end do
   if (nfail /= 0) stop 10

   call capnp_message_init_builder(src, err, first_words=1_int64)
   if (err /= CAPNP_OK) stop 11
   call capnp_message_table(src, segs)
   call capnp_seg_view(segs(1), bytes, src)
   if (.not. associated(bytes)) stop 12
   bytes(0) = 41_int8
   dst = src
   call capnp_message_table(dst, segs)
   call capnp_seg_view(segs(1), bytes, dst)
   if (.not. associated(bytes)) stop 13
   bytes(0) = 42_int8
   call capnp_message_table(src, segs)
   call capnp_seg_view(segs(1), bytes, src)
   if (.not. associated(bytes)) stop 14
   if (bytes(0) /= 41_int8) stop 15
   call capnp_message_free(dst)
   call capnp_message_table(src, segs)
   call capnp_seg_view(segs(1), bytes, src)
   if (.not. associated(bytes)) stop 16
   if (bytes(0) /= 41_int8) stop 17
   call capnp_message_free(src)
   call capnp_message_free(ha%msg)

   call capnp_message_init_builder(src, err, first_words=1_int64)
   if (err /= CAPNP_OK) stop 18
   call capnp_message_table(src, segs)
   if (.not. associated(segs)) stop 19
   call capnp_seg_reserve(segs(1), 32_int64, err)
   if (err /= CAPNP_OK) stop 20
   call capnp_message_table(src, segs)
   if (.not. segs(1)%owned) stop 21
   if (segs(1)%pool_at >= 0_int64) stop 22
   call capnp_seg_view(segs(1), bytes, src)
   if (.not. associated(bytes)) stop 23
   bytes(0) = 51_int8
   dst = src
   do i = 1, 50
      dst = dst
      call capnp_message_table(dst, segs)
      if (.not. associated(segs)) stop 24
      call capnp_seg_view(segs(1), bytes, dst)
      if (.not. associated(bytes)) stop 25
      if (bytes(0) /= 51_int8) stop 26
   end do
   call capnp_message_table(dst, segs)
   call capnp_seg_view(segs(1), bytes, dst)
   if (.not. associated(bytes)) stop 27
   bytes(0) = 52_int8
   call capnp_message_table(src, segs)
   call capnp_seg_view(segs(1), bytes, src)
   if (.not. associated(bytes)) stop 28
   if (bytes(0) /= 51_int8) stop 29
   call capnp_message_free(dst)
   call capnp_message_table(src, segs)
   call capnp_seg_view(segs(1), bytes, src)
   if (.not. associated(bytes)) stop 30
   if (bytes(0) /= 51_int8) stop 31

   call capnp_message_init_builder(ha%msg, err, first_words=1_int64)
   if (err /= CAPNP_OK) stop 32
   call capnp_message_table(ha%msg, segs)
   call capnp_seg_reserve(segs(1), 32_int64, err)
   if (err /= CAPNP_OK) stop 33
   call capnp_message_table(ha%msg, segs)
   call capnp_seg_view(segs(1), bytes, ha%msg)
   if (.not. associated(bytes)) stop 34
   bytes(0) = 61_int8
   hb = ha
   call capnp_message_table(hb%msg, segs)
   call capnp_seg_view(segs(1), bytes, hb%msg)
   if (.not. associated(bytes)) stop 35
   bytes(0) = 62_int8
   call capnp_message_table(ha%msg, segs)
   call capnp_seg_view(segs(1), bytes, ha%msg)
   if (.not. associated(bytes)) stop 36
   if (bytes(0) /= 61_int8) stop 37
   call capnp_message_free(hb%msg)
   call capnp_message_table(ha%msg, segs)
   call capnp_seg_view(segs(1), bytes, ha%msg)
   if (.not. associated(bytes)) stop 38
   if (bytes(0) /= 61_int8) stop 39
   do i = 1, 50
      ha = ha
      call capnp_message_table(ha%msg, segs)
      if (.not. associated(segs)) stop 40
      call capnp_seg_view(segs(1), bytes, ha%msg)
      if (.not. associated(bytes)) stop 41
      if (bytes(0) /= 61_int8) stop 42
   end do
   call capnp_message_free(ha%msg)
   call capnp_message_free(src)
   call check_overflow()
   call check_parent_tail()
   write (*, '(a)') 'PARENT_SELF_OK'
contains
   subroutine check_overflow()
      type(hold_t) :: ha, hb
      type(capnp_message_t) :: src, dst
      type(capnp_builder_options_t) :: opt
      type(capnp_segment_t), pointer :: segs(:)
      type(capnp_ptr_t) :: obj
      integer(int8), pointer :: bytes(:), saved(:)
      integer :: err, i, nseg, npos
      integer(int8) :: mark
      opt%first_segment_words = 1_int64
      opt%allocation_strategy = CAPNP_ALLOC_FIXED_SIZE
      call capnp_message_init_builder(ha%msg, err, options=opt)
      if (err /= CAPNP_OK) stop 50
      do i = 1, 5
         obj = capnp_new_struct(ha%msg, 2, 0, err)
         if (err /= CAPNP_OK) stop 51
      end do
      nseg = ha%msg%nsegs
      if (nseg < 3) stop 52
      npos = 0
      do i = 1, nseg
         call capnp_message_table(ha%msg, segs)
         if (segs(i)%pool_chunk > 0) npos = npos + 1
         call capnp_seg_view(segs(i), bytes, ha%msg)
         if (.not. associated(bytes)) stop 53
         if (size(bytes) < 1) stop 54
         bytes(0) = int(40 + i, int8)
      end do
      if (npos < 2) stop 55
      call capnp_message_table(ha%msg, segs)
      call capnp_seg_view(segs(nseg), bytes, ha%msg)
      saved => bytes
      hb = ha
      do i = 1, hb%msg%nsegs
         call capnp_message_table(hb%msg, segs)
         call capnp_seg_view(segs(i), bytes, hb%msg)
         if (.not. associated(bytes)) stop 56
         bytes(0) = int(80 + i, int8)
      end do
      if (saved(0) /= int(40 + nseg, int8)) stop 57
      do i = 1, ha%msg%nsegs
         call capnp_message_table(ha%msg, segs)
         call capnp_seg_view(segs(i), bytes, ha%msg)
         if (.not. associated(bytes)) stop 58
         mark = bytes(0)
         if (mark /= int(40 + i, int8)) stop 59
      end do
      call capnp_message_free(hb%msg)
      do i = 1, ha%msg%nsegs
         call capnp_message_table(ha%msg, segs)
         call capnp_seg_view(segs(i), bytes, ha%msg)
         if (.not. associated(bytes)) stop 60
         if (bytes(0) /= int(40 + i, int8)) stop 61
      end do
      do i = 1, 20
         ha = ha
      end do
      call capnp_message_table(ha%msg, segs)
      call capnp_seg_view(segs(nseg), bytes, ha%msg)
      if (.not. associated(bytes)) stop 62
      if (bytes(0) /= int(40 + nseg, int8)) stop 63

      call capnp_message_init_builder(src, err, options=opt)
      if (err /= CAPNP_OK) stop 64
      do i = 1, 5
         obj = capnp_new_struct(src, 2, 0, err)
         if (err /= CAPNP_OK) stop 65
      end do
      do i = 1, src%nsegs
         call capnp_message_table(src, segs)
         call capnp_seg_view(segs(i), bytes, src)
         if (.not. associated(bytes)) stop 66
         bytes(0) = int(10 + i, int8)
      end do
      dst = src
      do i = 1, dst%nsegs
         call capnp_message_table(dst, segs)
         call capnp_seg_view(segs(i), bytes, dst)
         if (.not. associated(bytes)) stop 67
         if (bytes(0) /= int(10 + i, int8)) stop 68
         bytes(0) = int(20 + i, int8)
      end do
      call capnp_message_free(src)
      do i = 1, dst%nsegs
         call capnp_message_table(dst, segs)
         call capnp_seg_view(segs(i), bytes, dst)
         if (.not. associated(bytes)) stop 69
         if (bytes(0) /= int(20 + i, int8)) stop 70
      end do
      call capnp_message_free(dst)

      call release_into(hb)
      if (hb%msg%nsegs < 3) stop 71
      npos = 0
      do i = 1, hb%msg%nsegs
         call capnp_message_table(hb%msg, segs)
         if (segs(i)%pool_chunk > 0) npos = npos + 1
         call capnp_seg_view(segs(i), bytes, hb%msg)
         if (.not. associated(bytes)) stop 72
         if (bytes(0) /= int(90 + i, int8)) stop 73
      end do
      if (npos < 2) stop 74
      call capnp_message_free(hb%msg)
      call capnp_message_free(ha%msg)
   end subroutine check_overflow

   !> Parent assignment out of a local, then release of that local.
   subroutine release_into(dst)
      type(hold_t), intent(out) :: dst
      type(hold_t) :: local
      type(capnp_builder_options_t) :: opt
      type(capnp_segment_t), pointer :: segs(:)
      type(capnp_ptr_t) :: obj
      integer(int8), pointer :: bytes(:)
      integer :: err, i
      opt%first_segment_words = 1_int64
      opt%allocation_strategy = CAPNP_ALLOC_FIXED_SIZE
      call capnp_message_init_builder(local%msg, err, options=opt)
      if (err /= CAPNP_OK) stop 75
      do i = 1, 5
         obj = capnp_new_struct(local%msg, 2, 0, err)
         if (err /= CAPNP_OK) stop 76
      end do
      do i = 1, local%msg%nsegs
         call capnp_message_table(local%msg, segs)
         call capnp_seg_view(segs(i), bytes, local%msg)
         if (.not. associated(bytes)) stop 77
         bytes(0) = int(90 + i, int8)
      end do
      dst = local
   end subroutine release_into

   !> Allocating the next word of a parent copy zeros the first byte of
   !> that word in the copy and advances the copy's length by that word.
   !> The byte past the source length stays on the source, and the source
   !> length stays. After the source is released, and after parent
   !> self-assignment, that allocation still writes the copy and advances
   !> its length.
   subroutine check_parent_tail()
      type(hold_t) :: ha, hb
      type(capnp_segment_t), pointer :: segs(:)
      type(capnp_ptr_t) :: obj
      integer(int8), pointer :: bytes(:)
      integer :: err, seg, i
      integer(int64) :: len0, off
      call capnp_message_init_builder(ha%msg, err, first_words=8_int64)
      if (err /= CAPNP_OK) stop 80
      obj = capnp_new_struct(ha%msg, 1, 0, err)
      if (err /= CAPNP_OK) stop 81
      call capnp_message_table(ha%msg, segs)
      len0 = segs(1)%len
      call capnp_seg_view(segs(1), bytes, ha%msg)
      if (.not. associated(bytes)) stop 82
      if (len0 + 8_int64 > size(bytes, kind=int64)) stop 83
      bytes(len0) = 99_int8
      hb = ha
      call capnp_arena_alloc(hb%msg, 1_int64, seg, off, err, from_seg=1)
      if (err /= CAPNP_OK) stop 84
      if (seg /= 1) stop 85
      if (off /= len0) stop 86
      call capnp_message_table(hb%msg, segs)
      if (segs(1)%len /= off + 8_int64) stop 101
      call capnp_message_table(ha%msg, segs)
      call capnp_seg_view(segs(1), bytes, ha%msg)
      if (bytes(len0) /= 99_int8) stop 87
      call capnp_message_table(ha%msg, segs)
      if (segs(1)%len /= len0) stop 104
      call capnp_message_table(hb%msg, segs)
      call capnp_seg_view(segs(1), bytes, hb%msg)
      if (bytes(len0) /= 0_int8) stop 88
      call capnp_message_free(ha%msg)
      call capnp_message_free(hb%msg)
      call release_tail(hb)
      call capnp_arena_alloc(hb%msg, 1_int64, seg, off, err, from_seg=1)
      if (err /= CAPNP_OK) stop 89
      call capnp_message_table(hb%msg, segs)
      call capnp_seg_view(segs(1), bytes, hb%msg)
      if (.not. associated(bytes)) stop 90
      if (off < 0_int64 .or. off >= size(bytes, kind=int64)) stop 91
      if (bytes(off) /= 0_int8) stop 92
      call capnp_message_table(hb%msg, segs)
      if (seg < 1 .or. seg > size(segs)) stop 102
      if (segs(seg)%len /= off + 8_int64) stop 102
      do i = 1, 20
         hb = hb
      end do
      call capnp_message_table(hb%msg, segs)
      len0 = segs(1)%len
      call capnp_seg_view(segs(1), bytes, hb%msg)
      if (len0 + 8_int64 > size(bytes, kind=int64)) stop 93
      bytes(len0) = 88_int8
      call capnp_arena_alloc(hb%msg, 1_int64, seg, off, err, from_seg=1)
      if (err /= CAPNP_OK) stop 94
      call capnp_message_table(hb%msg, segs)
      call capnp_seg_view(segs(1), bytes, hb%msg)
      if (bytes(len0) /= 0_int8) stop 95
      call capnp_message_table(hb%msg, segs)
      if (segs(1)%len /= len0 + 8_int64) stop 103
      call capnp_message_free(hb%msg)
   end subroutine check_parent_tail

   subroutine release_tail(dst)
      type(hold_t), intent(out) :: dst
      type(hold_t) :: local
      type(capnp_segment_t), pointer :: segs(:)
      type(capnp_ptr_t) :: obj
      integer(int8), pointer :: bytes(:)
      integer :: err
      integer(int64) :: len0
      call capnp_message_init_builder(local%msg, err, first_words=8_int64)
      if (err /= CAPNP_OK) stop 96
      obj = capnp_new_struct(local%msg, 1, 0, err)
      if (err /= CAPNP_OK) stop 97
      call capnp_message_table(local%msg, segs)
      len0 = segs(1)%len
      call capnp_seg_view(segs(1), bytes, local%msg)
      if (.not. associated(bytes)) stop 98
      bytes(len0) = 99_int8
      dst = local
   end subroutine release_tail
end program parent_self

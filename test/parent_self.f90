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
   write (*, '(a)') 'PARENT_SELF_OK'
end program parent_self

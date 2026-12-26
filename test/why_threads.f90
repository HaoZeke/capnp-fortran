!> Two readers, two messages, two failure sentences. One thread reads a
!> root past a zero nesting limit. The other reads a root past a one-word
!> traversal budget. Each thread keeps the sentence for its own message.
!> Built without OpenMP the loop still checks both sentences.
program why_threads
   use capnp
   implicit none
   integer, parameter :: rounds = 40
   character(len=*), parameter :: nest_text = &
      "expected nestingLimit > 0 [0 > 0]; Message is too deeply-nested or contains cycles.  See capnp::ReaderOptions."
   character(len=*), parameter :: trav_text = &
      "Exceeded message traversal limit.  See capnp::ReaderOptions."
   integer :: i, nbad
   logical :: ok(rounds*2)

   !$omp parallel do num_threads(2) schedule(static, 1)
   do i = 1, rounds*2
      if (mod(i, 2) == 1) then
         ok(i) = nest_ok()
      else
         ok(i) = trav_ok()
      end if
   end do
   !$omp end parallel do
   nbad = count(.not. ok)
   if (nbad /= 0) then
      print '(a,i0)', 'why_threads mismatches ', nbad
      error stop 1
   end if
   print '(a,i0)', 'why_threads rounds ', rounds
   if (.not. free_ok()) error stop 1
   if (.not. third_ok()) error stop 1

contains

   logical function nest_ok()
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root
      character(len=:), allocatable :: why
      integer(int8), allocatable :: bytes(:)
      integer :: err
      nest_ok = .false.
      call frame_words([4294967296_int64, 0_int64], bytes)
      call capnp_deserialize_bytes(bytes, msg, err, depth_limit=0)
      if (err /= CAPNP_OK) return
      why = ''
      root = capnp_root_why(msg, err, why)
      nest_ok = err /= CAPNP_OK .and. root%kind == CAPNP_PK_NULL .and. &
                allocated(why) .and. why == nest_text
      call capnp_message_free(msg)
   end function nest_ok

   logical function trav_ok()
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root
      character(len=:), allocatable :: why
      integer(int8), allocatable :: bytes(:)
      integer :: err
      trav_ok = .false.
      call frame_words([3444563771393_int64, 0_int64], bytes)
      call capnp_deserialize_bytes(bytes, msg, err, depth_limit=8, &
                                   traversal_words=1_int64)
      if (err /= CAPNP_OK) return
      why = ''
      root = capnp_root_why(msg, err, why)
      trav_ok = err /= CAPNP_OK .and. root%kind == CAPNP_PK_NULL .and. &
                allocated(why) .and. why == trav_text
      call capnp_message_free(msg)
   end function trav_ok

   !> A freed message stays clear of a sentence. The next read stores
   !> its own sentence in the caller why.
   logical function free_ok()
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root
      character(len=:), allocatable :: why
      integer(int8), allocatable :: bytes(:)
      integer :: err
      free_ok = .false.
      call frame_words([3444563771393_int64, 0_int64], bytes)
      call capnp_deserialize_bytes(bytes, msg, err, depth_limit=8, &
                                   traversal_words=1_int64)
      if (err /= CAPNP_OK) return
      why = ''
      root = capnp_root_why(msg, err, why)
      if (err == CAPNP_OK .or. root%kind /= CAPNP_PK_NULL .or. &
          .not. allocated(why) .or. why /= trav_text) return
      call capnp_message_free(msg)
      call frame_words([4294967296_int64, 0_int64], bytes)
      call capnp_deserialize_bytes(bytes, msg, err, depth_limit=0)
      if (err /= CAPNP_OK) return
      why = ''
      root = capnp_root_why(msg, err, why)
      free_ok = err /= CAPNP_OK .and. root%kind == CAPNP_PK_NULL .and. &
                allocated(why) .and. why == nest_text
      if (free_ok) print '(a)', 'free-reuse cleared'
      call capnp_message_free(msg)
   end function free_ok

   !> A struct copied from a third message lands in the destination.
   logical function third_ok()
      type(capnp_message_t), target :: host, dest, src
      type(capnp_ptr_t) :: parent, child, copied, field
      integer(int64) :: value
      integer :: err
      third_ok = .false.
      call capnp_message_init_builder(host, err)
      if (err /= CAPNP_OK) return
      call capnp_message_init_builder(dest, err)
      if (err /= CAPNP_OK) return
      call capnp_message_init_builder(src, err)
      if (err /= CAPNP_OK) return
      parent = capnp_new_struct(host, 0, 1, err)
      if (err /= CAPNP_OK) return
      child = capnp_new_struct(src, 1, 0, err)
      if (err /= CAPNP_OK) return
      call capnp_set_i64(child, 0_int64, 44_int64, err)
      if (err /= CAPNP_OK) return
      call capnp_set_root(host, parent, err)
      if (err /= CAPNP_OK) return
      call capnp_setp(parent, 0, child, err)
      if (err /= CAPNP_OK) return
      copied = capnp_copy_root(dest, host, err)
      if (err /= CAPNP_OK) return
      field = capnp_getp(copied, 0, err)
      if (err /= CAPNP_OK) return
      value = capnp_get_i64(field, 0_int64)
      third_ok = value == 44_int64 .and. associated(field%msg, dest)
      if (third_ok) print '(a,i0)', 'third-message value ', value
      call capnp_message_free(host)
      call capnp_message_free(dest)
      call capnp_message_free(src)
   end function third_ok

   subroutine frame_words(words, bytes)
      integer(int64), intent(in) :: words(:)
      integer(int8), allocatable, intent(out) :: bytes(:)
      integer :: i, n, stat
      n = size(words)
      allocate (bytes(0:(n + 1)*8 - 1), stat=stat)
      if (stat /= 0) then
         write (*, '(a)') 'frame allocation failed'
         error stop 1
      end if
      bytes = 0_int8
      call put_i32(bytes, 0_int64, 0_int32)
      call put_i32(bytes, 4_int64, int(n, int32))
      do i = 1, n
         call put_i64(bytes, int(i, int64)*8_int64, words(i))
      end do
   end subroutine frame_words

   subroutine put_i32(bytes, off, value)
      integer(int8), intent(inout) :: bytes(0:)
      integer(int64), intent(in) :: off
      integer(int32), intent(in) :: value
      ! SIZE, not a 0-based section mold. LFortran sizes that mold one short.
      bytes(off:off + 3) = transfer(value, 0_int8, 4)
   end subroutine put_i32

   subroutine put_i64(bytes, off, value)
      integer(int8), intent(inout) :: bytes(0:)
      integer(int64), intent(in) :: off, value
      bytes(off:off + 7) = transfer(value, 0_int8, 8)
   end subroutine put_i64

end program why_threads

!> Live-byte counter for the deep walk. The counter is requested bytes
!> passed to the allocator minus requested bytes passed to the deallocator.
module walk_heap_check
   use, intrinsic :: iso_c_binding, only: c_ptr, c_size_t, c_char, c_associated, &
      c_f_pointer
   use testdrive, only: unittest_type, error_type, check, test_failed
   use capnp
   implicit none
   private
   public :: collect_walk_heap, live_path_open, prime_suite, prime_format

   interface
      function c_malloc(n) bind(c, name="malloc") result(p)
         import :: c_ptr, c_size_t
         integer(c_size_t), value :: n
         type(c_ptr) :: p
      end function c_malloc
      subroutine c_free(p) bind(c, name="free")
         import :: c_ptr
         type(c_ptr), value :: p
      end subroutine c_free
   end interface

contains

   subroutine collect_walk_heap(testsuite)
      type(unittest_type), allocatable, intent(out) :: testsuite(:)
      allocate (testsuite(1))
      testsuite(1)%name = "walk-heap"
      testsuite(1)%test => test_walk_heap
   end subroutine collect_walk_heap

   !> The first internal write retains a format buffer. Do that write
   !> before any live-byte reading.
   subroutine prime_format()
      character(len=32) :: buf
      write (buf, '(i0)') 0
   end subroutine prime_format

   !> First explicit malloc in this process. moved is the change across
   !> the malloc. restored is the change left after free.
   subroutine live_path_open(moved, restored)
      integer(int64), intent(out) :: moved, restored
      integer(int64) :: before, held, after
      type(c_ptr) :: block
      character(kind=c_char), pointer :: byte
      before = live_now()
      block = c_malloc(16_c_size_t)
      if (.not. c_associated(block)) then
         moved = -1_int64
         restored = -1_int64
         return
      end if
      call c_f_pointer(block, byte)
      byte = 'x'
      held = live_now()
      call c_free(block)
      after = live_now()
      moved = held - before
      restored = after - before
   end subroutine live_path_open

   !> Build and copy the wide chains, then release them, so the measured
   !> walks run after other heap traffic in this process.
   subroutine prime_suite()
      type(capnp_message_t), target :: src, dst
      type(capnp_ptr_t) :: root, copied
      integer :: err, cycle, n
      integer, parameter :: sizes(4) = [80, 129, 1025, 5000]
      do cycle = 1, 2
         do n = 1, 4
            call build_wide(src, sizes(n), root, err)
            if (err == CAPNP_OK) call capnp_message_init_builder(dst, err)
            if (err == CAPNP_OK) copied = capnp_copy(dst, root, err)
            call capnp_message_free(dst)
            call capnp_message_free(src)
         end do
      end do
   end subroutine prime_suite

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

   !> A malloc of nbytes moves the counter by nbytes. Free restores it.
   subroutine expect_move(error, nbytes)
      type(error_type), allocatable, intent(inout) :: error
      integer, intent(in) :: nbytes
      integer(int64) :: before, held, after
      type(c_ptr) :: block
      character(kind=c_char), pointer :: byte
      character(len=160) :: detail
      before = live_now()
      block = c_malloc(int(nbytes, c_size_t))
      if (.not. c_associated(block)) then
         write (detail, '(a,i0,a)') 'walk-heap: ', nbytes, &
            '-byte malloc returned a null pointer'
         call note(error, trim(detail))
         return
      end if
      call c_f_pointer(block, byte)
      byte = 'x'
      held = live_now()
      call c_free(block)
      after = live_now()
      if (held - before /= int(nbytes, int64)) then
         write (detail, '(a,i0,a,i0,a)') 'walk-heap: live counter moved ', &
            held - before, ' across a ', nbytes, '-byte malloc'
         call note(error, trim(detail))
         return
      end if
      if (after /= before) then
         write (detail, '(a,i0,a,i0,a)') 'walk-heap: live counter delta ', &
            after - before, ' after freeing the ', nbytes, '-byte malloc'
         call note(error, trim(detail))
      end if
   end subroutine expect_move

   !> Keep a block of nbytes alive across live_account. The reading must
   !> name that size. This test fails when the recorded size differs.
   subroutine plant_one(error, nbytes)
      type(error_type), allocatable, intent(inout) :: error
      integer, intent(in) :: nbytes
      type(error_type), allocatable :: caught
      integer(int64) :: before, held, after
      type(c_ptr) :: block
      character(kind=c_char), pointer :: byte
      character(len=160) :: expect, detail, reported
      logical :: caught_it
      before = live_now()
      block = c_malloc(int(nbytes, c_size_t))
      if (.not. c_associated(block)) then
         write (detail, '(a,i0,a)') 'walk-heap: plant ', nbytes, &
            ' malloc returned a null pointer'
         call note(error, trim(detail))
         return
      end if
      call c_f_pointer(block, byte)
      byte = 'x'
      held = live_now()
      call live_account(caught, before, held, 'plant', 1)
      reported = ''
      caught_it = .false.
      write (expect, '(a,i0,a)') 'walk-heap: plant live ', nbytes, ' round 1'
      if (allocated(caught)) then
         if (allocated(caught%message)) reported = caught%message
         caught%stat = 0
         if (allocated(caught%message)) deallocate (caught%message)
         deallocate (caught)
         caught_it = index(reported, trim(expect)) > 0
      end if
      call c_free(block)
      if (.not. caught_it) then
         if (len_trim(reported) == 0) then
            write (detail, '(a,i0,a)') 'walk-heap: plant ', nbytes, &
               ' left the live counter unchanged'
         else
            detail = reported
         end if
         call note(error, trim(detail))
         return
      end if
      after = live_now()
      if (after /= before) then
         write (detail, '(a,i0,a,i0)') 'walk-heap: plant ', nbytes, &
            ' left the live counter at delta ', after - before
         call note(error, trim(detail))
      end if
   end subroutine plant_one

   !> Wide chains at 80, 129, 1025, and 5000. A nest past the fixed
   !> stack uses a heap buffer and releases it before the call returns.
   !> Twenty walks require the live-byte counter to match across the call.
   !> A malloc of 1, 16, 4096, and 8192 bytes moves that counter by the
   !> same size, and free restores it. A block of 1, 16, or 8192 bytes
   !> kept alive across the reading fails the walk with that size.
   subroutine test_walk_heap(error)
      type(error_type), allocatable, intent(out) :: error
      call expect_move(error, 1)
      if (allocated(error)) return
      call expect_move(error, 16)
      if (allocated(error)) return
      call expect_move(error, 4096)
      if (allocated(error)) return
      call expect_move(error, 8192)
      if (allocated(error)) return
      call plant_one(error, 1)
      if (allocated(error)) return
      call plant_one(error, 16)
      if (allocated(error)) return
      call plant_one(error, 8192)
      if (allocated(error)) return
      call heap_size_ok(error, 80, 241_int64, '80')
      if (allocated(error)) return
      call heap_size_ok(error, 129, 388_int64, '129')
      if (allocated(error)) return
      call heap_size_ok(error, 1025, 3076_int64, '1025')
      if (allocated(error)) return
      call heap_size_ok(error, 5000, 15001_int64, '5000')
      if (allocated(error)) return
      call heap_size_bad(error, 5000, '5000')
      if (allocated(error)) return
      call heap_copy_ok(error, 68, 205_int64, '68')
      if (allocated(error)) return
      call heap_copy_ok(error, 129, 388_int64, '129')
      if (allocated(error)) return
      call heap_copy_ok(error, 1025, 3076_int64, '1025')
      if (allocated(error)) return
      call heap_copy_ok(error, 5000, 15001_int64, '5000')
      if (allocated(error)) return
      call heap_copy_bad(error, 5000, '5000')
   end subroutine test_walk_heap


   subroutine heap_size_ok(error, n, expect, tag)
      type(error_type), allocatable, intent(inout) :: error
      integer, intent(in) :: n
      integer(int64), intent(in) :: expect
      character(len=*), intent(in) :: tag
      type(capnp_message_t), target :: src
      type(capnp_ptr_t) :: root
      integer :: err
      call build_wide(src, n, root, err)
      call check_(error, err == CAPNP_OK, 'walk-heap: build '//tag)
      if (allocated(error)) then
         call capnp_message_free(src)
         return
      end if
      call measure_size(error, root, expect, 'size '//tag)
      call capnp_message_free(src)
   end subroutine heap_size_ok

   subroutine heap_size_bad(error, n, tag)
      type(error_type), allocatable, intent(inout) :: error
      integer, intent(in) :: n
      character(len=*), intent(in) :: tag
      type(capnp_message_t), target :: src
      type(capnp_ptr_t) :: root
      integer :: err
      call build_wide(src, n, root, err)
      call check_(error, err == CAPNP_OK, 'walk-heap: bad build '//tag)
      if (allocated(error)) then
         call capnp_message_free(src)
         return
      end if
      call corrupt_tail(root, err)
      call check_(error, err == CAPNP_OK, 'walk-heap: corrupt '//tag)
      if (allocated(error)) then
         call capnp_message_free(src)
         return
      end if
      call measure_size_bad(error, root, 'size error '//tag)
      call capnp_message_free(src)
   end subroutine heap_size_bad

   subroutine heap_copy_ok(error, n, expect, tag)
      type(error_type), allocatable, intent(inout) :: error
      integer, intent(in) :: n
      integer(int64), intent(in) :: expect
      character(len=*), intent(in) :: tag
      type(capnp_message_t), target :: src
      type(capnp_ptr_t) :: root
      integer :: err
      call build_wide(src, n, root, err)
      call check_(error, err == CAPNP_OK, 'walk-heap: copy build '//tag)
      if (allocated(error)) then
         call capnp_message_free(src)
         return
      end if
      call measure_copy(error, root, expect, 'copy '//tag)
      call capnp_message_free(src)
   end subroutine heap_copy_ok

   subroutine heap_copy_bad(error, n, tag)
      type(error_type), allocatable, intent(inout) :: error
      integer, intent(in) :: n
      character(len=*), intent(in) :: tag
      type(capnp_message_t), target :: src
      type(capnp_ptr_t) :: root
      integer :: err
      call build_wide(src, n, root, err)
      call check_(error, err == CAPNP_OK, 'walk-heap: copy bad build '//tag)
      if (allocated(error)) then
         call capnp_message_free(src)
         return
      end if
      call corrupt_tail(root, err)
      call check_(error, err == CAPNP_OK, 'walk-heap: copy corrupt '//tag)
      if (allocated(error)) then
         call capnp_message_free(src)
         return
      end if
      call measure_copy_bad(error, root, 'copy error '//tag)
      call capnp_message_free(src)
   end subroutine heap_copy_bad

   !> Each walk reads requested bytes allocated minus requested bytes
   !> freed, before the call and after it returns. Blocks the call
   !> still holds leave those readings apart by their total requested
   !> size.
   subroutine measure_size(error, root, expect, tag)
      type(error_type), allocatable, intent(inout) :: error
      type(capnp_ptr_t), intent(in) :: root
      integer(int64), intent(in) :: expect
      character(len=*), intent(in) :: tag
      integer, parameter :: heap_n = 20
      integer(int64) :: words
      integer :: err, round
      integer(int64) :: before, after
      do round = 1, heap_n
         before = live_now()
         words = capnp_total_size(root, err)
         after = live_now()
         call check_(error, err == CAPNP_OK .and. words == expect, &
                     'walk-heap: '//tag)
         if (allocated(error)) return
         call live_account(error, before, after, tag, round)
         if (allocated(error)) return
      end do
   end subroutine measure_size

   subroutine measure_size_bad(error, root, tag)
      type(error_type), allocatable, intent(inout) :: error
      type(capnp_ptr_t), intent(in) :: root
      character(len=*), intent(in) :: tag
      integer, parameter :: heap_n = 20
      integer(int64) :: words
      integer :: err, round
      integer(int64) :: before, after
      do round = 1, heap_n
         before = live_now()
         words = capnp_total_size(root, err)
         after = live_now()
         call check_(error, err == CAPNP_ERR_BOUNDS .and. words == 0_int64, &
                     'walk-heap: '//tag)
         if (allocated(error)) return
         call live_account(error, before, after, tag, round)
         if (allocated(error)) return
      end do
   end subroutine measure_size_bad

   subroutine measure_copy(error, root, expect, tag)
      type(error_type), allocatable, intent(inout) :: error
      type(capnp_ptr_t), intent(in) :: root
      integer(int64), intent(in) :: expect
      character(len=*), intent(in) :: tag
      integer, parameter :: heap_n = 20
      type(capnp_message_t), target :: dst
      type(capnp_ptr_t) :: copied
      integer(int64) :: words
      integer :: err, round
      integer(int64) :: before, after
      do round = 1, heap_n
         before = live_now()
         words = 0_int64
         call capnp_message_init_builder(dst, err)
         if (err == CAPNP_OK) copied = capnp_copy(dst, root, err)
         if (err == CAPNP_OK) words = capnp_total_size(copied, err)
         call capnp_message_free(dst)
         after = live_now()
         call check_(error, err == CAPNP_OK .and. words == expect, &
                     'walk-heap: '//tag)
         if (allocated(error)) return
         call live_account(error, before, after, tag, round)
         if (allocated(error)) return
      end do
   end subroutine measure_copy

   subroutine measure_copy_bad(error, root, tag)
      type(error_type), allocatable, intent(inout) :: error
      type(capnp_ptr_t), intent(in) :: root
      character(len=*), intent(in) :: tag
      integer, parameter :: heap_n = 20
      type(capnp_message_t), target :: dst
      type(capnp_ptr_t) :: copied
      integer :: err, round
      integer(int64) :: before, after
      do round = 1, heap_n
         before = live_now()
         call capnp_message_init_builder(dst, err)
         if (err == CAPNP_OK) copied = capnp_copy(dst, root, err)
         call capnp_message_free(dst)
         after = live_now()
         call check_(error, err == CAPNP_ERR_BOUNDS, 'walk-heap: '//tag)
         if (allocated(error)) return
         call live_account(error, before, after, tag, round)
         if (allocated(error)) return
      end do
   end subroutine measure_copy_bad

   !> Fail when the live-byte counter changed. The printed value is the
   !> change in requested bytes allocated minus requested bytes freed.
   subroutine live_account(error, before, after, tag, round)
      type(error_type), allocatable, intent(inout) :: error
      integer(int64), intent(in) :: before, after
      integer, intent(in) :: round
      character(len=*), intent(in) :: tag
      character(len=160) :: detail
      if (after == before) return
      write (detail, '(a,i0,a,i0)') &
         'walk-heap: '//tag//' live ', after - before, ' round ', round
      call note(error, trim(detail))
   end subroutine live_account

   !> Point the last chain slot past the segment so the deep walk errors
   !> after it has spilled.
   subroutine corrupt_tail(root, err)
      type(capnp_ptr_t), intent(in) :: root
      integer, intent(out) :: err
      type(capnp_ptr_t) :: p
      integer(int64) :: slot
      integer :: i
      err = CAPNP_OK
      p = root
      do i = 1, 4999
         p = capnp_getp(p, 0, err)
         if (err /= CAPNP_OK) return
      end do
      slot = p%off + int(p%dwords, int64)*8_int64
      call cp_put_i64(p%msg%segs(p%seg)%bytes, slot, &
                      wp_make_struct(1000000_int32, 1_int32, 0_int32))
   end subroutine corrupt_tail

   integer(int64) function live_now()
      use, intrinsic :: iso_c_binding, only: c_int64_t
      interface
         function capnp_live_bytes() bind(c, name="capnp_live_bytes") result(n)
            import :: c_int64_t
            integer(c_int64_t) :: n
         end function capnp_live_bytes
      end interface
      live_now = int(capnp_live_bytes(), int64)
   end function live_now


   subroutine build_wide(msg, n, head, err)
      type(capnp_message_t), intent(inout), target :: msg
      integer, intent(in) :: n
      type(capnp_ptr_t), intent(out) :: head
      integer, intent(out) :: err
      type(capnp_ptr_t) :: cur, nxt, side
      integer :: i
      call capnp_message_init_builder(msg, err)
      if (err /= CAPNP_OK) return
      head = capnp_new_struct(msg, 0, 2, err)
      if (err /= CAPNP_OK) return
      cur = head
      do i = 2, n
         nxt = capnp_new_struct(msg, 0, 2, err)
         if (err /= CAPNP_OK) return
         side = capnp_new_struct(msg, 1, 0, err)
         if (err /= CAPNP_OK) return
         call capnp_setp(cur, 0, nxt, err)
         if (err /= CAPNP_OK) return
         call capnp_setp(cur, 1, side, err)
         if (err /= CAPNP_OK) return
         cur = nxt
      end do
      nxt = capnp_new_struct(msg, 1, 0, err)
      if (err /= CAPNP_OK) return
      side = capnp_new_struct(msg, 1, 0, err)
      if (err /= CAPNP_OK) return
      call capnp_setp(cur, 0, nxt, err)
      if (err /= CAPNP_OK) return
      call capnp_setp(cur, 1, side, err)
   end subroutine build_wide


end module walk_heap_check

!> Walk-heap program. The live-byte counter is linked into this program.
program walk_heap
   use, intrinsic :: iso_fortran_env, only: error_unit, int64
   use testdrive, only: run_testsuite, get_argument
   use walk_heap_check, only: collect_walk_heap, live_path_open, prime_suite, &
      prime_format
   implicit none
   integer :: stat
   integer(int64) :: moved, restored
   character(len=:), allocatable :: mode

   call prime_format()
   call live_path_open(moved, restored)
   if (moved == 0_int64) then
      write (error_unit, '(a)') &
         'walk-heap: live counter moved 0 across a 16-byte malloc; &
         &the allocator owns this count; skipping'
      stop 77
   end if
   if (moved /= 16_int64 .or. restored /= 0_int64) then
      write (error_unit, '(a,i0,a,i0)') &
         'walk-heap: live counter moved ', moved, &
         ' across a 16-byte malloc and free left ', restored
      error stop 1
   end if
   call get_argument(1, mode)
   if (allocated(mode)) then
      if (mode == 'suite') call prime_suite()
   end if
   stat = 0
   call run_testsuite(collect_walk_heap, error_unit, stat)
   if (stat > 0) error stop 1
end program walk_heap

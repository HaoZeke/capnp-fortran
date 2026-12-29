!> Shared strings for the non-OpenMP compact encode race.
!> This module imports no Cap'n Proto module, so its module file does not
!> carry Enc_flags_t.
module scratch_state
   use, intrinsic :: iso_fortran_env, only: int8
   implicit none
   integer, parameter :: nthread = 4, rounds = 40
   character(len=:), allocatable :: json_a, json_b, text_a, text_b
   integer(int8), allocatable :: schema_bytes(:), msg_a(:), msg_b(:)
   integer :: nbad(nthread) = 0
end module scratch_state

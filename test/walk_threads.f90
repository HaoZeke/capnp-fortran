!> Two OpenMP threads copy one builder. The source is a 1024-struct
!> chain whose last pointer is a list of 8000 structs, which enters the
!> deep copy walk. Each copy must match the bytes of a serial copy.
!> Built without OpenMP the loop runs on one thread and checks the same
!> bytes. The CI step sets OMP_STACKSIZE=128M before the program starts.
program walk_threads
   use capnp
   implicit none
   integer, parameter :: chain_n = 1024
   integer, parameter :: list_n = 8000
   type(capnp_message_t), target :: src
   type(capnp_ptr_t) :: root
   integer(int8), allocatable :: serial(:)
   integer :: err, i, nbad

   call build_source(src, root, err)
   if (err /= CAPNP_OK) error stop 'walk_threads: build'
   call copy_bytes(root, serial, err)
   if (err /= CAPNP_OK) error stop 'walk_threads: serial copy'
   print '(a,i0)', 'walk_threads serial bytes ', size(serial)

   nbad = 0
   !$omp parallel do num_threads(2) reduction(+:nbad)
   do i = 1, 2
      if (.not. matches_serial(root, serial)) nbad = nbad + 1
   end do
   !$omp end parallel do
   call capnp_message_free(src)
   if (nbad /= 0) then
      print '(a,i0)', 'walk_threads mismatches ', nbad
      error stop 1
   end if
   print '(a)', 'walk_threads: 2 copies match the serial bytes'

contains

   subroutine build_source(msg, head, err)
      type(capnp_message_t), intent(inout), target :: msg
      type(capnp_ptr_t), intent(out) :: head
      integer, intent(out) :: err
      type(capnp_ptr_t) :: cur, nxt, lst, elem
      integer :: i
      call capnp_message_init_builder(msg, err)
      if (err /= CAPNP_OK) return
      head = capnp_new_struct(msg, 0, 1, err)
      if (err /= CAPNP_OK) return
      call capnp_set_root(msg, head, err)
      if (err /= CAPNP_OK) return
      cur = head
      do i = 2, chain_n
         nxt = capnp_new_struct(msg, 0, 1, err)
         if (err /= CAPNP_OK) return
         call capnp_setp(cur, 0, nxt, err)
         if (err /= CAPNP_OK) return
         cur = nxt
      end do
      lst = capnp_new_list(msg, CAPNP_SZ_PTR, int(list_n, int64), err)
      if (err /= CAPNP_OK) return
      call capnp_setp(cur, 0, lst, err)
      if (err /= CAPNP_OK) return
      do i = 0, list_n - 1
         elem = capnp_new_struct(msg, 1, 0, err)
         if (err /= CAPNP_OK) return
         call capnp_set_i32(elem, 0_int64, int(i, int32), err)
         if (err /= CAPNP_OK) return
         call capnp_setp(lst, i, elem, err)
         if (err /= CAPNP_OK) return
      end do
   end subroutine build_source

   subroutine copy_bytes(srcp, bytes, err)
      type(capnp_ptr_t), intent(in) :: srcp
      integer(int8), allocatable, intent(out) :: bytes(:)
      integer, intent(out) :: err
      type(capnp_message_t), target :: dst
      type(capnp_ptr_t) :: copied
      call capnp_message_init_builder(dst, err)
      if (err /= CAPNP_OK) return
      copied = capnp_copy(dst, srcp, err)
      if (err == CAPNP_OK) call capnp_set_root(dst, copied, err)
      if (err == CAPNP_OK) call capnp_serialize_bytes(dst, bytes, err)
      call capnp_message_free(dst)
   end subroutine copy_bytes

   function matches_serial(srcp, ref) result(ok)
      type(capnp_ptr_t), intent(in) :: srcp
      integer(int8), intent(in) :: ref(:)
      logical :: ok
      integer(int8), allocatable :: got(:)
      integer :: err
      ok = .false.
      call copy_bytes(srcp, got, err)
      if (err /= CAPNP_OK) return
      if (size(got) /= size(ref)) return
      ok = all(got == ref)
   end function matches_serial
end program walk_threads

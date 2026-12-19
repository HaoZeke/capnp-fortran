!> Deepest copy, far-struct copy, and list-accessor rows.
!> No arguments walks the gate depths and stops on the first miss.
!> Two arguments, a row name and a depth, walk that one row.
program depth_reach
   use, intrinsic :: iso_fortran_env, only: int8, int16, int32, int64, output_unit
   use capnp
   implicit none
   character(len=:), allocatable :: row, arg
   integer :: n, nr, na, ios, err, stat
   call get_command_argument(1, length=nr, status=stat)
   if (stat > 0 .or. nr < 1) then
      call gate(err)
      if (err /= 0) error stop 1
      write (*, '(a)') 'DEPTH_REACH_OK'
      stop
   end if
   if (stat /= 0) call fail_arg('row argument does not fit')
   allocate (character(len=nr) :: row, stat=stat)
   if (stat /= 0) call fail_arg('row argument allocation failed')
   call get_command_argument(1, row, status=stat)
   if (stat /= 0) call fail_arg('row argument does not fit')
   call get_command_argument(2, length=na, status=stat)
   if (stat /= 0 .or. na < 1) call fail_arg('depth argument does not fit')
   allocate (character(len=na) :: arg, stat=stat)
   if (stat /= 0) call fail_arg('depth argument allocation failed')
   call get_command_argument(2, arg, status=stat)
   if (stat /= 0) call fail_arg('depth argument does not fit')
   read (arg, *, iostat=ios) n
   if (ios /= 0 .or. n < 1) call fail_arg('depth argument does not fit')
   call one_row(row, n, err)
   if (err /= 0) error stop 1
   write (*, '(a,1x,a,1x,i0)') 'REACH', row, n

contains

   subroutine fail_arg(text)
      character(len=*), intent(in) :: text
      write (*, '(a)') text
      error stop 2
   end subroutine fail_arg

   subroutine gate(err)
      integer, intent(out) :: err
      integer :: i, n
      integer, parameter :: chain(4) = [64, 1024, 1025, 5000]
      integer, parameter :: far(3) = [64, 1024, 5000]
      integer, parameter :: acc(2) = [64, 1024]
      err = 0
      do i = 1, size(chain)
         n = chain(i)
         call copy_chain(n, err)
         if (err /= 0) return
         write (*, '(a,1x,i0)') 'REACH copy-chain', n
         flush (output_unit)
      end do
      do i = 1, size(far)
         n = far(i)
         call far_copy(n, err)
         if (err /= 0) return
         write (*, '(a,1x,i0)') 'REACH far-copy', n
         flush (output_unit)
      end do
      do i = 1, size(acc)
         n = acc(i)
         call accessors(n, err)
         if (err /= 0) return
         write (*, '(a,1x,i0)') 'REACH accessors', n
         flush (output_unit)
      end do
   end subroutine gate

   subroutine one_row(name, n, err)
      character(len=*), intent(in) :: name
      integer, intent(in) :: n
      integer, intent(out) :: err
      err = 1
      select case (name)
      case ('copy-chain')
         call copy_chain(n, err)
      case ('far-copy')
         call far_copy(n, err)
      case ('accessors')
         call accessors(n, err)
      end select
   end subroutine one_row

   subroutine copy_chain(n, err)
      integer, intent(in) :: n
      integer, intent(out) :: err
      type(capnp_message_t), target :: src, dst
      type(capnp_ptr_t) :: root, copied
      integer :: nodes, follows
      integer(int32) :: leaf
      integer(int64) :: words
      call build_chain(src, n, root, err)
      if (err /= CAPNP_OK) return
      call capnp_message_init_builder(dst, err)
      if (err /= CAPNP_OK) return
      copied = capnp_copy(dst, root, err)
      if (err == CAPNP_OK) call walk_chain(copied, nodes, follows, leaf, err)
      if (err == CAPNP_OK) then
         if (nodes /= n .or. follows /= n - 1 .or. leaf /= int(n, int32)) err = 1
      end if
      if (err == CAPNP_OK) words = capnp_total_size(copied, err)
      if (err == CAPNP_OK) then
         if (words /= int(n, int64)*2_int64) err = 1
      end if
      call capnp_message_free(src)
      call capnp_message_free(dst)
   end subroutine copy_chain

   subroutine far_copy(n, err)
      integer, intent(in) :: n
      integer, intent(out) :: err
      type(capnp_message_t), target :: src, dst
      type(capnp_ptr_t) :: root, copied
      integer(int8), allocatable :: bytes(:)
      character(len=:), allocatable :: why
      integer(int64) :: words, expect
      expect = int(n, int64)*2_int64
      call far_bytes(n, bytes)
      call capnp_deserialize_bytes(bytes, src, err, depth_limit=huge(0), &
                                   traversal_words=10000000_int64)
      if (err /= CAPNP_OK) return
      why = ''
      root = capnp_root_why(src, err, why)
      if (err == CAPNP_OK) words = capnp_total_size(root, err)
      if (err == CAPNP_OK) then
         if (words /= expect) err = 1
      end if
      if (err /= CAPNP_OK) then
         call capnp_message_free(src)
         return
      end if
      call capnp_message_init_builder(dst, err)
      if (err == CAPNP_OK) copied = capnp_copy(dst, root, err)
      if (err == CAPNP_OK) words = capnp_total_size(copied, err)
      if (err == CAPNP_OK) then
         if (words /= expect) err = 1
      end if
      call capnp_message_free(src)
      call capnp_message_free(dst)
   end subroutine far_copy

   subroutine accessors(n, err)
      integer, intent(in) :: n
      integer, intent(out) :: err
      type(capnp_message_t), target :: src, dst
      type(capnp_ptr_t) :: root, copied, leaf, lst
      logical, allocatable :: bits(:)
      logical :: bit_in(0:3)
      integer(int8), allocatable :: i8s(:)
      integer(int8) :: i8_in(0:3)
      integer(int16), allocatable :: i16s(:)
      integer(int16) :: i16_in(0:3)
      integer(int32), allocatable :: i32s(:)
      integer(int32) :: i32_in(0:3)
      integer(int64), allocatable :: i64s(:)
      integer(int64) :: i64_in(0:3)
      character(len=:), allocatable :: text
      integer :: i
      bit_in = .true.
      i8_in = 3_int8
      i16_in = 5_int16
      i32_in = 7_int32
      i64_in = 9_int64
      call build_chain(src, n, root, err)
      if (err /= CAPNP_OK) return
      leaf = root
      do i = 1, n - 1
         leaf = capnp_getp(leaf, 0, err)
         if (err /= CAPNP_OK) return
      end do
      call hang_lists(src, leaf, bit_in, i8_in, i16_in, i32_in, i64_in, err)
      if (err /= CAPNP_OK) return
      call capnp_message_init_builder(dst, err)
      if (err /= CAPNP_OK) return
      copied = capnp_copy(dst, root, err)
      if (err /= CAPNP_OK) return
      leaf = copied
      do i = 1, n
         leaf = capnp_getp(leaf, 0, err)
         if (err /= CAPNP_OK) return
      end do
      lst = capnp_getp(leaf, 0, err)
      if (err == CAPNP_OK) call capnp_list_get_all_bool(lst, bits, err)
      if (err == CAPNP_OK) then
         if (.not. allocated(bits) .or. size(bits) /= 4 .or. .not. all(bits)) err = 1
      end if
      if (err == CAPNP_OK) call capnp_list_set_all_bool(lst, bit_in, err)
      lst = capnp_ptr_t()
      if (err == CAPNP_OK) lst = capnp_getp(leaf, 1, err)
      if (err == CAPNP_OK) call capnp_list_set_all_i8(lst, i8_in, err)
      if (err == CAPNP_OK) call capnp_list_get_all_i8(lst, i8s, err)
      if (err == CAPNP_OK) then
         if (.not. allocated(i8s) .or. size(i8s) /= 4 .or. any(i8s /= 3_int8)) err = 1
      end if
      lst = capnp_ptr_t()
      if (err == CAPNP_OK) lst = capnp_getp(leaf, 2, err)
      if (err == CAPNP_OK) call capnp_list_set_all_i16(lst, i16_in, err)
      if (err == CAPNP_OK) call capnp_list_get_all_i16(lst, i16s, err)
      if (err == CAPNP_OK) then
         if (.not. allocated(i16s) .or. size(i16s) /= 4 .or. any(i16s /= 5_int16)) err = 1
      end if
      lst = capnp_ptr_t()
      if (err == CAPNP_OK) lst = capnp_getp(leaf, 3, err)
      if (err == CAPNP_OK) call capnp_list_get_all_i32(lst, i32s, err)
      if (err == CAPNP_OK) then
         if (.not. allocated(i32s) .or. size(i32s) /= 4 .or. any(i32s /= 7_int32)) err = 1
      end if
      if (err == CAPNP_OK) call capnp_list_set_all_i32(lst, i32_in, err)
      lst = capnp_ptr_t()
      if (err == CAPNP_OK) lst = capnp_getp(leaf, 4, err)
      if (err == CAPNP_OK) call capnp_list_get_all_i64(lst, i64s, err)
      if (err == CAPNP_OK) then
         if (.not. allocated(i64s) .or. size(i64s) /= 4 .or. any(i64s /= 9_int64)) err = 1
      end if
      if (err == CAPNP_OK) call capnp_list_set_all_i64(lst, i64_in, err)
      lst = capnp_ptr_t()
      if (err == CAPNP_OK) lst = capnp_getp(leaf, 5, err)
      if (err == CAPNP_OK) call capnp_list_get_text(lst, 0, text, err)
      if (err == CAPNP_OK) then
         if (.not. allocated(text) .or. text /= 'depth-row') err = 1
      end if
      if (err == CAPNP_OK) call capnp_list_set_text(lst, 0, 'depth-set', err)
      if (err == CAPNP_OK) call capnp_list_get_text(lst, 0, text, err)
      if (err == CAPNP_OK) then
         if (.not. allocated(text) .or. text /= 'depth-set') err = 1
      end if
      call capnp_message_free(src)
      call capnp_message_free(dst)
   end subroutine accessors

   subroutine hang_lists(msg, host, bits, i8s, i16s, i32s, i64s, err)
      type(capnp_message_t), intent(inout), target :: msg
      type(capnp_ptr_t), intent(in) :: host
      logical, intent(in) :: bits(0:)
      integer(int8), intent(in) :: i8s(0:)
      integer(int16), intent(in) :: i16s(0:)
      integer(int32), intent(in) :: i32s(0:)
      integer(int64), intent(in) :: i64s(0:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: box, lst
      box = capnp_new_struct(msg, 0, 6, err)
      if (err /= CAPNP_OK) return
      call capnp_setp(host, 0, box, err)
      if (err /= CAPNP_OK) return
      lst = capnp_new_list(msg, CAPNP_SZ_BIT, 4_int64, err)
      if (err == CAPNP_OK) call capnp_list_set_all_bool(lst, bits, err)
      if (err == CAPNP_OK) call capnp_setp(box, 0, lst, err)
      lst = capnp_new_list(msg, CAPNP_SZ_BYTE, 4_int64, err)
      if (err == CAPNP_OK) call capnp_list_set_all_i8(lst, i8s, err)
      if (err == CAPNP_OK) call capnp_setp(box, 1, lst, err)
      lst = capnp_new_list(msg, CAPNP_SZ_TWO, 4_int64, err)
      if (err == CAPNP_OK) call capnp_list_set_all_i16(lst, i16s, err)
      if (err == CAPNP_OK) call capnp_setp(box, 2, lst, err)
      lst = capnp_new_list(msg, CAPNP_SZ_FOUR, 4_int64, err)
      if (err == CAPNP_OK) call capnp_list_set_all_i32(lst, i32s, err)
      if (err == CAPNP_OK) call capnp_setp(box, 3, lst, err)
      lst = capnp_new_list(msg, CAPNP_SZ_EIGHT, 4_int64, err)
      if (err == CAPNP_OK) call capnp_list_set_all_i64(lst, i64s, err)
      if (err == CAPNP_OK) call capnp_setp(box, 4, lst, err)
      lst = capnp_new_list(msg, CAPNP_SZ_PTR, 1_int64, err)
      if (err == CAPNP_OK) call capnp_list_set_text(lst, 0, 'depth-row', err)
      if (err == CAPNP_OK) call capnp_setp(box, 5, lst, err)
   end subroutine hang_lists

   subroutine build_chain(msg, n, root, err)
      type(capnp_message_t), intent(inout), target :: msg
      integer, intent(in) :: n
      type(capnp_ptr_t), intent(out) :: root
      integer, intent(out) :: err
      type(capnp_ptr_t) :: cur, nxt
      integer :: i
      call capnp_message_init_builder(msg, err)
      if (err /= CAPNP_OK) return
      root = capnp_new_struct(msg, 1, 1, err)
      if (err /= CAPNP_OK) return
      call capnp_set_i32(root, 0_int64, 1_int32, err)
      if (err /= CAPNP_OK) return
      call capnp_set_root(msg, root, err)
      if (err /= CAPNP_OK) return
      cur = root
      do i = 2, n
         nxt = capnp_new_struct(msg, 1, 1, err)
         if (err /= CAPNP_OK) return
         call capnp_set_i32(nxt, 0_int64, int(i, int32), err)
         if (err /= CAPNP_OK) return
         call capnp_setp(cur, 0, nxt, err)
         if (err /= CAPNP_OK) return
         cur = nxt
      end do
   end subroutine build_chain

   subroutine walk_chain(root, nodes, follows, leaf, err)
      type(capnp_ptr_t), intent(in) :: root
      integer, intent(out) :: nodes, follows
      integer(int32), intent(out) :: leaf
      integer, intent(out) :: err
      type(capnp_ptr_t) :: p, c
      nodes = 0
      follows = 0
      leaf = 0_int32
      err = CAPNP_OK
      p = root
      do
         if (p%kind /= CAPNP_PK_STRUCT) exit
         nodes = nodes + 1
         leaf = capnp_get_i32(p, 0_int64)
         if (p%pwords < 1) exit
         c = capnp_getp(p, 0, err)
         if (err /= CAPNP_OK) exit
         if (c%kind == CAPNP_PK_NULL) exit
         follows = follows + 1
         p = c
      end do
   end subroutine walk_chain

   subroutine far_bytes(n, bytes)
      integer, intent(in) :: n
      integer(int8), allocatable, intent(out) :: bytes(:)
      integer :: nsegs, header, i, stat
      integer(int64) :: off
      nsegs = n + 1
      header = (1 + nsegs)*4
      if (mod(header, 8) /= 0) header = header + 4
      allocate (bytes(0:header + (1 + n*4)*8 - 1), stat=stat)
      if (stat /= 0) then
         write (*, '(a)') 'far byte allocation failed'
         error stop 1
      end if
      bytes = 0_int8
      call cp_put_i32(bytes, 0_int64, int(nsegs - 1, int32))
      call cp_put_i32(bytes, 4_int64, 1_int32)
      do i = 1, n
         call cp_put_i32(bytes, int(4*(1 + i), int64), 4_int32)
      end do
      off = int(header, int64)
      call cp_put_i64(bytes, off, wp_make_far(.false., 0_int64, 1_int64))
      do i = 1, n
         off = int(header, int64) + 8_int64 + int(i - 1, int64)*32_int64
         call cp_put_i64(bytes, off, wp_make_struct(0_int32, 1_int32, 1_int32))
         if (i < n) then
            call cp_put_i64(bytes, off + 16_int64, &
                            wp_make_far(.false., 0_int64, int(i + 1, int64)))
         end if
      end do
   end subroutine far_bytes

end program depth_reach

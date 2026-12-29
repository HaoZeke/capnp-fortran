!> capnp_list_set_struct_i32 matches one capnp_set_u32 per element.
!> The canonical bytes match Cap'n Proto C++ 1.4.0.
program test_struct_bulk
   use capnp
   implicit none
   integer :: fails

   fails = 0
   call check_elem()
   call check_pair()
   call check_wide(4096)
   call check_prim()
   call check_errors()
   call check_empty()
   call check_reader()
   call check_field()
   if (fails /= 0) then
      write (*, *) fails, 'struct bulk checks failed'
      stop 1
   end if
   stop 0

contains

   subroutine check_elem()
      type(capnp_message_t), target :: bulk, elem
      integer(int32), target :: vals(0:3)
      vals = [3_int32, 20_int32, 37_int32, -1_int32]
      call build_bulk(bulk, 4_int64, 1, 1, 0_int64, vals, -1_int64, vals)
      call build_elem(elem, 4_int64, 1, 1, 0_int64, vals, -1_int64, vals)
      call same(bulk, elem, 'elem: bulk and element')
      call expect_file(bulk, 'test/fixtures/struct-list-elem.canon.bin', 'elem')
      call capnp_message_free(bulk)
      call capnp_message_free(elem)
   end subroutine check_elem

   subroutine check_pair()
      type(capnp_message_t), target :: bulk, elem
      integer(int32), target :: a(0:1), b(0:1)
      a = [1_int32, -1_int32]
      b = [2_int32, 7_int32]
      call build_bulk(bulk, 2_int64, 1, 1, 0_int64, a, 4_int64, b)
      call build_elem(elem, 2_int64, 1, 1, 0_int64, a, 4_int64, b)
      call same(bulk, elem, 'pair: bulk and element')
      call expect_file(bulk, 'test/fixtures/struct-list-pair.canon.bin', 'pair')
      call capnp_message_free(bulk)
      call capnp_message_free(elem)
   end subroutine check_pair

   subroutine check_wide(n)
      integer, intent(in) :: n
      type(capnp_message_t), target :: bulk, elem
      integer(int32), allocatable, target :: vals(:)
      integer :: i
      allocate (vals(0:n - 1))
      do i = 0, n - 1
         vals(i) = int(i, int32)*17_int32 + 3_int32
      end do
      call build_bulk(bulk, int(n, int64), 1, 1, 0_int64, vals, -1_int64, vals)
      call build_elem(elem, int(n, int64), 1, 1, 0_int64, vals, -1_int64, vals)
      call same(bulk, elem, 'wide: bulk and element')
      call capnp_message_free(bulk)
      call capnp_message_free(elem)
   end subroutine check_wide

   subroutine check_prim()
      type(capnp_message_t), target :: msg, other
      type(capnp_ptr_t) :: root, lst, el
      integer(int32), target :: vals(0:3)
      integer :: err, i
      vals = [4_int32, 5_int32, 6_int32, -2_int32]
      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 0, 1, err)
      lst = capnp_new_list(msg, CAPNP_SZ_EIGHT, 4_int64, err)
      call capnp_list_set_struct_i32(lst, 4_int64, vals, err)
      call capnp_setp(root, 0, lst, err)
      call capnp_set_root(msg, root, err)
      call capnp_message_init_builder(other, err)
      root = capnp_new_struct(other, 0, 1, err)
      lst = capnp_new_list(other, CAPNP_SZ_EIGHT, 4_int64, err)
      do i = 0, 3
         el = capnp_list_get_struct(lst, i, err)
         call capnp_set_u32(el, 4_int64, int(vals(i), int64), err)
      end do
      call capnp_setp(root, 0, lst, err)
      call capnp_set_root(other, root, err)
      call same(msg, other, 'prim8: bulk and element')
      call capnp_message_free(msg)
      call capnp_message_free(other)

      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 0, 1, err)
      lst = capnp_new_list(msg, CAPNP_SZ_FOUR, 4_int64, err)
      call capnp_list_set_struct_i32(lst, 0_int64, vals, err)
      call capnp_setp(root, 0, lst, err)
      call capnp_set_root(msg, root, err)
      call capnp_message_init_builder(other, err)
      root = capnp_new_struct(other, 0, 1, err)
      lst = capnp_new_list(other, CAPNP_SZ_FOUR, 4_int64, err)
      call capnp_list_set_items_i32(lst, vals, err)
      call capnp_setp(root, 0, lst, err)
      call capnp_set_root(other, root, err)
      call same(msg, other, 'prim4: bulk and items')
      call capnp_message_free(msg)
      call capnp_message_free(other)
   end subroutine check_prim

   subroutine check_errors()
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root, lst
      integer(int32), target :: vals(0:3), shortv(0:1)
      integer(int8), allocatable :: before(:), after(:)
      integer :: err
      vals = [1_int32, 2_int32, 3_int32, 4_int32]
      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 0, 1, err)
      lst = capnp_new_composite_list(msg, 4_int64, 1, 1, err)
      call capnp_list_set_struct_i32(lst, 0_int64, vals, err)
      call note(err == CAPNP_OK, 'errors: first store')
      call capnp_setp(root, 0, lst, err)
      call capnp_set_root(msg, root, err)
      call capnp_canonicalize(msg, before, err)
      call capnp_list_set_struct_i32(lst, 8_int64, vals, err)
      call note(err == CAPNP_ERR_BOUNDS, 'errors: offset 8')
      call capnp_list_set_struct_i32(lst, -1_int64, vals, err)
      call note(err == CAPNP_ERR_BOUNDS, 'errors: negative offset')
      call capnp_list_set_struct_i32(lst, 0_int64, shortv, err)
      call note(err == CAPNP_ERR_ARG, 'errors: short array')
      lst%frozen = .true.
      call capnp_list_set_struct_i32(lst, 0_int64, vals, err)
      call note(err == CAPNP_ERR_ARG, 'errors: frozen')
      call capnp_canonicalize(msg, after, err)
      if (err /= CAPNP_OK) then
         call note(.false., 'errors: bytes stay')
      else if (.not. allocated(before) .or. .not. allocated(after)) then
         call note(.false., 'errors: bytes stay')
      else if (size(before) /= size(after)) then
         call note(.false., 'errors: bytes stay')
      else
         call note(all(before == after), 'errors: bytes stay')
      end if
      call capnp_message_free(msg)

      call capnp_message_init_builder(msg, err)
      lst = capnp_new_list(msg, CAPNP_SZ_PTR, 4_int64, err)
      call capnp_list_set_struct_i32(lst, 0_int64, vals, err)
      call note(err == CAPNP_ERR_KIND, 'errors: pointer list')
      call capnp_message_free(msg)

      call capnp_message_init_builder(msg, err)
      lst = capnp_new_list(msg, CAPNP_SZ_BIT, 4_int64, err)
      call capnp_list_set_struct_i32(lst, 0_int64, vals, err)
      call note(err == CAPNP_ERR_KIND, 'errors: bit list')
      call capnp_message_free(msg)

      call capnp_message_init_builder(msg, err)
      lst = capnp_new_list(msg, CAPNP_SZ_BYTE, 4_int64, err)
      call capnp_list_set_struct_i32(lst, 0_int64, vals, err)
      call note(err == CAPNP_ERR_BOUNDS, 'errors: byte list')
      call capnp_message_free(msg)

      call capnp_message_init_builder(msg, err)
      lst = capnp_new_composite_list(msg, 4_int64, 0, 1, err)
      call capnp_list_set_struct_i32(lst, 0_int64, vals, err)
      call note(err == CAPNP_ERR_KIND, 'errors: pointer-only struct')
      call capnp_message_free(msg)

      call capnp_message_init_builder(msg, err)
      lst = capnp_new_composite_list(msg, 0_int64, 1, 1, err)
      call capnp_list_set_struct_i32(lst, 0_int64, vals(0:0), err)
      ! size 1 against length 0
      call note(err == CAPNP_ERR_ARG, 'errors: empty length')
      call capnp_message_free(msg)
   end subroutine check_errors

   subroutine check_empty()
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: lst
      integer(int32), target :: none(1:0), one(0:0)
      integer :: err
      call capnp_message_init_builder(msg, err)
      lst = capnp_new_list(msg, CAPNP_SZ_BIT, 0_int64, err)
      call capnp_list_set_struct_i32(lst, 0_int64, none, err)
      call note(err == CAPNP_ERR_KIND, 'empty: bit list')
      call capnp_message_free(msg)

      call capnp_message_init_builder(msg, err)
      lst = capnp_new_list(msg, CAPNP_SZ_PTR, 0_int64, err)
      call capnp_list_set_struct_i32(lst, 0_int64, none, err)
      call note(err == CAPNP_ERR_KIND, 'empty: pointer list')
      call capnp_message_free(msg)

      call capnp_message_init_builder(msg, err)
      lst = capnp_new_list(msg, CAPNP_SZ_BYTE, 0_int64, err)
      call capnp_list_set_struct_i32(lst, 0_int64, none, err)
      call note(err == CAPNP_ERR_BOUNDS, 'empty: byte list')
      call capnp_list_set_struct_i32(lst, huge(0_int64)/8_int64, none, err)
      call note(err == CAPNP_ERR_BOUNDS, 'empty: byte huge offset')
      call capnp_message_free(msg)

      call capnp_message_init_builder(msg, err)
      lst = capnp_new_list(msg, CAPNP_SZ_TWO, 0_int64, err)
      call capnp_list_set_struct_i32(lst, 0_int64, none, err)
      call note(err == CAPNP_ERR_BOUNDS, 'empty: two-byte list')
      call capnp_message_free(msg)

      call capnp_message_init_builder(msg, err)
      lst = capnp_new_composite_list(msg, 0_int64, 0, 1, err)
      call capnp_list_set_struct_i32(lst, 0_int64, none, err)
      call note(err == CAPNP_ERR_KIND, 'empty: pointer-only struct')
      call capnp_message_free(msg)

      call capnp_message_init_builder(msg, err)
      lst = capnp_new_composite_list(msg, 0_int64, 1, 0, err)
      call capnp_list_set_struct_i32(lst, 8_int64, none, err)
      call note(err == CAPNP_ERR_BOUNDS, 'empty: offset 8')
      call capnp_list_set_struct_i32(lst, 0_int64, none, err)
      call note(err == CAPNP_OK, 'empty: offset 0')
      call capnp_list_set_struct_i32(lst, huge(0_int64)/8_int64, none, err)
      call note(err == CAPNP_ERR_BOUNDS, 'empty: composite huge offset')
      call capnp_message_free(msg)

      call capnp_message_init_builder(msg, err)
      lst = capnp_new_list(msg, CAPNP_SZ_FOUR, 0_int64, err)
      call capnp_list_set_struct_i32(lst, 0_int64, none, err)
      call note(err == CAPNP_OK, 'empty: int32 list')
      call capnp_list_set_struct_i32(lst, huge(0_int64)/8_int64 - 4_int64, none, err)
      call note(err == CAPNP_ERR_BOUNDS, 'empty: offset 4 below huge/8')
      call capnp_list_set_struct_i32(lst, huge(0_int64)/8_int64 - 3_int64, none, err)
      call note(err == CAPNP_ERR_BOUNDS, 'empty: int32 huge-3')
      call capnp_list_set_struct_i32(lst, huge(0_int64)/8_int64 - 2_int64, none, err)
      call note(err == CAPNP_ERR_BOUNDS, 'empty: int32 huge-2')
      call capnp_list_set_struct_i32(lst, huge(0_int64)/8_int64 - 1_int64, none, err)
      call note(err == CAPNP_ERR_BOUNDS, 'empty: int32 huge-1')
      call capnp_list_set_struct_i32(lst, huge(0_int64)/8_int64, none, err)
      call note(err == CAPNP_ERR_BOUNDS, 'empty: int32 huge offset')
      call capnp_list_set_struct_i32(lst, 0_int64, one, err)
      call note(err == CAPNP_ERR_ARG, 'empty: long array')
      call capnp_message_free(msg)
   end subroutine check_empty

   subroutine check_reader()
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: lst
      integer(int32), target :: vals(0:3)
      integer(int8), allocatable :: before(:), after(:)
      integer :: err, es
      vals = [1_int32, 2_int32, 3_int32, 4_int32]
      call capnp_message_init_builder(msg, err)
      lst = capnp_new_list(msg, CAPNP_SZ_FOUR, 4_int64, err)
      msg%is_builder = .false.
      call capnp_serialize_bytes(msg, before, err)
      call capnp_list_set_struct_i32(lst, 0_int64, vals, es)
      call capnp_serialize_bytes(msg, after, err)
      call note(es == CAPNP_ERR_ARG .and. err == CAPNP_OK, 'reader: status')
      if (.not. allocated(before) .or. .not. allocated(after)) then
         call note(.false., 'reader: bytes')
      else if (size(before) /= size(after)) then
         call note(.false., 'reader: bytes')
      else
         call note(all(before == after), 'reader: bytes')
      end if
      call capnp_message_free(msg)
   end subroutine check_reader

   subroutine build_bulk(msg, n, dwords, pwords, off0, a, off1, b)
      type(capnp_message_t), intent(inout), target :: msg
      integer(int64), intent(in) :: n, off0, off1
      integer, intent(in) :: dwords, pwords
      integer(int32), intent(in), target :: a(0:), b(0:)
      type(capnp_ptr_t) :: root, lst
      integer :: err
      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 0, 1, err)
      lst = capnp_new_composite_list(msg, n, dwords, pwords, err)
      call capnp_list_set_struct_i32(lst, off0, a, err)
      if (off1 >= 0_int64) call capnp_list_set_struct_i32(lst, off1, b, err)
      call capnp_setp(root, 0, lst, err)
      call capnp_set_root(msg, root, err)
      call note(err == CAPNP_OK, 'bulk build')
   end subroutine build_bulk

   subroutine build_elem(msg, n, dwords, pwords, off0, a, off1, b)
      type(capnp_message_t), intent(inout), target :: msg
      integer(int64), intent(in) :: n, off0, off1
      integer, intent(in) :: dwords, pwords
      integer(int32), intent(in) :: a(0:), b(0:)
      type(capnp_ptr_t) :: root, lst, el
      integer :: err, i
      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 0, 1, err)
      lst = capnp_new_composite_list(msg, n, dwords, pwords, err)
      do i = 0, int(n) - 1
         el = capnp_list_get_struct(lst, i, err)
         call capnp_set_u32(el, off0, int(a(i), int64), err)
         if (off1 >= 0_int64) call capnp_set_u32(el, off1, int(b(i), int64), err)
      end do
      call capnp_setp(root, 0, lst, err)
      call capnp_set_root(msg, root, err)
      call note(err == CAPNP_OK, 'element build')
   end subroutine build_elem

   subroutine same(a, b, label)
      type(capnp_message_t), intent(inout), target :: a, b
      character(len=*), intent(in) :: label
      integer(int8), allocatable :: xa(:), xb(:)
      integer :: err
      call capnp_canonicalize(a, xa, err)
      call note(err == CAPNP_OK, label//' canon a')
      if (err /= CAPNP_OK) return
      call capnp_canonicalize(b, xb, err)
      call note(err == CAPNP_OK, label//' canon b')
      if (err /= CAPNP_OK) return
      if (.not. allocated(xa) .or. .not. allocated(xb)) then
         call note(.false., label)
         return
      end if
      if (size(xa) /= size(xb)) then
         call note(.false., label)
         return
      end if
      call note(all(xa == xb), label)
   end subroutine same

   subroutine expect_file(msg, path, label)
      type(capnp_message_t), intent(inout), target :: msg
      character(len=*), intent(in) :: path, label
      integer(int8), allocatable :: got(:), exp(:)
      integer :: err
      call capnp_read_file(path, exp, err)
      call note(err == CAPNP_OK, label//' fixture')
      if (err /= CAPNP_OK) return
      call capnp_canonicalize(msg, got, err)
      call note(err == CAPNP_OK, label//' canonical status')
      if (err /= CAPNP_OK) return
      if (.not. allocated(got) .or. .not. allocated(exp)) then
         call note(.false., label//' canonical')
         return
      end if
      if (size(got) /= size(exp)) then
         call note(.false., label//' canonical')
         return
      end if
      call note(all(got == exp), label//' canonical')
   end subroutine expect_file

   subroutine check_field()
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: st
      integer(int8), allocatable :: before(:), after(:)
      integer(int64) :: base, offs(4)
      integer :: err, i
      integer(int32) :: g32
      integer(int64) :: g64
      base = huge(0_int64)/8_int64
      offs = [base - 3_int64, base - 2_int64, base - 1_int64, base]
      call capnp_message_init_builder(msg, err)
      st = capnp_new_struct(msg, 0, 1, err)
      call capnp_serialize_bytes(msg, before, err)
      call capnp_set_i32(st, 0_int64, 1_int32, err)
      call note(err == CAPNP_ERR_BOUNDS, 'field: empty offset 0')
      call capnp_set_i32(st, -1_int64, 1_int32, err)
      call note(err == CAPNP_ERR_BOUNDS, 'field: negative')
      call capnp_set_i32(st, base - 4_int64, 1_int32, err)
      call note(err == CAPNP_ERR_BOUNDS, 'field: i32 4 below huge/8')
      do i = 1, 4
         call capnp_set_i32(st, offs(i), 7_int32, err)
         call note(err == CAPNP_ERR_BOUNDS, 'field: i32 huge')
         call capnp_set_u32(st, offs(i), 7_int64, err)
         call note(err == CAPNP_ERR_BOUNDS, 'field: u32 huge')
         call capnp_set_f32(st, offs(i), 1.0_real32, err)
         call note(err == CAPNP_ERR_BOUNDS, 'field: f32 huge')
         call capnp_set_i64(st, offs(i) - 4_int64, 1_int64, err)
         call note(err == CAPNP_ERR_BOUNDS, 'field: i64 huge')
      end do
      g32 = capnp_get_i32(st, offs(1))
      call note(g32 == 0_int32, 'field: get i32 huge')
      g64 = capnp_get_i64(st, base - 7_int64)
      call note(g64 == 0_int64, 'field: get i64 huge')
      call note(capnp_get_f32(st, offs(1)) == 0.0_real32, 'field: get f32 huge')
      call capnp_serialize_bytes(msg, after, err)
      if (err /= CAPNP_OK) then
         call note(.false., 'field: bytes')
      else if (.not. allocated(before) .or. .not. allocated(after)) then
         call note(.false., 'field: bytes')
      else if (size(before) /= size(after)) then
         call note(.false., 'field: bytes')
      else
         call note(all(before == after), 'field: bytes')
      end if
      call capnp_message_free(msg)
      call capnp_message_init_builder(msg, err)
      st = capnp_new_struct(msg, 1, 0, err)
      call capnp_set_i32(st, 0_int64, 42_int32, err)
      g32 = capnp_get_i32(st, 0_int64)
      call note(err == CAPNP_OK .and. g32 == 42_int32, 'field: low word')
      call capnp_set_i32(st, 4_int64, 7_int32, err)
      g32 = capnp_get_i32(st, 4_int64)
      call note(err == CAPNP_OK .and. g32 == 7_int32, 'field: high word')
      call capnp_set_i32(st, 5_int64, 1_int32, err)
      call note(err == CAPNP_ERR_BOUNDS, 'field: past the word')
      call capnp_set_i64(st, 0_int64, 9_int64, err)
      g64 = capnp_get_i64(st, 0_int64)
      call note(err == CAPNP_OK .and. g64 == 9_int64, 'field: i64 in word')
      g32 = capnp_get_i32(st, 0_int64)
      call note(g32 == 9_int32, 'field: i32 reads the low half')
      call capnp_set_i32(st, offs(1), 1_int32, err)
      call note(err == CAPNP_ERR_BOUNDS, 'field: one word huge')
      g32 = capnp_get_i32(st, 0_int64)
      call note(g32 == 9_int32, 'field: low half after huge')
      call capnp_message_free(msg)
   end subroutine check_field

   subroutine note(ok, label)
      logical, intent(in) :: ok
      character(len=*), intent(in) :: label
      if (.not. ok) then
         fails = fails + 1
         write (*, *) 'FAIL', label
      end if
   end subroutine note
end program test_struct_bulk

!> Builder gets widen a struct or a list of structs the way Cap'n Proto
!> C++ 1.4.0 does. Canonical bytes drop orphans, so the framed segment
!> bytes are what show a skipped body clear or an extra word.
module test_upgrade
   use testdrive, only: unittest_type, error_type, check, test_failed
   use capnp
   use upgrade_capnp
   implicit none
   private
   public :: collect_upgrade

contains

   subroutine collect_upgrade(testsuite)
      type(unittest_type), allocatable, intent(out) :: testsuite(:)
      allocate (testsuite(19))
      testsuite(1)%name = "struct-pointer"
      testsuite(1)%test => t_struct
      testsuite(2)%name = "list-int32"
      testsuite(2)%test => t_list
      testsuite(3)%name = "list-void"
      testsuite(3)%test => t_void
      testsuite(4)%name = "list-composite"
      testsuite(4)%test => t_wide
      testsuite(5)%name = "null-struct"
      testsuite(5)%test => t_null
      testsuite(6)%name = "pointer-default"
      testsuite(6)%test => t_default
      testsuite(7)%name = "far-child"
      testsuite(7)%test => t_far
      testsuite(8)%name = "double-far"
      testsuite(8)%test => t_dfar
      testsuite(9)%name = "shared-text"
      testsuite(9)%test => t_share
      testsuite(10)%name = "text-100000"
      testsuite(10)%test => t_big
      testsuite(11)%name = "self-pointer"
      testsuite(11)%test => t_self
      testsuite(12)%name = "pointer-list-cycle"
      testsuite(12)%test => t_cycle
      testsuite(13)%name = "bit-list"
      testsuite(13)%test => t_bit
      testsuite(14)%name = "bit-list-empty"
      testsuite(14)%test => t_bit0
      testsuite(15)%name = "kind-struct"
      testsuite(15)%test => t_kind_struct
      testsuite(16)%name = "kind-list"
      testsuite(16)%test => t_kind_list
      testsuite(17)%name = "orphan-text"
      testsuite(17)%test => t_orphan
      testsuite(18)%name = "pad-owned"
      testsuite(18)%test => t_pad_owned
      testsuite(19)%name = "pad-unowned"
      testsuite(19)%test => t_pad_unowned
   end subroutine collect_upgrade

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

   logical function same_bytes(a, b)
      integer(int8), intent(in) :: a(:), b(:)
      same_bytes = size(a) == size(b)
      if (same_bytes .and. size(a) > 0) same_bytes = all(a == b)
   end function same_bytes

   subroutine expect_file(error, got, path, name)
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), intent(in) :: got(:)
      character(len=*), intent(in) :: path, name
      integer(int8), allocatable :: want(:)
      character(len=160) :: buf
      integer :: err
      if (allocated(error)) return
      call capnp_read_file(path, want, err)
      if (err /= CAPNP_OK) then
         call note(error, name//' missing '//path)
         return
      end if
      if (.not. same_bytes(got, want)) then
         write (buf, '(a,1x,i0,a,i0)') name, size(got), ' vs ', size(want)
         call note(error, trim(buf))
      end if
   end subroutine expect_file

   subroutine expect_canon(error, msg, path, name)
      type(error_type), allocatable, intent(inout) :: error
      type(capnp_message_t), intent(inout), target :: msg
      character(len=*), intent(in) :: path, name
      integer(int8), allocatable :: got(:)
      integer :: err
      if (allocated(error)) return
      call capnp_canonicalize(msg, got, err)
      if (err /= CAPNP_OK) then
         call note(error, name//' canon err')
         return
      end if
      call expect_file(error, got, path, name)
   end subroutine expect_canon

   subroutine expect_framed(error, msg, path, name)
      type(error_type), allocatable, intent(inout) :: error
      type(capnp_message_t), intent(in) :: msg
      character(len=*), intent(in) :: path, name
      integer(int8), allocatable :: got(:)
      integer :: err
      if (allocated(error)) return
      call capnp_serialize_bytes(msg, got, err)
      if (err /= CAPNP_OK) then
         call note(error, name//' frame err')
         return
      end if
      call expect_file(error, got, path, name)
   end subroutine expect_framed

   function ptr_word(p, slot) result(w)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: slot
      integer(int64) :: w, off
      off = p%off + int(p%dwords, int64)*8_int64 + int(slot, int64)*8_int64
      call capnp_message_table(p%msg, capnp__s1)
      call capnp_seg_view(capnp__s1(p%seg), capnp__sb1, p%msg)
      w = cp_get_i64(capnp__sb1, off)
   end function ptr_word

   function byte_at(p, i) result(v)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: i
      integer :: v
      call capnp_message_table(p%msg, capnp__s1)
      call capnp_seg_view(capnp__s1(p%seg), capnp__sb1, p%msg)
      v = iand(int(capnp__sb1(p%off + i), int32), 255)
   end function byte_at

   subroutine t_struct(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg, reader
      type(old_t) :: old
      type(new_t) :: neu
      integer(int8), allocatable :: bytes(:), before(:), after(:)
      character(len=:), allocatable :: text
      integer(int64) :: n0, n1, n2
      integer :: err

      call capnp_message_init_builder(msg, err)
      old = old_new_root(msg, err)
      call old_a_set(old, 42_int64, err)
      call old_t_set(old, 'hi', err)
      call capnp_serialize_bytes(msg, bytes, err)
      call check_(error, err == CAPNP_OK, 'struct: build')

      call capnp_deserialize_bytes(bytes, reader, err)
      call capnp_canonicalize(reader, before, err)
      n0 = capnp_message_nbytes(reader)
      neu = new_read_root(reader, err)
      call capnp_canonicalize(reader, after, err)
      call check_(error, err == CAPNP_OK, 'struct: reader get')
      call check_(error, same_bytes(before, after), 'struct: reader bytes')
      call check_(error, capnp_message_nbytes(reader) == n0, 'struct: reader size')

      n0 = capnp_message_nbytes(msg)
      neu = new_read_root(msg, err)
      n1 = capnp_message_nbytes(msg)
      call check_(error, err == CAPNP_OK, 'struct: upgrade')
      call check_(error, n1 - n0 == 32_int64, 'struct: grew by the new body')
      neu = new_read_root(msg, err)
      n2 = capnp_message_nbytes(msg)
      call check_(error, err == CAPNP_OK .and. n2 == n1, 'struct: second get')
      call check_(error, new_a_get(neu) == 42_int64, 'struct: a')
      call new_t_get(neu, text, err)
      call check_(error, err == CAPNP_OK .and. text == 'hi', 'struct: t')
      call new_b_set(neu, 5_int64, err)
      call new_u_set(neu, 'zz', err)
      call check_(error, err == CAPNP_OK, 'struct: set new fields')
      call expect_canon(error, msg, 'test/fixtures/upgrade-struct.canonical.bin', &
                        'struct canon')
      call expect_framed(error, msg, 'test/fixtures/upgrade-struct.framed.bin', &
                         'struct framed')
      call capnp_message_free(msg)
      call capnp_message_free(reader)
   end subroutine t_struct

   subroutine t_list(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(old_wrap_t) :: old
      type(new_wrap_t) :: neu
      type(el_t) :: e0, e1
      type(capnp_ptr_t) :: lst
      integer :: err

      call capnp_message_init_builder(msg, err)
      old = old_wrap_new_root(msg, err)
      call check_(error, err == CAPNP_OK, 'list: root')
      lst = old_wrap_xs_init(old, 2_int64, err)
      call check_(error, err == CAPNP_OK, 'list: init')
      call capnp_list_set_i32(old_wrap_xs_get(old, err), 0_int64, 10_int32, err)
      call capnp_list_set_i32(old_wrap_xs_get(old, err), 1_int64, 20_int32, err)
      neu = new_wrap_read_root(msg, err)
      call check_(error, err == CAPNP_OK, 'list: upgrade')
      e0 = new_wrap_xs_get_elem(neu, 0, err)
      e1 = new_wrap_xs_get_elem(neu, 1, err)
      call el_b_set(e0, 3_int32, err)
      call el_b_set(e1, 4_int32, err)
      call check_(error, err == CAPNP_OK, 'list: set b')
      call check_(error, el_a_get(e0) == 10_int32 .and. el_a_get(e1) == 20_int32, &
                  'list: a kept')
      call expect_canon(error, msg, 'test/fixtures/upgrade-list.canonical.bin', 'list canon')
      call expect_framed(error, msg, 'test/fixtures/upgrade-list.framed.bin', 'list framed')
      call capnp_message_free(msg)
   end subroutine t_list

   subroutine t_void(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(void_wrap_t) :: old
      type(el_wrap_t) :: neu
      type(el_t) :: e
      type(capnp_ptr_t) :: lst
      integer :: err

      call capnp_message_init_builder(msg, err)
      old = void_wrap_new_root(msg, err)
      lst = void_wrap_xs_init(old, 3_int64, err)
      neu = el_wrap_read_root(msg, err)
      call check_(error, err == CAPNP_OK, 'void: upgrade')
      e = el_wrap_xs_get_elem(neu, 1, err)
      call el_a_set(e, 9_int32, err)
      call check_(error, err == CAPNP_OK, 'void: set')
      call expect_canon(error, msg, 'test/fixtures/upgrade-void.canonical.bin', 'void canon')
      call expect_framed(error, msg, 'test/fixtures/upgrade-void.framed.bin', 'void framed')
      call capnp_message_free(msg)
   end subroutine t_void

   subroutine t_wide(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg, wide
      type(tiny_list_t) :: old
      type(wide_list_t) :: neu, built
      type(tiny_t) :: t0, t1
      type(wide_t) :: e
      type(capnp_ptr_t) :: lst
      integer(int64) :: n0, n1
      integer :: err

      call capnp_message_init_builder(msg, err)
      old = tiny_list_new_root(msg, err)
      lst = tiny_list_xs_init(old, 2_int64, err)
      t0 = tiny_list_xs_get_elem(old, 0, err)
      t1 = tiny_list_xs_get_elem(old, 1, err)
      call tiny_a_set(t0, 10_int32, err)
      call tiny_a_set(t1, 20_int32, err)
      neu = wide_list_read_root(msg, err)
      call check_(error, err == CAPNP_OK, 'wide: upgrade')
      e = wide_list_xs_get_elem(neu, 0, err)
      call wide_c_set(e, 99_int64, err)
      call check_(error, err == CAPNP_OK, 'wide: set c')
      call check_(error, wide_a_get(e) == 10_int32, 'wide: a')
      call expect_canon(error, msg, 'test/fixtures/upgrade-wide.canonical.bin', 'wide canon')
      call expect_framed(error, msg, 'test/fixtures/upgrade-wide.framed.bin', 'wide framed')

      call capnp_message_init_builder(wide, err)
      built = wide_list_new_root(wide, err)
      lst = wide_list_xs_init(built, 1_int64, err)
      n0 = capnp_message_nbytes(wide)
      built = wide_list_read_root(wide, err)
      n1 = capnp_message_nbytes(wide)
      call check_(error, err == CAPNP_OK .and. n1 == n0, 'wide: already fits')
      call capnp_message_free(msg)
      call capnp_message_free(wide)
   end subroutine t_wide

   subroutine t_null(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(host_t) :: host
      type(inner_t) :: p
      integer :: err

      call capnp_message_init_builder(msg, err)
      host = host_new_root(msg, err)
      p = host_p_get(host, err)
      call check_(error, err == CAPNP_OK, 'null: get')
      call check_(error, host_p_has(host), 'null: has')
      call inner_x_set(p, 3_int32, err)
      call check_(error, err == CAPNP_OK .and. inner_x_get(p) == 3_int32, 'null: x')
      call expect_canon(error, msg, 'test/fixtures/upgrade-null.canonical.bin', 'null canon')
      call expect_framed(error, msg, 'test/fixtures/upgrade-null.framed.bin', 'null framed')
      call capnp_message_free(msg)
   end subroutine t_null

   subroutine t_default(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(host_t) :: host
      type(inner_t) :: q
      integer :: err

      call capnp_message_init_builder(msg, err)
      host = host_new_root(msg, err)
      q = host_q_get(host, err)
      call check_(error, err == CAPNP_OK, 'default: get')
      call check_(error, inner_x_get(q) == 8_int32, 'default: x is the pointer default')
      call capnp_message_free(msg)
   end subroutine t_default

   subroutine t_far(error)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(old_t) :: old
      type(new_t) :: neu
      type(capnp_ptr_t) :: child
      integer(int64) :: w, len1
      integer :: err, seg
      integer(int64) :: off

      call capnp_message_init_builder(msg, err, first_words=3_int64)
      old = old_new_root(msg, err)
      call old_a_set(old, 42_int64, err)
      call old_t_set(old, 'hi', err)
      w = ptr_word(old%p, 0)
      child = capnp_getp(old%p, 0, err)
      seg = child%seg
      off = child%off
      call capnp_message_table(msg, capnp__s1)
      len1 = capnp__s1(1)%len
      call check_(error, wp_kind(w) == CAPNP_WK_FAR .and. .not. wp_far_two(w), &
                  'far: text starts far')
      neu = new_read_root(msg, err)
      child = capnp_getp(neu%p, 0, err)
      w = ptr_word(neu%p, 0)
      call check_(error, err == CAPNP_OK, 'far: upgrade')
      call check_(error, child%seg == seg .and. child%off == off, 'far: text stayed')
      call capnp_message_table(msg, capnp__s1)
      call check_(error, capnp__s1(1)%len == len1, 'far: source segment stayed')
      call check_(error, wp_kind(w) == CAPNP_WK_FAR .and. .not. wp_far_two(w), &
                  'far: pointer copied')
      call new_b_set(neu, 5_int64, err)
      call new_u_set(neu, 'zz', err)
      call expect_framed(error, msg, 'test/fixtures/upgrade-far.framed.bin', 'far framed')
      call capnp_message_free(msg)
   end subroutine t_far

   subroutine t_dfar(error)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(old_t) :: old
      type(new_t) :: neu
      type(capnp_ptr_t) :: child
      integer(int64) :: w
      integer :: err, seg
      integer(int64) :: off

      call capnp_message_init_builder(msg, err, first_words=4_int64)
      old = old_new_root(msg, err)
      call old_a_set(old, 42_int64, err)
      call old_t_set(old, 'hi', err)
      w = ptr_word(old%p, 0)
      child = capnp_getp(old%p, 0, err)
      seg = child%seg
      off = child%off
      call check_(error, wp_kind(w) /= CAPNP_WK_FAR, 'dfar: text starts near')
      call capnp_message_table(msg, capnp__s1)
      call check_(error, capnp__s1(1)%len == 32_int64, 'dfar: segment is full')
      neu = new_read_root(msg, err)
      child = capnp_getp(neu%p, 0, err)
      w = ptr_word(neu%p, 0)
      call check_(error, err == CAPNP_OK, 'dfar: upgrade')
      call check_(error, child%seg == seg .and. child%off == off, 'dfar: text stayed')
      call capnp_message_table(msg, capnp__s1)
      call check_(error, capnp__s1(1)%len == 32_int64, 'dfar: source segment stayed')
      call check_(error, wp_kind(w) == CAPNP_WK_FAR .and. wp_far_two(w), &
                  'dfar: landing pad is double-far')
      call new_b_set(neu, 5_int64, err)
      call expect_framed(error, msg, 'test/fixtures/upgrade-dfar.framed.bin', 'dfar framed')
      call capnp_message_free(msg)
   end subroutine t_dfar

   subroutine t_share(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(share_t) :: s
      type(share_wide_t) :: w
      type(capnp_ptr_t) :: blob
      character(len=:), allocatable :: left, right
      integer(int64) :: n0, n1
      integer :: err

      call capnp_message_init_builder(msg, err)
      s = share_new_root(msg, err)
      call share_left_set(s, 'hi', err)
      blob = capnp_getp(s%p, 0, err)
      call capnp_setp(s%p, 1, blob, err)
      n0 = capnp_message_nbytes(msg)
      w = share_wide_read_root(msg, err)
      n1 = capnp_message_nbytes(msg)
      call check_(error, err == CAPNP_OK, 'share: upgrade')
      call check_(error, n1 - n0 == 24_int64, 'share: grew by the new body')
      call share_wide_left_get(w, left, err)
      call share_wide_right_get(w, right, err)
      call check_(error, err == CAPNP_OK .and. left == 'hi' .and. right == 'hi', &
                  'share: both texts')
      call capnp_message_free(msg)
   end subroutine t_share

   subroutine t_big(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(old_t) :: old
      type(new_t) :: neu
      character(len=:), allocatable :: big, text
      integer(int64) :: n0, n1, n2
      integer :: err

      big = repeat('x', 100000)
      call capnp_message_init_builder(msg, err)
      old = old_new_root(msg, err)
      call old_a_set(old, 1_int64, err)
      n0 = capnp_message_nbytes(msg)
      call old_t_set(old, big, err)
      n1 = capnp_message_nbytes(msg)
      neu = new_read_root(msg, err)
      n2 = capnp_message_nbytes(msg)
      call check_(error, err == CAPNP_OK, 'big: upgrade')
      call check_(error, n2 - n1 == 32_int64, 'big: text was not copied')
      neu = new_read_root(msg, err)
      call check_(error, err == CAPNP_OK, 'big: second get')
      call check_(error, capnp_message_nbytes(msg) == n2, 'big: second get allocates nothing')
      call new_t_get(neu, text, err)
      call check_(error, err == CAPNP_OK .and. len(text) == 100000, 'big: length')
      call check_(error, text(1:1) == 'x' .and. text(100000:100000) == 'x', 'big: bytes')
      call check_(error, n1 > n0, 'big: text itself was stored')
      call capnp_message_free(msg)
   end subroutine t_big

   subroutine t_self(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(loop_t) :: a
      type(loop_wide_t) :: w, nxt
      integer :: err

      call capnp_message_init_builder(msg, err)
      a = loop_new_root(msg, err)
      call loop_a_set(a, 7_int64, err)
      call capnp_setp(a%p, 0, a%p, err)
      w = loop_wide_read_root(msg, err)
      call check_(error, err == CAPNP_OK, 'self: upgrade')
      call check_(error, loop_wide_a_get(w) == 7_int64, 'self: a')
      call check_(error, loop_wide_b_get(w) == 0_int64, 'self: b')
      call check_(error, loop_wide_next_has(w), 'self: next kept')
      nxt = loop_wide_next_get(w, err)
      call check_(error, err == CAPNP_OK, 'self: next get')
      call check_(error, loop_wide_a_get(nxt) == 0_int64, 'self: next reads the cleared body')
      call capnp_message_free(msg)
   end subroutine t_self

   subroutine t_cycle(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(cycle_t) :: root, back
      type(hop_t) :: hop
      type(capnp_ptr_t) :: xs
      integer :: err, seg
      integer(int64) :: off

      call capnp_message_init_builder(msg, err)
      root = cycle_new_root(msg, err)
      call cycle_a_set(root, 7_int64, err)
      xs = capnp_new_list(msg, CAPNP_SZ_PTR, 1_int64, err)
      call capnp_setp(xs, 0, root%p, err)
      call capnp_setp(root%p, 0, xs, err)
      seg = root%p%seg
      off = root%p%off
      xs = cycle_xs_get(root, err)
      call check_(error, err == CAPNP_OK, 'cycle: upgrade')
      call check_(error, xs%kind == CAPNP_PK_LIST .and. xs%esize == CAPNP_SZ_COMPOSITE, &
                  'cycle: list became composite')
      hop = cycle_xs_get_elem(root, 0, err)
      call check_(error, err == CAPNP_OK .and. hop_p_has(hop), 'cycle: element pointer kept')
      back = hop_p_get(hop, err)
      call check_(error, err == CAPNP_OK, 'cycle: follow')
      call check_(error, back%p%seg == seg .and. back%p%off == off, 'cycle: still the root')
      call check_(error, cycle_a_get(back) == 7_int64, 'cycle: root not cleared')
      call capnp_message_free(msg)
   end subroutine t_cycle

   subroutine t_bit(error)
      type(error_type), allocatable, intent(out) :: error
      call bit_case(error, 4_int64, 'bit')
   end subroutine t_bit

   subroutine t_bit0(error)
      type(error_type), allocatable, intent(out) :: error
      call bit_case(error, 0_int64, 'bit0')
   end subroutine t_bit0

   subroutine bit_case(error, n, name)
      type(error_type), allocatable, intent(inout) :: error
      integer(int64), intent(in) :: n
      character(len=*), intent(in) :: name
      type(capnp_message_t), target :: msg
      type(new_wrap_t) :: w
      type(capnp_ptr_t) :: bits, got
      integer(int64) :: n0, n1, word
      integer :: err

      call capnp_message_init_builder(msg, err)
      w = new_wrap_new_root(msg, err)
      bits = capnp_new_list(msg, CAPNP_SZ_BIT, n, err)
      call capnp_setp(w%p, 0, bits, err)
      n0 = capnp_message_nbytes(msg)
      word = ptr_word(w%p, 0)
      got = new_wrap_xs_get(w, err)
      n1 = capnp_message_nbytes(msg)
      call check_(error, err == CAPNP_ERR_KIND, name//': kind')
      call check_(error, n1 == n0, name//': no allocation')
      call check_(error, ptr_word(w%p, 0) == word, name//': pointer unchanged')
      call check_(error, got%kind == CAPNP_PK_LIST .and. got%esize == CAPNP_SZ_BIT, &
                  name//': list left in place')
      call capnp_message_free(msg)
   end subroutine bit_case

   subroutine t_kind_struct(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(host_t) :: host
      type(inner_t) :: p
      type(capnp_ptr_t) :: blob
      integer(int64) :: n0, word
      integer :: err

      call capnp_message_init_builder(msg, err)
      host = host_new_root(msg, err)
      blob = capnp_new_list(msg, CAPNP_SZ_BYTE, 1_int64, err)
      call capnp_setp(host%p, 0, blob, err)
      n0 = capnp_message_nbytes(msg)
      word = ptr_word(host%p, 0)
      p = host_p_get(host, err)
      call check_(error, err == CAPNP_ERR_KIND, 'kind-struct: kind')
      call check_(error, capnp_message_nbytes(msg) == n0, 'kind-struct: size')
      call check_(error, ptr_word(host%p, 0) == word, 'kind-struct: pointer')
      call check_(error, p%p%kind == CAPNP_PK_LIST, 'kind-struct: left in place')
      call capnp_message_free(msg)
   end subroutine t_kind_struct

   subroutine t_kind_list(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(new_wrap_t) :: w
      type(el_t) :: el
      type(capnp_ptr_t) :: got
      integer(int64) :: n0, word
      integer :: err

      call capnp_message_init_builder(msg, err)
      w = new_wrap_new_root(msg, err)
      el = el_new(msg, err)
      call capnp_setp(w%p, 0, el%p, err)
      n0 = capnp_message_nbytes(msg)
      word = ptr_word(w%p, 0)
      got = new_wrap_xs_get(w, err)
      call check_(error, err == CAPNP_ERR_KIND, 'kind-list: kind')
      call check_(error, capnp_message_nbytes(msg) == n0, 'kind-list: size')
      call check_(error, ptr_word(w%p, 0) == word, 'kind-list: pointer')
      call check_(error, got%kind == CAPNP_PK_STRUCT, 'kind-list: left in place')
      call capnp_message_free(msg)
   end subroutine t_kind_list

   subroutine t_orphan(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(old_t) :: old
      type(new_t) :: neu
      type(capnp_ptr_t) :: orphan
      integer :: err

      call capnp_message_init_builder(msg, err)
      old = old_new_root(msg, err)
      call old_t_set(old, 'hi', err)
      orphan = capnp_disown(old%p, 0, err)
      neu = new_read_root(msg, err)
      call check_(error, err == CAPNP_OK, 'orphan: upgrade')
      call check_(error, neu%p%dwords == 2 .and. neu%p%pwords == 2, 'orphan: widened')
      call check_(error, .not. new_t_has(neu), 'orphan: slot stays null')
      call check_(error, orphan%kind == CAPNP_PK_LIST .and. orphan%nelem == 3_int64, &
                  'orphan: text handle')
      call check_(error, byte_at(orphan, 0_int64) == iachar('h') .and. &
                  byte_at(orphan, 1_int64) == iachar('i'), 'orphan: text survived')
      call capnp_message_free(msg)
   end subroutine t_orphan

   subroutine t_pad_owned(error)
      type(error_type), allocatable, intent(out) :: error
      call pad_case(error, .true., 'pad-owned')
   end subroutine t_pad_owned

   subroutine t_pad_unowned(error)
      type(error_type), allocatable, intent(out) :: error
      call pad_case(error, .false., 'pad-unowned')
   end subroutine t_pad_unowned

   !> A far landing pad is cleared only when its segment is owned.
   !> Cap'n Proto 1.4.0 zeroPointerAndFars skips a pad that is not writable.
   subroutine pad_case(error, owned_pad, name)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(error_type), allocatable, intent(inout) :: error
      logical, intent(in) :: owned_pad
      character(len=*), intent(in) :: name
      type(capnp_message_t), target :: msg
      type(host_t) :: host
      type(capnp_ptr_t) :: child
      integer(int64) :: w, poff
      integer :: err, pseg
      integer(int8), parameter :: mark = 85_int8
      logical :: was_owned

      call capnp_message_init_builder(msg, err, first_words=3_int64)
      host = host_new_root(msg, err)
      child = capnp_new_struct(msg, 1, 0, err, from_seg=host%p%seg)
      if (err == CAPNP_OK) call capnp_set_i64(child, 0_int64, 42_int64, err)
      if (err == CAPNP_OK) call capnp_setp(host%p, 0, child, err)
      call check_(error, err == CAPNP_OK, name//': build')
      if (allocated(error)) then
         call capnp_message_free(msg)
         return
      end if
      w = ptr_word(host%p, 0)
      call check_(error, wp_kind(w) == CAPNP_WK_FAR .and. .not. wp_far_two(w), &
                  name//': single far')
      if (allocated(error)) then
         call capnp_message_free(msg)
         return
      end if
      pseg = int(wp_far_seg(w)) + 1
      poff = wp_far_off(w)*8_int64
      if (pseg < 1 .or. pseg > msg%nsegs) then
         call note(error, name//': pad span')
         call capnp_message_free(msg)
         return
      end if
      call capnp_message_table(msg, capnp__s1)
      if (poff < 0_int64 .or. poff + 8_int64 > capnp__s1(pseg)%len) then
         call note(error, name//': pad span')
         call capnp_message_free(msg)
         return
      end if
      call capnp_message_table(msg, capnp__s1)
      call capnp_seg_view(capnp__s1(pseg), capnp__sb1, msg)
      capnp__sb1(poff:poff + 7_int64) = mark
      call capnp_message_table(msg, capnp__s1)
      was_owned = capnp__s1(pseg)%owned
      call capnp_message_table(msg, capnp__s1)
      capnp__s1(pseg)%owned = owned_pad
      call capnp_upgrade(host%p, 0, child, 2, 0, err)
      if (owned_pad) then
         call capnp_message_table(msg, capnp__s1)
         call capnp_seg_view(capnp__s1(pseg), capnp__sb1, msg)
         call check_(error, err == CAPNP_OK .and. &
                     all(capnp__sb1(poff:poff + 7_int64) == 0_int8), &
                     name//': pad cleared')
      else
         call capnp_message_table(msg, capnp__s1)
         call capnp_seg_view(capnp__s1(pseg), capnp__sb1, msg)
         call check_(error, err == CAPNP_OK .and. &
                     all(capnp__sb1(poff:poff + 7_int64) == mark), &
                     name//': pad kept')
      end if
      call capnp_message_table(msg, capnp__s1)
      capnp__s1(pseg)%owned = was_owned
      call capnp_message_free(msg)
   end subroutine pad_case

end module test_upgrade

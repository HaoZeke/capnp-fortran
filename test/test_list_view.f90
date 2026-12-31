!> capnp_list_view against capnp_list_get_<T> and capnp_list_set_<T>.
!> Each scene is built twice. The view and the checked calls run on the
!> same changes, and their values, errors and segment bytes must agree.
module test_list_view
   use testdrive, only: new_unittest, unittest_type, error_type, check
   use, intrinsic :: iso_fortran_env, only: int8, int16, int32, int64, real32, real64
   use capnp
   implicit none
   private
   public :: collect_list_view

   integer, parameter :: sc_seg1 = 1, sc_loose = 2, sc_growth = 3, sc_reinit = 4
   integer, parameter :: sc_free = 5, sc_rewind = 6, sc_short = 7, sc_frozen = 8
   integer, parameter :: sc_reserve = 9, sc_byte = 10, sc_word = 11, sc_reader = 12
   integer, parameter :: sc_copy = 13, sc_reader2 = 14, sc_two = 15
   integer, parameter :: nscene = 15
   character(len=8), parameter :: scene_name(nscene) = [character(len=8) :: &
      "seg1", "loose", "growth", "reinit", "free", "rewind", "short", "frozen", &
      "reserve", "byte", "word", "reader", "copy", "reader2", "two"]

contains

   subroutine collect_list_view(testsuite)
      type(unittest_type), allocatable, intent(out) :: testsuite(:)
      allocate (testsuite(8))
      testsuite(1) = new_unittest("view-scenes", test_view_scenes)
      testsuite(2) = new_unittest("view-open", test_view_open)
      testsuite(3) = new_unittest("view-bytes", test_view_bytes)
      testsuite(4) = new_unittest("view-float", test_view_float)
      testsuite(5) = new_unittest("view-recut", test_view_recut)
      testsuite(6) = new_unittest("stale-reinit", test_stale_reinit)
      testsuite(7) = new_unittest("recut-text-elem", test_recut_text_elem)
      testsuite(8) = new_unittest("recut-far-setp", test_recut_far_setp)
   end subroutine collect_list_view

   subroutine test_view_scenes(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: ma, mb
      integer(int8), allocatable, target :: bufa(:), bufb(:)
      type(capnp_ptr_t) :: pa, pb
      type(capnp_list_view_t) :: v
      integer :: sc, err
      logical :: ok
      do sc = 1, nscene
         call build(sc, ma, pa, bufa, err)
         call check(error, err == CAPNP_OK, "build a: "//trim(scene_name(sc)))
         if (allocated(error)) return
         call build(sc, mb, pb, bufb, err)
         call check(error, err == CAPNP_OK, "build b: "//trim(scene_name(sc)))
         if (allocated(error)) return
         if (sc == sc_frozen) then
            pa%frozen = .true.
            pb%frozen = .true.
         end if
         call capnp_list_view(pb, v, err)
         call check(error, err == CAPNP_OK .and. capnp_view_len(v) == capnp_list_len(pb), &
                    "open: "//trim(scene_name(sc)))
         if (allocated(error)) return
         call change(sc, ma, pa)
         call change(sc, mb, pb)
         call gets_agree(pb, v, ok)
         call check(error, ok, "gets: "//trim(scene_name(sc)))
         if (allocated(error)) return
         call sets_agree(pa, pb, v, ok)
         call check(error, ok, "set errors: "//trim(scene_name(sc)))
         if (allocated(error)) return
         call check(error, same_image(ma, mb), "set bytes: "//trim(scene_name(sc)))
         if (allocated(error)) return
         call gets_agree(pb, v, ok)
         call check(error, ok, "gets after sets: "//trim(scene_name(sc)))
         if (allocated(error)) return
         call capnp_message_free(ma)
         call capnp_message_free(mb)
         call gets_agree(pb, v, ok)
         call check(error, ok, "gets after free: "//trim(scene_name(sc)))
         if (allocated(error)) return
         call sets_agree(pa, pb, v, ok)
         call check(error, ok, "sets after free: "//trim(scene_name(sc)))
         if (allocated(error)) return
      end do
   end subroutine test_view_scenes

   subroutine test_view_open(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: box, xs, none
      type(capnp_list_view_t) :: v, unopened
      integer :: err, e2
      integer(int32) :: x
      call check(error, capnp_view_len(unopened) == -1_int64, "open: unopened length")
      if (allocated(error)) return
      x = capnp_view_get_i32(unopened, 0_int64, err)
      call capnp_view_set_i32(unopened, 0_int64, 5_int32, e2)
      call check(error, err == CAPNP_ERR_KIND .and. e2 == CAPNP_ERR_KIND .and. x == 0_int32, &
                 "open: unopened calls")
      if (allocated(error)) return
      call capnp_list_view(none, v, err)
      call check(error, err == CAPNP_ERR_KIND .and. capnp_view_len(v) == -1_int64, "open: no message")
      if (allocated(error)) return
      call capnp_message_init_builder(msg, err)
      box = capnp_new_struct(msg, 1, 1, err)
      call capnp_list_view(box, v, err)
      call check(error, err == CAPNP_ERR_KIND .and. capnp_view_len(v) == -1_int64, "open: struct")
      if (allocated(error)) return
      x = capnp_view_get_i32(v, 0_int64, err)
      call check(error, err == CAPNP_ERR_KIND, "open: failed view refuses")
      if (allocated(error)) return
      xs = capnp_new_list(msg, CAPNP_SZ_FOUR, 3_int64, err)
      call capnp_list_view(xs, v, err)
      call check(error, err == CAPNP_OK .and. capnp_view_len(v) == 3_int64, "open: list")
      if (allocated(error)) return
      call capnp_message_free(msg)
      call capnp_message_init_builder(msg, err)
      call capnp_list_view(xs, v, err)
      call check(error, err == CAPNP_ERR_BOUNDS .and. capnp_view_len(v) == -1_int64, "open: stale")
      if (allocated(error)) return
      xs = capnp_new_list(msg, CAPNP_SZ_VOID, 4_int64, err)
      call capnp_list_view(xs, v, err)
      call check(error, err == CAPNP_OK .and. capnp_view_len(v) == 4_int64, "open: void list")
      if (allocated(error)) return
      x = capnp_view_get_i32(v, 1_int64, err)
      call check(error, err == CAPNP_ERR_KIND .and. x == 0_int32, "open: void list element")
      call capnp_message_free(msg)
   end subroutine test_view_open

   subroutine test_view_bytes(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: ma, mb
      type(capnp_ptr_t) :: ba, bb, xa, xb
      type(capnp_list_view_t) :: v
      integer(int8), allocatable :: fa(:), fb(:)
      integer :: err, ea, eb
      integer(int64) :: i, n
      logical :: ok
      n = 262144_int64
      call capnp_message_init_builder(ma, err)
      call capnp_message_init_builder(mb, err)
      ba = capnp_new_struct(ma, 0, 2, err)
      bb = capnp_new_struct(mb, 0, 2, err)
      xa = capnp_new_list(ma, CAPNP_SZ_FOUR, n, err)
      xb = capnp_new_list(mb, CAPNP_SZ_FOUR, n, err)
      call check(error, err == CAPNP_OK .and. xb%seg == 2, "bytes: list in segment 2")
      if (allocated(error)) return
      call capnp_list_view(xb, v, err)
      ok = err == CAPNP_OK
      do i = 0_int64, n - 1_int64
         call capnp_list_set_i32(xa, i, int(i*7_int64 - 99_int64, int32), ea)
         call capnp_view_set_i32(v, i, int(i*7_int64 - 99_int64, int32), eb)
         if (ea /= eb) ok = .false.
      end do
      call capnp_setp(ba, 0, xa, err)
      call capnp_setp(bb, 0, xb, err)
      call capnp_set_root(ma, ba, err)
      call capnp_set_root(mb, bb, err)
      call capnp_serialize_bytes(ma, fa, ea)
      call capnp_serialize_bytes(mb, fb, eb)
      call check(error, ok .and. ea == CAPNP_OK .and. eb == CAPNP_OK, "bytes: errors")
      if (allocated(error)) return
      call check(error, size(fa) == size(fb), "bytes: frame size")
      if (allocated(error)) return
      call check(error, all(fa == fb), "bytes: frame")
      call capnp_message_free(ma)
      call capnp_message_free(mb)
   end subroutine test_view_bytes

   subroutine test_view_float(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: xs, ys
      type(capnp_list_view_t) :: v, w
      integer :: err
      real(real32) :: f
      real(real64) :: d
      call capnp_message_init_builder(msg, err)
      xs = capnp_new_list(msg, CAPNP_SZ_FOUR, 4_int64, err)
      ys = capnp_new_list(msg, CAPNP_SZ_EIGHT, 4_int64, err)
      call capnp_list_view(xs, v, err)
      call capnp_list_view(ys, w, err)
      call capnp_view_set_f32(v, 2_int64, 1.5_real32, err)
      call capnp_view_set_f64(w, 3_int64, -2.25_real64, err)
      f = capnp_list_get_f32(xs, 2_int64, err)
      d = capnp_list_get_f64(ys, 3_int64, err)
      call check(error, f == 1.5_real32 .and. d == -2.25_real64, "float: stored")
      if (allocated(error)) return
      f = capnp_view_get_f32(v, 2_int64, err)
      d = capnp_view_get_f64(w, 3_int64, err)
      call check(error, err == CAPNP_OK .and. f == 1.5_real32 .and. d == -2.25_real64, "float: read")
      if (allocated(error)) return
      f = capnp_view_get_f32(v, 4_int64, err)
      call check(error, err == CAPNP_ERR_BOUNDS, "float: out of range")
      call capnp_message_free(msg)
   end subroutine test_view_float

   !> A reader segment viewed again over a shorter slice of its buffer, then
   !> grown by capnp_seg_reserve. Handles opened before the cut read no byte
   !> past the storage: elements read as 0, fields read as their default and
   !> slices give a bounds error.
   subroutine test_view_recut(error)
      type(error_type), allocatable, intent(out) :: error
      integer, parameter :: es(4) = [CAPNP_SZ_BYTE, CAPNP_SZ_TWO, CAPNP_SZ_FOUR, CAPNP_SZ_EIGHT]
      type(capnp_message_t), target :: msg, dst
      integer(int8), allocatable, target :: buf(:)
      integer(int8), pointer :: short(:)
      type(capnp_segment_t), pointer :: segs(:)
      type(capnp_ptr_t) :: box, p, s, root, dbox, elem
      type(capnp_list_view_t) :: v
      type(capnp_struct_cursor_t) :: c
      integer(int8), target :: got(0:3)
      integer(int64) :: i, x, cut
      integer :: k, err, e2
      logical :: b, ok, bits(0:3)
      do k = 1, 4
         call capnp_message_init_builder(msg, err)
         box = capnp_new_struct(msg, 0, 2, err)
         p = capnp_new_list(msg, es(k), 4_int64, err)
         call fill(p)
         call capnp_setp(box, 0, p, err)
         s = capnp_new_composite_list(msg, 4_int64, 1, 0, err)
         do i = 0_int64, 3_int64
            call capnp_set_i64(capnp_list_get_struct(s, int(i), err), 0_int64, -1_int64, err)
         end do
         call capnp_setp(box, 1, s, err)
         call capnp_set_root(msg, box, err)
         call capnp_serialize_bytes(msg, buf, err)
         call capnp_message_free(msg)
         call capnp_deserialize_view(buf, msg, err)
         root = capnp_root(msg, err)
         p = capnp_getp(root, 0, err)
         s = capnp_getp(root, 1, e2)
         call check(error, err == CAPNP_OK .and. e2 == CAPNP_OK, "recut: open")
         if (allocated(error)) return
         call capnp_list_view(p, v, err)
         call capnp_list_open_cursor(s, c, e2)
         cut = p%off
         short => buf(9:8 + cut)
         call capnp_message_table(msg, segs)
         call capnp_segment_view(segs(1), short, cut)
         ok = .true.
         do i = 0_int64, 3_int64
            x = int(capnp_list_get_i8(p, i, err), int64)
            ok = ok .and. err == CAPNP_OK .and. x == 0_int64
            x = int(capnp_view_get_i8(v, i, err), int64)
            ok = ok .and. err == CAPNP_OK .and. x == 0_int64
            b = capnp_list_get_bool(p, i, err)
            ok = ok .and. err == CAPNP_OK .and. .not. b
            x = capnp_get_i64(capnp_list_get_struct(s, int(i), err), 0_int64)
            ok = ok .and. err == CAPNP_OK .and. x == 0_int64
            x = capnp_cursor_get_i64(c, i, 0_int64, err)
            ok = ok .and. err == CAPNP_OK .and. x == 0_int64
            b = capnp_cursor_get_bool(c, i, 0_int64, err)
            ok = ok .and. err == CAPNP_OK .and. .not. b
         end do
         if (k == 4) then
            x = capnp_list_get_i64(p, 3_int64, err)
            ok = ok .and. err == CAPNP_OK .and. x == 0_int64
            x = capnp_view_get_i64(v, 3_int64, err)
            ok = ok .and. err == CAPNP_OK .and. x == 0_int64
         end if
         call capnp_list_get_slice_i8(p, 0_int64, 4_int64, got, err)
         ok = ok .and. err == CAPNP_ERR_BOUNDS
         call capnp_list_get_slice_bool(p, 0_int64, 4_int64, bits, err)
         ok = ok .and. err == CAPNP_ERR_BOUNDS
         call capnp_message_init_builder(dst, err)
         dbox = capnp_new_struct(dst, 0, 2, err)
         elem = capnp_list_get_struct(s, 0, err)
         call capnp_setp(dbox, 0, elem, err)
         ok = ok .and. err == CAPNP_ERR_BOUNDS
         call capnp_setp(dbox, 1, s, err)
         ok = ok .and. err == CAPNP_ERR_BOUNDS
         call capnp_seg_reserve(segs(1), cut + 8_int64, err, msg)
         ok = ok .and. err == CAPNP_OK
         do i = 0_int64, 3_int64
            x = capnp_get_i64(capnp_list_get_struct(s, int(i), err), 0_int64)
            ok = ok .and. err == CAPNP_OK .and. x == 0_int64
            x = capnp_cursor_get_i64(c, i, 0_int64, err)
            ok = ok .and. err == CAPNP_OK .and. x == 0_int64
         end do
         short => buf(1:size(buf):2)
         call capnp_segment_view(segs(1), short, int(size(short), int64))
         call capnp_setp(dbox, 0, elem, err)
         ok = ok .and. err == CAPNP_ERR_BOUNDS
         call capnp_message_free(dst)
         call capnp_message_free(msg)
         call check(error, ok, "recut: reads past the slice")
         if (allocated(error)) return
      end do
   end subroutine test_view_recut

   !> A handle kept across a new start of its message reads 0 when its
   !> offset lies past the new first segment: a builder with 2 words, a
   !> deserialized 2-word message, and a default builder after a first
   !> segment larger than the default.
   subroutine test_stale_reinit(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg, tiny
      integer(int8), allocatable :: wire(:)
      type(capnp_ptr_t) :: s, t
      integer :: way, k, err
      integer(int64) :: x
      logical :: ok
      ok = .true.
      call capnp_message_init_builder(tiny, err)
      t = capnp_new_struct(tiny, 0, 0, err)
      call capnp_set_root(tiny, t, err)
      call capnp_serialize_bytes(tiny, wire, err)
      ok = ok .and. err == CAPNP_OK
      call capnp_message_free(tiny)
      do way = 1, 3
         if (way == 3) then
            call capnp_message_init_builder(msg, err, first_words=2000_int64)
         else
            call capnp_message_init_builder(msg, err)
         end if
         do k = 1, merge(1500, 500, way == 3)
            s = capnp_new_struct(msg, 1, 0, err)
         end do
         call capnp_set_i64(s, 0_int64, 7_int64, err)
         ok = ok .and. err == CAPNP_OK .and. capnp_get_i64(s, 0_int64) == 7_int64
         select case (way)
         case (1)
            call capnp_message_init_builder(msg, err, first_words=2_int64)
         case (2)
            call capnp_deserialize_bytes(wire, msg, err)
         case (3)
            call capnp_message_init_builder(msg, err)
         end select
         ok = ok .and. err == CAPNP_OK
         x = capnp_get_i64(s, 0_int64)
         ok = ok .and. x == 0_int64
         call capnp_message_free(msg)
      end do
      call check(error, ok, "stale-reinit: reads past the new first segment")
   end subroutine test_stale_reinit

   !> An element of a List(Text) is a struct view with 1 pointer word and no
   !> data bits. When a shorter segment view ends at that element, copying
   !> it into another message gives CAPNP_ERR_BOUNDS instead of a struct
   !> whose pointer was dropped.
   subroutine test_recut_text_elem(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg, dst
      type(capnp_segment_t), pointer :: segs(:)
      type(capnp_ptr_t) :: root, l, e, dbox, r
      integer(int8), allocatable :: wire(:)
      integer(int8), allocatable, target :: buf(:)
      integer(int8), pointer :: short(:)
      integer :: err, k
      integer(int64) :: cut
      logical :: ok
      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 0, 1, err)
      l = capnp_new_list(msg, CAPNP_SZ_PTR, 3_int64, err)
      do k = 0, 2
         call capnp_list_set_text(l, k, 'element text', err)
      end do
      call capnp_setp(root, 0, l, err)
      call capnp_set_root(msg, root, err)
      call capnp_serialize_bytes(msg, wire, err)
      call capnp_message_free(msg)
      allocate (buf(size(wire)))
      buf = wire
      call capnp_deserialize_view(buf, msg, err)
      root = capnp_root(msg, err)
      l = capnp_getp(root, 0, err)
      e = capnp_list_get_struct(l, 2, err)
      ok = err == CAPNP_OK .and. e%pwords == 1
      cut = e%off
      call capnp_message_table(msg, segs)
      short => buf(9:8 + cut)
      call capnp_segment_view(segs(1), short, cut)
      call capnp_message_init_builder(dst, err)
      dbox = capnp_new_struct(dst, 0, 1, err)
      call capnp_setp(dbox, 0, e, err)
      ok = ok .and. err == CAPNP_ERR_BOUNDS .and. .not. capnp_hasp(dbox, 0)
      r = capnp_copy(dst, e, err)
      ok = ok .and. err == CAPNP_ERR_BOUNDS
      call capnp_set_root(dst, e, err)
      ok = ok .and. err == CAPNP_ERR_BOUNDS
      call capnp_message_free(dst)
      call capnp_message_free(msg)
      call check(error, ok, "recut-text-elem: copy of an element past the segment")
   end subroutine test_recut_text_elem

   !> A pointer within one message to a struct in another segment goes
   !> through a landing pad in that segment. After that segment is viewed
   !> again over 8 bytes or over a strided buffer, capnp_setp gives
   !> CAPNP_ERR_BOUNDS instead of a far pointer to the old offset.
   subroutine test_recut_far_setp(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_segment_t), pointer :: segs(:)
      type(capnp_ptr_t) :: root, big, fill, q
      integer(int8), allocatable, target :: short(:), wide(:)
      integer(int8), pointer :: sh(:)
      integer :: way, err
      logical :: ok
      ok = .true.
      allocate (short(8), wide(64))
      short = 0_int8
      wide = 0_int8
      do way = 1, 4
         call capnp_message_init_builder(msg, err, first_words=4_int64)
         root = capnp_new_struct(msg, 0, 1, err)
         call capnp_set_root(msg, root, err)
         big = capnp_new_list(msg, CAPNP_SZ_EIGHT, 64_int64, err)
         if (way == 4) then
            call capnp_message_table(msg, segs)
            sh => short
            call capnp_segment_view(segs(2), sh, 0_int64)
            q = capnp_new_struct(msg, 0, 0, err, 2)
         else
            fill = capnp_new_struct(msg, 2, 0, err, 1)
            q = capnp_new_struct(msg, 2, 0, err, 1)
         end if
         ok = ok .and. err == CAPNP_OK .and. q%seg /= root%seg
         call capnp_message_table(msg, segs)
         select case (way)
         case (1)
            sh => short
            call capnp_segment_view(segs(q%seg), sh, 8_int64)
         case (2, 4)
            sh => wide(1:63:2)
            call capnp_segment_view(segs(q%seg), sh, 32_int64)
         end select
         call capnp_setp(root, 0, q, err)
         if (way == 3 .or. way == 4) then
            ok = ok .and. err == CAPNP_OK .and. capnp_hasp(root, 0)
         else
            ok = ok .and. err == CAPNP_ERR_BOUNDS .and. .not. capnp_hasp(root, 0)
         end if
         call capnp_message_free(msg)
      end do
      call check(error, ok, "recut-far-setp: pointer into a cut segment")
   end subroutine test_recut_far_setp

   !> One scene. Lists hold a known pattern before the view opens.
   subroutine build(sc, msg, p, buf, err)
      integer, intent(in) :: sc
      type(capnp_message_t), intent(inout), target :: msg
      type(capnp_ptr_t), intent(out) :: p
      integer(int8), allocatable, target, intent(inout) :: buf(:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: box, root
      integer(int64) :: n
      integer :: es
      es = CAPNP_SZ_FOUR
      n = 37_int64
      select case (sc)
      case (sc_loose, sc_reader2)
         n = 262144_int64
      case (sc_byte)
         es = CAPNP_SZ_BYTE
         n = 13_int64
      case (sc_two)
         es = CAPNP_SZ_TWO
         n = 13_int64
      case (sc_word)
         es = CAPNP_SZ_EIGHT
         n = 13_int64
      end select
      if (sc == sc_growth) then
         call capnp_message_init_builder(msg, err, first_words=2_int64)
      else
         call capnp_message_init_builder(msg, err)
      end if
      if (err /= CAPNP_OK) return
      box = capnp_new_struct(msg, 0, 1, err)
      p = capnp_new_list(msg, es, n, err)
      if (err /= CAPNP_OK) return
      call fill(p)
      call capnp_setp(box, 0, p, err)
      if (err /= CAPNP_OK) return
      call capnp_set_root(msg, box, err)
      if (err /= CAPNP_OK) return
      if (sc /= sc_reader .and. sc /= sc_copy .and. sc /= sc_reader2) return
      call capnp_serialize_bytes(msg, buf, err)
      call capnp_message_free(msg)
      if (err /= CAPNP_OK) return
      if (sc == sc_copy) then
         call capnp_deserialize_bytes(buf, msg, err)
      else
         call capnp_deserialize_view(buf, msg, err)
      end if
      if (err /= CAPNP_OK) return
      root = capnp_root(msg, err)
      if (err /= CAPNP_OK) return
      p = capnp_getp(root, 0, err)
      if (err == CAPNP_OK .and. capnp_list_len(p) /= n) err = CAPNP_ERR_BOUNDS
   end subroutine build

   subroutine fill(p)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64) :: i
      integer :: err
      do i = 0_int64, capnp_list_len(p) - 1_int64
         call capnp_list_set_i8(p, i, int(mod(i*37_int64 + 5_int64, 251_int64) - 120_int64, int8), err)
         call capnp_list_set_i16(p, i, int(i*1001_int64 - 3000_int64, int16), err)
         call capnp_list_set_i32(p, i, int(i*100003_int64 - 70000_int64, int32), err)
         call capnp_list_set_i64(p, i, i*1000000007_int64 - 5_int64, err)
      end do
   end subroutine fill

   !> What happens to the message after the view opens.
   subroutine change(sc, msg, p)
      integer, intent(in) :: sc
      type(capnp_message_t), intent(inout), target :: msg
      type(capnp_ptr_t), intent(in) :: p
      type(capnp_segment_t), pointer :: segs(:)
      type(capnp_ptr_t) :: more
      integer :: err, k
      select case (sc)
      case (sc_growth)
         do k = 1, 6
            more = capnp_new_list(msg, CAPNP_SZ_FOUR, int(64*k, int64), err)
         end do
      case (sc_reinit)
         call capnp_message_free(msg)
         call capnp_message_init_builder(msg, err)
         more = capnp_new_struct(msg, 0, 1, err)
         more = capnp_new_list(msg, CAPNP_SZ_FOUR, 37_int64, err)
         call fill(more)
      case (sc_free)
         call capnp_message_free(msg)
      case (sc_rewind)
         if (capnp_builder_rewind(msg)) then
            more = capnp_new_struct(msg, 0, 1, err)
            more = capnp_new_list(msg, CAPNP_SZ_FOUR, 37_int64, err)
         end if
      case (sc_short)
         if (p%seg == 1 .and. msg%table_slot == 3) then
            msg%fix_a(1)%len = p%off + 16_int64
            msg%bump_len = p%off + 16_int64
         end if
      case (sc_reserve)
         call capnp_message_table(msg, segs)
         call capnp_seg_reserve(segs(1), 4_int64*segs(1)%cap, err, msg)
         call capnp_message_table(msg, segs)
         call capnp_seg_reserve(segs(1), 4_int64*segs(1)%cap, err, msg)
         more = capnp_new_list(msg, CAPNP_SZ_FOUR, 5_int64, err)
      end select
   end subroutine change

   subroutine gets_agree(p, v, ok)
      type(capnp_ptr_t), intent(in) :: p
      type(capnp_list_view_t), intent(in) :: v
      logical, intent(out) :: ok
      integer(int64) :: idx(9), i
      integer :: k, e1, e2
      integer(int64) :: n
      n = capnp_list_len(p)
      idx = [-1_int64, 0_int64, 1_int64, n/2_int64, n - 2_int64, n - 1_int64, n, n + 3_int64, &
             huge(1_int64)]
      ok = .true.
      do k = 1, size(idx)
         i = idx(k)
         if (capnp_list_get_i8(p, i, e1) /= capnp_view_get_i8(v, i, e2) .or. e1 /= e2) ok = .false.
         if (capnp_list_get_i16(p, i, e1) /= capnp_view_get_i16(v, i, e2) .or. e1 /= e2) ok = .false.
         if (capnp_list_get_i32(p, i, e1) /= capnp_view_get_i32(v, i, e2) .or. e1 /= e2) ok = .false.
         if (capnp_list_get_i64(p, i, e1) /= capnp_view_get_i64(v, i, e2) .or. e1 /= e2) ok = .false.
         if (transfer(capnp_list_get_f32(p, i, e1), 0_int32) /= &
             transfer(capnp_view_get_f32(v, i, e2), 0_int32) .or. e1 /= e2) ok = .false.
         if (transfer(capnp_list_get_f64(p, i, e1), 0_int64) /= &
             transfer(capnp_view_get_f64(v, i, e2), 0_int64) .or. e1 /= e2) ok = .false.
      end do
      if (n > 0_int64 .and. n < 1000_int64) then
         do i = 0_int64, n - 1_int64
            if (capnp_list_get_i32(p, i, e1) /= capnp_view_get_i32(v, i, e2) .or. e1 /= e2) ok = .false.
         end do
      end if
   end subroutine gets_agree

   subroutine sets_agree(pa, pb, v, ok)
      type(capnp_ptr_t), intent(in) :: pa, pb
      type(capnp_list_view_t), intent(in) :: v
      logical, intent(out) :: ok
      integer(int64) :: idx(8), i, n
      integer :: k, e1, e2
      n = capnp_list_len(pb)
      idx = [-1_int64, 0_int64, 1_int64, n/2_int64, n - 1_int64, n, n + 3_int64, huge(1_int64)]
      ok = .true.
      do k = 1, size(idx)
         i = idx(k)
         call capnp_list_set_i8(pa, i, int(-k, int8), e1)
         call capnp_view_set_i8(v, i, int(-k, int8), e2)
         if (e1 /= e2) ok = .false.
         call capnp_list_set_i16(pa, i, int(300*k, int16), e1)
         call capnp_view_set_i16(v, i, int(300*k, int16), e2)
         if (e1 /= e2) ok = .false.
         call capnp_list_set_i32(pa, i, int(-70001*k, int32), e1)
         call capnp_view_set_i32(v, i, int(-70001*k, int32), e2)
         if (e1 /= e2) ok = .false.
         call capnp_list_set_i64(pa, i, -int(k, int64)*3000000011_int64, e1)
         call capnp_view_set_i64(v, i, -int(k, int64)*3000000011_int64, e2)
         if (e1 /= e2) ok = .false.
         call capnp_list_set_f32(pa, i, real(k, real32)*0.75_real32, e1)
         call capnp_view_set_f32(v, i, real(k, real32)*0.75_real32, e2)
         if (e1 /= e2) ok = .false.
         if (k /= 2) cycle
         call capnp_list_set_f64(pa, i, -real(k, real64)*1.5_real64, e1)
         call capnp_view_set_f64(v, i, -real(k, real64)*1.5_real64, e2)
         if (e1 /= e2) ok = .false.
      end do
   end subroutine sets_agree

   !> Every live segment's bytes, compared prefix by prefix.
   logical function same_image(ma, mb)
      type(capnp_message_t), intent(in), target :: ma, mb
      type(capnp_segment_t), pointer :: sa(:), sb(:)
      integer(int8), pointer :: ba(:), bb(:)
      integer :: s
      same_image = ma%nsegs == mb%nsegs
      if (.not. same_image) return
      call capnp_message_table(ma, sa)
      call capnp_message_table(mb, sb)
      if (associated(sa) .neqv. associated(sb)) same_image = .false.
      if (.not. associated(sa) .or. .not. same_image) return
      do s = 1, ma%nsegs
         if (capnp_seg_len(ma, s) /= capnp_seg_len(mb, s)) then
            same_image = .false.
            return
         end if
         call capnp_seg_view(sa(s), ba, ma)
         call capnp_seg_view(sb(s), bb, mb)
         if (associated(ba) .neqv. associated(bb)) same_image = .false.
         if (.not. associated(ba) .or. .not. same_image) cycle
         if (capnp_seg_len(ma, s) > 0_int64) then
            if (any(ba(0:capnp_seg_len(ma, s) - 1) /= bb(0:capnp_seg_len(mb, s) - 1))) &
               same_image = .false.
         end if
      end do
   end function same_image

end module test_list_view

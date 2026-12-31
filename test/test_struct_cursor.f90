!> capnp_struct_cursor_t against capnp_list_get_struct with capnp_get_<T>
!> and capnp_set_<T>. Each scene is built twice. The cursor and the checked
!> calls run on the same changes, and their values, errors and segment bytes
!> must agree.
module test_struct_cursor
   use testdrive, only: new_unittest, unittest_type, error_type, check
   use, intrinsic :: iso_fortran_env, only: int8, int16, int32, int64, real32, real64
   use capnp
   implicit none
   private
   public :: collect_struct_cursor

   integer, parameter :: sc_seg1 = 1, sc_loose = 2, sc_growth = 3, sc_reinit = 4
   integer, parameter :: sc_free = 5, sc_rewind = 6, sc_short = 7, sc_frozen = 8
   integer, parameter :: sc_reserve = 9, sc_reader = 10, sc_copy = 11, sc_data = 12
   integer, parameter :: sc_ptrs = 13, sc_prim = 14, sc_empty = 15
   integer, parameter :: nscene = 15
   character(len=8), parameter :: scene_name(nscene) = [character(len=8) :: &
      "seg1", "loose", "growth", "reinit", "free", "rewind", "short", "frozen", &
      "reserve", "reader", "copy", "data", "ptrs", "prim", "empty"]
   integer(int64), parameter :: big = int(huge(0), int64)

contains

   subroutine collect_struct_cursor(testsuite)
      type(unittest_type), allocatable, intent(out) :: testsuite(:)
      allocate (testsuite(4))
      testsuite(1) = new_unittest("cursor-scenes", test_cursor_scenes)
      testsuite(2) = new_unittest("cursor-open", test_cursor_open)
      testsuite(3) = new_unittest("cursor-bytes", test_cursor_bytes)
      testsuite(4) = new_unittest("cursor-values", test_cursor_values)
   end subroutine collect_struct_cursor

   subroutine test_cursor_scenes(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: ma, mb
      integer(int8), allocatable, target :: bufa(:), bufb(:)
      type(capnp_ptr_t) :: pa, pb
      type(capnp_struct_cursor_t) :: c
      integer :: sc, err
      logical :: ok
      do sc = 1, nscene
         call build(sc, ma, pa, bufa, err)
         call check(error, err == CAPNP_OK, "build a: "//trim(scene_name(sc)))
         if (allocated(error)) return
         call build(sc, mb, pb, bufb, err)
         call check(error, err == CAPNP_OK, "build b: "//trim(scene_name(sc)))
         if (allocated(error)) return
         if (sc == sc_loose) then
            call check(error, pb%seg == 2, "loose: list in segment 2")
            if (allocated(error)) return
         end if
         if (sc == sc_frozen) then
            pa%frozen = .true.
            pb%frozen = .true.
         end if
         call capnp_list_open_cursor(pb, c, err)
         call check(error, err == CAPNP_OK .and. capnp_cursor_len(c) == capnp_list_len(pb), &
                    "open: "//trim(scene_name(sc)))
         if (allocated(error)) return
         call change(sc, ma, pa)
         call change(sc, mb, pb)
         call gets_agree(pb, c, ok)
         call check(error, ok, "gets: "//trim(scene_name(sc)))
         if (allocated(error)) return
         call sets_agree(pa, pb, c, ok)
         call check(error, ok, "set errors: "//trim(scene_name(sc)))
         if (allocated(error)) return
         call check(error, same_image(ma, mb), "set bytes: "//trim(scene_name(sc)))
         if (allocated(error)) return
         call gets_agree(pb, c, ok)
         call check(error, ok, "gets after sets: "//trim(scene_name(sc)))
         if (allocated(error)) return
         call capnp_message_free(ma)
         call capnp_message_free(mb)
         call gets_agree(pb, c, ok)
         call check(error, ok, "gets after free: "//trim(scene_name(sc)))
         if (allocated(error)) return
         call sets_agree(pa, pb, c, ok)
         call check(error, ok, "sets after free: "//trim(scene_name(sc)))
         if (allocated(error)) return
      end do
   end subroutine test_cursor_scenes

   subroutine test_cursor_open(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: box, xs, none, q
      type(capnp_struct_cursor_t) :: c, unopened
      integer :: err, e2
      integer(int32) :: x
      logical :: b
      call check(error, capnp_cursor_len(unopened) == -1_int64, "open: unopened length")
      if (allocated(error)) return
      x = capnp_cursor_get_i32(unopened, 0_int64, 0_int64, err, default=7_int32)
      call capnp_cursor_set_i32(unopened, 0_int64, 0_int64, 5_int32, e2)
      call check(error, err == CAPNP_ERR_KIND .and. e2 == CAPNP_ERR_KIND .and. x == 7_int32, &
                 "open: unopened calls")
      if (allocated(error)) return
      b = capnp_cursor_get_bool(unopened, 0_int64, 0_int64, err)
      q = capnp_cursor_struct(unopened, 0_int64, e2)
      call check(error, err == CAPNP_ERR_KIND .and. e2 == CAPNP_ERR_KIND .and. .not. b .and. &
                 capnp_ptr_is_null(q), "open: unopened element")
      if (allocated(error)) return
      call capnp_list_open_cursor(none, c, err)
      call check(error, err == CAPNP_ERR_KIND .and. capnp_cursor_len(c) == -1_int64, "open: no message")
      if (allocated(error)) return
      call capnp_message_init_builder(msg, err)
      box = capnp_new_struct(msg, 1, 1, err)
      call capnp_list_open_cursor(box, c, err)
      call check(error, err == CAPNP_ERR_KIND .and. capnp_cursor_len(c) == -1_int64, "open: struct")
      if (allocated(error)) return
      call capnp_cursor_set_i32(c, 0_int64, 0_int64, 5_int32, err)
      call check(error, err == CAPNP_ERR_KIND, "open: failed cursor refuses")
      if (allocated(error)) return
      xs = capnp_new_composite_list(msg, 3_int64, 1, 0, err)
      call capnp_list_open_cursor(xs, c, err)
      call check(error, err == CAPNP_OK .and. capnp_cursor_len(c) == 3_int64, "open: list")
      if (allocated(error)) return
      call capnp_cursor_set_i32(c, big + 1_int64, 0_int64, 5_int32, err)
      x = capnp_cursor_get_i32(c, -big - 2_int64, 0_int64, e2, default=3_int32)
      call check(error, err == CAPNP_ERR_BOUNDS .and. e2 == CAPNP_ERR_BOUNDS .and. x == 3_int32, &
                 "open: index beyond default integer")
      if (allocated(error)) return
      q = capnp_cursor_struct(c, huge(1_int64), err)
      call check(error, err == CAPNP_ERR_BOUNDS, "open: element beyond default integer")
      if (allocated(error)) return
      call capnp_message_free(msg)
      call capnp_message_init_builder(msg, err)
      call capnp_list_open_cursor(xs, c, err)
      call check(error, err == CAPNP_ERR_BOUNDS .and. capnp_cursor_len(c) == -1_int64, "open: stale")
      if (allocated(error)) return
      xs = capnp_new_list(msg, CAPNP_SZ_VOID, 4_int64, err)
      call capnp_list_open_cursor(xs, c, err)
      call check(error, err == CAPNP_OK .and. capnp_cursor_len(c) == 4_int64, "open: void list")
      if (allocated(error)) return
      call capnp_cursor_set_i32(c, 1_int64, 0_int64, 5_int32, err)
      call check(error, err == CAPNP_ERR_BOUNDS, "open: void list element")
      call capnp_message_free(msg)
   end subroutine test_cursor_open

   subroutine test_cursor_bytes(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: ma, mb
      type(capnp_ptr_t) :: ba, bb, xa, xb, q
      type(capnp_struct_cursor_t) :: c
      integer(int8), allocatable :: fa(:), fb(:)
      integer :: err, ea, eb
      integer(int64) :: i, n
      logical :: ok
      n = 65536_int64
      call capnp_message_init_builder(ma, err)
      call capnp_message_init_builder(mb, err)
      ba = capnp_new_struct(ma, 0, 2, err)
      bb = capnp_new_struct(mb, 0, 2, err)
      xa = capnp_new_composite_list(ma, n, 2, 1, err)
      xb = capnp_new_composite_list(mb, n, 2, 1, err)
      call check(error, err == CAPNP_OK .and. xb%seg == 2, "bytes: list in segment 2")
      if (allocated(error)) return
      call capnp_list_open_cursor(xb, c, err)
      ok = err == CAPNP_OK
      do i = 0_int64, n - 1_int64
         q = capnp_list_get_struct(xa, int(i), ea)
         call capnp_set_i32(q, 4_int64, int(i*7_int64 - 99_int64, int32), ea)
         call capnp_cursor_set_i32(c, i, 4_int64, int(i*7_int64 - 99_int64, int32), eb)
         if (ea /= eb) ok = .false.
         call capnp_set_f64(q, 8_int64, real(i, real64)*0.5_real64, ea)
         call capnp_cursor_set_f64(c, i, 8_int64, real(i, real64)*0.5_real64, eb)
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
   end subroutine test_cursor_bytes

   subroutine test_cursor_values(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: xs
      type(capnp_struct_cursor_t) :: c
      integer :: err, e2, e3
      call capnp_message_init_builder(msg, err)
      xs = capnp_new_composite_list(msg, 4_int64, 2, 1, err)
      call capnp_list_open_cursor(xs, c, err)
      call capnp_cursor_set_u16(c, 2_int64, 2_int64, 65535_int32, err)
      call capnp_cursor_set_f32(c, 2_int64, 4_int64, 1.5_real32, e2, default=0.25_real32)
      call capnp_cursor_set_bool(c, 3_int64, 77_int64, .true., e3)
      call check(error, err == CAPNP_OK .and. e2 == CAPNP_OK .and. e3 == CAPNP_OK, "values: stored")
      if (allocated(error)) return
      call check(error, capnp_cursor_get_u16(c, 2_int64, 2_int64, err) == 65535_int32 .and. &
                 capnp_cursor_get_i16(c, 2_int64, 2_int64, e2) == -1_int16, "values: unsigned")
      if (allocated(error)) return
      call check(error, capnp_cursor_get_f32(c, 2_int64, 4_int64, err, default=0.25_real32) == 1.5_real32, &
                 "values: float default")
      if (allocated(error)) return
      call check(error, capnp_cursor_get_bool(c, 3_int64, 77_int64, err) .and. &
                 .not. capnp_cursor_get_bool(c, 2_int64, 77_int64, e2), "values: bool")
      if (allocated(error)) return
      call check(error, capnp_cursor_get_i64(c, 1_int64, 16_int64, err, default=9_int64) == 9_int64 &
                 .and. err == CAPNP_OK, "values: field past data section")
      if (allocated(error)) return
      call capnp_cursor_set_i64(c, 1_int64, 16_int64, 1_int64, err)
      call check(error, err == CAPNP_ERR_BOUNDS, "values: store past data section")
      call capnp_message_free(msg)
   end subroutine test_cursor_values

   !> One scene. Elements hold a known pattern before the cursor opens.
   subroutine build(sc, msg, p, buf, err)
      integer, intent(in) :: sc
      type(capnp_message_t), intent(inout), target :: msg
      type(capnp_ptr_t), intent(out) :: p
      integer(int8), allocatable, target, intent(inout) :: buf(:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: box, root
      integer(int64) :: n
      integer :: dw, pw
      n = 37_int64
      dw = 2
      pw = 1
      select case (sc)
      case (sc_loose)
         n = 65536_int64
      case (sc_data)
         dw = 3
         pw = 0
      case (sc_ptrs)
         dw = 0
         pw = 2
      case (sc_empty)
         n = 0_int64
      end select
      if (sc == sc_growth) then
         call capnp_message_init_builder(msg, err, first_words=2_int64)
      else
         call capnp_message_init_builder(msg, err)
      end if
      if (err /= CAPNP_OK) return
      box = capnp_new_struct(msg, 0, 1, err)
      if (sc == sc_prim) then
         p = capnp_new_list(msg, CAPNP_SZ_FOUR, 13_int64, err)
      else
         p = capnp_new_composite_list(msg, n, dw, pw, err)
      end if
      if (err /= CAPNP_OK) return
      call fill(p)
      call capnp_setp(box, 0, p, err)
      if (err /= CAPNP_OK) return
      call capnp_set_root(msg, box, err)
      if (err /= CAPNP_OK) return
      if (sc /= sc_reader .and. sc /= sc_copy) return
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
      type(capnp_ptr_t) :: q
      integer(int64) :: i, off
      integer :: err
      do i = 0_int64, capnp_list_len(p) - 1_int64
         q = capnp_list_get_struct(p, int(i), err)
         do off = 0_int64, 16_int64, 8_int64
            call capnp_set_i64(q, off, i*1000000007_int64 - 5_int64 + off, err)
         end do
      end do
   end subroutine fill

   !> What happens to the message after the cursor opens.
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
            more = capnp_new_composite_list(msg, int(16*k, int64), 2, 1, err)
         end do
      case (sc_reinit)
         call capnp_message_free(msg)
         call capnp_message_init_builder(msg, err)
         more = capnp_new_struct(msg, 0, 1, err)
         more = capnp_new_composite_list(msg, 37_int64, 2, 1, err)
         call fill(more)
      case (sc_free)
         call capnp_message_free(msg)
      case (sc_rewind)
         if (capnp_builder_rewind(msg)) then
            more = capnp_new_struct(msg, 0, 1, err)
            more = capnp_new_composite_list(msg, 37_int64, 2, 1, err)
         end if
      case (sc_short)
         if (p%seg == 1 .and. msg%table_slot == 3) then
            msg%fix_a(1)%len = p%off + 40_int64
            msg%bump_len = p%off + 40_int64
         end if
      case (sc_reserve)
         call capnp_message_table(msg, segs)
         call capnp_seg_reserve(segs(1), 4_int64*segs(1)%cap, err, msg)
         call capnp_message_table(msg, segs)
         call capnp_seg_reserve(segs(1), 4_int64*segs(1)%cap, err, msg)
         more = capnp_new_composite_list(msg, 5_int64, 2, 1, err)
      end select
   end subroutine change

   !> Element i as the cursor contract defines it: a failed element is a
   !> null handle with that element's error.
   subroutine ref_elem(p, i, q, err)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: i
      type(capnp_ptr_t), intent(out) :: q
      integer, intent(out) :: err
      type(capnp_ptr_t) :: r
      if (i < -big - 1_int64 .or. i > big) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      q = capnp_list_get_struct(p, int(i), err)
      if (err /= CAPNP_OK) q = r
   end subroutine ref_elem

   subroutine index_set(n, idx)
      integer(int64), intent(in) :: n
      integer(int64), intent(out) :: idx(10)
      idx = [-1_int64, 0_int64, 1_int64, n/2_int64, n - 1_int64, n, n + 3_int64, big + 1_int64, &
             -big - 2_int64, huge(1_int64)]
   end subroutine index_set

   subroutine gets_agree(p, c, ok)
      type(capnp_ptr_t), intent(in) :: p
      type(capnp_struct_cursor_t), intent(in) :: c
      logical, intent(out) :: ok
      integer(int64) :: idx(10), offs(14), i, off
      type(capnp_ptr_t) :: q
      integer :: k, j, e1, e2
      call index_set(capnp_list_len(p), idx)
      offs = [-1_int64, 0_int64, 1_int64, 2_int64, 3_int64, 4_int64, 6_int64, 7_int64, 8_int64, &
              12_int64, 16_int64, 20_int64, 24_int64, huge(1_int64)]
      ok = .true.
      do k = 1, size(idx)
         i = idx(k)
         call ref_elem(p, i, q, e1)
         do j = 1, size(offs)
            off = offs(j)
            if (capnp_get_i8(q, off) /= capnp_cursor_get_i8(c, i, off, e2) .or. e1 /= e2) ok = .false.
            if (capnp_get_i16(q, off) /= capnp_cursor_get_i16(c, i, off, e2) .or. e1 /= e2) ok = .false.
            if (capnp_get_i32(q, off, 77_int32) /= capnp_cursor_get_i32(c, i, off, e2, 77_int32) .or. &
                e1 /= e2) ok = .false.
            if (capnp_get_i64(q, off) /= capnp_cursor_get_i64(c, i, off, e2) .or. e1 /= e2) ok = .false.
            if (capnp_get_u8(q, off) /= capnp_cursor_get_u8(c, i, off, e2) .or. e1 /= e2) ok = .false.
            if (capnp_get_u16(q, off, 9_int32) /= capnp_cursor_get_u16(c, i, off, e2, 9_int32) .or. &
                e1 /= e2) ok = .false.
            if (capnp_get_u32(q, off) /= capnp_cursor_get_u32(c, i, off, e2) .or. e1 /= e2) ok = .false.
            if (capnp_get_u64(q, off) /= capnp_cursor_get_u64(c, i, off, e2) .or. e1 /= e2) ok = .false.
            if (transfer(capnp_get_f32(q, off), 0_int32) /= &
                transfer(capnp_cursor_get_f32(c, i, off, e2), 0_int32) .or. e1 /= e2) ok = .false.
            if (transfer(capnp_get_f64(q, off, 2.5_real64), 0_int64) /= &
                transfer(capnp_cursor_get_f64(c, i, off, e2, 2.5_real64), 0_int64) .or. e1 /= e2) ok = .false.
            if (off < huge(1_int64)/8_int64) then
               if ((capnp_get_bool(q, off*8_int64 + 3_int64) .neqv. &
                    capnp_cursor_get_bool(c, i, off*8_int64 + 3_int64, e2)) .or. e1 /= e2) ok = .false.
            end if
         end do
      end do
   end subroutine gets_agree

   subroutine sets_agree(pa, pb, c, ok)
      type(capnp_ptr_t), intent(in) :: pa, pb
      type(capnp_struct_cursor_t), intent(in) :: c
      logical, intent(out) :: ok
      integer(int64) :: idx(10), offs(7), i, off
      type(capnp_ptr_t) :: q
      integer :: k, j, e0, e1, e2
      call index_set(capnp_list_len(pb), idx)
      offs = [-1_int64, 0_int64, 4_int64, 8_int64, 12_int64, 16_int64, huge(1_int64) - 8_int64]
      ok = .true.
      do k = 1, size(idx)
         i = idx(k)
         call ref_elem(pa, i, q, e0)
         do j = 1, size(offs)
            off = offs(j)
            call capnp_cursor_set_i8(c, i, off + 1_int64, int(-k, int8), e2)
            e1 = e0
            if (e0 == CAPNP_OK) call capnp_set_i8(q, off + 1_int64, int(-k, int8), e1)
            if (e1 /= e2) ok = .false.
            call capnp_cursor_set_i16(c, i, off + 2_int64, int(300*k, int16), e2)
            e1 = e0
            if (e0 == CAPNP_OK) call capnp_set_i16(q, off + 2_int64, int(300*k, int16), e1)
            if (e1 /= e2) ok = .false.
            call capnp_cursor_set_i32(c, i, off, int(-70001*j, int32), e2, 5_int32)
            e1 = e0
            if (e0 == CAPNP_OK) call capnp_set_i32(q, off, int(-70001*j, int32), e1, 5_int32)
            if (e1 /= e2) ok = .false.
            call capnp_cursor_set_u32(c, i, off + 4_int64, 4000000000_int64 + j, e2)
            e1 = e0
            if (e0 == CAPNP_OK) call capnp_set_u32(q, off + 4_int64, 4000000000_int64 + j, e1)
            if (e1 /= e2) ok = .false.
            call capnp_cursor_set_u8(c, i, off + 3_int64, int(200 + k, int16), e2)
            e1 = e0
            if (e0 == CAPNP_OK) call capnp_set_u8(q, off + 3_int64, int(200 + k, int16), e1)
            if (e1 /= e2) ok = .false.
            if (j == 2 .or. j == 4) then
               call capnp_cursor_set_i64(c, i, off, -int(k, int64)*3000000011_int64, e2)
               e1 = e0
               if (e0 == CAPNP_OK) call capnp_set_i64(q, off, -int(k, int64)*3000000011_int64, e1)
               if (e1 /= e2) ok = .false.
            end if
            if (j == 5) then
               call capnp_cursor_set_f64(c, i, off, -real(k, real64)*1.5_real64, e2)
               e1 = e0
               if (e0 == CAPNP_OK) call capnp_set_f64(q, off, -real(k, real64)*1.5_real64, e1)
               if (e1 /= e2) ok = .false.
               call capnp_cursor_set_u64(c, i, off, int(k, int64), e2, 3_int64)
               e1 = e0
               if (e0 == CAPNP_OK) call capnp_set_u64(q, off, int(k, int64), e1, 3_int64)
               if (e1 /= e2) ok = .false.
            end if
            if (j == 3) then
               call capnp_cursor_set_f32(c, i, off, real(k, real32)*0.75_real32, e2)
               e1 = e0
               if (e0 == CAPNP_OK) call capnp_set_f32(q, off, real(k, real32)*0.75_real32, e1)
               if (e1 /= e2) ok = .false.
               call capnp_cursor_set_u16(c, i, off + 6_int64, 65000_int32, e2)
               e1 = e0
               if (e0 == CAPNP_OK) call capnp_set_u16(q, off + 6_int64, 65000_int32, e1)
               if (e1 /= e2) ok = .false.
               call capnp_cursor_set_bool(c, i, off*8_int64 + 61_int64, mod(k, 2) == 0, e2)
               e1 = e0
               if (e0 == CAPNP_OK) call capnp_set_bool(q, off*8_int64 + 61_int64, mod(k, 2) == 0, e1)
               if (e1 /= e2) ok = .false.
            end if
         end do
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

end module test_struct_cursor

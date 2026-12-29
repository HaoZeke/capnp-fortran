!> Differential against the v0.5.0 results for the direct Data, frame,
!> list-element and scalar paths. Valid inputs keep their bytes. Stale,
!> shortened, frozen, wrong-kind and out-of-range inputs keep their errors,
!> on segment 1 and on a later segment.
module test_fastpath
   use testdrive, only: new_unittest, unittest_type, error_type, check
   use, intrinsic :: iso_fortran_env, only: int64
   use capnp
   implicit none
   private
   public :: collect_fastpath

contains

   subroutine collect_fastpath(testsuite)
      type(unittest_type), allocatable, intent(out) :: testsuite(:)
      allocate (testsuite(10))
      testsuite(1) = new_unittest("data-bytes", test_data_bytes)
      testsuite(2) = new_unittest("data-errors", test_data_errors)
      testsuite(3) = new_unittest("frame-bytes", test_frame_bytes)
      testsuite(4) = new_unittest("list-bytes", test_list_bytes)
      testsuite(5) = new_unittest("list-errors", test_list_errors)
      testsuite(6) = new_unittest("scalar-bytes", test_scalar_bytes)
      testsuite(7) = new_unittest("scalar-errors", test_scalar_errors)
      testsuite(8) = new_unittest("storage-states", test_storage_states)
      testsuite(9) = new_unittest("ptr-assign", test_ptr_assign)
      testsuite(10) = new_unittest("unpack-strided", test_unpack_strided)
   end subroutine collect_fastpath

   subroutine test_data_bytes(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: box
      integer(int8) :: raw(0:15), one(1:5), wide(0:19)
      integer(int8), allocatable :: got(:)
      integer :: err, k
      call capnp_message_init_builder(msg, err)
      box = capnp_new_struct(msg, 0, 1, err)
      call check(error, err == CAPNP_OK .and. box%seg == 1, "data: segment 1 host")
      if (allocated(error)) return
      do k = 0, 15
         raw(k) = int(k + 3, int8)
      end do
      call capnp_set_data(box, 0, raw, err)
      call capnp_get_data(box, 0, got, err)
      call check(error, err == CAPNP_OK .and. same_bytes(got, raw), "data: contiguous")
      if (allocated(error)) return
      do k = 1, 5
         one(k) = int(40 + k, int8)
      end do
      call capnp_set_data(box, 0, one, err)
      call capnp_get_data(box, 0, got, err)
      call check(error, err == CAPNP_OK .and. size(got) == 5, "data: one-based length")
      if (allocated(error)) return
      call check(error, all(got == one), "data: one-based bytes")
      if (allocated(error)) return
      do k = 0, 19
         wide(k) = int(k, int8)
      end do
      call capnp_set_data(box, 0, wide(0:19:2), err)
      call capnp_get_data(box, 0, got, err)
      call check(error, err == CAPNP_OK .and. size(got) == 10, "data: stride length")
      if (allocated(error)) return
      call check(error, all(got == wide(0:19:2)), "data: stride bytes")
      if (allocated(error)) return
      call capnp_message_free(msg)
      call capnp_message_init_builder(msg, err, first_words=2_int64)
      box = capnp_new_struct(msg, 0, 1, err)
      call capnp_set_data(box, 0, raw, err)
      call capnp_get_data(box, 0, got, err)
      call check(error, err == CAPNP_OK .and. msg%nsegs >= 2 .and. same_bytes(got, raw), &
                 "data: later segment")
      call capnp_message_free(msg)
   end subroutine test_data_bytes

   subroutine test_data_errors(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: box, blob
      integer(int8) :: raw(0:7), other(0:3)
      integer(int8), allocatable :: got(:)
      integer(int64) :: before
      integer :: err
      raw = 9_int8
      other = 4_int8
      call capnp_message_init_builder(msg, err, first_words=2_int64)
      box = capnp_new_struct(msg, 0, 1, err)
      blob = capnp_new_list(msg, CAPNP_SZ_BYTE, 4_int64, err)
      call check(error, err == CAPNP_OK .and. box%seg >= 1, "data errors: host")
      if (allocated(error)) return
      call capnp_set_data(box, 0, raw, err)
      call check(error, err == CAPNP_OK, "data errors: seed")
      if (allocated(error)) return
      box%frozen = .true.
      before = msg%bump_len
      call capnp_set_data(box, 0, other, err)
      call check(error, err == CAPNP_ERR_ARG .and. msg%bump_len == before, &
                 "data errors: frozen")
      if (allocated(error)) return
      box%frozen = .false.
      call capnp_get_data(box, 0, got, err)
      call check(error, err == CAPNP_OK .and. same_bytes(got, raw), &
                 "data errors: frozen keeps bytes")
      if (allocated(error)) return
      call capnp_set_data(blob, 0, other, err)
      call check(error, err == CAPNP_ERR_KIND, "data errors: byte list")
      if (allocated(error)) return
      call capnp_set_data(box, 1, other, err)
      call check(error, err == CAPNP_ERR_BOUNDS, "data errors: index")
      if (allocated(error)) return
      call capnp_set_data(box, -1, other, err)
      call check(error, err == CAPNP_ERR_BOUNDS, "data errors: negative index")
      if (allocated(error)) return
      call shorten(msg, box%seg, box%off)
      before = msg%bump_len
      call capnp_set_data(box, 0, other, err)
      call check(error, err == CAPNP_ERR_BOUNDS .and. msg%bump_len == before, &
                 "data errors: shortened")
      if (allocated(error)) return
      call capnp_message_init_builder(msg, err)
      before = msg%bump_len
      call capnp_set_data(box, 0, other, err)
      call check(error, err == CAPNP_ERR_BOUNDS .and. msg%bump_len == before, &
                 "data errors: stale")
      call capnp_message_free(msg)
   end subroutine test_data_errors

   subroutine test_frame_bytes(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg, reader
      type(capnp_ptr_t) :: box, root
      integer(int8) :: raw(0:31)
      integer(int8), allocatable :: frame(:), got(:)
      integer :: err, k
      do k = 0, 31
         raw(k) = int(80 + mod(k, 17), int8)
      end do
      call capnp_message_init_builder(msg, err, first_words=2_int64)
      box = capnp_new_struct(msg, 0, 1, err)
      call capnp_set_data(box, 0, raw, err)
      call capnp_set_root(msg, box, err)
      call capnp_serialize_bytes(msg, frame, err)
      call check(error, err == CAPNP_OK .and. size(frame) > 32, "frame: size")
      if (allocated(error)) return
      call capnp_deserialize_bytes(frame, reader, err)
      root = capnp_root(reader, err)
      call capnp_get_data(root, 0, got, err)
      call check(error, err == CAPNP_OK .and. same_bytes(got, raw), "frame: round trip")
      call capnp_message_free(reader)
      call capnp_message_free(msg)
   end subroutine test_frame_bytes

   subroutine test_list_bytes(error)
      type(error_type), allocatable, intent(out) :: error
      call check_i32_list(error, .false., 4_int64, "list: segment 1")
      if (allocated(error)) return
      call check_i32_list(error, .true., 32_int64, "list: later segment")
      if (allocated(error)) return
      call check_widths(error)
   end subroutine test_list_bytes

   subroutine check_i32_list(error, later, n, label)
      type(error_type), allocatable, intent(out) :: error
      logical, intent(in) :: later
      integer(int64), intent(in) :: n
      character(len=*), intent(in) :: label
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: xs
      integer(int32) :: got
      integer :: err
      integer(int64) :: i
      if (later) then
         call capnp_message_init_builder(msg, err, first_words=2_int64)
      else
         call capnp_message_init_builder(msg, err)
      end if
      xs = capnp_new_list(msg, CAPNP_SZ_FOUR, n, err)
      call check(error, err == CAPNP_OK, label//" alloc")
      if (allocated(error)) return
      if (later) then
         call check(error, xs%seg >= 2, label//" seg")
      else
         call check(error, xs%seg == 1, label//" seg")
      end if
      if (allocated(error)) return
      do i = 0_int64, n - 1_int64
         call capnp_list_set_i32(xs, i, int(1000 + i, int32), err)
         if (err /= CAPNP_OK) exit
      end do
      call check(error, err == CAPNP_OK, label//" set")
      if (allocated(error)) return
      do i = 0_int64, n - 1_int64
         got = capnp_list_get_i32(xs, i, err)
         if (err /= CAPNP_OK .or. got /= int(1000 + i, int32)) exit
      end do
      call check(error, err == CAPNP_OK .and. got == int(1000 + n - 1, int32), &
                 label//" get")
      call capnp_message_free(msg)
   end subroutine check_i32_list

   subroutine check_widths(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: b8, b16, b64, wide
      integer :: err
      call capnp_message_init_builder(msg, err, first_words=2_int64)
      b8 = capnp_new_list(msg, CAPNP_SZ_BYTE, 4_int64, err)
      call capnp_list_set_i8(b8, 1_int64, -5_int8, err)
      call check(error, err == CAPNP_OK .and. capnp_list_get_i8(b8, 1_int64, err) == -5_int8, &
                 "list: i8")
      if (allocated(error)) return
      b16 = capnp_new_list(msg, CAPNP_SZ_TWO, 4_int64, err)
      call capnp_list_set_i16(b16, 2_int64, -300_int16, err)
      call check(error, err == CAPNP_OK .and. &
                 capnp_list_get_i16(b16, 2_int64, err) == -300_int16, "list: i16")
      if (allocated(error)) return
      b64 = capnp_new_list(msg, CAPNP_SZ_EIGHT, 4_int64, err)
      call capnp_list_set_i64(b64, 3_int64, -99_int64, err)
      call check(error, err == CAPNP_OK .and. &
                 capnp_list_get_i64(b64, 3_int64, err) == -99_int64, "list: i64")
      if (allocated(error)) return
      wide = capnp_new_list(msg, CAPNP_SZ_FOUR, 4_int64, err)
      call capnp_list_set_i32(wide, 0_int64, 65537_int32, err)
      call capnp_list_set_i16(wide, 0_int64, 7_int16, err)
      call check(error, err == CAPNP_OK .and. &
                 capnp_list_get_i16(wide, 0_int64, err) == 7_int16 .and. &
                 capnp_list_get_i32(wide, 1_int64, err) == 0_int32, &
                 "list: wider element stays on the general path")
      call capnp_message_free(msg)
   end subroutine check_widths

   subroutine test_list_errors(error)
      type(error_type), allocatable, intent(out) :: error
      call check_list_errors(error, .false., "list errors seg1")
      if (allocated(error)) return
      call check_list_errors(error, .true., "list errors later")
   end subroutine test_list_errors

   subroutine check_list_errors(error, later, label)
      type(error_type), allocatable, intent(out) :: error
      logical, intent(in) :: later
      character(len=*), intent(in) :: label
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: xs, bytes, live
      integer(int8), allocatable :: snap(:)
      integer(int32) :: got, general
      integer(int64) :: before
      integer :: err, rerr, lerr
      logical :: held
      if (later) then
         call capnp_message_init_builder(msg, err, first_words=2_int64)
      else
         call capnp_message_init_builder(msg, err)
      end if
      xs = capnp_new_list(msg, CAPNP_SZ_FOUR, 4_int64, err)
      bytes = capnp_new_list(msg, CAPNP_SZ_BYTE, 4_int64, err)
      if (later) then
         call check(error, err == CAPNP_OK .and. xs%seg >= 2, label//" seg")
      else
         call check(error, err == CAPNP_OK .and. xs%seg == 1, label//" seg")
      end if
      if (allocated(error)) return
      call capnp_list_set_i32(xs, 0_int64, 7_int32, err)
      call capnp_list_set_i32(xs, -1_int64, 1_int32, err)
      got = capnp_list_get_i32(xs, -1_int64, rerr)
      call check(error, err == CAPNP_ERR_BOUNDS .and. rerr == CAPNP_ERR_BOUNDS .and. &
                 capnp_list_get_i32(xs, 0_int64, err) == 7_int32, label//" negative")
      if (allocated(error)) return
      call capnp_list_set_i32(xs, 4_int64, 1_int32, err)
      got = capnp_list_get_i32(xs, 4_int64, rerr)
      call check(error, err == CAPNP_ERR_BOUNDS .and. rerr == CAPNP_ERR_BOUNDS .and. &
                 got == 0_int32, label//" past end")
      if (allocated(error)) return
      call capnp_list_set_i32(bytes, 0_int64, 1_int32, err)
      got = capnp_list_get_i32(bytes, 0_int64, rerr)
      call check(error, err == CAPNP_ERR_KIND .and. rerr == CAPNP_ERR_KIND, label//" kind")
      if (allocated(error)) return
      xs%frozen = .true.
      call capnp_list_set_i32(xs, 0_int64, 9_int32, err)
      got = capnp_list_get_i32(xs, 0_int64, rerr)
      call check(error, err == CAPNP_ERR_ARG .and. rerr == CAPNP_OK .and. got == 7_int32, &
                 label//" frozen")
      if (allocated(error)) return
      xs%frozen = .false.
      call shorten(msg, xs%seg, xs%off)
      call capnp_list_set_i32(xs, 0_int64, 9_int32, err)
      got = capnp_list_get_i32(xs, 0_int64, rerr)
      call check(error, err == CAPNP_ERR_BOUNDS .and. rerr == CAPNP_OK .and. got == 7_int32, &
                 label//" shortened")
      if (allocated(error)) return
      call capnp_message_init_builder(msg, err)
      call snap_published(msg, snap, before)
      call capnp_list_set_i32(xs, 0_int64, 9_int32, err)
      got = capnp_list_get_i32(xs, 0_int64, rerr)
      live = xs
      live%live_gen = msg%live_gen
      general = capnp_list_get_i32(live, 0_int64, lerr)
      held = allocated(snap)
      if (held) held = published_held(msg, snap, before)
      call check(error, err == CAPNP_ERR_BOUNDS .and. rerr == lerr .and. &
                 got == general .and. held, label//" stale")
      call capnp_message_free(msg)
   end subroutine check_list_errors

   subroutine test_scalar_bytes(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: s
      integer :: err
      call capnp_message_init_builder(msg, err)
      s = capnp_new_struct(msg, 2, 0, err)
      call capnp_set_i64(s, 0_int64, 11_int64, err)
      call capnp_set_i64(s, 8_int64, -22_int64, err)
      call check(error, err == CAPNP_OK .and. s%seg == 1 .and. &
                 capnp_get_i64(s, 0_int64) == 11_int64 .and. &
                 capnp_get_i64(s, 8_int64) == -22_int64, "scalar: segment 1")
      if (allocated(error)) return
      call capnp_set_i64(s, 0_int64, 7_int64, err, 3_int64)
      call check(error, err == CAPNP_OK .and. capnp_get_i64(s, 0_int64, 3_int64) == 7_int64 &
                 .and. capnp_get_i64(s, 0_int64) == ieor(7_int64, 3_int64), &
                 "scalar: default xor")
      if (allocated(error)) return
      call capnp_message_free(msg)
      call capnp_message_init_builder(msg, err, first_words=2_int64)
      s = capnp_new_struct(msg, 2, 0, err)
      call capnp_set_i32(s, 0_int64, -4_int32, err)
      call capnp_set_u32(s, 4_int64, 4294967295_int64, err)
      call check(error, err == CAPNP_OK .and. s%seg >= 2 .and. &
                 capnp_get_i32(s, 0_int64) == -4_int32 .and. &
                 capnp_get_u32(s, 4_int64) == 4294967295_int64, "scalar: later segment")
      call capnp_message_free(msg)
   end subroutine test_scalar_bytes

   subroutine test_scalar_errors(error)
      type(error_type), allocatable, intent(out) :: error
      call check_scalar_errors(error, .false., "scalar errors seg1")
      if (allocated(error)) return
      call check_scalar_errors(error, .true., "scalar errors later")
   end subroutine test_scalar_errors

   subroutine check_scalar_errors(error, later, label)
      type(error_type), allocatable, intent(out) :: error
      logical, intent(in) :: later
      character(len=*), intent(in) :: label
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: s, xs, live
      integer(int8), allocatable :: snap(:)
      integer(int64) :: before, got, general
      integer :: err
      logical :: held
      if (later) then
         call capnp_message_init_builder(msg, err, first_words=1_int64)
      else
         call capnp_message_init_builder(msg, err)
      end if
      s = capnp_new_struct(msg, 1, 0, err)
      xs = capnp_new_list(msg, CAPNP_SZ_FOUR, 2_int64, err)
      if (later) then
         call check(error, err == CAPNP_OK .and. s%seg >= 2, label//" seg")
      else
         call check(error, err == CAPNP_OK .and. s%seg == 1, label//" seg")
      end if
      if (allocated(error)) return
      call capnp_set_i64(s, 0_int64, 11_int64, err)
      call capnp_set_i64(s, -1_int64, 1_int64, err)
      call check(error, err == CAPNP_ERR_BOUNDS .and. capnp_get_i64(s, 0_int64) == 11_int64 &
                 .and. capnp_get_i64(s, -1_int64) == 0_int64, label//" negative")
      if (allocated(error)) return
      call capnp_set_i64(s, 8_int64, 1_int64, err)
      call check(error, err == CAPNP_ERR_BOUNDS .and. capnp_get_i64(s, 8_int64) == 0_int64, &
                 label//" past data")
      if (allocated(error)) return
      call capnp_set_i64(xs, 0_int64, 1_int64, err)
      call check(error, err == CAPNP_ERR_KIND .and. capnp_get_i64(xs, 0_int64) == 0_int64, &
                 label//" kind")
      if (allocated(error)) return
      s%frozen = .true.
      call capnp_set_i64(s, 0_int64, 9_int64, err)
      call check(error, err == CAPNP_ERR_ARG .and. capnp_get_i64(s, 0_int64) == 11_int64, &
                 label//" frozen")
      if (allocated(error)) return
      s%frozen = .false.
      call shorten(msg, s%seg, s%off)
      call capnp_set_i64(s, 0_int64, 9_int64, err)
      call check(error, err == CAPNP_ERR_BOUNDS .and. capnp_get_i64(s, 0_int64) == 11_int64, &
                 label//" shortened")
      if (allocated(error)) return
      call capnp_message_init_builder(msg, err)
      call snap_published(msg, snap, before)
      call capnp_set_i64(s, 0_int64, 9_int64, err)
      got = capnp_get_i64(s, 0_int64)
      live = s
      live%live_gen = msg%live_gen
      general = capnp_get_i64(live, 0_int64)
      held = allocated(snap)
      if (held) held = published_held(msg, snap, before)
      call check(error, err == CAPNP_ERR_BOUNDS .and. got == general .and. held, &
                 label//" stale")
      call capnp_message_free(msg)
   end subroutine check_scalar_errors

   subroutine test_storage_states(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: xs, ys, more
      integer :: err, k
      call capnp_message_init_builder(msg, err, first_words=2_int64)
      xs = capnp_new_list(msg, CAPNP_SZ_FOUR, 32_int64, err)
      call check(error, err == CAPNP_OK .and. xs%seg >= 2 .and. storage_ok(msg), "states: first list")
      if (allocated(error)) return
      call fill_i32(xs, 100_int32, err)
      call check(error, err == CAPNP_OK .and. holds_i32(xs, 100_int32), "states: first values")
      if (allocated(error)) return
      do k = 1, 6
         more = capnp_new_list(msg, CAPNP_SZ_FOUR, int(64*k, int64), err)
         if (err /= CAPNP_OK) exit
         call fill_i32(more, int(1000*k, int32), err)
         if (err /= CAPNP_OK .or. .not. storage_ok(msg)) exit
         if (.not. holds_i32(more, int(1000*k, int32))) exit
      end do
      call check(error, err == CAPNP_OK .and. k == 7 .and. storage_ok(msg), "states: growth")
      if (allocated(error)) return
      call check(error, holds_i32(xs, 100_int32), "states: first list after growth")
      if (allocated(error)) return
      call check(error, capnp_builder_rewind(msg) .and. storage_ok(msg), "states: rewind")
      if (allocated(error)) return
      ys = capnp_new_list(msg, CAPNP_SZ_FOUR, 40_int64, err)
      call check(error, err == CAPNP_OK .and. storage_ok(msg), "states: list after rewind")
      if (allocated(error)) return
      call fill_i32(ys, 7_int32, err)
      call check(error, err == CAPNP_OK .and. holds_i32(ys, 7_int32) .and. storage_ok(msg), &
                 "states: values after rewind")
      call capnp_message_free(msg)
   end subroutine test_storage_states

   subroutine test_ptr_assign(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: xs, q
      integer :: err
      call capnp_message_init_builder(msg, err)
      xs = capnp_new_list(msg, CAPNP_SZ_FOUR, 4_int64, err)
      call capnp_list_set_i32(xs, 2_int64, 31_int32, err)
      q = xs
      call check(error, associated(q%msg, xs%msg) .and. associated(q%msg, msg), "ptr: shares message")
      if (allocated(error)) return
      call capnp_list_set_i32(q, 1_int64, 17_int32, err)
      call check(error, err == CAPNP_OK .and. capnp_list_get_i32(xs, 1_int64, err) == 17_int32 .and. &
                 capnp_list_get_i32(q, 2_int64, err) == 31_int32, "ptr: one storage")
      call capnp_message_free(msg)
   end subroutine test_ptr_assign

   subroutine test_unpack_strided(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: box
      integer(int8) :: raw(0:63)
      integer(int8), allocatable :: frame(:), packed(:), wide(:), want(:), got(:)
      integer :: err, k
      do k = 0, 63
         raw(k) = int(1 + mod(7*k, 250), int8)
      end do
      call capnp_message_init_builder(msg, err)
      box = capnp_new_struct(msg, 0, 1, err)
      call capnp_set_data(box, 0, raw, err)
      call capnp_set_root(msg, box, err)
      call capnp_serialize_bytes(msg, frame, err)
      call capnp_pack(frame, packed, err)
      call check(error, err == CAPNP_OK .and. any(packed == -1_int8), "unpack: raw run")
      if (allocated(error)) return
      allocate (wide(0:2*size(packed) - 1))
      wide = 0_int8
      wide(0::2) = packed
      call capnp_unpack(packed, want, err)
      call check(error, err == CAPNP_OK .and. same_bytes(want, frame), "unpack: contiguous")
      if (allocated(error)) return
      call capnp_unpack(wide(0::2), got, err)
      call check(error, err == CAPNP_OK .and. same_bytes(got, frame), "unpack: strided")
      call capnp_message_free(msg)
   end subroutine test_unpack_strided

   subroutine fill_i32(xs, base, err)
      type(capnp_ptr_t), intent(in) :: xs
      integer(int32), intent(in) :: base
      integer, intent(out) :: err
      integer(int64) :: i
      err = CAPNP_OK
      do i = 0_int64, capnp_list_len(xs) - 1_int64
         call capnp_list_set_i32(xs, i, base + int(i, int32), err)
         if (err /= CAPNP_OK) return
      end do
   end subroutine fill_i32

   logical function holds_i32(xs, base)
      type(capnp_ptr_t), intent(in) :: xs
      integer(int32), intent(in) :: base
      integer(int64) :: i
      integer :: err
      holds_i32 = capnp_list_len(xs) > 0_int64
      do i = 0_int64, capnp_list_len(xs) - 1_int64
         if (capnp_list_get_i32(xs, i, err) /= base + int(i, int32) .or. err /= CAPNP_OK) then
            holds_i32 = .false.
            return
         end if
      end do
   end function holds_i32

   !> The direct paths rely on these two storage facts.
   logical function storage_ok(msg)
      type(capnp_message_t), intent(in) :: msg
      integer :: s
      storage_ok = .true.
      if (msg%table_slot == 3) then
         do s = 1, size(msg%fix_a)
            if (msg%fix_a(s)%pool_at >= 0_int64 .or. .not. allocated(msg%fix_a(s)%loose)) cycle
            if (lbound(msg%fix_a(s)%loose, 1) /= 0 .or. &
                size(msg%fix_a(s)%loose, kind=int64) < msg%fix_a(s)%len) storage_ok = .false.
         end do
         if (msg%bump_gen /= 0_int64 .and. msg%fix_a(1)%bump_at == msg%bump_gen .and. &
             msg%arena_slot == 1 .and. allocated(msg%arena_a)) then
            if (lbound(msg%arena_a, 1) /= 0 .or. size(msg%arena_a, kind=int64) < msg%bump_cap) &
               storage_ok = .false.
         end if
      end if
   end function storage_ok

   subroutine shorten(msg, seg, n)
      type(capnp_message_t), intent(inout) :: msg
      integer, intent(in) :: seg
      integer(int64), intent(in) :: n
      if (seg < 1 .or. seg > msg%nsegs) return
      if (msg%table_slot == 3 .and. seg <= size(msg%fix_a)) then
         msg%fix_a(seg)%len = n
      else if (msg%table_slot == 1 .and. allocated(msg%slot_a)) then
         if (seg <= size(msg%slot_a)) msg%slot_a(seg)%len = n
      else if (msg%table_slot == 2 .and. allocated(msg%slot_b)) then
         if (seg <= size(msg%slot_b)) msg%slot_b(seg)%len = n
      end if
      if (seg == 1) msg%bump_len = n
   end subroutine shorten

   subroutine snap_published(msg, saved, n)
      type(capnp_message_t), intent(in) :: msg
      integer(int8), allocatable, intent(out) :: saved(:)
      integer(int64), intent(out) :: n
      n = msg%bump_len
      if (n < 0_int64) n = 0_int64
      if (.not. allocated(msg%arena_a)) return
      if (lbound(msg%arena_a, 1, kind=int64) /= 0_int64) return
      if (size(msg%arena_a, kind=int64) < n) return
      allocate (saved(0_int64:n - 1_int64))
      if (n > 0_int64) saved = msg%arena_a(0_int64:n - 1_int64)
   end subroutine snap_published

   logical function published_held(msg, saved, n)
      type(capnp_message_t), intent(in) :: msg
      integer(int8), intent(in) :: saved(0:)
      integer(int64), intent(in) :: n
      published_held = msg%bump_len == n .and. allocated(msg%arena_a)
      if (.not. published_held) return
      if (lbound(msg%arena_a, 1, kind=int64) /= 0_int64) then
         published_held = .false.
         return
      end if
      if (size(msg%arena_a, kind=int64) < n) then
         published_held = .false.
         return
      end if
      if (n == 0_int64) return
      published_held = all(msg%arena_a(0_int64:n - 1_int64) == saved)
   end function published_held

   logical function same_bytes(got, raw)
      integer(int8), intent(in) :: got(:), raw(:)
      same_bytes = size(got) == size(raw)
      if (same_bytes) same_bytes = all(got == raw)
   end function same_bytes

end module test_fastpath

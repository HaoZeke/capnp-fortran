!> Status-checked copies of four depth rows.
!> Each call stops on the first nonzero library status.
!> An unallocated buffer is never passed onward.
program alloc_scenarios
   use, intrinsic :: iso_fortran_env, only: int8, int32, int64
   use, intrinsic :: iso_c_binding, only: c_char, c_int, c_long, c_null_char, c_size_t
   use capnp
   implicit none
   !> Fortran runtime I/O allocates under injection, so this harness
   !> reads the fixture and writes status through libc.
   !> These bind(c) calls stay in this file.
   interface
      function c_open(path, flags) bind(c, name='open')
         import c_char, c_int
         integer(c_int) :: c_open
         character(kind=c_char), intent(in) :: path(*)
         integer(c_int), value :: flags
      end function c_open
      function c_read(fd, buf, n) bind(c, name='read')
         import c_char, c_int, c_long, c_size_t
         integer(c_long) :: c_read
         integer(c_int), value :: fd
         character(kind=c_char), intent(out) :: buf(*)
         integer(c_size_t), value :: n
      end function c_read
      function c_write(fd, buf, n) bind(c, name='write')
         import c_char, c_int, c_long, c_size_t
         integer(c_long) :: c_write
         integer(c_int), value :: fd
         character(kind=c_char), intent(in) :: buf(*)
         integer(c_size_t), value :: n
      end function c_write
      function c_close(fd) bind(c, name='close')
         import c_int
         integer(c_int) :: c_close
         integer(c_int), value :: fd
      end function c_close
      subroutine c_exit(code) bind(c, name='_exit')
         import c_int
         integer(c_int), value :: code
      end subroutine c_exit
   end interface
   character(len=:), allocatable :: arg, row
   integer :: err, stat
   logical :: bytes_differ, missing_buffer, local_stop
   logical :: nest_pinned, size_pinned

   bytes_differ = .false.
   missing_buffer = .false.
   local_stop = .false.
   call command_text(1, arg, stat)
   if (stat /= 0) then
      call emit_line('scenario library=0 status=0 local=1')
      call c_exit(0_c_int)
   end if
   if (len(arg) > 0 .and. arg == 'child') then
      call command_text(2, row, stat)
      if (stat /= 0) then
         call emit_line('scenario library=0 status=0 local=1')
         call c_exit(0_c_int)
      end if
      call run_one(row, err)
      if (missing_buffer) then
         call emit_line('scenario library=0 status=0')
         call c_exit(2_c_int)
      end if
      if (local_stop) then
         call emit_line('scenario library=0 status=0 local=1')
         call c_exit(0_c_int)
      end if
      call emit_status(err)
      call c_exit(0_c_int)
   end if
   call run_one('nest-one', err)
   if (err /= CAPNP_ERR_DEPTH .or. .not. nest_pinned) error stop 1
   if (missing_buffer .or. local_stop) error stop 1
   call run_one('huge-reader', err)
   if (err /= CAPNP_ERR_DEPTH .or. .not. size_pinned) error stop 1
   if (missing_buffer .or. local_stop) error stop 1
   call run_one('copy-root-bytes', err)
   if (err /= CAPNP_OK .or. bytes_differ) error stop 1
   if (missing_buffer .or. local_stop) error stop 1
   call run_one('default-depth-64', err)
   if (err /= CAPNP_ERR_DEPTH .or. missing_buffer .or. local_stop) error stop 1
   write (*, '(a)') 'SCENARIO_OK'

contains

   subroutine run_one(row, err)
      character(len=*), intent(in) :: row
      integer, intent(out) :: err
      err = CAPNP_OK
      missing_buffer = .false.
      local_stop = .false.
      nest_pinned = .false.
      size_pinned = .false.
      select case (row)
      case ('nest-one')
         call scenario_nest_one(err)
      case ('huge-reader')
         call scenario_huge_reader(err)
      case ('copy-root-bytes')
         call scenario_copy_root(err)
      case ('default-depth-64')
         call scenario_default_depth(err)
      case default
         err = CAPNP_ERR_ARG
      end select
   end subroutine run_one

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

   subroutine walk_chain(root, nodes, err)
      type(capnp_ptr_t), intent(in) :: root
      integer, intent(out) :: nodes
      integer, intent(out) :: err
      type(capnp_ptr_t) :: p, c
      nodes = 0
      err = CAPNP_OK
      p = root
      do
         if (p%kind /= CAPNP_PK_STRUCT) exit
         nodes = nodes + 1
         if (p%pwords < 1) exit
         c = capnp_getp(p, 0, err)
         if (err /= CAPNP_OK) exit
         if (c%kind == CAPNP_PK_NULL) exit
         p = c
      end do
   end subroutine walk_chain

   subroutine scenario_nest_one(err)
      integer, intent(out) :: err
      type(capnp_message_t), target :: msg, rmsg, dst
      type(capnp_ptr_t) :: root
      integer(int8), allocatable :: bytes(:)
      character(len=:), allocatable :: why
      call build_chain(msg, 2, root, err)
      if (err /= CAPNP_OK) return
      call capnp_serialize_bytes(msg, bytes, err)
      call capnp_message_free(msg)
      if (err /= CAPNP_OK) return
      if (.not. allocated(bytes)) then
         missing_buffer = .true.
         return
      end if
      call capnp_deserialize_bytes(bytes, rmsg, err, depth_limit=1)
      if (err /= CAPNP_OK) then
         call capnp_message_free(rmsg)
         return
      end if
      root = capnp_root(rmsg, err)
      if (err /= CAPNP_OK) then
         call capnp_message_free(rmsg)
         return
      end if
      call capnp_message_init_builder(dst, err)
      if (err /= CAPNP_OK) then
         call capnp_message_free(rmsg)
         return
      end if
      call blank_why(why)
      if (local_stop) then
         call capnp_message_free(dst)
         call capnp_message_free(rmsg)
         return
      end if
      !> The child sits past depth_limit 1, so this copy returns the depth error.
      root = capnp_copy(dst, root, err, why=why)
      nest_pinned = err == CAPNP_ERR_DEPTH .and. root%kind == CAPNP_PK_STRUCT
      call capnp_message_free(dst)
      call capnp_message_free(rmsg)
   end subroutine scenario_nest_one

   subroutine scenario_huge_reader(err)
      integer, intent(out) :: err
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root
      integer(int8), allocatable :: bytes(:)
      call build_chain(msg, 5000, root, err)
      if (err /= CAPNP_OK) return
      call capnp_serialize_bytes(msg, bytes, err)
      call capnp_message_free(msg)
      if (err /= CAPNP_OK) return
      if (.not. allocated(bytes)) then
         missing_buffer = .true.
         return
      end if
      !> Limit 64 is below the chain, so the size call returns the depth error.
      call capped(bytes, 64, err)
   end subroutine scenario_huge_reader

   subroutine capped(bytes, limit, err)
      integer(int8), intent(in) :: bytes(0:)
      integer, intent(in) :: limit
      integer, intent(out) :: err
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root
      integer(int64) :: sized
      character(len=:), allocatable :: why
      call capnp_deserialize_bytes(bytes, msg, err, depth_limit=limit)
      if (err /= CAPNP_OK) then
         call capnp_message_free(msg)
         return
      end if
      root = capnp_root(msg, err)
      if (err /= CAPNP_OK) then
         call capnp_message_free(msg)
         return
      end if
      call blank_why(why)
      if (local_stop) then
         call capnp_message_free(msg)
         return
      end if
      sized = capnp_total_size(root, err, why)
      size_pinned = err == CAPNP_ERR_DEPTH .and. sized == 0_int64
      call capnp_message_free(msg)
   end subroutine capped

   subroutine scenario_default_depth(err)
      integer, intent(out) :: err
      type(capnp_message_t), target :: msg, reader
      type(capnp_ptr_t) :: root
      integer(int8), allocatable :: bytes(:)
      integer :: nodes
      call build_chain(msg, 64, root, err)
      if (err /= CAPNP_OK) return
      call capnp_serialize_bytes(msg, bytes, err)
      call capnp_message_free(msg)
      if (err /= CAPNP_OK) return
      if (.not. allocated(bytes)) then
         missing_buffer = .true.
         return
      end if
      call capnp_deserialize_bytes(bytes, reader, err)
      if (err /= CAPNP_OK) then
         call capnp_message_free(reader)
         return
      end if
      root = capnp_root(reader, err)
      if (err /= CAPNP_OK) then
         call capnp_message_free(reader)
         return
      end if
      call walk_chain(root, nodes, err)
      call capnp_message_free(reader)
      if (err /= CAPNP_OK) return
      call build_chain(msg, 65, root, err)
      if (err /= CAPNP_OK) return
      call capnp_serialize_bytes(msg, bytes, err)
      call capnp_message_free(msg)
      if (err /= CAPNP_OK) return
      if (.not. allocated(bytes)) then
         missing_buffer = .true.
         return
      end if
      call capnp_deserialize_bytes(bytes, reader, err)
      if (err /= CAPNP_OK) then
         call capnp_message_free(reader)
         return
      end if
      root = capnp_root(reader, err)
      if (err /= CAPNP_OK) then
         call capnp_message_free(reader)
         return
      end if
      call walk_chain(root, nodes, err)
      call capnp_message_free(reader)
   end subroutine scenario_default_depth

   subroutine scenario_copy_root(err)
      integer, intent(out) :: err
      integer :: ios, nbytes, nwords, ncell, i, k, stat, pos
      integer, allocatable :: raw(:)
      character(len=:), allocatable :: name, line
      integer(int64), allocatable :: words(:)
      integer(int8), allocatable :: bytes(:), expect(:), got(:)
      type(capnp_message_t), target :: msg, dst
      type(capnp_ptr_t) :: copied
      err = CAPNP_OK
      call load_fixture(line, ios)
      if (ios /= 0) then
         if (local_stop) then
            err = CAPNP_ERR_IO
            return
         end if
         call fail_loud('fixture read failed')
      end if
      pos = 1
      call take_i32(line, pos, ncell, ios)
      if (ios /= 0 .or. ncell < 1) call fail_loud('fixture cell count did not fit')
      do i = 1, ncell
         call take_name(line, pos, name, ios)
         if (local_stop) exit
         if (ios /= 0) call fail_loud('fixture name did not fit')
         if (len(name) < 1) call fail_loud('fixture name did not fit')
         call take_i32(line, pos, nbytes, ios)
         if (ios /= 0) call fail_loud('fixture count did not fit')
         call take_i32(line, pos, nwords, ios)
         if (ios /= 0) call fail_loud('fixture count did not fit')
         if (nbytes < 1 .or. nwords < 1) call fail_loud('fixture cell counts are empty')
         if (allocated(raw)) then
            deallocate (raw, stat=stat)
            if (stat /= 0) then
               local_stop = .true.
               exit
            end if
         end if
         allocate (raw(0:nbytes - 1), stat=stat)
         if (stat /= 0) then
            local_stop = .true.
            exit
         end if
         if (allocated(words)) then
            deallocate (words, stat=stat)
            if (stat /= 0) then
               local_stop = .true.
               exit
            end if
         end if
         allocate (words(nwords), stat=stat)
         if (stat /= 0) then
            local_stop = .true.
            exit
         end if
         do k = 0, nbytes - 1
            call take_i32(line, pos, raw(k), ios)
            if (ios /= 0) exit
         end do
         if (local_stop) exit
         if (ios /= 0) call fail_loud('fixture byte field did not fit')
         do k = 1, nwords
            call take_i64(line, pos, words(k), ios)
            if (ios /= 0) exit
         end do
         if (local_stop) exit
         if (ios /= 0) call fail_loud('fixture word field did not fit')
         allocate (expect(0:nbytes - 1), stat=stat)
         if (stat /= 0) then
            local_stop = .true.
            exit
         end if
         do k = 0, nbytes - 1
            expect(k) = int(raw(k), int8)
         end do
         call frame_words(words(1:nwords), bytes, err)
         if (local_stop) exit
         if (err == CAPNP_OK) then
            if (.not. allocated(bytes)) then
               missing_buffer = .true.
               exit
            end if
            call capnp_deserialize_bytes(bytes, msg, err, depth_limit=64)
         end if
         if (err == CAPNP_OK) call capnp_message_init_builder(dst, err)
         if (err == CAPNP_OK) then
            copied = capnp_copy_root(dst, msg, err)
            !> nullw is a null root. The struct names are structs. The rest are lists.
            if (err == CAPNP_OK) then
               if (name == 'nullw') then
                  if (copied%kind /= CAPNP_PK_NULL) bytes_differ = .true.
               else if (name == 'struct24' .or. name == 'ptrstruct') then
                  if (copied%kind /= CAPNP_PK_STRUCT) bytes_differ = .true.
               else if (copied%kind /= CAPNP_PK_LIST) then
                  bytes_differ = .true.
               end if
            end if
         end if
         if (err == CAPNP_OK) call capnp_serialize_bytes(dst, got, err)
         if (err == CAPNP_OK .and. .not. local_stop) then
            if (.not. allocated(got)) then
               missing_buffer = .true.
            else if (.not. same_bytes(got, expect)) then
               bytes_differ = .true.
            end if
         end if
         call capnp_message_free(msg)
         call capnp_message_free(dst)
         if (allocated(expect)) then
            deallocate (expect, stat=stat)
            if (stat /= 0) local_stop = .true.
         end if
         if (allocated(got)) then
            deallocate (got, stat=stat)
            if (stat /= 0) local_stop = .true.
         end if
         if (err /= CAPNP_OK .or. local_stop .or. missing_buffer) exit
      end do
   end subroutine scenario_copy_root

   logical function is_sep(ch)
      character(len=1), intent(in) :: ch
      is_sep = ch == ' ' .or. ch == achar(9) .or. ch == achar(10) .or. ch == achar(13)
   end function is_sep

   subroutine skip_space(line, pos)
      character(len=*), intent(in) :: line
      integer, intent(inout) :: pos
      do while (pos <= len(line))
         if (.not. is_sep(line(pos:pos))) exit
         pos = pos + 1
      end do
   end subroutine skip_space

   subroutine take_name(line, pos, name, ios)
      character(len=*), intent(in) :: line
      integer, intent(inout) :: pos
      character(len=:), allocatable, intent(out) :: name
      integer, intent(out) :: ios
      integer :: n, start, stat
      call skip_space(line, pos)
      start = pos
      n = 0
      do while (pos <= len(line))
         if (is_sep(line(pos:pos))) exit
         n = n + 1
         pos = pos + 1
      end do
      if (n < 1) then
         ios = 1
         return
      end if
      allocate (character(len=n) :: name, stat=stat)
      if (stat /= 0) then
         local_stop = .true.
         ios = 1
         return
      end if
      name(1:n) = line(start:start + n - 1)
      ios = 0
   end subroutine take_name

   subroutine take_i32(line, pos, val, ios)
      character(len=*), intent(in) :: line
      integer, intent(inout) :: pos
      integer, intent(out) :: val
      integer, intent(out) :: ios
      integer(int64) :: wide
      call take_i64(line, pos, wide, ios)
      if (ios /= 0) return
      if (wide > int(huge(val), int64) .or. wide < -int(huge(val), int64) - 1_int64) then
         ios = 1
         return
      end if
      val = int(wide, kind(val))
   end subroutine take_i32

   subroutine take_i64(line, pos, val, ios)
      character(len=*), intent(in) :: line
      integer, intent(inout) :: pos
      integer(int64), intent(out) :: val
      integer, intent(out) :: ios
      integer :: sign
      integer(int64) :: digit
      call skip_space(line, pos)
      if (pos > len(line)) then
         ios = 1
         return
      end if
      sign = 1
      if (line(pos:pos) == '-') then
         sign = -1
         pos = pos + 1
      end if
      if (pos > len(line) .or. line(pos:pos) < '0' .or. line(pos:pos) > '9') then
         ios = 1
         return
      end if
      val = 0_int64
      ios = 0
      do while (pos <= len(line))
         if (line(pos:pos) < '0' .or. line(pos:pos) > '9') exit
         digit = int(ichar(line(pos:pos)) - ichar('0'), int64)
         if (val > (huge(val) - digit) / 10_int64) then
            ios = 1
            return
         end if
         val = val*10_int64 + digit
         pos = pos + 1
      end do
      val = val*int(sign, int64)
   end subroutine take_i64

   subroutine load_fixture(text, ios)
      character(len=:), allocatable, intent(out) :: text
      integer, intent(out) :: ios
      character(len=*), parameter :: file = 'test/fixtures/check-copy-bytes.txt'
      !> chunk is a read window. Every returned byte is kept in text.
      character(kind=c_char) :: path(len(file) + 1), chunk(256)
      character(len=:), allocatable :: grown
      integer(c_int) :: fd, closed
      integer(c_long) :: got
      integer :: i, n, stat
      do i = 1, len(file)
         path(i) = file(i:i)
      end do
      path(len(file) + 1) = c_null_char
      fd = c_open(path, 0_c_int)
      if (fd < 0) then
         ios = 1
         return
      end if
      n = 0
      do
         got = c_read(fd, chunk, int(size(chunk), c_size_t))
         if (got < 0) then
            closed = c_close(fd)
            ios = 1
            return
         end if
         if (got == 0) exit
         allocate (character(len=n + int(got)) :: grown, stat=stat)
         if (stat /= 0) then
            closed = c_close(fd)
            local_stop = .true.
            ios = 1
            return
         end if
         if (n > 0) grown(1:n) = text(1:n)
         do i = 1, int(got)
            grown(n + i:n + i) = chunk(i)
         end do
         call move_alloc(grown, text)
         n = n + int(got)
      end do
      closed = c_close(fd)
      if (closed /= 0 .or. n < 1) then
         ios = 1
         return
      end if
      ios = 0
   end subroutine load_fixture

   subroutine emit_line(text)
      character(len=*), intent(in) :: text
      call emit_span(text, len(text))
      call emit_nl()
   end subroutine emit_line

   subroutine emit_span(text, n)
      character(len=*), intent(in) :: text
      integer, intent(in) :: n
      !> raw is a write window. Every byte of text is written.
      character(kind=c_char) :: raw(128)
      integer :: pos, take, i
      integer(c_long) :: wrote
      if (n < 0 .or. n > len(text)) call fail_loud('status span is outside the text')
      pos = 1
      do while (pos <= n)
         take = min(128, n - pos + 1)
         do i = 1, take
            raw(i) = text(pos + i - 1:pos + i - 1)
         end do
         wrote = c_write(1_c_int, raw, int(take, c_size_t))
         if (wrote /= int(take, c_long)) call c_exit(1_c_int)
         pos = pos + take
      end do
   end subroutine emit_span

   subroutine emit_nl()
      character(kind=c_char) :: raw(1)
      integer(c_long) :: wrote
      raw(1) = achar(10)
      wrote = c_write(1_c_int, raw, 1_c_size_t)
      if (wrote /= 1_c_long) call c_exit(1_c_int)
   end subroutine emit_nl

   subroutine emit_status(err)
      integer, intent(in) :: err
      character(len=*), parameter :: head = 'scenario library=1 status='
      !> The prefix is 26 characters, the sign is one, and a default integer has ten digits.
      !> 26 + 1 + 10 is 37, and 48 holds that text.
      character(len=48) :: text
      character(len=16) :: digits
      integer :: n, m, v, d
      text(1:len(head)) = head
      n = len(head)
      v = err
      if (v < 0) then
         if (n >= len(text)) call fail_loud('status text exceeded its buffer')
         n = n + 1
         text(n:n) = '-'
         v = -v
      end if
      m = 0
      if (v == 0) then
         m = 1
         digits(1:1) = '0'
      end if
      do while (v > 0)
         if (m >= len(digits)) call fail_loud('status digits exceeded the buffer')
         m = m + 1
         digits(m:m) = achar(ichar('0') + mod(v, 10))
         v = v/10
      end do
      do d = m, 1, -1
         if (n >= len(text)) call fail_loud('status text exceeded its buffer')
         n = n + 1
         text(n:n) = digits(d:d)
      end do
      call emit_span(text, n)
      call emit_nl()
   end subroutine emit_status

   subroutine fail_loud(text)
      character(len=*), intent(in) :: text
      call emit_line(text)
      call c_exit(1_c_int)
   end subroutine fail_loud

   subroutine command_text(k, text, stat)
      integer, intent(in) :: k
      character(len=:), allocatable, intent(out) :: text
      integer, intent(out) :: stat
      integer :: n, argstat
      n = 0
      call get_command_argument(k, length=n, status=argstat)
      if (argstat > 0) n = 0
      if (n < 0) n = 0
      allocate (character(len=n) :: text, stat=stat)
      if (stat /= 0 .or. n < 1) return
      call get_command_argument(k, text, status=argstat)
      if (argstat /= 0) call fail_loud('command argument does not fit')
   end subroutine command_text

   subroutine blank_why(why)
      character(len=:), allocatable, intent(out) :: why
      integer :: stat
      allocate (character(len=0) :: why, stat=stat)
      if (stat /= 0) local_stop = .true.
   end subroutine blank_why

   subroutine frame_words(words, bytes, err)
      integer(int64), intent(in) :: words(:)
      integer(int8), allocatable, intent(out) :: bytes(:)
      integer, intent(out) :: err
      integer :: i, n, stat
      n = size(words)
      allocate (bytes(0:(n + 1)*8 - 1), stat=stat)
      if (stat /= 0) then
         local_stop = .true.
         err = CAPNP_OK
         return
      end if
      err = CAPNP_OK
      bytes = 0_int8
      call cp_put_i32(bytes, 0_int64, 0_int32)
      call cp_put_i32(bytes, 4_int64, int(n, int32))
      do i = 1, n
         call cp_put_i64(bytes, int(i, int64)*8_int64, words(i))
      end do
   end subroutine frame_words

   logical function same_bytes(a, b)
      integer(int8), intent(in) :: a(:), b(:)
      same_bytes = size(a) == size(b)
      if (same_bytes .and. size(a) > 0) same_bytes = all(a == b)
   end function same_bytes

end program alloc_scenarios

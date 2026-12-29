!> Allocation-failure rows for the new status returns.
!> One row covers the default builder's arena allocation.
!> That builder keeps its 2 segment slots inline, so the table is not a heap allocation.
!> One row covers growth of the heap segment table on a 1 word fixed builder.
!> One row covers an empty byte decode.
!> One row covers an empty view decode.
!> One row covers the empty string in a text read.
!> One row covers that empty string on a null pointer.
!> One row covers the digits in a failure sentence.
!> One row covers an out-of-bounds struct and the bounds paragraph.
!> One row covers the two counts of an overrun composite list.
!> One row covers a traversal-limit sentence.
!> One row covers the empty capability table in a copy.
!> One row covers growth of that table by one index.
program alloc_status
   use, intrinsic :: iso_fortran_env, only: int8, int32, int64
   use, intrinsic :: iso_c_binding, only: c_int, c_char, c_ptr, c_loc, c_size_t, c_long
   use capnp
   implicit none
   character(len=:), allocatable :: exe, dir
   !> Longest name is 12 characters and each count is at most 10 digits, so this line stays under 80.
   character(len=512) :: line
   character(len=32) :: rows(12), row, arg
   !> Proved counts in row order. A short count means that branch was not reached.
   integer, parameter :: want(12) = [1, 2, 1, 1, 2, 1, 9, 8, 10, 6, 2, 1]
   integer :: n, i, rc, indices, proved, crashes, stat
   integer :: total_crashes

   call get_command_argument(1, length=n, status=stat)
   if (stat == 0 .and. n > 0) then
      if (n > len(arg)) call fail_fit('command argument does not fit')
      call get_command_argument(1, arg, status=stat)
      if (stat /= 0) call fail_fit('command argument does not fit')
      if (arg(1:n) == 'child') then
         call get_command_argument(2, length=n, status=stat)
         if (stat /= 0 .or. n < 1 .or. n > len(row)) call fail_fit('row argument does not fit')
         call get_command_argument(2, row, status=stat)
         if (stat /= 0) call fail_fit('row argument does not fit')
         call child(row(1:n))
         stop
      end if
   end if
   call command_value(0, exe)
   call make_hook(dir, rc)
   if (rc /= 0) error stop 1
   rows(1) = 'builder-segs'
   rows(2) = 'segment-grow'
   rows(3) = 'bytes-empty'
   rows(4) = 'view-empty'
   rows(5) = 'text-empty'
   rows(6) = 'text-null'
   rows(7) = 'why-digits'
   rows(8) = 'why-struct'
   rows(9) = 'why-over'
   rows(10) = 'why-trav'
   rows(11) = 'copy-empty'
   rows(12) = 'append-cap'
   total_crashes = 0
   do i = 1, size(rows)
      row = rows(i)
      n = len_trim(row)
      call walk(exe, dir, row(1:n), indices, proved, crashes)
      write (line, '(a,a,a,i0,a,i0,a,i0)') 'alloc row=', row(1:n), &
         ' indices=', indices, ' proved=', proved, ' crashes=', crashes
      write (*, '(a)') trim(line)
      total_crashes = total_crashes + crashes
      if (proved /= want(i)) total_crashes = total_crashes + 1
   end do
   if (total_crashes /= 0) error stop 1
   write (*, '(a)') 'ALLOC_STATUS_OK'

contains

   subroutine child(row)
      character(len=*), intent(in) :: row
      type(capnp_message_t) :: msg
      type(capnp_message_t), target :: src, dst
      type(capnp_builder_options_t) :: opt
      type(capnp_ptr_t) :: root, got, cap
      integer(int8), allocatable, target :: bytes(:)
      character(len=:), allocatable :: text
      integer(int64), allocatable :: caps(:)
      integer :: err, seg, i, stat
      integer(int64) :: off
      err = -1
      select case (row)
      case ('builder-segs')
         call raise_arm()
         call capnp_message_init_builder(msg, err)
         call capnp_message_free(msg)
      case ('segment-grow')
         opt%first_segment_words = 1_int64
         opt%allocation_strategy = CAPNP_ALLOC_FIXED_SIZE
         call capnp_message_init_builder(msg, err, options=opt)
         if (err == CAPNP_OK) then
            do i = 1, 3
               call capnp_arena_alloc(msg, 1_int64, seg, off, err)
               if (err /= CAPNP_OK) exit
            end do
         end if
         if (err == CAPNP_OK) then
            call raise_arm()
            call capnp_arena_alloc(msg, 1_int64, seg, off, err)
         end if
         call capnp_message_free(msg)
      case ('bytes-empty')
         allocate (bytes(1:0), stat=stat)
         if (stat == 0) then
            call raise_arm()
            call capnp_deserialize_bytes(bytes, msg, err)
            call capnp_message_free(msg)
         end if
      case ('view-empty')
         allocate (bytes(1:0), stat=stat)
         if (stat == 0) then
            call raise_arm()
            call capnp_deserialize_view(bytes, msg, err)
            call capnp_message_free(msg)
         end if
      case ('text-empty')
         call capnp_message_init_builder(msg, err)
         if (err == CAPNP_OK) root = capnp_new_struct(msg, 0, 1, err)
         if (err == CAPNP_OK) call capnp_set_text(root, 0, 'hi', err)
         if (err == CAPNP_OK) then
            call raise_arm()
            call capnp_get_text(root, 0, text, err)
         end if
         call capnp_message_free(msg)
      case ('text-null')
         call capnp_message_init_builder(msg, err)
         if (err == CAPNP_OK) root = capnp_new_struct(msg, 0, 1, err)
         if (err == CAPNP_OK) then
            call raise_arm()
            call capnp_get_text(root, 0, text, err)
         end if
         call capnp_message_free(msg)
      case ('why-digits')
         call capnp_message_init_builder(msg, err)
         if (err == CAPNP_OK) root = capnp_new_struct(msg, 0, 1, err)
         if (err == CAPNP_OK) call capnp_set_text(root, 0, 'hi', err)
         if (err == CAPNP_OK) then
            call raise_arm()
            got = capnp_getp_struct_why(root, 0, err, text)
            if (got%kind /= CAPNP_PK_NULL) error stop 1
         end if
         call capnp_message_free(msg)
      case ('why-struct')
         call frame_words([wp_make_struct(0_int32, 1_int32, 0_int32)], bytes)
         call capnp_deserialize_bytes(bytes, msg, err)
         if (err /= CAPNP_OK) error stop 1
         call raise_arm()
         got = capnp_root_why(msg, err, text)
         call keep_status(err, got, text, CAPNP_ERR_BOUNDS, &
            'out-of-bounds struct pointer. This usually indicates')
         call capnp_message_free(msg)
      case ('why-over')
         call frame_words([wp_make_list(0_int32, CAPNP_SZ_COMPOSITE, 1_int64), &
                           wp_make_struct(536870911_int32, 1_int32, 0_int32), &
                           0_int64], bytes)
         call capnp_deserialize_bytes(bytes, msg, err)
         if (err /= CAPNP_OK) error stop 1
         call raise_arm()
         got = capnp_root_list_why(msg, -1, err, text)
         call keep_status(err, got, text, CAPNP_ERR_BOUNDS, '536870911 <= 1')
         call capnp_message_free(msg)
      case ('why-trav')
         call frame_words([3444563771393_int64, 0_int64], bytes)
         call capnp_deserialize_bytes(bytes, msg, err, depth_limit=8, &
                                      traversal_words=1_int64)
         if (err /= CAPNP_OK) error stop 1
         call raise_arm()
         got = capnp_root_why(msg, err, text)
         call keep_status(err, got, text, CAPNP_ERR_TRAVERSAL, &
            'Exceeded message traversal limit.')
         call capnp_message_free(msg)
      case ('copy-empty')
         call cap_ends(src, dst, cap, err)
         if (err == CAPNP_OK) then
            call raise_arm()
            got = capnp_copy(dst, cap, err, caps=caps)
         end if
         if (err == CAPNP_OK) call keep_cap(caps)
         call capnp_message_free(dst)
         call capnp_message_free(src)
      case ('append-cap')
         call cap_ends(src, dst, cap, err)
         if (err == CAPNP_OK) then
            allocate (caps(0), stat=stat)
            if (stat /= 0) error stop 1
            call raise_arm()
            got = capnp_copy(dst, cap, err, caps=caps)
         end if
         if (err == CAPNP_OK) call keep_cap(caps)
         call capnp_message_free(dst)
         call capnp_message_free(src)
      end select
      call say_err(err)
   end subroutine child

   !> The child status line is one unbuffered write.
   subroutine say_err(err)
      integer, intent(in) :: err
      interface
         function c_write(fd, buf, count) bind(c, name="write") result(got)
            import :: c_int, c_ptr, c_size_t, c_long
            integer(c_int), value :: fd
            type(c_ptr), value :: buf
            integer(c_size_t), value :: count
            integer(c_long) :: got
         end function c_write
      end interface
      integer(int8), target :: buf(32)
      integer(int8) :: digits(10)
      integer(c_long) :: got
      integer :: n, v, m, i
      buf(1) = int(iachar('c'), int8)
      buf(2) = int(iachar('h'), int8)
      buf(3) = int(iachar('i'), int8)
      buf(4) = int(iachar('l'), int8)
      buf(5) = int(iachar('d'), int8)
      buf(6) = int(iachar(' '), int8)
      buf(7) = int(iachar('e'), int8)
      buf(8) = int(iachar('r'), int8)
      buf(9) = int(iachar('r'), int8)
      buf(10) = int(iachar('='), int8)
      n = 10
      v = err
      if (v < 0) then
         n = n + 1
         buf(n) = int(iachar('-'), int8)
         v = -v
      end if
      m = 0
      do
         m = m + 1
         digits(m) = int(iachar('0') + mod(v, 10), int8)
         v = v / 10
         if (v == 0) exit
      end do
      do i = m, 1, -1
         n = n + 1
         buf(n) = digits(i)
      end do
      n = n + 1
      buf(n) = 10_int8
      got = c_write(1_c_int, c_loc(buf), int(n, c_size_t))
      if (got < 0) continue
   end subroutine say_err

   subroutine cap_ends(src, dst, cap, err)
      type(capnp_message_t), intent(inout), target :: src, dst
      type(capnp_ptr_t), intent(out) :: cap
      integer, intent(out) :: err
      call capnp_message_init_builder(src, err)
      if (err /= CAPNP_OK) return
      call capnp_message_init_builder(dst, err)
      if (err /= CAPNP_OK) return
      cap = capnp_ptr_t()
      cap%msg => src
      cap%live_gen = src%live_gen
      cap%kind = CAPNP_PK_CAP
      cap%capidx = 0_int64
   end subroutine cap_ends

   subroutine keep_cap(caps)
      integer(int64), allocatable, intent(in) :: caps(:)
      if (.not. allocated(caps) .or. size(caps) /= 1) error stop 1
      if (caps(1) /= 0_int64) error stop 1
   end subroutine keep_cap

   subroutine keep_status(err, ptr, text, semantic, mark)
      integer, intent(in) :: err, semantic
      type(capnp_ptr_t), intent(in) :: ptr
      character(len=:), allocatable, intent(in) :: text
      character(len=*), intent(in) :: mark
      if (ptr%kind /= CAPNP_PK_NULL) error stop 1
      if (err == CAPNP_ERR_ALLOC) return
      if (err /= semantic .or. .not. allocated(text) .or. index(text, mark) == 0) then
         write (*, '(a)') 'failure sentence missed its site'
         if (allocated(text)) write (*, '(a)') text
         error stop 1
      end if
   end subroutine keep_status

   subroutine frame_words(words, bytes)
      integer(int64), intent(in) :: words(:)
      integer(int8), allocatable, intent(out) :: bytes(:)
      integer :: i, n, stat
      n = size(words)
      allocate (bytes(0:(n + 1)*8 - 1), stat=stat)
      if (stat /= 0) error stop 1
      bytes = 0_int8
      call put_i32(bytes, 0_int64, 0_int32)
      call put_i32(bytes, 4_int64, int(n, int32))
      do i = 1, n
         call put_i64(bytes, int(i, int64)*8_int64, words(i))
      end do
   end subroutine frame_words

   subroutine put_i32(bytes, off, value)
      integer(int8), intent(inout) :: bytes(0:)
      integer(int64), intent(in) :: off
      integer(int32), intent(in) :: value
      ! SIZE, not a 0-based section mold. LFortran sizes that mold one short.
      bytes(off:off + 3) = transfer(value, 0_int8, 4)
   end subroutine put_i32

   subroutine put_i64(bytes, off, value)
      integer(int8), intent(inout) :: bytes(0:)
      integer(int64), intent(in) :: off, value
      bytes(off:off + 7) = transfer(value, 0_int8, 8)
   end subroutine put_i64

   subroutine walk(exe, dir, row, indices, proved, crashes)
      character(len=*), intent(in) :: exe, dir, row
      integer, intent(out) :: indices, proved, crashes
      integer :: i, rc, seen, hit, err
      logical :: runtime, failed
      indices = 0
      proved = 0
      crashes = 0
      call run_child(exe, dir, row, 0, rc, seen, hit, err, runtime, failed)
      if (failed .or. rc /= 0 .or. seen < 1) then
         write (*, '(a)') 'allocation count did not start'
         crashes = crashes + 1
         return
      end if
      indices = seen
      do i = 1, seen
         call run_child(exe, dir, row, i, rc, seen, hit, err, runtime, failed)
         if (failed) then
            crashes = crashes + 1
         else if (hit == 1 .and. err == CAPNP_ERR_ALLOC) then
            proved = proved + 1
         else if (runtime) then
            cycle
         else if (rc /= 0) then
            crashes = crashes + 1
         end if
      end do
   end subroutine walk

   subroutine run_child(exe, dir, row, slot, rc, seen, hit, err, runtime, failed)
      character(len=*), intent(in) :: exe, dir, row
      integer, intent(in) :: slot
      integer, intent(out) :: rc, seen, hit, err
      logical, intent(out) :: runtime, failed
      character(len=:), allocatable :: cmd, log, out, idx, flag, text
      integer :: ios, cmdstat
      idx = whole(slot)
      log = dir//'/log-'//idx//'.txt'
      out = dir//'/out-'//idx//'.txt'
      flag = dir//'/armed-'//idx
      cmd = 'rm -f "'//flag//'" "'//log//'" "'//out//'"'
      call execute_command_line(cmd, exitstat=ios, cmdstat=cmdstat)
      if (ios /= 0 .or. cmdstat /= 0) call fail_fit('arm file was not removed')
      cmd = 'FAIL_INDEX='//idx//' ALLOC_LOG='//log//' ALLOC_FLAG='//flag// &
         ' LD_PRELOAD="'//dir//'/hook.so" "'//exe//'" child '//row//' >"'//out//'" 2>&1'
      call execute_command_line(cmd, exitstat=rc, cmdstat=cmdstat)
      seen = -1
      hit = 0
      err = -1
      runtime = .false.
      failed = .false.
      !> A compiler runtime that aborts on its own temporary skips the
      !> destructor, so the log is absent. That is the runtime's allocation,
      !> the same as a message the child prints and then returns from.
      call slurp(out, text, ios)
      if (ios /= 0 .or. .not. allocated(text) .or. len(text) < 1) then
         write (*, '(a)') 'child output is missing'
         if (rc == 0) rc = 1
      else
         if (index(text, 'Memory allocation failed') > 0) runtime = .true.
         if (index(text, 'Allocating cleared memory') > 0) runtime = .true.
         if (index(text, 'could not allocate memory') > 0) runtime = .true.
         if (index(text, 'out of memory') > 0) runtime = .true.
         if (index(text, 'allocation of') > 0 .and. index(text, 'failed') > 0) runtime = .true.
         ios = index(text, 'child err=')
         if (ios > 0) read (text(ios + 10:), *, iostat=ios) err
      end if
      !> The child aborts when this log cannot be written.
      !> A missing or short log still counts as a crash, unless the output
      !> already shows the compiler runtime failed its own temporary.
      call slurp(log, text, ios)
      if (ios /= 0 .or. .not. allocated(text) .or. len(text) < 1) then
         if (.not. runtime) then
            write (*, '(a)') 'allocation log is missing or short'
            failed = .true.
         end if
      else
         read (text, *, iostat=ios) seen, hit
         if (ios /= 0) then
            write (*, '(a)') 'allocation log is missing or short'
            seen = -1
            failed = .true.
         end if
      end if
   end subroutine run_child

   subroutine make_hook(dir, rc)
      character(len=:), allocatable, intent(out) :: dir
      integer, intent(out) :: rc
      character(len=:), allocatable :: note, path, cmd
      integer :: u, ios, attempt, stamp(8), ticket
      real :: draw
      rc = 1
      ios = 1
      do attempt = 1, 32
         call date_and_time(values=stamp)
         call random_number(draw)
         ticket = int(draw*1000000000.0)
         if (ticket < 0) ticket = -ticket
         note = 'alloc-status-'//whole(stamp(7))//'-'//whole(stamp(8))//'-'// &
            whole(ticket)//'-'//whole(attempt)//'.txt'
         open (newunit=u, file=note, status='new', action='write', iostat=ios)
         if (ios == 0) exit
      end do
      if (ios /= 0) then
         write (*, '(a)') 'hook note file was not created'
         return
      end if
      close (u)
      cmd = 'd=$(mktemp -d) && printf %s "$d" > "'//note//'"'
      call execute_command_line(cmd, exitstat=rc, cmdstat=ios)
      if (rc /= 0) then
         write (*, '(a)') 'hook directory was not created'
         open (newunit=u, file=note, status='old', iostat=ios)
         if (ios == 0) close (u, status='delete')
         return
      end if
      call slurp(note, dir, ios)
      open (newunit=u, file=note, status='old', iostat=ios)
      if (ios == 0) close (u, status='delete')
      if (.not. allocated(dir) .or. len(dir) < 1) then
         write (*, '(a)') 'hook directory text is empty'
         rc = 1
         return
      end if
      path = dir//'/hook.c'
      open (newunit=u, file=path, status='replace', iostat=ios)
      if (ios /= 0) then
         write (*, '(a)') 'hook source did not open'
         rc = 1
         return
      end if
      call put(u, '#define _GNU_SOURCE')
      call put(u, '#include <dlfcn.h>')
      call put(u, '#include <stdio.h>')
      call put(u, '#include <errno.h>')
      call put(u, '#include <stdlib.h>')
      call put(u, '#include <string.h>')
      call put(u, '#include <unistd.h>')
      call put(u, '#include <stdint.h>')
      call put(u, '#include <fcntl.h>')
      call put(u, '#include <elf.h>')
      call put(u, '#include <execinfo.h>')
      call put(u, 'static void *(*real_malloc)(size_t);')
      call put(u, 'static void *(*real_calloc)(size_t, size_t);')
      call put(u, 'static void *(*real_realloc)(void *, size_t);')
      call put(u, 'static int seen, hit, fail_at, loading, loaded, flag_ready, classifying;')
      call put(u, 'static char *flag;')
      !> The flag path and mallocs made while dlsym resolves share this arena.
      !> A request past that size aborts.
      call put(u, '/* Flag path and dlsym mallocs share 65536 bytes. A larger request aborts. */')
      call put(u, 'static char bump[65536];')
      call put(u, 'static int bump_at;')
      call put(u, 'static void __attribute__((noreturn)) boom(const char *msg) {')
      call put(u, '  size_t n = strlen(msg);')
      call put(u, '  if (write(2, msg, n) < 0) { }')
      call put(u, '  abort();')
      call put(u, '}')
      call put(u, 'static void *fallback(size_t n) {')
      call put(u, '  void *p; size_t a = ((size_t)bump_at + 15u) & ~(size_t)15u;')
      call put(u, '  if (n > 65536u || a > 65536u || n > 65536u - a)')
      call put(u, '    boom("hook bump arena exhausted\n");')
      call put(u, '  p = bump + a; bump_at = (int)(a + n); return p;')
      call put(u, '}')
      call put(u, 'static void resolve(void) {')
      call put(u, '  const char *e;')
      call put(u, '  if (real_malloc) return;')
      call put(u, '  loading = 1;')
      call put(u, '  real_malloc = dlsym(RTLD_NEXT, "malloc");')
      call put(u, '  real_calloc = dlsym(RTLD_NEXT, "calloc");')
      call put(u, '  real_realloc = dlsym(RTLD_NEXT, "realloc");')
      call put(u, '  if (!real_malloc || !real_calloc || !real_realloc)')
      call put(u, '    boom("hook did not find malloc\n");')
      call put(u, '  e = getenv("FAIL_INDEX");')
      call put(u, '  fail_at = e ? atoi(e) : 0;')
      call put(u, '  e = getenv("ALLOC_FLAG");')
      call put(u, '  if (e) {')
      call put(u, '    size_t n = strlen(e) + 1u;')
      call put(u, '    flag = fallback(n);')
      call put(u, '    memcpy(flag, e, n);')
      call put(u, '    flag_ready = 1;')
      call put(u, '  }')
      call put(u, '  loading = 0;')
      call put(u, '  loaded = 1;')
      call put(u, '}')
      call put(u, 'static int armed(void) {')
      call put(u, '  if (!loaded) resolve();')
      call put(u, '  if (!flag_ready) return 0;')
      call put(u, '  return access(flag, 0) == 0;')
      call put(u, '}')
      !> gcov is linked into a coverage build. Its local symbols are not
      !> exported, so the hook reads the executable symbol table.
      !> The range table is sized from that symbol count.
      !> The executable is read at its file size.
      !> A failed open, size, read, or table allocation aborts the child.
      !> The backtrace buffer doubles until the stored count is below its length.
      call put(u, 'static int ranges_ready, nranges, ncap;')
      call put(u, 'static uintptr_t *range_lo, *range_hi;')
      call put(u, 'static void add_range(uintptr_t lo, uintptr_t hi) {')
      call put(u, '  /* st_size is nonzero and keep_range rejects a wrapping sum, so hi > lo. */')
      call put(u, '  if (hi <= lo) boom("hook gcov range overflowed\n");')
      call put(u, '  /* The first pass counted every symbol this pass stores. */')
      call put(u, '  if (nranges >= ncap) boom("hook gcov range table is short\n");')
      call put(u, '  range_lo[nranges] = lo;')
      call put(u, '  range_hi[nranges] = hi;')
      call put(u, '  nranges++;')
      call put(u, '}')
      call put(u, 'static int gcov_name(const char *strtab, size_t slen, uint32_t nameoff) {')
      call put(u, '  size_t off, i;')
      call put(u, '  if (nameoff == 0) return 0;')
      call put(u, '  off = (size_t)nameoff;')
      call put(u, '  if (off >= slen) boom("hook symbol name is outside the string table\n");')
      call put(u, '  for (i = off; i < slen; i++) if (strtab[i] == 0) break;')
      call put(u, '  if (i >= slen) boom("hook symbol name is not terminated\n");')
      call put(u, '  return strstr(strtab + off, "gcov") != 0;')
      call put(u, '}')
      call put(u, 'static void keep_range(Elf64_Sym *sym) {')
      call put(u, '  uintptr_t lo = (uintptr_t)sym->st_value;')
      call put(u, '  if (lo > UINTPTR_MAX - (uintptr_t)sym->st_size)')
      call put(u, '    boom("hook gcov range overflowed\n");')
      call put(u, '  add_range(lo, lo + (uintptr_t)sym->st_size);')
      call put(u, '}')
      call put(u, 'static int image_has_init(const unsigned char *buf, size_t n) {')
      !> The gcov init name is 11 bytes. The scan stops at the image length.
      call put(u, '  /* The gcov init name is 11 bytes. The scan stops at the image length. */')
      call put(u, '  unsigned char mark[11];')
      call put(u, '  size_t i, k;')
      call put(u, '  mark[0] = 95; mark[1] = 95; mark[2] = 103; mark[3] = 99;')
      call put(u, '  mark[4] = 111; mark[5] = 118; mark[6] = 95; mark[7] = 105;')
      call put(u, '  mark[8] = 110; mark[9] = 105; mark[10] = 116;')
      call put(u, '  if (n < 11) return 0;')
      call put(u, '  for (i = 0; i + 11 <= n; i++) {')
      call put(u, '    for (k = 0; k < 11; k++) if (buf[i + k] != mark[k]) break;')
      call put(u, '    if (k == 11) return 1;')
      call put(u, '  }')
      call put(u, '  return 0;')
      call put(u, '}')
      call put(u, 'static void scan_syms(unsigned char *buf, size_t nbytes,')
      call put(u, '    Elf64_Shdr *sh, int shnum, int store) {')
      call put(u, '  int i, count, ntabs;')
      call put(u, '  size_t j, nsym;')
      call put(u, '  Elf64_Sym *sym;')
      call put(u, '  const char *strtab;')
      call put(u, '  size_t slen, off;')
      call put(u, '  count = 0;')
      call put(u, '  ntabs = 0;')
      call put(u, '  for (i = 0; i < shnum; i++) {')
      call put(u, '    if (sh[i].sh_type != SHT_SYMTAB) continue;')
      call put(u, '    ntabs++;')
      call put(u, '    if (sh[i].sh_link >= (uint32_t)shnum)')
      call put(u, '      boom("hook symbol table link is outside the file\n");')
      call put(u, '    if (sh[i].sh_entsize != sizeof(Elf64_Sym))')
      call put(u, '      boom("hook symbol entry size is unexpected\n");')
      call put(u, '    off = (size_t)sh[i].sh_offset;')
      call put(u, '    slen = (size_t)sh[i].sh_size;')
      call put(u, '    if (off > nbytes || slen > nbytes - off)')
      call put(u, '      boom("hook symbol table is outside the file\n");')
      call put(u, '    if (slen == 0) boom("hook symbol table is empty\n");')
      call put(u, '    if (slen % sizeof(Elf64_Sym) != 0)')
      call put(u, '      boom("hook symbol table size is not a whole number of symbols\n");')
      !> The symbol count is the table size, and that size is already inside the file.
      call put(u, '    /* The symbol count is this table size, already bounded by the file. */')
      call put(u, '    sym = (Elf64_Sym *)(buf + off);')
      call put(u, '    nsym = slen / sizeof(Elf64_Sym);')
      call put(u, '    off = (size_t)sh[sh[i].sh_link].sh_offset;')
      call put(u, '    slen = (size_t)sh[sh[i].sh_link].sh_size;')
      call put(u, '    if (off > nbytes || slen > nbytes - off)')
      call put(u, '      boom("hook string table is outside the file\n");')
      call put(u, '    strtab = (const char *)(buf + off);')
      call put(u, '    for (j = 0; j < nsym; j++) {')
      call put(u, '      if ((sym[j].st_info & 0xf) != STT_FUNC || sym[j].st_size == 0) continue;')
      call put(u, '      if (!gcov_name(strtab, slen, sym[j].st_name)) continue;')
      call put(u, '      if (store) keep_range(&sym[j]);')
      call put(u, '      else count++;')
      call put(u, '    }')
      call put(u, '  }')
      call put(u, '  if (!store) {')
      call put(u, '    if (ntabs == 0) boom("hook executable has no symbol table\n");')
      call put(u, '    ncap = count;')
      !> A coverage image contains the gcov init symbol. A plain image does not.
      !> No range on a coverage image aborts. A plain image returns with an empty table.
      call put(u, '    /* A coverage image holds the gcov init symbol and aborts. A plain image returns. */')
      call put(u, '    if (count == 0) {')
      call put(u, '      if (image_has_init(buf, nbytes))')
      call put(u, '        boom("hook coverage build had no gcov range\n");')
      call put(u, '      return;')
      call put(u, '    }')
      call put(u, '    range_lo = real_malloc((size_t)count * sizeof(uintptr_t));')
      call put(u, '    range_hi = real_malloc((size_t)count * sizeof(uintptr_t));')
      call put(u, '    if (!range_lo || !range_hi)')
      call put(u, '      boom("hook gcov range table allocation failed\n");')
      call put(u, '  } else if (nranges != ncap) {')
      call put(u, '    boom("hook gcov range table is short\n");')
      call put(u, '  }')
      call put(u, '}')
      call put(u, 'static void learn_gcov(void) {')
      call put(u, '  int fd, shnum;')
      call put(u, '  off_t n, at;')
      call put(u, '  ssize_t got;')
      call put(u, '  unsigned char *buf;')
      call put(u, '  Elf64_Ehdr *eh;')
      call put(u, '  Elf64_Shdr *sh;')
      call put(u, '  size_t bytes, span;')
      call put(u, '  ranges_ready = 1;')
      call put(u, '  if (!real_malloc) boom("hook malloc is unresolved\n");')
      call put(u, '  fd = open("/proc/self/exe", O_RDONLY);')
      call put(u, '  if (fd < 0) boom("hook executable did not open\n");')
      call put(u, '  n = lseek(fd, 0, SEEK_END);')
      call put(u, '  if (n == (off_t)-1) { close(fd); boom("hook executable size was not read\n"); }')
      call put(u, '  if (n < (off_t)sizeof(Elf64_Ehdr)) {')
      call put(u, '    close(fd);')
      call put(u, '    boom("hook executable is too small\n");')
      call put(u, '  }')
      call put(u, '  if (lseek(fd, 0, SEEK_SET) != 0) {')
      call put(u, '    close(fd);')
      call put(u, '    boom("hook executable rewind failed\n");')
      call put(u, '  }')
      call put(u, '  bytes = (size_t)n;')
      call put(u, '  buf = real_malloc(bytes);')
      call put(u, '  if (!buf) { close(fd); boom("hook executable image allocation failed\n"); }')
      call put(u, '  at = 0;')
      call put(u, '  while (at < n) {')
      call put(u, '    got = read(fd, buf + (size_t)at, (size_t)(n - at));')
      call put(u, '    if (got < 0 && errno == EINTR) continue;')
      call put(u, '    if (got <= 0) { close(fd); boom("hook executable read was short\n"); }')
      call put(u, '    at += got;')
      call put(u, '  }')
      call put(u, '  close(fd);')
      call put(u, '  eh = (Elf64_Ehdr *)buf;')
      call put(u, '  if (eh->e_ident[0] != 0x7f || eh->e_ident[1] != 69)')
      call put(u, '    boom("hook executable is not ELF64\n");')
      call put(u, '  if (eh->e_ident[2] != 76 || eh->e_ident[3] != 70)')
      call put(u, '    boom("hook executable is not ELF64\n");')
      call put(u, '  if (eh->e_ident[4] != 2 || eh->e_ident[5] != 1)')
      call put(u, '    boom("hook executable is not ELF64\n");')
      call put(u, '  if (eh->e_machine != EM_X86_64)')
      call put(u, '    boom("hook executable is not ELF64\n");')
      call put(u, '  if (eh->e_shoff == 0)')
      call put(u, '    boom("hook executable has no section headers\n");')
      call put(u, '  if (eh->e_shentsize != sizeof(Elf64_Shdr))')
      call put(u, '    boom("hook section header size is unexpected\n");')
      call put(u, '  if ((size_t)eh->e_shoff > bytes ||')
      call put(u, '      sizeof(Elf64_Shdr) > bytes - (size_t)eh->e_shoff)')
      call put(u, '    boom("hook section headers are outside the file\n");')
      call put(u, '  sh = (Elf64_Shdr *)(buf + eh->e_shoff);')
      call put(u, '  if (eh->e_shnum == 0) {')
      !> shnum is a signed int. A count of 0 or past that aborts. The span check bounds the file.
      call put(u, '    /* shnum is a signed int. A count of 0 or past that aborts. */')
      call put(u, '    if (sh[0].sh_size == 0 || sh[0].sh_size > 2147483647u)')
      call put(u, '      boom("hook section count does not fit\n");')
      call put(u, '    shnum = (int)sh[0].sh_size;')
      call put(u, '  } else {')
      call put(u, '    shnum = (int)eh->e_shnum;')
      call put(u, '  }')
      call put(u, '  span = (size_t)shnum * sizeof(Elf64_Shdr);')
      call put(u, '  if ((size_t)eh->e_shoff > bytes || span > bytes - (size_t)eh->e_shoff)')
      call put(u, '    boom("hook section headers are outside the file\n");')
      call put(u, '  scan_syms(buf, bytes, sh, shnum, 0);')
      call put(u, '  scan_syms(buf, bytes, sh, shnum, 1);')
      call put(u, '  free(buf);')
      call put(u, '}')
      call put(u, 'static int addr_gcov(void *ra) {')
      call put(u, '  Dl_info info;')
      call put(u, '  uintptr_t off;')
      call put(u, '  int i;')
      call put(u, '  const char *s;')
      call put(u, '  if (!ra || !dladdr(ra, &info)) return 0;')
      call put(u, '  s = info.dli_sname;')
      call put(u, '  if (s && strstr(s, "gcov")) return 1;')
      call put(u, '  s = info.dli_fname;')
      call put(u, '  if (s && strstr(s, "libgcov")) return 1;')
      call put(u, '  if (!info.dli_fbase) return 0;')
      call put(u, '  off = (uintptr_t)ra - (uintptr_t)info.dli_fbase;')
      call put(u, '  for (i = 0; i < nranges; i++)')
      call put(u, '    if (off >= range_lo[i] && off < range_hi[i]) return 1;')
      call put(u, '  return 0;')
      call put(u, '}')
      call put(u, 'static int from_gcov(void *ra) {')
      !> The first capture uses 64 frames. A full buffer doubles on the heap.
      call put(u, '  /* The first capture uses 64 frames. A full buffer doubles on the heap. */')
      call put(u, '  void *small[64];')
      call put(u, '  void *heap;')
      call put(u, '  void **frames;')
      call put(u, '  int cap, n, i, yes;')
      call put(u, '  classifying = 1;')
      call put(u, '  if (!ranges_ready) learn_gcov();')
      call put(u, '  yes = addr_gcov(ra);')
      call put(u, '  frames = small;')
      call put(u, '  heap = NULL;')
      call put(u, '  cap = 64;')
      call put(u, '  for (;;) {')
      call put(u, '    n = backtrace(frames, cap);')
      call put(u, '    if (n < cap) break;')
      !> Still full above 65536 frames means the capture did not fit, so abort.
      call put(u, '    /* Still full above 65536 frames means the capture did not fit, so abort. */')
      call put(u, '    if (cap > 65536) boom("hook backtrace did not fit\n");')
      call put(u, '    cap *= 2;')
      call put(u, '    if (heap) free(heap);')
      call put(u, '    heap = real_malloc((size_t)cap * sizeof(void *));')
      call put(u, '    if (!heap) boom("hook backtrace buffer allocation failed\n");')
      call put(u, '    frames = heap;')
      call put(u, '  }')
      call put(u, '  for (i = 0; i < n && !yes; i++)')
      call put(u, '    if (addr_gcov(frames[i])) yes = 1;')
      call put(u, '  if (heap) free(heap);')
      call put(u, '  classifying = 0;')
      call put(u, '  return yes;')
      call put(u, '}')
      call put(u, 'static void *take(void *ok, void *ra) {')
      call put(u, '  if (classifying) return ok;')
      call put(u, '  if (!armed()) return ok;')
      call put(u, '  if (from_gcov(ra)) return ok;')
      call put(u, '  seen++;')
      call put(u, '  if (fail_at > 0 && seen == fail_at) { hit = 1; errno = 12; return 0; }')
      call put(u, '  return ok;')
      call put(u, '}')
      call put(u, 'void *malloc(size_t n) {')
      call put(u, '  void *ra = __builtin_return_address(0);')
      call put(u, '  if (loading) return fallback(n);')
      call put(u, '  if (!real_malloc) resolve();')
      call put(u, '  return take(real_malloc(n), ra);')
      call put(u, '}')
      call put(u, 'void *calloc(size_t a, size_t b) {')
      call put(u, '  void *p; size_t n;')
      call put(u, '  if (loading) {')
      call put(u, '    if (a != 0 && b > ((size_t)-1) / a)')
      call put(u, '      boom("hook calloc size overflowed\n");')
      call put(u, '    n = a * b;')
      call put(u, '    p = fallback(n);')
      call put(u, '    if (p) memset(p, 0, n);')
      call put(u, '    return p;')
      call put(u, '  }')
      call put(u, '  if (!real_calloc) resolve();')
      call put(u, '  return take(real_calloc(a, b), __builtin_return_address(0));')
      call put(u, '}')
      call put(u, 'void *realloc(void *p, size_t n) {')
      call put(u, '  void *ra = __builtin_return_address(0);')
      call put(u, '  if (loading) return fallback(n);')
      call put(u, '  if (!real_realloc) resolve();')
      call put(u, '  return take(real_realloc(p, n), ra);')
      call put(u, '}')
      !> The log is written with unbuffered writes, so the write is not a counted allocation.
      call put(u, 'static int fmt_nonneg(char *p, int v) {')
      call put(u, '  char tmp[16];')
      call put(u, '  int n = 0, i;')
      call put(u, '  /* seen and hit start at 0 and only increase. */')
      call put(u, '  if (v < 0) boom("hook allocation count is negative\n");')
      call put(u, '  do {')
      call put(u, '    /* A C int is at most 10 digits, so n stays below 16. */')
      call put(u, '    if (n >= (int)sizeof tmp) boom("hook allocation log was short\n");')
      call put(u, '    tmp[n++] = (char)(''0'' + (v % 10));')
      call put(u, '    v /= 10;')
      call put(u, '  } while (v);')
      call put(u, '  for (i = 0; i < n; i++) p[i] = tmp[n - 1 - i];')
      call put(u, '  return n;')
      call put(u, '}')
      call put(u, 'static void dump(void) __attribute__((destructor));')
      call put(u, 'static void dump(void) {')
      call put(u, '  const char *path;')
      call put(u, '  char buf[40];')
      call put(u, '  int fd, n, off, got;')
      call put(u, '  /* Before the arm file exists the child has not counted. */')
      call put(u, '  if (!armed()) return;')
      call put(u, '  path = getenv("ALLOC_LOG");')
      call put(u, '  if (!path) boom("hook ALLOC_LOG is unset\n");')
      call put(u, '  fd = open(path, O_WRONLY | O_CREAT | O_TRUNC, 0644);')
      call put(u, '  if (fd < 0) boom("hook allocation log did not open\n");')
      call put(u, '  n = fmt_nonneg(buf, seen);')
      call put(u, '  /* The first count is at most 10 digits, so n + 3 stays under 40. */')
      call put(u, '  if (n + 3 >= (int)sizeof buf) boom("hook allocation log was short\n");')
      call put(u, '  buf[n++] = '' '';')
      call put(u, '  n += fmt_nonneg(buf + n, hit);')
      call put(u, '  /* Both counts, a space, and a newline are at most 22 bytes. */')
      call put(u, '  if (n + 1 >= (int)sizeof buf) boom("hook allocation log was short\n");')
      call put(u, '  buf[n++] = ''\n'';')
      call put(u, '  off = 0;')
      call put(u, '  while (off < n) {')
      call put(u, '    got = (int)write(fd, buf + off, (size_t)(n - off));')
      call put(u, '    if (got < 0 && errno == EINTR) continue;')
      call put(u, '    if (got <= 0) boom("hook allocation log was short\n");')
      call put(u, '    off += got;')
      call put(u, '  }')
      call put(u, '  if (close(fd) != 0) boom("hook allocation log did not close\n");')
      call put(u, '}')
      close (u)
      cmd = 'gcc -shared -fPIC -o "'//dir//'/hook.so" "'//dir//'/hook.c" -ldl'
      call execute_command_line(cmd, exitstat=rc, cmdstat=ios)
      if (rc /= 0) write (*, '(a)') 'hook shared library did not link'
   end subroutine make_hook

   subroutine raise_arm()
      !> A longer flag stops the process before the buffer is read.
      character(len=512) :: path
      integer :: n, u, ios
      call get_environment_variable('ALLOC_FLAG', length=n, status=ios)
      if (ios /= 0 .or. n < 1 .or. n > len(path)) call fail_fit('ALLOC_FLAG does not fit')
      call get_environment_variable('ALLOC_FLAG', path, status=ios)
      if (ios /= 0) call fail_fit('ALLOC_FLAG does not fit')
      open (newunit=u, file=path(1:n), status='replace', action='write', iostat=ios)
      if (ios /= 0) then
         write (*, '(a)') 'arm file did not open'
         error stop 9
      end if
      close (u)
   end subroutine raise_arm

   subroutine slurp(path, text, ios)
      character(len=*), intent(in) :: path
      character(len=:), allocatable, intent(out) :: text
      integer, intent(out) :: ios
      integer :: u, n, stat
      inquire (file=path, size=n, iostat=ios)
      if (ios /= 0 .or. n < 0) return
      allocate (character(len=n) :: text, stat=stat)
      if (stat /= 0) then
         ios = stat
         return
      end if
      if (n == 0) return
      open (newunit=u, file=path, access='stream', form='unformatted', status='old', iostat=ios)
      if (ios /= 0) return
      read (u, iostat=ios) text
      close (u)
   end subroutine slurp

   subroutine fail_fit(text)
      character(len=*), intent(in) :: text
      write (*, '(a)') text
      error stop 1
   end subroutine fail_fit

   subroutine command_value(k, text)
      integer, intent(in) :: k
      character(len=:), allocatable, intent(out) :: text
      integer :: n, stat
      call get_command_argument(k, length=n, status=stat)
      if (stat /= 0 .or. n < 1) call fail_fit('command argument does not fit')
      allocate (character(len=n) :: text, stat=stat)
      if (stat /= 0) call fail_fit('command text allocation failed')
      call get_command_argument(k, text, status=stat)
      if (stat /= 0) call fail_fit('command argument does not fit')
   end subroutine command_value

   function whole(v) result(text)
      integer, intent(in) :: v
      character(len=:), allocatable :: text
      character(len=16) :: buf
      integer :: n, stat
      write (buf, '(i0)') v
      n = len_trim(buf)
      !> A default integer needs at most eleven characters, so a full buffer means the text was cut.
      if (n < 1 .or. n >= len(buf)) call fail_fit('integer text exceeded its buffer')
      allocate (character(len=n) :: text, stat=stat)
      if (stat /= 0) call fail_fit('integer text allocation failed')
      text = buf(1:n)
   end function whole

   subroutine put(u, text)
      integer, intent(in) :: u
      character(len=*), intent(in) :: text
      write (u, '(a)') text
   end subroutine put

end program alloc_status

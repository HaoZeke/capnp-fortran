!> Assignment-failure probe, built and run by fpm.
!> The child is this program with the argument child. Without the
!> preload it stops with exit 2. The parent builds
!> probe/assign_fail_preload.c, requires that exit, and requires
!> ASSIGN_FAIL_OK when the preload is loaded.
!> Two unpooled blocks. The first capacity is raised to the size the
!> preload rejects, so the duplicate stops on that segment. The later
!> block must still be readable, and freeing the source must not
!> double-free it. dst is given its own byte first. A failed duplicate
!> leaves that byte in place. A preload that does not reject the
!> allocate replaces dst, and this probe stops with an error.
!> Exit 2 when the preload is not loaded. Exit 0 when the source
!> survives and dst is unchanged.
!> The walk child fails the n-th allocation made during one dst = src,
!> for n = 1, 2, ... until the assignment completes without a failure.
!> dst must end equal to its old value or to src, and src must stay
!> intact. flang copies src into a temporary before the call and
!> aborts at this file's line when that copy fails. LFortran 0.71
!> allocates descriptors on entry and does not check them. Those two
!> deaths are the only accepted walk crashes. Both come before the
!> library allocates, so no crash is accepted once a walk child returns.
program assign_fail
   implicit none
   character(len=:), allocatable :: arg
   integer :: n, stat

   if (command_argument_count() >= 1) then
      call get_command_argument(1, length=n, status=stat)
      if (stat == 0 .and. n > 0) then
         allocate (character(len=n) :: arg)
         call get_command_argument(1, arg, status=stat)
         if (stat == 0 .and. arg == 'child') then
            call run_child()
            stop
         end if
         if (stat == 0 .and. arg == 'walk') then
            call run_walk()
            stop
         end if
      end if
   end if
   call run_parent()
contains
   subroutine run_parent()
      use, intrinsic :: iso_fortran_env, only: compiler_version
      character(len=:), allocatable :: exe, root, cmd, version
      character(len=1) :: crash
      integer :: rc, cs
      call arg0(exe)
      call env_root(root)
      if (len(exe) < 1 .or. len(root) < 1) error stop 1
      ! gfortran reads these before it writes them.
      rc = 1
      cs = 1
      version = compiler_version()
      crash = '0'
      if (index(version, 'flang') > 0 .or. index(version, 'Flang') > 0) crash = '1'
      if (index(version, 'LFortran') > 0 .or. index(version, 'lfortran') > 0) crash = '2'
      cmd = 'd=$(mktemp -d) || exit 9; cc -shared -fPIC -o "$d/p.so" "'// &
         root//'/probe/assign_fail_preload.c" -ldl || '// &
         '{ rm -rf "$d"; exit 9; }; "'//exe// &
         '" child >"$d/bare.out" 2>"$d/bare.err"; brc=$?; '// &
         'if [ "$brc" -ne 2 ]; then echo "bare rc=$brc"; '// &
         'cat "$d/bare.err" "$d/bare.out"; rm -rf "$d"; exit 3; fi; '// &
         'LD_PRELOAD="$d/p.so" "'//exe// &
         '" child >"$d/pre.out" 2>"$d/pre.err"; prc=$?; '// &
         'if [ "$prc" -ne 0 ]; then echo "pre rc=$prc"; '// &
         'cat "$d/pre.err" "$d/pre.out"; rm -rf "$d"; exit 4; fi; '// &
         'if ! grep -qx ASSIGN_FAIL_OK "$d/pre.out"; then '// &
         'echo "pre out mismatch"; cat "$d/pre.out" "$d/pre.err"; '// &
         'rm -rf "$d"; exit 5; fi; '// &
         'crash='//crash//'; '// &
         'n=1; kept=0; lived=0; while :; do '// &
         'if [ "$n" -gt 400 ]; then echo "walk did not finish"; '// &
         'rm -rf "$d"; exit 6; fi; '// &
         'ASSIGN_FAIL_AT=$n LD_PRELOAD="$d/p.so" "'//exe// &
         '" walk >"$d/w.out" 2>"$d/w.err"; wrc=$?; '// &
         'if [ "$wrc" -ne 0 ]; then ok=0; '// &
         'if [ "$lived" -eq 0 ] && [ "$wrc" -ge 128 ] && [ "$crash" -eq 2 ]; then ok=1; fi; '// &
         'if [ "$lived" -eq 0 ] && [ "$wrc" -ge 128 ] && [ "$crash" -eq 1 ] && grep -q '// &
         '"assign_fail.f90:[0-9]*): Memory allocation failed" '// &
         '"$d/w.err"; then ok=1; fi; '// &
         'if [ "$ok" -eq 0 ]; then '// &
         'echo "walk $n rc=$wrc"; cat "$d/w.err" "$d/w.out"; '// &
         'rm -rf "$d"; exit 7; fi; '// &
         'elif grep -qx WALK_DONE "$d/w.out"; then break; '// &
         'elif grep -qx WALK_KEPT "$d/w.out"; then kept=$((kept + 1)); '// &
         'elif ! grep -qx WALK_COPIED "$d/w.out"; then '// &
         'echo "walk $n out"; cat "$d/w.out" "$d/w.err"; '// &
         'rm -rf "$d"; exit 7; fi; '// &
         'if [ "$wrc" -eq 0 ]; then lived=1; fi; '// &
         'n=$((n + 1)); done; '// &
         'if [ "$kept" -lt 1 ]; then echo "walk kept none"; '// &
         'rm -rf "$d"; exit 8; fi; rm -rf "$d"'
      call execute_command_line(cmd, exitstat=rc, cmdstat=cs, wait=.true.)
      if (cs /= 0 .or. rc /= 0) error stop 1
   end subroutine run_parent

   subroutine arg0(exe)
      character(len=:), allocatable, intent(out) :: exe
      integer :: n, st
      call get_command_argument(0, length=n, status=st)
      if (st /= 0 .or. n < 1) then
         exe = ''
         return
      end if
      allocate (character(len=n) :: exe)
      call get_command_argument(0, exe, status=st)
      if (st /= 0) exe = ''
   end subroutine arg0

   subroutine env_root(root)
      character(len=:), allocatable, intent(out) :: root
      integer :: n, st
      call get_environment_variable('CAPNP_FORTRAN_ROOT', length=n, status=st)
      if (st /= 0 .or. n < 1) then
         root = '.'
         return
      end if
      allocate (character(len=n) :: root)
      call get_environment_variable('CAPNP_FORTRAN_ROOT', root, status=st)
      if (st /= 0) root = '.'
   end subroutine env_root

   subroutine run_child()
      use, intrinsic :: iso_c_binding, only: c_ptr, c_int, c_char, c_null_char, &
         c_null_ptr, c_funptr, c_f_procpointer, c_associated
      use capnp
      implicit none
      interface
         function c_dlsym(handle, name) bind(c, name="dlsym") result(p)
            import :: c_ptr, c_char
            type(c_ptr), value :: handle
            character(kind=c_char), intent(in) :: name(*)
            type(c_ptr) :: p
         end function c_dlsym
      end interface
      abstract interface
         function armed_fun() bind(c) result(n)
            import :: c_int
            integer(c_int) :: n
         end function armed_fun
      end interface
      type(capnp_message_t) :: src, dst
      type(capnp_segment_t), pointer :: segs(:)
      integer(int8), target :: storage(0:7)
      integer(int8), pointer :: view(:), bytes(:)
      integer :: err
      integer(int8) :: mark
      integer(int64) :: real_cap
      type(c_ptr) :: sym
      type(c_funptr) :: fp
      procedure(armed_fun), pointer :: armed
      character(kind=c_char, len=18) :: armed_name

      armed_name = "assign_fail_armed"//c_null_char
      ! RTLD_DEFAULT is a null handle on glibc.
      sym = c_dlsym(c_null_ptr, armed_name)
      if (.not. c_associated(sym)) error stop 2
      fp = transfer(sym, fp)
      call c_f_procpointer(fp, armed)
      if (.not. associated(armed)) error stop 2
      if (armed() /= 1) error stop 2

      storage = 7_int8
      view => storage
      call capnp_message_init_builder(src, err, first_words=1_int64)
      if (err /= 0) error stop 3
      call capnp_message_table(src, segs)
      if (.not. associated(segs)) error stop 3
      call capnp_segment_view(segs(1), view, 8_int64)
      call capnp_seg_reserve(segs(1), 32_int64, err)
      if (err /= 0) error stop 4
      call capnp_message_table(src, segs)
      if (.not. segs(1)%owned) error stop 4
      if (segs(1)%pool_at >= 0_int64) error stop 4
      call capnp_seg_view(segs(1), bytes, src)
      if (.not. associated(bytes)) error stop 4
      bytes(0) = 21_int8

      call capnp_message_table(src, segs)
      call capnp_seg_reserve(segs(2), 32_int64, err)
      if (err /= 0) error stop 5
      call capnp_message_table(src, segs)
      segs(2)%len = 1_int64
      if (.not. segs(2)%owned) error stop 5
      if (segs(2)%pool_at >= 0_int64) error stop 5
      call capnp_seg_view(segs(2), bytes, src)
      if (.not. associated(bytes)) error stop 5
      bytes(0) = 22_int8

      call capnp_message_init_builder(dst, err, first_words=1_int64)
      if (err /= 0) error stop 10
      call capnp_message_table(dst, segs)
      if (.not. associated(segs)) error stop 10
      call capnp_seg_view(segs(1), bytes, dst)
      if (.not. associated(bytes)) error stop 10
      bytes(0) = 77_int8

      call capnp_message_table(src, segs)
      real_cap = segs(1)%cap
      segs(1)%cap = 123456789_int64
      dst = src
      call capnp_message_table(src, segs)
      segs(1)%cap = real_cap

      call capnp_message_table(dst, segs)
      if (.not. associated(segs)) error stop 11
      call capnp_seg_view(segs(1), bytes, dst)
      if (.not. associated(bytes)) error stop 11
      mark = bytes(0)
      if (mark /= 77_int8) error stop 12

      call capnp_message_table(src, segs)
      call capnp_seg_view(segs(2), bytes, src)
      if (.not. associated(bytes)) error stop 6
      mark = bytes(0)
      if (mark /= 22_int8) error stop 7
      call capnp_message_table(src, segs)
      call capnp_seg_view(segs(1), bytes, src)
      if (.not. associated(bytes)) error stop 8
      mark = bytes(0)
      if (mark /= 21_int8) error stop 9
      call capnp_message_free(dst)
      call capnp_message_free(src)
      write (*, '(a)') 'ASSIGN_FAIL_OK'
   end subroutine run_child

   subroutine run_walk()
      use, intrinsic :: iso_c_binding, only: c_ptr, c_int, c_char, c_null_char, &
         c_null_ptr, c_funptr, c_f_procpointer, c_associated
      use, intrinsic :: iso_fortran_env, only: int8, int64
      use capnp, only: capnp_message_t, capnp_message_free, assignment(=)
      implicit none
      interface
         function c_dlsym(handle, name) bind(c, name="dlsym") result(p)
            import :: c_ptr, c_char
            type(c_ptr), value :: handle
            character(kind=c_char), intent(in) :: name(*)
            type(c_ptr) :: p
         end function c_dlsym
      end interface
      abstract interface
         function arm_fun(on) bind(c) result(n)
            import :: c_int
            integer(c_int), value :: on
            integer(c_int) :: n
         end function arm_fun
         function hit_fun() bind(c) result(n)
            import :: c_int
            integer(c_int) :: n
         end function hit_fun
      end interface
      type(capnp_message_t) :: src, dst
      integer(int64), allocatable :: dlens(:), slens(:)
      integer(int8), allocatable :: dbytes(:), sbytes(:)
      type(c_ptr) :: sym
      type(c_funptr) :: fp
      procedure(arm_fun), pointer :: arm
      procedure(hit_fun), pointer :: hit
      character(kind=c_char, len=16) :: sym_name
      integer(c_int) :: rc
      logical :: failed

      sym_name = "assign_fail_arm"//c_null_char
      sym = c_dlsym(c_null_ptr, sym_name)
      if (.not. c_associated(sym)) error stop 2
      fp = transfer(sym, fp)
      call c_f_procpointer(fp, arm)
      sym_name = "assign_fail_hit"//c_null_char
      sym = c_dlsym(c_null_ptr, sym_name)
      if (.not. c_associated(sym)) error stop 2
      fp = transfer(sym, fp)
      call c_f_procpointer(fp, hit)

      call walk_build(src, 3)
      call walk_build(dst, 9)
      call walk_snap(dst, dlens, dbytes)
      call walk_snap(src, slens, sbytes)
      rc = arm(1_c_int)
      dst = src
      rc = arm(0_c_int)
      failed = hit() /= 0
      if (.not. walk_same(src, slens, sbytes)) error stop 13
      if (walk_same(dst, slens, sbytes)) then
         if (failed) then
            write (*, '(a)') 'WALK_COPIED'
         else
            write (*, '(a)') 'WALK_DONE'
         end if
      else if (failed .and. walk_same(dst, dlens, dbytes)) then
         write (*, '(a)') 'WALK_KEPT'
      else
         error stop 12
      end if
      call capnp_message_free(dst)
      call capnp_message_free(src)
   end subroutine run_walk

   !> Segment 1 is an unpooled block. Later words go to overflow chunks,
   !> and the last allocation lands through segment 1.
   subroutine walk_build(msg, salt)
      use, intrinsic :: iso_fortran_env, only: int8, int64
      use capnp, only: capnp_message_t, capnp_segment_t, &
         capnp_builder_options_t, capnp_message_init_builder, &
         capnp_message_table, capnp_seg_reserve, capnp_seg_view, &
         capnp_arena_alloc, CAPNP_OK, CAPNP_ALLOC_FIXED_SIZE
      implicit none
      type(capnp_message_t), intent(inout) :: msg
      integer, intent(in) :: salt
      type(capnp_builder_options_t) :: opt
      type(capnp_segment_t), pointer :: segs(:)
      integer(int8), pointer :: b(:)
      integer :: err, i, seg
      integer(int64) :: off
      opt%first_segment_words = 1_int64
      opt%allocation_strategy = CAPNP_ALLOC_FIXED_SIZE
      call capnp_message_init_builder(msg, err, options=opt)
      if (err /= CAPNP_OK) error stop 30
      call capnp_message_table(msg, segs)
      call capnp_seg_reserve(segs(1), 32_int64, err)
      if (err /= CAPNP_OK) error stop 31
      do i = 1, 9
         call capnp_arena_alloc(msg, 1_int64, seg, off, err)
         if (err /= CAPNP_OK) error stop 32
         call capnp_message_table(msg, segs)
         call capnp_seg_view(segs(seg), b, msg)
         if (.not. associated(b)) error stop 32
         b(off) = int(mod(i*7 + salt, 120), int8)
      end do
      call capnp_arena_alloc(msg, 2_int64, seg, off, err, from_seg=1)
      if (err /= CAPNP_OK) error stop 33
      call capnp_message_table(msg, segs)
      call capnp_seg_view(segs(seg), b, msg)
      if (.not. associated(b)) error stop 33
      b(off) = int(salt, int8)
   end subroutine walk_build

   subroutine walk_snap(msg, lens, bytes)
      use, intrinsic :: iso_fortran_env, only: int8, int64
      use capnp, only: capnp_message_t, capnp_segment_t, &
         capnp_message_table, capnp_seg_view
      implicit none
      type(capnp_message_t), intent(in), target :: msg
      integer(int64), allocatable, intent(out) :: lens(:)
      integer(int8), allocatable, intent(out) :: bytes(:)
      type(capnp_segment_t), pointer :: segs(:)
      integer(int8), pointer :: v(:)
      integer :: i
      integer(int64) :: k, at
      allocate (lens(max(msg%nsegs, 0)))
      call capnp_message_table(msg, segs)
      do i = 1, size(lens)
         lens(i) = max(segs(i)%len, 0_int64)
      end do
      allocate (bytes(0:sum(lens) - 1_int64))
      at = 0_int64
      do i = 1, size(lens)
         if (lens(i) == 0_int64) cycle
         call capnp_message_table(msg, segs)
         call capnp_seg_view(segs(i), v, msg)
         if (.not. associated(v)) error stop 34
         do k = 0_int64, lens(i) - 1_int64
            bytes(at + k) = v(k)
         end do
         at = at + lens(i)
      end do
   end subroutine walk_snap

   !> Same segment count, lengths, and bytes as a walk_snap result.
   logical function walk_same(msg, lens, bytes) result(ok)
      use, intrinsic :: iso_fortran_env, only: int8, int64
      use capnp, only: capnp_message_t, capnp_segment_t, &
         capnp_message_table, capnp_seg_view
      implicit none
      type(capnp_message_t), intent(in), target :: msg
      integer(int64), intent(in) :: lens(:)
      integer(int8), intent(in) :: bytes(0:)
      type(capnp_segment_t), pointer :: segs(:)
      integer(int8), pointer :: v(:)
      integer :: i
      integer(int64) :: k, at
      ok = .false.
      if (msg%nsegs /= size(lens)) return
      at = 0_int64
      do i = 1, size(lens)
         call capnp_message_table(msg, segs)
         if (.not. associated(segs)) return
         if (segs(i)%len /= lens(i)) return
         if (lens(i) == 0_int64) cycle
         call capnp_seg_view(segs(i), v, msg)
         if (.not. associated(v)) return
         if (size(v, kind=int64) < lens(i)) return
         do k = 0_int64, lens(i) - 1_int64
            if (v(k) /= bytes(at + k)) return
         end do
         at = at + lens(i)
      end do
      ok = .true.
   end function walk_same
end program assign_fail

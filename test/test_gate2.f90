program test_gate2
   use capnp
   use cli_path, only: have_capnp
   use, intrinsic :: iso_c_binding, only: c_int, c_char, c_size_t, c_null_char
   implicit none
   interface
      function c_getpid() bind(c, name='getpid') result(p)
         import c_int
         integer(c_int) :: p
      end function c_getpid
      function c_readlink(path, buf, n) bind(c, name='readlink') result(r)
         import c_char, c_size_t
         character(kind=c_char), intent(in) :: path(*)
         character(kind=c_char), intent(out) :: buf(*)
         integer(c_size_t), value :: n
         integer(c_size_t) :: r
      end function c_readlink
   end interface
   character(len=:), allocatable :: cap, g2root
   integer :: skipped = 0, rc0, st0, nci
   call get_environment_variable('CI', length=nci)
   call execute_command_line('command -v capnp > /dev/null 2>&1', exitstat=rc0, cmdstat=st0)
   if (st0 /= 0 .or. rc0 /= 0) then
      if (nci > 0) error stop 'test_gate2: capnp is not on PATH'
      write (*, '(a)') 'test_gate2: capnp is not on PATH, every case skipped'
      stop
   end if
   if (.not. have_capnp()) then
      if (nci > 0) error stop 'test_gate2: capnp standard schemas are not installed'
      write (*, '(a)') 'test_gate2: capnp standard schemas are not installed, every case skipped'
      stop
   end if
   cap = capnpf_path()
   call init_g2root()
   call check_redirect()
   call case_0()
   call case_1()
   call case_2()
   call case_3()
   call case_4()
   call case_5()
   call case_6()
   call case_7()
   call case_8()
   call case_9()
   call case_10()
   call case_11()
   call case_12()
   call case_13()
   call case_14()
   call case_15()
   call case_16()
   call case_17()
   call case_18()
   call case_19()
   call case_20()
   call case_21()
   call case_22()
   call case_24()
   call case_25()
   call case_26()
   call case_27()
   call case_28()
   call case_29()
   call case_30()
   call case_31()
   call case_wide()
   call case_33()
   call case_34()
   call case_35()
   call case_36()
   call case_37()
   call case_38()
   call case_39()
   call case_40()
   call case_41()
   ! fpm counts any nonzero exit as a failure, so skips are reported only.
   if (skipped > 0) then
      write (*, '(a,i0,a)') 'test_gate2: ', skipped, ' case(s) skipped'
   end if
   call cleanup_g2root()
contains
   !> capnpf from the same fpm profile as this test.
   function capnpf_path() result(p)
      character(len=:), allocatable :: p
      character(kind=c_char) :: buf(4096)
      integer(c_size_t) :: n
      integer :: i, k
      n = c_readlink('/proc/self/exe'//c_null_char, buf, int(size(buf), c_size_t))
      if (n <= 0) error stop 'test_gate2: cannot read /proc/self/exe'
      p = repeat(' ', int(n))
      do i = 1, int(n)
         p(i:i) = buf(i)
      end do
      do k = 1, 2
         p = p(:index(p, '/', back=.true.) - 1)
      end do
      p = p//'/app/capnpf'
   end function capnpf_path

   !> One directory per process, under TMPDIR, so two suites do not share
   !> the gate files.
   subroutine init_g2root()
      character(len=512) :: env
      character(len=16) :: pid
      integer :: n, st, rc, cs
      call get_environment_variable('TMPDIR', env, length=n, status=st)
      if (st /= 0 .or. n < 1) then
         g2root = '/tmp'
      else
         g2root = env(1:n)
         if (g2root(len(g2root):len(g2root)) == '/') g2root = g2root(:len(g2root) - 1)
      end if
      write (pid, '(i0)') int(c_getpid())
      g2root = g2root//'/capnpf-g2-'//trim(pid)
      call execute_command_line('mkdir -p "'//g2root//'"', exitstat=rc, cmdstat=cs)
      if (cs /= 0 .or. rc /= 0) error stop 'test_gate2: cannot create work directory'
   end subroutine init_g2root

   subroutine cleanup_g2root()
      integer :: rc, cs
      if (.not. allocated(g2root)) return
      call execute_command_line('rm -rf "'//g2root//'"', exitstat=rc, cmdstat=cs)
   end subroutine cleanup_g2root

   !> The case text names files under /tmp. Point those names into this
   !> process directory. The source splits the prefix across concatenations,
   !> so the rewrite runs on the joined command.
   !> Fail when the 8-character /tmp/g2- prefix is no longer rewritten.
   subroutine check_redirect()
      character(len=:), allocatable :: out
      out = redirect_g2('echo ok')
      if (out /= 'echo ok') error stop 'test_gate2: redirect_g2 rewrote a plain command'
      out = redirect_g2('cat /tmp/g2-grow.in >/tmp/g2-grow.o')
      if (index(out, '/tmp/g2-') /= 0) error stop 'test_gate2: redirect_g2 left /tmp/g2-'
      if (index(out, g2root//'/grow.in') == 0) &
         error stop 'test_gate2: redirect_g2 missed the work directory'
      if (index(out, 'cat ') /= 1) error stop 'test_gate2: redirect_g2 rewrote the command'
   end subroutine check_redirect

   function redirect_g2(s) result(out)
      character(len=*), intent(in) :: s
      character(len=:), allocatable :: out
      integer :: i
      integer, parameter :: n = 8
      out = ''
      i = 1
      do while (i <= len(s))
         if (i + n - 1 <= len(s)) then
            if (s(i:i + n - 1) == '/tmp/g2-') then
               out = out//g2root//'/'
               i = i + n
               cycle
            end if
         end if
         out = out//s(i:i)
         i = i + 1
      end do
   end function redirect_g2

   !> Run one shell case. Exit 77 means a tool it needs is missing.
   subroutine gate(name, cmd)
      character(len=*), intent(in) :: name, cmd
      character(len=:), allocatable :: script, body
      integer :: u, rc, st
      script = g2root//'/cmd.sh'
      open (newunit=u, file=script, status='replace')
      write (u, '(a)') "CAP='"//cap//"'; export CAP"
      ! A packaged capnp searches its own include directory, which a conda
      ! build does not. capnpf adds that directory, so the reference must.
      write (u, '(a)') 'if CAPNP_BIN=$(type -P capnp); then capnp() { local sub=$1; shift; ' &
         //'"$CAPNP_BIN" "$sub" -I"$("${CAPNP_FORTRAN_ROOT:-.}/test/dev_schemas.sh" --include)" "$@"; }; fi'
      body = redirect_g2(cmd)
      write (u, '(a)') body
      close (u)
      call execute_command_line('bash "'//script//'"', exitstat=rc, cmdstat=st)
      open (newunit=u, file=script)
      close (u, status='delete')
      if (rc == 77) then
         write (*, '(a)') 'test_gate2: '//name//' skipped, a tool it needs is missing'
         skipped = skipped + 1
      else if (st /= 0 .or. rc /= 0) then
         write (*, '(a)') 'test_gate2: '//name//' failed'
         call cleanup_g2root()
         error stop 1
      end if
   end subroutine gate

   subroutine case_0()
      call gate('case_0', &
         'printf ' // &
         achar(39) // &
         '(big = 010)\n' // &
         achar(39) // &
         ' > /tmp/g2-oct.in; "$CAP" convert text:text schema/codec.cap' // &
         'np Sample < /tmp/g2-oct.in > /tmp/g2-oct.o; echo $? > /tmp/g' // &
         '2-oct.e1; capnp convert text:text schema/codec.capnp Sample ' // &
         '< /tmp/g2-oct.in > /tmp/g2-oct.r; echo $? > /tmp/g2-oct.e2; ' // &
         'cmp -s /tmp/g2-oct.o /tmp/g2-oct.r && cmp -s /tmp/g2-oct.e1 ' // &
         '/tmp/g2-oct.e2')
   end subroutine case_0

   subroutine case_1()
      call gate('case_1', &
         'python3 -c "open(' // &
         achar(39) // &
         '/tmp/g2-nl.in' // &
         achar(39) // &
         ',' // &
         achar(39) // &
         'w' // &
         achar(39) // &
         ').write(' // &
         achar(39) // &
         '(title = \"a' // &
         achar(39) // &
         '+chr(10)+' // &
         achar(39) // &
         'b\")\n' // &
         achar(39) // &
         ')"; "$CAP" convert text:text schema/codec.capnp Sample < /tm' // &
         'p/g2-nl.in > /tmp/g2-nl.o; test $? -ne 0')
   end subroutine case_1

   subroutine case_2()
      call gate('case_2', &
         'cat > /tmp/g2-dv.capnp <<' // &
         achar(39) // &
         'EOF' // &
         achar(39) // &
         achar(10) // &
         '@0xd1e2f3a4b5c6d7e8;' // &
         achar(10) // &
         'struct Inner { n @0 :Int32 = 7; }' // &
         achar(10) // &
         'struct U {' // &
         achar(10) // &
         '  u :union {' // &
         achar(10) // &
         '    c @0 :Void;' // &
         achar(10) // &
         '    a @1 :Text = "ua";' // &
         achar(10) // &
         '    b @2 :Data = 0x"cafe";' // &
         achar(10) // &
         '    l @3 :List(Int32) = [4, 5];' // &
         achar(10) // &
         '    s @4 :Inner = (n = 9);' // &
         achar(10) // &
         '  }' // &
         achar(10) // &
         '}' // &
         achar(10) // &
         'EOF' // &
         achar(10) // &
         'for d in 1 2 3 4; do' // &
         achar(10) // &
         'python3 -c "import sys; sys.stdout.buffer.write(bytes([0,0,0,' // &
         '0,3,0,0,0,0,0,0,0,1,0,1,0,$d]) + bytes(15))" > /tmp/g2-dv.in' // &
         achar(10) // &
         '"$CAP" convert binary:text /tmp/g2-dv.capnp U < /tmp/g2-dv.in' // &
         ' > /tmp/g2-dv.o; echo $? >> /tmp/g2-dv.o' // &
         achar(10) // &
         'capnp convert binary:text /tmp/g2-dv.capnp U < /tmp/g2-dv.in ' // &
         '> /tmp/g2-dv.r; echo $? >> /tmp/g2-dv.r' // &
         achar(10) // &
         'cmp -s /tmp/g2-dv.o /tmp/g2-dv.r || exit 1' // &
         achar(10) // &
         'done')
   end subroutine case_2

   subroutine case_3()
      call gate('case_3', &
         'printf ' // &
         achar(39) // &
         '(textBox = (value = "hi", label = "l"), listBox = (value = [' // &
         '"a", "b"]), nest = (inner = (value = "n"), boxes = [(value =' // &
         ' "m")]))\n' // &
         achar(39) // &
         ' > /tmp/g2-bt.in' // &
         achar(10) // &
         'for t in text binary; do' // &
         achar(10) // &
         '  "$CAP" convert text:$t schema/box.capnp BoxUse < /tmp/g2-b' // &
         't.in > /tmp/g2-bt.o; echo $? >> /tmp/g2-bt.o' // &
         achar(10) // &
         '  capnp convert text:$t schema/box.capnp BoxUse < /tmp/g2-bt' // &
         '.in > /tmp/g2-bt.r; echo $? >> /tmp/g2-bt.r' // &
         achar(10) // &
         '  cmp -s /tmp/g2-bt.o /tmp/g2-bt.r || exit 1' // &
         achar(10) // &
         'done' // &
         achar(10) // &
         'capnp convert text:binary schema/box.capnp BoxUse < /tmp/g2-' // &
         'bt.in > /tmp/g2-bt.bin' // &
         achar(10) // &
         '"$CAP" convert binary:text schema/box.capnp BoxUse < /tmp/g2' // &
         '-bt.bin > /tmp/g2-bt.o; echo $? >> /tmp/g2-bt.o' // &
         achar(10) // &
         'capnp convert binary:text schema/box.capnp BoxUse < /tmp/g2-' // &
         'bt.bin > /tmp/g2-bt.r; echo $? >> /tmp/g2-bt.r' // &
         achar(10) // &
         'cmp -s /tmp/g2-bt.o /tmp/g2-bt.r')
   end subroutine case_3

   subroutine case_4()
      call gate('case_4', &
         'printf ' // &
         achar(39) // &
         '{"big": 1.6}\n' // &
         achar(39) // &
         ' > /tmp/g2-fr.in; "$CAP" convert json:json schema/codec.capn' // &
         'p Sample < /tmp/g2-fr.in > /tmp/g2-fr.o; test $? -ne 0')
   end subroutine case_4

   subroutine case_5()
      call gate('case_5', &
         'printf ' // &
         achar(39) // &
         '{"b64": null}\n' // &
         achar(39) // &
         ' > /tmp/g2-nd.in; "$CAP" convert json:json schema/codec.capn' // &
         'p Sample < /tmp/g2-nd.in > /tmp/g2-nd.o; test $? -eq 0')
   end subroutine case_5

   subroutine case_6()
      call gate('case_6', &
         'printf ' // &
         achar(39) // &
         '{"hue": "azure"}\n' // &
         achar(39) // &
         ' > /tmp/g2-az.in; "$CAP" convert json:json schema/codec.capn' // &
         'p Sample < /tmp/g2-az.in > /tmp/g2-az.o; echo $? > /tmp/g2-a' // &
         'z.e1; capnp convert json:json schema/codec.capnp Sample < /t' // &
         'mp/g2-az.in > /tmp/g2-az.r; echo $? > /tmp/g2-az.e2; cmp -s ' // &
         '/tmp/g2-az.o /tmp/g2-az.r && cmp -s /tmp/g2-az.e1 /tmp/g2-az' // &
         '.e2')
   end subroutine case_6

   subroutine case_7()
      call gate('case_7', &
         'printf ' // &
         achar(39) // &
         '{"textBox": {"value": "hi"}, "listBox": {"value": ["a", "b"]' // &
         '}, "nest": {"inner": {"value": "n"}, "boxes": [{"value": "m"' // &
         '}]}}\n' // &
         achar(39) // &
         ' > /tmp/g2-bj.in' // &
         achar(10) // &
         'for t in text binary; do' // &
         achar(10) // &
         '  "$CAP" convert json:$t schema/box.capnp BoxUse < /tmp/g2-b' // &
         'j.in > /tmp/g2-bj.o; echo $? >> /tmp/g2-bj.o' // &
         achar(10) // &
         '  capnp convert json:$t schema/box.capnp BoxUse < /tmp/g2-bj' // &
         '.in > /tmp/g2-bj.r; echo $? >> /tmp/g2-bj.r' // &
         achar(10) // &
         '  cmp -s /tmp/g2-bj.o /tmp/g2-bj.r || exit 1' // &
         achar(10) // &
         'done')
   end subroutine case_7

   subroutine case_8()
      call gate('case_8', &
         'python3 -c ' // &
         achar(39) // &
         'print(chr(123)+chr(34)+"title"+chr(34)+": "+chr(34)+("ab"*20' // &
         '0)+chr(34)+chr(125))' // &
         achar(39) // &
         ' > /tmp/g2-qs.in; "$CAP" convert json:json schema/codec.capn' // &
         'p Sample < /tmp/g2-qs.in > /tmp/g2-qs.o; echo $? > /tmp/g2-q' // &
         's.e1; capnp convert json:json schema/codec.capnp Sample < /t' // &
         'mp/g2-qs.in > /tmp/g2-qs.r; echo $? > /tmp/g2-qs.e2; cmp -s ' // &
         '/tmp/g2-qs.o /tmp/g2-qs.r && cmp -s /tmp/g2-qs.e1 /tmp/g2-qs' // &
         '.e2')
   end subroutine case_8

   subroutine case_9()
      call gate('case_9', &
         'printf ' // &
         achar(39) // &
         '{"b64": "Y Q = ="}\n' // &
         achar(39) // &
         ' > /tmp/g2-b64.in; "$CAP" convert json:json schema/codec.cap' // &
         'np Sample < /tmp/g2-b64.in > /tmp/g2-b64.o; echo $? > /tmp/g' // &
         '2-b64.e1; capnp convert json:json schema/codec.capnp Sample ' // &
         '< /tmp/g2-b64.in > /tmp/g2-b64.r; echo $? > /tmp/g2-b64.e2; ' // &
         'cmp -s /tmp/g2-b64.o /tmp/g2-b64.r && cmp -s /tmp/g2-b64.e1 ' // &
         '/tmp/g2-b64.e2')
   end subroutine case_9

   subroutine case_10()
      call gate('case_10', &
         'printf ' // &
         achar(39) // &
         '{"label": "a"}\n' // &
         achar(39) // &
         ' > /tmp/g2-job.in; "$CAP" convert json:json schema/codec.cap' // &
         'np Sample < /tmp/g2-job.in > /tmp/g2-job.o; echo $? > /tmp/g' // &
         '2-job.e1; capnp convert json:json schema/codec.capnp Sample ' // &
         '< /tmp/g2-job.in > /tmp/g2-job.r; echo $? > /tmp/g2-job.e2; ' // &
         'cmp -s /tmp/g2-job.o /tmp/g2-job.r && cmp -s /tmp/g2-job.e1 ' // &
         '/tmp/g2-job.e2')
   end subroutine case_10

   subroutine case_11()
      call gate('case_11', &
         '"$CAP" --not-a-flag >/tmp/g2-err.o 2>/tmp/g2-err.e; echo $? ' // &
         '> /tmp/g2-err.e1; test ! -s /tmp/g2-err.o && test -s /tmp/g2' // &
         '-err.e && test "$(cat /tmp/g2-err.e1)" != 0')
   end subroutine case_11

   subroutine case_12()
      call gate('case_12', &
         'printf ' // &
         achar(39) // &
         '{"big": 1}\n{"big": 2}\n' // &
         achar(39) // &
         ' > /tmp/g2-two.in; "$CAP" convert json:json schema/codec.cap' // &
         'np Sample < /tmp/g2-two.in > /tmp/g2-two.o; echo $? > /tmp/g' // &
         '2-two.e1; capnp convert json:json schema/codec.capnp Sample ' // &
         '< /tmp/g2-two.in > /tmp/g2-two.r; echo $? > /tmp/g2-two.e2; ' // &
         'cmp -s /tmp/g2-two.o /tmp/g2-two.r && cmp -s /tmp/g2-two.e1 ' // &
         '/tmp/g2-two.e2 && printf ' // &
         achar(39) // &
         '\020\015P\005\007\000\001\020x\000^' // &
         achar(39) // &
         ' > /tmp/g2-pk.in && { capnp convert packed:packed schema/code' // &
         'c.capnp Sample < /tmp/g2-pk.in > /dev/null 2>&1; test $? -ne ' // &
         '0; } && { "$CAP" convert packed:packed schema/codec.capnp Sam' // &
         'ple < /tmp/g2-pk.in > /dev/null 2>&1; test $? -ne 0; }')
   end subroutine case_12

   subroutine case_13()
      call gate('case_13', &
         'printf ' // &
         achar(39) // &
         '(x = 1)\n' // &
         achar(39) // &
         ' | capnp convert text:binary schema/common.capnp Vec3 > /tmp' // &
         '/g2-fp.in; "$CAP" convert binary:flat-packed schema/common.c' // &
         'apnp Vec3 < /tmp/g2-fp.in > /tmp/g2-fp.o; echo $? > /tmp/g2-' // &
         'fp.e1; capnp convert binary:flat-packed schema/common.capnp ' // &
         'Vec3 < /tmp/g2-fp.in > /tmp/g2-fp.r; echo $? > /tmp/g2-fp.e2' // &
         '; cmp -s /tmp/g2-fp.o /tmp/g2-fp.r && cmp -s /tmp/g2-fp.e1 /' // &
         'tmp/g2-fp.e2')
   end subroutine case_13

   subroutine case_14()
      call gate('case_14', &
         'for v in ' // &
         achar(39) // &
         '{"big": 3.0}' // &
         achar(39) // &
         ' ' // &
         achar(39) // &
         '{"big": 3.5}' // &
         achar(39) // &
         ' ' // &
         achar(39) // &
         '{"big": -9223372036854775808.0}' // &
         achar(39) // &
         ' ' // &
         achar(39) // &
         '{"ubig": 1e3}' // &
         achar(39) // &
         ' ' // &
         achar(39) // &
         '{"ubig": -0.0}' // &
         achar(39) // &
         ' ' // &
         achar(39) // &
         '{"ubig": 0.5}' // &
         achar(39) // &
         ' ' // &
         achar(39) // &
         '{"wide": -0.0}' // &
         achar(39) // &
         ' ' // &
         achar(39) // &
         '{"tiny": -0.0}' // &
         achar(39) // &
         '; do' // &
         achar(10) // &
         '  printf ' // &
         achar(39) // &
         '%s\n' // &
         achar(39) // &
         ' "$v" > /tmp/g2-rc.in' // &
         achar(10) // &
         '  "$CAP" convert json:json schema/codec.capnp Sample < /tmp/' // &
         'g2-rc.in > /tmp/g2-rc.o 2> /dev/null; r1=$?' // &
         achar(10) // &
         '  capnp convert json:json schema/codec.capnp Sample < /tmp/g' // &
         '2-rc.in > /tmp/g2-rc.r 2> /dev/null; r2=$?' // &
         achar(10) // &
         '  test $r1 = $r2 || exit 1' // &
         achar(10) // &
         '  test $r2 != 0 || cmp -s /tmp/g2-rc.o /tmp/g2-rc.r || exit ' // &
         '1' // &
         achar(10) // &
         'done')
   end subroutine case_14

   subroutine case_15()
      call gate('case_15', &
         'printf ' // &
         achar(39) // &
         '{"b64": null}\n' // &
         achar(39) // &
         ' > /tmp/g2-mat.in; "$CAP" convert json:json schema/codec.cap' // &
         'np Sample < /tmp/g2-mat.in > /tmp/g2-mat.o; echo $? > /tmp/g' // &
         '2-mat.e1; capnp convert json:json schema/codec.capnp Sample ' // &
         '< /tmp/g2-mat.in > /tmp/g2-mat.r; echo $? > /tmp/g2-mat.e2; ' // &
         'cmp -s /tmp/g2-mat.o /tmp/g2-mat.r && cmp -s /tmp/g2-mat.e1 ' // &
         '/tmp/g2-mat.e2')
   end subroutine case_15

   subroutine case_16()
      call gate('case_16', &
         'printf ' // &
         achar(39) // &
         '(title = "abcdefghij")\n' // &
         achar(39) // &
         ' > /tmp/g2-tg.in; "$CAP" convert text:text schema/codec.capn' // &
         'p Sample < /tmp/g2-tg.in > /tmp/g2-tg.o; echo $? > /tmp/g2-t' // &
         'g.e1; capnp convert text:text schema/codec.capnp Sample < /t' // &
         'mp/g2-tg.in > /tmp/g2-tg.r; echo $? > /tmp/g2-tg.e2; cmp -s ' // &
         '/tmp/g2-tg.o /tmp/g2-tg.r && cmp -s /tmp/g2-tg.e1 /tmp/g2-tg' // &
         '.e2')
   end subroutine case_16

   subroutine case_17()
      call gate('case_17', &
         'printf ' // &
         achar(39) // &
         '{"title": "abcdefghij"}\n' // &
         achar(39) // &
         ' > /tmp/g2-jg.in; "$CAP" convert json:json schema/codec.capn' // &
         'p Sample < /tmp/g2-jg.in > /tmp/g2-jg.o; echo $? > /tmp/g2-j' // &
         'g.e1; capnp convert json:json schema/codec.capnp Sample < /t' // &
         'mp/g2-jg.in > /tmp/g2-jg.r; echo $? > /tmp/g2-jg.e2; cmp -s ' // &
         '/tmp/g2-jg.o /tmp/g2-jg.r && cmp -s /tmp/g2-jg.e1 /tmp/g2-jg' // &
         '.e2')
   end subroutine case_17

   subroutine case_18()
      call gate('case_18', &
         'd=/tmp/g2-plug-$$; mkdir -p "$d"; cp test/fixtures/box.cgr.b' // &
         'in "$d/req.bin"' // &
         achar(10) // &
         'P=$(dirname "$CAP")/capnpc-fortran' // &
         achar(10) // &
         '(cd "$d" && "$P" req.bin) > /dev/null 2>&1 && test -s "$d/sc' // &
         'hema/box_capnp.f90" || { rm -rf "$d"; exit 1; }' // &
         achar(10) // &
         'rm -f "$d/schema/box_capnp.f90"' // &
         achar(10) // &
         'long="req.bin$(printf ' // &
         achar(39) // &
         '%4200s' // &
         achar(39) // &
         ' ' // &
         achar(39) // &
         achar(39) // &
         ')x"' // &
         achar(10) // &
         '(cd "$d" && "$P" "$long" < /dev/null) > /dev/null 2>&1; r=$?' // &
         achar(10) // &
         'test $r -ne 0 && test ! -e "$d/schema/box_capnp.f90"; r=$?' // &
         achar(10) // &
         'rm -rf "$d"; exit $r')
   end subroutine case_18

   subroutine case_19()
      call gate('case_19', &
         'for p in Vec3 Vec3. Status ' // &
         achar(39) // &
         achar(39) // &
         ' . x; do' // &
         achar(10) // &
         '  "$CAP" eval schema/common.capnp "$p" > /dev/null 2>&1; r1=' // &
         '$?' // &
         achar(10) // &
         '  capnp eval schema/common.capnp "$p" > /dev/null 2>&1; r2=$' // &
         '?' // &
         achar(10) // &
         '  test $r1 -lt 128 || exit 1' // &
         achar(10) // &
         '  test $((r1 != 0)) -eq $((r2 != 0)) || exit 1' // &
         achar(10) // &
         'done')
   end subroutine case_19

   subroutine case_20()
      call gate('case_20', &
         'printf ' // &
         achar(39) // &
         'abc' // &
         achar(39) // &
         ' > /tmp/g2-ph.in; "$CAP" convert packed:binary schema/common' // &
         '.capnp Vec3 < /tmp/g2-ph.in > /tmp/g2-ph.o; echo $? > /tmp/g' // &
         '2-ph.e1; capnp convert packed:binary schema/common.capnp Vec' // &
         '3 < /tmp/g2-ph.in > /tmp/g2-ph.r; echo $? > /tmp/g2-ph.e2; c' // &
         'mp -s /tmp/g2-ph.e1 /tmp/g2-ph.e2 && test "$(cat /tmp/g2-ph.' // &
         'e1)" != 0')
   end subroutine case_20

   subroutine case_21()
      call gate('case_21', &
         'command -v cc > /dev/null || exit 77' // &
         achar(10) // &
         '# The ASan runtime must load first, so a preloaded shim cannot run.' // &
         achar(10) // &
         'grep -aq __asan_init "$CAP" && exit 77' // &
         achar(10) // &
         'd=/tmp/g2-eintr-$$; mkdir -p "$d"' // &
         achar(10) // &
         'cat > "$d/shim.c" <<' // &
         achar(39) // &
         'EOF' // &
         achar(39) // &
         achar(10) // &
         '#define _GNU_SOURCE' // &
         achar(10) // &
         '#include <dlfcn.h>' // &
         achar(10) // &
         '#include <errno.h>' // &
         achar(10) // &
         '#include <unistd.h>' // &
         achar(10) // &
         'static int hit;' // &
         achar(10) // &
         'ssize_t write(int fd, const void *b, size_t n) {' // &
         achar(10) // &
         '  static ssize_t (*real)(int, const void *, size_t);' // &
         achar(10) // &
         '  if (!real) real = (ssize_t (*)(int, const void *, size_t))' // &
         'dlsym(RTLD_NEXT, "write");' // &
         achar(10) // &
         '  if (fd == 1 && !hit) { hit = 1; errno = EINTR; return -1; ' // &
         '}' // &
         achar(10) // &
         '  return real(fd, b, n);' // &
         achar(10) // &
         '}' // &
         achar(10) // &
         'EOF' // &
         achar(10) // &
         'cc -shared -fPIC -o "$d/shim.so" "$d/shim.c" -ldl || { rm -r' // &
         'f "$d"; exit 1; }' // &
         achar(10) // &
         'printf ' // &
         achar(39) // &
         '(x = 1, y = 2, z = 3)\n' // &
         achar(39) // &
         ' > "$d/in"' // &
         achar(10) // &
         'LD_PRELOAD="$d/shim.so" /bin/true 2> "$d/ld"; if test -s "$d' // &
         '/ld"; then rm -rf "$d"; exit 1; fi' // &
         achar(10) // &
         'LD_PRELOAD="$d/shim.so" "$CAP" convert text:binary schema/co' // &
         'mmon.capnp Vec3 < "$d/in" > "$d/o" 2> "$d/e"; r=$?' // &
         achar(10) // &
         'capnp convert text:binary schema/common.capnp Vec3 < "$d/in"' // &
         ' > "$d/r"' // &
         achar(10) // &
         'test $r -eq 0 && cmp -s "$d/o" "$d/r"; r=$?' // &
         achar(10) // &
         'rm -rf "$d"; exit $r')
   end subroutine case_21

   subroutine case_22()
      call gate('case_22', &
         'python3 -c ' // &
         achar(39) // &
         'import sys; sys.stdout.write("{\"scores\": [" + ", ".join(st' // &
         'r(i * 7919) for i in range(200000)) + "], \"title\": \"" + "' // &
         'ab" * 300000 + "\"}\n")' // &
         achar(39) // &
         ' > /tmp/g2-grow.in' // &
         achar(10) // &
         'for t in text json; do' // &
         achar(10) // &
         '  "$CAP" convert json:$t schema/codec.capnp Sample < /tmp/g2' // &
         '-grow.in > /tmp/g2-grow.o; echo $? >> /tmp/g2-grow.o' // &
         achar(10) // &
         '  capnp convert json:$t schema/codec.capnp Sample < /tmp/g2-' // &
         'grow.in > /tmp/g2-grow.r; echo $? >> /tmp/g2-grow.r' // &
         achar(10) // &
         '  cmp -s /tmp/g2-grow.o /tmp/g2-grow.r || exit 1' // &
         achar(10) // &
         'done')
   end subroutine case_22

   subroutine case_24()
      call gate('case_24', &
         'printf ' // &
         achar(39) // &
         '{"kind": "count", "count": 3}\n' // &
         achar(39) // &
         ' > /tmp/g2-un.in; "$CAP" convert json:json schema/codec.capn' // &
         'p TaggedEvent < /tmp/g2-un.in > /tmp/g2-un.o; echo $? > /tmp' // &
         '/g2-un.e1; capnp convert json:json schema/codec.capnp Tagged' // &
         'Event < /tmp/g2-un.in > /tmp/g2-un.r; echo $? > /tmp/g2-un.e' // &
         '2; cmp -s /tmp/g2-un.o /tmp/g2-un.r && cmp -s /tmp/g2-un.e1 ' // &
         '/tmp/g2-un.e2')
   end subroutine case_24

   subroutine case_25()
      call gate('case_25', &
         'printf ' // &
         achar(39) // &
         '(big = 18446744073709551616)\n' // &
         achar(39) // &
         ' > /tmp/g2-wr.in; "$CAP" convert text:text schema/codec.capn' // &
         'p Sample < /tmp/g2-wr.in > /tmp/g2-wr.o; echo $? > /tmp/g2-w' // &
         'r.e1; capnp convert text:text schema/codec.capnp Sample < /t' // &
         'mp/g2-wr.in > /tmp/g2-wr.r; echo $? > /tmp/g2-wr.e2; cmp -s ' // &
         '/tmp/g2-wr.o /tmp/g2-wr.r && cmp -s /tmp/g2-wr.e1 /tmp/g2-wr' // &
         '.e2')
   end subroutine case_25

   subroutine case_26()
      call gate('case_26', &
         'printf ' // &
         achar(39) // &
         '(big = -1)\n' // &
         achar(39) // &
         ' > /tmp/g2-lit.in; "$CAP" convert text:text schema/codec.cap' // &
         'np Sample < /tmp/g2-lit.in > /tmp/g2-lit.o; echo $? > /tmp/g' // &
         '2-lit.e1; capnp convert text:text schema/codec.capnp Sample ' // &
         '< /tmp/g2-lit.in > /tmp/g2-lit.r; echo $? > /tmp/g2-lit.e2; ' // &
         'cmp -s /tmp/g2-lit.o /tmp/g2-lit.r && cmp -s /tmp/g2-lit.e1 ' // &
         '/tmp/g2-lit.e2')
   end subroutine case_26

   subroutine case_27()
      call gate('case_27', &
         'printf ' // &
         achar(39) // &
         '{"big": 1.}\n' // &
         achar(39) // &
         ' > /tmp/g2-dot.in; "$CAP" convert json:json schema/codec.cap' // &
         'np Sample < /tmp/g2-dot.in > /tmp/g2-dot.o; echo $? > /tmp/g' // &
         '2-dot.e1; capnp convert json:json schema/codec.capnp Sample ' // &
         '< /tmp/g2-dot.in > /tmp/g2-dot.r; echo $? > /tmp/g2-dot.e2; ' // &
         'cmp -s /tmp/g2-dot.o /tmp/g2-dot.r && cmp -s /tmp/g2-dot.e1 ' // &
         '/tmp/g2-dot.e2')
   end subroutine case_27

   subroutine case_28()
      call gate('case_28', &
         'printf ' // &
         achar(39) // &
         '(x = 1)\n' // &
         achar(39) // &
         ' | capnp convert text:binary schema/common.capnp Vec3 > /tmp' // &
         '/g2-seg.in; "$CAP" convert --segment-size=64 binary:binary s' // &
         'chema/common.capnp Vec3 < /tmp/g2-seg.in > /tmp/g2-seg.o; ec' // &
         'ho $? > /tmp/g2-seg.e1; capnp convert --segment-size=64 bina' // &
         'ry:binary schema/common.capnp Vec3 < /tmp/g2-seg.in > /tmp/g' // &
         '2-seg.r; echo $? > /tmp/g2-seg.e2; cmp -s /tmp/g2-seg.o /tmp' // &
         '/g2-seg.r && cmp -s /tmp/g2-seg.e1 /tmp/g2-seg.e2')
   end subroutine case_28

   subroutine case_29()
      call gate('case_29', &
         'command -v meson > /dev/null && command -v ninja > /dev/null' // &
         ' || exit 77' // &
         achar(10) // &
         'P=$(dirname "$(dirname "$(type -P capnp)")")' // &
         achar(10) // &
         '# Build like scripts/fypp-gen.sh: g++ and the pkg-config fil' // &
         'es beside capnp.' // &
         achar(10) // &
         'if [ -z "${CXX:-}" ] && command -v g++ > /dev/null; then CXX' // &
         '=g++; export CXX; fi' // &
         achar(10) // &
         'PKG_CONFIG_PATH="$P/lib/pkgconfig:$P/lib64/pkgconfig${PKG_CO' // &
         'NFIG_PATH:+:$PKG_CONFIG_PATH}"; export PKG_CONFIG_PATH' // &
         achar(10) // &
         '# What -Drpc_interop=enabled needs to configure the client.' // &
         achar(10) // &
         'for t in "${CC:-cc}" "${CXX:-c++}" "${FC:-gfortran}" pkg-conf' // &
         'ig capnpc-c++ python3; do' // &
         achar(10) // &
         '  command -v "${t%% *}" > /dev/null || exit 77' // &
         achar(10) // &
         'done' // &
         achar(10) // &
         'pkg-config --exists capnp-rpc || exit 77' // &
         achar(10) // &
         'fc0=${FC:-gfortran}; fc0=${fc0%% *}' // &
         achar(10) // &
         'case "${fc0##*/}" in' // &
         achar(10) // &
         '  meson-lfortran) ;;' // &
         achar(10) // &
         '  *lfortran*)' // &
         achar(10) // &
         '    CAPNP_LFORTRAN="$(type -P "$fc0")"; export CAPNP_LFORTRAN' // &
         achar(10) // &
         '    FC="${CAPNP_FORTRAN_ROOT:-.}"; FC="$(cd "$FC" && pwd)/scri' // &
         'pts/meson-lfortran"; export FC' // &
         achar(10) // &
         '    ;;' // &
         achar(10) // &
         'esac' // &
         achar(10) // &
         'd=/tmp/g2-mb-$$' // &
         achar(10) // &
         'meson setup "$d" . -Drpc_interop=enabled > /dev/null 2>&1 ||' // &
         ' { rm -rf "$d"; exit 1; }' // &
         achar(10) // &
         'ninja -C "$d" -t query interop/rpc_client_f > /dev/null 2>&1' // &
         ' || { rm -rf "$d"; exit 1; }' // &
         achar(10) // &
         'ninja -C "$d" -t query interop/rpc_client_rebuild.f90 2>/dev' // &
         '/null | grep -q ' // &
         achar(39) // &
         '| .*src/capnp_message.F90' // &
         achar(39) // &
         '; r=$?' // &
         achar(10) // &
         'rm -rf "$d"; exit $r')
   end subroutine case_29

   subroutine case_30()
      call gate('case_30', &
         'python3 -c "body=' // &
         achar(39) // &
         '(v = 1)' // &
         achar(39) // &
         '; exec(' // &
         achar(39) // &
         'for i in range(62):\n body=\"(v = 1, kid = \"+body+\")\"' // &
         achar(39) // &
         '); open(' // &
         achar(39) // &
         '/tmp/g2-node.capnp' // &
         achar(39) // &
         ',' // &
         achar(39) // &
         'w' // &
         achar(39) // &
         ').write(' // &
         achar(39) // &
         '@0x8e1e4a11b22c3d4e;' // &
         achar(39) // &
         '+chr(10)+' // &
         achar(39) // &
         'struct Node { v @0 :Int32; kid @1 :Node; }' // &
         achar(39) // &
         '+chr(10)); open(' // &
         achar(39) // &
         '/tmp/g2-nest.in' // &
         achar(39) // &
         ',' // &
         achar(39) // &
         'w' // &
         achar(39) // &
         ').write(body+chr(10))"; "$CAP" convert text:text /tmp/g2-nod' // &
         'e.capnp Node < /tmp/g2-nest.in > /tmp/g2-nest.o; echo $? > /' // &
         'tmp/g2-nest.e1; capnp convert text:text /tmp/g2-node.capnp N' // &
         'ode < /tmp/g2-nest.in > /tmp/g2-nest.r; echo $? > /tmp/g2-ne' // &
         'st.e2; cmp -s /tmp/g2-nest.o /tmp/g2-nest.r && cmp -s /tmp/g' // &
         '2-nest.e1 /tmp/g2-nest.e2')
   end subroutine case_30

   subroutine case_31()
      call gate('case_31', &
         'printf ' // &
         achar(39) // &
         '(x = 1)\n' // &
         achar(39) // &
         ' > /tmp/g2-big.t' // &
         achar(10) // &
         '( ulimit -v 400000 && /bin/true ) > /dev/null 2>&1 || exit 77' // &
         achar(10) // &
         '# ASan reserves far more address space than the limit allows.' // &
         achar(10) // &
         'grep -aq __asan_init "$CAP" && exit 77' // &
         achar(10) // &
         '( ulimit -v 400000; "$CAP" encode schema/common.capnp Vec3 <' // &
         ' /tmp/g2-big.t > /dev/null 2>&1 ) || exit 1' // &
         achar(10) // &
         'python3 -c ' // &
         achar(39) // &
         'import sys; sys.stdout.buffer.write(b"\x00\xff" * 200000)' // &
         achar(39) // &
         ' > /tmp/g2-big.pk' // &
         achar(10) // &
         '( ulimit -v 400000; "$CAP" convert flat-packed:binary schema' // &
         '/common.capnp Vec3 < /tmp/g2-big.pk > /dev/null 2> /tmp/g2-b' // &
         'ig.e ); r=$?' // &
         achar(10) // &
         'test $r -eq 1 && grep -q ' // &
         achar(39) // &
         '^capnpf:' // &
         achar(39) // &
         ' /tmp/g2-big.e')
   end subroutine case_31


   subroutine case_wide()
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: lst
      integer(int8) :: b
      integer :: err
      call capnp_message_init_builder(msg, err)
      if (err /= 0) error stop 1
      lst = capnp_new_list(msg, CAPNP_SZ_TWO, 1_int64, err)
      call capnp_list_set_i16(lst, 0_int64, 513_int16, err)
      b = capnp_list_get_i8(lst, 0_int64, err)
      if (err /= 0 .or. b /= 1_int8) error stop 1
      call capnp_message_free(msg)
   end subroutine case_wide

   subroutine case_33()
      call gate('case_33', &
         'printf ' // &
         achar(39) // &
         '(bogus)\n' // &
         achar(39) // &
         ' > /tmp/g2-sh.in; "$CAP" convert text:text schema/codec.capn' // &
         'p Sample < /tmp/g2-sh.in > /tmp/g2-sh.o; test $? -ne 0')
   end subroutine case_33

   subroutine case_34()
      call gate('case_34', &
         'printf ' // &
         achar(39) // &
         '{"scores": 1}\n' // &
         achar(39) // &
         ' > /tmp/g2-sat.in; "$CAP" convert json:json schema/codec.cap' // &
         'np Sample < /tmp/g2-sat.in > /tmp/g2-sat.o; test $? -ne 0')
   end subroutine case_34

   subroutine case_35()
      call gate('case_35', &
         'printf ' // &
         achar(39) // &
         '(big = 1, nope)\n' // &
         achar(39) // &
         ' > /tmp/g2-rec.in; "$CAP" convert text:text schema/codec.cap' // &
         'np Sample < /tmp/g2-rec.in > /tmp/g2-rec.o; echo $? > /tmp/g' // &
         '2-rec.e1; capnp convert text:text schema/codec.capnp Sample ' // &
         '< /tmp/g2-rec.in > /tmp/g2-rec.r; echo $? > /tmp/g2-rec.e2; ' // &
         'cmp -s /tmp/g2-rec.o /tmp/g2-rec.r && cmp -s /tmp/g2-rec.e1 ' // &
         '/tmp/g2-rec.e2')
   end subroutine case_35

   subroutine case_36()
      call gate('case_36', &
         'test -x ./build/schema-request || exit 77; python3 -c "open(' // &
         achar(39) // &
         '/tmp/g2-bad.capnp' // &
         achar(39) // &
         ',' // &
         achar(39) // &
         'w' // &
         achar(39) // &
         ').write(' // &
         achar(39) // &
         '@0x8123456789abcdef;\nconst bad :Data = embed \"nope.bin\";\' // &
         'nstruct Good { x @0 :Int32; }\n' // &
         achar(39) // &
         ')"; ./build/schema-request /tmp/g2-bad.capnp Good > /tmp/g2-' // &
         'req.bin; test $? -eq 0 && test -s /tmp/g2-req.bin')
   end subroutine case_36

   !> Canonical form rejects this cycle without walking it, so the
   !> process exits 1. The short timeout only stops a hang.
   subroutine case_37()
      call gate('case_37', &
         'printf ' // &
         achar(39) // &
         '@0xb4c5d6e7f8091a2b;\nstruct N { next @0 :N; }\n' // &
         achar(39) // &
         ' > /tmp/g2-cyc.capnp' // &
         achar(10) // &
         'python3 -c ' // &
         achar(39) // &
         'import sys; sys.stdout.buffer.write(bytes([0,0,0,0,2,0,0,0, ' // &
         '0,0,0,0,0,0,1,0, 0xfc,0xff,0xff,0xff,0,0,1,0]))' // &
         achar(39) // &
         ' > /tmp/g2-cyc.in' // &
         achar(10) // &
         'timeout 1 "$CAP" convert binary:canonical /tmp/g2-cyc.capnp' // &
         ' N < /tmp/g2-cyc.in > /dev/null 2>&1; test $? -eq 1')
   end subroutine case_37

   !> A self-pointer stops with a nesting error. The process exits 1
   !> well inside the timeout. A hang (124) does not pass.
   subroutine case_38()
      call gate('case_38', &
         'printf ' // &
         achar(39) // &
         '@0xb4c5d6e7f8091a2b;\nstruct N { next @0 :N; }\n' // &
         achar(39) // &
         ' > /tmp/g2-cyc.capnp' // &
         achar(10) // &
         'python3 -c ' // &
         achar(39) // &
         'import sys; sys.stdout.buffer.write(bytes([0,0,0,0,2,0,0,0, ' // &
         '0,0,0,0,0,0,1,0, 0xfc,0xff,0xff,0xff,0,0,1,0]))' // &
         achar(39) // &
         ' > /tmp/g2-cyc.in' // &
         achar(10) // &
         'for t in binary packed flat flat-packed; do' // &
         achar(10) // &
         '  timeout 1 "$CAP" convert binary:$t /tmp/g2-cyc.capnp N < ' // &
         '/tmp/g2-cyc.in > /dev/null 2>&1; test $? -eq 1 || exit 1' // &
         achar(10) // &
         'done')
   end subroutine case_38

   subroutine case_39()
      call gate('case_39', &
         'J=$("${CAPNP_FORTRAN_ROOT:-.}/test/dev_schemas.sh" --include)/capnp/co' // &
         'mpat/json.capnp' // &
         achar(10) // &
         'test -f "$J" || exit 77' // &
         achar(10) // &
         'printf ' // &
         achar(39) // &
         '{"a": 1}\n' // &
         achar(39) // &
         ' > /tmp/g2-jv.in' // &
         achar(10) // &
         '"$CAP" convert json:json "$J" Value < /tmp/g2-jv.in > /tmp/g' // &
         '2-jv.o; echo $? >> /tmp/g2-jv.o' // &
         achar(10) // &
         'capnp convert json:json "$J" Value < /tmp/g2-jv.in > /tmp/g2' // &
         '-jv.r; echo $? >> /tmp/g2-jv.r' // &
         achar(10) // &
         'cmp -s /tmp/g2-jv.o /tmp/g2-jv.r')
   end subroutine case_39

   subroutine case_40()
      call gate('case_40', &
         '"$CAP" convert --quiet text:text schema/common.capnp Vec3 < ' // &
         '/dev/null > /tmp/g2-q.o; echo $? > /tmp/g2-q.e1; capnp conve' // &
         'rt --quiet text:text schema/common.capnp Vec3 < /dev/null > ' // &
         '/tmp/g2-q.r; echo $? > /tmp/g2-q.e2; cmp -s /tmp/g2-q.o /tmp' // &
         '/g2-q.r && cmp -s /tmp/g2-q.e1 /tmp/g2-q.e2')
   end subroutine case_40

   subroutine case_41()
      call gate('case_41', &
         'command -v valgrind > /dev/null || exit 77' // &
         achar(10) // &
         'printf ' // &
         achar(39) // &
         '(x = 1)\n' // &
         achar(39) // &
         ' > /tmp/g2-vg.t' // &
         achar(10) // &
         'valgrind -q /bin/true > /dev/null 2>&1 || exit 77' // &
         achar(10) // &
         'valgrind -q --error-exitcode=99 "$CAP" encode schema/common.' // &
         'capnp Vec3 < /tmp/g2-vg.t > /dev/null 2>&1 || exit 1' // &
         achar(10) // &
         'printf ' // &
         achar(39) // &
         '(textBox = (value = "hi"), boxes = [(value = "a"), (value = ' // &
         '"b")])\n' // &
         achar(39) // &
         ' | capnp convert text:binary schema/box.capnp BoxUse > /tmp/' // &
         'g2-vg.in' // &
         achar(10) // &
         'for t in canonical binary; do' // &
         achar(10) // &
         '  valgrind -q --error-exitcode=99 --leak-check=full --show-l' // &
         'eak-kinds=all --errors-for-leak-kinds=all \' // &
         achar(10) // &
         '    "$CAP" convert --segment-size=2 binary:$t schema/box.cap' // &
         'np BoxUse < /tmp/g2-vg.in > /dev/null 2>&1 || exit 1' // &
         achar(10) // &
         'done')
   end subroutine case_41
end program test_gate2

!> Differentials against capnp 1.4.0 for the inputs the codecs used to
!> reject or reshape, plus a message just past the default reader budget.
module test_edges
   use testdrive, only: new_unittest, unittest_type, error_type, check, test_failed
   use, intrinsic :: iso_fortran_env, only: int64
   use, intrinsic :: iso_c_binding, only: c_int
   use capnp
   use capnp_dynamic
   use capnp_text
   use cli_path, only: capnpf_setup, have_capnp, schema_skip
   implicit none
   private
   public :: collect_edges, release_edges_tmp

   character(len=:), allocatable :: tmp

   interface
      function c_getpid() bind(c, name="getpid") result(pid)
         import :: c_int
         integer(c_int) :: pid
      end function c_getpid
   end interface

contains

   subroutine collect_edges(testsuite)
      type(unittest_type), allocatable, intent(out) :: testsuite(:)
      character(len=16) :: buf
      write (buf, '(i0)') int(c_getpid())
      tmp = tmp_parent()//'/capnpf-edges-'//trim(buf)
      ! One assignment per case. An array constructor of these values
      ! leaves the case-name temporaries allocated on gfortran.
      allocate (testsuite(12))
      testsuite(1) = new_unittest("cpp-match", run_cpp_match)
      testsuite(11) = new_unittest("bare-exponent", run_bare_exponent)
      testsuite(2) = new_unittest("text-layout", run_text_layout)
      testsuite(3) = new_unittest("nest-depth", run_nest_depth)
      testsuite(4) = new_unittest("canonical-depth", run_canonical_depth)
      testsuite(5) = new_unittest("text-depth", run_text_depth)
      testsuite(6) = new_unittest("corrupt-input", run_corrupt_input)
      testsuite(7) = new_unittest("segment-sweep", run_segment_sweep)
      testsuite(8) = new_unittest("far-landing-pad", run_far_pad)
      testsuite(9) = new_unittest("huge-list", run_huge_list)
      testsuite(10) = new_unittest("oversize-flat", run_oversize_flat)
      testsuite(12) = new_unittest("prefix-overwrite", run_prefix_overwrite)
   end subroutine collect_edges

   subroutine release_edges_tmp()
      if (allocated(tmp)) call execute_command_line('rm -rf -- '//tmp, wait=.true.)
   end subroutine release_edges_tmp

   function tmp_parent() result(parent)
      character(len=:), allocatable :: parent
      character(len=512) :: env
      integer :: n, st
      call get_environment_variable('TMPDIR', env, length=n, status=st)
      if (st /= 0 .or. n < 1) then
         parent = '/tmp'
         return
      end if
      parent = env(1:n)
      if (parent(len(parent):len(parent)) == '/') parent = parent(:len(parent) - 1)
   end function tmp_parent

   subroutine check_(error, cond, name)
      type(error_type), allocatable, intent(inout) :: error
      logical, intent(in) :: cond
      character(len=*), intent(in) :: name
      if (allocated(error)) return
      call check(error, cond, name)
   end subroutine check_

   function sh(cmd) result(ok)
      character(len=*), intent(in) :: cmd
      logical :: ok
      integer :: st, cs
      st = 0
      cs = 0
      call execute_command_line(cmd, exitstat=st, cmdstat=cs, wait=.true.)
      ok = cs == 0 .and. st == 0
   end function sh

   function capnp_bin() result(y)
      logical :: y
      y = sh('command -v capnp >/dev/null 2>&1')
   end function capnp_bin


   subroutine spit(path, text, err)
      character(len=*), intent(in) :: path, text
      integer, intent(out) :: err
      integer :: u, ios
      err = 0
      open (newunit=u, file=path, status='replace', action='write', iostat=ios)
      if (ios /= 0) then
         err = ios
         return
      end if
      write (u, '(a)', iostat=ios) text
      if (ios /= 0) err = ios
      close (u)
   end subroutine spit

   !> A bare exponent stores signed 0 and later fields still decode.
   subroutine run_bare_exponent(error)
      type(error_type), allocatable, intent(out) :: error
      character(len=*), parameter :: sch = &
         '@0xbbbbbbbbbbbbbbbb;'//achar(10)// &
         'struct F { x @0 :Float32 = 2.5; y @1 :Float64 = 2.5;'// &
         ' zs @2 :List(Float64); }'
      integer :: err
      if (.not. have_capnp()) then
         call schema_skip(error)
         return
      end if
      if (.not. sh('mkdir -p '//tmp)) then
         call test_failed(error, 'mkdir')
         return
      end if
      call spit(tmp//'/bare.capnp', sch, err)
      call check_(error, err == 0, 'bare: schema')
      call bare_one(error, '(y = 1e)', 'y 1e')
      call bare_one(error, '(y = -1e)', 'y -1e')
      call bare_one(error, '(x = 1E-)', 'x 1E-')
      call bare_one(error, '(y = 1.2e)', 'y 1.2e')
      call bare_one(error, '(y = 1.e+)', 'y 1.e+')
      call bare_one(error, '(y = 1e, x = 9)', 'later field')
      call bare_one(error, '(zs = [1e, 2])', 'list tail')
      call bare_one(error, '(zs = [-1e, 3])', 'signed list')
      call bare_one(error, '(y = 1e2)', 'y 1e2')
      call bare_one(error, '(x = 1.)', 'x 1.')
      call bare_one(error, '(y = 1ea)', 'y 1ea')
      call bare_one(error, '(y = 1e.)', 'y 1e.')
      call bare_one(error, '(y = (1e), x = 9)', 'paren later')
      call bare_one(error, '(y = (-1e), x = 9)', 'signed paren')
      call bare_one(error, '(y = (1e,), x = 9)', 'paren comma')
      call bare_one(error, '(y = (1e, 2), x = 9)', 'tuple unset')
      call bare_one(error, '(zs = [(1e), 2])', 'list paren')
      call bare_one(error, '(zs = [(-1e), 3])', 'list signed paren')
      call bare_one(error, '(zs = [(-1e, 2), 3])', 'list tuple')
      call bare_one(error, '(y = .e)', 'dot e')
      call bare_one(error, '(y = .foo)', 'dot foo')
      call bare_one(error, '(y = .e, x = 9)', 'dot e later')
      call bare_one(error, '(y = .5e, x = 9)', 'dot 5e')
      call bare_one(error, '(y = .e+)', 'dot e plus')
      call bare_one(error, '(y = -.e)', 'signed dot e')
      call bare_one(error, '(y = 1e) (x = 1)', 'next message')
      call bare_one(error, '(y = 1ea) (x = 1)', 'hard stops stream')
   end subroutine run_bare_exponent

   subroutine bare_one(error, payload, label)
      type(error_type), allocatable, intent(inout) :: error
      character(len=*), intent(in) :: payload, label
      character(len=:), allocatable :: cmd
      integer :: err
      if (allocated(error)) return
      call spit(tmp//'/in.txt', payload, err)
      if (err /= 0) then
         call test_failed(error, 'bare: write '//label)
         return
      end if
      cmd = capnpf_setup()//' && capnp convert text:binary '//tmp//'/bare.capnp F < ' &
         //tmp//'/in.txt > '//tmp//'/ref.out 2>'//tmp//'/ref.err; echo $? > '//tmp//'/ref.rc' &
         //' && "$CAP" convert text:binary '//tmp//'/bare.capnp F < ' &
         //tmp//'/in.txt > '//tmp//'/ours.out 2>'//tmp//'/ours.err; echo $? > '//tmp//'/ours.rc' &
         //' && cmp -s '//tmp//'/ref.rc '//tmp//'/ours.rc' &
         //' && cmp -s '//tmp//'/ref.out '//tmp//'/ours.out'
      call check_(error, sh(cmd), 'bare: '//label)
   end subroutine bare_one

   subroutine run_cpp_match(error)
      type(error_type), allocatable, intent(out) :: error
      character(len=*), parameter :: sch = &
         'using Json = import "/capnp/compat/json.capnp";'//achar(10)// &
         '@0x9a1b2c3d4e5f6071;'//achar(10)// &
         'struct Box { n @0 :Int32 = 9; m @1 :Int32 = 4; }'//achar(10)// &
         'struct All {'//achar(10)// &
         '  i8 @0 :Int8; u8 @1 :UInt8; i32 @2 :Int32; i64 @3 :Int64; u64 @4 :UInt64;'//achar(10)// &
         '  f64 @5 :Float64; txt @6 :Text; dat @7 :Data;'//achar(10)// &
         '  hx @8 :Data $Json.hex; b64 @9 :Data $Json.base64; col @10 :Color;'//achar(10)// &
         '  li32 @11 :List(Int32); b @12 :Bool; v @13 :Void; box @14 :Box;'//achar(10)// &
         '  uu @15 :UInt64 = 17; count @16 :Int32 = -7; ratio @17 :Float64 = 2.5;'//achar(10)// &
         '  lt @18 :List(Text); le @19 :List(Color); ll @20 :List(List(Int32));'//achar(10)// &
         '  g :group { gx @21 :Int32 = 4; }'//achar(10)// &
         '  job :union {'//achar(10)// &
         '    none @22 :Void; label @23 :Text; num @24 :Int32 = 42; inner @25 :Box;'//achar(10)// &
         '  }'//achar(10)// &
         '  u @26 :U; hold @27 :Hold; arm @28 :Arm;'//achar(10)// &
         '  fe @29 :FE; ff @30 :FF; fs @31 :FS; fd @32 :FD; fl @33 :FL;'//achar(10)// &
         '  fg @34 :FG; fes @35 :List(FE); fss @36 :List(FS);'//achar(10)// &
         '  kid @37 :Kid; lead @38 :Lead;'//achar(10)// &
         '}'//achar(10)// &
         'struct Hold { b @0 :Bool = true; }'//achar(10)// &
         'struct Arm { union { a @0 :Int32 = 3; empty :group { z @1 :Void; } } }'//achar(10)// &
         'struct U { union { ua @0 :Int32; uc @1 :Box; } }'//achar(10)// &
         'enum Color { red @0; blue @1; }'//achar(10)// &
         'struct FE { col @0 :Color; n @1 :Int32 = 9; }'//achar(10)// &
         'struct FF { y @0 :Float64 = 2.5; n @1 :Int32 = 9; }'//achar(10)// &
         'struct FS { box @0 :Box; n @1 :Int32 = 9; }'//achar(10)// &
         'struct FD { dat @0 :Data; n @1 :Int32 = 9; }'//achar(10)// &
         'struct FL { li @0 :List(Int32); n @1 :Int32 = 9; }'//achar(10)// &
         'struct FG { g :group { gx @0 :Int32 = 4; } n @1 :Int32 = 9; }'//achar(10)// &
         'struct Kid { kid @0 :Kid; }'//achar(10)// &
         'struct Lead { g :group { v @0 :Int32; } }'//achar(10)// &
         'struct GBox(T) { value @0 :T; label @1 :Text; }'//achar(10)// &
         'struct Use { bt @0 :GBox(Text); bd @1 :GBox(Data);'//achar(10)// &
         '  bl @2 :List(GBox(Text)); i32 @3 :Int32; }'//achar(10)// &
         'struct Nest {'//achar(10)// &
         '  g :group {'//achar(10)// &
         '    u :union { unone @0 :Void; ulabel @1 :Text; unum @2 :Int32 = 42; }'//achar(10)// &
         '    extra @3 :Int32 = 7;'//achar(10)// &
         '  }'//achar(10)// &
         '}'//achar(10)// &
         'struct Wrap {'//achar(10)// &
         '  g :group {'//achar(10)// &
         '    union { wnone @0 :Void; wlabel @1 :Text; }'//achar(10)// &
         '    inn :group {'//achar(10)// &
         '      union { inone @2 :Void; ilabel @3 :Text; inum @4 :Int32 = 42; }'//achar(10)// &
         '    }'//achar(10)// &
         '  }'//achar(10)// &
         '}'//achar(10)// &
         'struct HoldU {'//achar(10)// &
         '  g :group {'//achar(10)// &
         '    box :group { union { bnone @0 :Void; blabel @1 :Text; } }'//achar(10)// &
         '    other @2 :Text;'//achar(10)// &
         '  }'//achar(10)// &
         '}'//achar(10)// &
         'struct Row {'//achar(10)// &
         '  g :group {'//achar(10)// &
         '    u :union { none @0 :Void; label @1 :Text; num @2 :Int32 = 42; }'//achar(10)// &
         '  }'//achar(10)// &
         '}'//achar(10)// &
         'struct Rows { items @0 :List(Row); }'//achar(10)// &
         'struct NestHold {'//achar(10)// &
         '  nest :group {'//achar(10)// &
         '    inner :group {'//achar(10)// &
         '      union { p @0 :Int32; q @1 :Text; }'//achar(10)// &
         '      r @2 :Int32 = 3;'//achar(10)// &
         '    }'//achar(10)// &
         '    extra @3 :Int32 = 5;'//achar(10)// &
         '  }'//achar(10)// &
         '  i32 @4 :Int32;'//achar(10)// &
         '}'//achar(10)// &
         'struct NestG { outer :group { union {'//achar(10)// &
         '  inner :group { union { p @0 :Int32; q @1 :Text; } r @2 :Int32; }'//achar(10)// &
         '  n @3 :Int32; } z @4 :Int32; } }'//achar(10)// &
         'struct Nest0 { outer :group { union {'//achar(10)// &
         '  inner :group { union { q @0 :Text; p @1 :Int32; } r @2 :Int32; }'//achar(10)// &
         '  n @3 :Int32; } } }'//achar(10)// &
         'struct Side { g :group { union { a @0 :Int32; b @1 :Text; }'//achar(10)// &
         '  extra :group { union { p @2 :Int32; q @3 :Text; } r @4 :Int32; } } }'//achar(10)// &
         'struct BoxU { g :group { u :union { box @0 :Box; n @1 :Int32; }'//achar(10)// &
         '  extra @2 :Int32 = 5; } }'//achar(10)// &
         'struct OwnU { g :group { union { box @0 :Box; n @1 :Int32; }'//achar(10)// &
         '  extra @2 :Int32 = 5; } }'//achar(10)// &
         'struct TextU { g :group { u :union { q @0 :Text; n @1 :Int32; }'//achar(10)// &
         '  extra @2 :Int32 = 5; } }'//achar(10)// &
         'struct ListU { g :group { u :union { xs @0 :List(Int32); n @1 :Int32; }'//achar(10)// &
         '  extra @2 :Int32 = 5; } }'//achar(10)// &
         'struct DefU { g :group { union { box @0 :Box = (n = 2, m = 6); n @1 :Int32; }'//achar(10)// &
         '  extra @2 :Int32 = 5; } }'//achar(10)// &
         'struct WrapU { g :group { union {'//achar(10)// &
         '  inner :group { u :union { box @0 :Box; n @1 :Int32; } }'//achar(10)// &
         '  other @2 :Int32; } } }'//achar(10)// &
         'struct SideU { g :group { union { a @0 :Int32; b @1 :Text; }'//achar(10)// &
         '  side :group { u :union { box @2 :Box; n @3 :Int32; } } } }'//achar(10)// &
         'struct ArmHold { hold :group { union {'//achar(10)// &
         '  g :group { union { p @0 :Int32; q @1 :Text; } r @2 :Int32; }'//achar(10)// &
         '  b @3 :Int32; } } }'//achar(10)// &
         'struct DefG { g :group { union { t @0 :Text = "fallback";'//achar(10)// &
         '  n @1 :Int32; } x @2 :Int32; } }'//achar(10)// &
         'struct BoxArm { g :group { union { box @0 :Box; n @1 :Int32; } } }'//achar(10)// &
         'struct Bits { i8 @0 :Int8; i16 @1 :Int16; i32 @2 :Int32;'//achar(10)// &
         '  u8 @3 :UInt8; u16 @4 :UInt16; u32 @5 :UInt32; li8 @6 :List(Int8); }'//achar(10)
      integer :: err
      if (.not. have_capnp()) then
         call schema_skip(error)
         return
      end if
      if (.not. sh('mkdir -p '//tmp)) then
         call test_failed(error, 'mkdir')
         return
      end if
      call spit(tmp//'/all.capnp', sch, err)
      call check_(error, err == 0, 'edges: wrote schema')
      call match(error, '((i8 = 1))', 'text:text', 'nested root struct')
      call match(error, '((i8 = 1),)', 'text:text', 'nested root trailing comma')
      call match(error, '(i32 = (5))', 'text:text', 'parenthesized integer')
      call match(error, '(txt = ("a"))', 'text:text', 'parenthesized text')
      call match(error, '(li32 = ([1,2]))', 'text:text', 'parenthesized list')
      call match(error, '(f64 = (1.5))', 'text:text', 'parenthesized float')
      call match(error, '(f64 = (-1.5,))', 'text:text', 'parenthesized negative float')
      call match(error, '(col = ((red),))', 'text:text', 'parenthesized enum')
      call match(error, '(li32 = [(1), (2,)])', 'text:text', 'parenthesized list items')
      call match(error, '(i32 = -(5))', 'text:text', 'negated paren fails')
      call match(error, '(i32 = (5, 6))', 'text:binary', '2-item tuple leaves default', &
                 .true.)
      call match(error, '(i32 = (5, 6), u8 = 3)', 'text:binary', 'tuple keeps later field', &
                 .true.)
      call match(error, '(f64 = (1.5, 2.5), i32 = 4)', 'text:binary', &
                 'float tuple keeps later', .true.)
      call match(error, '(b = (false, true))', 'text:binary', 'bool tuple leaves default', &
                 .true.)
      call match(error, '(txt = ("a", "b"))', 'text:binary', 'text tuple leaves default', &
                 .true.)
      call match(error, '(li32 = [(1, 2)])', 'text:binary', 'list tuple item is 0', &
                 .true.)
      call match(error, '(f64 = (1e, 2))', 'text:binary', 'bare tuple leaves default', &
                 .true.)
      call match(error, '(nope = 1, i32 = 2)', 'text:binary', 'unknown keeps later field', &
                 .true.)
      call match(error, '(i32 = 1, nope = 2, u8 = 3)', 'text:binary', &
                 'unknown mid keeps tail', .true.)
      call match(error, '(i32 = 1,, u8 = 2)', 'text:binary', 'empty struct slot keeps tail', &
                 .true.)
      call match(error, '(, i32 = 2)', 'text:binary', 'leading struct comma', .true.)
      call match(error, '(box = (nope = 1, n = 08))', 'text:binary', &
                 'unknown and failed field keeps struct', .true.)
      call match(error, '(box = (n = 08, nope = 1))', 'text:binary', &
                 'failed field and unknown keeps struct', .true.)
      call match(error, '(box = (nope = 08))', 'text:binary', &
                 'unknown broken value leaves struct unset', .true.)
      call match(error, '(box = (,))', 'text:binary', &
                 '1 empty slot leaves struct unset', .true.)
      call match(error, '(box = (,,))', 'text:binary', &
                 '2 empty slots keep struct', .true.)
      call match(error, '(box = (n = 08,,))', 'text:binary', &
                 'failed field plus empty slot keeps struct', .true.)
      call match(error, '(box = (5, 6))', 'text:binary', &
                 '2 positional items keep defaults', .true.)
      call match(error, '(box = (5, m = 6))', 'text:binary', &
                 'positional item does not set the first field', .true.)
      call match(error, '(box = (5, 6), i32 = 4)', 'text:binary', &
                 'positional tuple keeps the later field', .true.)
      call match(error, '(box = (true))', 'text:binary', &
                 'literal shorthand leaves struct unset', .true.)
      call match(error, '(box = (n = true))', 'text:binary', &
                 'literal field keeps struct', .true.)
      call match(error, '(i32 = true)', 'text:binary', &
                 'literal type miss stays soft', .true.)
      call match(error, '(b = (false))', 'text:binary', 'paren false stores')
      call match(error, '(b = (foo, true), i32 = 4)', 'text:binary', &
                 'bool name tuple keeps later', .true.)
      call match(error, '(b = (foo true), i32 = 4)', 'text:binary', &
                 'bool name tokens keep later', .true.)
      call match(error, '(b = (foo))', 'text:binary', 'bool paren name is hard', .true.)
      call match(error, '(b = (foo,))', 'text:binary', 'bool paren name comma is hard', &
                 .true.)
      call match(error, '(txt = (foo, "a"), i32 = 4)', 'text:binary', &
                 'text name tuple keeps later', .true.)
      call match(error, '(col = (red))', 'text:binary', 'paren enum stores')
      call match(error, '(col = (foo, red), i32 = 4)', 'text:binary', &
                 'enum name tuple keeps later', .true.)
      call match(error, '(dat = (foo, 0x"61"), i32 = 4)', 'text:binary', &
                 'data name tuple keeps later', .true.)
      call match(error, '(v = (foo, void), i32 = 4)', 'text:binary', &
                 'void name tuple keeps later', .true.)
      call match(error, '(b = (foo, true)) (i32 = 4)', 'text:binary', &
                 'name tuple then next message', .true.)
      call match(error, '(box = (n = 5, 6), i32 = 4)', 'text:binary', &
                 'struct unnamed tail keeps field', .true.)
      call match(error, '(box = ((5, 6)))', 'text:binary', &
                 'wrapped struct tuple stays empty', .true.)
      call match(error, '(box = (foo, 5))', 'text:binary', &
                 'struct name tuple stays soft', .true.)
      call match(error, '(b = .foo)', 'text:binary', 'bool absolute name', .true.)
      call match(error, '(txt = .foo)', 'text:binary', 'text absolute name', .true.)
      call match(error, '(col = .red)', 'text:binary', 'enum absolute name', .true.)
      call match(error, '(dat = .foo)', 'text:binary', 'data absolute name', .true.)
      call match(error, '(v = .foo)', 'text:binary', 'void absolute name', .true.)
      call match(error, '(li32 = .foo)', 'text:binary', 'list absolute name', .true.)
      call match(error, '(b = (.foo))', 'text:binary', 'parenthesized absolute name', .true.)
      call match(error, '(b = (.foo, true), i32 = 4)', 'text:binary', &
                 'absolute name tuple keeps the later field', .true.)
      call match(error, '(b = ((.foo), true))', 'text:binary', &
                 'wrapped absolute name tuple stays soft', .true.)
      call match(error, '(b = (.foo, true)) (i32 = 4)', 'text:binary', &
                 'absolute name tuple then the next message', .true.)
      call match(error, '(li32 = [(.foo, 1), 4])', 'text:binary', &
                 'list tuple with an absolute name keeps the tail', .true.)
      call match(error, '(b = (true.x))', 'text:binary', &
                 'bool member writes nothing', .true.)
      call match(error, '(b = ((true).x))', 'text:binary', &
                 'layered bool member writes nothing', .true.)
      call match(error, '(i32 = (5).x)', 'text:binary', &
                 'int member writes nothing', .true.)
      call match(error, '(i32 = (foo(1)), u8 = 3)', 'text:binary', &
                 'application writes nothing', .true.)
      call match(error, '(i32 = (5)extra, u8 = 3)', 'text:binary', &
                 'paren junk keeps the later field', .true.)
      call match(error, '(i32 = (08).x)', 'text:binary', &
                 'broken octal member writes nothing', .true.)
      call match(error, '(i32 = (5, 6).x)', 'text:binary', &
                 'tuple member writes nothing', .true.)
      call match(error, '(col = (true, red), i32 = 4)', 'text:binary', &
                 'enum literal tuple keeps later', .true.)
      call match(error, '(le = [(true), red])', 'text:binary', &
                 'enum list literal writes nothing', .true.)
      call match(error, '(txt = ''ab'')', 'text:binary', &
                 'text single quote writes nothing', .true.)
      call match(error, '(i32 = 4, txt = ''z'')', 'text:binary', &
                 'single quote drops the earlier field', .true.)
      call match(error, '(b = .5)', 'text:binary', 'bool leading dot stays soft', .true.)
      call match(error, '(lt = ["a", .foo])', 'text:binary', 'text list absolute name', .true.)
      call match(error, '(le = [red, .blue])', 'text:binary', 'enum list absolute name', .true.)
      call match(error, '(box = (nope = .foo))', 'text:binary', &
                 'unknown field skips absolute name', .true.)
      call match(error, '(box = ( , ))', 'text:binary', 'spaced empty slot is not a struct', &
                 .true.)
      call match(error, '(box = ((,)))', 'text:binary', 'wrapped empty slot stays unset', .true.)
      call match(error, '(box = ((n = 1), (m = 2)))', 'text:binary', &
                 'unnamed tuple keeps defaults', .true.)
      call match(error, '(box = (n = 1, (m = 2)))', 'text:binary', &
                 'named field survives unnamed tail', .true.)
      call match(error, '(box = ((n = 1), m = 2))', 'text:binary', &
                 'later name survives unnamed head', .true.)
      call match(error, '(g = (5, 6))', 'text:binary', 'group tuple leaves the default', .true.)
      call match(error, '(li32 = ([1], [2]))', 'text:binary', 'list tuple stays unset', .true.)
      call match(error, '(li32 = ([1,],))', 'text:binary', 'parenthesized list trailing comma')
      call match(error, '(li32 = ([1],,))', 'text:binary', 'list with a second empty stays unset', &
                 .true.)
      call match(error, '(ll = ([[1]], [[2]]))', 'text:binary', 'nested list tuple stays unset', &
                 .true.)
      call match(error, '(job = (num = 08), i32 = 4)', 'text:binary', &
                 'failed union value keeps the prior arm', .true.)
      call match(error, '(job = (num = (08)), i32 = 4)', 'text:binary', &
                 'parenthesized union value keeps the prior arm', .true.)
      call match(error, '(job = (label = "z", num = 08), i32 = 4)', 'text:binary', &
                 'failed arm leaves the stored text', .true.)
      call match(error, '(job = (label = "z", num = 3))', 'text:binary', &
                 'later arm keeps the earlier text bytes', .true.)
      call match(error, '(job = (inner = (n = 08)), i32 = 4)', 'text:binary', &
                 'failed struct arm stays unset', .true.)
      call match(error, '(job = (inner = (n = (08))), i32 = 4)', 'text:binary', &
                 'parenthesized struct arm is stored', .true.)
      call match(error, '(u = (ua = 3, uc = (n = 1)))', 'text:binary', &
                 'union arm leaves the previous data word', .true.)
      call match(error, '(uu = -9223372036854775809)', 'text:binary', &
                 'unsigned magnitude past 2^63 stays default', .true.)
      call match(error, '(uu = -9223372036854775808)', 'text:binary', &
                 'unsigned magnitude 2^63 stores 0', .true.)
      call match(error, '(u8 = 9223372036854775808)', 'text:binary', &
                 'uint8 magnitude at 2^63 saturates', .true.)
      call match(error, '(u8 = 0x8000000000000000)', 'text:binary', &
                 'uint8 hex magnitude at 2^63 saturates', .true.)
      call match(error, '(u8 = 18446744073709551615, i32 = 4)', 'text:binary', &
                 'uint8 magnitude at 2^64-1 keeps the later field', .true.)
      call match(error, '(hold = (b = 1))', 'text:binary', &
                 'bool expression keeps the struct', .true.)
      call match(error, '(hold = (b = 08))', 'text:binary', &
                 'broken bool token leaves the struct unset', .true.)
      call match(error, '(g = (gx = 08))', 'text:binary', &
                 'broken group field keeps the group', .true.)
      call match(error, '(arm = (empty = 1))', 'text:binary', &
                 'group arm is selected at init', .true.)
      call match(error, '(arm = (empty = 08))', 'text:binary', &
                 'unparsed group value leaves the arm', .true.)
      call match(error, '(arm = (empty = .5))', 'text:binary', &
                 'dot number leaves the group arm', .true.)
      call match(error, '(arm = (empty = "a"))', 'text:binary', &
                 'string expression selects the group arm', .true.)
      call match(error, '(arm = (empty = [1]))', 'text:binary', &
                 'list expression selects the group arm', .true.)
      call match(error, '(arm = (a = 4, empty = 08))', 'text:binary', &
                 'broken group value keeps the prior arm', .true.)
      call match(error, '(arm = (empty = (08)))', 'text:binary', &
                 'parenthesized broken group value selects the arm', .true.)
      call match(error, '(arm = (empty = -true))', 'text:binary', &
                 'minus name leaves the group arm unset', .true.)
      call match(error, '(g = (gx = 1), g = 08)', 'text:binary', &
                 'broken group value keeps the earlier bits', .true.)
      call match(error, '(g = (gx = 1), g = -"hi")', 'text:binary', &
                 'minus string keeps the earlier group bits', .true.)
      call match(error, '(box = (n = "hi"))', 'text:binary', &
                 'string keeps the struct', .true.)
      call match(error, '(box = (n = "a" "b"))', 'text:binary', &
                 'adjacent strings keep the struct', .true.)
      call match(error, '(box = (n = [1]))', 'text:binary', &
                 'list keeps the struct', .true.)
      call match(error, '(box = (n = 0x"61"))', 'text:binary', &
                 'data literal keeps the struct', .true.)
      call match(error, '(box = (m = "hi"))', 'text:binary', &
                 'second field string keeps the struct', .true.)
      call match(error, '(box = (n = "hi"), i32 = 4)', 'text:binary', &
                 'string struct keeps the later field', .true.)
      call match(error, '(box = (n = -true))', 'text:binary', &
                 'minus name leaves the struct unset', .true.)
      call match(error, '(box = (n = -"hi"))', 'text:binary', &
                 'minus string leaves the struct unset', .true.)
      call match(error, '(box = (n = -inf))', 'text:binary', &
                 'minus inf keeps the struct', .true.)
      call match(error, '(hold = (b = -"hi"))', 'text:binary', &
                 'minus string leaves the bool struct unset', .true.)
      call match(error, '(u = (uc = "hi"))', 'text:binary', &
                 'struct arm keeps the union struct', .true.)
      call match(error, '(u = (uc = (n = "hi")))', 'text:binary', &
                 'wrong type inside a struct arm', .true.)
      call match(error, '(job = (inner = (n = "hi")))', 'text:binary', &
                 'wrong type selects the struct arm', .true.)
      call match(error, '(job = (label = "z", num = "hi"))', 'text:binary', &
                 'wrong type leaves the earlier text', .true.)
      call match(error, '(arm = (a = "hi"))', 'text:binary', &
                 'wrong type keeps the default arm', .true.)
      call match(error, '(b = false junk, i32 = 4)', 'text:binary', &
                 'second token leaves the bool and keeps i32', .true.)
      call match(error, '(box = (n = 1) junk, i32 = 4)', 'text:binary', &
                 'second token leaves the struct and keeps i32', .true.)
      call match(error, '(txt = "a" junk, i32 = 4)', 'text:binary', &
                 'second token leaves the text and keeps i32', .true.)
      call match(error, '(col = (true))', 'text:binary', &
                 'parenthesized literal on an enum writes nothing', .true.)
      call match(error, '(txt = true)', 'text:binary', &
                 'text literal still prints', .true.)
      call match(error, '(dat = true)', 'text:binary', &
                 'data literal still prints', .true.)
      call match(error, '(li32 = foo)', 'text:binary', &
                 'list name writes nothing', .true.)
      call match(error, '(lt = red)', 'text:binary', &
                 'text list name writes nothing', .true.)
      call match(error, '(i32 = 1) junk', 'text:binary', &
                 'trailing name writes nothing', .true.)
      call match(error, '(i32 = ''a'')', 'text:binary', &
                 'single quote writes nothing', .true.)
      call match(error, '(i32 = 1;)', 'text:binary', &
                 'semicolon writes nothing', .true.)
      call match(error, '(i32 = {1})', 'text:binary', &
                 'brace writes nothing', .true.)
      call match(error, '(i32 = 1\2)', 'text:binary', &
                 'backslash writes nothing', .true.)
      call match(error, '(txt = "it''s")', 'text:binary', &
                 'quote inside text still prints', .true.)
      call match(error, '(i32 = 1) # it''s', 'text:binary', &
                 'quote inside comment still prints', .true.)
      call match(error, '(i32 = 1) (i32 = 2) junk', 'text:binary', &
                 'trailing name keeps the earlier message', .true.)
      call match(error, '(u = (uc = (n = 08)))', 'text:binary', &
                 'failed struct arm leaves the union', .true.)
      call match(error, '(li32 = [1,,2])', 'text:binary', 'empty list item keeps tail', &
                 .true.)
      call match(error, '(li32 = [,1])', 'text:binary', 'empty list lead', .true.)
      call match(error, '(li32 = [1,,2], i32 = 4)', 'text:binary', &
                 'empty list keeps later field', .true.)
      call match(error, '(i32 = [1], li32 = [2])', 'text:binary', &
                 'list on a scalar keeps a later list', .true.)
      call match(error, '(col = [1,2], lt = ["a"], ll = [[3]])', 'text:binary', &
                 'list on an enum keeps later lists', .true.)
      call match(error, '((i8 = 1), u8 = 2)', 'text:text', 'mixed tuple fails')
      call match(error, '(i32 = - 1)', 'text:text', 'space after minus')
      call match(error, '(i32=-1)', 'text:text', 'glued minus fails')
      call match(error, '(u64 = -0)', 'text:text', 'unsigned negative zero')
      call match(error, '(u64 = - 0)', 'text:text', 'unsigned spaced zero')
      call match(error, '(u8 = -1)', 'text:text', 'unsigned minus one fails')
      call match(error, '(i8 = 18446744073709551616)', 'text:text', 'i8 wraps 2^64')
      call match(error, '(i8 = 18446744073709551617)', 'text:text', 'i8 wraps 2^64+1')
      call match(error, '(i8 = 128)', 'text:text', 'i8 128 fails')
      call match(error, '(i32 = 010)', 'text:text', 'octal literal')
      call match(error, '(i32 = 0X10)', 'text:binary', 'uppercase hex fails', .true.)
      call match(error, '(i32 = 1a)', 'text:binary', 'number glued letter', .true.)
      call match(error, '(i32 = 1_)', 'text:binary', 'number glued underscore', .true.)
      call match(error, '(f64 = 5..1)', 'text:binary', 'number glued dot', .true.)
      call match(error, '(i32 = 1.a)', 'text:binary', 'fraction glued letter', .true.)
      call match(error, '(i32 = -1a)', 'text:binary', 'signed glued letter', .true.)
      call match(error, '(nope = 1a)', 'text:binary', 'unknown field glued number', .true.)
      call match(error, '(txt = "1a")', 'text:binary', 'glued digits inside text')
      call match(error, '(i32 = 1) # 1a', 'text:binary', 'glued digits inside comment')
      call match(error, '(i32 = 0x1g)', 'text:binary', 'hex glued letter', .true.)
      call match(error, '(i32 = 0x)', 'text:binary', 'hex with no digits', .true.)
      call match(error, '(f64 = 1ea)', 'text:binary', 'exponent glued letter', .true.)
      call match(error, '(f64 = infg)', 'text:binary', 'unknown float word', .true.)
      call match(error, '(f64 = foo)', 'text:binary', 'unknown float name', .true.)
      call match(error, '(i32 = foo)', 'text:binary', 'unknown int name', .true.)
      call match(error, '(col = foo)', 'text:binary', 'unknown enum name', .true.)
      call match(error, '(txt = foo)', 'text:binary', 'unknown text name', .true.)
      call match(error, '(dat = foo)', 'text:binary', 'unknown data name', .true.)
      call match(error, '(b = foo)', 'text:binary', 'unknown bool name', .true.)
      call match(error, '(b = 1a)', 'text:binary', 'bool glued number', .true.)
      call match(error, '(v = foo)', 'text:binary', 'unknown void name', .true.)
      call match(error, '(li32 = [1a])', 'text:binary', 'list glued number', .true.)
      call match(error, '(li32 = [foo])', 'text:binary', 'list unknown name', .true.)
      call match(error, '(i32 = 08)', 'text:binary', 'bad octal still prints', .true.)
      call match(error, '(f64 = 08.5)', 'text:binary', 'octal then fraction', .true.)
      call match(error, '(f64 = 09.25)', 'text:binary', 'octal then fraction 9', .true.)
      call match(error, '(f64 = 08e1)', 'text:binary', 'octal then exponent', .true.)
      call match(error, '(f64 = 1 e2)', 'text:binary', 'number then name', .true.)
      call match(error, '(i32 = 1 2)', 'text:binary', '2 decimal tokens', .true.)
      call match(error, '(i32 = 01 8)', 'text:binary', 'octal then digit', .true.)
      call match(error, '(i32 = 1 2, u8 = 3)', 'text:binary', 'second token keeps later field', &
                 .true.)
      call match(error, '(li32 = [1 2])', 'text:binary', 'list 2 tokens', .true.)
      call match(error, '(li32 = [08.5])', 'text:binary', 'list octal fraction', .true.)
      call match(error, '(li32 = [1, 08, 3])', 'text:binary', 'list octal then value', .true.)
      call match(error, '(li32 = [1, 1 2, 3])', 'text:binary', 'list second token then value', &
                 .true.)
      call match(error, '(li32 = [1, +1, 3])', 'text:binary', 'list plus then value', .true.)
      call match(error, '(li32 = [1, 1., 3])', 'text:binary', 'list fraction then value', .true.)
      call match(error, '(li32 = [1, 08, 3], i32 = 4)', 'text:binary', &
                 'list fault keeps later field', .true.)
      call match(error, '(li32 = [(08), 3])', 'text:binary', &
                 'paren octal keeps next element', .true.)
      call match(error, '(li32 = [(010), (08), 4])', 'text:binary', &
                 'paren octal between values', .true.)
      call match(error, '(li32 = [(08,), 3])', 'text:binary', &
                 'paren octal trailing comma', .true.)
      call match(error, '(li32 = [(010, 6), 3])', 'text:binary', &
                 'paren octal tuple drops head', .true.)
      call match(error, '(count = (010, 6))', 'text:binary', &
                 'paren octal tuple stays unset', .true.)
      call match(error, '(count = (08), ratio = 1.25)', 'text:binary', &
                 'paren octal keeps later field', .true.)
      call match(error, '(count = (010,))', 'text:binary', 'count paren octal trailing comma')
      call match(error, '(box = (n = 08))', 'text:binary', &
                 'struct sole octal stays unset', .true.)
      call match(error, '(box = (n = 08), count = 4)', 'text:binary', &
                 'struct sole octal keeps field', .true.)
      call match(error, '(box = (n = 08, m = 6))', 'text:binary', &
                 'struct octal keeps sibling', .true.)
      call match(error, '(box = (n = 010))', 'text:binary', 'struct octal value')
      call match(error, '(uu = -010)', 'text:binary', 'negative octal unsigned', .true.)
      call match(error, '(uu = -08)', 'text:binary', 'negative broken octal', .true.)
      call match(error, '(uu = -1)', 'text:binary', 'negative unsigned', .true.)
      call match(error, '(uu = -0x10)', 'text:binary', 'negative hex unsigned', .true.)
      call match(error, '(count = 1))', 'text:binary', 'trailing paren writes nothing', &
                 .true.)
      call match(error, '(count = 1),', 'text:binary', 'trailing comma writes nothing', &
                 .true.)
      call match(error, '(count = 1) x', 'text:binary', &
                 'count trailing name writes nothing', .true.)
      call match(error, '(count = 1) (count = 2))', 'text:binary', &
                 '1 trailing paren drops that message', .true.)
      call match(error, '(count = 1) (count = 2) x', 'text:binary', &
                 '1 trailing name drops that message', .true.)
      call match(error, '(b = . foo)', 'text:binary', &
                 'spaced absolute name writes nothing', .true.)
      call match(error, '(box = (nope = . foo))', 'text:binary', &
                 'spaced absolute name on an unknown field keeps the struct', .true.)
      call match(error, '(b = nan.x)', 'text:binary', &
                 'literal member writes nothing', .true.)
      call match(error, '(i32 = "a".x)', 'text:binary', &
                 'string member writes nothing', .true.)
      call match(error, '(dat = 0x"61".x)', 'text:binary', &
                 'data member writes nothing', .true.)
      call match(error, '(li32 = [1].x)', 'text:binary', &
                 'list member writes nothing', .true.)
      call match(error, '(box = (n = 1).x)', 'text:binary', &
                 'struct member writes nothing', .true.)
      call match(error, '(g = (gx = 1).x)', 'text:binary', &
                 'group member writes nothing', .true.)
      call match(error, '(i32 = import "/nope")', 'text:binary', &
                 'import writes nothing', .true.)
      call match(error, '(txt = embed "/nope")', 'text:binary', &
                 'embed writes nothing', .true.)
      call match(error, '(box = (nope = import "/nope"))', 'text:binary', &
                 'import on an unknown field keeps the struct', .true.)
      call match(error, '(i32 = import "a" "b")', 'text:binary', &
                 'import with a second string stays soft', .true.)
      call match(error, '(box = (n = (-true)))', 'text:binary', &
                 'parenthesized minus name keeps the struct', .true.)
      call match(error, '(box = 2147483648)', 'text:binary', &
                 'shorthand past int32 keeps the struct', .true.)
      call match(error, '(arm = 9223372036854775808)', 'text:binary', &
                 'shorthand at 2^63 keeps the arm', .true.)
      call match(error, '(fe = true)', 'text:binary', &
                 'literal shorthand on an enum stays soft', .true.)
      call match(error, '(fe = (true), i32 = 4)', 'text:binary', &
                 'parenthesized literal shorthand stays soft', .true.)
      call match(error, '(fe = (n = 2), fe = true)', 'text:binary', &
                 'soft literal shorthand keeps the struct', .true.)
      call match(error, '(fe = red)', 'text:binary', &
                 'enum shorthand name writes nothing', .true.)
      call match(error, '(fe = .foo)', 'text:binary', &
                 'enum shorthand dot name writes nothing', .true.)
      call match(error, '(fe = (5).x)', 'text:binary', &
                 'enum shorthand member writes nothing', .true.)
      call match(error, '(fs = foo)', 'text:binary', &
                 'struct shorthand name writes nothing', .true.)
      call match(error, '(fs = .foo)', 'text:binary', &
                 'struct shorthand dot name writes nothing', .true.)
      call match(error, '(fs = (foo))', 'text:binary', &
                 'parenthesized struct shorthand writes nothing', .true.)
      call match(error, '(fs = (5).x)', 'text:binary', &
                 'struct shorthand member writes nothing', .true.)
      call match(error, '(fs = (n = 3), fs = foo)', 'text:binary', &
                 'shorthand name drops the earlier struct', .true.)
      call match(error, '(fs = true, i32 = 4)', 'text:binary', &
                 'struct shorthand literal keeps the later field', .true.)
      call match(error, '(fd = foo)', 'text:binary', &
                 'data shorthand name writes nothing', .true.)
      call match(error, '(fl = foo)', 'text:binary', &
                 'list shorthand name writes nothing', .true.)
      call match(error, '(fg = foo)', 'text:binary', &
                 'group shorthand name writes nothing', .true.)
      call match(error, '(fl = [1].x)', 'text:binary', &
                 'list shorthand member writes nothing', .true.)
      call match(error, '(fd = 0x"61".x)', 'text:binary', &
                 'data shorthand member writes nothing', .true.)
      call match(error, '(ff = 1e)', 'text:binary', &
                 'bare exponent shorthand keeps the struct', .true.)
      call match(error, '(ff = -1e)', 'text:binary', &
                 'signed bare exponent shorthand keeps the struct', .true.)
      call match(error, '(ff = (n = 2), ff = 1e)', 'text:binary', &
                 'bare exponent shorthand replaces the struct', .true.)
      call match(error, '(fes = [true])', 'text:binary', &
                 'list literal shorthand stays soft', .true.)
      call match(error, '(fss = [foo])', 'text:binary', &
                 'list struct name writes nothing', .true.)
      call match(error, '(fss = [(n = 1), foo])', 'text:binary', &
                 'later list name writes nothing', .true.)
      call match(error, '(fs = (n = 3))', 'text:binary', &
                 'named struct value still stores')
      call match(error, '(fe = (col = blue))', 'text:binary', &
                 'named enum field still stores')
      call match(error, '(txt = (("a".x) "b"), i32 = 4)', 'text:binary', &
                 'wrapped member then text keeps the later field', .true.)
      call match(error, '(i32 = ((foo(1)) 2), u8 = 3)', 'text:binary', &
                 'wrapped application then token keeps the later field', .true.)
      call match(error, '(i32 = (((5).x) 6), u8 = 3)', 'text:binary', &
                 'wrapped number member then token keeps the later field', .true.)
      call match(error, '(txt = ("a".x "b"), i32 = 4)', 'text:binary', &
                 'member then text keeps the later field', .true.)
      call match(error, '(box = ((n = 1).x junk), i32 = 4)', 'text:binary', &
                 'member junk inside parens keeps the later field', .true.)
      call match(error, '(box = ((n = 1).x, m = 2))', 'text:binary', &
                 'unnamed member keeps the named field', .true.)
      call match(error, '(box = ((n = 1)(), m = 2))', 'text:binary', &
                 'unnamed application keeps the named field', .true.)
      call match(error, '(box = ((n = 1).x junk, m = 2))', 'text:binary', &
                 'unnamed member junk keeps the named field', .true.)
      call match(error, '(box = (((n = 1).x), m = 2))', 'text:binary', &
                 'wrapped unnamed member keeps the named field', .true.)
      call match(error, '(box = ((((n = 1).x), m = 2)))', 'text:binary', &
                 'parenthesis around a tuple keeps the named field', .true.)
      call match(error, '(box = (((n = 1).x, m = 2)))', 'text:binary', &
                 'outer parenthesis keeps the named field', .true.)
      call match(error, '(g = ((((gx = 1).x), gx = 2)))', 'text:binary', &
                 'parenthesis around a tuple keeps the group field', .true.)
      call match(error, '(u = ((((ua = 1).x), ua = 2)))', 'text:binary', &
                 'parenthesis around a tuple keeps the union arm', .true.)
      call match(error, '(fss = [((((n = 1).x), n = 2))])', 'text:binary', &
                 'list parenthesis around a tuple keeps the named field', .true.)
      call match(error, '(box = (((n = 1).x)))', 'text:binary', &
                 'finished wrapped member still writes nothing', .true.)
      call match(error, '(box = (((n = 1).x, m = 2)).y)', 'text:binary', &
                 'suffix on a wrapped tuple still writes nothing', .true.)
      call match(error, '(box = ((((n = 1).x, m = 2))))', 'text:binary', &
                 '2 covering parentheses store the later field', .true.)
      call match(error, '(box = (((n = 1).x junk, m = 2)))', 'text:binary', &
                 'wrapped member junk keeps the later field', .true.)
      call match(error, '(box = ((n = 1).x, m = 2).foo)', 'text:binary', &
                 'suffix after a member tuple writes nothing', .true.)
      call match(error, '(fss = [(((n = 1).x, n = 2))])', 'text:binary', &
                 'list element wrapped member tuple stores n', .true.)
      call match(error, '(u = ((ua = 1).x, ua = 2))', 'text:binary', &
                 'unnamed member keeps the union arm', .true.)
      call match(error, '(g = ((gx = 1).x, gx = 2))', 'text:binary', &
                 'unnamed member keeps the group field', .true.)
      call match(error, '(fs = (foo junk), i32 = 4)', 'text:binary', &
                 'shorthand name junk keeps the later field', .true.)
      call match(error, '(fe = (red junk), i32 = 4)', 'text:binary', &
                 'enum name junk keeps the later field', .true.)
      call match(error, '(fs = (import "a" "b"), i32 = 4)', 'text:binary', &
                 'import with a second string keeps the later field', .true.)
      call match(error, '(i32 = ((n = 1).x junk), u8 = 3)', 'text:binary', &
                 'struct field member junk keeps the later field', .true.)
      call match(error, '(li32 = [((n = 1).x junk), 2])', 'text:binary', &
                 'list member junk keeps the tail', .true.)
      call match(error, '(fss = [(foo junk)])', 'text:binary', &
                 'list shorthand junk keeps the list', .true.)
      call match(error, '(fs = (foo junk), i32 = 4) (u8 = 3)', 'text:binary', &
                 'shorthand junk keeps the next message', .true.)
      call match(error, '(box = (n = (m = 1).x))', 'text:binary', &
                 'named member still writes nothing', .true.)
      call match(error, '(fs = (foo), i32 = 4)', 'text:binary', &
                 'finished shorthand name still writes nothing', .true.)
      call match(error, '(b = (true.x false), i32 = 4)', 'text:binary', &
                 'member then name keeps the later field', .true.)
      call match(error, '(i32 = (foo(1) 2), u8 = 3)', 'text:binary', &
                 'application then token keeps the later field', .true.)
      call match(error, '(b = (.foo(1)))', 'text:binary', &
                 'absolute application writes nothing', .true.)
      call match(error, '(b = .foo(1), i32 = 4)', 'text:binary', &
                 'bare absolute application writes nothing', .true.)
      call match(error, '(li32 = [(.foo(1)), 3])', 'text:binary', &
                 'list absolute application writes nothing', .true.)
      call match(error, '(dat = 0x"61"(1))', 'text:binary', &
                 'data application writes nothing', .true.)
      call match(error, '(box = ((n = 1).x))', 'text:binary', &
                 'wrapped struct member writes nothing', .true.)
      call match(error, '((count = 1).foo)', 'text:binary', &
                 'member inside the root parens stays default', .true.)
      call match(error, '((count = 1) junk)', 'text:binary', &
                 'junk after a wrapped struct stores nothing', .true.)
      call match(error, '((li32 = [1]) junk)', 'text:binary', &
                 'junk after a wrapped list stores nothing', .true.)
      call match(error, '(((count = 1).foo))', 'text:binary', &
                 'wrapped root member stays default', .true.)
      call match(error, '(count = 1).foo', 'text:binary', &
                 'member suffix writes defaults', .true.)
      call match(error, '(f64 = 1.2.3).foo', 'text:binary', &
                 'member suffix after a lex error writes 0 bytes', .true.)
      call match(error, '(i32 = 12abc).foo (count = 2)', 'text:binary', &
                 'member suffix after a lex error stops the stream', .true.)
      call match(error, wrap_n(63, 'i32 = 1')//'.foo', 'text:binary', &
                 'token inside 63 parentheses matches', .true.)
      call match(error, wrap_n(64, '')//'.foo', 'text:binary', &
                 'member suffix on 64 empty parentheses matches', .true.)
      call match(error, wrap_n(64, ' # x'//achar(10))//'.foo', 'text:binary', &
                 'comment inside 64 parentheses still matches', .true.)
      call member_zero(error, wrap_n(64, 'i32 = 1')//'.foo', &
                       'token inside 64 parentheses writes 0 bytes')
      call member_zero(error, wrap_n(63, 'li32 = [1]')//'.foo', &
                       'list token inside 63 parentheses and 1 bracket writes 0 bytes')
      call member_zero(error, wrap_n(64, 'txt = "a"')//'.foo', &
                       'string inside 64 parentheses writes 0 bytes')
      call member_zero(error, wrap_n(64, 'txt = "a(b"')//' (i32 = 3)', &
                       'blind frame with a deep token writes 0 bytes')
      call member_keeps(error, &
                        '(i32 = 1) '//wrap_n(64, 'i32 = 1')//'.foo (i32 = 2)', &
                        '(i32 = 1)', &
                        'deep member suffix keeps the earlier message')
      call match(error, '(txt = "a(b") (i32 = 3).foo', 'text:binary', &
                 'member suffix after a blind group matches', .true.)
      call match(error, '(txt = "a(b") (i32 = 3).foo.bar', 'text:binary', &
                 'member chain after a blind group matches', .true.)
      call match(error, '(txt = "a(b") (i32 = 3) . foo', 'text:binary', &
                 'spaced member after a blind group matches', .true.)
      call match(error, '(txt = "a(b") (i32 = 3).foo (i32 = 4)', 'text:binary', &
                 'group after a blind member suffix matches', .true.)
      call match(error, '(i32 = 1) (txt = "a(b") (i32 = 3).foo', 'text:binary', &
                 'blind member suffix keeps the earlier message', .true.)
      call match(error, '(txt = "a#b") (i32 = 3).foo', 'text:binary', &
                 'member suffix after a blind comment matches', .true.)
      call match(error, '(txt = "a(b") ().foo', 'text:binary', &
                 'member suffix after an empty group in a blind frame matches', .true.)
      call match(error, '(txt = "a(b") '//wrap_n(63, 'i32 = 1')//'.foo', &
                 'text:binary', 'token inside 63 parentheses in a blind frame matches', &
                 .true.)
      call member_zero(error, '(txt = "a(b") '//wrap_n(64, 'i32 = 1')//'.foo', &
                       'token inside 64 parentheses in a blind frame writes 0 bytes')
      call member_keeps(error, &
                        '(i32 = 1) (txt = "a(b") '//wrap_n(64, 'i32 = 1')// &
                        '.foo (i32 = 2)', '(i32 = 1)', &
                        'deep blind member suffix keeps the earlier message')
      call match(error, '(count = 1).foo.bar', 'text:binary', &
                 'member chain writes defaults', .true.)
      call match(error, '(count = 1) . foo . bar', 'text:binary', &
                 'spaced member chain writes defaults', .true.)
      call match(error, '(count = 1).foo (count = 2)', 'text:binary', &
                 'member suffix keeps the next message', .true.)
      call match(error, '(count = 1) (count = 2).bar', 'text:binary', &
                 'member suffix on the later message', .true.)
      call match(error, '(count = 1).foo junk', 'text:binary', &
                 'member suffix plus a token writes nothing', .true.)
      call match(error, '(count = 1).', 'text:binary', 'bare dot writes nothing', &
                 .true.)
      call match(error, '(count = 1).5', 'text:binary', &
                 'dot digit writes nothing', .true.)
      call match(error, '(not valid).foo', 'text:binary', &
                 'member suffix on a bad tuple writes defaults', .true.)
      call match(error, '(txt = "\u0041")', 'text:binary', &
                 'bad unicode escape writes nothing', .true.)
      call match(error, '(txt = "\x4")', 'text:binary', &
                 'short hex escape writes nothing', .true.)
      call match(error, '(txt = "\x4g")', 'text:binary', &
                 'bad hex escape writes nothing', .true.)
      call match(error, '(txt = "\8")', 'text:binary', &
                 'bad octal digit writes nothing', .true.)
      call match(error, '(txt = "\q")', 'text:binary', &
                 'unknown escape writes nothing', .true.)
      call match(error, '(i32 = 4, txt = "\q")', 'text:binary', &
                 'bad escape drops the message', .true.)
      call match(error, '(txt = "a'//achar(10)//'b")', 'text:binary', &
                 'raw newline in a string writes nothing', .true.)
      call match(error, '(txt = "\n")', 'text:binary', 'newline escape')
      call match(error, '(txt = "\n\t")', 'text:binary', 'simple escapes')
      call match(error, '(txt = "\x41")', 'text:binary', 'hex escape')
      call match(error, '(txt = "\x4A")', 'text:binary', 'upper hex escape')
      call match(error, '(txt = "\?")', 'text:binary', 'question escape')
      call match(error, '(txt = "\"")', 'text:binary', 'escaped quote')
      call match(error, '(txt = "it''s")', 'text:binary', 'apostrophe in a string')
      call match(error, '(i32 = 1) # "\q"', 'text:binary', &
                 'bad escape inside a comment')
      call match(error, '(i32 = 1) (txt = "\q")', 'text:binary', &
                 'bad escape keeps the earlier message', .true.)
      call match(error, '(txt = "\q") (i32 = 1)', 'text:binary', &
                 'bad escape drops the later message', .true.)
      call match(error, '(txt = "a(b") (i32 = 3)', 'text:binary', &
                 'open paren in a string writes the default', .true.)
      call match(error, '(txt = "a#b") (i32 = 3)', 'text:binary', &
                 'hash in a string writes the default', .true.)
      call match(error, '(txt = "a#b")'//achar(10)//'(i32 = 3)', 'text:binary', &
                 'hash in a string glues the next line', .true.)
      call match(error, '(i32 = 1) (txt = "a(b") (i32 = 4)', 'text:binary', &
                 'open paren keeps the earlier message', .true.)
      call match(error, '(txt = "a)b") (i32 = 3)', 'text:binary', &
                 'close paren in a string keeps both messages', .true.)
      call match(error, '(txt = "a(b)c") (i32 = 3)', 'text:binary', &
                 'balanced parens in a string keep both messages', .true.)
      call match(error, '(txt = "(hi)") (i32 = 3)', 'text:binary', &
                 'a parenthesized word in a string keeps both messages')
      call match(error, '(txt = "a(b") (i32 = 3) junk', 'text:binary', &
                 'glued groups plus a token write nothing', .true.)
      call match(error, '(txt = "a(b") (i32 = "a)b") (i32 = 4)', 'text:binary', &
                 'a quote hides the close paren of a glued group', .true.)
      call match(error, '(dat = "a(b") (i32 = 3)', 'text:binary', &
                 'open paren in a data string writes the default', .true.)
      call match(error, '(lt = ["a(b"]) (i32 = 3)', 'text:binary', &
                 'open paren in a list string writes the default', .true.)
      call match(error, '(txt = `a(b'//achar(10)//') (i32 = 3)', 'text:binary', &
                 'open paren in a raw line writes the default', .true.)
      call match(error, '(txt = `a'//achar(0)//'b'//achar(10)//')', &
                 '--quiet text:binary', &
                 'NUL in a raw line is kept', .true.)
      call match(error, '(txt = "a)(b")', 'text:binary', &
                 'close then open paren in a string writes nothing', .true.)
      call match(error, '(txt = "a)(b") (i32 = 3)', 'text:binary', &
                 'cut string drops the later message', .true.)
      call match(error, '(i32 = 1) (txt = "a)(b")', 'text:binary', &
                 'cut string keeps the earlier message', .true.)
      call match(error, '(dat = "a)(b")', 'text:binary', &
                 'close then open paren in data writes nothing', .true.)
      call match(error, '(lt = ["a)(b"])', 'text:binary', &
                 'close then open paren in a list writes nothing', .true.)
      call match(error, '(txt = `a)(b'//achar(10)//')', 'text:binary', &
                 'close then open paren in a raw line writes nothing', .true.)
      call match(error, '{"txt":"a}{b"}', 'json:binary', &
                 'close then open brace in a string writes nothing', .true.)
      call match(error, '{"i32":1} {"txt":"}{"}', 'json:binary', &
                 'cut json string keeps the earlier message', .true.)
      call match(error, '{"lt":["a}{b"]}', 'json:binary', &
                 'close then open brace in a list string writes nothing', .true.)
      call match(error, '{"txt":"http://x"} {"i32":4}', 'json:binary', &
                 'slash comment in a string drops the later object', .true.)
      call match(error, '{"txt":"http://x"}'//achar(10)//'{"i32":4}', 'json:binary', &
                 'slash comment through a line feed drops the later object', .true.)
      call match(error, '{"txt":"a # z"} {"i32":4}', 'json:binary', &
                 'hash comment in a string drops the later object', .true.)
      call match(error, '{"txt":"a/#b"} {"i32":2}', 'json:binary', &
                 'hash after a slash in a string drops the later object', .true.)
      call match(error, '{"txt":"a/b/c"}{"i32":2}', 'json:binary', &
                 'a later slash in a string drops the later object', .true.)
      call match(error, '{"txt":"a/b/c"}'//achar(10)//'{"i32":2}', 'json:binary', &
                 'a later slash through a line feed drops the later object', .true.)
      call match(error, '{"txt":"/a/"}{"i32":2}', 'json:binary', &
                 '2 slashes in a string drop the later object', .true.)
      call match(error, '{"txt":"a/'//achar(10)//'/b"} {"i32":1}', 'json:binary', &
                 'a slash, a line feed, then a slash drops the later object', .true.)
      call match(error, '{"txt":"a/"'//achar(10)//'b/c"}{"i32":2}', 'json:binary', &
                 '1 slash stays pending across a line feed', .true.)
      call match(error, '{"txt":"a/b/c"}'//achar(0)//'{"i32":2}', 'json:binary', &
                 'a later slash then NUL keeps the first message', .true.)
      call match(error, '{"i32":1}'//achar(0)//'{"i32":2}', 'json:binary', &
                 'NUL between objects keeps both messages', .true.)
      call match(error, '{"txt":"a#b"}{"i32":2}', 'json:binary', &
                 'hash tight against the next object drops it', .true.)
      call match(error, '{"txt":"{x"}{"i32":2}', 'json:binary', &
                 'an open brace in a string drops the later object', .true.)
      call match(error, '{"txt":"a/b"}{"i32":2}', 'json:binary', &
                 '1 slash in a string keeps both messages', .true.)
      call match(error, '{"txt":"x}"}{"i32":2}', 'json:binary', &
                 '1 close brace in a string keeps both messages', .true.)
      call match(error, '(txt = "a)", (i32 = 3))', 'text:binary', &
                 'open paren after a string close paren writes nothing', .true.)
      call match(error, '(txt = "a)", i32 = (3))', 'text:binary', &
                 'paren value after a string close paren writes nothing', .true.)
      call match(error, '(txt = "a)", i32 = 3)', 'text:binary', &
                 'close paren in a string keeps the later field')
      call match(error, '(i32 = (3), txt = "a)")', 'text:binary', &
                 'paren value before a string close paren is kept')
      call match(error, '(txt = ")(")', 'text:binary', &
                 'close then open paren as the whole text writes nothing', .true.)
      call match(error, '(txt = "a\" )(b")', 'text:binary', &
                 'escaped quote does not hide a later open paren', .true.)
      call match(error, '(i32 = 1) (txt = "a)", (i32 = 2))', 'text:binary', &
                 'nested open paren after a string drops that message', .true.)
      call match(error, '(i32 = 08).foo', 'text:binary', &
                 'member suffix skips the value', .true.)
      call match(error, '(count = 1). # c'//achar(10)//'foo', 'text:binary', &
                 'comment inside a member suffix', .true.)
      call match(error, '(count = 1).foo (count = 2) x', 'text:binary', &
                 'member suffix then a dropped message', .true.)
      call match(error, '(count = 1)#.foo', 'text:binary', &
                 'dot inside a comment is not a suffix')
      call match(error, '(i32 = 08))', 'text:binary', &
                 'soft value plus paren writes nothing', .true.)
      call match(error, '(li32 = [1, 2]))', 'text:binary', &
                 'list close plus paren writes nothing', .true.)
      call match(error, '(count = 1) # c'//achar(10)//')', 'text:binary', &
                 'paren after a comment writes nothing', .true.)
      call match(error, '(count = 1) # c'//achar(10)//'(count = 2)', 'text:binary', &
                 'comment between 2 messages')
      call match(error, '(i32 = 08) (u8 = 3)', 'text:binary', &
                 'soft value then the next message', .true.)
      call match(error, '(i32 = +1)', 'text:binary', 'plus still prints', .true.)
      call match(error, '(f64 = .5)', 'text:binary', 'leading dot still prints', .true.)
      call match(error, '(f64 = 1e)', 'text:binary', 'bare exponent still prints', .true.)
      call match(error, '(f64 = -foo)', 'text:binary', 'signed name still prints', .true.)
      call match(error, '(i32 = 0x"41")', 'text:binary', 'blob in int still prints', .true.)
      call match(error, '(b = true)', 'text:binary', 'bool true')
      call match(error, '(v = void)', 'text:binary', 'void value')
      call match(error, '(f64 = 5.)', 'text:text', 'text trailing dot')
      call match(error, '(f64 = 5.e1)', 'text:text', 'text dot exponent')
      call match(error, '(f64 = .5)', 'text:text', 'text leading dot fails')
      call match(error, '(txt = "\400\101")', 'text:text', 'octal escape low byte')
      call match(error, '(dat = 0x"")', 'text:text', 'empty hex blob fails')
      call match(error, '(dat = 0X"00")', 'text:text', 'uppercase blob fails')
      call match(error, '(dat = 0x"ab cd")', 'text:text', 'spaced hex blob')
      call match(error, '(dat = 0x"41'//achar(11)//'42'//achar(10)//'43'//achar(13)// &
                 '44'//achar(12)//'45")', 'text:binary', 'hex blob lexer whitespace')
      call match(error, '(dat = 0x"4'//achar(10)//'1")', 'text:binary', &
                 'hex nibble line fails')
      call match(error, '(kid = foo)', 'text:binary', &
                 'Kid shorthand name writes nothing', .true.)
      call match(error, '(kid = (red))', 'text:binary', &
                 'parenthesized shorthand name writes nothing', .true.)
      call match(error, '(lead = foo)', 'text:binary', &
                 'Lead shorthand name writes nothing', .true.)
      call match(error, '(kid = true, i32 = 4)', 'text:binary', &
                 'Kid shorthand literal keeps the later field', .true.)
      call match(error, '(fe = false)', 'text:binary', &
                 'false shorthand on an enum stays soft', .true.)
      call match(error, '(box = (n = 1)(), i32 = 4)', 'text:binary', &
                 'struct application drops the message', .true.)
      call match(error, '(box = ((n = 1)).x, i32 = 4)', 'text:binary', &
                 'wrapped struct member drops the message', .true.)
      call match(error, '(box = (n = 1).x junk, i32 = 4)', 'text:binary', &
                 'member plus junk drops the message', .true.)
      call match(error, '(box = ((n = 1) junk), i32 = 4)', 'text:binary', &
                 'junk inside parentheses keeps the later field', .true.)
      call match(error, '(i32 = ((5).x junk), u8 = 3)', 'text:binary', &
                 'member junk keeps the later field', .true.)
      call match(error, '(b = ((1).x junk))', 'text:binary', &
                 'bool member junk writes the default', .true.)
      call match(error, '(b = ((1).x junk), i32 = 4)', 'text:binary', &
                 'bool member junk keeps the later field', .true.)
      call match(error, '(txt = ((1).x junk), i32 = 4)', 'text:binary', &
                 'text member junk keeps the later field', .true.)
      call match(error, '(dat = ((1)() junk))', 'text:binary', &
                 'data application junk writes the default', .true.)
      call match(error, '(col = ((1)() junk), i32 = 4)', 'text:binary', &
                 'enum application junk keeps the later field', .true.)
      call match(error, '(v = ((1, 2).x junk))', 'text:binary', &
                 'void tuple member junk writes the default', .true.)
      call match(error, '(lt = [((1).x junk), "a"])', 'text:binary', &
                 'text list member junk keeps the tail', .true.)
      call match(error, '(le = [((1).x junk), red])', 'text:binary', &
                 'enum list member junk keeps the tail', .true.)
      call match(error, '(i32 = ((.foo).x junk), u8 = 3)', 'text:binary', &
                 'absolute member junk keeps the later field', .true.)
      call match(error, '(li32 = ((.foo).x junk))', 'text:binary', &
                 'list absolute member junk writes the default', .true.)
      call match(error, '(v = ((.foo)() junk))', 'text:binary', &
                 'void absolute application junk writes the default', .true.)
      call match(error, '(fs = ((.foo).x junk), i32 = 4)', 'text:binary', &
                 'struct absolute member junk keeps the later field', .true.)
      call match(error, '(fss = [((.foo)() junk), (n = 1)])', 'text:binary', &
                 'struct list application junk keeps the next element', .true.)
      call match(error, '(fes = [((.foo).x junk), (col = blue)])', 'text:binary', &
                 'enum struct list member junk keeps the next element', .true.)
      call match(error, '(hold = (b = ((1).x junk)))', 'text:binary', &
                 'nested bool member junk keeps the struct', .true.)
      call match(error, '(i32 = 1) (b = ((1).x junk))', 'text:binary', &
                 'member junk keeps both messages', .true.)
      call match(error, '(b = ((1).x))', 'text:binary', &
                 'finished bool member writes nothing', .true.)
      call match(error, '(i32 = ((.foo).x))', 'text:binary', &
                 'finished absolute member writes nothing', .true.)
      call match(error, '(g = (gx = 1).x, i32 = 4)', 'text:binary', &
                 'group member drops the message', .true.)
      call match(error, '(li32 = [1, 2](), i32 = 4)', 'text:binary', &
                 'list application drops the message', .true.)
      call match(error, '(ll = [[1]].x, i32 = 4)', 'text:binary', &
                 'nested list member drops the message', .true.)
      call match(error, '(dat = 0x"61"(), i32 = 4)', 'text:binary', &
                 'data application drops the message', .true.)
      call match(error, '(txt = true.x, i32 = 4)', 'text:binary', &
                 'text literal member drops the message', .true.)
      call match(error, '(arm = (empty = void).x, i32 = 4)', 'text:binary', &
                 'union member drops the message', .true.)
      call match(error, '(li32 = [1](0), i32 = 4)', 'text:binary', &
                 'list call drops the message', .true.)
      call match(error, '(li32 = foo(1))', 'text:binary', &
                 'list name application writes nothing', .true.)
      call match(error, '(li32 = ([1]).x)', 'text:binary', &
                 'parenthesized list member writes nothing', .true.)
      call match(error, '(li32 = [1].x) (i32 = 4)', 'text:binary', &
                 'list member drops that message', .true.)
      call match(error, '(lt = ["a", "b"].x)', 'text:binary', &
                 'text list member writes nothing', .true.)
      call match(error, '(box = (n = 1)(2))', 'text:binary', &
                 'struct application writes nothing', .true.)
      call match(error, '(job = (label = "z").x)', 'text:binary', &
                 'union label member writes nothing', .true.)
      call match(error, '(hold = (b = false).x)', 'text:binary', &
                 'Hold bool member writes nothing', .true.)
      call match(error, '(v = true.x)', 'text:binary', &
                 'void member writes nothing', .true.)
      call match(error, '(job = (label = "a"), job = (num = 3))', 'text:binary', &
                 'later union value keeps the text arm', .true.)
      call match(error, '(job = (num = 99), job = (none = void))', 'text:binary', &
                 'default arm keeps the number bits', .true.)
      call match(error, '(job = (inner = (n = 1)), job = (none = void))', 'text:binary', &
                 'default arm keeps the struct pointer', .true.)
      call match(error, '(job = (num = 99), job = (label = "z"))', 'text:binary', &
                 'text arm keeps the number bits', .true.)
      call match(error, '{"job":{"num":1},"job":{"label":"a"}}', 'json:binary', &
                 'later json arm keeps the number bits', .true.)
      call match(error, '{"job":{"label":"a"},"job":{"num":3}}', 'json:binary', &
                 'later json value keeps the text arm', .true.)
      call match(error, '{"job":{"num":99},"job":{"none":null}}', 'json:binary', &
                 'json default arm keeps the number bits', .true.)
      call match(error, '{"job":{"label":"a"},"job":{"none":null}}', 'json:binary', &
                 'json default arm keeps the text pointer', .true.)
      call match(error, '{"job":{"inner":{"n":1}},"job":{"none":null}}', 'json:binary', &
                 'json default arm keeps the struct pointer', .true.)
      call match(error, '{"job":{"num":1},"job":{"inner":{"n":2}}}', 'json:binary', &
                 'json struct arm keeps the number bits', .true.)
      call match(error, '{"job":{"inner":{"n":1}},"job":{"num":7}}', 'json:binary', &
                 'json number arm keeps the struct pointer', .true.)
      call match(error, '{"job":{"num":1,"label":"a"}}', 'json:binary', &
                 '1 json object drops the earlier arm', .true.)
      call match(error, '{"job":{"label":"a"},"job":{"label":"b"}}', 'json:binary', &
                 'later json text replaces the text arm', .true.)
      call match(error, '{"job":{"num":99},"job":{"num":1,"label":"a"}}', 'json:binary', &
                 'earlier json number survives a later object', .true.)
      call match(error, '{"job":{"label":"aa"},"job":{"inner":{"n":1},"none":null}}', &
                 'json:binary', 'earlier json text survives a later object', .true.)
      call match(error, '{"job":{"num":99},"job":{"label":"a","num":1}}', 'json:binary', &
                 'last json arm in the object stores the number', .true.)
      call match(error, '{"job":{"num":"bad","label":"a"}}', 'json:binary', &
                 'bad json number still writes the later arm', .true.)
      call match(error, '{"g":{"u":{"unum":1}},"g":{"u":{"ulabel":"a"}}}', 'json:binary', &
                 'nested json arm keeps the number bits', .true., root='Nest')
      call match(error, '{"g":{"u":{"ulabel":"a"}},"g":{"u":{"unum":3}}}', 'json:binary', &
                 'nested json value keeps the text arm', .true., root='Nest')
      call match(error, '{"g":{"u":{"unum":99}},"g":{"extra":8}}', 'json:binary', &
                 'nested json default arm keeps the number bits', .true., root='Nest')
      call match(error, '{"g":{"u":{"ulabel":"a"}},"g":{}}', 'json:binary', &
                 'nested json empty group keeps the text pointer', .true., root='Nest')
      call match(error, '{"g":{"u":{"unum":1,"ulabel":"a"}}}', 'json:binary', &
                 '1 nested json object drops the earlier arm', .true., root='Nest')
      call match(error, '{"g":{"wlabel":"L","inn":{"ilabel":"B"}},"g":{"wlabel":"L2"}}', &
                 'json:binary', 'later json group keeps the inner text', .true., root='Wrap')
      call match(error, '{"g":{"inn":{"ilabel":"B"}},"g":{"inn":{"inum":1}}}', 'json:binary', &
                 'inner json number keeps the text pointer', .true., root='Wrap')
      call match(error, '{"g":{"inn":{"ilabel":"B"},"inn":{"inum":1}}}', 'json:binary', &
                 '1 json object drops the earlier inner text', .true., root='Wrap')
      call match(error, '{"g":{"box":{"blabel":"hi"}},"g":{"other":"a"}}', 'json:binary', &
                 'json group arm keeps the text pointer', .true., root='HoldU')
      call match(error, '{"items":[{"g":{"u":{"num":1}},"g":{"u":{"label":"a"}}}]}', &
                 'json:binary', 'list json arm keeps the number bits', .true., root='Rows')
      call match(error, '{"nest":{"inner":{"q":"z"}},"nest":{"inner":{"p":1}}}', &
                 'json:binary', 'later nested group keeps the text arm', .true., &
                 root='NestHold')
      call match(error, '{"nest":{"inner":{"q":"z"},"inner":{"p":1}}}', &
                 'json:binary', '1 object drops the earlier nested arm', .true., &
                 root='NestHold')
      call match(error, &
                 '{"nest":{"extra":9,"inner":{"q":"z"}},"nest":{"inner":{"p":1}}}', &
                 'json:binary', 'later nested group clears the outside field', .true., &
                 root='NestHold')
      call match(error, &
                 '{"nest":{"inner":{"q":"z","r":9}},"nest":{"inner":{"p":1}}}', &
                 'json:binary', 'later nested group keeps the text and clears r', .true., &
                 root='NestHold')
      call match(error, &
                 '{"nest":{"inner":{"q":"z","r":9},"inner":{"p":1}}}', &
                 'json:binary', 'second nested arm clears the outside field', .true., &
                 root='NestHold')
      call match(error, '(nest = (inner = (q = "z")), nest = (inner = (p = 1)))', &
                 'text:binary', 'text nested group keeps the text arm', .true., &
                 root='NestHold')
      call match(error, '{"outer":{"inner":{"q":"a","r":4}},"outer":{"n":9}}', &
                 'json:binary', 'nested group keeps the text pointer', .true., &
                 root='NestG')
      call match(error, '{"outer":{"inner":{"p":1,"r":4}},"outer":{"n":9}}', &
                 'json:binary', 'nested group clears discriminant 0', .true., &
                 root='NestG')
      call match(error, '{"outer":{"inner":{"q":"a"},"n":9}}', 'json:binary', &
                 '1 json object drops the nested text', .true., root='NestG')
      call match(error, &
                 '{"outer":{"inner":{"q":"a","r":4},"inner":{"p":1}},"outer":{"n":9}}', &
                 'json:binary', 'later arm drops the earlier nested text', .true., &
                 root='NestG')
      call match(error, &
                 '{"outer":{"inner":{"q":"a","r":4},"n":9,"inner":{"p":2}}}', &
                 'json:binary', 'later arm in 1 object drops the nested text', .true., &
                 root='NestG')
      call match(error, '{"outer":{"inner":{"p":7,"r":4}},"outer":{"n":9}}', &
                 'json:binary', 'nested group keeps the number bits', .true., &
                 root='Nest0')
      call match(error, '{"outer":{"inner":{"q":"a","r":4}},"outer":{"n":9}}', &
                 'json:binary', 'nested discriminant 0 drops the text', .true., &
                 root='Nest0')
      call match(error, '{"outer":{}}', 'json:binary', &
                 'empty json group leaves the text pointer null', .true., root='Nest0')
      call match(error, '{"outer":{"inner":{}}}', 'json:binary', &
                 'empty nested json group leaves the text pointer null', .true., &
                 root='Nest0')
      call match(error, '{"g":{"b":"B","extra":{"q":"Q","r":4}},"g":{"a":1}}', &
                 'json:binary', 'non-union group keeps the text pointer', .true., &
                 root='Side')
      call match(error, '{"g":{"extra":{"q":"Q"}},"g":{"a":1}}', 'json:binary', &
                 'non-union group keeps the inner text', .true., root='Side')
      call match(error, '{"g":{"extra":{"p":3,"r":4}},"g":{"a":1}}', 'json:binary', &
                 'non-union group clears discriminant 0', .true., root='Side')
      call match(error, '{"g":{"b":"B"},"g":{"extra":{"q":"Q"},"extra":{"p":2}}}', &
                 'json:binary', '1 json object drops the earlier extra text', .true., &
                 root='Side')
      call match(error, '{"hold":{"g":{"q":"z","r":4},"b":1,"g":{"p":7}}}', &
                 'json:binary', '1 json object drops the earlier group text', .true., &
                 root='ArmHold')
      call match(error, &
                 '{"hold":{"g":{"q":"old"}},"hold":{"g":{"q":"z"},"g":{"p":1}}}', &
                 'json:binary', 'later json group keeps the earlier text', .true., &
                 root='ArmHold')
      call match(error, '{"g":{}}', 'json:binary', &
                 'empty json group writes the default text', .true., root='DefG')
      call match(error, '{"g":{"t":"a"},"g":{}}', 'json:binary', &
                 'later empty json group writes the default text', .true., root='DefG')
      call match(error, '{"g":{}}', 'json:binary', &
                 'empty json group writes a zeroed struct arm', .true., root='BoxArm')
      call match(error, '{"g":{"box":{"n":3}},"g":{}}', 'json:binary', &
                 'later empty json group writes a zeroed struct arm', .true., root='BoxArm')
      call match(error, '{"g":{"extra":8}}', 'json:binary', &
                 'nested group allocates the discriminant 0 struct', .true., root='BoxU')
      call match(error, '{"g":{"u":{"box":{"n":1}}},"g":{"extra":8}}', 'json:binary', &
                 'later group value replaces the discriminant 0 struct', .true., root='BoxU')
      call match(error, '{"g":{"u":{"n":3}},"g":{"extra":8}}', 'json:binary', &
                 'later group value clears the scalar arm', .true., root='BoxU')
      call match(error, '{"g":{"extra":8}}', 'json:binary', &
                 'union group allocates the discriminant 0 struct', .true., root='OwnU')
      call match(error, '{"g":{"box":{"n":1}},"g":{"extra":8}}', 'json:binary', &
                 'later union value replaces the discriminant 0 struct', .true., root='OwnU')
      call match(error, '{"g":{"extra":8}}', 'json:binary', &
                 'nested group leaves the discriminant 0 text null', .true., root='TextU')
      call match(error, '{"g":{"u":{"q":"a"}},"g":{"extra":8}}', 'json:binary', &
                 'later group value clears the text arm', .true., root='TextU')
      call match(error, '{"g":{"extra":8}}', 'json:binary', &
                 'nested group leaves the discriminant 0 list null', .true., root='ListU')
      call match(error, '{"g":{"extra":8}}', 'json:binary', &
                 'union group copies the discriminant 0 struct default', .true., root='DefU')
      call match(error, '{"g":{}}', 'json:binary', &
                 'group arm allocates the nested discriminant 0 struct', .true., root='WrapU')
      call match(error, '{"g":{"b":"B"}}', 'json:binary', &
                 'non-union group allocates the discriminant 0 struct', .true., root='SideU')
      call match(error, '(i32 = "a".x, u8 = 3)', 'text:binary', &
                 'string member drops the message', .true.)
      call match(error, '(li32 = (.foo, 1), i32 = 4)', 'text:binary', &
                 'list tuple keeps the later field', .true.)
      call match(error, '(li32 = ((.foo), 1), i32 = 4)', 'text:binary', &
                 'wrapped name tuple keeps the later field', .true.)
      call match(error, '(li32 = ((.foo, 1)), i32 = 4)', 'text:binary', &
                 'parenthesized list tuple keeps the later field', .true.)
      call match(error, '(li32 = ((.foo)))', 'text:binary', &
                 'wrapped absolute name writes nothing', .true.)
      call match(error, '(li32 = (.foo, 1)) (i32 = 4)', 'text:binary', &
                 'list tuple keeps the next message', .true.)
      call match(error, '(lt = (.foo, "a"), i32 = 4)', 'text:binary', &
                 'text list tuple keeps the later field', .true.)
      call match(error, '(le = (.foo, red), i32 = 4)', 'text:binary', &
                 'enum list tuple keeps the later field', .true.)
      call match(error, '(li32 = (.foo))', 'text:binary', &
                 'parenthesized list absolute name', .true.)
      call match(error, '(li32 = (foo,))', 'text:binary', &
                 'list name comma writes nothing', .true.)
      call match(error, '(li32 = (foo,), i32 = 4)', 'text:binary', &
                 'list name comma drops the later field', .true.)
      call match(error, '(li32 = ( foo , ))', 'text:binary', &
                 'spaced list name comma writes nothing', .true.)
      call match(error, '(li32 = ((foo,)))', 'text:binary', &
                 'wrapped list name comma writes nothing', .true.)
      call match(error, '(li32 = (foo,), u8 = 3)', 'text:binary', &
                 'list name with a trailing comma writes nothing', .true.)
      call match(error, '(li32 = ((foo,)), u8 = 3)', 'text:binary', &
                 'wrapped list name comma drops the later field', .true.)
      call match(error, '(li32 = (red,))', 'text:binary', &
                 'list enum name with a trailing comma writes nothing', .true.)
      call match(error, '(li32 = (true,), u8 = 3)', 'text:binary', &
                 'list literal with a trailing comma stays soft', .true.)
      call match(error, '(li32 = (1,), u8 = 3)', 'text:binary', &
                 'list number with a trailing comma stays soft', .true.)
      call match(error, '(fss = (foo,), i32 = 4)', 'text:binary', &
                 'struct list name with a trailing comma writes nothing', .true.)
      call match(error, '(li32 = (foo # c'//achar(10)//'))', 'text:binary', &
                 'list name comment writes nothing', .true.)
      call match(error, '(lt = (foo,))', 'text:binary', &
                 'text list name comma writes nothing', .true.)
      call match(error, '(le = (red,))', 'text:binary', &
                 'enum list name comma writes nothing', .true.)
      call match(error, '(fss = (foo,))', 'text:binary', &
                 'struct list name comma writes nothing', .true.)
      call match(error, '(ll = (foo,))', 'text:binary', &
                 'nested list name comma writes nothing', .true.)
      call match(error, '(fl = (li = (foo,)))', 'text:binary', &
                 'nested field name comma writes nothing', .true.)
      call match(error, '(li32 = (true,))', 'text:binary', &
                 'list literal comma writes the default', .true.)
      call match(error, '(li32 = (foo, bar), i32 = 4)', 'text:binary', &
                 'list name tuple keeps the later field', .true.)
      call match(error, '(col = (red,))', 'text:binary', &
                 'enum name comma still stores', .true.)
      call match(error, '(i32 = import "x")', 'text:binary', &
                 'import expression writes nothing', .true.)
      call match(error, '(txt = embed "x")', 'text:binary', &
                 'embed expression writes nothing', .true.)
      call match(error, '(i32 = import "x", u8 = 3)', 'text:binary', &
                 'import stops the message', .true.)
      call match(error, '(i32 = (import "x", 1), u8 = 3)', 'text:binary', &
                 'import inside a tuple stays soft', .true.)
      call match(error, '(g = (gx = 1)())', 'text:binary', &
                 'group application writes nothing', .true.)
      call match(error, '(li32 = [1]())', 'text:binary', &
                 'list application writes nothing', .true.)
      call match(error, '(i32 = ((n = 1)(), 2), u8 = 3)', 'text:binary', &
                 'application tuple stays soft', .true.)
      call match(error, '(bt = "a")', 'text:binary', &
                 'generic text shorthand stores', .true., 'Use')
      call match(error, '(bt = foo)', 'text:binary', &
                 'generic text name writes nothing', .true., 'Use')
      call match(error, '(bt = true)', 'text:binary', &
                 'generic text literal stays soft', .true., 'Use')
      call match(error, '(bd = foo)', 'text:binary', &
                 'generic data name writes nothing', .true., 'Use')
      call match(error, '(bd = "ab")', 'text:binary', &
                 'generic data string stays soft', .true., 'Use')
      call match(error, '(bl = ["a"])', 'text:binary', &
                 'generic list text shorthand stores', .true., 'Use')
      call match(error, '(bl = [foo])', 'text:binary', &
                 'generic list name writes nothing', .true., 'Use')
      call match(error, '(i32 = 1)'//achar(10)//'(i32 = 2)', 'text:flat', 'two flat messages')
      call match(error, '{"f64":5.}', 'json:text', 'json trailing dot')
      call match(error, '{"f64":5.e1}', 'json:text', 'json dot exponent')
      call match(error, '{"f64":.5}', 'json:text', 'json leading dot fails')
      call match(error, '{"i8":"128"}', 'json:binary', &
                 'quoted int8 128 wraps', .true.)
      call match(error, '{"i8":"0x80"}', 'json:binary', &
                 'quoted hex int8 wraps', .true.)
      call match(error, '{"i8":"-129"}', 'json:binary', &
                 'quoted int8 -129 wraps', .true.)
      call match(error, '{"i8":"256"}', 'json:binary', &
                 'quoted int8 256 wraps to 0', .true.)
      call match(error, '{"u8":"256"}', 'json:binary', &
                 'quoted uint8 256 wraps to 0', .true.)
      call match(error, '{"i32":"2147483648"}', 'json:binary', &
                 'quoted int32 wraps', .true.)
      call match(error, '{"li32":[128,"2147483648"]}', 'json:binary', &
                 'quoted int32 in a list wraps', .true.)
      call match(error, '{"i8":128}', 'json:binary', &
                 'json number 128 saturates an int8', .true.)
      call match(error, '(i8 = 128)', 'text:binary', &
                 'text int8 128 still saturates', .true.)
      call match(error, '{"i8":"-200"}', 'json:binary', &
                 'quoted int8 -200 keeps the low byte', .true., root='Bits')
      call match(error, '{"i8":"255"}', 'json:binary', &
                 'quoted int8 255 keeps the low byte', .true., root='Bits')
      call match(error, '{"i8":"-9223372036854775808"}', 'json:binary', &
                 'quoted int8 min int64 keeps the low byte', .true., root='Bits')
      call match(error, '{"i16":"32768"}', 'json:binary', &
                 'quoted int16 32768 keeps the low bits', .true., root='Bits')
      call match(error, '{"i32":"-9223372036854775808"}', 'json:binary', &
                 'quoted int32 min int64 keeps the low bits', .true., root='Bits')
      call match(error, '{"u8":"18446744073709551615"}', 'json:binary', &
                 'quoted uint8 max keeps the low byte', .true., root='Bits')
      call match(error, '{"u8":"  -2"}', 'json:binary', &
                 'quoted uint8 spaced minus keeps the low byte', .true., root='Bits')
      call match(error, '{"u16":"65536"}', 'json:binary', &
                 'quoted uint16 65536 keeps the low bits', .true., root='Bits')
      call match(error, '{"u32":"4294967296"}', 'json:binary', &
                 'quoted uint32 2^32 keeps the low bits', .true., root='Bits')
      call match(error, '{"u32":"  -2"}', 'json:binary', &
                 'quoted uint32 spaced minus keeps the low bits', .true., root='Bits')
      call match(error, '{"li8":["128","-129"]}', 'json:binary', &
                 'quoted int8 list keeps the low bytes', .true., root='Bits')
      call match(error, '{"col":65537}', 'json:text', 'enum 65537')
      call match(error, '{"col":-2}', 'json:text', 'enum minus two')
      call match(error, '{"col":70000}', 'json:text', 'enum 70000')
      call match(error, '{"col":1.9}', 'json:text', 'enum 1.9')
      call match(error, '{"col":-1.9}', 'json:text', 'enum -1.9')
      call match(error, '{"col":4294967295}', 'json:text', 'enum 2^32-1')
      call match(error, '{"col":-2147483649}', 'json:text', 'enum below int32')
      call match(error, '{"hx":1}', 'json:text', 'hex number is empty')
      call match(error, '{"b64":true}', 'json:text', 'base64 bool is empty')
      call match(error, '{"hx":null}', 'json:text', 'hex null is empty')
      call match(error, '{"hx":"zz"}', 'json:text', 'hex zz')
      call match(error, '{"hx":"010"}', 'json:text', 'hex odd length')
      call match(error, '{"hx":"0g"}', 'json:text', 'hex bad nibble')
      call match(error, '{"hx":""}', 'json:text', 'hex empty')
      call match(error, '{"b64":"A"}', 'json:text', 'base64 one char')
      call match(error, '{"b64":"QQ"}', 'json:text', 'base64 QQ')
      call match(error, '{"b64":"*"}', 'json:text', 'base64 star')
      call match(error, '{"b64":"AAAAA"}', 'json:text', 'base64 extra')
      call match(error, '{"dat":["x"]}', 'json:text', 'data array string')
      call match(error, '{"dat":[true]}', 'json:text', 'data array bool')
      call match(error, '{"dat":[1]}', 'json:text', 'data array one')
      call match(error, '{"dat":[1.5]}', 'json:text', 'data array fraction fails')
      call match(error, '{"dat":[256]}', 'json:text', 'data array 256 fails')
      call match(error, &
         '{"txt":"xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx","li32":[1,2,3,4,5,6,7,8,9]}', &
         '--segment-size=2 json:binary', 'fixed segment size')
   end subroutine run_cpp_match

   !> n parentheses around body.
   function wrap_n(n, body) result(s)
      integer, intent(in) :: n
      character(len=*), intent(in) :: body
      character(len=:), allocatable :: s
      integer :: i
      s = body
      do i = 1, n
         s = '('//s//')'
      end do
   end function wrap_n

   !> Both tools exit 1. This line writes 0 bytes. 1.4.0 writes the default.
   subroutine member_zero(error, payload, label)
      type(error_type), allocatable, intent(inout) :: error
      character(len=*), intent(in) :: payload, label
      integer :: err
      if (allocated(error)) return
      call spit(tmp//'/in.txt', payload, err)
      if (err /= 0) then
         call test_failed(error, 'edges: write '//label)
         return
      end if
      call check_(error, sh(capnpf_setup() &
         //' && INC=$("${CAPNP_FORTRAN_ROOT:-.}/test/dev_schemas.sh" --include)' &
         //' && capnp convert -I"$INC" text:binary '//tmp//'/all.capnp All < ' &
         //tmp//'/in.txt > '//tmp//'/ref.out 2>/dev/null; echo $? > '//tmp//'/ref.rc' &
         //' && "$CAP" convert -I"$INC" text:binary '//tmp//'/all.capnp All < ' &
         //tmp//'/in.txt > '//tmp//'/ours.out 2>/dev/null; echo $? > '//tmp//'/ours.rc' &
         //' && grep -qx 1 '//tmp//'/ref.rc && grep -qx 1 '//tmp//'/ours.rc' &
         //' && ! test -s '//tmp//'/ours.out && test -s '//tmp//'/ref.out'), &
         'edges: '//label)
   end subroutine member_zero

   !> full exits 1. ours matches the bytes of first. 1.4.0 writes more.
   subroutine member_keeps(error, full, first, label)
      type(error_type), allocatable, intent(inout) :: error
      character(len=*), intent(in) :: full, first, label
      integer :: err
      if (allocated(error)) return
      call spit(tmp//'/in.txt', full, err)
      if (err /= 0) then
         call test_failed(error, 'edges: write '//label)
         return
      end if
      call spit(tmp//'/first.txt', first, err)
      if (err /= 0) then
         call test_failed(error, 'edges: write '//label)
         return
      end if
      call check_(error, sh(capnpf_setup() &
         //' && INC=$("${CAPNP_FORTRAN_ROOT:-.}/test/dev_schemas.sh" --include)' &
         //' && capnp convert -I"$INC" text:binary '//tmp//'/all.capnp All < ' &
         //tmp//'/first.txt > '//tmp//'/first.out 2>/dev/null; echo $? > ' &
         //tmp//'/first.rc' &
         //' && grep -qx 0 '//tmp//'/first.rc' &
         //' && capnp convert -I"$INC" text:binary '//tmp//'/all.capnp All < ' &
         //tmp//'/in.txt > '//tmp//'/ref.out 2>/dev/null; echo $? > '//tmp//'/ref.rc' &
         //' && "$CAP" convert -I"$INC" text:binary '//tmp//'/all.capnp All < ' &
         //tmp//'/in.txt > '//tmp//'/ours.out 2>/dev/null; echo $? > '//tmp//'/ours.rc' &
         //' && grep -qx 1 '//tmp//'/ref.rc && grep -qx 1 '//tmp//'/ours.rc' &
         //' && cmp -s '//tmp//'/first.out '//tmp//'/ours.out' &
         //' && test $(wc -c < '//tmp//'/ours.out) -lt $(wc -c < '//tmp//'/ref.out)'), &
         'edges: '//label)
   end subroutine member_keeps

   subroutine match(error, payload, conv, label, same_bytes, root)
      type(error_type), allocatable, intent(inout) :: error
      character(len=*), intent(in) :: payload, conv, label
      !> Compare stdout when conversion fails. A 1.6.1 lex error writes none.
      logical, intent(in), optional :: same_bytes
      !> Root struct name. The default is All.
      character(len=*), intent(in), optional :: root
      integer :: err
      character(len=:), allocatable :: cmd, tail, typ
      logical :: full
      if (allocated(error)) return
      full = .false.
      if (present(same_bytes)) full = same_bytes
      typ = 'All'
      if (present(root)) typ = root
      call spit(tmp//'/in.txt', payload, err)
      if (err /= 0) then
         call test_failed(error, 'edges: write '//label)
         return
      end if
      if (full) then
         tail = ' && cmp -s '//tmp//'/ref.out '//tmp//'/ours.out'
      else
         tail = ' && if grep -qx 0 '//tmp//'/ref.rc; then cmp -s '//tmp &
                //'/ref.out '//tmp//'/ours.out; else true; fi'
      end if
      cmd = capnpf_setup()//' && INC=$("${CAPNP_FORTRAN_ROOT:-.}/test/dev_schemas.sh" --include)' &
         //' && capnp convert -I"$INC" '//conv//' '//tmp//'/all.capnp '//typ//' < ' &
         //tmp//'/in.txt > '//tmp//'/ref.out 2>'//tmp//'/ref.err; echo $? > '//tmp//'/ref.rc' &
         //' && "$CAP" convert -I"$INC" '//conv//' '//tmp//'/all.capnp '//typ//' < ' &
         //tmp//'/in.txt > '//tmp//'/ours.out 2>'//tmp//'/ours.err; echo $? > '//tmp//'/ours.rc' &
         //' && cmp -s '//tmp//'/ref.rc '//tmp//'/ours.rc'//tail
      call check_(error, sh(cmd), 'edges: '//label)
   end subroutine match

   subroutine run_text_layout(error)
      type(error_type), allocatable, intent(out) :: error
      character(len=*), parameter :: sch = &
         '@0xe82731ac4d9bf560;'//achar(10)// &
         'struct Two { a @0 :Text; b @1 :Text; }'//achar(10)
      integer :: err
      character(len=:), allocatable :: cmd
      if (.not. capnp_bin()) then
         call schema_skip(error)
         return
      end if
      if (.not. sh('mkdir -p '//tmp)) then
         call test_failed(error, 'mkdir')
         return
      end if
      call spit(tmp//'/two.capnp', sch, err)
      call check_(error, err == 0, 'layout: schema')
      call spit(tmp//'/two.txt', '(b = "B", a = "A")', err)
      if (err /= 0) then
         call test_failed(error, 'layout: input')
         return
      end if
      cmd = capnpf_setup()//' && INC=$("${CAPNP_FORTRAN_ROOT:-.}/test/dev_schemas.sh" --include)' &
         //' && capnp convert -I"$INC" text:binary '//tmp//'/two.capnp Two < ' &
         //tmp//'/two.txt > '//tmp//'/two.binary.ref' &
         //' && "$CAP" convert -I"$INC" text:binary '//tmp//'/two.capnp Two < ' &
         //tmp//'/two.txt > '//tmp//'/two.binary.ours' &
         //' && cmp -s '//tmp//'/two.binary.ref '//tmp//'/two.binary.ours' &
         //' && capnp convert -I"$INC" text:flat '//tmp//'/two.capnp Two < ' &
         //tmp//'/two.txt > '//tmp//'/two.flat.ref' &
         //' && "$CAP" convert -I"$INC" text:flat '//tmp//'/two.capnp Two < ' &
         //tmp//'/two.txt > '//tmp//'/two.flat.ours' &
         //' && cmp -s '//tmp//'/two.flat.ref '//tmp//'/two.flat.ours'
      call check_(error, sh(cmd), 'edges: shuffled text layout')
   end subroutine run_text_layout

   subroutine run_nest_depth(error)
      type(error_type), allocatable, intent(out) :: error
      character(len=*), parameter :: sch = &
         '@0x8e7d6c5b4a392817;'//achar(10)// &
         'struct Node { kid @0 :Node; v @1 :Int32; }'//achar(10)
      integer :: err
      if (.not. capnp_bin()) then
         call schema_skip(error)
         return
      end if
      if (.not. sh('mkdir -p '//tmp)) then
         call test_failed(error, 'mkdir')
         return
      end if
      call spit(tmp//'/node.capnp', sch, err)
      call check_(error, err == 0, 'nest: schema')
      call one_depth(error, 100, 'text')
      call one_depth(error, 100, 'json')
      call one_depth(error, 300, 'text')
      call one_depth(error, 300, 'json')
      call json_depth(error, 64, .true.)
      call json_depth(error, 65, .false.)
   end subroutine run_nest_depth

   !> Canonical conversion in capnp 1.4.0 traverses a long pointer chain.
   subroutine run_canonical_depth(error)
      type(error_type), allocatable, intent(out) :: error
      character(len=*), parameter :: sch = &
         '@0x8e7d6c5b4a392817;'//achar(10)// &
         'struct Node { kid @0 :Node; v @1 :Int32; }'//achar(10)
      integer :: err
      if (.not. capnp_bin()) then
         call schema_skip(error)
         return
      end if
      if (.not. sh('mkdir -p '//tmp)) then
         call test_failed(error, 'mkdir')
         return
      end if
      call spit(tmp//'/node.capnp', sch, err)
      call check_(error, err == 0, 'canonical-depth: schema')
      call one_depth(error, 1000, 'canonical')
   end subroutine run_canonical_depth

   subroutine one_depth(error, depth, fmt)
      type(error_type), allocatable, intent(inout) :: error
      integer, intent(in) :: depth
      character(len=*), intent(in) :: fmt
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root, cur, kid
      integer(int8), allocatable :: bytes(:)
      integer :: err, i
      character(len=16) :: dbuf
      if (allocated(error)) return
      call capnp_message_init_builder(msg, err)
      root = capnp_new_struct(msg, 1, 1, err)
      call capnp_set_i32(root, 0_int64, 1_int32, err)
      cur = root
      do i = 2, depth
         kid = capnp_new_struct(msg, 1, 1, err)
         call capnp_set_i32(kid, 0_int64, int(i, int32), err)
         call capnp_setp(cur, 0, kid, err)
         cur = kid
      end do
      call capnp_set_root(msg, root, err)
      call capnp_serialize_bytes(msg, bytes, err)
      call capnp_write_file(tmp//'/nest.bin', bytes, err)
      call capnp_message_free(msg)
      write (dbuf, '(i0)') depth
      call check_(error, err == 0 .and. sh(capnpf_setup() &
         //' && capnp convert binary:'//fmt//' '//tmp//'/node.capnp Node < ' &
         //tmp//'/nest.bin > '//tmp//'/nest.ref 2>'//tmp//'/nest.ref.err; echo $? > ' &
         //tmp//'/nest.ref.rc' &
         //' && "$CAP" convert binary:'//fmt//' '//tmp//'/node.capnp Node < ' &
         //tmp//'/nest.bin > '//tmp//'/nest.ours 2>'//tmp//'/nest.ours.err; echo $? > ' &
         //tmp//'/nest.ours.rc' &
         //' && cmp -s '//tmp//'/nest.ref.rc '//tmp//'/nest.ours.rc' &
         //' && grep -qx 0 '//tmp//'/nest.ref.rc' &
         //' && cmp -s '//tmp//'/nest.ref '//tmp//'/nest.ours'), &
         'edges: depth '//trim(dbuf)//' binary:'//fmt)
   end subroutine one_depth

   subroutine json_depth(error, depth, expect_ok)
      type(error_type), allocatable, intent(inout) :: error
      integer, intent(in) :: depth
      logical, intent(in) :: expect_ok
      character(len=:), allocatable :: json, cmd
      character(len=16) :: buf
      integer :: err, i
      if (allocated(error)) return
      json = '{"v":1}'
      do i = 0, depth - 2
         write (buf, '(i0)') i
         json = '{"kid":'//json//',"v":'//trim(buf)//'}'
      end do
      call spit(tmp//'/nest.json', json, err)
      if (err /= 0) then
         call test_failed(error, 'json depth: write')
         return
      end if
      cmd = capnpf_setup()//' && capnp convert json:binary '//tmp//'/node.capnp Node < ' &
         //tmp//'/nest.json > '//tmp//'/jd.ref 2>'//tmp//'/jd.ref.err; echo $? > ' &
         //tmp//'/jd.ref.rc' &
         //' && "$CAP" convert json:binary '//tmp//'/node.capnp Node < ' &
         //tmp//'/nest.json > '//tmp//'/jd.ours 2>'//tmp//'/jd.ours.err; echo $? > ' &
         //tmp//'/jd.ours.rc' &
         //' && cmp -s '//tmp//'/jd.ref.rc '//tmp//'/jd.ours.rc'
      if (expect_ok) then
         cmd = cmd//' && grep -qx 0 '//tmp//'/jd.ref.rc' &
            //' && cmp -s '//tmp//'/jd.ref '//tmp//'/jd.ours'
      else
         cmd = cmd//' && ! grep -qx 0 '//tmp//'/jd.ref.rc'
      end if
      write (buf, '(i0)') depth
      call check_(error, sh(cmd), 'edges: json depth '//trim(buf))
   end subroutine json_depth

   !> Depth 63 still matches capnp 1.4.0. A value inside 64 parentheses
   !> is a parse error, as in the 1.6.1 lexer, including a value at depth 1000.
   subroutine run_text_depth(error)
      type(error_type), allocatable, intent(out) :: error
      character(len=*), parameter :: sch = &
         '@0x8e7d6c5b4a392817;'//achar(10)// &
         'struct Node { kid @0 :Node; v @1 :Int32; }'//achar(10)
      integer :: err
      if (.not. capnp_bin()) then
         call schema_skip(error)
         return
      end if
      if (.not. sh('mkdir -p '//tmp)) then
         call test_failed(error, 'mkdir')
         return
      end if
      call spit(tmp//'/node.capnp', sch, err)
      call check_(error, err == 0, 'text-depth: schema')
      call text_depth(error, 63, .true.)
      call text_depth(error, 64, .false.)
      call text_depth(error, 1000, .false.)
   end subroutine run_text_depth

   subroutine text_depth(error, depth, agree)
      type(error_type), allocatable, intent(inout) :: error
      integer, intent(in) :: depth
      logical, intent(in) :: agree
      character(len=:), allocatable :: text
      character(len=16) :: buf, dbuf
      integer :: err, i
      if (allocated(error)) return
      text = '(v = 1)'
      do i = 0, depth - 2
         write (buf, '(i0)') i
         text = '(kid = '//text//', v = '//trim(buf)//')'
      end do
      call spit(tmp//'/nest.txt', text, err)
      if (err /= 0) then
         call test_failed(error, 'text-depth: write')
         return
      end if
      write (dbuf, '(i0)') depth
      if (agree) then
         call check_(error, sh(capnpf_setup() &
            //' && capnp convert text:binary '//tmp//'/node.capnp Node < ' &
            //tmp//'/nest.txt > '//tmp//'/td.ref 2>'//tmp//'/td.ref.err; echo $? > ' &
            //tmp//'/td.ref.rc' &
            //' && "$CAP" convert text:binary '//tmp//'/node.capnp Node < ' &
            //tmp//'/nest.txt > '//tmp//'/td.ours 2>'//tmp//'/td.ours.err; echo $? > ' &
            //tmp//'/td.ours.rc' &
            //' && cmp -s '//tmp//'/td.ref.rc '//tmp//'/td.ours.rc' &
            //' && grep -qx 0 '//tmp//'/td.ref.rc' &
            //' && cmp -s '//tmp//'/td.ref '//tmp//'/td.ours'), &
            'edges: text depth '//trim(dbuf))
      else
         call check_(error, sh(capnpf_setup() &
            //' && capnp convert text:binary '//tmp//'/node.capnp Node < ' &
            //tmp//'/nest.txt > /dev/null 2>'//tmp//'/td.ref.err; echo $? > ' &
            //tmp//'/td.ref.rc' &
            //' && "$CAP" convert text:binary '//tmp//'/node.capnp Node < ' &
            //tmp//'/nest.txt > /dev/null 2>'//tmp//'/td.ours.err; echo $? > ' &
            //tmp//'/td.ours.rc' &
            //' && grep -qx 0 '//tmp//'/td.ref.rc' &
            //' && ! grep -qx 0 '//tmp//'/td.ours.rc'), &
            'edges: text depth '//trim(dbuf))
      end if
   end subroutine text_depth

   subroutine run_corrupt_input(error)
      type(error_type), allocatable, intent(out) :: error
      integer(int8), allocatable :: raw(:)
      if (.not. capnp_bin()) then
         call schema_skip(error)
         return
      end if
      if (.not. sh('mkdir -p '//tmp)) then
         call test_failed(error, 'mkdir')
         return
      end if

      allocate (raw(0:14))
      raw = 0_int8
      raw(4) = 1_int8
      call corrupt_case(error, raw, 'truncated segment')

      deallocate (raw)
      allocate (raw(0:15))
      raw = 0_int8
      raw(4) = 1_int8
      call cp_put_i64(raw, 8_int64, 1_int64)
      call corrupt_case(error, raw, 'void list at segment end')

      call cp_put_i64(raw, 8_int64, 2_int64)
      call corrupt_case(error, raw, 'self far pointer')

      call cp_put_i64(raw, 8_int64, wp_make_list(0_int32, CAPNP_SZ_BYTE, 100_int64))
      call corrupt_case(error, raw, 'out of bounds list')

      call cp_put_i64(raw, 8_int64, wp_make_struct(1_int32, 0_int32, 0_int32))
      call corrupt_case(error, raw, 'empty struct past segment')

      deallocate (raw)
      allocate (raw(0:47))
      raw = 0_int8
      raw(4) = 5_int8
      call cp_put_i64(raw, 8_int64, wp_make_struct(0_int32, 1_int32, 1_int32))
      call cp_put_i64(raw, 16_int64, 7_int64)
      call cp_put_i64(raw, 24_int64, wp_make_far(.false., 4_int64, 0_int64))
      call cp_put_i64(raw, 32_int64, 99_int64)
      call cp_put_i64(raw, 40_int64, wp_make_struct(-2_int32, 1_int32, 0_int32))
      call corrupt_case(error, raw, 'landing pad in the same segment')

      deallocate (raw)
      allocate (raw(0:55))
      raw = 0_int8
      raw(4) = 6_int8
      call cp_put_i64(raw, 8_int64, wp_make_struct(0_int32, 1_int32, 1_int32))
      call cp_put_i64(raw, 16_int64, 7_int64)
      call cp_put_i64(raw, 24_int64, wp_make_far(.true., 4_int64, 0_int64))
      call cp_put_i64(raw, 32_int64, 99_int64)
      call cp_put_i64(raw, 40_int64, wp_make_far(.false., 3_int64, 0_int64))
      call cp_put_i64(raw, 48_int64, wp_make_struct(0_int32, 1_int32, 0_int32))
      call corrupt_case(error, raw, 'double far in the same segment')

      deallocate (raw)
      allocate (raw(0:47))
      raw = 0_int8
      raw(0) = 1_int8
      raw(4) = 3_int8
      raw(8) = 1_int8
      call cp_put_i64(raw, 16_int64, wp_make_struct(0_int32, 1_int32, 1_int32))
      call cp_put_i64(raw, 24_int64, 7_int64)
      call cp_put_i64(raw, 32_int64, wp_make_far(.false., 0_int64, 1_int64))
      call cp_put_i64(raw, 40_int64, wp_make_far(.false., 2_int64, 0_int64))
      call corrupt_case(error, raw, 'far pointers in a cycle')

      deallocate (raw)
      allocate (raw(0:63))
      raw = 0_int8
      raw(0) = 2_int8
      raw(4) = 3_int8
      raw(8) = 1_int8
      raw(12) = 2_int8
      call cp_put_i64(raw, 16_int64, wp_make_struct(0_int32, 1_int32, 1_int32))
      call cp_put_i64(raw, 24_int64, 7_int64)
      call cp_put_i64(raw, 32_int64, wp_make_far(.false., 0_int64, 1_int64))
      call cp_put_i64(raw, 40_int64, wp_make_far(.false., 0_int64, 2_int64))
      call cp_put_i64(raw, 48_int64, wp_make_struct(0_int32, 1_int32, 0_int32))
      call cp_put_i64(raw, 56_int64, 99_int64)
      call corrupt_case(error, raw, 'landing pad that is far')
   end subroutine run_corrupt_input

   subroutine corrupt_case(error, raw, label)
      type(error_type), allocatable, intent(inout) :: error
      integer(int8), intent(in) :: raw(0:)
      character(len=*), intent(in) :: label
      integer :: err
      character(len=:), allocatable :: cmd
      if (allocated(error)) return
      call capnp_write_file(tmp//'/corrupt.bin', raw, err)
      if (err /= CAPNP_OK) then
         call test_failed(error, 'corrupt: write '//label)
         return
      end if
      cmd = capnpf_setup()//' && capnp convert binary:canonical < '//tmp//'/corrupt.bin > ' &
         //tmp//'/corrupt.ref 2>'//tmp//'/corrupt.ref.err; echo $? > '//tmp//'/corrupt.ref.rc' &
         //' && "$CAP" convert binary:canonical < '//tmp//'/corrupt.bin > '//tmp//'/corrupt.ours' &
         //' 2>'//tmp//'/corrupt.ours.err; echo $? > '//tmp//'/corrupt.ours.rc' &
         //' && cmp -s '//tmp//'/corrupt.ref.rc '//tmp//'/corrupt.ours.rc' &
         //' && if grep -qx 0 '//tmp//'/corrupt.ref.rc; then cmp -s '//tmp &
         //'/corrupt.ref '//tmp//'/corrupt.ours; else true; fi'
      call check_(error, sh(cmd), 'corrupt: '//label)
   end subroutine corrupt_case

   subroutine run_segment_sweep(error)
      type(error_type), allocatable, intent(out) :: error
      character(len=*), parameter :: sch = &
         'using Json = import "/capnp/compat/json.capnp";'//achar(10)// &
         '@0x9a1b2c3d4e5f6071;'//achar(10)// &
         'struct All {'//achar(10)// &
         '  i8 @0 :Int8; u8 @1 :UInt8; i32 @2 :Int32; i64 @3 :Int64; u64 @4 :UInt64;'//achar(10)// &
         '  f64 @5 :Float64; txt @6 :Text; dat @7 :Data;'//achar(10)// &
         '  hx @8 :Data $Json.hex; b64 @9 :Data $Json.base64; col @10 :Color;'//achar(10)// &
         '  li32 @11 :List(Int32);'//achar(10)// &
         '}'//achar(10)// &
         'enum Color { red @0; blue @1; }'//achar(10)
      character(len=*), parameter :: payload = &
         '{"txt":"abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789",' &
         //'"li32":[1,2,3,4,5,6,7,8,9,10,11,12]}'
      integer :: err
      if (.not. have_capnp()) then
         call schema_skip(error)
         return
      end if
      if (.not. sh('mkdir -p '//tmp)) then
         call test_failed(error, 'mkdir')
         return
      end if
      call spit(tmp//'/all.capnp', sch, err)
      call check_(error, err == 0, 'sweep: schema')
      call spit(tmp//'/seg.json', payload, err)
      call check_(error, err == 0, 'sweep: payload')
      call check_(error, sh(capnpf_setup() &
         //' && INC=$("${CAPNP_FORTRAN_ROOT:-.}/test/dev_schemas.sh" --include)' &
         //' && nerr=0' &
         //' && for n in $(seq 1 64); do' &
         //' capnp convert -I"$INC" --segment-size=$n json:binary '//tmp &
         //'/all.capnp All < '//tmp//'/seg.json > '//tmp//'/s.ref' &
         //' && "$CAP" convert -I"$INC" --segment-size=$n json:binary '//tmp &
         //'/all.capnp All < '//tmp//'/seg.json > '//tmp//'/s.ours' &
         //' && cmp -s '//tmp//'/s.ref '//tmp//'/s.ours || nerr=$((nerr+1));' &
         //' done && test "$nerr" = 0'), 'edges: segment-size 1..64')
   end subroutine run_segment_sweep

   !> Far pointer whose landing pad is the first word of the next segment.
   !> Segment size 2 fills the root segment with the root pointer and the
   !> one-word struct, so the text opens a new segment.
   subroutine run_far_pad(error)
      type(error_type), allocatable, intent(out) :: error
      character(len=*), parameter :: sch = &
         '@0xa1b2c3d4e5f60718;'//achar(10)// &
         'struct Pad { txt @0 :Text; }'//achar(10)
      integer :: err
      if (.not. capnp_bin()) then
         call schema_skip(error)
         return
      end if
      if (.not. sh('mkdir -p '//tmp)) then
         call test_failed(error, 'mkdir')
         return
      end if
      call spit(tmp//'/pad.capnp', sch, err)
      call check_(error, err == 0, 'pad: schema')
      call spit(tmp//'/pad.txt', '(txt = "hello")', err)
      call check_(error, sh(capnpf_setup() &
         //' && INC=$("${CAPNP_FORTRAN_ROOT:-.}/test/dev_schemas.sh" --include)' &
         //' && capnp convert -I"$INC" --segment-size=2 text:binary '//tmp &
         //'/pad.capnp Pad < '//tmp//'/pad.txt > '//tmp//'/pad.ref' &
         //' && "$CAP" convert -I"$INC" --segment-size=2 text:binary '//tmp &
         //'/pad.capnp Pad < '//tmp//'/pad.txt > '//tmp//'/pad.ours' &
         //' && cmp -s '//tmp//'/pad.ref '//tmp//'/pad.ours'), &
         'edges: far landing pad')
   end subroutine run_far_pad

   subroutine run_huge_list(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_dyn_schema_t), target :: schema
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root, lst
      integer(int8), allocatable :: bytes(:), cgr(:)
      integer :: err, idx
      character(len=*), parameter :: sch = &
         '@0x8f0c3d2b1a947e66;'//achar(10)// &
         'struct IntList { xs @0 :List(Int32); }'//achar(10)
      if (.not. capnp_bin()) then
         call schema_skip(error)
         return
      end if
      if (.not. sh('mkdir -p '//tmp)) then
         call test_failed(error, 'mkdir')
         return
      end if
      call spit(tmp//'/intlist.capnp', sch, err)
      if (.not. sh('capnp compile -o- '//tmp//'/intlist.capnp > '//tmp//'/intlist.cgr')) then
         call test_failed(error, 'huge: compile')
         return
      end if
      call capnp_read_file(tmp//'/intlist.cgr', cgr, err)
      call capnp_dyn_load(schema, cgr, err)
      idx = capnp_dyn_find(schema, 'IntList', err)
      call capnp_message_init_builder(msg, err)
      root = capnp_dyn_new_root(schema, idx, msg, err)
      lst = capnp_dyn_init_list(schema, idx, root, 'xs', 17000000_int64, err)
      call check_(error, err == CAPNP_OK .and. capnp_list_len(lst) == 17000000_int64, &
                  'huge: allocated')
      call capnp_serialize_bytes(msg, bytes, err)
      call capnp_write_file(tmp//'/huge.bin', bytes, err)
      call capnp_message_free(msg)
      call capnp_dyn_free(schema)
      call check_(error, err == 0, 'huge: wrote')
      call check_(error, sh(capnpf_setup() &
         //' && capnp convert binary:json '//tmp//'/intlist.capnp IntList < ' &
         //tmp//'/huge.bin > '//tmp//'/huge.json.ref; echo $? > '//tmp//'/huge.json.ref.rc' &
         //' && "$CAP" convert binary:json '//tmp//'/intlist.capnp IntList < ' &
         //tmp//'/huge.bin > '//tmp//'/huge.json.ours; echo $? > '//tmp//'/huge.json.ours.rc' &
         //' && cmp -s '//tmp//'/huge.json.ref.rc '//tmp//'/huge.json.ours.rc' &
         //' && grep -qx 0 '//tmp//'/huge.json.ref.rc' &
         //' && cmp -s '//tmp//'/huge.json.ref '//tmp//'/huge.json.ours'), &
         'edges: 17M list binary:json')
      call check_(error, sh(capnpf_setup() &
         //' && capnp convert binary:text '//tmp//'/intlist.capnp IntList < ' &
         //tmp//'/huge.bin > '//tmp//'/huge.txt.ref; echo $? > '//tmp//'/huge.txt.ref.rc' &
         //' && "$CAP" convert binary:text '//tmp//'/intlist.capnp IntList < ' &
         //tmp//'/huge.bin > '//tmp//'/huge.txt.ours; echo $? > '//tmp//'/huge.txt.ours.rc' &
         //' && cmp -s '//tmp//'/huge.txt.ref.rc '//tmp//'/huge.txt.ours.rc' &
         //' && grep -qx 0 '//tmp//'/huge.txt.ref.rc' &
         //' && cmp -s '//tmp//'/huge.txt.ref '//tmp//'/huge.txt.ours'), &
         'edges: 17M list binary:text')
   end subroutine run_huge_list

   subroutine run_oversize_flat(error)
      type(error_type), allocatable, intent(out) :: error
      integer(int8), allocatable :: big(:)
      integer(int64), parameter :: nwords = 8388609_int64
      integer(int64) :: nbytes
      integer :: err
      if (.not. capnp_bin()) then
         call schema_skip(error)
         return
      end if
      if (.not. sh('mkdir -p '//tmp)) then
         call test_failed(error, 'mkdir')
         return
      end if
      nbytes = 8_int64 + nwords*CAPNP_WORD_BYTES
      allocate (big(0:nbytes - 1))
      big = 0_int8
      big(0) = 0_int8
      big(4) = 1_int8
      big(6) = int(-128, int8)
      call cp_put_i64(big, 8_int64, wp_make_struct(0_int32, 1_int32, 0_int32))
      call cp_put_i64(big, 16_int64, 42_int64)
      call capnp_write_file(tmp//'/over.bin', big, err)
      call check_(error, err == 0 .and. sh(capnpf_setup() &
         //' && capnp convert binary:binary < '//tmp//'/over.bin > '//tmp//'/over.ref' &
         //'; echo $? > '//tmp//'/over.ref.rc' &
         //' && "$CAP" convert binary:binary < '//tmp//'/over.bin > '//tmp//'/over.ours' &
         //'; echo $? > '//tmp//'/over.ours.rc' &
         //' && cmp -s '//tmp//'/over.ref.rc '//tmp//'/over.ours.rc' &
         //' && grep -qx 0 '//tmp//'/over.ref.rc' &
         //' && cmp -s '//tmp//'/over.ref '//tmp//'/over.ours'), &
         'edges: binary:binary past eight mebiwords')
   end subroutine run_oversize_flat

   subroutine run_prefix_overwrite(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_dyn_schema_t), target :: schema
      type(capnp_message_t), target :: msg
      integer(int8), allocatable :: bytes(:), cgr(:)
      integer(int8) :: abcd(4), oldlist(16)
      integer :: err, idx, k
      character(len=*), parameter :: sch = &
         '@0x8f0c3d2b1a947e68;'//achar(10)// &
         'struct Box { flag @0 :Bool; name @1 :Text; xs @2 :List(Int32); }'//achar(10)
      character(len=*), parameter :: body = &
         '(flag = true, flag = false, name = "abcd", name = "z", '// &
         'xs = [1, 2, 3, 4], xs = [9])'
      abcd = [iachar('a'), iachar('b'), iachar('c'), iachar('d')]
      do k = 1, 4
         oldlist(k*4 - 3) = int(k, int8)
         oldlist(k*4 - 2) = 0_int8
         oldlist(k*4 - 1) = 0_int8
         oldlist(k*4) = 0_int8
      end do
      if (.not. capnp_bin()) then
         call schema_skip(error)
         return
      end if
      if (.not. sh('mkdir -p '//tmp)) then
         call test_failed(error, 'prefix: mkdir')
         return
      end if
      call spit(tmp//'/pre.capnp', sch, err)
      call check_(error, err == 0, 'prefix: schema')
      call spit(tmp//'/pre.txt', body, err)
      call check_(error, err == 0, 'prefix: text')
      if (.not. sh('capnp compile -o- '//tmp//'/pre.capnp > '//tmp//'/pre.cgr')) then
         call test_failed(error, 'prefix: compile')
         return
      end if
      call capnp_read_file(tmp//'/pre.cgr', cgr, err)
      call capnp_dyn_load(schema, cgr, err)
      idx = capnp_dyn_find(schema, 'Box', err)
      call capnp_message_init_builder(msg, err)
      call capnp_text_decode(schema, idx, body, msg, err)
      call check_(error, err == CAPNP_OK, 'prefix: decode')
      call capnp_serialize_bytes(msg, bytes, err)
      call capnp_write_file(tmp//'/pre.ours', bytes, err)
      call capnp_message_free(msg)
      call capnp_dyn_free(schema)
      call check_(error, err == 0, 'prefix: wrote')
      call check_(error, .not. has_bytes(bytes, abcd) .and. &
                  .not. has_bytes(bytes, oldlist), &
                  'prefix: replaced text and list are zero')
      call check_(error, sh(capnpf_setup() &
         //' && capnp convert text:binary '//tmp//'/pre.capnp Box < ' &
         //tmp//'/pre.txt > '//tmp//'/pre.ref' &
         //' && capnp convert binary:binary '//tmp//'/pre.capnp Box < ' &
         //tmp//'/pre.ours > '//tmp//'/pre.copy' &
         //' && cmp -s '//tmp//'/pre.ref '//tmp//'/pre.copy'), &
         'prefix: reachable message matches capnp 1.4.0')
   end subroutine run_prefix_overwrite

   logical function has_bytes(buf, needle) result(yes)
      integer(int8), intent(in) :: buf(:), needle(:)
      integer(int64) :: i, n, m
      yes = .false.
      n = size(buf, kind=int64)
      m = size(needle, kind=int64)
      if (m < 1_int64 .or. n < m) return
      do i = 1_int64, n - m + 1_int64
         if (all(buf(i:i + m - 1_int64) == needle)) then
            yes = .true.
            return
         end if
      end do
   end function has_bytes

end module test_edges

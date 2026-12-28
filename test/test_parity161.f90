!> C++ 1.6.1 text-lexer and SchemaLoader cases, measured independently.
module test_parity161
   use testdrive, only: unittest_type, error_type, check, test_failed
   use, intrinsic :: iso_fortran_env, only: int8, int32, int64
   use, intrinsic :: iso_c_binding, only: c_char, c_int, c_long, c_funptr, &
      c_null_char, c_size_t, c_funloc
   use capnp
   use capnp_schema
   use capnp_dynamic
   use capnp_text
   use capnp_json
   use cli_path, only: have_capnp, schema_skip
   implicit none
   private
   public :: collect_parity161

   integer(int64), parameter :: ID_ROOT = 1001_int64
   integer(int64), parameter :: ID_GROUP = 1002_int64
   integer(int64), parameter :: ID_INNER = 1003_int64
   integer(int64), parameter :: ID_DECOY = 1004_int64
   integer(int64), parameter :: ID_OTHER = 1005_int64
   type(capnp_dyn_schema_t), pointer :: limited_schema => null()
   integer :: limited_err = 0

contains

   subroutine collect_parity161(testsuite)
      type(unittest_type), allocatable, intent(out) :: testsuite(:)
      allocate (testsuite(2))
      testsuite(1)%name = "text-nest-161"
      testsuite(1)%test => run_text_nest
      testsuite(2)%name = "schema-161"
      testsuite(2)%test => run_schema
   end subroutine collect_parity161

   subroutine check_(error, cond, name)
      type(error_type), allocatable, intent(inout) :: error
      logical, intent(in) :: cond
      character(len=*), intent(in) :: name
      if (allocated(error)) return
      call check(error, cond, name)
   end subroutine check_

   subroutine run_text_nest(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_dyn_schema_t) :: schema
      type(capnp_message_t) :: msg
      type(capnp_ptr_t) :: root, inner
      character(len=:), allocatable :: src, text
      integer(int8), allocatable :: bytes(:)
      integer :: err, sink, box, nest, chain, beg, last
      integer(int64) :: got
      integer(int8), allocatable :: raw(:)
      if (.not. have_capnp()) then
         call schema_skip(error)
         return
      end if
      src = '@0x8a11b1c2d3e4f506;'//achar(10)// &
            'struct Sink { count @0 :UInt32; scores @1 :List(Int32);'// &
            ' label @2 :Text; blob @3 :Data; }'//achar(10)// &
            'struct Box { kid @0 :Box; }'//achar(10)// &
            'struct Nest { sub @0 :List(Nest); }'//achar(10)// &
            'struct Chain { v @0 :UInt32; next @1 :Chain; }'//achar(10)
      call compile_src(error, schema, src)
      if (allocated(error)) return
      sink = capnp_dyn_find(schema, 'Sink', err)
      box = capnp_dyn_find(schema, 'Box', err)
      nest = capnp_dyn_find(schema, 'Nest', err)
      chain = capnp_dyn_find(schema, 'Chain', err)
      call check_(error, sink > 0 .and. box > 0 .and. nest > 0 .and. chain > 0, &
                  'schema')
      if (allocated(error)) then
         call capnp_dyn_free(schema)
         return
      end if
      text = repeat('(', 63)//'count = 1'//repeat(')', 63)
      call capnp_text_decode(schema, sink, text, msg, err)
      root = capnp_root(msg, err)
      got = -1_int64
      if (err == CAPNP_OK) got = capnp_dyn_get_int(schema, sink, root, 'count', err)
      call check_(error, err == CAPNP_OK .and. got == 1_int64, 'paren-63-value')
      call capnp_message_free(msg)
      call expect_arg(error, schema, sink, &
                      repeat('(', 64)//'count = 1'//repeat(')', 64), 'paren-64-value')
      text = '(next = '//repeat('(', 62)//'1'//repeat(')', 62)//')'
      call capnp_text_decode(schema, chain, text, msg, err)
      root = capnp_root(msg, err)
      inner = capnp_dyn_getp(schema, chain, root, 'next', err)
      got = -1_int64
      if (err == CAPNP_OK) got = capnp_dyn_get_int(schema, chain, inner, 'v', err)
      call check_(error, err == CAPNP_OK .and. got == 1_int64, 'bare-63')
      call capnp_message_free(msg)
      call expect_arg(error, schema, chain, &
                      '(next = '//repeat('(', 63)//'1'//repeat(')', 63)//')', 'bare-64')
      call expect_arg(error, schema, sink, &
                      repeat('(', 4000)//'count = 1'//repeat(')', 4000), 'paren-4000')
      call expect_ok(error, schema, box, kid_text(64), 'kid-64')
      call expect_arg(error, schema, box, kid_text(65), 'kid-65')
      call expect_ok(error, schema, box, repeat('(', 64)//repeat(')', 64), 'empty-64')
      call expect_ok(error, schema, box, &
                     repeat('(', 64)//' '//achar(10)//achar(11)//achar(12)// &
                     achar(13)//repeat(')', 64), 'ws-inside-64')
      call expect_arg(error, schema, box, repeat('(', 65)//repeat(')', 65), 'empty-65')
      call expect_arg(error, schema, box, &
                      repeat('(kid = (', 20000)//repeat(')', 40000), 'chain-20000')
      call expect_ok(error, schema, sink, &
                     repeat('( ', 63)//'count = 1'//repeat(' )', 63), 'spaced-63')
      call expect_ok(error, schema, sink, &
                     repeat('(', 62)//'scores = [1]'//repeat(')', 62), 'scores-62')
      call expect_ok(error, schema, sink, &
                     repeat('(', 63)//'scores = []'//repeat(')', 63), 'scores-empty-63')
      call expect_arg(error, schema, sink, &
                      repeat('(', 63)//'scores = [1]'//repeat(')', 63), 'scores-63')
      call expect_ok(error, schema, sink, &
                     '(label = "'//repeat('(', 80)//'")', 'quoted-parens')
      call expect_ok(error, schema, sink, &
                     '(label = `'//repeat('(', 80)//achar(10)//')', 'backtick-parens')
      call expect_ok(error, schema, sink, &
                     repeat('(', 63)//'count = 1 #'//repeat('(', 80)//achar(10)// &
                     repeat(')', 63), 'comment-parens')
      call expect_ok(error, schema, box, &
                     repeat('(', 64)//'# c'//achar(10)//repeat(')', 64), 'comment-in-64')
      call expect_bad(error, schema, box, repeat('(', 64)//','//repeat(')', 64), &
                      'comma-in-64')
      call expect_ok(error, schema, sink, &
                     repeat('(', 63)//'label = "a"'//repeat(')', 63), 'string-in-63')
      call expect_arg(error, schema, sink, &
                      repeat('(', 64)//'label = "a"'//repeat(')', 64), 'string-in-64')
      call expect_bad(error, schema, sink, &
                      '(scores = '//repeat('[', 62)//'1'//repeat(']', 62)//')', 'bracket-62')
      call expect_arg(error, schema, sink, &
                      '(scores = '//repeat('[', 63)//'1'//repeat(']', 63)//')', 'bracket-63')
      call expect_ok(error, schema, nest, &
                     repeat('(sub = [', 31)//'()'//repeat('])', 31), 'list-31')
      call expect_arg(error, schema, nest, &
                      repeat('(sub = [', 32)//'()'//repeat('])', 32), 'list-32')
      text = repeat('{"a":', 64)//'1'//repeat('}', 64)
      call capnp_json_decode(schema, sink, text, msg, err)
      call check_(error, err /= CAPNP_ERR_DEPTH, 'json-64')
      call capnp_message_free(msg)
      text = repeat('{"a":', 65)//'1'//repeat('}', 65)
      call capnp_json_decode(schema, sink, text, msg, err)
      call check_(error, err == CAPNP_ERR_DEPTH, 'json-65')
      call capnp_message_free(msg)
      text = repeat('[', 64)//'1'//repeat(']', 64)
      call capnp_json_decode(schema, sink, text, msg, err)
      call check_(error, err /= CAPNP_ERR_DEPTH, 'json-array-64')
      call capnp_message_free(msg)
      text = repeat('[', 65)//'1'//repeat(']', 65)
      call capnp_json_decode(schema, sink, text, msg, err)
      call check_(error, err == CAPNP_ERR_DEPTH, 'json-array-65')
      call capnp_message_free(msg)
      text = repeat('(', 63)//'count = 1,'//repeat(')', 63)
      call capnp_text_decode(schema, sink, text, msg, err)
      root = capnp_root(msg, err)
      got = -1_int64
      if (err == CAPNP_OK) got = capnp_dyn_get_int(schema, sink, root, 'count', err)
      call check_(error, err == CAPNP_OK .and. got == 1_int64, 'comma-inside-63')
      call capnp_message_free(msg)
      text = repeat('(', 64)//repeat(')', 64)
      call capnp_text_span(text, 1, beg, last, err)
      call check_(error, err == CAPNP_OK .and. beg == 1 .and. last == len(text), &
                  'span-64')
      text = repeat('(', 65)//repeat(')', 65)
      call capnp_text_span(text, 1, beg, last, err)
      call check_(error, err == CAPNP_ERR_ARG, 'span-65')
      text = '(blob = 0x"41'//achar(10)//'42")'
      call capnp_text_span(text, 1, beg, last, err)
      call check_(error, err == CAPNP_OK .and. beg == 1 .and. last == len(text), &
                  'span-hex-lf')
      text = '(blob = 0x"41'//achar(11)//'42'//achar(12)//'43'//achar(10)// &
             achar(13)//'44")'
      call capnp_text_decode(schema, sink, text, msg, err)
      if (err == CAPNP_OK) root = capnp_root(msg, err)
      if (err == CAPNP_OK) call capnp_dyn_get_data(schema, sink, root, 'blob', raw, err)
      call check_(error, err == CAPNP_OK .and. allocated(raw), 'hex-ws-alloc')
      if (allocated(raw)) then
         call check_(error, size(raw) == 4 .and. raw(0) == 65_int8 .and. &
                     raw(1) == 66_int8 .and. raw(2) == 67_int8 .and. &
                     raw(3) == 68_int8, 'hex-ws-bytes')
      end if
      call capnp_message_free(msg)
      call expect_arg(error, schema, sink, '(blob = 0x"4'//achar(10)//'1")', &
                      'hex-nibble-lf')
      call expect_arg(error, schema, sink, '(blob = 0x"")', 'hex-empty')
      call expect_arg(error, schema, sink, '(blob = 0x"  ")', 'hex-ws-only')
      call capnp_dyn_free(schema)
   end subroutine run_text_nest

   subroutine expect_ok(error, schema, idx, text, label)
      type(error_type), allocatable, intent(inout) :: error
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      character(len=*), intent(in) :: text, label
      type(capnp_message_t) :: msg
      integer :: err
      if (allocated(error)) return
      call capnp_text_decode(schema, idx, text, msg, err)
      call check_(error, err == CAPNP_OK, label)
      call capnp_message_free(msg)
   end subroutine expect_ok

   subroutine expect_arg(error, schema, idx, text, label)
      type(error_type), allocatable, intent(inout) :: error
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      character(len=*), intent(in) :: text, label
      type(capnp_message_t) :: msg
      integer :: err
      if (allocated(error)) return
      call capnp_text_decode(schema, idx, text, msg, err)
      call check_(error, err == CAPNP_ERR_ARG, label)
      call capnp_message_free(msg)
   end subroutine expect_arg

   subroutine expect_bad(error, schema, idx, text, label)
      type(error_type), allocatable, intent(inout) :: error
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      character(len=*), intent(in) :: text, label
      type(capnp_message_t) :: msg
      integer :: err
      if (allocated(error)) return
      call capnp_text_decode(schema, idx, text, msg, err)
      call check_(error, err /= CAPNP_OK, label)
      call capnp_message_free(msg)
   end subroutine expect_bad

   function kid_text(n) result(text)
      integer, intent(in) :: n
      character(len=:), allocatable :: text
      integer :: i
      text = ''
      do i = 1, n - 1
         text = text//'(kid = '
      end do
      text = text//'('//repeat(')', n)
   end function kid_text

   subroutine compile_src(error, schema, src)
      type(error_type), allocatable, intent(inout) :: error
      type(capnp_dyn_schema_t), intent(out) :: schema
      character(len=*), intent(in) :: src
      character(len=:), allocatable :: dir, cap, cgr
      integer(int8), allocatable :: bytes(:)
      integer :: err, u, st, cs
      if (allocated(error)) return
      dir = parity_dir()
      cap = dir//'/parity161.capnp'
      cgr = dir//'/parity161.cgr'
      open (newunit=u, file=cap, status='replace', action='write', iostat=err)
      if (err /= 0) then
         call test_failed(error, 'write schema')
         call remove_parity(dir)
         return
      end if
      write (u, '(a)', iostat=err) src
      close (u)
      if (err /= 0) then
         call test_failed(error, 'write schema')
         call remove_parity(dir)
         return
      end if
      call execute_command_line('capnp compile -o- "'//cap//'" > "'//cgr//'"', &
                                exitstat=st, cmdstat=cs, wait=.true.)
      if (cs /= 0 .or. st /= 0) then
         call test_failed(error, 'compile schema')
         call remove_parity(dir)
         return
      end if
      call capnp_read_file(cgr, bytes, err)
      call remove_parity(dir)
      call capnp_dyn_load(schema, bytes, err)
      if (err /= CAPNP_OK) call test_failed(error, 'load schema')
   end subroutine compile_src

   !> A pid-suffixed directory under TMPDIR. Two suites must not share
   !> parity161.capnp.
   function parity_dir() result(dir)
      character(len=:), allocatable :: dir
      character(len=512) :: env
      character(len=16) :: pid
      integer :: n, st, rc, cs
      interface
         function c_getpid() bind(c, name='getpid') result(p)
            import :: c_int
            integer(c_int) :: p
         end function c_getpid
      end interface
      call get_environment_variable('TMPDIR', env, length=n, status=st)
      if (st /= 0 .or. n < 1) then
         dir = '/tmp'
      else
         dir = env(1:n)
         if (dir(len(dir):len(dir)) == '/') dir = dir(:len(dir) - 1)
      end if
      write (pid, '(i0)') int(c_getpid())
      dir = dir//'/capnpf-parity161-'//trim(pid)
      call execute_command_line('mkdir -p "'//dir//'"', exitstat=rc, cmdstat=cs)
      if (cs /= 0 .or. rc /= 0) error stop 'test_parity161: cannot create work directory'
   end function parity_dir

   subroutine remove_parity(dir)
      character(len=*), intent(in) :: dir
      integer :: rc, cs
      call execute_command_line('rm -rf "'//dir//'"', exitstat=rc, cmdstat=cs)
   end subroutine remove_parity

   subroutine run_schema(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_dyn_schema_t) :: schema
      type(capnp_message_t) :: msg
      type(capnp_ptr_t) :: root
      character(len=:), allocatable :: text
      integer :: err, words, ptrs
      integer(c_long) :: as_old_cur, as_old_max
      logical :: as_capped
      call install_address_cap(as_old_cur, as_old_max, as_capped)
      if (.not. as_capped) then
         call test_failed(error, 'address-cap')
         return
      end if
      call load_offset(schema, 4294967295_int64, err)
      call check_(error, err == CAPNP_ERR_ARG .and. .not. schema%loaded, 'offset-wrap')
      call capnp_dyn_free(schema)
      call load_offset(schema, 0_int64, err)
      words = size_of(schema, ID_ROOT, .true.)
      call check_(error, err == CAPNP_OK .and. schema%loaded .and. words == 1, 'offset-zero')
      call capnp_dyn_free(schema)
      call load_disc(schema, 268435455_int64, err)
      call check_(error, err == CAPNP_ERR_ARG .and. .not. schema%loaded, 'disc-wrap')
      call capnp_dyn_free(schema)
      call load_disc(schema, 0_int64, err)
      call check_(error, err == CAPNP_OK .and. schema%loaded, 'disc-zero')
      call capnp_dyn_free(schema)
      call load_mismatch(schema, err)
      call check_(error, err == CAPNP_ERR_ARG .and. .not. schema%loaded, 'scope-mismatch')
      call capnp_dyn_free(schema)
      call load_grow(schema, err)
      words = size_of(schema, ID_ROOT, .true.)
      call check_(error, err == CAPNP_OK .and. words == 3, 'scope-grow')
      call capnp_dyn_free(schema)
      call load_nested(schema, err)
      words = size_of(schema, ID_ROOT, .true.)
      call check_(error, err == CAPNP_OK .and. words == 3, 'scope-nested-root')
      words = size_of(schema, ID_GROUP, .true.)
      call check_(error, err == CAPNP_OK .and. words == 3, 'scope-nested-group')
      call capnp_dyn_free(schema)
      call load_two(schema, err)
      call check_(error, err == CAPNP_ERR_ARG .and. .not. schema%loaded, 'scope-two-parents')
      call capnp_dyn_free(schema)
      call load_self(schema, err)
      call check_(error, err == CAPNP_ERR_ARG .and. .not. schema%loaded, 'scope-self')
      call capnp_dyn_free(schema)
      call load_nested_ptr(schema, err)
      ptrs = size_of(schema, ID_ROOT, .false.)
      call check_(error, err == CAPNP_OK .and. ptrs == 1, 'scope-nested-ptr-root')
      ptrs = size_of(schema, ID_GROUP, .false.)
      call check_(error, err == CAPNP_OK .and. ptrs == 1, 'scope-nested-ptr-group')
      call capnp_dyn_free(schema)
      call load_cycle(schema, err)
      call check_(error, err == CAPNP_OK .and. schema%loaded, 'cycle-load')
      if (schema%loaded) then
         call capnp_text_decode(schema, 1, '(g = ())', msg, err)
         call check_(error, err == CAPNP_ERR_DEPTH, 'cycle-text')
         call capnp_message_free(msg)
      end if
      call capnp_dyn_free(schema)
      call load_cycle_pad(schema, 6000, err)
      call check_(error, err == CAPNP_OK .and. schema%loaded, 'cycle-pad-load')
      if (schema%loaded) then
         call capnp_message_init_builder(msg, err)
         if (err == CAPNP_OK) root = capnp_dyn_new_root(schema, 1, msg, err)
         if (err == CAPNP_OK) then
            call capnp_text_encode(schema, 1, root, text, err, pretty=.false.)
         end if
         call check_(error, err == CAPNP_ERR_DEPTH, 'cycle-pad-encode')
         call capnp_message_free(msg)
         call capnp_text_decode(schema, 1, '(g = ())', msg, err)
         call check_(error, err == CAPNP_ERR_DEPTH, 'cycle-pad-text')
         call capnp_message_free(msg)
      end if
      call capnp_dyn_free(schema)
      call load_group_chain(schema, 2, err)
      call check_(error, err == CAPNP_OK .and. schema%loaded, 'group-chain-2-load')
      if (schema%loaded) then
         call capnp_message_init_builder(msg, err)
         if (err == CAPNP_OK) root = capnp_dyn_new_root(schema, 1, msg, err)
         if (err == CAPNP_OK) then
            call capnp_text_encode(schema, 1, root, text, err, pretty=.false.)
         end if
         call check_(error, err == CAPNP_OK .and. text == '(g0 = (g1 = (v = 0)))', &
                     'group-chain-2')
         call capnp_message_free(msg)
      end if
      call capnp_dyn_free(schema)
      call load_group_chain(schema, 5000, err)
      call check_(error, err == CAPNP_OK .and. schema%loaded, 'group-chain-5000-load')
      if (schema%loaded) then
         words = size_of(schema, ID_ROOT, .true.)
         call check_(error, words == 1 .and. size(schema%nodes) == 5001, &
                     'group-chain-5000-nodes')
         call capnp_message_init_builder(msg, err)
         if (err == CAPNP_OK) root = capnp_dyn_new_root(schema, 1, msg, err)
         if (err == CAPNP_OK) then
            call capnp_text_encode(schema, 1, root, text, err, pretty=.false.)
         end if
         call check_(error, err == CAPNP_OK .and. len(text) == 48897, 'group-chain-5000')
         if (err == CAPNP_OK .and. len(text) == 48897) then
            call check_(error, text(1:12) == '(g0 = (g1 = ' .and. &
                        text(43891:43897) == '(v = 0)' .and. &
                        text(43898:48897) == repeat(')', 5000), &
                        'group-chain-5000-text')
         end if
         call capnp_message_free(msg)
         call decode_empty_at(schema, 256, err)
         call check_(error, err == CAPNP_OK, 'group-chain-5000-empty')
      end if
      call capnp_dyn_free(schema)
      call restore_address_cap(as_old_cur, as_old_max)
   end subroutine run_schema

   !> Linux sysname from uname. Other hosts do not use resource 9.
   logical function host_is_linux() result(y)
      character(kind=c_char) :: buf(512)
      interface
         function c_uname(buf) bind(c, name='uname') result(rc)
            import :: c_char, c_int
            character(kind=c_char), intent(out) :: buf(*)
            integer(c_int) :: rc
         end function c_uname
      end interface
      y = .false.
      buf = c_null_char
      if (c_uname(buf) /= 0) return
      y = buf(1) == 'L' .and. buf(2) == 'i' .and. buf(3) == 'n' .and. &
          buf(4) == 'u' .and. buf(5) == 'x' .and. buf(6) == c_null_char
   end function host_is_linux

   !> Linux RLIMIT_AS is 9. 1 GiB stops a group cycle from growing the
   !> stack until the machine is out of memory. A finite hard limit below
   !> 1 GiB is already a cap. A host that is not Linux skips the cap.
   subroutine install_address_cap(old_cur, old_max, capped)
      integer(c_long), intent(out) :: old_cur, old_max
      logical, intent(out) :: capped
      type, bind(c) :: rlimit_t
         integer(c_long) :: rlim_cur
         integer(c_long) :: rlim_max
      end type rlimit_t
      interface
         function c_getrlimit(resource, rlim) bind(c, name='getrlimit') result(rc)
            import :: c_int, rlimit_t
            integer(c_int), value :: resource
            type(rlimit_t), intent(out) :: rlim
            integer(c_int) :: rc
         end function c_getrlimit
         function c_setrlimit(resource, rlim) bind(c, name='setrlimit') result(rc)
            import :: c_int, rlimit_t
            integer(c_int), value :: resource
            type(rlimit_t), intent(in) :: rlim
            integer(c_int) :: rc
         end function c_setrlimit
      end interface
      type(rlimit_t) :: old, lim
      integer(c_int) :: rc
      integer(c_int), parameter :: rlimit_as = 9_c_int
      integer(c_long), parameter :: cap = 1024_c_long*1024_c_long*1024_c_long
      capped = .false.
      old_cur = 0_c_long
      old_max = 0_c_long
      if (.not. host_is_linux()) then
         capped = .true.
         return
      end if
      rc = c_getrlimit(rlimit_as, old)
      if (rc /= 0) return
      old_cur = old%rlim_cur
      old_max = old%rlim_max
      if (old%rlim_max >= 0_c_long .and. cap > old%rlim_max) then
         if (old%rlim_cur >= 0_c_long .and. old%rlim_cur <= old%rlim_max) then
            capped = .true.
         else
            lim = old
            lim%rlim_cur = old%rlim_max
            capped = c_setrlimit(rlimit_as, lim) == 0
         end if
         return
      end if
      if (old%rlim_cur >= 0_c_long .and. old%rlim_cur <= cap) then
         capped = .true.
         return
      end if
      lim = old
      lim%rlim_cur = cap
      capped = c_setrlimit(rlimit_as, lim) == 0
   end subroutine install_address_cap

   subroutine restore_address_cap(old_cur, old_max)
      integer(c_long), intent(in) :: old_cur, old_max
      type, bind(c) :: rlimit_t
         integer(c_long) :: rlim_cur
         integer(c_long) :: rlim_max
      end type rlimit_t
      interface
         function c_setrlimit(resource, rlim) bind(c, name='setrlimit') result(rc)
            import :: c_int, rlimit_t
            integer(c_int), value :: resource
            type(rlimit_t), intent(in) :: rlim
            integer(c_int) :: rc
         end function c_setrlimit
      end interface
      type(rlimit_t) :: lim
      integer(c_int), parameter :: rlimit_as = 9_c_int
      integer(c_int) :: rc
      if (.not. host_is_linux()) return
      lim%rlim_cur = old_cur
      lim%rlim_max = old_max
      rc = c_setrlimit(rlimit_as, lim)
      if (rc /= 0) return
   end subroutine restore_address_cap

   !> Decode (g0 = ()) on 1 new stack of limit_kib KiB. setrlimit does not
   !> shrink a mapping that is already larger. The soft limit is restored
   !> before the return. Linux RLIMIT_STACK is 3.
   subroutine decode_empty_at(schema, limit_kib, err)
      type(capnp_dyn_schema_t), intent(in), target :: schema
      integer, intent(in) :: limit_kib
      integer, intent(out) :: err
      type, bind(c) :: rlimit_t
         integer(c_long) :: rlim_cur
         integer(c_long) :: rlim_max
      end type rlimit_t
      interface
         function c_getrlimit(resource, rlim) bind(c, name='getrlimit') result(rc)
            import :: c_int, rlimit_t
            integer(c_int), value :: resource
            type(rlimit_t), intent(out) :: rlim
            integer(c_int) :: rc
         end function c_getrlimit
         function c_setrlimit(resource, rlim) bind(c, name='setrlimit') result(rc)
            import :: c_int, rlimit_t
            integer(c_int), value :: resource
            type(rlimit_t), intent(in) :: rlim
            integer(c_int) :: rc
         end function c_setrlimit
         function c_call_on_stack(bytes, fn) bind(c, name='capnp_test_call_on_stack') &
            result(rc)
            import :: c_int, c_size_t, c_funptr
            integer(c_size_t), value :: bytes
            type(c_funptr), value :: fn
            integer(c_int) :: rc
         end function c_call_on_stack
      end interface
      type(rlimit_t) :: old, lim
      integer(c_int) :: rc
      integer(c_int), parameter :: rlimit_stack = 3_c_int
      err = CAPNP_OK
      rc = c_getrlimit(rlimit_stack, old)
      if (rc /= 0) then
         err = CAPNP_ERR_ARG
         return
      end if
      lim = old
      lim%rlim_cur = int(limit_kib, c_long)*1024_c_long
      ! rlim_max is unsigned. -1 is RLIM_INFINITY, and a signed compare
      ! would store that unlimited value as the soft limit.
      if (old%rlim_max >= 0_c_long .and. lim%rlim_cur > old%rlim_max) then
         err = CAPNP_ERR_ARG
         return
      end if
      rc = c_setrlimit(rlimit_stack, lim)
      if (rc /= 0) then
         err = CAPNP_ERR_ARG
         return
      end if
      rc = c_getrlimit(rlimit_stack, lim)
      if (rc /= 0 .or. lim%rlim_cur /= int(limit_kib, c_long)*1024_c_long) then
         err = CAPNP_ERR_ARG
         rc = c_setrlimit(rlimit_stack, old)
         return
      end if
      ! setrlimit does not shrink a stack mapping that is already larger
      ! than the request. The decode runs on a new mapping of that size.
      limited_err = CAPNP_ERR_ARG
      limited_schema => schema
      rc = c_call_on_stack(int(limit_kib, c_size_t)*1024_c_size_t, &
                           c_funloc(limited_decode))
      nullify (limited_schema)
      if (rc /= 0) then
         err = CAPNP_ERR_ARG
      else
         err = limited_err
      end if
      rc = c_setrlimit(rlimit_stack, old)
   end subroutine decode_empty_at

   subroutine limited_decode() bind(c)
      type(capnp_message_t), target :: msg
      if (.not. associated(limited_schema)) then
         limited_err = CAPNP_ERR_ARG
         return
      end if
      call capnp_text_decode(limited_schema, 1, '(g0 = ())', msg, limited_err)
      call capnp_message_free(msg)
   end subroutine limited_decode

   function size_of(schema, id, data_words) result(n)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer(int64), intent(in) :: id
      logical, intent(in) :: data_words
      integer :: n, i
      n = -1
      if (.not. allocated(schema%nodes)) return
      do i = 1, size(schema%nodes)
         if (node_id(schema%nodes(i)) /= id) cycle
         if (data_words) then
            n = node_struct_data_words(schema%nodes(i))
         else
            n = node_struct_pointer_count(schema%nodes(i))
         end if
         return
      end do
   end function size_of

   subroutine load_offset(schema, offset, err)
      type(capnp_dyn_schema_t), intent(out) :: schema
      integer(int64), intent(in) :: offset
      integer, intent(out) :: err
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: nodes, node
      call new_cgr(msg, nodes, 1, err)
      if (err /= CAPNP_OK) return
      call fill_node(nodes, 0, ID_ROOT, 'S', 1, 0, err)
      if (err /= CAPNP_OK) return
      node = capnp_list_get_struct(nodes, 0, err)
      if (err /= CAPNP_OK) return
      call add_u64(msg, node, 'x', offset, err)
      if (err /= CAPNP_OK) return
      call finish(msg, schema, err)
   end subroutine load_offset

   subroutine load_disc(schema, offset, err)
      type(capnp_dyn_schema_t), intent(out) :: schema
      integer(int64), intent(in) :: offset
      integer, intent(out) :: err
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: nodes, node, fields, f, typ, val
      integer :: i
      character(len=1) :: nm
      call new_cgr(msg, nodes, 1, err)
      if (err /= CAPNP_OK) return
      call fill_node(nodes, 0, ID_ROOT, 'U', 1, 0, err)
      if (err /= CAPNP_OK) return
      node = capnp_list_get_struct(nodes, 0, err)
      if (err == CAPNP_OK) call capnp_set_u16(node, 30_int64, 2_int32, err)
      if (err == CAPNP_OK) call capnp_set_u32(node, 32_int64, offset, err)
      if (err == CAPNP_OK) fields = capnp_new_composite_list(msg, 2_int64, 3, 4, err)
      if (err == CAPNP_OK) call capnp_setp(node, 3, fields, err)
      do i = 0, 1
         if (err /= CAPNP_OK) exit
         f = capnp_list_get_struct(fields, i, err)
         if (err /= CAPNP_OK) exit
         nm = achar(iachar('a') + i)
         call capnp_set_text(f, 0, nm, err)
         if (err == CAPNP_OK) call capnp_set_u16(f, 0_int64, int(i, int32), err)
         if (err == CAPNP_OK) call capnp_set_u16(f, 2_int64, int(i, int32), err, &
                                                 default=65535_int32)
         if (err == CAPNP_OK) typ = capnp_new_struct(msg, 3, 1, err)
         if (err == CAPNP_OK) call capnp_setp(f, 2, typ, err)
         if (err == CAPNP_OK) val = capnp_new_struct(msg, 2, 1, err)
         if (err == CAPNP_OK) call capnp_setp(f, 3, val, err)
      end do
      if (err /= CAPNP_OK) return
      call finish(msg, schema, err)
   end subroutine load_disc

   subroutine load_mismatch(schema, err)
      type(capnp_dyn_schema_t), intent(out) :: schema
      integer, intent(out) :: err
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: nodes, node
      call new_cgr(msg, nodes, 3, err)
      if (err /= CAPNP_OK) return
      call fill_node(nodes, 0, ID_DECOY, 'Decoy', 1, 0, err)
      if (err == CAPNP_OK) call fill_node(nodes, 1, ID_GROUP, 'Root.g', 3, 0, err)
      if (err == CAPNP_OK) call mark_group(nodes, 1, ID_DECOY, err)
      if (err == CAPNP_OK) node = capnp_list_get_struct(nodes, 1, err)
      if (err == CAPNP_OK) call add_u64(msg, node, 'x', 2_int64, err)
      if (err == CAPNP_OK) call fill_node(nodes, 2, ID_ROOT, 'Root', 1, 0, err)
      if (err == CAPNP_OK) node = capnp_list_get_struct(nodes, 2, err)
      if (err == CAPNP_OK) call add_group_field(msg, node, ID_GROUP, err)
      if (err /= CAPNP_OK) return
      call finish(msg, schema, err)
   end subroutine load_mismatch

   subroutine load_grow(schema, err)
      type(capnp_dyn_schema_t), intent(out) :: schema
      integer, intent(out) :: err
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: nodes, node
      call new_cgr(msg, nodes, 2, err)
      if (err /= CAPNP_OK) return
      call fill_node(nodes, 0, ID_GROUP, 'Root.g', 3, 0, err)
      if (err == CAPNP_OK) call mark_group(nodes, 0, ID_ROOT, err)
      if (err == CAPNP_OK) node = capnp_list_get_struct(nodes, 0, err)
      if (err == CAPNP_OK) call add_u64(msg, node, 'x', 2_int64, err)
      if (err == CAPNP_OK) call fill_node(nodes, 1, ID_ROOT, 'Root', 1, 0, err)
      if (err == CAPNP_OK) node = capnp_list_get_struct(nodes, 1, err)
      if (err == CAPNP_OK) call add_group_field(msg, node, ID_GROUP, err)
      if (err /= CAPNP_OK) return
      call finish(msg, schema, err)
   end subroutine load_grow

   subroutine load_nested(schema, err)
      type(capnp_dyn_schema_t), intent(out) :: schema
      integer, intent(out) :: err
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: nodes, node
      call new_cgr(msg, nodes, 3, err)
      if (err /= CAPNP_OK) return
      call fill_node(nodes, 0, ID_ROOT, 'Root', 1, 0, err)
      if (err == CAPNP_OK) node = capnp_list_get_struct(nodes, 0, err)
      if (err == CAPNP_OK) call add_group_field(msg, node, ID_GROUP, err)
      if (err == CAPNP_OK) call fill_node(nodes, 1, ID_GROUP, 'Root.g', 1, 0, err)
      if (err == CAPNP_OK) call mark_group(nodes, 1, ID_ROOT, err)
      if (err == CAPNP_OK) node = capnp_list_get_struct(nodes, 1, err)
      if (err == CAPNP_OK) call add_group_field(msg, node, ID_INNER, err)
      if (err == CAPNP_OK) call fill_node(nodes, 2, ID_INNER, 'Root.g.inner', 3, 0, err)
      if (err == CAPNP_OK) call mark_group(nodes, 2, ID_GROUP, err)
      if (err == CAPNP_OK) node = capnp_list_get_struct(nodes, 2, err)
      if (err == CAPNP_OK) call add_u64(msg, node, 'x', 2_int64, err)
      if (err /= CAPNP_OK) return
      call finish(msg, schema, err)
   end subroutine load_nested

   subroutine load_two(schema, err)
      type(capnp_dyn_schema_t), intent(out) :: schema
      integer, intent(out) :: err
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: nodes, node
      call new_cgr(msg, nodes, 3, err)
      if (err /= CAPNP_OK) return
      call fill_node(nodes, 0, ID_GROUP, 'Root.g', 1, 0, err)
      if (err == CAPNP_OK) call mark_group(nodes, 0, ID_ROOT, err)
      if (err == CAPNP_OK) call fill_node(nodes, 1, ID_ROOT, 'Root', 1, 0, err)
      if (err == CAPNP_OK) node = capnp_list_get_struct(nodes, 1, err)
      if (err == CAPNP_OK) call add_group_field(msg, node, ID_GROUP, err)
      if (err == CAPNP_OK) call fill_node(nodes, 2, ID_OTHER, 'Other', 1, 0, err)
      if (err == CAPNP_OK) node = capnp_list_get_struct(nodes, 2, err)
      if (err == CAPNP_OK) call add_group_field(msg, node, ID_GROUP, err)
      if (err /= CAPNP_OK) return
      call finish(msg, schema, err)
   end subroutine load_two

   !> 2 groups, each scoped to the other. Cap'n Proto 1.6.1 loads this cycle.
   !> Text decode of (g = ()) returns CAPNP_ERR_DEPTH at a group node already entered.
   subroutine load_cycle(schema, err)
      type(capnp_dyn_schema_t), intent(out) :: schema
      integer, intent(out) :: err
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: nodes, node
      call new_cgr(msg, nodes, 2, err)
      if (err /= CAPNP_OK) return
      call fill_node(nodes, 0, ID_ROOT, 'A', 1, 0, err)
      if (err == CAPNP_OK) call mark_group(nodes, 0, ID_GROUP, err)
      if (err == CAPNP_OK) node = capnp_list_get_struct(nodes, 0, err)
      if (err == CAPNP_OK) call add_group_field(msg, node, ID_GROUP, err)
      if (err == CAPNP_OK) call fill_node(nodes, 1, ID_GROUP, 'B', 1, 0, err)
      if (err == CAPNP_OK) call mark_group(nodes, 1, ID_ROOT, err)
      if (err == CAPNP_OK) node = capnp_list_get_struct(nodes, 1, err)
      if (err == CAPNP_OK) call add_group_field(msg, node, ID_ROOT, err)
      if (err /= CAPNP_OK) return
      call finish(msg, schema, err)
   end subroutine load_cycle

   !> The 2-group cycle plus unrelated structs. Encode and text assignment
   !> return a depth error at the repeated group.
   subroutine load_cycle_pad(schema, nfill, err)
      type(capnp_dyn_schema_t), intent(out) :: schema
      integer, intent(in) :: nfill
      integer, intent(out) :: err
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: nodes, node
      integer :: i
      call new_cgr(msg, nodes, nfill + 2, err)
      if (err /= CAPNP_OK) return
      call fill_node(nodes, 0, ID_ROOT, 'A', 1, 0, err)
      if (err == CAPNP_OK) call mark_group(nodes, 0, ID_GROUP, err)
      if (err == CAPNP_OK) node = capnp_list_get_struct(nodes, 0, err)
      if (err == CAPNP_OK) call add_group_field(msg, node, ID_GROUP, err)
      if (err == CAPNP_OK) call fill_node(nodes, 1, ID_GROUP, 'B', 1, 0, err)
      if (err == CAPNP_OK) call mark_group(nodes, 1, ID_ROOT, err)
      if (err == CAPNP_OK) node = capnp_list_get_struct(nodes, 1, err)
      if (err == CAPNP_OK) call add_group_field(msg, node, ID_ROOT, err)
      do i = 0, nfill - 1
         if (err /= CAPNP_OK) exit
         call fill_node(nodes, i + 2, 10000_int64 + int(i, int64), 'F', 1, 0, err)
      end do
      if (err /= CAPNP_OK) return
      call finish(msg, schema, err)
   end subroutine load_cycle_pad

   subroutine load_self(schema, err)
      type(capnp_dyn_schema_t), intent(out) :: schema
      integer, intent(out) :: err
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: nodes, node
      call new_cgr(msg, nodes, 1, err)
      if (err /= CAPNP_OK) return
      call fill_node(nodes, 0, ID_ROOT, 'Self', 1, 0, err)
      if (err == CAPNP_OK) call mark_group(nodes, 0, ID_ROOT, err)
      if (err == CAPNP_OK) node = capnp_list_get_struct(nodes, 0, err)
      if (err == CAPNP_OK) call add_group_field(msg, node, ID_ROOT, err)
      if (err /= CAPNP_OK) return
      call finish(msg, schema, err)
   end subroutine load_self

   subroutine load_nested_ptr(schema, err)
      type(capnp_dyn_schema_t), intent(out) :: schema
      integer, intent(out) :: err
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: nodes, node
      call new_cgr(msg, nodes, 3, err)
      if (err /= CAPNP_OK) return
      call fill_node(nodes, 0, ID_ROOT, 'Root', 0, 0, err)
      if (err == CAPNP_OK) node = capnp_list_get_struct(nodes, 0, err)
      if (err == CAPNP_OK) call add_group_field(msg, node, ID_GROUP, err)
      if (err == CAPNP_OK) call fill_node(nodes, 1, ID_GROUP, 'Root.g', 0, 0, err)
      if (err == CAPNP_OK) call mark_group(nodes, 1, ID_ROOT, err)
      if (err == CAPNP_OK) node = capnp_list_get_struct(nodes, 1, err)
      if (err == CAPNP_OK) call add_group_field(msg, node, ID_INNER, err)
      if (err == CAPNP_OK) call fill_node(nodes, 2, ID_INNER, 'Root.g.inner', 0, 1, err)
      if (err == CAPNP_OK) call mark_group(nodes, 2, ID_GROUP, err)
      if (err == CAPNP_OK) node = capnp_list_get_struct(nodes, 2, err)
      if (err == CAPNP_OK) call add_text(msg, node, err)
      if (err /= CAPNP_OK) return
      call finish(msg, schema, err)
   end subroutine load_nested_ptr

   subroutine new_cgr(msg, nodes, n, err)
      type(capnp_message_t), intent(inout), target :: msg
      type(capnp_ptr_t), intent(out) :: nodes
      integer, intent(in) :: n
      integer, intent(out) :: err
      type(capnp_ptr_t) :: root
      call capnp_message_init_builder(msg, err)
      if (err /= CAPNP_OK) return
      root = capnp_new_struct(msg, 0, 4, err)
      if (err == CAPNP_OK) call capnp_set_root(msg, root, err)
      if (err == CAPNP_OK) nodes = capnp_new_composite_list(msg, int(n, int64), 6, 6, err)
      if (err == CAPNP_OK) call capnp_setp(root, 0, nodes, err)
   end subroutine new_cgr

   subroutine fill_node(nodes, i, id, name, words, ptrs, err)
      type(capnp_ptr_t), intent(in) :: nodes
      integer, intent(in) :: i, words, ptrs
      integer(int64), intent(in) :: id
      character(len=*), intent(in) :: name
      integer, intent(out) :: err
      type(capnp_ptr_t) :: node
      node = capnp_list_get_struct(nodes, i, err)
      if (err /= CAPNP_OK) return
      call capnp_set_i64(node, 0_int64, id, err)
      if (err == CAPNP_OK) call capnp_set_text(node, 0, name, err)
      if (err == CAPNP_OK) call capnp_set_u16(node, 12_int64, int(NODE_STRUCT, int32), err)
      if (err == CAPNP_OK) call capnp_set_u16(node, 14_int64, int(words, int32), err)
      if (err == CAPNP_OK) call capnp_set_u16(node, 24_int64, int(ptrs, int32), err)
   end subroutine fill_node

   subroutine mark_group(nodes, i, scope, err)
      type(capnp_ptr_t), intent(in) :: nodes
      integer, intent(in) :: i
      integer(int64), intent(in) :: scope
      integer, intent(out) :: err
      type(capnp_ptr_t) :: node
      node = capnp_list_get_struct(nodes, i, err)
      if (err /= CAPNP_OK) return
      call capnp_set_i64(node, 16_int64, scope, err)
      if (err == CAPNP_OK) call capnp_set_bool(node, 224_int64, .true., err)
   end subroutine mark_group

   subroutine add_group_field(msg, node, gid, err)
      type(capnp_message_t), intent(inout), target :: msg
      type(capnp_ptr_t), intent(in) :: node
      integer(int64), intent(in) :: gid
      integer, intent(out) :: err
      type(capnp_ptr_t) :: fields, f
      fields = capnp_new_composite_list(msg, 1_int64, 3, 4, err)
      if (err == CAPNP_OK) call capnp_setp(node, 3, fields, err)
      if (err /= CAPNP_OK) return
      f = capnp_list_get_struct(fields, 0, err)
      if (err /= CAPNP_OK) return
      call capnp_set_text(f, 0, 'g', err)
      if (err == CAPNP_OK) call capnp_set_u16(f, 8_int64, int(FIELD_GROUP, int32), err)
      if (err == CAPNP_OK) call capnp_set_i64(f, 16_int64, gid, err)
   end subroutine add_group_field

   subroutine add_u64(msg, node, name, offset, err)
      type(capnp_message_t), intent(inout), target :: msg
      type(capnp_ptr_t), intent(in) :: node
      character(len=*), intent(in) :: name
      integer(int64), intent(in) :: offset
      integer, intent(out) :: err
      type(capnp_ptr_t) :: fields, f, typ, val
      fields = capnp_new_composite_list(msg, 1_int64, 3, 4, err)
      if (err == CAPNP_OK) call capnp_setp(node, 3, fields, err)
      if (err /= CAPNP_OK) return
      f = capnp_list_get_struct(fields, 0, err)
      if (err /= CAPNP_OK) return
      call capnp_set_text(f, 0, name, err)
      if (err == CAPNP_OK) call capnp_set_u32(f, 4_int64, offset, err)
      if (err == CAPNP_OK) typ = capnp_new_struct(msg, 3, 1, err)
      if (err == CAPNP_OK) call capnp_set_u16(typ, 0_int64, int(TYPE_UINT64, int32), err)
      if (err == CAPNP_OK) call capnp_setp(f, 2, typ, err)
      if (err == CAPNP_OK) val = capnp_new_struct(msg, 2, 1, err)
      if (err == CAPNP_OK) call capnp_set_u16(val, 0_int64, int(TYPE_UINT64, int32), err)
      if (err == CAPNP_OK) call capnp_setp(f, 3, val, err)
   end subroutine add_u64

   subroutine add_text(msg, node, err)
      type(capnp_message_t), intent(inout), target :: msg
      type(capnp_ptr_t), intent(in) :: node
      integer, intent(out) :: err
      type(capnp_ptr_t) :: fields, f, typ, val
      fields = capnp_new_composite_list(msg, 1_int64, 3, 4, err)
      if (err == CAPNP_OK) call capnp_setp(node, 3, fields, err)
      if (err /= CAPNP_OK) return
      f = capnp_list_get_struct(fields, 0, err)
      if (err /= CAPNP_OK) return
      call capnp_set_text(f, 0, 't', err)
      if (err == CAPNP_OK) typ = capnp_new_struct(msg, 3, 1, err)
      if (err == CAPNP_OK) call capnp_set_u16(typ, 0_int64, int(TYPE_TEXT, int32), err)
      if (err == CAPNP_OK) call capnp_setp(f, 2, typ, err)
      if (err == CAPNP_OK) val = capnp_new_struct(msg, 2, 1, err)
      if (err == CAPNP_OK) call capnp_set_u16(val, 0_int64, int(TYPE_TEXT, int32), err)
      if (err == CAPNP_OK) call capnp_setp(f, 3, val, err)
   end subroutine add_text

   !> n inline groups under one struct. Field names are g0, g1, and so on.
   !> Cap'n Proto 1.4.0 prints the same names. The innermost group holds v.
   subroutine load_group_chain(schema, n, err)
      type(capnp_dyn_schema_t), intent(out) :: schema
      integer, intent(in) :: n
      integer, intent(out) :: err
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: nodes, node
      integer :: i
      integer(int64) :: id, parent
      character(len=:), allocatable :: nm
      call new_cgr(msg, nodes, n + 1, err)
      if (err /= CAPNP_OK) return
      call fill_node(nodes, 0, ID_ROOT, 'Deep', 0, 0, err)
      if (err == CAPNP_OK) node = capnp_list_get_struct(nodes, 0, err)
      if (err == CAPNP_OK) call group_name(0, nm)
      if (err == CAPNP_OK) call add_named_group(msg, node, nm, ID_ROOT + 1_int64, err)
      do i = 1, n - 1
         if (err /= CAPNP_OK) exit
         id = ID_ROOT + int(i, int64)
         parent = ID_ROOT + int(i - 1, int64)
         call fill_node(nodes, i, id, 'G', 0, 0, err)
         if (err == CAPNP_OK) call mark_group(nodes, i, parent, err)
         if (err == CAPNP_OK) node = capnp_list_get_struct(nodes, i, err)
         if (err == CAPNP_OK) call group_name(i, nm)
         if (err == CAPNP_OK) call add_named_group(msg, node, nm, id + 1_int64, err)
      end do
      if (err == CAPNP_OK) call fill_node(nodes, n, ID_ROOT + int(n, int64), 'G', 1, 0, err)
      if (err == CAPNP_OK) call mark_group(nodes, n, ID_ROOT + int(n - 1, int64), err)
      if (err == CAPNP_OK) node = capnp_list_get_struct(nodes, n, err)
      if (err == CAPNP_OK) call add_u32(msg, node, err)
      if (err /= CAPNP_OK) return
      call finish(msg, schema, err)
   end subroutine load_group_chain

   subroutine group_name(i, name)
      integer, intent(in) :: i
      character(len=:), allocatable, intent(out) :: name
      character(len=16) :: buf
      write (buf, '(i0)') i
      name = 'g'//trim(buf)
   end subroutine group_name

   subroutine add_named_group(msg, node, name, gid, err)
      type(capnp_message_t), intent(inout), target :: msg
      type(capnp_ptr_t), intent(in) :: node
      character(len=*), intent(in) :: name
      integer(int64), intent(in) :: gid
      integer, intent(out) :: err
      type(capnp_ptr_t) :: fields, f
      fields = capnp_new_composite_list(msg, 1_int64, 3, 4, err)
      if (err == CAPNP_OK) call capnp_setp(node, 3, fields, err)
      if (err /= CAPNP_OK) return
      f = capnp_list_get_struct(fields, 0, err)
      if (err /= CAPNP_OK) return
      call capnp_set_text(f, 0, name, err)
      if (err == CAPNP_OK) call capnp_set_u16(f, 8_int64, int(FIELD_GROUP, int32), err)
      if (err == CAPNP_OK) call capnp_set_i64(f, 16_int64, gid, err)
   end subroutine add_named_group

   subroutine add_u32(msg, node, err)
      type(capnp_message_t), intent(inout), target :: msg
      type(capnp_ptr_t), intent(in) :: node
      integer, intent(out) :: err
      type(capnp_ptr_t) :: fields, f, typ, val
      fields = capnp_new_composite_list(msg, 1_int64, 3, 4, err)
      if (err == CAPNP_OK) call capnp_setp(node, 3, fields, err)
      if (err /= CAPNP_OK) return
      f = capnp_list_get_struct(fields, 0, err)
      if (err /= CAPNP_OK) return
      call capnp_set_text(f, 0, 'v', err)
      if (err == CAPNP_OK) typ = capnp_new_struct(msg, 3, 1, err)
      if (err == CAPNP_OK) call capnp_set_u16(typ, 0_int64, int(TYPE_UINT32, int32), err)
      if (err == CAPNP_OK) call capnp_setp(f, 2, typ, err)
      if (err == CAPNP_OK) val = capnp_new_struct(msg, 2, 1, err)
      if (err == CAPNP_OK) call capnp_set_u16(val, 0_int64, int(TYPE_UINT32, int32), err)
      if (err == CAPNP_OK) call capnp_setp(f, 3, val, err)
   end subroutine add_u32

   subroutine finish(msg, schema, err)
      type(capnp_message_t), intent(inout) :: msg
      type(capnp_dyn_schema_t), intent(out) :: schema
      integer, intent(out) :: err
      integer(int8), allocatable :: bytes(:)
      call capnp_serialize_bytes(msg, bytes, err)
      call capnp_message_free(msg)
      if (err /= CAPNP_OK) return
      call capnp_dyn_load(schema, bytes, err)
   end subroutine finish

end module test_parity161

!> test-drive entry point for capnp-fortran unit suites.
program tester
   use, intrinsic :: iso_fortran_env, only: error_unit
   use, intrinsic :: iso_c_binding, only: c_int
   use testdrive, only: run_testsuite, testsuite_type, &
        select_suite, run_selected, get_argument, unittest_type, &
        error_type, collect_interface
   use test_wire, only: collect_wire, release_wire_tmp
   use test_addressbook, only: collect_addressbook
   use test_canonical, only: collect_canonical
   use test_codecs, only: collect_codecs, release_codecs_tmp
   use test_dynamic, only: collect_dynamic
   use test_annotated, only: collect_annotated
   use test_generated, only: collect_generated
   use test_generic, only: collect_generic
   use test_holder, only: collect_holder
   use test_interop, only: collect_interop
   use test_kitchen, only: collect_kitchen
   use test_parity, only: collect_parity
   use test_rpc, only: collect_rpc
   use test_rpc_handoff, only: collect_rpc_handoff
   use test_rpc_typed, only: collect_rpc_typed
   use test_stream, only: collect_stream
   use test_codegen_parity, only: collect_codegen_parity
   use test_idents, only: collect_idents
   use test_codegen, only: collect_codegen, release_codegen_tmp
   use test_rpc_lifetime, only: collect_rpc_lifetime
   use test_rpc_callback, only: collect_rpc_callback
   use test_net, only: collect_net
   use test_rpc_peer, only: collect_rpc_peer
   use rpc_servers, only: free_minted_adders
   use test_regress, only: collect_regress, release_regress_tmp
   use test_edges, only: collect_edges, release_edges_tmp
   use test_limits, only: collect_limits, release_limits_tmp
   use test_schema_validate, only: collect_schema_validate
   use test_membrane_redirect, only: collect_membrane_redirect
   use test_upgrade, only: collect_upgrade
   use test_depth, only: collect_depth
   use test_parity161, only: collect_parity161
   use test_fastpath, only: collect_fastpath
   use test_list_view, only: collect_list_view
   use test_struct_cursor, only: collect_struct_cursor
   use test_reflect, only: collect_reflect
   use test_wire_parity, only: collect_wire_parity
   use cli_path, only: publish_cli_paths
   implicit none
   integer :: stat, is, stack_rc
   character(len=:), allocatable :: suite_name, test_name
   type(testsuite_type), allocatable :: testsuites(:)
   character(len=*), parameter :: fmt = '("#", *(1x, a))'

   interface
      function capnp_raise_stack_limit() bind(c, name="capnp_raise_stack_limit") result(rc)
         import :: c_int
         integer(c_int) :: rc
      end function capnp_raise_stack_limit
   end interface

   ! LFortran's recursive JSON encode overflows the default 8192 KiB stack
   ! at depth 1600. Raising the soft limit to the hard limit lets that
   ! encode finish. A failure to raise it is not itself a test failure.
   stack_rc = capnp_raise_stack_limit()
   if (stack_rc < 0) stack_rc = 0

   call publish_cli_paths()
   stat = 0
   ! Each name is allocated in the element that owns it. A constructor
   ! of new_testsuite() leaks those strings on this compiler.
   allocate (testsuites(36))
   testsuites(1)%name = "wire"
   testsuites(1)%collect => collect_wire
   testsuites(2)%name = "addressbook"
   testsuites(2)%collect => collect_addressbook
   testsuites(3)%name = "canonical"
   testsuites(3)%collect => collect_canonical
   testsuites(4)%name = "dynamic"
   testsuites(4)%collect => collect_dynamic
   testsuites(5)%name = "annotated"
   testsuites(5)%collect => collect_annotated
   testsuites(6)%name = "generated"
   testsuites(6)%collect => collect_generated
   testsuites(7)%name = "generic"
   testsuites(7)%collect => collect_generic
   testsuites(8)%name = "holder"
   testsuites(8)%collect => collect_holder
   testsuites(9)%name = "interop"
   testsuites(9)%collect => collect_interop
   testsuites(10)%name = "kitchen"
   testsuites(10)%collect => collect_kitchen
   testsuites(11)%name = "parity"
   testsuites(11)%collect => collect_parity
   testsuites(12)%name = "rpc"
   testsuites(12)%collect => collect_rpc
   testsuites(13)%name = "rpc_handoff"
   testsuites(13)%collect => collect_rpc_handoff
   testsuites(14)%name = "rpc_typed"
   testsuites(14)%collect => collect_rpc_typed
   testsuites(15)%name = "stream"
   testsuites(15)%collect => collect_stream
   testsuites(16)%name = "codegen_parity"
   testsuites(16)%collect => collect_codegen_parity
   testsuites(17)%name = "idents"
   testsuites(17)%collect => collect_idents
   testsuites(18)%name = "codegen"
   testsuites(18)%collect => collect_codegen
   testsuites(19)%name = "rpc_lifetime"
   testsuites(19)%collect => collect_rpc_lifetime
   testsuites(20)%name = "net"
   testsuites(20)%collect => collect_net
   testsuites(21)%name = "rpc_peer"
   testsuites(21)%collect => collect_rpc_peer
   testsuites(22)%name = "codecs"
   testsuites(22)%collect => collect_codecs
   testsuites(23)%name = "regress"
   testsuites(23)%collect => collect_regress
   testsuites(24)%name = "edges"
   testsuites(24)%collect => collect_edges
   testsuites(25)%name = "limits"
   testsuites(25)%collect => collect_limits
   testsuites(26)%name = "schema_validate"
   testsuites(26)%collect => collect_schema_validate
   testsuites(27)%name = "membrane_redirect"
   testsuites(27)%collect => collect_membrane_redirect
   testsuites(28)%name = "rpc_callback"
   testsuites(28)%collect => collect_rpc_callback
   testsuites(29)%name = "upgrade"
   testsuites(29)%collect => collect_upgrade
   testsuites(30)%name = "depth"
   testsuites(30)%collect => collect_depth
   testsuites(31)%name = "parity161"
   testsuites(31)%collect => collect_parity161
   testsuites(32)%name = "fastpath"
   testsuites(32)%collect => collect_fastpath
   testsuites(33)%name = "list_view"
   testsuites(33)%collect => collect_list_view
   testsuites(34)%name = "struct_cursor"
   testsuites(34)%collect => collect_struct_cursor
   testsuites(35)%name = "reflect"
   testsuites(35)%collect => collect_reflect
   testsuites(36)%name = "wire_parity"
   testsuites(36)%collect => collect_wire_parity

   call get_argument(1, suite_name)
   call get_argument(2, test_name)

   if (allocated(suite_name)) then
      is = select_suite(testsuites, suite_name)
      if (is > 0 .and. is <= size(testsuites)) then
         if (allocated(test_name)) then
            write (error_unit, fmt) "Suite:", testsuites(is)%name
            if (suite_is_rpc(testsuites(is)%name)) then
               call run_rpc_deadline(testsuites(is)%collect, error_unit, stat, &
                                     test_name)
            else
               call run_selected(testsuites(is)%collect, test_name, error_unit, stat)
            end if
            if (stat < 0) then
               call release_temps()
               call release_runner()
               error stop 1
            end if
         else
            write (error_unit, fmt) "Testing:", testsuites(is)%name
            if (suite_is_rpc(testsuites(is)%name)) then
               call run_rpc_deadline(testsuites(is)%collect, error_unit, stat)
            else
               call run_testsuite(testsuites(is)%collect, error_unit, stat)
            end if
         end if
      else
         write (error_unit, fmt) "Available testsuites"
         do is = 1, size(testsuites)
            write (error_unit, fmt) "-", testsuites(is)%name
         end do
         call release_temps()
         call release_runner()
         error stop 1
      end if
   else
      do is = 1, size(testsuites)
         write (error_unit, fmt) "Testing:", testsuites(is)%name
         if (suite_is_rpc(testsuites(is)%name)) then
            call run_rpc_deadline(testsuites(is)%collect, error_unit, stat)
         else
            call run_testsuite(testsuites(is)%collect, error_unit, stat)
         end if
      end do
   end if

   call release_temps()
   if (stat > 0) then
      write (error_unit, '(i0, 1x, a)') stat, "test(s) failed!"
      call release_runner()
      error stop 1
   end if
   call release_runner()
   call free_minted_adders()
contains
   subroutine release_runner()
      if (allocated(testsuites)) deallocate (testsuites)
      if (allocated(suite_name)) deallocate (suite_name)
      if (allocated(test_name)) deallocate (test_name)
   end subroutine release_runner

   subroutine release_temps()
      call release_codecs_tmp()
      call release_regress_tmp()
      call release_edges_tmp()
      call release_limits_tmp()
      call release_wire_tmp()
      call release_codegen_tmp()
   end subroutine release_temps

   !> True for the RPC suites. Each of their tests runs under a deadline.
   pure function suite_is_rpc(name) result(yes)
      character(len=*), intent(in) :: name
      logical :: yes
      yes = len(name) >= 3
      if (yes) yes = name(1:3) == "rpc"
   end function suite_is_rpc

   !> Run one RPC suite. Each test has 180 seconds. When the timer fires
   !> the process ends, so a hang is a failed run. test-drive marks a
   !> skipped test with status 77.
   subroutine run_rpc_deadline(collect, unit, stat, only_name)
      procedure(collect_interface) :: collect
      integer, intent(in) :: unit
      integer, intent(inout) :: stat
      character(len=*), intent(in), optional :: only_name
      type(unittest_type), allocatable :: tests(:)
      type(error_type), allocatable :: error
      integer :: it, matched
      integer(c_int) :: previous
      integer(c_int), parameter :: deadline_s = 180_c_int
      integer, parameter :: skipped_stat = 77
      interface
         function c_alarm(seconds) bind(c, name="alarm") result(previous)
            import :: c_int
            integer(c_int), value :: seconds
            integer(c_int) :: previous
         end function c_alarm
      end interface

      call collect(tests)
      matched = 0
      do it = 1, size(tests)
         if (present(only_name)) then
            if (tests(it)%name /= only_name) cycle
         end if
         matched = matched + 1
         write (unit, "(1x, 2a)") "Starting ", tests(it)%name
         previous = c_alarm(deadline_s)
         call tests(it)%test(error)
         previous = c_alarm(0_c_int)
         if (allocated(error)) then
            if (error%stat == skipped_stat) then
               write (unit, "(a)") "       ... "//tests(it)%name//" [SKIPPED]"
            else
               stat = stat + 1
               write (unit, "(a)") "       ... "//tests(it)%name//" [FAILED]"
               if (allocated(error%message)) then
                  write (unit, "(a)") "  Message: "//error%message
               end if
            end if
            ! The finalizer escalates a nonzero stat. The failure is
            ! already recorded, so clear it before the object dies.
            error%stat = 0
            deallocate (error)
         else
            write (unit, "(a)") "       ... "//tests(it)%name//" [PASSED]"
         end if
         if (present(only_name)) exit
      end do
      if (present(only_name) .and. matched == 0) then
         write (unit, "(1x, a)") "Available tests:"
         do it = 1, size(tests)
            write (unit, "(1x, 2a)") "- ", tests(it)%name
         end do
         stat = -huge(stat)
      end if
   end subroutine run_rpc_deadline
end program tester

!> Wire-level reads checked against Cap'n Proto C++ 1.6.1.
!> Every expectation below is the output of a Cap'n Proto C++ 1.6.1
!> release build: `FlatArrayMessageReader`, then `kj::str` and
!> `TextCodec` with pretty print for text, and `JsonCodec` for JSON.
!> test/fixtures/anyptr.cgr.bin is `capnp compile -o-` of
!> test/fixtures/anyptr.capnp with the 1.6.1 binary.
module test_wire_parity
   use testdrive, only: unittest_type, error_type, check, test_failed
   use, intrinsic :: iso_fortran_env, only: int8, int64
   use capnp
   use capnp_dynamic
   use capnp_text
   use capnp_json
   implicit none
   private
   public :: collect_wire_parity

   character(len=*), parameter :: any_set = '(v = 0, any = <opaque pointer>, u = (n = void))'
   character(len=*), parameter :: union_set = '(v = 0, u = (a = <opaque pointer>))'
   character(len=*), parameter :: union_pretty = '( v = 0,'//achar(10)// &
                                                 '  u = (a = <opaque pointer>) )'

contains

   subroutine collect_wire_parity(testsuite)
      type(unittest_type), allocatable, intent(out) :: testsuite(:)
      allocate (testsuite(5))
      testsuite(1)%name = "text-anypointer-161"
      testsuite(1)%test => run_text_anypointer
      testsuite(2)%name = "canon-root-kind-161"
      testsuite(2)%test => run_canon_root_kind
      testsuite(3)%name = "is-canonical-segments-161"
      testsuite(3)%test => run_is_canonical_segments
      testsuite(4)%name = "root-struct-budget"
      testsuite(4)%test => run_root_struct_budget
      testsuite(5)%name = "hasp-checked-error"
      testsuite(5)%test => run_hasp_checked_error
   end subroutine collect_wire_parity

   subroutine check_(error, cond, name)
      type(error_type), allocatable, intent(inout) :: error
      logical, intent(in) :: cond
      character(len=*), intent(in) :: name
      if (allocated(error)) return
      call check(error, cond, name)
   end subroutine check_

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function unhex(h) result(b)
      character(len=*), intent(in) :: h
      integer(int8), allocatable :: b(:)
      integer :: i, v
      allocate (b(len(h)/2))
      do i = 1, size(b)
         v = 16*digit(h(2*i - 1:2*i - 1)) + digit(h(2*i:2*i))
         b(i) = int(v - merge(256, 0, v > 127), int8)
      end do
   contains
      ! Convert to SIMPLE once gfortran, flang and LFortran support it.
      pure integer function digit(c)
         character(len=1), intent(in) :: c
         digit = index('0123456789abcdef', c) - 1
      end function digit
   end function unhex

   subroutine load_anyptr(error, schema, idx)
      type(error_type), allocatable, intent(inout) :: error
      type(capnp_dyn_schema_t), intent(inout) :: schema
      integer, intent(out) :: idx
      integer(int8), allocatable :: bytes(:)
      integer :: err
      idx = 0
      call capnp_read_file('test/fixtures/anyptr.cgr.bin', bytes, err)
      call check_(error, err == CAPNP_OK, 'read anyptr.cgr.bin')
      if (allocated(error)) return
      call capnp_dyn_load(schema, bytes, err)
      call check_(error, err == CAPNP_OK, 'load anyptr schema')
      if (allocated(error)) return
      idx = capnp_dyn_find(schema, 'Ap', err)
      call check_(error, err == CAPNP_OK .and. idx > 0, 'find Ap')
   end subroutine load_anyptr

   !> Short and pretty text of one message. `ok` false means 1.6.1 throws.
   subroutine text_case(error, schema, idx, label, hex, ok, short, pretty)
      type(error_type), allocatable, intent(inout) :: error
      type(capnp_dyn_schema_t), intent(inout) :: schema
      integer, intent(in) :: idx
      character(len=*), intent(in) :: label, hex, short, pretty
      logical, intent(in) :: ok
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root
      character(len=:), allocatable :: text
      integer :: err, k
      logical :: as_pretty
      if (allocated(error)) return
      do k = 1, 2
         as_pretty = k == 2
         call capnp_deserialize_bytes(unhex(hex), msg, err)
         call check_(error, err == CAPNP_OK, label//': frame')
         if (allocated(error)) return
         root = capnp_root(msg, err)
         call check_(error, err == CAPNP_OK, label//': root')
         if (allocated(error)) return
         call capnp_text_encode(schema, idx, root, text, err, pretty=as_pretty)
         if (ok) then
            call check_(error, err == CAPNP_OK, label//': encode')
            if (allocated(error)) exit
            if (as_pretty) then
               call check_(error, text == pretty, label//': pretty text')
            else
               call check_(error, text == short, label//': short text')
            end if
         else
            call check_(error, err /= CAPNP_OK, label//': 1.6.1 rejects')
         end if
         call capnp_message_free(msg)
         if (allocated(error)) return
      end do
      call capnp_message_free(msg)
   end subroutine text_case

   !> stringify.c++ prints an AnyPointer as `<opaque pointer>`. `has()`
   !> follows only a far pad, so an out-of-bounds target still prints.
   subroutine run_text_anypointer(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_dyn_schema_t) :: schema
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root
      character(len=:), allocatable :: text
      integer :: idx, err
      call load_anyptr(error, schema, idx)
      if (allocated(error)) return
      call text_case(error, schema, idx, 'null', &
                     '0000000004000000000000000100020000000000000000000000000000000000'// &
                     '0000000000000000', .true., '(v = 0, u = (n = void))', '(v = 0, u = (n = void))')
      call text_case(error, schema, idx, 'struct', &
                     '0000000005000000000000000100020000000000000000000400000001000000'// &
                     '00000000000000000700000000000000', .true., any_set, any_set)
      call text_case(error, schema, idx, 'list', &
                     '000000000500000000000000010002000500000000000000050000001a000000'// &
                     '00000000000000000102030000000000', .true., &
                     '(v = 5, any = <opaque pointer>, u = (n = void))', &
                     '(v = 5, any = <opaque pointer>, u = (n = void))')
      call text_case(error, schema, idx, 'oob-list', &
                     '000000000400000000000000010002000000000000000000910100002a000000'// &
                     '0000000000000000', .true., any_set, any_set)
      call text_case(error, schema, idx, 'far-seg', &
                     '0000000004000000000000000100020000000000000000000200000005000000'// &
                     '0000000000000000', .false., '', '')
      call text_case(error, schema, idx, 'unknown', &
                     '0000000004000000000000000100020000000000000000000700000000000000'// &
                     '0000000000000000', .false., '', '')
      call text_case(error, schema, idx, 'far-far', &
                     '0000000005000000000000000100020000000000000000002200000000000000'// &
                     '00000000000000000200000000000000', .false., '', '')
      call text_case(error, schema, idx, 'union-null', &
                     '0000000004000000000000000100020000000000010000000000000000000000'// &
                     '0000000000000000', .true., union_set, union_pretty)
      call text_case(error, schema, idx, 'union-oob', &
                     '0000000004000000000000000100020000000000010000000000000000000000'// &
                     '9001000001000000', .true., union_set, union_pretty)
      call text_case(error, schema, idx, 'union-far-pad-oob', &
                     '0000000004000000000000000100020000000000010000000000000000000000'// &
                     '421f000000000000', .true., union_set, union_pretty)
      call text_case(error, schema, idx, 'cap', &
                     '0000000004000000000000000100020000000000000000000300000000000000'// &
                     '0000000000000000', .true., any_set, any_set)
      call text_case(error, schema, idx, 'far-zero-pad', &
                     '0000000005000000000000000100020000000000000000002200000000000000'// &
                     '00000000000000000000000000000000', .true., any_set, any_set)
      call text_case(error, schema, idx, 'far-pad-oob', &
                     '000000000400000000000000010002000000000000000000421f000000000000'// &
                     '0000000000000000', .false., '', '')
      call text_case(error, schema, idx, 'dfar', &
                     '0000000006000000000000000100020000000000000000002600000000000000'// &
                     '000000000000000092010000000000000000000001000000', .true., any_set, any_set)
      call text_case(error, schema, idx, 'dfar-bad-tag', &
                     '0000000006000000000000000100020000000000000000002600000000000000'// &
                     '000000000000000000000000010000000000000001000000', .false., '', '')
      call text_case(error, schema, idx, 'far-oob-struct', &
                     '0000000005000000000000000100020000000000000000002200000000000000'// &
                     '00000000000000009001000001000000', .true., any_set, any_set)
      if (.not. allocated(error)) then
         ! json.c++ has no AnyPointer encoding: a set field always fails,
         ! even when its target is out of bounds.
         call capnp_deserialize_bytes(unhex('000000000400000000000000010002000000000000000000'// &
                                            '910100002a0000000000000000000000'), msg, err)
         root = capnp_root(msg, err)
         call check_(error, err == CAPNP_OK, 'json: root')
         if (.not. allocated(error)) then
            call capnp_json_encode(schema, idx, root, text, err)
            call check_(error, err /= CAPNP_OK, 'json: AnyPointer rejected')
         end if
         call capnp_message_free(msg)
      end if
      call capnp_dyn_free(schema)
   end subroutine run_text_anypointer

   !> Canonical bytes of one framed message. An empty `want` means 1.6.1
   !> throws; capnp-fortran then returns `want_err`.
   subroutine canon_case(error, label, hex, want, want_err)
      type(error_type), allocatable, intent(inout) :: error
      character(len=*), intent(in) :: label, hex, want
      integer, intent(in) :: want_err
      type(capnp_message_t), target :: msg
      integer(int8), allocatable :: bytes(:)
      integer :: err
      if (allocated(error)) return
      call capnp_deserialize_bytes(unhex(hex), msg, err)
      call check_(error, err == CAPNP_OK, label//': frame')
      if (allocated(error)) return
      call capnp_canonicalize(msg, bytes, err)
      if (len(want) == 0) then
         call check_(error, err == want_err, label//': error code')
      else
         call check_(error, err == CAPNP_OK, label//': canonicalize')
         if (.not. allocated(error)) then
            call check_(error, size(bytes) == len(want)/2, label//': length')
         end if
         if (.not. allocated(error)) then
            call check_(error, all(bytes == unhex(want)), label//': bytes')
         end if
      end if
      call capnp_message_free(msg)
   end subroutine canon_case

   !> `AnyStruct::canonicalize` reads the root with readStructPointer, which
   !> throws "Message contains non-struct pointer where struct pointer was
   !> expected" for a list or capability root, also behind a far pointer.
   subroutine run_canon_root_kind(error)
      type(error_type), allocatable, intent(out) :: error
      call canon_case(error, 'list of bits', &
                      '000000000200000001000000290000001f00000000000000', '', CAPNP_ERR_KIND)
      call canon_case(error, 'list of bytes', &
                      '0000000003000000010000001400000001000000000000000200000000000000', '', &
                      CAPNP_ERR_KIND)
      call canon_case(error, 'double-far list', &
                      '0200000001000000020000000200000006000000010000000200000002000000'// &
                      '010000001400000001000000000000000200000000000000', '', CAPNP_ERR_KIND)
      call canon_case(error, 'out-of-bounds list', '0000000001000000910100002a000000', '', &
                      CAPNP_ERR_KIND)
      call canon_case(error, 'capability', '00000000010000000300000000000000', '', CAPNP_ERR_KIND)
      call canon_case(error, 'struct', '000000000200000000000000010000000900000000000000', &
                      '00000000010000000900000000000000', CAPNP_OK)
      call canon_case(error, 'far struct', &
                      '00000000030000000a0000000000000000000000010000000900000000000000', &
                      '00000000010000000900000000000000', CAPNP_OK)
      call canon_case(error, 'null', '00000000010000000000000000000000', 'fcffffff00000000', CAPNP_OK)
   end subroutine run_canon_root_kind

   !> `MessageReader::isCanonical` of one framed message. A nonzero
   !> `want_err` means 1.6.1 throws.
   subroutine is_canon_case(error, label, hex, want, want_err)
      type(error_type), allocatable, intent(inout) :: error
      character(len=*), intent(in) :: label, hex
      logical, intent(in) :: want
      integer, intent(in) :: want_err
      type(capnp_message_t), target :: msg
      logical :: got
      integer :: err
      if (allocated(error)) return
      call capnp_deserialize_bytes(unhex(hex), msg, err)
      call check_(error, err == CAPNP_OK, label//': frame')
      if (allocated(error)) return
      got = capnp_is_canonical(msg, err)
      call check_(error, err == want_err, label//': error code')
      if (want_err == CAPNP_OK) call check_(error, got .eqv. want, label//': verdict')
      call capnp_message_free(msg)
   end subroutine is_canon_case

   !> message.c++ returns false when segment 1 is nonempty, before it reads
   !> the root, so an invalid root there is not an error. An empty segment 1
   !> counts as absent, and later segments are not consulted.
   subroutine run_is_canonical_segments(error)
      type(error_type), allocatable, intent(out) :: error
      call is_canon_case(error, 'segment sizes short of the data', &
                         '0100000003000000090000000000000000000000010006000400000000000000'// &
                         repeat('0', 208), .false., CAPNP_OK)
      call is_canon_case(error, 'canonical root, second segment', &
                         '0100000002000000010000000000000000000000010000000900000000000000'// &
                         '0500000000000000', .false., CAPNP_OK)
      call is_canon_case(error, 'out-of-bounds root, second segment', &
                         '0100000001000000010000000000000090010000010000000500000000000000', &
                         .false., CAPNP_OK)
      call is_canon_case(error, 'empty second segment, third segment', &
                         '0200000002000000000000000100000000000000010000000900000000000000'// &
                         '0500000000000000', .true., CAPNP_OK)
      call is_canon_case(error, 'out-of-bounds root, empty second segment', &
                         '0200000001000000000000000100000090010000010000000500000000000000', &
                         .false., CAPNP_ERR_BOUNDS)
      call is_canon_case(error, 'out-of-bounds root', '00000000010000009001000001000000', &
                         .false., CAPNP_ERR_BOUNDS)
      call is_canon_case(error, 'far root', &
                         '00000000030000000a0000000000000000000000010000000900000000000000', &
                         .false., CAPNP_OK)
      call is_canon_case(error, 'canonical root', '000000000200000000000000010000000900000000000000', &
                         .true., CAPNP_OK)
      call is_canon_case(error, 'canonical root, empty second segment', &
                         '0100000002000000000000000000000000000000010000000900000000000000', &
                         .true., CAPNP_OK)
      call is_canon_case(error, 'far root into second segment', &
                         '0100000001000000020000000000000002000000010000000000000001000000'// &
                         '0900000000000000', .false., CAPNP_OK)
   end subroutine run_is_canonical_segments

   !> capnp_root_struct_why, which reads the root of an RPC frame, leaves
   !> the same traversal budget and pointer kind as capnp_root for a
   !> struct root, a null root, an empty struct and far and double-far
   !> roots, so the RPC pump charges a valid frame as it did before.
   subroutine budget_case(error, label, hex, left)
      type(error_type), allocatable, intent(inout) :: error
      character(len=*), intent(in) :: label, hex
      integer(int64), intent(in) :: left
      type(capnp_message_t), target :: m1, m2
      type(capnp_ptr_t) :: p1, p2
      character(len=:), allocatable :: why
      integer :: e1, e2
      if (allocated(error)) return
      call capnp_deserialize_bytes(unhex(hex), m1, e1)
      call capnp_deserialize_bytes(unhex(hex), m2, e2)
      call check_(error, e1 == CAPNP_OK .and. e2 == CAPNP_OK, label//': deserialize')
      if (.not. allocated(error)) then
         p1 = capnp_root(m1, e1)
         p2 = capnp_root_struct_why(m2, e2, why)
         call check_(error, e1 == CAPNP_OK .and. e2 == CAPNP_OK .and. p1%kind == p2%kind .and. &
                     m1%traversal_words == left .and. m2%traversal_words == left, label)
      end if
      call capnp_message_free(m1)
      call capnp_message_free(m2)
   end subroutine budget_case

   subroutine run_root_struct_budget(error)
      type(error_type), allocatable, intent(out) :: error
      call budget_case(error, 'null root', '00000000010000000000000000000000', 8388606_int64)
      call budget_case(error, 'empty struct root', '0000000001000000fcffffff00000000', 8388606_int64)
      call budget_case(error, 'struct with child', '00000000040000000000000001000100'// &
                       '070000000000000000000000010000000900000000000000', 8388604_int64)
      call budget_case(error, 'far root', '010000000100000002000000000000000200000001000000'// &
                       '00000000010000000500000000000000', 8388604_int64)
      call budget_case(error, 'double-far root', '010000000100000003000000000000000600000001000000'// &
                       '120000000100000000000000010000000300000000000000', 8388603_int64)
      call budget_case(error, 'two data words', '00000000030000000000000002000000'// &
                       '01000000000000000200000000000000', 8388604_int64)
   end subroutine run_root_struct_budget

   !> capnp_hasp_checked returns false with the error when the pointer
   !> word cannot be followed: a far pointer to an unknown segment, a
   !> double-far pad whose first word is not far, and a capability
   !> pointer with reserved bits set. A set pointer reads true.
   subroutine hasp_case(error, label, hex, want, want_err)
      type(error_type), allocatable, intent(inout) :: error
      character(len=*), intent(in) :: label, hex
      logical, intent(in) :: want
      integer, intent(in) :: want_err
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root
      logical :: v
      integer :: err
      if (allocated(error)) return
      call capnp_deserialize_bytes(unhex(hex), msg, err)
      if (err == CAPNP_OK) root = capnp_root(msg, err)
      call check_(error, err == CAPNP_OK, label//': root')
      if (.not. allocated(error)) then
         v = capnp_hasp_checked(root, 0, err)
         call check_(error, err == want_err .and. (v .eqv. want), label)
      end if
      call capnp_message_free(msg)
   end subroutine hasp_case

   subroutine run_hasp_checked_error(error)
      type(error_type), allocatable, intent(out) :: error
      call hasp_case(error, 'set pointer', '00000000030000000000000000000100'// &
                     '00000000010000000500000000000000', .true., CAPNP_OK)
      call hasp_case(error, 'far to unknown segment', '00000000020000000000000000000100'// &
                     '0200000007000000', .false., CAPNP_ERR_SEGMENT)
      call hasp_case(error, 'double-far pad not far', '01000000020000000200000000000000'// &
                     '00000000000001000600000001000000'// &
                     '00000000010000000000000001000000', .false., CAPNP_ERR_KIND)
      call hasp_case(error, 'capability reserved bits', '00000000020000000000000000000100'// &
                     '0700000000000000', .false., CAPNP_ERR_KIND)
   end subroutine run_hasp_checked_error

end module test_wire_parity

!> Dynamic reflection against Cap'n Proto C++ 1.6.1 SchemaLoader and
!> DynamicStruct. Every expectation is a line of
!> test/fixtures/reflect-oracle.txt, which scripts/gen-reflect.sh writes
!> with probe/reflect_oracle.c++ from test/fixtures/reflect.cgr.bin.
module test_reflect
   use testdrive, only: unittest_type, error_type, check, skip_test
   use, intrinsic :: iso_fortran_env, only: int8, int32, int64, real64
   use capnp
   use capnp_schema
   use capnp_dynamic
   implicit none
   private
   public :: collect_reflect

   character(len=*), parameter :: CGR = 'test/fixtures/reflect.cgr.bin'
   !> 0xd1b2c3d4e5f60000 as a signed 64-bit integer.
   integer(int64), parameter :: ID_BASE = -3336389054769528832_int64
   integer(int64), parameter :: ID_NOTE = ID_BASE + 1_int64
   integer(int64), parameter :: ID_WEIGHT = ID_BASE + 2_int64
   integer(int64), parameter :: ID_HUGE = ID_BASE + 3_int64
   integer(int64), parameter :: ID_SMALL = ID_BASE + 4_int64
   integer(int64), parameter :: ID_MARKER = ID_BASE + 5_int64
   integer(int64), parameter :: ID_SPOT = ID_BASE + 6_int64
   integer(int64), parameter :: ID_CODES = ID_BASE + 7_int64
   integer(int64), parameter :: ID_WORDS = ID_BASE + 8_int64
   integer(int64), parameter :: ID_RATIO = ID_BASE + 9_int64
   integer(int64), parameter :: ID_ON = ID_BASE + 10_int64

contains

   subroutine collect_reflect(testsuite)
      type(unittest_type), allocatable, intent(out) :: testsuite(:)
      allocate (testsuite(5))
      testsuite(1)%name = "reflect-annotations"
      testsuite(1)%test => run_annotations
      testsuite(2)%name = "reflect-init-pointers"
      testsuite(2)%test => run_init_pointers
      testsuite(3)%name = "reflect-wire-kind"
      testsuite(3)%test => run_wire_kind
      testsuite(4)%name = "reflect-generic-scope"
      testsuite(4)%test => run_generic_scope
      testsuite(5)%name = "reflect-bad-brand"
      testsuite(5)%test => run_bad_brand
   end subroutine collect_reflect

   subroutine check_(error, cond, name)
      type(error_type), allocatable, intent(inout) :: error
      logical, intent(in) :: cond
      character(len=*), intent(in) :: name
      if (allocated(error)) return
      call check(error, cond, name)
   end subroutine check_

   subroutine load_cgr(error, path, schema, ok)
      type(error_type), allocatable, intent(inout) :: error
      character(len=*), intent(in) :: path
      type(capnp_dyn_schema_t), intent(inout), target :: schema
      logical, intent(out) :: ok
      integer(int8), allocatable :: bytes(:)
      integer :: err
      ok = .false.
      call capnp_read_file(path, bytes, err)
      if (err /= CAPNP_OK) then
         call skip_test(error, 'fixtures not found (run from project root)')
         return
      end if
      call capnp_dyn_load(schema, bytes, err)
      call check_(error, err == CAPNP_OK, 'reflect: load '//path)
      ok = err == CAPNP_OK
   end subroutine load_cgr

   function ann_ok(anns, i, id, which) result(ok)
      type(capnp_dyn_annotation_t), intent(in) :: anns(:)
      integer, intent(in) :: i, which
      integer(int64), intent(in) :: id
      logical :: ok
      ok = .false.
      if (i > size(anns)) return
      if (anns(i)%id /= id) return
      ok = value_which(anns(i)%value) == which
   end function ann_ok

   subroutine ann_text(error, anns, i, id, want, name)
      type(error_type), allocatable, intent(inout) :: error
      type(capnp_dyn_annotation_t), intent(in) :: anns(:)
      integer, intent(in) :: i
      integer(int64), intent(in) :: id
      character(len=*), intent(in) :: want, name
      character(len=:), allocatable :: s
      integer :: err
      call check_(error, ann_ok(anns, i, id, TYPE_TEXT), name//' id and kind')
      if (allocated(error)) return
      call value_text(anns(i)%value, s, err)
      call check_(error, err == CAPNP_OK .and. s == want, name//' text')
   end subroutine ann_text

   subroutine ann_i32_list(error, anns, i, id, want, name)
      type(error_type), allocatable, intent(inout) :: error
      type(capnp_dyn_annotation_t), intent(in) :: anns(:)
      integer, intent(in) :: i
      integer(int64), intent(in) :: id
      integer(int32), intent(in) :: want(:)
      character(len=*), intent(in) :: name
      type(capnp_ptr_t) :: l
      integer :: err, k
      call check_(error, ann_ok(anns, i, id, TYPE_LIST), name//' id and kind')
      if (allocated(error)) return
      l = value_pointer(anns(i)%value, err)
      call check_(error, err == CAPNP_OK .and. capnp_list_len(l) == size(want), name//' length')
      do k = 1, size(want)
         call check_(error, capnp_list_get_i32(l, int(k - 1, int64), err) == want(k) .and. &
                     err == CAPNP_OK, name//' element')
      end do
   end subroutine ann_i32_list

   !> want joins the elements with '|'.
   subroutine ann_text_list(error, anns, i, id, n, want, name)
      type(error_type), allocatable, intent(inout) :: error
      type(capnp_dyn_annotation_t), intent(in) :: anns(:)
      integer, intent(in) :: i, n
      integer(int64), intent(in) :: id
      character(len=*), intent(in) :: want, name
      type(capnp_ptr_t) :: l
      character(len=:), allocatable :: s, joined
      integer :: err, k
      call check_(error, ann_ok(anns, i, id, TYPE_LIST), name//' id and kind')
      if (allocated(error)) return
      l = value_pointer(anns(i)%value, err)
      call check_(error, err == CAPNP_OK .and. capnp_list_len(l) == n, name//' length')
      if (allocated(error)) return
      joined = ''
      do k = 0, n - 1
         call capnp_list_get_text(l, k, s, err)
         call check_(error, err == CAPNP_OK, name//' element')
         if (k > 0) joined = joined//'|'
         joined = joined//s
      end do
      call check_(error, joined == want, name//' elements')
   end subroutine ann_text_list

   !> C++ 1.6.1 getAnnotations() on every target of schema/reflect.capnp.
   subroutine run_annotations(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_dyn_schema_t), target :: schema
      type(capnp_dyn_annotation_t), allocatable :: anns(:)
      type(capnp_ptr_t) :: q
      integer :: err, st, grp, en, svc, params, results, idle_p
      logical :: ok

      call load_cgr(error, CGR, schema, ok)
      if (.not. ok) return
      st = capnp_dyn_find(schema, 'Annotated', err)
      grp = capnp_dyn_find(schema, 'Annotated.grp', err)
      en = capnp_dyn_find(schema, 'Color', err)
      svc = capnp_dyn_find(schema, 'Svc', err)
      params = capnp_dyn_find(schema, 'Svc.call$Params', err)
      results = capnp_dyn_find(schema, 'Svc.call$Results', err)
      idle_p = capnp_dyn_find(schema, 'Svc.idle$Params', err)
      call check_(error, min(st, grp, en, svc, params, results, idle_p) > 0, 'ann: nodes found')
      if (allocated(error)) return

      ! ann struct: text "struct", int32 -7, void
      call capnp_dyn_node_annotations(schema, st, anns, err)
      call check_(error, err == CAPNP_OK .and. size(anns) == 3, 'ann: struct count 3')
      if (allocated(error)) return
      call ann_text(error, anns, 1, ID_NOTE, 'struct', 'ann: struct note')
      call check_(error, ann_ok(anns, 2, ID_WEIGHT, TYPE_INT32), 'ann: struct weight kind')
      call check_(error, value_i32(anns(2)%value) == -7_int32, 'ann: struct weight -7')
      call check_(error, ann_ok(anns, 3, ID_MARKER, TYPE_VOID), 'ann: struct void marker')

      ! ann field:plain: text "field", struct (x = 3, y = -4), list [1, -2, 300000]
      call capnp_dyn_field_annotations(schema, st, 'plain', anns, err)
      call check_(error, err == CAPNP_OK .and. size(anns) == 3, 'ann: plain count 3')
      if (allocated(error)) return
      call ann_text(error, anns, 1, ID_NOTE, 'field', 'ann: plain note')
      call check_(error, ann_ok(anns, 2, ID_SPOT, TYPE_STRUCT), 'ann: plain spot kind')
      q = value_pointer(anns(2)%value, err)
      call check_(error, err == CAPNP_OK .and. q%kind == CAPNP_PK_STRUCT, 'ann: spot is a struct')
      call check_(error, capnp_get_i32(q, 0_int64) == 3_int32 .and. &
                  capnp_get_i32(q, 4_int64) == -4_int32, 'ann: spot (x = 3, y = -4)')
      call ann_i32_list(error, anns, 3, ID_CODES, [1_int32, -2_int32, 300000_int32], 'ann: plain codes')

      ! ann field:flag: uint64 18364758544493064720, int8 -128, float64 2.5, bool true
      call capnp_dyn_field_annotations(schema, st, 'flag', anns, err)
      call check_(error, err == CAPNP_OK .and. size(anns) == 4, 'ann: flag count 4')
      if (allocated(error)) return
      call check_(error, ann_ok(anns, 1, ID_HUGE, TYPE_UINT64) .and. &
                  value_u64(anns(1)%value) == -81985529216486896_int64, 'ann: flag uint64')
      call check_(error, ann_ok(anns, 2, ID_SMALL, TYPE_INT8) .and. &
                  value_i8(anns(2)%value) == -huge(0_int8) - 1_int8, 'ann: flag int8')
      call check_(error, ann_ok(anns, 3, ID_RATIO, TYPE_FLOAT64) .and. &
                  value_f64(anns(3)%value) == 2.5_real64, 'ann: flag float64')
      call check_(error, ann_ok(anns, 4, ID_ON, TYPE_BOOL) .and. &
                  value_bool(anns(4)%value), 'ann: flag bool')

      ! ann field:grp: text "group"; group:inner: list ["a", "bc", ""]
      call capnp_dyn_field_annotations(schema, st, 'grp', anns, err)
      call check_(error, err == CAPNP_OK .and. size(anns) == 1, 'ann: group field count 1')
      if (allocated(error)) return
      call ann_text(error, anns, 1, ID_NOTE, 'group', 'ann: group field note')
      call capnp_dyn_field_annotations(schema, grp, 'inner', anns, err)
      call check_(error, err == CAPNP_OK .and. size(anns) == 1, 'ann: group member count 1')
      if (allocated(error)) return
      call ann_text_list(error, anns, 1, ID_WORDS, 3, 'a|bc|', 'ann: group member words')

      ! ann enum: text "enum", uint64 18446744073709551615
      call capnp_dyn_node_annotations(schema, en, anns, err)
      call check_(error, err == CAPNP_OK .and. size(anns) == 2, 'ann: enum count 2')
      if (allocated(error)) return
      call ann_text(error, anns, 1, ID_NOTE, 'enum', 'ann: enum note')
      call check_(error, ann_ok(anns, 2, ID_HUGE, TYPE_UINT64) .and. &
                  value_u64(anns(2)%value) == -1_int64, 'ann: enum uint64 max')

      ! ann enumerant:red: text "red", int32 1; green: void; blue: none
      call capnp_dyn_enumerant_annotations(schema, en, 'red', anns, err)
      call check_(error, err == CAPNP_OK .and. size(anns) == 2, 'ann: red count 2')
      if (allocated(error)) return
      call ann_text(error, anns, 1, ID_NOTE, 'red', 'ann: red note')
      call check_(error, ann_ok(anns, 2, ID_WEIGHT, TYPE_INT32) .and. &
                  value_i32(anns(2)%value) == 1_int32, 'ann: red weight')
      call capnp_dyn_enumerant_annotations(schema, en, 'green', anns, err)
      call check_(error, err == CAPNP_OK .and. size(anns) == 1, 'ann: green count 1')
      if (allocated(error)) return
      call check_(error, ann_ok(anns, 1, ID_MARKER, TYPE_VOID), 'ann: green marker')
      call capnp_dyn_enumerant_annotations(schema, en, 'blue', anns, err)
      call check_(error, err == CAPNP_OK .and. size(anns) == 0, 'ann: blue count 0')

      ! ann interface: text "iface"
      call capnp_dyn_node_annotations(schema, svc, anns, err)
      call check_(error, err == CAPNP_OK .and. size(anns) == 1, 'ann: interface count 1')
      if (allocated(error)) return
      call ann_text(error, anns, 1, ID_NOTE, 'iface', 'ann: interface note')

      ! ann method:call: text "method", list ["m"]; method:idle: none
      call capnp_dyn_method_annotations(schema, svc, 'call', anns, err)
      call check_(error, err == CAPNP_OK .and. size(anns) == 2, 'ann: method count 2')
      if (allocated(error)) return
      call ann_text(error, anns, 1, ID_NOTE, 'method', 'ann: method note')
      call ann_text_list(error, anns, 2, ID_WORDS, 1, 'm', 'ann: method words')
      call capnp_dyn_method_annotations(schema, svc, 'idle', anns, err)
      call check_(error, err == CAPNP_OK .and. size(anns) == 0, 'ann: idle count 0')

      ! ann param:call.x: text "param x"; param:call.y: void; result:call.r: int32 42
      call capnp_dyn_field_annotations(schema, params, 'x', anns, err)
      call check_(error, err == CAPNP_OK .and. size(anns) == 1, 'ann: param x count 1')
      if (allocated(error)) return
      call ann_text(error, anns, 1, ID_NOTE, 'param x', 'ann: param x note')
      call capnp_dyn_field_annotations(schema, params, 'y', anns, err)
      call check_(error, err == CAPNP_OK .and. size(anns) == 1, 'ann: param y count 1')
      if (allocated(error)) return
      call check_(error, ann_ok(anns, 1, ID_MARKER, TYPE_VOID), 'ann: param y marker')
      call capnp_dyn_field_annotations(schema, results, 'r', anns, err)
      call check_(error, err == CAPNP_OK .and. size(anns) == 1, 'ann: result r count 1')
      if (allocated(error)) return
      call check_(error, ann_ok(anns, 1, ID_WEIGHT, TYPE_INT32) .and. &
                  value_i32(anns(1)%value) == 42_int32, 'ann: result r weight')
      call check_(error, node_which(schema%nodes(idle_p)) == NODE_STRUCT, 'ann: idle params node')
      call capnp_dyn_free(schema)
   end subroutine run_annotations

   !> Holder built through capnp_dyn_init_struct and capnp_dyn_init_list
   !> only. Without the AnyPointer field the bytes equal `capnp encode`.
   !> With it they equal the probe's DynamicStruct init.
   subroutine run_init_pointers(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_dyn_schema_t), target :: schema
      integer(int8), allocatable :: want(:), got(:), cw(:), cg(:)
      type(capnp_message_t), target :: rd
      integer :: err, any_case
      logical :: ok

      call load_cgr(error, CGR, schema, ok)
      if (.not. ok) return
      do any_case = 0, 1
         if (any_case == 0) then
            call capnp_read_file('test/fixtures/reflect-holder.bin', want, err)
         else
            call capnp_read_file('test/fixtures/reflect-holder-any.bin', want, err)
         end if
         call check_(error, err == CAPNP_OK, 'init: fixture read')
         call build_holder(error, schema, any_case == 1, got)
         if (allocated(error)) exit
         call check_(error, size(got) == size(want), 'init: byte count matches 1.6.1')
         if (allocated(error)) exit
         call check_(error, all(got == want), 'init: bytes match 1.6.1')
         call capnp_deserialize_bytes(want, rd, err)
         call capnp_canonicalize(rd, cw, err)
         call capnp_deserialize_bytes(got, rd, err)
         call capnp_canonicalize(rd, cg, err)
         call check_(error, err == CAPNP_OK .and. size(cw) == size(cg), 'init: canonical size')
         if (allocated(error)) exit
         call check_(error, all(cw == cg), 'init: canonical bytes match 1.6.1')
      end do
      call capnp_message_free(rd)
      call capnp_dyn_free(schema)
   end subroutine run_init_pointers

   subroutine build_holder(error, schema, with_any, bytes)
      type(error_type), allocatable, intent(inout) :: error
      type(capnp_dyn_schema_t), intent(inout), target :: schema
      logical, intent(in) :: with_any
      integer(int8), allocatable, intent(out) :: bytes(:)
      type(capnp_message_t), target :: msg, tmp
      type(capnp_ptr_t) :: root, q, e
      integer :: err, h, pt, k
      character(len=*), parameter :: nm = 'holder'
      integer(int8), parameter :: blob(5) = [-34_int8, -83_int8, -66_int8, -17_int8, 0_int8]

      h = capnp_dyn_find(schema, 'Holder', err)
      pt = capnp_dyn_find(schema, 'Point', err)
      call capnp_message_init_builder(msg, err)
      root = capnp_dyn_new_root(schema, h, msg, err)
      call check_(error, err == CAPNP_OK, 'init: root')

      q = capnp_dyn_init_struct(schema, h, root, 'child', err)
      call check_(error, err == CAPNP_OK .and. q%kind == CAPNP_PK_STRUCT, 'init: struct field')
      call capnp_dyn_set_int(schema, pt, q, 'x', 5_int64, err)
      call capnp_dyn_set_int(schema, pt, q, 'y', -6_int64, err)

      q = capnp_dyn_init_list(schema, h, root, 'ints', 3_int64, err)
      call check_(error, err == CAPNP_OK .and. q%esize == CAPNP_SZ_FOUR, 'init: List(Int32)')
      call capnp_list_set_i32(q, 0_int64, 1_int32, err)
      call capnp_list_set_i32(q, 1_int64, -2_int32, err)
      call capnp_list_set_i32(q, 2_int64, 2147483647_int32, err)

      q = capnp_dyn_init_list(schema, h, root, 'texts', 3_int64, err)
      call check_(error, err == CAPNP_OK .and. q%esize == CAPNP_SZ_PTR, 'init: List(Text)')
      call capnp_list_set_text(q, 0, 'one', err)
      call capnp_list_set_text(q, 1, '', err)
      call capnp_list_set_text(q, 2, 'three', err)

      q = capnp_dyn_init_list(schema, h, root, 'points', 2_int64, err)
      call check_(error, err == CAPNP_OK .and. q%esize == CAPNP_SZ_COMPOSITE .and. &
                  q%dwords == 1 .and. q%pwords == 0, 'init: List(Point) sized from the schema')
      do k = 0, 1
         e = capnp_list_get_struct(q, k, err)
         call capnp_dyn_set_int(schema, pt, e, 'x', int(2*k + 1, int64), err)
         call capnp_dyn_set_int(schema, pt, e, 'y', int(2*k + 2, int64), err)
      end do

      q = capnp_dyn_init_list(schema, h, root, 'name', int(len(nm), int64), err)
      call check_(error, err == CAPNP_OK .and. q%nelem == len(nm) + 1, 'init: Text with its NUL')
      do k = 1, len(nm)
         call capnp_list_set_i8(q, int(k - 1, int64), int(iachar(nm(k:k)), int8), err)
      end do

      q = capnp_dyn_init_list(schema, h, root, 'blob', 5_int64, err)
      call check_(error, err == CAPNP_OK .and. q%nelem == 5_int64, 'init: Data')
      do k = 1, 5
         call capnp_list_set_i8(q, int(k - 1, int64), blob(k), err)
      end do

      if (with_any) then
         q = capnp_dyn_init_struct(schema, h, root, 'any', err)
         call check_(error, err == CAPNP_OK .and. q%kind == CAPNP_PK_NULL, 'init: AnyPointer cleared')
         call capnp_message_init_builder(tmp, err)
         e = capnp_new_struct(tmp, node_struct_data_words(schema%nodes(pt)), &
                              node_struct_pointer_count(schema%nodes(pt)), err)
         call capnp_dyn_set_int(schema, pt, e, 'x', 7_int64, err)
         call capnp_dyn_set_int(schema, pt, e, 'y', 8_int64, err)
         call capnp_dyn_setp(schema, h, root, 'any', e, err)
         call check_(error, err == CAPNP_OK, 'init: AnyPointer takes a Point')
         call capnp_message_free(tmp)
      end if

      call capnp_dyn_set_int(schema, h, root, 'count', 9_int64, err)
      call check_(error, err == CAPNP_OK, 'init: scalar after pointers')
      call capnp_serialize_bytes(msg, bytes, err)
      call capnp_message_free(msg)
   end subroutine build_holder

   !> One framed message starting at byte at (0-based). n is its length.
   subroutine next_frame(bytes, at, n)
      integer(int8), intent(in) :: bytes(0:)
      integer(int64), intent(in) :: at
      integer(int64), intent(out) :: n
      integer(int64) :: nseg, k, words
      nseg = u32(bytes, at) + 1_int64
      words = (nseg + 2_int64)/2_int64
      do k = 1_int64, nseg
         words = words + u32(bytes, at + 4_int64*k)
      end do
      n = words*8_int64
   end subroutine next_frame

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function u32(bytes, at) result(v)
      integer(int8), intent(in) :: bytes(0:)
      integer(int64), intent(in) :: at
      integer(int64) :: v
      integer :: k
      v = 0_int64
      do k = 3, 0, -1
         v = v*256_int64 + iand(int(bytes(at + k), int64), 255_int64)
      end do
   end function u32

   !> DynamicStruct::Reader::get on a pointer whose wire kind does not
   !> fit the field. Each case is one message of reflect-kinds.bin, in
   !> the order of the "kind" lines of reflect-oracle.txt. C++ throws for
   !> the cases marked .false. here; this library returns CAPNP_ERR_KIND.
   subroutine run_wire_kind(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_dyn_schema_t), target :: schema
      type(capnp_message_t), target :: rd
      type(capnp_ptr_t) :: root, q
      integer(int8), allocatable :: all(:), s8(:)
      character(len=:), allocatable :: s
      integer(int64) :: at, n, capidx
      integer :: err, kidx, c
      logical :: ok
      integer, parameter :: ncase = 27
      character(len=20), parameter :: names(ncase) = [character(len=20) :: &
         'struct-has-list', 'list-has-struct', 'text-has-struct', 'data-has-struct', &
         'data-has-i32-list', 'text-no-nul', 'i32-has-bytes', 'i32-has-ptrs', &
         'i32-has-bits', 'i32-has-composite', 'points-has-i64', 'points-has-bits', &
         'texts-has-dataonly', 'far-to-list', 'far-to-struct', 'dfar-to-list', &
         'struct-has-cap', 'list-has-cap', 'text-has-cap', 'cap-in-range', &
         'cap-out-of-range', 'cap-has-struct', 'any-has-list', 'any-has-cap', 'far-to-cap', &
         'dfar-to-cap', 'any-far-to-cap']
      character(len=6), parameter :: fields(ncase) = [character(len=6) :: &
         'child', 'ints', 'name', 'blob', 'blob', 'name', 'ints', 'ints', 'ints', 'ints', &
         'points', 'points', 'texts', 'child', 'child', 'child', 'child', 'ints', 'name', &
         'svc', 'svc', 'svc', 'any', 'any', 'svc', 'svc', 'any']
      logical, parameter :: cpp_ok(ncase) = [ &
         .false., .false., .false., .false., .false., .false., .false., .false., &
         .false., .true., .true., .false., .false., .false., .true., .false., &
         .false., .false., .false., .true., .false., .false., .true., .true., &
         .false., .false., .true.]

      call load_cgr(error, CGR, schema, ok)
      if (.not. ok) return
      kidx = capnp_dyn_find(schema, 'Kinds', err)
      call capnp_read_file('test/fixtures/reflect-kinds.bin', all, err)
      call check_(error, err == CAPNP_OK .and. kidx > 0, 'kind: fixture read')
      if (allocated(error)) return
      at = 0_int64
      do c = 1, ncase
         call check_(error, at + 8_int64 <= size(all), 'kind: frame '//trim(names(c)))
         if (allocated(error)) exit
         call next_frame(all, at, n)
         call capnp_deserialize_bytes(all(at:at + n - 1_int64), rd, err)
         at = at + n
         call check_(error, err == CAPNP_OK, 'kind: message '//trim(names(c)))
         root = capnp_root(rd, err)
         q = capnp_dyn_getp(schema, kidx, root, trim(fields(c)), err, cap_count=1_int64)
         call check_(error, (err == CAPNP_OK) .eqv. cpp_ok(c), 'kind: getp '//trim(names(c)))
         if (.not. cpp_ok(c)) call check_(error, err == CAPNP_ERR_KIND, &
                                          'kind: getp code '//trim(names(c)))
         select case (trim(fields(c)))
         case ('name')
            call capnp_dyn_get_text(schema, kidx, root, 'name', s, err)
            call check_(error, (err == CAPNP_OK) .eqv. cpp_ok(c), 'kind: get_text '//trim(names(c)))
         case ('blob')
            call capnp_dyn_get_data(schema, kidx, root, 'blob', s8, err)
            call check_(error, (err == CAPNP_OK) .eqv. cpp_ok(c), 'kind: get_data '//trim(names(c)))
         case ('svc')
            capidx = capnp_dyn_get_capability(schema, kidx, root, 'svc', err, cap_count=1_int64)
            call check_(error, (err == CAPNP_OK) .eqv. cpp_ok(c), &
                        'kind: get_capability '//trim(names(c)))
            if (.not. cpp_ok(c)) call check_(error, err == CAPNP_ERR_KIND, &
                                             'kind: get_capability code '//trim(names(c)))
         end select
      end do
      call check_(error, at == size(all), 'kind: every frame read')
      call capnp_message_free(rd)
      call capnp_dyn_free(schema)
   end subroutine run_wire_kind

   !> StructSchema of GenUse.outer = Outer(Data), walked field by field.
   subroutine run_generic_scope(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_dyn_schema_t), target :: schema
      type(capnp_dyn_brand_t) :: b_outer, b_pair, b_mixed, b_inner, b_bt, b_boxed, &
                                 b_boxed2, b_boxt, b_nested, b_nested2, b_bare
      type(capnp_ptr_t) :: t
      integer(int64) :: rid
      integer :: err, use_, outer, pair, box, inner, tw, k
      logical :: ok

      call load_cgr(error, CGR, schema, ok)
      if (.not. ok) return
      use_ = capnp_dyn_find(schema, 'GenUse', err)
      outer = capnp_dyn_find(schema, 'Outer', err)
      pair = capnp_dyn_find(schema, 'Pair', err)
      box = capnp_dyn_find(schema, 'Box', err)
      inner = capnp_dyn_find(schema, 'Outer.Inner', err)
      call check_(error, min(use_, outer, pair, box, inner) > 0, 'gen: nodes found')
      if (allocated(error)) return

      call capnp_dyn_load_brand(capnp_dyn_field_schema(schema, use_, 'outer', err), b_outer, err)
      call check_(error, err == CAPNP_OK, 'gen: Outer(Data) brand')

      ! type outer.pair Struct Pair; first Text; second List of Int32
      tw = capnp_dyn_field_type(schema, outer, 'pair', err, brand=b_outer, resolved_id=rid)
      call check_(error, tw == TYPE_STRUCT .and. rid == node_id(schema%nodes(pair)), 'gen: outer.pair')
      call capnp_dyn_load_brand(capnp_dyn_field_schema(schema, outer, 'pair', err), b_pair, err, &
                                parent=b_outer)
      call check_(error, err == CAPNP_OK, 'gen: pair brand')
      call check_(error, capnp_dyn_field_type(schema, pair, 'first', err, brand=b_pair) == TYPE_TEXT, &
                  'gen: outer.pair.first Text')
      call check_(error, capnp_dyn_field_type(schema, pair, 'second', err, brand=b_pair) == TYPE_LIST, &
                  'gen: outer.pair.second List')
      do k = 1, size(b_pair%scopes)
         if (b_pair%scopes(k)%id /= node_id(schema%nodes(pair))) cycle
         t = type_list_element(b_pair%scopes(k)%bindings(2)%type, err)
         call check_(error, err == CAPNP_OK .and. type_which(t) == TYPE_INT32, &
                     'gen: outer.pair.second of Int32')
      end do

      ! type outer.mixed.first Data; outer.mixed.second Text
      call capnp_dyn_load_brand(capnp_dyn_field_schema(schema, outer, 'mixed', err), b_mixed, err, &
                                parent=b_outer)
      call check_(error, capnp_dyn_field_type(schema, pair, 'first', err, brand=b_mixed) == TYPE_DATA, &
                  'gen: outer.mixed.first Data from the enclosing scope')
      call check_(error, capnp_dyn_field_type(schema, pair, 'second', err, brand=b_mixed) == TYPE_TEXT, &
                  'gen: outer.mixed.second Text')

      ! type outer.inner.t Data; outer.inner.bt.value Data
      call capnp_dyn_load_brand(capnp_dyn_field_schema(schema, outer, 'inner', err), b_inner, err, &
                                parent=b_outer)
      call check_(error, err == CAPNP_OK, 'gen: inner brand')
      call check_(error, capnp_dyn_field_type(schema, inner, 't', err, brand=b_inner) == TYPE_DATA, &
                  'gen: outer.inner.t Data through an inherited scope')
      call capnp_dyn_load_brand(capnp_dyn_field_schema(schema, inner, 'bt', err), b_bt, err, &
                                parent=b_inner)
      call check_(error, capnp_dyn_field_type(schema, box, 'value', err, brand=b_bt) == TYPE_DATA, &
                  'gen: outer.inner.bt.value Data')

      ! type outer.val Data
      call check_(error, capnp_dyn_field_type(schema, outer, 'val', err, brand=b_outer) == TYPE_DATA, &
                  'gen: outer.val Data')

      ! type outer.boxed.value Struct Box; outer.boxed.value.value Text
      call capnp_dyn_load_brand(capnp_dyn_field_schema(schema, outer, 'boxed', err), b_boxed, err, &
                                parent=b_outer)
      tw = capnp_dyn_field_type(schema, box, 'value', err, brand=b_boxed, resolved_id=rid)
      call check_(error, tw == TYPE_STRUCT .and. rid == node_id(schema%nodes(box)), 'gen: outer.boxed.value Box')
      call capnp_dyn_load_brand(b_boxed%scopes(1)%bindings(1)%type, b_boxed2, err, parent=b_boxed)
      call check_(error, capnp_dyn_field_type(schema, box, 'value', err, brand=b_boxed2) == TYPE_TEXT, &
                  'gen: outer.boxed.value.value Text')

      ! type outer.boxT.value Data
      call capnp_dyn_load_brand(capnp_dyn_field_schema(schema, outer, 'boxT', err), b_boxt, err, &
                                parent=b_outer)
      call check_(error, capnp_dyn_field_type(schema, box, 'value', err, brand=b_boxt) == TYPE_DATA, &
                  'gen: outer.boxT.value Data')

      ! type nested.value Struct Box; nested.value.value Text
      call capnp_dyn_load_brand(capnp_dyn_field_schema(schema, use_, 'nested', err), b_nested, err)
      tw = capnp_dyn_field_type(schema, box, 'value', err, brand=b_nested, resolved_id=rid)
      call check_(error, tw == TYPE_STRUCT .and. rid == node_id(schema%nodes(box)), 'gen: nested.value Box')
      call capnp_dyn_load_brand(b_nested%scopes(1)%bindings(1)%type, b_nested2, err)
      call check_(error, capnp_dyn_field_type(schema, box, 'value', err, brand=b_nested2) == TYPE_TEXT, &
                  'gen: nested.value.value Text')

      ! type Inner.t AnyPointer: no brand, and an inherited scope with no parent.
      call check_(error, capnp_dyn_field_type(schema, inner, 't', err) == TYPE_ANY_POINTER, &
                  'gen: Inner.t AnyPointer without a brand')
      call capnp_dyn_load_brand(capnp_dyn_field_schema(schema, outer, 'inner', err), b_bare, err)
      call check_(error, capnp_dyn_field_type(schema, inner, 't', err, brand=b_bare) == TYPE_ANY_POINTER, &
                  'gen: Inner.t AnyPointer when the inherited scope has no parent')
      call capnp_dyn_free(schema)
   end subroutine run_generic_scope

   !> Mutated brands on GenUse.outer. 1.6.1 SchemaLoader drops an unknown
   !> scope tag, reads an unknown binding tag as AnyPointer, and rejects
   !> an unknown Type or AnyPointer tag inside a binding at load.
   subroutine run_bad_brand(error)
      type(error_type), allocatable, intent(out) :: error
      type(capnp_dyn_schema_t), target :: schema
      type(capnp_dyn_brand_t) :: b
      integer(int8), allocatable :: bytes(:)
      integer :: err, c, use_, outer
      integer, parameter :: ncase = 8
      character(len=21), parameter :: names(ncase) = [character(len=21) :: &
         'scope-tag', 'binding-tag', 'binding-type-tag', 'binding-anyptr-tag', &
         'binding-list-elem-tag', 'binding-int32', 'scope-inherit', 'field-type-tag']
      logical, parameter :: loads(ncase) = [.true., .true., .false., .false., .false., .false., &
                                            .true., .false.]

      do c = 1, ncase
         call capnp_read_file('test/fixtures/reflect-brand-'//trim(names(c))//'.cgr.bin', bytes, err)
         if (err /= CAPNP_OK) then
            call skip_test(error, 'fixtures not found (run from project root)')
            return
         end if
         call capnp_dyn_load(schema, bytes, err)
         call check_(error, (err == CAPNP_OK) .eqv. loads(c), 'brand: load '//trim(names(c)))
         if (allocated(error)) exit
         if (.not. loads(c)) then
            call check_(error, err == CAPNP_ERR_ARG, 'brand: load code '//trim(names(c)))
            cycle
         end if
         use_ = capnp_dyn_find(schema, 'GenUse', err)
         outer = capnp_dyn_find(schema, 'Outer', err)
         call capnp_dyn_load_brand(capnp_dyn_field_schema(schema, use_, 'outer', err), b, err)
         call check_(error, err == CAPNP_OK, 'brand: brand reads '//trim(names(c)))
         call check_(error, capnp_dyn_field_type(schema, outer, 'val', err, brand=b) == TYPE_ANY_POINTER, &
                     'brand: outer.val AnyPointer '//trim(names(c)))
         call capnp_dyn_free(schema)
      end do
      call capnp_dyn_free(schema)
   end subroutine run_bad_brand

end module test_reflect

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
      allocate (testsuite(1))
      testsuite(1)%name = "reflect-annotations"
      testsuite(1)%test => run_annotations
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

end module test_reflect

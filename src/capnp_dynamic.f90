!> Dynamic reflection (SchemaLoader-style): load a compiled schema (a
!> CodeGeneratorRequest, `capnp compile -o-`) at runtime and read or
!> write messages by type and field NAME, no generated code involved.
!>
!> A loaded schema owns the CGR message, so schema variables carry the
!> `target` attribute like any message. Handles into user data are the
!> ordinary capnp_ptr_t values the runtime already produces.
module capnp_dynamic
   use capnp
   use capnp_schema
   implicit none
   private

   public :: capnp_dyn_schema_t
   public :: capnp_dyn_load, capnp_dyn_free, capnp_dyn_find, capnp_dyn_new_root
   public :: capnp_dyn_get_int, capnp_dyn_get_f64, capnp_dyn_get_bool
   public :: capnp_dyn_get_text, capnp_dyn_get_data, capnp_dyn_getp
   public :: capnp_dyn_set_int, capnp_dyn_set_bool, capnp_dyn_set_f64
   public :: capnp_dyn_set_text, capnp_dyn_set_data
   public :: capnp_dyn_setp, capnp_dyn_init_struct, capnp_dyn_init_list
   public :: capnp_dyn_get_capability, capnp_dyn_set_capability
   public :: capnp_dyn_get_any_struct, capnp_dyn_get_any_list
   public :: capnp_dyn_select, capnp_dyn_which, capnp_dyn_has, capnp_dyn_field_type
   public :: CAPNP_HAS_NON_NULL, CAPNP_HAS_NON_DEFAULT
   public :: CAPNP_PLAN_FILLED, CAPNP_PLAN_NOT_STRUCT
   public :: capnp_dyn_brand_t, capnp_dyn_brand_scope_t, capnp_dyn_brand_binding_t
   public :: capnp_dyn_field_schema, capnp_dyn_load_brand
   public :: capnp_dyn_annotation_t, capnp_dyn_node_annotations
   public :: capnp_dyn_field_annotations, capnp_dyn_enumerant_annotations
   public :: capnp_dyn_method_annotations

   ! Groups share their parent's pointer section, so a chain of them does
   ! not count toward the reader nesting limit of 64, and capnp 1.4.0
   ! compiles chains of hundreds. Stop only before a cyclic graph in a
   ! corrupt schema exhausts the stack.
   integer, parameter :: SCHEMA_WALK_LIMIT = 4096

   !> Ids referenced by a request that are not nodes in it, and the kind
   !> the first reference required. A later reference of another kind is
   !> the same failure as SchemaLoader::validateTypeId.
   !> grp_id(i) is a group node and grp_parent(i) is the one struct that
   !> references it. A second struct is the 1.6.1 scope failure.
   type :: dyn_check_t
      type(capnp_ptr_t), pointer :: nodes(:) => null()
      integer(int64), allocatable :: unk_id(:)
      integer, allocatable :: unk_kind(:)
      integer :: nunk = 0
      integer(int64), allocatable :: grp_id(:), grp_parent(:)
      integer :: ngrp = 0
   end type dyn_check_t

   !> HasMode from DynamicStruct::has. NON_NULL is the default.
   integer, parameter :: CAPNP_HAS_NON_NULL = 0
   integer, parameter :: CAPNP_HAS_NON_DEFAULT = 1

   type :: dyn_nm
      character(len=:), allocatable :: s
   end type dyn_nm

   !> capnp_plan_node_t%state. 0 means the node is not prepared.
   integer, parameter :: CAPNP_PLAN_FILLED = 1
   integer, parameter :: CAPNP_PLAN_NOT_STRUCT = 2

   !> One struct field, decoded once from the schema node.
   type, public :: capnp_plan_field_t
      integer :: name_at = 1
      integer :: name_n = 0
      integer :: disc = 65535
      integer :: fwhich = 0
      integer :: tw = -1
      integer :: etw = -1
      integer :: node_idx = 0
      integer(int64) :: off = 0
      type(capnp_ptr_t) :: field
      type(capnp_ptr_t) :: def
      !> Scalar default, decoded once. Later encodes do not reread the value.
      logical :: def_bool = .false.
      integer(int8) :: def_i8 = 0_int8
      integer(int16) :: def_i16 = 0_int16
      integer(int32) :: def_i32 = 0_int32
      integer(int64) :: def_i64 = 0_int64
      integer(int16) :: def_u8 = 0_int16
      integer(int32) :: def_u16 = 0_int32
      integer(int64) :: def_u32 = 0_int64
      real(real32) :: def_f32 = 0.0_real32
      real(real64) :: def_f64 = 0.0_real64
      logical :: ptr = .false.
      logical :: json_num = .false.
      logical :: json_str = .false.
      !> Struct slot whose type has a nonempty brand. Encode enters it.
      !> An unbranded struct field keeps the call with no brand lookup.
      logical :: branded = .false.
   end type capnp_plan_field_t

   !> Decoded fields of one struct node. names holds every field name.
   type, public :: capnp_plan_node_t
      integer :: state = 0
      integer :: disc_off = 0
      integer :: disc_count = 0
      integer :: nf = 0
      logical :: json_plain = .false.
      !> Compact JSON can append this struct. Nested structs and lists stay
      !> on this writer. Groups, unions, and annotations do not.
      logical :: json_walk = .false.
      type(capnp_plan_field_t), allocatable :: fields(:)
      character(len=:), allocatable :: names
   end type capnp_plan_node_t

   type, public :: capnp_plan_t
      type(capnp_plan_node_t), allocatable :: nodes(:)
   end type capnp_plan_t

   !> A loaded compiled schema: the CGR message plus a node index.
   type :: capnp_dyn_schema_t
      type(capnp_message_t) :: cgr
      type(capnp_ptr_t), allocatable :: nodes(:)
      logical :: loaded = .false.
      !> One frozen copy of each defaulted pointer handed to readers, keyed
      !> by node, slot and field: union arms share a slot but not a default.
      !> The schema message itself stays untouched.
      !> Freed with the schema. Further reads reuse the copy, so a reader
      !> loop does not grow the arena.
      type(capnp_message_t) :: ro_arena
      logical :: ro_ready = .false.
      !> Parallel cache of reader copies. ro_node(i), ro_slot(i), the field
      !> location ro_fseg(i) and ro_foff(i), and ro_view(i) describe one
      !> field. n_ro is the live prefix.
      integer, allocatable :: ro_node(:), ro_fseg(:)
      integer(int64), allocatable :: ro_slot(:), ro_foff(:)
      type(capnp_ptr_t), allocatable :: ro_view(:)
      integer :: n_ro = 0
      !> Result of the last JSON name audit for json_audit_root.
      logical :: json_audited = .false.
      integer :: json_audit_root = 0
      integer :: json_audit_err = 0
      !> Decoded field plans. Allocated by capnp_dyn_load. Encode fills a node once.
      type(capnp_plan_t), pointer :: field_plan => null()
   end type capnp_dyn_schema_t

   !> An annotation use as exposed by the C++ schema API. `value` and
   !> `brand` are handles into the loaded CodeGeneratorRequest and remain
   !> valid until capnp_dyn_free() is called on the owning schema.
   type :: capnp_dyn_annotation_t
      integer(int64) :: id = 0_int64
      type(capnp_ptr_t) :: value
      type(capnp_ptr_t) :: brand
   end type capnp_dyn_annotation_t

   type :: capnp_dyn_brand_binding_t
      logical :: unbound = .false.
      !> Raw type pointer from the schema brand. Stays as stored.
      type(capnp_ptr_t) :: type
      !> type_which of the binding after parameter references in this
      !> brand are followed. -1 when unbound or unresolved.
      integer :: resolved_which = -1
      !> Struct, enum, or interface id when the resolved type has one,
      !> or the element id of a list of those. 0 otherwise.
      integer(int64) :: resolved_id = 0_int64
      !> resolved_which and resolved_id were found against a client brand,
      !> the parent argument of capnp_dyn_load_brand, and field types use
      !> them as they are. Otherwise field types follow the raw type.
      logical :: settled = .false.
   end type capnp_dyn_brand_binding_t

   type :: capnp_dyn_brand_scope_t
      integer(int64) :: id = 0_int64
      logical :: inherited = .false.
      type(capnp_dyn_brand_binding_t), allocatable :: bindings(:)
   end type capnp_dyn_brand_scope_t

   type :: capnp_dyn_brand_t
      type(capnp_dyn_brand_scope_t), allocatable :: scopes(:)
   end type capnp_dyn_brand_t

contains

   !> Load a framed CodeGeneratorRequest (the bytes `capnp compile -o-`
   !> writes). traversal_words sets the reader budget (default 2**30 words).
   subroutine capnp_dyn_load(schema, bytes, err, traversal_words)
      type(capnp_dyn_schema_t), intent(inout), target :: schema
      integer(int8), intent(in) :: bytes(0:)
      integer, intent(out) :: err
      integer(int64), intent(in), optional :: traversal_words
      type(capnp_ptr_t) :: root, l
      integer(int64) :: n, i, budget
      integer :: stat
      call capnp_dyn_free(schema)
      ! Schema graphs are deep; match the plugin's generous reader guards.
      budget = 1073741824_int64
      if (present(traversal_words)) budget = traversal_words
      call capnp_deserialize_bytes(bytes, schema%cgr, err, &
                                   traversal_words=budget, depth_limit=256)
      if (err /= CAPNP_OK) then
         call capnp_dyn_free(schema)
         return
      end if
      root = capnp_root(schema%cgr, err)
      if (err /= CAPNP_OK) then
         call capnp_dyn_free(schema)
         return
      end if
      l = cgr_nodes(root, err)
      if (err /= CAPNP_OK) then
         call capnp_dyn_free(schema)
         return
      end if
      n = capnp_list_len(l)
      if (.not. wire_count_ok(l, n)) then
         err = CAPNP_ERR_ALLOC
         call capnp_dyn_free(schema)
         return
      end if
      allocate (schema%nodes(n), stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         call capnp_dyn_free(schema)
         return
      end if
      do i = 1_int64, n
         schema%nodes(i) = capnp_list_get_struct(l, int(i - 1), err)
         if (err /= CAPNP_OK) then
            call capnp_dyn_free(schema)
            return
         end if
      end do
      call dyn_validate_nodes(schema, err)
      if (err /= CAPNP_OK) then
         call capnp_dyn_free(schema)
         return
      end if
      allocate (schema%field_plan, stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         call capnp_dyn_free(schema)
         return
      end if
      allocate (schema%field_plan%nodes(n), stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         call capnp_dyn_free(schema)
         return
      end if
      schema%loaded = .true.
   end subroutine capnp_dyn_load

   subroutine capnp_dyn_free(schema)
      type(capnp_dyn_schema_t), intent(inout) :: schema
      call capnp_message_free(schema%cgr)
      if (schema%ro_ready) call capnp_message_free(schema%ro_arena)
      schema%ro_ready = .false.
      schema%n_ro = 0
      if (allocated(schema%ro_node)) deallocate (schema%ro_node)
      if (allocated(schema%ro_slot)) deallocate (schema%ro_slot)
      if (allocated(schema%ro_fseg)) deallocate (schema%ro_fseg)
      if (allocated(schema%ro_foff)) deallocate (schema%ro_foff)
      if (allocated(schema%ro_view)) deallocate (schema%ro_view)
      if (allocated(schema%nodes)) deallocate (schema%nodes)
      schema%loaded = .false.
      schema%json_audited = .false.
      schema%json_audit_root = 0
      schema%json_audit_err = 0
      if (associated(schema%field_plan)) deallocate (schema%field_plan)
      schema%field_plan => null()
   end subroutine capnp_dyn_free

   !> A host array sized from a wire count. A reader charged a zero-size
   !> list one traversal word per element when it read the pointer, as C++
   !> amplifiedRead does, so its counts fit the configured budget. A
   !> builder has no budget.
   function wire_count_ok(p, n) result(ok)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: n
      logical :: ok
      if (n < 0_int64) then
         ok = .false.
         return
      end if
      ok = associated(p%msg) .or. n == 0_int64
   end function wire_count_ok

   !> Node index for a type name: an exact displayName match, or the
   !> part after the file prefix ('Person' finds
   !> 'schema/addressbook.capnp:Person'). Prefers NODE_STRUCT over other
   !> kinds when several names collide. 0 when absent.
   function capnp_dyn_find(schema, name, err) result(idx)
      type(capnp_dyn_schema_t), intent(in) :: schema
      character(len=*), intent(in) :: name
      integer, intent(out) :: err
      integer :: idx, fallback
      character(len=:), allocatable :: dn, leaf
      integer :: i, colon
      err = CAPNP_OK
      idx = 0
      fallback = 0
      if (.not. schema%loaded) then
         err = CAPNP_ERR_ARG
         return
      end if
      do i = 1, size(schema%nodes)
         call node_display_name(schema%nodes(i), dn, err)
         if (err /= CAPNP_OK) return
         leaf = dn
         colon = index(dn, ':')
         if (colon > 0) leaf = dn(colon + 1:)
         if (dn /= name .and. leaf /= name) cycle
         ! Prefer a struct node (the usual type lookup target).
         if (node_which(schema%nodes(i)) == NODE_STRUCT) then
            idx = i
            return
         end if
         if (fallback == 0) fallback = i
      end do
      idx = fallback
   end function capnp_dyn_find

   function dyn_node_by_id(schema, id) result(idx)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer(int64), intent(in) :: id
      integer :: idx, i
      idx = 0
      do i = 1, size(schema%nodes)
         if (node_id(schema%nodes(i)) == id) then
            idx = i
            return
         end if
      end do
   end function dyn_node_by_id

   function capnp_dyn_new_root(schema, idx, msg, err) result(p)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      type(capnp_message_t), intent(inout), target :: msg
      integer, intent(out) :: err
      type(capnp_ptr_t) :: p
      p = capnp_ptr_t()
      if (.not. schema%loaded) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (.not. allocated(schema%nodes)) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (idx < 1) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (idx > size(schema%nodes)) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (node_which(schema%nodes(idx)) /= NODE_STRUCT) then
         err = CAPNP_ERR_ARG
         return
      end if
      p = capnp_new_struct(msg, node_struct_data_words(schema%nodes(idx)), &
                           node_struct_pointer_count(schema%nodes(idx)), err)
      if (err == CAPNP_OK) then
         call capnp_set_root(msg, p, err)
         if (err == CAPNP_OK) p%schema_id = node_id(schema%nodes(idx))
      end if
   end function capnp_dyn_new_root

   !> The named field's schema entry within struct node idx; searches
   !> group members through their group nodes is NOT done here -- name
   !> lookup is per-node, matching the C++ DynamicStruct behaviour of
   !> addressing groups as fields.
   subroutine dyn_field(schema, idx, fname, f, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      character(len=*), intent(in) :: fname
      type(capnp_ptr_t), intent(out) :: f
      integer, intent(out) :: err
      type(capnp_ptr_t) :: fl
      character(len=:), allocatable :: nm
      integer(int64) :: i
      err = CAPNP_OK
      if (.not. schema%loaded) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (.not. allocated(schema%nodes)) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (idx < 1 .or. idx > size(schema%nodes)) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (node_which(schema%nodes(idx)) /= NODE_STRUCT) then
         err = CAPNP_ERR_ARG
         return
      end if
      fl = node_struct_fields(schema%nodes(idx), err)
      if (err /= CAPNP_OK) return
      do i = 0_int64, capnp_list_len(fl) - 1_int64
         f = capnp_list_get_struct(fl, int(i), err)
         if (err /= CAPNP_OK) return
         call field_name(f, nm, err)
         if (err /= CAPNP_OK) return
         if (nm == fname) return
      end do
      err = CAPNP_ERR_ARG
   end subroutine dyn_field

   function capnp_dyn_field_schema(schema, idx, fname, err) result(t)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      character(len=*), intent(in) :: fname
      integer, intent(out) :: err
      type(capnp_ptr_t) :: t, f
      t = capnp_ptr_t()
      call dyn_field(schema, idx, fname, f, err)
      if (err /= CAPNP_OK) return
      if (field_which(f) == FIELD_GROUP) then
         err = CAPNP_ERR_KIND
         return
      end if
      t = field_slot_type(f, err)
   end function capnp_dyn_field_schema

   !> parent is the brand of the type that holds t, as the client brand of
   !> SchemaLoader makeBranded. A scope that t inherits takes the parent's
   !> scope of that id, and a binding that names a parameter of an
   !> enclosing scope resolves against the parent. Without parent an
   !> inherited scope has no bindings, so its parameters are AnyPointer.
   subroutine capnp_dyn_load_brand(t, brand, err, parent)
      type(capnp_ptr_t), intent(in) :: t
      type(capnp_dyn_brand_t), intent(out) :: brand
      integer, intent(out) :: err
      type(capnp_dyn_brand_t), intent(in), optional :: parent
      type(capnp_ptr_t) :: raw, scopes, scope, bindings, binding
      integer(int64) :: i, j, nsc, nb, ns
      type(capnp_dyn_brand_scope_t), allocatable :: kept(:)
      integer :: stat, k
      err = CAPNP_OK
      if (allocated(brand%scopes)) deallocate (brand%scopes)
      if (t%kind /= CAPNP_PK_STRUCT) then
         err = CAPNP_ERR_KIND
         allocate (brand%scopes(0), stat=stat)
         if (stat /= 0) err = CAPNP_ERR_ALLOC
         return
      end if
      ! Brand is a pointer on struct, enum and interface only. Text, lists
      ! and anyPointer use that pointer for something else.
      select case (type_which(t))
      case (TYPE_STRUCT, TYPE_ENUM, TYPE_INTERFACE)
      case default
         err = CAPNP_ERR_KIND
         allocate (brand%scopes(0), stat=stat)
         if (stat /= 0) err = CAPNP_ERR_ALLOC
         return
      end select
      raw = type_brand(t, err)
      if (err /= CAPNP_OK) return
      if (raw%kind == CAPNP_PK_NULL) then
         allocate (brand%scopes(0), stat=stat)
         if (stat /= 0) err = CAPNP_ERR_ALLOC
         return
      end if
      scopes = brand_scopes(raw, err)
      if (err /= CAPNP_OK) return
      nsc = capnp_list_len(scopes)
      if (.not. wire_count_ok(scopes, nsc)) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      allocate (brand%scopes(nsc), stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      ns = 0_int64
      do i = 0_int64, nsc - 1_int64
         scope = capnp_list_get_struct(scopes, int(i), err)
         if (err /= CAPNP_OK) return
         ! SchemaLoader makeBranded skips a scope with an unknown tag.
         if (scope_which(scope) /= SCOPE_INHERIT .and. scope_which(scope) /= SCOPE_BIND) cycle
         ns = ns + 1_int64
         brand%scopes(ns)%id = scope_scope_id(scope)
         select case (scope_which(scope))
         case (SCOPE_INHERIT)
            brand%scopes(ns)%inherited = .true.
            k = 0
            if (present(parent)) k = dyn_brand_scope(parent, brand%scopes(ns)%id)
            if (k > 0) then
               brand%scopes(ns) = parent%scopes(k)
               if (.not. allocated(brand%scopes(ns)%bindings)) then
                  allocate (brand%scopes(ns)%bindings(0), stat=stat)
                  if (stat /= 0) then
                     err = CAPNP_ERR_ALLOC
                     return
                  end if
               end if
               do j = 1_int64, size(brand%scopes(ns)%bindings, kind=int64)
                  associate (b => brand%scopes(ns)%bindings(j))
                     if (.not. b%unbound .and. b%resolved_which /= -1) b%settled = .true.
                  end associate
               end do
               cycle
            end if
            allocate (brand%scopes(ns)%bindings(0), stat=stat)
            if (stat /= 0) then
               err = CAPNP_ERR_ALLOC
               return
            end if
            cycle
         case default
            brand%scopes(ns)%inherited = .false.
         end select
         bindings = scope_bindings(scope, err)
         if (err /= CAPNP_OK) return
         nb = capnp_list_len(bindings)
         if (.not. wire_count_ok(bindings, nb)) then
            err = CAPNP_ERR_ALLOC
            return
         end if
         allocate (brand%scopes(ns)%bindings(nb), stat=stat)
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            return
         end if
         do j = 0_int64, nb - 1_int64
            binding = capnp_list_get_struct(bindings, int(j), err)
            if (err /= CAPNP_OK) return
            ! An unknown binding tag reads as AnyPointer, like an unbound one.
            select case (binding_which(binding))
            case (BINDING_BOUND_TYPE)
               brand%scopes(ns)%bindings(j + 1)%unbound = .false.
               brand%scopes(ns)%bindings(j + 1)%type = binding_type(binding, err)
               if (err /= CAPNP_OK) return
               if (present(parent)) then
                  call dyn_resolve_type(parent, brand%scopes(ns)%bindings(j + 1)%type, 0, &
                                        brand%scopes(ns)%bindings(j + 1)%resolved_which, &
                                        brand%scopes(ns)%bindings(j + 1)%resolved_id, err)
                  if (err /= CAPNP_OK) return
                  brand%scopes(ns)%bindings(j + 1)%settled = &
                     brand%scopes(ns)%bindings(j + 1)%resolved_which /= -1
               end if
            case default
               brand%scopes(ns)%bindings(j + 1)%unbound = .true.
            end select
         end do
      end do
      if (ns < nsc) then
         allocate (kept(ns), stat=stat)
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            return
         end if
         kept = brand%scopes(1:ns)
         call move_alloc(kept, brand%scopes)
      end if
      if (.not. present(parent)) call dyn_resolve_brand(brand, err)
   end subroutine capnp_dyn_load_brand

   !> Index of the scope with this id in brand, or 0.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function dyn_brand_scope(brand, id) result(k)
      type(capnp_dyn_brand_t), intent(in) :: brand
      integer(int64), intent(in) :: id
      integer :: k, i
      k = 0
      if (.not. allocated(brand%scopes)) return
      do i = 1, size(brand%scopes)
         if (brand%scopes(i)%id == id) then
            k = i
            return
         end if
      end do
   end function dyn_brand_scope

   !> Fill resolved_which and resolved_id from each raw binding.
   subroutine dyn_resolve_brand(brand, err)
      type(capnp_dyn_brand_t), intent(inout) :: brand
      integer, intent(out) :: err
      ! A parameter inside a binding names the enclosing scope, so it is
      ! never resolved against this brand. TestGenerics(Bar, Foo) inside
      ! TestGenerics would otherwise loop.
      type(capnp_dyn_brand_t) :: outer
      integer :: i, j
      err = CAPNP_OK
      if (.not. allocated(brand%scopes)) return
      do i = 1, size(brand%scopes)
         if (.not. allocated(brand%scopes(i)%bindings)) cycle
         do j = 1, size(brand%scopes(i)%bindings)
            if (brand%scopes(i)%bindings(j)%unbound) cycle
            call dyn_resolve_type(outer, brand%scopes(i)%bindings(j)%type, 0, &
                                  brand%scopes(i)%bindings(j)%resolved_which, &
                                  brand%scopes(i)%bindings(j)%resolved_id, err)
            if (err /= CAPNP_OK) return
         end do
      end do
   end subroutine dyn_resolve_brand

   !> Resolve one type, following a parameter to another scope in brand.
   recursive subroutine dyn_resolve_type(brand, t, depth, which, id, err)
      type(capnp_dyn_brand_t), intent(in) :: brand
      type(capnp_ptr_t), intent(in) :: t
      integer, intent(in) :: depth
      integer, intent(out) :: which
      integer(int64), intent(out) :: id
      integer, intent(out) :: err
      type(capnp_ptr_t) :: et
      integer :: ew
      which = -1
      id = 0_int64
      err = CAPNP_OK
      if (depth > SCHEMA_WALK_LIMIT) then
         err = CAPNP_ERR_DEPTH
         return
      end if
      if (t%kind == CAPNP_PK_NULL) return
      which = type_which(t)
      ! A discriminant with no arm is unset. Leaving the raw tag (anyPointer
      ! is 18) would claim a member that is not active.
      if (which < TYPE_VOID .or. which > TYPE_ANY_POINTER) then
         which = -1
         return
      end if
      select case (which)
      case (TYPE_STRUCT, TYPE_ENUM, TYPE_INTERFACE)
         id = type_type_id(t)
      case (TYPE_LIST)
         et = type_list_element(t, err)
         if (err /= CAPNP_OK) return
         ! The element may itself be a parameter of this brand.
         call dyn_resolve_type(brand, et, depth + 1, ew, id, err)
         if (err /= CAPNP_OK) return
         which = TYPE_LIST
         if (ew /= TYPE_STRUCT .and. ew /= TYPE_ENUM .and. ew /= TYPE_INTERFACE) id = 0_int64
      case (TYPE_ANY_POINTER)
         call dyn_resolve_anyptr(brand, t, depth, which, id, err)
      end select
   end subroutine dyn_resolve_type

   !> An anyPointer parameter with no binding, an unknown scope, or an
   !> index past the binding list stays AnyPointer. That is what the C++
   !> schema loader returns, so a type parameter added later does not
   !> break an older brand. Only an anyPointer arm that is not one of the
   !> three legal arms, or an unconstrained tag outside its range, is unset.
   recursive subroutine dyn_resolve_anyptr(brand, t, depth, which, id, err)
      type(capnp_dyn_brand_t), intent(in) :: brand
      type(capnp_ptr_t), intent(in) :: t
      integer, intent(in) :: depth
      integer, intent(inout) :: which
      integer(int64), intent(inout) :: id
      integer, intent(out) :: err
      integer :: aw, uw, i, idx
      err = CAPNP_OK
      aw = type_anyptr_which(t)
      select case (aw)
      case (ANYPTR_UNCONSTRAINED)
         uw = type_uncon_which(t)
         if (uw < UNCON_ANY .or. uw > UNCON_CAPABILITY) which = -1
      case (ANYPTR_IMPLICIT)
      case (ANYPTR_PARAMETER)
         if (.not. allocated(brand%scopes)) then
            which = TYPE_ANY_POINTER
            id = 0_int64
            return
         end if
         idx = type_param_index(t) + 1
         do i = 1, size(brand%scopes)
            if (brand%scopes(i)%inherited) cycle
            if (brand%scopes(i)%id /= type_param_scope_id(t)) cycle
            if (.not. allocated(brand%scopes(i)%bindings)) then
               which = TYPE_ANY_POINTER
               id = 0_int64
               return
            end if
            if (idx < 1 .or. idx > size(brand%scopes(i)%bindings)) then
               which = TYPE_ANY_POINTER
               id = 0_int64
               return
            end if
            if (brand%scopes(i)%bindings(idx)%unbound) then
               which = TYPE_ANY_POINTER
               id = 0_int64
               return
            end if
            if (brand%scopes(i)%bindings(idx)%settled) then
               which = brand%scopes(i)%bindings(idx)%resolved_which
               id = brand%scopes(i)%bindings(idx)%resolved_id
               return
            end if
            call dyn_resolve_type(brand, brand%scopes(i)%bindings(idx)%type, &
                                  depth + 1, which, id, err)
            return
         end do
         which = TYPE_ANY_POINTER
         id = 0_int64
      case default
         which = -1
      end select
   end subroutine dyn_resolve_anyptr

   !> CAPNP_ERR_BOUNDS when p was bound to an older message generation.
   subroutine dyn_reject_stale(p, err)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(out) :: err
      err = CAPNP_OK
      if (.not. associated(p%msg)) return
      if (p%live_gen /= p%msg%live_gen) err = CAPNP_ERR_BOUNDS
   end subroutine dyn_reject_stale

   !> Zero one slot. Wire zero reads back as the field's default.
   subroutine dyn_zero_slot(p, f, err)
      type(capnp_ptr_t), intent(in) :: p, f
      integer, intent(out) :: err
      type(capnp_ptr_t) :: t, nil
      integer(int64) :: off
      err = CAPNP_OK
      t = field_slot_type(f, err)
      if (err /= CAPNP_OK) return
      off = field_slot_offset(f)
      nil = capnp_ptr_t()
      select case (type_which(t))
      case (TYPE_VOID)
      case (TYPE_BOOL)
         call capnp_set_bool(p, off, .false., err)
      case (TYPE_INT8)
         call capnp_set_i8(p, off, 0_int8, err)
      case (TYPE_UINT8)
         call capnp_set_u8(p, off, 0_int16, err)
      case (TYPE_INT16)
         call capnp_set_i16(p, off*2_int64, 0_int16, err)
      case (TYPE_UINT16, TYPE_ENUM)
         call capnp_set_u16(p, off*2_int64, 0_int32, err)
      case (TYPE_INT32)
         call capnp_set_i32(p, off*4_int64, 0_int32, err)
      case (TYPE_UINT32)
         call capnp_set_u32(p, off*4_int64, 0_int64, err)
      case (TYPE_INT64, TYPE_UINT64)
         call capnp_set_i64(p, off*8_int64, 0_int64, err)
      case (TYPE_FLOAT32)
         call capnp_set_f32(p, off*4_int64, 0.0_real32, err)
      case (TYPE_FLOAT64)
         call capnp_set_f64(p, off*8_int64, 0.0_real64, err)
      case (TYPE_TEXT, TYPE_DATA, TYPE_LIST, TYPE_STRUCT, TYPE_INTERFACE, TYPE_ANY_POINTER)
         call capnp_setp(p, int(off), nil, err)
      end select
   end subroutine dyn_zero_slot

   !> Zero every slot and inner union discriminant of a struct or group,
   !> including nested groups. Without all_arms, union arms other than
   !> discriminant 0 keep their bits, as dynamic.c++ clear (978-991) does.
   recursive subroutine dyn_clear_slots(schema, idx, p, depth, all_arms, err)
      use capnp_union, only: capnp_set_which
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: depth
      logical, intent(in) :: all_arms
      integer, intent(out) :: err
      type(capnp_ptr_t) :: fl, f
      integer(int64) :: i
      err = CAPNP_OK
      if (depth > SCHEMA_WALK_LIMIT) then
         err = CAPNP_ERR_DEPTH
         return
      end if
      if (idx < 1 .or. idx > size(schema%nodes)) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (node_struct_discriminant_count(schema%nodes(idx)) > 0) then
         call capnp_set_which(p, int(node_struct_discriminant_offset(schema%nodes(idx))), 0, err)
         if (err /= CAPNP_OK) return
      end if
      fl = node_struct_fields(schema%nodes(idx), err)
      if (err /= CAPNP_OK) return
      do i = 0_int64, capnp_list_len(fl) - 1_int64
         f = capnp_list_get_struct(fl, int(i), err)
         if (err /= CAPNP_OK) return
         if (.not. all_arms .and. field_discriminant(f) /= NO_DISCRIMINANT .and. &
             field_discriminant(f) /= 0) cycle
         call dyn_clear_field(schema, p, f, depth, all_arms, err)
         if (err /= CAPNP_OK) return
      end do
   end subroutine dyn_clear_slots

   recursive subroutine dyn_clear_field(schema, p, f, depth, all_arms, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      type(capnp_ptr_t), intent(in) :: p, f
      integer, intent(in) :: depth
      logical, intent(in) :: all_arms
      integer, intent(out) :: err
      integer :: gidx
      err = CAPNP_OK
      if (field_which(f) == FIELD_GROUP) then
         gidx = dyn_node_by_id(schema, field_group_type_id(f))
         if (gidx == 0) then
            err = CAPNP_ERR_ARG
            return
         end if
         call dyn_clear_slots(schema, gidx, p, depth + 1, all_arms, err)
         return
      end if
      call dyn_zero_slot(p, f, err)
   end subroutine dyn_clear_field

   !> Zero the union arm currently selected, before the discriminant moves.
   subroutine dyn_clear_arm(schema, idx, p, disc, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: disc
      integer, intent(out) :: err
      type(capnp_ptr_t) :: fl, f
      integer(int64) :: i
      err = CAPNP_OK
      fl = node_struct_fields(schema%nodes(idx), err)
      if (err /= CAPNP_OK) return
      do i = 0_int64, capnp_list_len(fl) - 1_int64
         f = capnp_list_get_struct(fl, int(i), err)
         if (err /= CAPNP_OK) return
         if (field_discriminant(f) /= disc) cycle
         call dyn_clear_field(schema, p, f, 0, .true., err)
         return
      end do
   end subroutine dyn_clear_arm

   subroutine dyn_select_field(schema, idx, p, f, err)
      use capnp_union, only: capnp_set_which, capnp_which
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      type(capnp_ptr_t), intent(in) :: p, f
      integer, intent(out) :: err
      integer :: disc, old, off
      err = CAPNP_OK
      disc = field_discriminant(f)
      if (disc == NO_DISCRIMINANT) return
      if (node_struct_discriminant_count(schema%nodes(idx)) <= 0) then
         err = CAPNP_ERR_KIND
         return
      end if
      off = int(node_struct_discriminant_offset(schema%nodes(idx)))
      old = capnp_which(p, off)
      ! capnp_dyn_select zeroes the previous member. The arm being
      ! selected is left alone so the write that follows can fill it.
      if (old /= disc) then
         call dyn_clear_arm(schema, idx, p, old, err)
         if (err /= CAPNP_OK) return
      end if
      call capnp_set_which(p, off, disc, err)
   end subroutine dyn_select_field

   !> dynamic.c++ setInUnion (163-171): a union member writes its
   !> discriminant and nothing else. The previous arm's bits stay.
   subroutine dyn_set_in_union(schema, idx, p, f, err)
      use capnp_union, only: capnp_set_which
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      type(capnp_ptr_t), intent(in) :: p, f
      integer, intent(out) :: err
      integer :: disc
      err = CAPNP_OK
      disc = field_discriminant(f)
      if (disc == NO_DISCRIMINANT) return
      if (node_struct_discriminant_count(schema%nodes(idx)) <= 0) then
         err = CAPNP_ERR_KIND
         return
      end if
      call capnp_set_which(p, int(node_struct_discriminant_offset(schema%nodes(idx))), disc, err)
   end subroutine dyn_set_in_union

   !> Reject a typed write with code. dynamic.c++ Builder::set (509-528)
   !> calls setInUnion before as<T>() can throw, so a union member still
   !> becomes the active arm. Like setInUnion, only the discriminant is
   !> written: no arm is cleared and no value is stored.
   subroutine dyn_reject_set(schema, idx, p, f, code, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      type(capnp_ptr_t), intent(in) :: p, f
      integer, intent(in) :: code
      integer, intent(out) :: err
      integer :: werr
      err = code
      call dyn_set_in_union(schema, idx, p, f, werr)
   end subroutine dyn_reject_set

   !> Handle checks an init runs before it selects the arm. C++ has no
   !> Reader::init: a reader, a frozen view or a handle without a message
   !> writes nothing and returns CAPNP_ERR_KIND when the field is not of
   !> type want, CAPNP_ERR_ARG otherwise.
   subroutine dyn_init_target(schema, idx, p, f, t, want, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx, want
      type(capnp_ptr_t), intent(in) :: p, f, t
      integer, intent(out) :: err
      integer(int64) :: doff
      logical :: ro
      err = CAPNP_OK
      ro = p%frozen .or. .not. associated(p%msg)
      if (.not. ro) ro = .not. p%msg%is_builder
      if (ro) then
         err = CAPNP_ERR_ARG
         if (field_which(f) == FIELD_GROUP .or. type_which(t) /= want) err = CAPNP_ERR_KIND
         return
      end if
      if (p%kind /= CAPNP_PK_STRUCT) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (field_discriminant(f) == NO_DISCRIMINANT) return
      if (node_struct_discriminant_count(schema%nodes(idx)) <= 0) then
         err = CAPNP_ERR_KIND
         return
      end if
      doff = node_struct_discriminant_offset(schema%nodes(idx))
      if (doff < 0_int64 .or. doff*2_int64 + 2_int64 > int(p%dwords, int64)*8_int64) then
         err = CAPNP_ERR_BOUNDS
      end if
   end subroutine dyn_init_target

   !> A field that sits past the data section reads as the default.
   !> A field inside the claimed section needs a struct whose bytes are
   !> in a segment. layout.h StructReader::getDataField (1098) returns
   !> zero past dataSize, and layout.c++ (800) rejects a struct that does
   !> not lie in its segment.
   subroutine dyn_bits_readable(p, bit_off, bit_len, err)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: bit_off, bit_len
      integer, intent(out) :: err
      integer(int64) :: bits, byte_off, nbytes
      err = CAPNP_OK
      if (p%kind /= CAPNP_PK_NULL .and. p%kind /= CAPNP_PK_STRUCT) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (bit_off < 0_int64 .or. bit_len < 0_int64) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (p%dbits >= 0_int64) then
         bits = p%dbits
      else
         bits = int(p%dwords, int64)*64_int64
      end if
      if (bit_len == 0_int64 .or. bit_off + bit_len > bits) return
      if (.not. associated(p%msg)) then
         err = CAPNP_ERR_KIND
         return
      end if
      call capnp_message_table(p%msg, capnp__s1)
      if (.not. associated(capnp__s1) .or. p%seg < 1 .or. p%seg > p%msg%nsegs) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      byte_off = p%off + bit_off/8_int64
      nbytes = (bit_off + bit_len + 7_int64)/8_int64 - bit_off/8_int64
      call capnp_message_table(p%msg, capnp__s1)
      if (p%off < 0_int64 .or. byte_off < 0_int64 .or. byte_off + nbytes > capnp__s1(p%seg)%len) err = CAPNP_ERR_BOUNDS
   end subroutine dyn_bits_readable

   !> A pointer field beyond a struct's pointer section is null. A field
   !> inside that section must name bytes in a message segment.
   subroutine dyn_pointer_readable(p, slot, err)
      type(capnp_segment_t), pointer :: capnp__s1(:)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(in) :: slot
      integer, intent(out) :: err
      integer(int64) :: byte_off
      err = CAPNP_OK
      if (p%kind == CAPNP_PK_NULL) return
      if (p%kind /= CAPNP_PK_STRUCT) then
         err = CAPNP_ERR_KIND
         return
      end if
      if (slot < 0) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (slot >= p%pwords) return
      if (.not. associated(p%msg)) then
         err = CAPNP_ERR_KIND
         return
      end if
      call capnp_message_table(p%msg, capnp__s1)
      if (.not. associated(capnp__s1) .or. p%seg < 1 .or. p%seg > p%msg%nsegs) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      byte_off = p%off + int(p%dwords + slot, int64)*8_int64
      call capnp_message_table(p%msg, capnp__s1)
      if (p%off < 0_int64 .or. byte_off < 0_int64 .or. byte_off + 8_int64 > capnp__s1(p%seg)%len) err = CAPNP_ERR_BOUNDS
   end subroutine dyn_pointer_readable

   !> C++ DynamicStruct::get rejects a union arm that is not selected.
   subroutine dyn_require_active(schema, idx, p, f, err)
      use capnp_union, only: capnp_which
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      type(capnp_ptr_t), intent(in) :: p, f
      integer, intent(out) :: err
      integer :: disc, off
      err = CAPNP_OK
      disc = field_discriminant(f)
      if (disc == NO_DISCRIMINANT) return
      if (idx < 1 .or. idx > size(schema%nodes)) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (node_struct_discriminant_count(schema%nodes(idx)) <= 0) then
         err = CAPNP_ERR_KIND
         return
      end if
      off = int(node_struct_discriminant_offset(schema%nodes(idx)))
      call dyn_bits_readable(p, int(off, int64)*16_int64, 16_int64, err)
      if (err /= CAPNP_OK) return
      if (capnp_which(p, off) /= disc) err = CAPNP_ERR_KIND
   end subroutine dyn_require_active

   subroutine dyn_annotations(list, annotations, err)
      type(capnp_ptr_t), intent(in) :: list
      type(capnp_dyn_annotation_t), allocatable, intent(out) :: annotations(:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: a
      integer(int64) :: i, n
      integer :: stat
      err = CAPNP_OK
      n = capnp_list_len(list)
      if (.not. wire_count_ok(list, n)) then
         err = CAPNP_ERR_ALLOC
         allocate (annotations(0), stat=stat)
         return
      end if
      allocate (annotations(n), stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      do i = 0_int64, n - 1_int64
         a = capnp_list_get_struct(list, int(i), err)
         if (err /= CAPNP_OK) return
         annotations(i + 1)%id = annotation_id(a)
         annotations(i + 1)%value = annotation_value(a, err)
         if (err /= CAPNP_OK) return
         annotations(i + 1)%brand = annotation_brand(a, err)
         if (err /= CAPNP_OK) return
      end do
   end subroutine dyn_annotations

   !> Annotations applied directly to a schema node, including files, types,
   !> constants, interfaces, and annotation declarations.
   subroutine capnp_dyn_node_annotations(schema, idx, annotations, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      type(capnp_dyn_annotation_t), allocatable, intent(out) :: annotations(:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: list
      if (.not. schema%loaded) then
         err = CAPNP_ERR_ARG
         allocate (annotations(0))
         return
      end if
      if (.not. allocated(schema%nodes)) then
         err = CAPNP_ERR_ARG
         allocate (annotations(0))
         return
      end if
      if (idx < 1) then
         err = CAPNP_ERR_ARG
         allocate (annotations(0))
         return
      end if
      if (idx > size(schema%nodes)) then
         err = CAPNP_ERR_ARG
         allocate (annotations(0))
         return
      end if
      list = node_annotations(schema%nodes(idx), err)
      if (err /= CAPNP_OK) then
         allocate (annotations(0))
         return
      end if
      call dyn_annotations(list, annotations, err)
   end subroutine capnp_dyn_node_annotations

   !> Annotations applied to a named struct field, including group fields.
   subroutine capnp_dyn_field_annotations(schema, idx, fname, annotations, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      character(len=*), intent(in) :: fname
      type(capnp_dyn_annotation_t), allocatable, intent(out) :: annotations(:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: f, list
      call dyn_field(schema, idx, fname, f, err)
      if (err /= CAPNP_OK) then
         allocate (annotations(0))
         return
      end if
      list = field_annotations(f, err)
      if (err /= CAPNP_OK) then
         allocate (annotations(0))
         return
      end if
      call dyn_annotations(list, annotations, err)
   end subroutine capnp_dyn_field_annotations

   !> Annotations applied to an enumerant selected by its schema name.
   subroutine capnp_dyn_enumerant_annotations(schema, idx, name, annotations, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      character(len=*), intent(in) :: name
      type(capnp_dyn_annotation_t), allocatable, intent(out) :: annotations(:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: enums, en, list
      character(len=:), allocatable :: ename
      integer(int64) :: i
      if (.not. schema%loaded) then
         err = CAPNP_ERR_ARG
         allocate (annotations(0))
         return
      end if
      if (.not. allocated(schema%nodes)) then
         err = CAPNP_ERR_ARG
         allocate (annotations(0))
         return
      end if
      if (idx < 1) then
         err = CAPNP_ERR_ARG
         allocate (annotations(0))
         return
      end if
      if (idx > size(schema%nodes)) then
         err = CAPNP_ERR_ARG
         allocate (annotations(0))
         return
      end if
      if (node_which(schema%nodes(idx)) /= NODE_ENUM) then
         err = CAPNP_ERR_ARG
         allocate (annotations(0))
         return
      end if
      enums = node_enumerants(schema%nodes(idx), err)
      if (err /= CAPNP_OK) then
         allocate (annotations(0))
         return
      end if
      do i = 0_int64, capnp_list_len(enums) - 1_int64
         en = capnp_list_get_struct(enums, int(i), err)
         if (err /= CAPNP_OK) exit
         call enumerant_name(en, ename, err)
         if (err /= CAPNP_OK) exit
         if (ename /= name) cycle
         list = enumerant_annotations(en, err)
         if (err == CAPNP_OK) call dyn_annotations(list, annotations, err)
         return
      end do
      if (.not. allocated(annotations)) allocate (annotations(0))
      if (err == CAPNP_OK) err = CAPNP_ERR_ARG
   end subroutine capnp_dyn_enumerant_annotations

   !> Annotations applied to an interface method selected by its schema name.
   subroutine capnp_dyn_method_annotations(schema, idx, name, annotations, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      character(len=*), intent(in) :: name
      type(capnp_dyn_annotation_t), allocatable, intent(out) :: annotations(:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: methods, method, list
      character(len=:), allocatable :: mname
      integer(int64) :: i
      if (.not. schema%loaded) then
         err = CAPNP_ERR_ARG
         allocate (annotations(0))
         return
      end if
      if (.not. allocated(schema%nodes)) then
         err = CAPNP_ERR_ARG
         allocate (annotations(0))
         return
      end if
      if (idx < 1) then
         err = CAPNP_ERR_ARG
         allocate (annotations(0))
         return
      end if
      if (idx > size(schema%nodes)) then
         err = CAPNP_ERR_ARG
         allocate (annotations(0))
         return
      end if
      if (node_which(schema%nodes(idx)) /= NODE_INTERFACE) then
         err = CAPNP_ERR_ARG
         allocate (annotations(0))
         return
      end if
      methods = node_interface_methods(schema%nodes(idx), err)
      if (err /= CAPNP_OK) then
         allocate (annotations(0))
         return
      end if
      do i = 0_int64, capnp_list_len(methods) - 1_int64
         method = capnp_list_get_struct(methods, int(i), err)
         if (err /= CAPNP_OK) exit
         call method_name(method, mname, err)
         if (err /= CAPNP_OK) exit
         if (mname /= name) cycle
         list = method_annotations(method, err)
         if (err == CAPNP_OK) call dyn_annotations(list, annotations, err)
         return
      end do
      if (.not. allocated(annotations)) allocate (annotations(0))
      if (err == CAPNP_OK) err = CAPNP_ERR_ARG
   end subroutine capnp_dyn_method_annotations

   !> Wire type tag (TYPE_*) of a named field; TYPE_STRUCT for groups.
   !> `brand`, when present, follows parameter bindings, including a
   !> parameter used as a list element. `resolved_id` is the struct,
   !> enum or interface id after that walk, or 0.
   function capnp_dyn_field_type(schema, idx, fname, err, brand, resolved_id) result(tw)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      character(len=*), intent(in) :: fname
      integer, intent(out) :: err
      type(capnp_dyn_brand_t), intent(in), optional :: brand
      integer(int64), intent(out), optional :: resolved_id
      integer :: tw
      integer(int64) :: rid
      type(capnp_ptr_t) :: f, t
      tw = -1
      rid = 0_int64
      call dyn_field(schema, idx, fname, f, err)
      if (err /= CAPNP_OK) return
      if (field_which(f) == FIELD_GROUP) then
         tw = TYPE_STRUCT
         if (present(resolved_id)) resolved_id = 0_int64
         return
      end if
      t = field_slot_type(f, err)
      if (err /= CAPNP_OK) return
      if (present(brand)) then
         call dyn_resolve_type(brand, t, 0, tw, rid, err)
      else
         tw = type_which(t)
         if (tw == TYPE_STRUCT .or. tw == TYPE_ENUM .or. tw == TYPE_INTERFACE) rid = type_type_id(t)
      end if
      if (present(resolved_id)) resolved_id = rid
   end function capnp_dyn_field_type

   !> Integer-family read (ints, uints, enum), widened to int64, with
   !> the schema default applied.
   function capnp_dyn_get_int(schema, idx, p, fname, err) result(v)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      type(capnp_ptr_t), intent(in) :: p
      character(len=*), intent(in) :: fname
      integer, intent(out) :: err
      integer(int64) :: v
      type(capnp_ptr_t) :: f, t, dv
      integer(int64) :: off
      v = 0_int64
      call dyn_field(schema, idx, fname, f, err)
      if (err /= CAPNP_OK) return
      call dyn_require_active(schema, idx, p, f, err)
      if (err /= CAPNP_OK) return
      t = field_slot_type(f, err)
      if (err /= CAPNP_OK) return
      dv = field_slot_default(f, err)
      if (err /= CAPNP_OK) return
      off = field_slot_offset(f)
      select case (type_which(t))
      case (TYPE_INT8)
         call dyn_bits_readable(p, off*8_int64, 8_int64, err)
         if (err /= CAPNP_OK) return
         v = int(capnp_get_i8(p, off, default=int(value_i8(dv), int8)), int64)
      case (TYPE_UINT8)
         call dyn_bits_readable(p, off*8_int64, 8_int64, err)
         if (err /= CAPNP_OK) return
         v = int(capnp_get_u8(p, off, default=value_u8(dv)), int64)
      case (TYPE_INT16)
         call dyn_bits_readable(p, off*16_int64, 16_int64, err)
         if (err /= CAPNP_OK) return
         v = int(capnp_get_i16(p, off*2_int64, default=value_i16(dv)), int64)
      case (TYPE_UINT16, TYPE_ENUM)
         call dyn_bits_readable(p, off*16_int64, 16_int64, err)
         if (err /= CAPNP_OK) return
         v = int(capnp_get_u16(p, off*2_int64, default=value_u16(dv)), int64)
      case (TYPE_INT32)
         call dyn_bits_readable(p, off*32_int64, 32_int64, err)
         if (err /= CAPNP_OK) return
         v = int(capnp_get_i32(p, off*4_int64, default=value_i32(dv)), int64)
      case (TYPE_UINT32)
         call dyn_bits_readable(p, off*32_int64, 32_int64, err)
         if (err /= CAPNP_OK) return
         v = capnp_get_u32(p, off*4_int64, default=value_u32(dv))
      case (TYPE_INT64, TYPE_UINT64)
         call dyn_bits_readable(p, off*64_int64, 64_int64, err)
         if (err /= CAPNP_OK) return
         v = capnp_get_i64(p, off*8_int64, default=value_i64(dv))
      case default
         err = CAPNP_ERR_KIND
      end select
   end function capnp_dyn_get_int

   function capnp_dyn_get_f64(schema, idx, p, fname, err) result(v)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      type(capnp_ptr_t), intent(in) :: p
      character(len=*), intent(in) :: fname
      integer, intent(out) :: err
      real(real64) :: v
      type(capnp_ptr_t) :: f, t, dv
      integer(int64) :: off
      v = 0.0_real64
      call dyn_field(schema, idx, fname, f, err)
      if (err /= CAPNP_OK) return
      call dyn_require_active(schema, idx, p, f, err)
      if (err /= CAPNP_OK) return
      t = field_slot_type(f, err)
      if (err /= CAPNP_OK) return
      dv = field_slot_default(f, err)
      if (err /= CAPNP_OK) return
      off = field_slot_offset(f)
      select case (type_which(t))
      case (TYPE_FLOAT32)
         call dyn_bits_readable(p, off*32_int64, 32_int64, err)
         if (err /= CAPNP_OK) return
         v = real(capnp_get_f32(p, off*4_int64, default=value_f32(dv)), real64)
      case (TYPE_FLOAT64)
         call dyn_bits_readable(p, off*64_int64, 64_int64, err)
         if (err /= CAPNP_OK) return
         v = capnp_get_f64(p, off*8_int64, default=value_f64(dv))
      case default
         err = CAPNP_ERR_KIND
      end select
   end function capnp_dyn_get_f64

   function capnp_dyn_get_bool(schema, idx, p, fname, err) result(v)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      type(capnp_ptr_t), intent(in) :: p
      character(len=*), intent(in) :: fname
      integer, intent(out) :: err
      logical :: v
      type(capnp_ptr_t) :: f, t, dv
      v = .false.
      call dyn_field(schema, idx, fname, f, err)
      if (err /= CAPNP_OK) return
      call dyn_require_active(schema, idx, p, f, err)
      if (err /= CAPNP_OK) return
      t = field_slot_type(f, err)
      if (err /= CAPNP_OK) return
      if (type_which(t) /= TYPE_BOOL) then
         err = CAPNP_ERR_KIND
         return
      end if
      dv = field_slot_default(f, err)
      if (err /= CAPNP_OK) return
      call dyn_bits_readable(p, field_slot_offset(f), 1_int64, err)
      if (err /= CAPNP_OK) return
      v = capnp_get_bool(p, field_slot_offset(f), default=value_bool(dv))
   end function capnp_dyn_get_bool

   subroutine capnp_dyn_get_text(schema, idx, p, fname, s, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      type(capnp_ptr_t), intent(in) :: p
      character(len=*), intent(in) :: fname
      character(len=:), allocatable, intent(out) :: s
      integer, intent(out) :: err
      type(capnp_ptr_t) :: f, t, dv, q
      call dyn_field(schema, idx, fname, f, err)
      if (err /= CAPNP_OK) return
      call dyn_require_active(schema, idx, p, f, err)
      if (err /= CAPNP_OK) return
      t = field_slot_type(f, err)
      if (err /= CAPNP_OK) return
      if (type_which(t) /= TYPE_TEXT) then
         err = CAPNP_ERR_KIND
         return
      end if
      call dyn_pointer_readable(p, int(field_slot_offset(f)), err)
      if (err /= CAPNP_OK) return
      q = capnp_getp(p, int(field_slot_offset(f)), err)
      if (err /= CAPNP_OK) return
      if (q%kind /= CAPNP_PK_NULL) then
         call capnp_get_text(p, int(field_slot_offset(f)), s, err)
         return
      end if
      dv = field_slot_default(f, err)
      if (err /= CAPNP_OK) return
      call dyn_store_blob_default(p, int(field_slot_offset(f)), dv, 1_int64, err)
      if (err /= CAPNP_OK) return
      call value_text(dv, s, err)
   end subroutine capnp_dyn_get_text

   subroutine capnp_dyn_get_data(schema, idx, p, fname, bytes, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      type(capnp_ptr_t), intent(in) :: p
      character(len=*), intent(in) :: fname
      integer(int8), allocatable, intent(out) :: bytes(:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: f, t, dv, q
      call dyn_field(schema, idx, fname, f, err)
      if (err /= CAPNP_OK) return
      call dyn_require_active(schema, idx, p, f, err)
      if (err /= CAPNP_OK) return
      t = field_slot_type(f, err)
      if (err /= CAPNP_OK) return
      if (type_which(t) /= TYPE_DATA) then
         err = CAPNP_ERR_KIND
         allocate (bytes(0:-1))
         return
      end if
      call dyn_pointer_readable(p, int(field_slot_offset(f)), err)
      if (err /= CAPNP_OK) return
      q = capnp_getp(p, int(field_slot_offset(f)), err)
      if (err /= CAPNP_OK) return
      if (q%kind /= CAPNP_PK_NULL) then
         call capnp_get_data(p, int(field_slot_offset(f)), bytes, err)
         return
      end if
      dv = field_slot_default(f, err)
      if (err /= CAPNP_OK) return
      call dyn_store_blob_default(p, int(field_slot_offset(f)), dv, 0_int64, err)
      if (err /= CAPNP_OK) return
      call value_data(dv, bytes, err)
   end subroutine capnp_dyn_get_data

   !> Resolved pointer field (Text, Data, List, struct, anyPointer). For
   !> groups the parent handle itself addresses the members, so groups
   !> return p unchanged.
   !>
   !> Reader pointer lookups store one cached copy of each defaulted field on the schema.
   !> schema is therefore intent(inout). A routine that only holds the
   !> schema as intent(in) cannot call this, nor capnp_dyn_get_any_struct
   !> or capnp_dyn_get_any_list, which share the same cache.
   !>
   !> A pointer whose wire kind does not fit the field type is
   !> CAPNP_ERR_KIND, where layout.c++ readStructPointer, readListPointer,
   !> readTextPointer, readDataPointer and readCapabilityPointer throw.
   !> An interface field takes only a capability word in the slot itself,
   !> because readCapabilityPointer does not follow a far pointer.
   !> cap_count, when present, is the size of the message's capability
   !> table, and a capability index outside it is CAPNP_ERR_KIND.
   function capnp_dyn_getp(schema, idx, p, fname, err, cap_count) result(q)
      type(capnp_dyn_schema_t), intent(inout) :: schema
      integer, intent(in) :: idx
      type(capnp_ptr_t), intent(in) :: p
      character(len=*), intent(in) :: fname
      integer, intent(out) :: err
      integer(int64), intent(in), optional :: cap_count
      type(capnp_ptr_t) :: q
      type(capnp_ptr_t) :: f, t, dv
      q = capnp_ptr_t()
      call dyn_field(schema, idx, fname, f, err)
      if (err /= CAPNP_OK) return
      call dyn_require_active(schema, idx, p, f, err)
      if (err /= CAPNP_OK) return
      if (field_which(f) == FIELD_GROUP) then
         if (p%kind /= CAPNP_PK_NULL .and. p%kind /= CAPNP_PK_STRUCT) then
            err = CAPNP_ERR_KIND
            return
         end if
         q = p
         return
      end if
      t = field_slot_type(f, err)
      if (err /= CAPNP_OK) return
      select case (type_which(t))
      case (TYPE_TEXT, TYPE_DATA, TYPE_LIST, TYPE_STRUCT, TYPE_INTERFACE, TYPE_ANY_POINTER)
      case default
         err = CAPNP_ERR_KIND
         return
      end select
      call dyn_pointer_readable(p, int(field_slot_offset(f)), err)
      if (err /= CAPNP_OK) return
      if (type_which(t) == TYPE_INTERFACE) then
         q = capnp_getp_cap(p, int(field_slot_offset(f)), err)
      else
         q = capnp_getp(p, int(field_slot_offset(f)), err)
      end if
      if (err /= CAPNP_OK) return
      if (q%kind /= CAPNP_PK_NULL) then
         call dyn_wire_fits(t, q, err, cap_count)
         if (err /= CAPNP_OK) then
            q = capnp_ptr_t()
            return
         end if
         call dyn_tag_value(t, q)
         return
      end if
      dv = field_slot_default(f, err)
      if (err /= CAPNP_OK) return
      q = value_pointer(dv, err)
      if (err /= CAPNP_OK) return
      ! The default object lives in the schema message. A reader gets a
      ! frozen view of one cached copy of this field. A builder copies
      ! into its own message, as the C++ runtime does, so a write cannot
      ! change later defaults. A frozen view is read-only, so it reads as
      ! a reader even though its arena is a builder. A null parent reads
      ! defaults without allocating in its message. Association is tested
      ! before the builder flag: Fortran does not promise to skip the
      ! second operand of or.
      if (p%kind == CAPNP_PK_NULL .or. .not. associated(p%msg)) then
         call dyn_reader_view(schema, idx, f, q, err)
      else if (p%frozen .or. .not. p%msg%is_builder) then
         call dyn_reader_view(schema, idx, f, q, err)
      else
         call dyn_copy_default(p, int(field_slot_offset(f)), q, err)
      end if
      if (err == CAPNP_OK) call dyn_tag_value(t, q)
      if (err == CAPNP_OK) then
         if (p%kind == CAPNP_PK_NULL .or. .not. associated(p%msg)) then
            q%frozen = .true.
         else if (p%frozen .or. .not. p%msg%is_builder) then
            q%frozen = .true.
         end if
      end if
   end function capnp_dyn_getp

   !> Stamp q with the struct id of field type t: a struct with its own id,
   !> a struct list with its element id. capnp_dyn_setp then checks the
   !> type by id, as dynamic.c++ Builder::set (577-595) checks the schema.
   subroutine dyn_tag_value(t, q)
      type(capnp_ptr_t), intent(in) :: t
      type(capnp_ptr_t), intent(inout) :: q
      type(capnp_ptr_t) :: elem
      integer :: err
      select case (type_which(t))
      case (TYPE_STRUCT)
         if (q%kind == CAPNP_PK_STRUCT) q%schema_id = type_type_id(t)
      case (TYPE_LIST)
         if (q%kind /= CAPNP_PK_LIST .or. q%esize /= CAPNP_SZ_COMPOSITE) return
         elem = type_list_element(t, err)
         if (err /= CAPNP_OK) return
         if (type_which(elem) == TYPE_STRUCT) q%schema_id = type_type_id(elem)
      end select
   end subroutine dyn_tag_value

   !> CAPNP_ERR_KIND when the non-null pointer q cannot be read as field
   !> type t. An AnyPointer field takes any pointer.
   subroutine dyn_wire_fits(t, q, err, cap_count)
      type(capnp_ptr_t), intent(in) :: t, q
      integer, intent(out) :: err
      integer(int64), intent(in), optional :: cap_count
      type(capnp_ptr_t) :: elem
      integer :: ew, expect
      logical :: ok
      err = CAPNP_OK
      ok = .true.
      select case (type_which(t))
      case (TYPE_STRUCT)
         ok = q%kind == CAPNP_PK_STRUCT
      case (TYPE_DATA)
         ok = q%kind == CAPNP_PK_LIST .and. q%esize == CAPNP_SZ_BYTE
      case (TYPE_TEXT)
         ok = q%kind == CAPNP_PK_LIST .and. q%esize == CAPNP_SZ_BYTE
         if (ok) ok = q%nelem >= 1_int64
         if (ok) then
            ok = capnp_list_get_i8(q, q%nelem - 1_int64, err) == 0_int8
            if (err /= CAPNP_OK) return
         end if
      case (TYPE_LIST)
         elem = type_list_element(t, err)
         if (err /= CAPNP_OK) return
         ew = type_which(elem)
         expect = dyn_list_esize(ew)
         if (ew == TYPE_STRUCT) expect = CAPNP_SZ_COMPOSITE
         ok = dyn_list_fits(q, expect)
      case (TYPE_INTERFACE)
         ok = q%kind == CAPNP_PK_CAP
         if (ok) call dyn_cap_in_table(q, err, cap_count)
      end select
      if (.not. ok) err = CAPNP_ERR_KIND
   end subroutine dyn_wire_fits

   !> CAPNP_ERR_KIND for a capability index outside a table of cap_count
   !> entries, as CapTableReader::extractCap finds no entry there.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure subroutine dyn_cap_in_table(q, err, cap_count)
      type(capnp_ptr_t), intent(in) :: q
      integer, intent(out) :: err
      integer(int64), intent(in), optional :: cap_count
      err = CAPNP_OK
      if (.not. present(cap_count)) return
      if (q%capidx < 0_int64 .or. q%capidx >= cap_count) err = CAPNP_ERR_KIND
   end subroutine dyn_cap_in_table

   !> True when list q can be read with element size expect, as the
   !> checkElementSize branch of layout.c++ readListPointer decides.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function dyn_list_fits(q, expect) result(ok)
      type(capnp_ptr_t), intent(in) :: q
      integer, intent(in) :: expect
      logical :: ok
      ok = .false.
      if (q%kind /= CAPNP_PK_LIST) return
      if (q%esize == CAPNP_SZ_COMPOSITE) then
         select case (expect)
         case (CAPNP_SZ_VOID, CAPNP_SZ_COMPOSITE)
            ok = .true.
         case (CAPNP_SZ_BYTE, CAPNP_SZ_TWO, CAPNP_SZ_FOUR, CAPNP_SZ_EIGHT)
            ok = q%dwords > 0
         case (CAPNP_SZ_PTR)
            ok = q%pwords > 0
         end select
         return
      end if
      if (q%esize == CAPNP_SZ_BIT .and. expect /= CAPNP_SZ_BIT) return
      ok = dyn_esize_bits(expect) <= dyn_esize_bits(q%esize)
      if (expect == CAPNP_SZ_PTR) ok = ok .and. q%esize == CAPNP_SZ_PTR
   end function dyn_list_fits

   !> Data bits per element of a non-composite list element size.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function dyn_esize_bits(es) result(bits)
      integer, intent(in) :: es
      integer :: bits
      select case (es)
      case (CAPNP_SZ_BIT); bits = 1
      case (CAPNP_SZ_BYTE); bits = 8
      case (CAPNP_SZ_TWO); bits = 16
      case (CAPNP_SZ_FOUR); bits = 32
      case (CAPNP_SZ_EIGHT); bits = 64
      case default; bits = 0
      end select
   end function dyn_esize_bits

   !> Copy a schema default into a reader-owned arena once per field and
   !> freeze the handle. Later reads of the same field reuse that copy.
   subroutine dyn_reader_view(schema, node, f, q, err)
      type(capnp_dyn_schema_t), intent(inout), target :: schema
      integer, intent(in) :: node
      type(capnp_ptr_t), intent(in) :: f
      type(capnp_ptr_t), intent(inout) :: q
      integer, intent(out) :: err
      type(capnp_ptr_t) :: copied
      integer, allocatable :: grown_node(:), grown_fseg(:)
      integer(int64), allocatable :: grown_slot(:), grown_foff(:)
      type(capnp_ptr_t), allocatable :: grown_view(:)
      integer(int64) :: sid, slot
      integer :: i, n, stat
      err = CAPNP_OK
      if (q%kind == CAPNP_PK_NULL) return
      slot = field_slot_offset(f)
      if (allocated(schema%ro_node)) then
         do i = 1, schema%n_ro
            if (schema%ro_node(i) == node .and. schema%ro_slot(i) == slot .and. &
                schema%ro_fseg(i) == f%seg .and. schema%ro_foff(i) == f%off) then
               q = schema%ro_view(i)
               return
            end if
         end do
      end if
      sid = q%schema_id
      if (.not. schema%ro_ready) then
         call capnp_message_init_builder(schema%ro_arena, err)
         if (err /= CAPNP_OK) return
         schema%ro_ready = .true.
      end if
      copied = capnp_copy(schema%ro_arena, q, err)
      if (err /= CAPNP_OK) return
      copied%schema_id = sid
      copied%frozen = .true.
      n = schema%n_ro
      if (.not. allocated(schema%ro_node)) then
         allocate (schema%ro_node(8), schema%ro_slot(8), schema%ro_view(8), &
                   schema%ro_fseg(8), schema%ro_foff(8), stat=stat)
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            return
         end if
      else if (n >= size(schema%ro_node)) then
         allocate (grown_node(n*2), grown_slot(n*2), grown_view(n*2), &
                   grown_fseg(n*2), grown_foff(n*2), stat=stat)
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            return
         end if
         grown_node(1:n) = schema%ro_node(1:n)
         grown_slot(1:n) = schema%ro_slot(1:n)
         grown_view(1:n) = schema%ro_view(1:n)
         grown_fseg(1:n) = schema%ro_fseg(1:n)
         grown_foff(1:n) = schema%ro_foff(1:n)
         call move_alloc(grown_node, schema%ro_node)
         call move_alloc(grown_slot, schema%ro_slot)
         call move_alloc(grown_view, schema%ro_view)
         call move_alloc(grown_fseg, schema%ro_fseg)
         call move_alloc(grown_foff, schema%ro_foff)
      end if
      schema%n_ro = n + 1
      schema%ro_node(schema%n_ro) = node
      schema%ro_slot(schema%n_ro) = slot
      schema%ro_fseg(schema%n_ro) = f%seg
      schema%ro_foff(schema%n_ro) = f%off
      schema%ro_view(schema%n_ro) = copied
      q = copied
   end subroutine dyn_reader_view

   !> A builder slot that can receive a copied default. A null parent, a
   !> reader, a frozen handle, and a slot past the pointer section cannot.
   logical function dyn_builder_slot(host, slot) result(yes)
      type(capnp_ptr_t), intent(in) :: host
      integer, intent(in) :: slot
      yes = .false.
      if (host%kind /= CAPNP_PK_STRUCT) return
      if (.not. associated(host%msg)) return
      if (host%frozen) return
      if (.not. host%msg%is_builder) return
      if (slot < 0) return
      if (slot >= host%pwords) return
      yes = .true.
   end function dyn_builder_slot

   !> Copy a non-empty Text or Data schema default into a builder field.
   !> pad is 1 for Text, whose list length counts a trailing NUL, and 0
   !> for Data. An empty default leaves the pointer null.
   subroutine dyn_store_blob_default(host, slot, dv, pad, err)
      type(capnp_ptr_t), intent(in) :: host
      integer, intent(in) :: slot
      type(capnp_ptr_t), intent(in) :: dv
      integer(int64), intent(in) :: pad
      integer, intent(out) :: err
      type(capnp_ptr_t) :: q
      err = CAPNP_OK
      if (.not. dyn_builder_slot(host, slot)) return
      q = value_pointer(dv, err)
      if (err /= CAPNP_OK) return
      if (q%kind /= CAPNP_PK_LIST .or. q%esize /= CAPNP_SZ_BYTE) return
      if (q%nelem <= pad) return
      call dyn_copy_default(host, slot, q, err)
   end subroutine dyn_store_blob_default

   !> Copy a schema default into the caller's builder and, when the slot
   !> exists, store that copy in the field.
   subroutine dyn_copy_default(host, slot, q, err)
      type(capnp_ptr_t), intent(in) :: host
      integer, intent(in) :: slot
      type(capnp_ptr_t), intent(inout) :: q
      integer, intent(out) :: err
      type(capnp_ptr_t) :: copied
      err = CAPNP_OK
      if (q%kind == CAPNP_PK_NULL) return
      if (.not. associated(host%msg) .or. .not. associated(q%msg)) return
      if (associated(q%msg, host%msg)) return
      if (.not. host%msg%is_builder) return
      call capnp_seg_live(host, err)
      if (err /= CAPNP_OK) return
      copied = capnp_copy(host%msg, q, err)
      if (err /= CAPNP_OK) return
      q = copied
      if (host%kind == CAPNP_PK_STRUCT .and. slot >= 0 .and. slot < host%pwords) then
         call capnp_setp(host, slot, q, err)
      end if
   end subroutine dyn_copy_default

   !> Union discriminant of struct node idx read from p.
   !>
   !> Cap'n Proto may report discriminantCount on the struct itself, or only
   !> on an anonymous-union group node that shares the parent's data section
   !> (addressbook Person.employment). When the parent count is zero, scan
   !> group fields for a child with a non-zero count and use that offset.
   !>
   !> Optional group names a union field (e.g. 'employment', 'primary') so
   !> multi-union structs are unambiguous. When omitted and several union
   !> groups exist, CAPNP_ERR_ARG is returned unless the parent itself has
   !> a non-zero discriminantCount.
   function capnp_dyn_which(schema, idx, p, err, group) result(tag)
      use capnp_union, only: capnp_which
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(out) :: err
      character(len=*), intent(in), optional :: group
      integer :: tag
      type(capnp_ptr_t) :: fl, f
      character(len=:), allocatable :: fn
      integer(int64) :: i, disc_off, want_id
      integer :: gidx, disc_count, n_union
      logical :: named
      err = CAPNP_OK
      tag = -1
      disc_off = -1_int64
      n_union = 0
      named = present(group)
      if (.not. schema%loaded) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (.not. allocated(schema%nodes)) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (idx < 1) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (idx > size(schema%nodes)) then
         err = CAPNP_ERR_ARG
         return
      end if
      disc_count = node_struct_discriminant_count(schema%nodes(idx))
      if (disc_count > 0 .and. .not. named) then
         disc_off = node_struct_discriminant_offset(schema%nodes(idx))
      else
         fl = node_struct_fields(schema%nodes(idx), err)
         if (err /= CAPNP_OK) return
         do i = 0_int64, capnp_list_len(fl) - 1_int64
            f = capnp_list_get_struct(fl, int(i), err)
            if (err /= CAPNP_OK) return
            if (field_which(f) /= FIELD_GROUP) cycle
            call field_name(f, fn, err)
            if (err /= CAPNP_OK) return
            if (named) then
               if (fn /= group) cycle
            end if
            want_id = field_group_type_id(f)
            gidx = 0
            do gidx = 1, size(schema%nodes)
               if (node_id(schema%nodes(gidx)) == want_id) exit
            end do
            if (gidx < 1 .or. gidx > size(schema%nodes)) cycle
            if (node_id(schema%nodes(gidx)) /= want_id) cycle
            disc_count = node_struct_discriminant_count(schema%nodes(gidx))
            if (disc_count <= 0) cycle
            n_union = n_union + 1
            if (named .or. n_union == 1) then
               disc_off = node_struct_discriminant_offset(schema%nodes(gidx))
            end if
            if (named) exit
         end do
         if (.not. named .and. n_union > 1) then
            err = CAPNP_ERR_ARG
            tag = -1
            return
         end if
      end if
      if (disc_off < 0_int64) then
         err = CAPNP_ERR_KIND
         return
      end if
      call dyn_bits_readable(p, disc_off*16_int64, 16_int64, err)
      if (err /= CAPNP_OK) then
         tag = -1
         return
      end if
      tag = capnp_which(p, int(disc_off))
      ! C++ which() is empty when the discriminant names no arm.
      if (tag < 0 .or. tag >= disc_count) tag = -1
   end function capnp_dyn_which

   !> Field presence. mode defaults to CAPNP_HAS_NON_NULL: void, bool,
   !> numeric, and enum fields are present, and a group is present when
   !> its union arm is selected. CAPNP_HAS_NON_DEFAULT reports a data
   !> field when its encoded bits are non-zero. A pointer field is
   !> present when its pointer word is non-zero. An inactive union arm
   !> is absent.
   subroutine capnp_dyn_has(schema, idx, p, fname, has, err, mode)
      use capnp_union, only: capnp_which
      type(capnp_segment_t), pointer :: capnp__s1(:)
      integer(int8), pointer :: capnp__sb1(:)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      type(capnp_ptr_t), intent(in) :: p
      character(len=*), intent(in) :: fname
      logical, intent(out) :: has
      integer, intent(out) :: err
      integer, intent(in), optional :: mode
      type(capnp_ptr_t) :: f, t
      integer(int64) :: off
      integer :: disc, doff, m, tw
      has = .false.
      m = CAPNP_HAS_NON_NULL
      if (present(mode)) m = mode
      if (m /= CAPNP_HAS_NON_NULL .and. m /= CAPNP_HAS_NON_DEFAULT) then
         err = CAPNP_ERR_ARG
         return
      end if
      call dyn_field(schema, idx, fname, f, err)
      if (err /= CAPNP_OK) return
      disc = field_discriminant(f)
      if (disc /= NO_DISCRIMINANT) then
         if (node_struct_discriminant_count(schema%nodes(idx)) <= 0) then
            err = CAPNP_ERR_KIND
            return
         end if
         doff = int(node_struct_discriminant_offset(schema%nodes(idx)))
         call dyn_bits_readable(p, int(doff, int64)*16_int64, 16_int64, err)
         if (err /= CAPNP_OK) return
         if (capnp_which(p, doff) /= disc) return
      end if
      if (field_which(f) == FIELD_GROUP) then
         has = .true.
         return
      end if
      t = field_slot_type(f, err)
      if (err /= CAPNP_OK) return
      off = field_slot_offset(f)
      tw = type_which(t)
      select case (tw)
      case (TYPE_VOID)
         has = m == CAPNP_HAS_NON_NULL
      case (TYPE_BOOL, TYPE_INT8, TYPE_UINT8, TYPE_INT16, TYPE_UINT16, TYPE_ENUM, &
            TYPE_INT32, TYPE_UINT32, TYPE_FLOAT32, TYPE_INT64, TYPE_UINT64, TYPE_FLOAT64)
         if (m == CAPNP_HAS_NON_NULL) then
            has = .true.
         else
            has = dyn_slot_nonzero(p, off, tw, err)
         end if
      case (TYPE_TEXT, TYPE_DATA, TYPE_LIST, TYPE_STRUCT, TYPE_INTERFACE, TYPE_ANY_POINTER)
         call dyn_pointer_readable(p, int(off), err)
         if (err /= CAPNP_OK) return
         if (p%kind /= CAPNP_PK_STRUCT) return
         if (int(off) < 0 .or. int(off) >= p%pwords) return
         call capnp_message_table(p%msg, capnp__s1)
         call capnp_seg_view(capnp__s1(p%seg), capnp__sb1, p%msg)
         has = cp_get_i64(capnp__sb1, &
                          p%off + (int(p%dwords, int64) + off)*8_int64) /= 0_int64
      case default
         has = .false.
      end select
   end subroutine capnp_dyn_has

   !> Encoded data word is non-zero. Width follows the field type.
   function dyn_slot_nonzero(p, off, tw, err) result(nz)
      type(capnp_ptr_t), intent(in) :: p
      integer(int64), intent(in) :: off
      integer, intent(in) :: tw
      integer, intent(out) :: err
      logical :: nz
      nz = .false.
      select case (tw)
      case (TYPE_BOOL)
         call dyn_bits_readable(p, off, 1_int64, err)
         if (err /= CAPNP_OK) return
         nz = capnp_get_bool(p, off)
      case (TYPE_INT8)
         call dyn_bits_readable(p, off*8_int64, 8_int64, err)
         if (err /= CAPNP_OK) return
         nz = capnp_get_i8(p, off) /= 0_int8
      case (TYPE_UINT8)
         call dyn_bits_readable(p, off*8_int64, 8_int64, err)
         if (err /= CAPNP_OK) return
         nz = capnp_get_u8(p, off) /= 0_int16
      case (TYPE_INT16)
         call dyn_bits_readable(p, off*16_int64, 16_int64, err)
         if (err /= CAPNP_OK) return
         nz = capnp_get_i16(p, off*2_int64) /= 0_int16
      case (TYPE_UINT16, TYPE_ENUM)
         call dyn_bits_readable(p, off*16_int64, 16_int64, err)
         if (err /= CAPNP_OK) return
         nz = capnp_get_u16(p, off*2_int64) /= 0_int32
      case (TYPE_INT32, TYPE_UINT32, TYPE_FLOAT32)
         call dyn_bits_readable(p, off*32_int64, 32_int64, err)
         if (err /= CAPNP_OK) return
         nz = capnp_get_i32(p, off*4_int64) /= 0_int32
      case (TYPE_INT64, TYPE_UINT64, TYPE_FLOAT64)
         call dyn_bits_readable(p, off*64_int64, 64_int64, err)
         if (err /= CAPNP_OK) return
         nz = capnp_get_i64(p, off*8_int64) /= 0_int64
      case default
         err = CAPNP_ERR_KIND
      end select
   end function dyn_slot_nonzero

   !> Select a union member by its field name before initializing or assigning
   !> its value. The supplied node must be the struct or named-union group
   !> that owns the discriminant.
   subroutine capnp_dyn_select(schema, idx, p, fname, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      type(capnp_ptr_t), intent(in) :: p
      character(len=*), intent(in) :: fname
      integer, intent(out) :: err
      type(capnp_ptr_t) :: f
      call dyn_field(schema, idx, fname, f, err)
      if (err /= CAPNP_OK) return
      ! dyn_select_field is a no-op for ordinary fields. select itself is
      ! only for union arms.
      if (field_discriminant(f) == NO_DISCRIMINANT) then
         err = CAPNP_ERR_KIND
         return
      end if
      call dyn_select_field(schema, idx, p, f, err)
   end subroutine capnp_dyn_select

   subroutine capnp_dyn_set_int(schema, idx, p, fname, v, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      type(capnp_ptr_t), intent(in) :: p
      character(len=*), intent(in) :: fname
      integer(int64), intent(in) :: v
      integer, intent(out) :: err
      type(capnp_ptr_t) :: f, t, dv
      call dyn_field(schema, idx, fname, f, err)
      if (err /= CAPNP_OK) return
      t = field_slot_type(f, err)
      if (err /= CAPNP_OK) return
      dv = field_slot_default(f, err)
      if (err /= CAPNP_OK) return
      select case (type_which(t))
      case (TYPE_INT8, TYPE_UINT8, TYPE_INT16, TYPE_UINT16, TYPE_INT32, TYPE_UINT32, &
            TYPE_INT64, TYPE_UINT64, TYPE_ENUM, TYPE_FLOAT32, TYPE_FLOAT64)
      case default
         call dyn_reject_set(schema, idx, p, f, CAPNP_ERR_KIND, err)
         return
      end select
      ! dynamic.c++ checkRoundTrip (1737) and signedToUnsigned (1699):
      ! as<int8_t>() and as<uint8_t>() reject a value that does not survive
      ! the narrowing cast. Unsigned targets reject a negative.
      if (.not. dyn_int_fits(type_which(t), v)) then
         call dyn_reject_set(schema, idx, p, f, CAPNP_ERR_ARG, err)
         return
      end if
      call dyn_set_in_union(schema, idx, p, f, err)
      if (err /= CAPNP_OK) return
      call dyn_store_int(p, field_slot_offset(f), type_which(t), dv, v, err)
   end subroutine capnp_dyn_set_int

   !> Store v in a numeric slot at element offset off. UInt64 takes the
   !> bit pattern of v.
   subroutine dyn_store_int(p, off, tw, dv, v, err)
      type(capnp_ptr_t), intent(in) :: p, dv
      integer(int64), intent(in) :: off, v
      integer, intent(in) :: tw
      integer, intent(out) :: err
      select case (tw)
      case (TYPE_INT8)
         call capnp_set_i8(p, off, int(v, int8), err, default=int(value_i8(dv), int8))
      case (TYPE_UINT8)
         call capnp_set_u8(p, off, int(v, int16), err, default=value_u8(dv))
      case (TYPE_INT16)
         call capnp_set_i16(p, off*2_int64, int(v, int16), err, default=value_i16(dv))
      case (TYPE_UINT16, TYPE_ENUM)
         call capnp_set_u16(p, off*2_int64, int(v, int32), err, default=value_u16(dv))
      case (TYPE_INT32)
         call capnp_set_i32(p, off*4_int64, int(v, int32), err, default=value_i32(dv))
      case (TYPE_UINT32)
         call capnp_set_u32(p, off*4_int64, v, err, default=value_u32(dv))
      case (TYPE_INT64)
         call capnp_set_i64(p, off*8_int64, v, err, default=value_i64(dv))
      case (TYPE_UINT64)
         call capnp_set_i64(p, off*8_int64, v, err, default=value_i64(dv))
      case (TYPE_FLOAT32)
         call capnp_set_f32(p, off*4_int64, real(v, real32), err, default=value_f32(dv))
      case (TYPE_FLOAT64)
         call capnp_set_f64(p, off*8_int64, real(v, real64), err, default=value_f64(dv))
      case default
         err = CAPNP_ERR_KIND
      end select
   end subroutine dyn_store_int

   !> True when v round-trips through the field width. Matches
   !> DynamicValue::Reader::as in dynamic.c++.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function dyn_int_fits(tw, v) result(ok)
      integer, intent(in) :: tw
      integer(int64), intent(in) :: v
      logical :: ok
      ok = .false.
      select case (tw)
      case (TYPE_INT8)
         ok = v >= -128_int64 .and. v <= 127_int64
      case (TYPE_UINT8)
         ok = v >= 0_int64 .and. v <= 255_int64
      case (TYPE_INT16)
         ok = v >= -32768_int64 .and. v <= 32767_int64
      case (TYPE_UINT16, TYPE_ENUM)
         ok = v >= 0_int64 .and. v <= 65535_int64
      case (TYPE_INT32)
         ok = v >= -2147483648_int64 .and. v <= 2147483647_int64
      case (TYPE_UINT32)
         ok = v >= 0_int64 .and. v <= 4294967295_int64
      case (TYPE_INT64, TYPE_FLOAT32, TYPE_FLOAT64)
         ok = .true.
      case (TYPE_UINT64)
         ok = v >= 0_int64
      end select
   end function dyn_int_fits

   !> dynamic.c++ checkRoundTripFromFloat (1747-1764): v must lie within
   !> the field's range and survive the cast back, so NaN, infinities and
   !> fractions fail. iv is the stored bit pattern.
   function dyn_f64_int(tw, v, iv) result(ok)
      integer, intent(in) :: tw
      real(real64), intent(in) :: v
      integer(int64), intent(out) :: iv
      logical :: ok
      real(real64), parameter :: two63 = 9223372036854775808.0_real64
      iv = 0_int64
      ok = .false.
      select case (tw)
      case (TYPE_INT8)
         ok = v >= -128.0_real64 .and. v <= 127.0_real64
      case (TYPE_UINT8)
         ok = v >= 0.0_real64 .and. v <= 255.0_real64
      case (TYPE_INT16)
         ok = v >= -32768.0_real64 .and. v <= 32767.0_real64
      case (TYPE_UINT16)
         ok = v >= 0.0_real64 .and. v <= 65535.0_real64
      case (TYPE_INT32)
         ok = v >= -2147483648.0_real64 .and. v <= 2147483647.0_real64
      case (TYPE_UINT32)
         ok = v >= 0.0_real64 .and. v <= 4294967295.0_real64
      ! The 64-bit maxima round up to 2**63 and 2**64 as doubles. C++ lets
      ! those through the range check, but their cast does not round-trip.
      case (TYPE_INT64)
         ok = v >= -two63 .and. v < two63
      case (TYPE_UINT64)
         ok = v >= 0.0_real64 .and. v < 2.0_real64*two63
      end select
      if (ok) ok = aint(v) == v
      if (.not. ok) return
      if (v >= two63) then
         iv = ibset(int(v - two63, int64), 63)
      else
         iv = int(v, int64)
      end if
   end function dyn_f64_int

   subroutine capnp_dyn_set_bool(schema, idx, p, fname, v, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      type(capnp_ptr_t), intent(in) :: p
      character(len=*), intent(in) :: fname
      logical, intent(in) :: v
      integer, intent(out) :: err
      type(capnp_ptr_t) :: f, t, dv
      call dyn_field(schema, idx, fname, f, err)
      if (err /= CAPNP_OK) return
      t = field_slot_type(f, err)
      if (err /= CAPNP_OK) return
      if (type_which(t) /= TYPE_BOOL) then
         call dyn_reject_set(schema, idx, p, f, CAPNP_ERR_KIND, err)
         return
      end if
      dv = field_slot_default(f, err)
      if (err /= CAPNP_OK) return
      call dyn_set_in_union(schema, idx, p, f, err)
      if (err /= CAPNP_OK) return
      call capnp_set_bool(p, field_slot_offset(f), v, err, default=value_bool(dv))
   end subroutine capnp_dyn_set_bool

   subroutine capnp_dyn_set_f64(schema, idx, p, fname, v, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      type(capnp_ptr_t), intent(in) :: p
      character(len=*), intent(in) :: fname
      real(real64), intent(in) :: v
      integer, intent(out) :: err
      type(capnp_ptr_t) :: f, t, dv
      integer(int64) :: off, iv
      call dyn_field(schema, idx, fname, f, err)
      if (err /= CAPNP_OK) return
      t = field_slot_type(f, err)
      if (err /= CAPNP_OK) return
      dv = field_slot_default(f, err)
      if (err /= CAPNP_OK) return
      select case (type_which(t))
      case (TYPE_FLOAT32, TYPE_FLOAT64)
      case (TYPE_INT8, TYPE_UINT8, TYPE_INT16, TYPE_UINT16, TYPE_INT32, TYPE_UINT32, &
            TYPE_INT64, TYPE_UINT64)
         if (.not. dyn_f64_int(type_which(t), v, iv)) then
            call dyn_reject_set(schema, idx, p, f, CAPNP_ERR_ARG, err)
            return
         end if
         call dyn_set_in_union(schema, idx, p, f, err)
         if (err /= CAPNP_OK) return
         call dyn_store_int(p, field_slot_offset(f), type_which(t), dv, iv, err)
         return
      case default
         call dyn_reject_set(schema, idx, p, f, CAPNP_ERR_KIND, err)
         return
      end select
      call dyn_set_in_union(schema, idx, p, f, err)
      if (err /= CAPNP_OK) return
      off = field_slot_offset(f)
      select case (type_which(t))
      case (TYPE_FLOAT32)
         call capnp_set_f32(p, off*4_int64, real(v, real32), err, default=value_f32(dv))
      case (TYPE_FLOAT64)
         call capnp_set_f64(p, off*8_int64, v, err, default=value_f64(dv))
      case default
         err = CAPNP_ERR_KIND
      end select
   end subroutine capnp_dyn_set_f64

   subroutine capnp_dyn_set_text(schema, idx, p, fname, s, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      type(capnp_ptr_t), intent(in) :: p
      character(len=*), intent(in) :: fname
      character(len=*), intent(in) :: s
      integer, intent(out) :: err
      type(capnp_ptr_t) :: f, t, dv
      integer :: ord
      call dyn_field(schema, idx, fname, f, err)
      if (err /= CAPNP_OK) return
      t = field_slot_type(f, err)
      if (err /= CAPNP_OK) return
      ! dynamic.c++ Builder::set (546-610): an Enum takes the enumerant of
      ! that name, Data takes the bytes without the NUL, and AnyPointer
      ! stores the Text.
      select case (type_which(t))
      case (TYPE_TEXT, TYPE_ANY_POINTER)
         call dyn_set_in_union(schema, idx, p, f, err)
         if (err /= CAPNP_OK) return
         call capnp_set_text(p, int(field_slot_offset(f)), s, err)
      case (TYPE_DATA)
         call dyn_set_in_union(schema, idx, p, f, err)
         if (err /= CAPNP_OK) return
         call capnp_set_data(p, int(field_slot_offset(f)), transfer(s, 0_int8, len(s)), err)
      case (TYPE_ENUM)
         ord = dyn_enumerant_ordinal(schema, type_type_id(t), s, err)
         if (err /= CAPNP_OK) return
         if (ord < 0) then
            call dyn_reject_set(schema, idx, p, f, CAPNP_ERR_ARG, err)
            return
         end if
         dv = field_slot_default(f, err)
         if (err /= CAPNP_OK) return
         call dyn_set_in_union(schema, idx, p, f, err)
         if (err /= CAPNP_OK) return
         call capnp_set_u16(p, field_slot_offset(f)*2_int64, int(ord, int32), err, &
                            default=value_u16(dv))
      case default
         call dyn_reject_set(schema, idx, p, f, CAPNP_ERR_KIND, err)
      end select
   end subroutine capnp_dyn_set_text

   !> Ordinal of the enumerant called name in enum node id, or -1.
   !> schema.c++ getEnumerantByName matches the whole name.
   function dyn_enumerant_ordinal(schema, id, name, err) result(ord)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer(int64), intent(in) :: id
      character(len=*), intent(in) :: name
      integer, intent(out) :: err
      integer :: ord, nidx
      type(capnp_ptr_t) :: enums, en
      character(len=:), allocatable :: ename
      integer(int64) :: i
      ord = -1
      err = CAPNP_OK
      nidx = dyn_node_by_id(schema, id)
      if (nidx == 0) return
      if (node_which(schema%nodes(nidx)) /= NODE_ENUM) return
      enums = node_enumerants(schema%nodes(nidx), err)
      if (err /= CAPNP_OK) return
      do i = 0_int64, capnp_list_len(enums) - 1_int64
         en = capnp_list_get_struct(enums, int(i), err)
         if (err /= CAPNP_OK) return
         call enumerant_name(en, ename, err)
         if (err /= CAPNP_OK) return
         if (len(ename) == len(name) .and. ename == name) then
            ord = int(i)
            return
         end if
      end do
   end function dyn_enumerant_ordinal

   subroutine capnp_dyn_set_data(schema, idx, p, fname, bytes, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      type(capnp_ptr_t), intent(in) :: p
      character(len=*), intent(in) :: fname
      integer(int8), intent(in) :: bytes(:)
      integer, intent(out) :: err
      type(capnp_ptr_t) :: f, t
      call dyn_field(schema, idx, fname, f, err)
      if (err /= CAPNP_OK) return
      t = field_slot_type(f, err)
      if (err /= CAPNP_OK) return
      ! dynamic.c++ Builder::set (607-609) stores Data in AnyPointer too.
      if (type_which(t) /= TYPE_DATA .and. type_which(t) /= TYPE_ANY_POINTER) then
         call dyn_reject_set(schema, idx, p, f, CAPNP_ERR_KIND, err)
         return
      end if
      call dyn_set_in_union(schema, idx, p, f, err)
      if (err /= CAPNP_OK) return
      call capnp_set_data(p, int(field_slot_offset(f)), bytes, err)
   end subroutine capnp_dyn_set_data

   !> True when value is a struct of the field's schema. A non-zero schema
   !> id must match the field. Without one, the layout must match the node.
   function dyn_struct_ok(schema, t, value) result(ok)
      type(capnp_dyn_schema_t), intent(in) :: schema
      type(capnp_ptr_t), intent(in) :: t, value
      logical :: ok
      integer(int64) :: sid
      integer :: nidx
      ok = .false.
      if (value%kind /= CAPNP_PK_STRUCT) return
      sid = type_type_id(t)
      if (value%schema_id /= 0_int64) then
         ! setStruct copies a struct of any size, so one written by an
         ! older or newer version of the schema is taken.
         ok = value%schema_id == sid
         return
      end if
      nidx = dyn_node_by_id(schema, sid)
      if (nidx /= 0) then
         if (value%dwords /= node_struct_data_words(schema%nodes(nidx))) return
         if (value%pwords /= node_struct_pointer_count(schema%nodes(nidx))) return
      end if
      ok = .true.
   end function dyn_struct_ok

   !> True when a list's element size matches the field's element type. A
   !> struct list stamped with an element id must name the field's element.
   function dyn_list_ok(schema, elem, value) result(ok)
      type(capnp_dyn_schema_t), intent(in) :: schema
      type(capnp_ptr_t), intent(in) :: elem, value
      logical :: ok
      integer :: nidx
      ok = .false.
      if (value%kind /= CAPNP_PK_LIST) return
      select case (type_which(elem))
      case (TYPE_VOID)
         ok = value%esize == CAPNP_SZ_VOID
      case (TYPE_BOOL)
         ok = value%esize == CAPNP_SZ_BIT
      case (TYPE_INT8, TYPE_UINT8)
         ok = value%esize == CAPNP_SZ_BYTE
      case (TYPE_INT16, TYPE_UINT16, TYPE_ENUM)
         ok = value%esize == CAPNP_SZ_TWO
      case (TYPE_INT32, TYPE_UINT32, TYPE_FLOAT32)
         ok = value%esize == CAPNP_SZ_FOUR
      case (TYPE_INT64, TYPE_UINT64, TYPE_FLOAT64)
         ok = value%esize == CAPNP_SZ_EIGHT
      case (TYPE_TEXT, TYPE_DATA, TYPE_LIST, TYPE_ANY_POINTER, TYPE_INTERFACE)
         ok = value%esize == CAPNP_SZ_PTR
      case (TYPE_STRUCT)
         if (value%esize /= CAPNP_SZ_COMPOSITE) return
         if (value%schema_id /= 0_int64) then
            ok = value%schema_id == type_type_id(elem)
            return
         end if
         nidx = dyn_node_by_id(schema, type_type_id(elem))
         ok = .true.
         if (nidx /= 0) then
            if (value%dwords /= node_struct_data_words(schema%nodes(nidx))) ok = .false.
            if (value%pwords /= node_struct_pointer_count(schema%nodes(nidx))) ok = .false.
         end if
      case default
         ! dynamic.c++ elementSizeFor (70-97) maps an unknown tag to
         ! ElementSize::VOID, rather than treating it as a pointer.
         ok = value%esize == CAPNP_SZ_VOID
      end select
   end function dyn_list_ok

   !> True when an anyPointer Type accepts a value of this resolved kind.
   !> Unconstrained struct, list and capability are the inner union at
   !> byte 10, not Type tags. Parameters and implicit parameters accept
   !> any pointer. anyKind accepts struct, list and capability.
   function any_accepts(t, kind) result(ok)
      type(capnp_ptr_t), intent(in) :: t
      integer, intent(in) :: kind
      logical :: ok
      integer :: inner
      ok = .false.
      if (type_which(t) /= TYPE_ANY_POINTER) return
      select case (type_anyptr_which(t))
      case (ANYPTR_PARAMETER, ANYPTR_IMPLICIT)
         ok = kind == CAPNP_PK_STRUCT .or. kind == CAPNP_PK_LIST .or. kind == CAPNP_PK_CAP
      case (ANYPTR_UNCONSTRAINED)
         inner = type_uncon_which(t)
         select case (inner)
         case (UNCON_ANY)
            ok = kind == CAPNP_PK_STRUCT .or. kind == CAPNP_PK_LIST .or. kind == CAPNP_PK_CAP
         case (UNCON_STRUCT)
            ok = kind == CAPNP_PK_STRUCT
         case (UNCON_LIST)
            ok = kind == CAPNP_PK_LIST
         case (UNCON_CAPABILITY)
            ok = kind == CAPNP_PK_CAP
         end select
      end select
   end function any_accepts

   subroutine capnp_dyn_setp(schema, idx, p, fname, value, err, adopt)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      type(capnp_ptr_t), intent(in) :: p, value
      character(len=*), intent(in) :: fname
      integer, intent(out) :: err
      !> JSON group adopt. A null struct arm uses the schema size.
      !> A null text, data, or list arm stays null.
      logical, intent(in), optional :: adopt
      type(capnp_ptr_t) :: f, t, elem, stored
      logical :: do_adopt
      do_adopt = .false.
      if (present(adopt)) do_adopt = adopt
      call dyn_field(schema, idx, fname, f, err)
      if (err /= CAPNP_OK) return
      call dyn_reject_stale(p, err)
      if (err /= CAPNP_OK) return
      if (field_which(f) == FIELD_GROUP) then
         call dyn_set_group(schema, idx, p, f, value, do_adopt, err)
         return
      end if
      t = field_slot_type(f, err)
      if (err /= CAPNP_OK) return
      select case (type_which(t))
      case (TYPE_TEXT, TYPE_DATA, TYPE_LIST, TYPE_STRUCT, TYPE_INTERFACE, TYPE_ANY_POINTER)
         if (value%kind /= CAPNP_PK_NULL) then
            select case (type_which(t))
            case (TYPE_STRUCT)
               if (.not. dyn_struct_ok(schema, t, value)) then
                  call dyn_reject_set(schema, idx, p, f, CAPNP_ERR_KIND, err)
                  return
               end if
            case (TYPE_LIST)
               elem = type_list_element(t, err)
               if (err /= CAPNP_OK) return
               if (.not. dyn_list_ok(schema, elem, value)) then
                  call dyn_reject_set(schema, idx, p, f, CAPNP_ERR_KIND, err)
                  return
               end if
            case (TYPE_TEXT, TYPE_DATA)
               if (value%kind /= CAPNP_PK_LIST .or. value%esize /= CAPNP_SZ_BYTE) then
                  call dyn_reject_set(schema, idx, p, f, CAPNP_ERR_KIND, err)
                  return
               end if
               if (type_which(t) == TYPE_TEXT) then
                  ! capnp_get_text rejects Text without its trailing NUL.
                  if (value%nelem < 1_int64) then
                     call dyn_reject_set(schema, idx, p, f, CAPNP_ERR_KIND, err)
                     return
                  end if
                  if (capnp_list_get_i8(value, value%nelem - 1_int64, err) /= 0_int8) then
                     call dyn_reject_set(schema, idx, p, f, CAPNP_ERR_KIND, err)
                     return
                  end if
                  if (err /= CAPNP_OK) return
               end if
            case (TYPE_INTERFACE)
               if (value%kind /= CAPNP_PK_CAP) then
                  call dyn_reject_set(schema, idx, p, f, CAPNP_ERR_KIND, err)
                  return
               end if
               ! dynamic.c++ Builder::set (636-644) takes a capability whose
               ! interface extends the field's. A value without an interface
               ! id, or with one this schema does not hold, is not checked.
               if (value%schema_id /= 0_int64) then
                  if (dyn_node_by_id(schema, value%schema_id) /= 0 .and. &
                      .not. dyn_iface_extends(schema, value%schema_id, type_type_id(t))) then
                     call dyn_reject_set(schema, idx, p, f, CAPNP_ERR_KIND, err)
                     return
                  end if
               end if
            ! dynamic.c++ Builder::set (599-633) stores any pointer value in
            ! an AnyPointer field without checking whichAnyPointerKind.
            end select
         end if
         call dyn_set_in_union(schema, idx, p, f, err)
         if (err /= CAPNP_OK) return
         ! layout.c++ setTextPointer, setDataPointer, setListPointer and
         ! setStructPointer allocate a fresh object. Copy a same-message
         ! value first, as dyn_copy_member does, so a later write to the
         ! source leaves the stored value unchanged. A capability pointer
         ! is stored as the capability.
         stored = value
         if (stored%kind /= CAPNP_PK_NULL .and. stored%kind /= CAPNP_PK_CAP) then
            if (associated(p%msg) .and. associated(stored%msg, p%msg)) then
               call capnp_seg_live(p, err)
               if (err /= CAPNP_OK) return
               stored = capnp_copy(p%msg, stored, err)
               if (err /= CAPNP_OK) return
            end if
         end if
         call capnp_setp(p, int(field_slot_offset(f)), stored, err)
      case default
         call dyn_reject_set(schema, idx, p, f, CAPNP_ERR_KIND, err)
      end select
   end subroutine capnp_dyn_setp

   !> True when interface id is base or inherits from it.
   !> schema.c++ InterfaceSchema::extends (637-644) increments a visit
   !> counter before the identity check and returns false when that
   !> counter passes 64.
   function dyn_iface_extends(schema, id, base) result(ok)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer(int64), intent(in) :: id, base
      logical :: ok
      integer :: visits
      visits = 0
      ok = iface_extends_visit(schema, id, base, visits)
   end function dyn_iface_extends

   !> One extends() call. The counter is shared for the whole walk, so
   !> a cycle ends once 64 visits have been accepted.
   recursive function iface_extends_visit(schema, id, base, visits) result(ok)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer(int64), intent(in) :: id, base
      integer, intent(inout) :: visits
      logical :: ok
      type(capnp_ptr_t) :: sl, sc
      integer(int64) :: i
      integer :: nidx, err
      integer, parameter :: max_superclasses = 64
      visits = visits + 1
      if (visits > max_superclasses) then
         ok = .false.
         return
      end if
      ok = id == base
      if (ok) return
      nidx = dyn_node_by_id(schema, id)
      if (nidx == 0) return
      if (node_which(schema%nodes(nidx)) /= NODE_INTERFACE) return
      sl = node_interface_superclasses(schema%nodes(nidx), err)
      if (err /= CAPNP_OK) return
      do i = 0_int64, capnp_list_len(sl) - 1_int64
         sc = capnp_list_get_struct(sl, int(i), err)
         if (err /= CAPNP_OK) return
         if (iface_extends_visit(schema, superclass_id(sc), base, visits)) then
            ok = .true.
            return
         end if
      end do
   end function iface_extends_visit

   !> dynamic.c++ Builder::set on a group (651-666): select the arm, clear
   !> the group as init does, then copy the active union member and every
   !> other member that has a value. value is a struct handle that holds
   !> the group, as capnp_dyn_getp returns it.
   subroutine dyn_set_group(schema, idx, p, f, value, adopt, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      type(capnp_ptr_t), intent(in) :: p, f, value
      logical, intent(in) :: adopt
      integer, intent(out) :: err
      integer :: gidx
      call dyn_init_target(schema, idx, p, f, capnp_ptr_t(), TYPE_STRUCT, err)
      if (err /= CAPNP_OK) return
      gidx = dyn_node_by_id(schema, field_group_type_id(f))
      if (gidx == 0) then
         call dyn_reject_set(schema, idx, p, f, CAPNP_ERR_ARG, err)
         return
      end if
      if (value%kind /= CAPNP_PK_STRUCT) then
         call dyn_reject_set(schema, idx, p, f, CAPNP_ERR_KIND, err)
         return
      end if
      call dyn_set_in_union(schema, idx, p, f, err)
      if (err /= CAPNP_OK) return
      call dyn_clear_slots(schema, gidx, p, 0, .false., err)
      if (err /= CAPNP_OK) return
      ! C++ throws at the first copied member of a struct of another type,
      ! after the clear.
      if (.not. dyn_group_value_ok(schema, gidx, value)) then
         err = CAPNP_ERR_KIND
         return
      end if
      call dyn_copy_group(schema, gidx, value, p, 0, adopt, err)
   end subroutine dyn_set_group

   !> A group value is addressed through the struct that contains it, so
   !> its schema id may name the group or any struct enclosing it.
   function dyn_group_value_ok(schema, gidx, value) result(ok)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: gidx
      type(capnp_ptr_t), intent(in) :: value
      logical :: ok
      integer :: nidx, depth
      ok = value%schema_id == 0_int64
      nidx = gidx
      depth = 0
      do while (.not. ok .and. nidx /= 0 .and. depth <= SCHEMA_WALK_LIMIT)
         ok = value%schema_id == node_id(schema%nodes(nidx))
         if (.not. node_struct_is_group(schema%nodes(nidx))) exit
         nidx = dyn_node_by_id(schema, node_scope_id(schema%nodes(nidx)))
         depth = depth + 1
      end do
   end function dyn_group_value_ok

   recursive subroutine dyn_copy_group(schema, gidx, src, dst, depth, adopt, err)
      use capnp_union, only: capnp_which
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: gidx
      type(capnp_ptr_t), intent(in) :: src, dst
      integer, intent(in) :: depth
      logical, intent(in) :: adopt
      integer, intent(out) :: err
      type(capnp_ptr_t) :: fl, f
      integer(int64) :: i
      integer :: disc
      err = CAPNP_OK
      if (depth > SCHEMA_WALK_LIMIT) then
         err = CAPNP_ERR_DEPTH
         return
      end if
      fl = node_struct_fields(schema%nodes(gidx), err)
      if (err /= CAPNP_OK) return
      disc = NO_DISCRIMINANT
      if (node_struct_discriminant_count(schema%nodes(gidx)) > 0) then
         disc = capnp_which(src, int(node_struct_discriminant_offset(schema%nodes(gidx))))
      end if
      do i = 0_int64, capnp_list_len(fl) - 1_int64
         f = capnp_list_get_struct(fl, int(i), err)
         if (err /= CAPNP_OK) return
         if (field_discriminant(f) == NO_DISCRIMINANT) cycle
         if (field_discriminant(f) /= disc) cycle
         call dyn_copy_member(schema, gidx, f, src, dst, .true., depth, adopt, err)
         if (err /= CAPNP_OK) return
         exit
      end do
      do i = 0_int64, capnp_list_len(fl) - 1_int64
         f = capnp_list_get_struct(fl, int(i), err)
         if (err /= CAPNP_OK) return
         if (field_discriminant(f) /= NO_DISCRIMINANT) cycle
         call dyn_copy_member(schema, gidx, f, src, dst, .false., depth, adopt, err)
         if (err /= CAPNP_OK) return
      end do
   end subroutine dyn_copy_group

   !> One dst.set(field, src.get(field)) of the group copy. Data bits are
   !> copied raw: both sides share the field default. A null pointer is
   !> skipped unless it is the active arm. set() then writes the schema
   !> default, or an empty Text, Data, List, or 0-word struct. adopt()
   !> writes that default too. A null struct with no default is allocated
   !> at the schema size. A null text, data, or list stays null.
   recursive subroutine dyn_copy_member(schema, gidx, f, src, dst, active, depth, &
                                         adopt, err)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: gidx, depth
      type(capnp_ptr_t), intent(in) :: f, src, dst
      logical, intent(in) :: active, adopt
      integer, intent(out) :: err
      type(capnp_ptr_t) :: t, q, elem
      integer(int64) :: off
      integer :: cidx, slot
      if (associated(dst%msg)) then
         call capnp_seg_live(dst, err)
         if (err /= CAPNP_OK) return
      end if
      call dyn_reject_stale(dst, err)
      if (err /= CAPNP_OK) return
      call dyn_set_in_union(schema, gidx, dst, f, err)
      if (err /= CAPNP_OK) return
      if (field_which(f) == FIELD_GROUP) then
         cidx = dyn_node_by_id(schema, field_group_type_id(f))
         if (cidx == 0) then
            err = CAPNP_ERR_ARG
            return
         end if
         call dyn_clear_slots(schema, cidx, dst, depth + 1, .false., err)
         if (err /= CAPNP_OK) return
         call dyn_copy_group(schema, cidx, src, dst, depth + 1, adopt, err)
         return
      end if
      t = field_slot_type(f, err)
      if (err /= CAPNP_OK) return
      off = field_slot_offset(f)
      select case (type_which(t))
      case (TYPE_BOOL)
         call capnp_set_bool(dst, off, capnp_get_bool(src, off), err)
      case (TYPE_INT8, TYPE_UINT8)
         call capnp_set_i8(dst, off, capnp_get_i8(src, off), err)
      case (TYPE_INT16, TYPE_UINT16, TYPE_ENUM)
         call capnp_set_i16(dst, off*2_int64, capnp_get_i16(src, off*2_int64), err)
      case (TYPE_INT32, TYPE_UINT32, TYPE_FLOAT32)
         call capnp_set_i32(dst, off*4_int64, capnp_get_i32(src, off*4_int64), err)
      case (TYPE_INT64, TYPE_UINT64, TYPE_FLOAT64)
         call capnp_set_i64(dst, off*8_int64, capnp_get_i64(src, off*8_int64), err)
      case (TYPE_TEXT, TYPE_DATA, TYPE_LIST, TYPE_STRUCT, TYPE_INTERFACE, TYPE_ANY_POINTER)
         slot = int(off)
         q = capnp_getp(src, slot, err)
         if (err /= CAPNP_OK) return
         if (q%kind == CAPNP_PK_NULL) then
            if (.not. active) return
            q = value_pointer(field_slot_default(f, err), err)
            if (err /= CAPNP_OK) return
         end if
         if (q%kind == CAPNP_PK_NULL .and. active) then
            if (adopt) then
               if (type_which(t) /= TYPE_STRUCT) return
               cidx = dyn_node_by_id(schema, type_type_id(t))
               if (cidx == 0) then
                  q = capnp_new_struct(dst%msg, 0, 0, err)
               else
                  q = capnp_new_struct(dst%msg, &
                     node_struct_data_words(schema%nodes(cidx)), &
                     node_struct_pointer_count(schema%nodes(cidx)), err)
                  if (err == CAPNP_OK) q%schema_id = node_id(schema%nodes(cidx))
               end if
               if (err /= CAPNP_OK) return
            else
            select case (type_which(t))
            case (TYPE_TEXT)
               q = capnp_new_list(dst%msg, CAPNP_SZ_BYTE, 1_int64, err)
            case (TYPE_DATA)
               q = capnp_new_list(dst%msg, CAPNP_SZ_BYTE, 0_int64, err)
            case (TYPE_STRUCT)
               q = capnp_new_struct(dst%msg, 0, 0, err)
            case (TYPE_LIST)
               elem = type_list_element(t, err)
               if (err /= CAPNP_OK) return
               if (type_which(elem) == TYPE_STRUCT) then
                  ! layout.c++ readListPointer (2269) returns
                  ! ListReader(INLINE_COMPOSITE) with zero struct sizes
                  ! (layout.h:762). setListPointer (1920) writes that tag.
                  ! initStructList (dynamic.c++:724) and an explicit empty
                  ! default keep structSizeFromSchema in the tag.
                  q = capnp_new_composite_list(dst%msg, 0_int64, 0, 0, err)
               else
                  q = capnp_new_list(dst%msg, dyn_list_esize(type_which(elem)), 0_int64, err)
               end if
            end select
            if (err /= CAPNP_OK) return
            end if
         else if (q%kind /= CAPNP_PK_NULL .and. q%kind /= CAPNP_PK_CAP) then
            q = capnp_copy(dst%msg, q, err)
            if (err /= CAPNP_OK) return
         end if
         call capnp_setp(dst, slot, q, err)
      end select
   end subroutine dyn_copy_member

   !> cap_count, when present, is the size of the message's capability
   !> table. An index outside it is CAPNP_ERR_KIND, where layout.c++
   !> readCapabilityPointer throws for an invalid capability pointer.
   !> The slot must hold the capability word itself, and any other word,
   !> including a far pointer, is CAPNP_ERR_KIND.
   function capnp_dyn_get_capability(schema, idx, p, fname, err, cap_count) result(capidx)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      type(capnp_ptr_t), intent(in) :: p
      character(len=*), intent(in) :: fname
      integer, intent(out) :: err
      integer(int64), intent(in), optional :: cap_count
      integer(int64) :: capidx
      type(capnp_ptr_t) :: value, f, t
      capidx = 0_int64
      call dyn_field(schema, idx, fname, f, err)
      if (err /= CAPNP_OK) return
      call dyn_require_active(schema, idx, p, f, err)
      if (err /= CAPNP_OK) return
      t = field_slot_type(f, err)
      if (err /= CAPNP_OK) return
      if (type_which(t) /= TYPE_INTERFACE) then
         if (type_which(t) /= TYPE_ANY_POINTER) then
            err = CAPNP_ERR_KIND
            return
         end if
         if (.not. any_accepts(t, CAPNP_PK_CAP)) then
            err = CAPNP_ERR_KIND
            return
         end if
      end if
      call dyn_pointer_readable(p, int(field_slot_offset(f)), err)
      if (err /= CAPNP_OK) return
      value = capnp_getp_cap(p, int(field_slot_offset(f)), err)
      if (err /= CAPNP_OK) return
      if (value%kind == CAPNP_PK_NULL) return
      if (value%kind /= CAPNP_PK_CAP) then
         err = CAPNP_ERR_KIND
         return
      end if
      call dyn_cap_in_table(value, err, cap_count)
      if (err == CAPNP_OK) capidx = value%capidx
   end function capnp_dyn_get_capability

   !> interface_id, when present and non-zero, is the capability interface.
   !> capnp_dyn_setp accepts it when dyn_iface_extends is true, as
   !> dynamic.c++ Builder::set (636-644) requires. A mismatch returns
   !> CAPNP_ERR_KIND and does not store the capability. Absent or zero
   !> skips that check.
   subroutine capnp_dyn_set_capability(schema, idx, p, fname, capidx, err, &
                                       interface_id)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      type(capnp_ptr_t), intent(in) :: p
      character(len=*), intent(in) :: fname
      integer(int64), intent(in) :: capidx
      integer, intent(out) :: err
      integer(int64), intent(in), optional :: interface_id
      type(capnp_ptr_t) :: value
      if (capidx < 0_int64 .or. capidx > 4294967295_int64) then
         err = CAPNP_ERR_ARG
         return
      end if
      value = capnp_ptr_t()
      if (associated(p%msg)) then
         value%msg => p%msg
         value%live_gen = p%live_gen
      end if
      value%kind = CAPNP_PK_CAP
      value%capidx = capidx
      if (present(interface_id)) value%schema_id = interface_id
      call capnp_dyn_setp(schema, idx, p, fname, value, err)
   end subroutine capnp_dyn_set_capability

   !> Struct view of an anyPointer field. schema is intent(inout) because
   !> a missing value is filled from the reader default cache. See
   !> capnp_dyn_getp.
   function capnp_dyn_get_any_struct(schema, idx, p, fname, err) result(value)
      type(capnp_dyn_schema_t), intent(inout) :: schema
      integer, intent(in) :: idx
      type(capnp_ptr_t), intent(in) :: p
      character(len=*), intent(in) :: fname
      integer, intent(out) :: err
      type(capnp_ptr_t) :: value, f, t
      value = capnp_ptr_t()
      call dyn_field(schema, idx, fname, f, err)
      if (err /= CAPNP_OK) return
      if (field_which(f) == FIELD_GROUP) then
         err = CAPNP_ERR_KIND
         return
      end if
      t = field_slot_type(f, err)
      if (err /= CAPNP_OK) return
      if (.not. any_accepts(t, CAPNP_PK_STRUCT)) then
         err = CAPNP_ERR_KIND
         return
      end if
      value = capnp_dyn_getp(schema, idx, p, fname, err)
      if (err /= CAPNP_OK .or. value%kind == CAPNP_PK_NULL) return
      if (value%kind /= CAPNP_PK_STRUCT) err = CAPNP_ERR_KIND
   end function capnp_dyn_get_any_struct

   !> List view of an anyPointer field. schema is intent(inout) because
   !> a missing value is filled from the reader default cache. See
   !> capnp_dyn_getp.
   function capnp_dyn_get_any_list(schema, idx, p, fname, err) result(value)
      type(capnp_dyn_schema_t), intent(inout) :: schema
      integer, intent(in) :: idx
      type(capnp_ptr_t), intent(in) :: p
      character(len=*), intent(in) :: fname
      integer, intent(out) :: err
      type(capnp_ptr_t) :: value, f, t
      value = capnp_ptr_t()
      call dyn_field(schema, idx, fname, f, err)
      if (err /= CAPNP_OK) return
      if (field_which(f) == FIELD_GROUP) then
         err = CAPNP_ERR_KIND
         return
      end if
      t = field_slot_type(f, err)
      if (err /= CAPNP_OK) return
      if (.not. any_accepts(t, CAPNP_PK_LIST)) then
         err = CAPNP_ERR_KIND
         return
      end if
      value = capnp_dyn_getp(schema, idx, p, fname, err)
      if (err /= CAPNP_OK .or. value%kind == CAPNP_PK_NULL) return
      if (value%kind /= CAPNP_PK_LIST) err = CAPNP_ERR_KIND
   end function capnp_dyn_get_any_list

   !> New struct in a struct field. A group field is cleared like
   !> dynamic.c++ clear and returns p. An AnyPointer field is cleared and
   !> the result is null, for capnp_dyn_setp to fill.
   function capnp_dyn_init_struct(schema, idx, p, fname, err) result(value)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      type(capnp_ptr_t), intent(in) :: p
      character(len=*), intent(in) :: fname
      integer, intent(out) :: err
      type(capnp_ptr_t) :: value, f, t
      integer :: nidx, slot
      value = capnp_ptr_t()
      call dyn_field(schema, idx, fname, f, err)
      if (err /= CAPNP_OK) return
      t = field_slot_type(f, err)
      if (err /= CAPNP_OK) return
      call dyn_init_target(schema, idx, p, f, t, TYPE_STRUCT, err)
      if (err /= CAPNP_OK) return
      call dyn_reject_stale(p, err)
      if (err /= CAPNP_OK) return
      ! dynamic.c++ init (672-706) runs setInUnion before any check.
      call dyn_set_in_union(schema, idx, p, f, err)
      if (err /= CAPNP_OK) return
      if (field_which(f) == FIELD_GROUP) then
         nidx = dyn_node_by_id(schema, field_group_type_id(f))
         if (nidx == 0) then
            err = CAPNP_ERR_ARG
            return
         end if
         call dyn_clear_slots(schema, nidx, p, 0, .false., err)
         if (err == CAPNP_OK) value = p
         return
      end if
      if (type_which(t) /= TYPE_STRUCT .and. type_which(t) /= TYPE_ANY_POINTER) then
         err = CAPNP_ERR_KIND
         return
      end if
      slot = int(field_slot_offset(f))
      if (slot < 0 .or. slot >= p%pwords) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (type_which(t) == TYPE_ANY_POINTER) then
         call capnp_setp(p, slot, capnp_ptr_t(), err)
         return
      end if
      nidx = dyn_node_by_id(schema, type_type_id(t))
      if (nidx == 0) then
         err = CAPNP_ERR_ARG
         return
      end if
      call capnp_seg_live(p, err)
      if (err /= CAPNP_OK) return
      value = capnp_new_struct(p%msg, node_struct_data_words(schema%nodes(nidx)), &
                               node_struct_pointer_count(schema%nodes(nidx)), err)
      if (err /= CAPNP_OK) return
      value%schema_id = node_id(schema%nodes(nidx))
      call capnp_setp(p, slot, value, err)
      if (err /= CAPNP_OK) value = capnp_ptr_t()
   end function capnp_dyn_init_struct

   function capnp_dyn_init_list(schema, idx, p, fname, n, err) result(value)
      type(capnp_dyn_schema_t), intent(in) :: schema
      integer, intent(in) :: idx
      type(capnp_ptr_t), intent(in) :: p
      character(len=*), intent(in) :: fname
      integer(int64), intent(in) :: n
      integer, intent(out) :: err
      type(capnp_ptr_t) :: value, f, t, elem
      integer :: nidx, slot
      integer(int64) :: nb
      value = capnp_ptr_t()
      call dyn_field(schema, idx, fname, f, err)
      if (err /= CAPNP_OK) return
      t = field_slot_type(f, err)
      if (err /= CAPNP_OK) return
      call dyn_init_target(schema, idx, p, f, t, TYPE_LIST, err)
      if (err /= CAPNP_OK) return
      call dyn_reject_stale(p, err)
      if (err /= CAPNP_OK) return
      ! dynamic.c++ init(field, size) (708-752) runs setInUnion before any
      ! check, so a failed init still selects the arm.
      call dyn_set_in_union(schema, idx, p, f, err)
      if (err /= CAPNP_OK) return
      select case (type_which(t))
      case (TYPE_LIST, TYPE_TEXT, TYPE_DATA)
      case default
         err = CAPNP_ERR_KIND
         return
      end select
      if (n < 0_int64) then
         err = CAPNP_ERR_ARG
         return
      end if
      slot = int(field_slot_offset(f))
      if (slot < 0 .or. slot >= p%pwords) then
         err = CAPNP_ERR_BOUNDS
         return
      end if
      if (type_which(t) /= TYPE_LIST) then
         ! A zeroed blob of n bytes, as initBlob makes. Text adds its NUL.
         nb = n
         if (type_which(t) == TYPE_TEXT .and. n < huge(n)) nb = n + 1_int64
         call capnp_seg_live(p, err)
         if (err /= CAPNP_OK) return
         value = capnp_new_list(p%msg, CAPNP_SZ_BYTE, nb, err)
         if (err == CAPNP_OK) call capnp_setp(p, slot, value, err)
         if (err /= CAPNP_OK) value = capnp_ptr_t()
         return
      end if
      elem = type_list_element(t, err)
      if (err /= CAPNP_OK) return
      if (type_which(elem) == TYPE_STRUCT) then
         nidx = dyn_node_by_id(schema, type_type_id(elem))
         if (nidx == 0) then
            err = CAPNP_ERR_ARG
            return
         end if
         call capnp_seg_live(p, err)
         if (err /= CAPNP_OK) return
         value = capnp_new_composite_list(p%msg, n, node_struct_data_words(schema%nodes(nidx)), &
                                          node_struct_pointer_count(schema%nodes(nidx)), err)
         value%schema_id = type_type_id(elem)
      else
         call capnp_seg_live(p, err)
         if (err /= CAPNP_OK) return
         value = capnp_new_list(p%msg, dyn_list_esize(type_which(elem)), n, err)
      end if
      if (err /= CAPNP_OK) then
         value = capnp_ptr_t()
         return
      end if
      call capnp_setp(p, slot, value, err)
      if (err /= CAPNP_OK) value = capnp_ptr_t()
   end function capnp_dyn_init_list

   !> Wire element size of a non-struct list element type, as dynamic.c++
   !> elementSizeFor (70-97) maps it.
   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function dyn_list_esize(tw) result(esize)
      integer, intent(in) :: tw
      integer :: esize
      select case (tw)
      case (TYPE_VOID); esize = CAPNP_SZ_VOID
      case (TYPE_BOOL); esize = CAPNP_SZ_BIT
      case (TYPE_INT8, TYPE_UINT8); esize = CAPNP_SZ_BYTE
      case (TYPE_INT16, TYPE_UINT16, TYPE_ENUM); esize = CAPNP_SZ_TWO
      case (TYPE_INT32, TYPE_UINT32, TYPE_FLOAT32); esize = CAPNP_SZ_FOUR
      case (TYPE_INT64, TYPE_UINT64, TYPE_FLOAT64); esize = CAPNP_SZ_EIGHT
      case (TYPE_TEXT, TYPE_DATA, TYPE_LIST, TYPE_ANY_POINTER, TYPE_INTERFACE)
         esize = CAPNP_SZ_PTR
      case default
         ! Unknown dynamic element tags are forward-compatible void lists
         ! in Cap'n Proto C++ 1.4.0.
         esize = CAPNP_SZ_VOID
      end select
   end function dyn_list_esize

   !> Structural checks from capnp 1.4.0 SchemaLoader::Validator for the
   !> node kinds this library reads. A failed check is CAPNP_ERR_ARG.
   !> Reader failures keep their own codes. A group that is larger than
   !> its parent is not a failure: C++ rewrites the parent larger.
   subroutine dyn_reject_kind_ids(nodes, err)
      type(capnp_ptr_t), intent(in) :: nodes(:)
      integer, intent(out) :: err
      integer(int64), allocatable :: ids(:)
      integer, allocatable :: kinds(:), ord(:)
      integer :: n, i, j, k, stat
      integer(int64) :: idk
      err = CAPNP_OK
      n = size(nodes)
      if (n < 2) return
      allocate (ids(n), kinds(n), ord(n), stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      do i = 1, n
         ids(i) = node_id(nodes(i))
         kinds(i) = node_which(nodes(i))
         ord(i) = i
      end do
      do i = 2, n
         k = ord(i)
         idk = ids(k)
         j = i
         do while (j > 1)
            if (ids(ord(j - 1)) <= idk) exit
            ord(j) = ord(j - 1)
            j = j - 1
         end do
         ord(j) = k
      end do
      do i = 2, n
         if (ids(ord(i - 1)) == ids(ord(i))) then
            if (kinds(ord(i - 1)) /= kinds(ord(i))) then
               err = CAPNP_ERR_ARG
               return
            end if
         end if
      end do
   end subroutine dyn_reject_kind_ids

   subroutine dyn_validate_nodes(schema, err)
      type(capnp_dyn_schema_t), intent(in), target :: schema
      integer, intent(out) :: err
      type(dyn_check_t) :: chk
      integer :: i
      err = CAPNP_OK
      if (.not. allocated(schema%nodes)) return
      chk%nodes => schema%nodes
      call dyn_reject_kind_ids(schema%nodes, err)
      if (err /= CAPNP_OK) return
      do i = 1, size(schema%nodes)
         call dyn_check_generic(schema%nodes(i), err)
         if (err /= CAPNP_OK) return
         select case (node_which(schema%nodes(i)))
         case (NODE_STRUCT)
            call dyn_check_struct(chk, schema%nodes(i), err)
         case (NODE_ENUM)
            call dyn_check_enum(schema%nodes(i), err)
         case (NODE_INTERFACE)
            call dyn_check_interface(chk, schema%nodes(i), err)
         case (NODE_CONST)
            call dyn_check_const(chk, schema%nodes(i), err)
         case (NODE_ANNOTATION)
            call dyn_check_annotation(chk, schema%nodes(i), err)
         end select
         if (err /= CAPNP_OK) return
         call dyn_check_deps(schema%nodes(i), err)
         if (err /= CAPNP_OK) return
      end do
   end subroutine dyn_validate_nodes

   !> SchemaLoader::load builds the default-brand dependencies of each
   !> node (makeBrandedDependencies): slot types, the constant type, and
   !> the superclass, parameter and result brands. makeDep reaches
   !> KJ_UNREACHABLE, and load throws, for a Type or AnyPointer tag it
   !> does not know on that walk. The validator alone allows those tags.
   subroutine dyn_check_deps(node, err)
      type(capnp_ptr_t), intent(in) :: node
      integer, intent(out) :: err
      type(capnp_ptr_t) :: items, item, typ
      integer :: n, i
      err = CAPNP_OK
      select case (node_which(node))
      case (NODE_STRUCT)
         items = node_struct_fields(node, err)
         if (err /= CAPNP_OK) return
         call dyn_bounded_list(items, n, err)
         if (err /= CAPNP_OK) return
         do i = 0, n - 1
            item = capnp_list_get_struct(items, i, err)
            if (err /= CAPNP_OK) return
            if (field_which(item) /= FIELD_SLOT) cycle
            typ = field_slot_type(item, err)
            if (err /= CAPNP_OK) return
            call dyn_dep_type(typ, 0, err)
            if (err /= CAPNP_OK) return
         end do
      case (NODE_CONST)
         typ = node_const_type(node, err)
         if (err /= CAPNP_OK) return
         call dyn_dep_type(typ, 0, err)
      case (NODE_INTERFACE)
         items = node_interface_superclasses(node, err)
         if (err /= CAPNP_OK) return
         call dyn_bounded_list(items, n, err)
         if (err /= CAPNP_OK) return
         do i = 0, n - 1
            item = capnp_list_get_struct(items, i, err)
            if (err /= CAPNP_OK) return
            typ = capnp_getp(item, 0, err)
            if (err /= CAPNP_OK) return
            call dyn_dep_brand(typ, 0, err)
            if (err /= CAPNP_OK) return
         end do
         items = node_interface_methods(node, err)
         if (err /= CAPNP_OK) return
         call dyn_bounded_list(items, n, err)
         if (err /= CAPNP_OK) return
         do i = 0, n - 1
            item = capnp_list_get_struct(items, i, err)
            if (err /= CAPNP_OK) return
            typ = method_param_brand(item, err)
            if (err /= CAPNP_OK) return
            call dyn_dep_brand(typ, 0, err)
            if (err /= CAPNP_OK) return
            typ = method_result_brand(item, err)
            if (err /= CAPNP_OK) return
            call dyn_dep_brand(typ, 0, err)
            if (err /= CAPNP_OK) return
         end do
      end select
   end subroutine dyn_check_deps

   !> One makeDep step on a Type. A brand recurses through its bound types.
   recursive subroutine dyn_dep_type(typ, depth, err)
      type(capnp_ptr_t), intent(in) :: typ
      integer, intent(in) :: depth
      integer, intent(out) :: err
      type(capnp_ptr_t) :: child
      err = CAPNP_OK
      if (depth > SCHEMA_WALK_LIMIT) then
         err = CAPNP_ERR_DEPTH
         return
      end if
      if (typ%kind == CAPNP_PK_NULL) return
      select case (type_which(typ))
      case (TYPE_VOID:TYPE_DATA)
      case (TYPE_STRUCT, TYPE_ENUM, TYPE_INTERFACE)
         child = type_brand(typ, err)
         if (err /= CAPNP_OK) return
         call dyn_dep_brand(child, depth + 1, err)
      case (TYPE_LIST)
         child = type_list_element(typ, err)
         if (err /= CAPNP_OK) return
         call dyn_dep_type(child, depth + 1, err)
      case (TYPE_ANY_POINTER)
         select case (type_anyptr_which(typ))
         case (ANYPTR_UNCONSTRAINED, ANYPTR_PARAMETER, ANYPTR_IMPLICIT)
         case default
            err = CAPNP_ERR_ARG
         end select
      case default
         err = CAPNP_ERR_ARG
      end select
   end subroutine dyn_dep_type

   !> makeBranded on a brand: each bound type of a bind scope is a makeDep
   !> step. Unknown scope and binding tags are skipped.
   recursive subroutine dyn_dep_brand(brand, depth, err)
      type(capnp_ptr_t), intent(in) :: brand
      integer, intent(in) :: depth
      integer, intent(out) :: err
      type(capnp_ptr_t) :: scopes, scope, binds, binding, typ
      integer :: ns, nb, i, j
      err = CAPNP_OK
      if (brand%kind /= CAPNP_PK_STRUCT) return
      scopes = brand_scopes(brand, err)
      if (err /= CAPNP_OK) return
      call dyn_bounded_list(scopes, ns, err)
      if (err /= CAPNP_OK) return
      do i = 0, ns - 1
         scope = capnp_list_get_struct(scopes, i, err)
         if (err /= CAPNP_OK) return
         if (scope_which(scope) /= SCOPE_BIND) cycle
         binds = scope_bindings(scope, err)
         if (err /= CAPNP_OK) return
         call dyn_bounded_list(binds, nb, err)
         if (err /= CAPNP_OK) return
         do j = 0, nb - 1
            binding = capnp_list_get_struct(binds, j, err)
            if (err /= CAPNP_OK) return
            if (binding_which(binding) /= BINDING_BOUND_TYPE) cycle
            typ = binding_type(binding, err)
            if (err /= CAPNP_OK) return
            call dyn_dep_type(typ, depth + 1, err)
            if (err /= CAPNP_OK) return
         end do
      end do
   end subroutine dyn_dep_brand

   subroutine dyn_check_generic(node, err)
      type(capnp_ptr_t), intent(in) :: node
      integer, intent(out) :: err
      type(capnp_ptr_t) :: params
      integer :: n
      params = node_parameters(node, err)
      if (err /= CAPNP_OK) return
      call dyn_bounded_list(params, n, err)
      if (err /= CAPNP_OK) return
      if (n > 0 .and. .not. node_is_generic(node)) err = CAPNP_ERR_ARG
   end subroutine dyn_check_generic

   subroutine dyn_check_struct(chk, node, err)
      type(dyn_check_t), intent(inout) :: chk
      type(capnp_ptr_t), intent(in) :: node
      integer, intent(out) :: err
      type(capnp_ptr_t) :: fields, f, typ, val
      logical, allocatable :: saw_order(:), saw_disc(:)
      integer :: n, i, dc, bits, co, dv, disc_pos, which
      integer :: explicit_ord, next_ord, stat
      integer(int64) :: dbits, off1, prod, doff
      logical :: is_ptr
      err = CAPNP_OK
      dbits = int(node_struct_data_words(node), int64)*64_int64
      dc = node_struct_discriminant_count(node)
      fields = node_struct_fields(node, err)
      if (err /= CAPNP_OK) return
      call dyn_bounded_list(fields, n, err)
      if (err /= CAPNP_OK) return
      if (dc > 0) then
         if (dc == 1 .or. dc > n) then
            err = CAPNP_ERR_ARG
            return
         end if
         doff = node_struct_discriminant_offset(node)
         prod = (doff + 1_int64)*16_int64
         if (prod > dbits) then
            err = CAPNP_ERR_ARG
            return
         end if
      end if
      allocate (saw_order(0:max(n - 1, 0)), stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      saw_order = .false.
      if (dc > 0) then
         allocate (saw_disc(0:dc - 1), stat=stat)
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            return
         end if
         saw_disc = .false.
      end if
      disc_pos = 0
      next_ord = 0
      call dyn_reject_dup_names(1, fields, n, err)
      if (err /= CAPNP_OK) return
      do i = 0, n - 1
         f = capnp_list_get_struct(fields, i, err)
         if (err /= CAPNP_OK) return
         call struct_or_null(f, err)
         if (err /= CAPNP_OK) return
         co = field_code_order(f)
         call dyn_reject_code_order(co, n, saw_order, err)
         if (err /= CAPNP_OK) return
         which = int(capnp_get_u16(f, 10_int64))
         if (which == 1) then
            explicit_ord = int(capnp_get_u16(f, 12_int64))
            if (explicit_ord < next_ord) then
               err = CAPNP_ERR_ARG
               return
            end if
            next_ord = explicit_ord + 1
         end if
         dv = field_discriminant(f)
         if (dv /= NO_DISCRIMINANT) then
            if (dc <= 0 .or. dv < 0 .or. dv >= dc) then
               err = CAPNP_ERR_ARG
               return
            end if
            if (saw_disc(dv)) then
               err = CAPNP_ERR_ARG
               return
            end if
            saw_disc(dv) = .true.
            disc_pos = disc_pos + 1
         end if
         select case (field_which(f))
         case (FIELD_SLOT)
            typ = field_slot_type(f, err)
            if (err /= CAPNP_OK) return
            val = field_slot_default(f, err)
            if (err /= CAPNP_OK) return
            call dyn_check_typed_value(chk, typ, val, bits, is_ptr, err)
            if (err /= CAPNP_OK) return
            off1 = field_slot_offset(f) + 1_int64
            prod = int(bits, int64)*off1
            if (prod > dbits) then
               err = CAPNP_ERR_ARG
               return
            end if
            prod = 0_int64
            if (is_ptr) prod = off1
            if (prod > int(node_struct_pointer_count(node), int64)) then
               err = CAPNP_ERR_ARG
               return
            end if
         case (FIELD_GROUP)
            call dyn_bind_group(chk, field_group_type_id(f), node_id(node), err)
            if (err /= CAPNP_OK) return
         end select
      end do
      if (disc_pos /= dc) err = CAPNP_ERR_ARG
      if (err /= CAPNP_OK) return
      if (.not. node_struct_is_group(node)) return
      if (node_scope_id(node) == 0_int64) then
         err = CAPNP_ERR_ARG
         return
      end if
      call dyn_note_kind(chk, node_scope_id(node), NODE_STRUCT, err)
      if (err /= CAPNP_OK) return
      call dyn_require_struct_size(chk%nodes, node_scope_id(node), &
                                   node_struct_data_words(node), &
                                   node_struct_pointer_count(node), err)
   end subroutine dyn_check_struct

   !> One struct may reference a group, and that struct must be the group's
   !> scope. A missing node stays an unknown struct until it loads.
   subroutine dyn_bind_group(chk, group_id, parent_id, err)
      type(dyn_check_t), intent(inout) :: chk
      integer(int64), intent(in) :: group_id, parent_id
      integer, intent(out) :: err
      integer :: i, n, stat
      integer(int64), allocatable :: new_id(:), new_parent(:)
      err = CAPNP_OK
      if (parent_id == 0_int64 .or. group_id == parent_id) then
         err = CAPNP_ERR_ARG
         return
      end if
      do i = 1, chk%ngrp
         if (chk%grp_id(i) == group_id) then
            if (chk%grp_parent(i) /= parent_id) err = CAPNP_ERR_ARG
            return
         end if
      end do
      if (associated(chk%nodes)) then
         do i = 1, size(chk%nodes)
            if (node_id(chk%nodes(i)) /= group_id) cycle
            if (node_which(chk%nodes(i)) /= NODE_STRUCT .or. &
                .not. node_struct_is_group(chk%nodes(i)) .or. &
                node_scope_id(chk%nodes(i)) /= parent_id) then
               err = CAPNP_ERR_ARG
               return
            end if
            exit
         end do
      end if
      call dyn_note_kind(chk, group_id, NODE_STRUCT, err)
      if (err /= CAPNP_OK) return
      if (.not. allocated(chk%grp_id)) then
         allocate (chk%grp_id(8), chk%grp_parent(8), stat=stat)
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            return
         end if
      else if (chk%ngrp >= size(chk%grp_id)) then
         n = size(chk%grp_id)
         allocate (new_id(n*2), new_parent(n*2), stat=stat)
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            return
         end if
         new_id(1:n) = chk%grp_id
         new_parent(1:n) = chk%grp_parent
         deallocate (chk%grp_id, chk%grp_parent)
         allocate (chk%grp_id(n*2), chk%grp_parent(n*2), stat=stat)
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            return
         end if
         chk%grp_id(1:n) = new_id(1:n)
         chk%grp_parent(1:n) = new_parent(1:n)
      end if
      chk%ngrp = chk%ngrp + 1
      chk%grp_id(chk%ngrp) = group_id
      chk%grp_parent(chk%ngrp) = parent_id
   end subroutine dyn_bind_group

   !> Raise a struct to at least these data-word and pointer counts. A
   !> group applies the same counts to its scope, so each nested group
   !> raises the struct that stores the words.
   recursive subroutine dyn_require_struct_size(nodes, id, dwords, pwords, err)
      type(capnp_ptr_t), intent(in) :: nodes(:)
      integer(int64), intent(in) :: id
      integer, intent(in) :: dwords, pwords
      integer, intent(out) :: err
      integer :: i, dw, pw, nd, np
      err = CAPNP_OK
      do i = 1, size(nodes)
         if (node_id(nodes(i)) /= id) cycle
         if (node_which(nodes(i)) /= NODE_STRUCT) return
         dw = node_struct_data_words(nodes(i))
         pw = node_struct_pointer_count(nodes(i))
         nd = dw
         np = pw
         if (dwords > nd) nd = dwords
         if (pwords > np) np = pwords
         if (nd == dw .and. np == pw) return
         call capnp_set_u16(nodes(i), 14_int64, int(nd, int32), err)
         if (err /= CAPNP_OK) return
         call capnp_set_u16(nodes(i), 24_int64, int(np, int32), err)
         if (err /= CAPNP_OK) return
         if (node_struct_is_group(nodes(i))) then
            call dyn_require_struct_size(nodes, node_scope_id(nodes(i)), nd, np, err)
         end if
         return
      end do
   end subroutine dyn_require_struct_size

   subroutine dyn_check_enum(node, err)
      type(capnp_ptr_t), intent(in) :: node
      integer, intent(out) :: err
      type(capnp_ptr_t) :: items, item
      logical, allocatable :: saw(:)
      integer :: n, i, co, stat
      err = CAPNP_OK
      items = node_enumerants(node, err)
      if (err /= CAPNP_OK) return
      call dyn_bounded_list(items, n, err)
      if (err /= CAPNP_OK) return
      allocate (saw(0:max(n - 1, 0)), stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      saw = .false.
      call dyn_reject_dup_names(2, items, n, err)
      if (err /= CAPNP_OK) return
      do i = 0, n - 1
         item = capnp_list_get_struct(items, i, err)
         if (err /= CAPNP_OK) return
         co = int(capnp_get_u16(item, 0_int64))
         call dyn_reject_code_order(co, n, saw, err)
         if (err /= CAPNP_OK) return
      end do
   end subroutine dyn_check_enum

   subroutine dyn_check_interface(chk, node, err)
      type(dyn_check_t), intent(inout) :: chk
      type(capnp_ptr_t), intent(in) :: node
      integer, intent(out) :: err
      type(capnp_ptr_t) :: items, item, brand
      logical, allocatable :: saw(:)
      integer :: n, i, co, stat
      err = CAPNP_OK
      items = node_interface_superclasses(node, err)
      if (err /= CAPNP_OK) return
      call dyn_bounded_list(items, n, err)
      if (err /= CAPNP_OK) return
      do i = 0, n - 1
         item = capnp_list_get_struct(items, i, err)
         if (err /= CAPNP_OK) return
         call dyn_note_kind(chk, superclass_id(item), NODE_INTERFACE, err)
         if (err /= CAPNP_OK) return
         brand = capnp_getp(item, 0, err)
         if (err /= CAPNP_OK) return
         call dyn_check_brand(chk, brand, err)
         if (err /= CAPNP_OK) return
      end do
      items = node_interface_methods(node, err)
      if (err /= CAPNP_OK) return
      call dyn_bounded_list(items, n, err)
      if (err /= CAPNP_OK) return
      allocate (saw(0:max(n - 1, 0)), stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      saw = .false.
      call dyn_reject_dup_names(3, items, n, err)
      if (err /= CAPNP_OK) return
      do i = 0, n - 1
         item = capnp_list_get_struct(items, i, err)
         if (err /= CAPNP_OK) return
         co = int(capnp_get_u16(item, 0_int64))
         call dyn_reject_code_order(co, n, saw, err)
         if (err /= CAPNP_OK) return
         call dyn_note_kind(chk, method_param_struct_type(item), NODE_STRUCT, err)
         if (err /= CAPNP_OK) return
         brand = method_param_brand(item, err)
         if (err /= CAPNP_OK) return
         call dyn_check_brand(chk, brand, err)
         if (err /= CAPNP_OK) return
         call dyn_note_kind(chk, method_result_struct_type(item), NODE_STRUCT, err)
         if (err /= CAPNP_OK) return
         brand = method_result_brand(item, err)
         if (err /= CAPNP_OK) return
         call dyn_check_brand(chk, brand, err)
         if (err /= CAPNP_OK) return
      end do
   end subroutine dyn_check_interface

   subroutine dyn_check_const(chk, node, err)
      type(dyn_check_t), intent(inout) :: chk
      type(capnp_ptr_t), intent(in) :: node
      integer, intent(out) :: err
      type(capnp_ptr_t) :: typ, val
      integer :: bits
      logical :: is_ptr
      typ = node_const_type(node, err)
      if (err /= CAPNP_OK) return
      val = node_const_value(node, err)
      if (err /= CAPNP_OK) return
      call dyn_check_typed_value(chk, typ, val, bits, is_ptr, err)
   end subroutine dyn_check_const

   subroutine dyn_check_annotation(chk, node, err)
      type(dyn_check_t), intent(inout) :: chk
      type(capnp_ptr_t), intent(in) :: node
      integer, intent(out) :: err
      type(capnp_ptr_t) :: typ
      typ = capnp_getp(node, 3, err)
      if (err /= CAPNP_OK) return
      call dyn_check_type(chk, typ, err)
   end subroutine dyn_check_annotation

   recursive subroutine dyn_check_typed_value(chk, typ, val, bits, is_ptr, err)
      type(dyn_check_t), intent(inout) :: chk
      type(capnp_ptr_t), intent(in) :: typ, val
      integer, intent(out) :: bits
      logical, intent(out) :: is_ptr
      integer, intent(out) :: err
      integer :: tw
      logical :: known
      bits = 0
      is_ptr = .false.
      call dyn_check_type(chk, typ, err)
      if (err /= CAPNP_OK) return
      call struct_or_null(val, err)
      if (err /= CAPNP_OK) return
      tw = type_which(typ)
      call dyn_type_layout(tw, bits, is_ptr, known)
      if (known .and. value_which(val) /= tw) err = CAPNP_ERR_ARG
   end subroutine dyn_check_typed_value

   recursive subroutine dyn_check_type(chk, typ, err)
      type(dyn_check_t), intent(inout) :: chk
      type(capnp_ptr_t), intent(in) :: typ
      integer, intent(out) :: err
      type(capnp_ptr_t) :: child, brand
      integer :: tw
      call struct_or_null(typ, err)
      if (err /= CAPNP_OK) return
      tw = type_which(typ)
      select case (tw)
      case (TYPE_STRUCT)
         call dyn_note_kind(chk, type_type_id(typ), NODE_STRUCT, err)
         if (err /= CAPNP_OK) return
         brand = type_brand(typ, err)
         if (err /= CAPNP_OK) return
         call dyn_check_brand(chk, brand, err)
      case (TYPE_ENUM)
         call dyn_note_kind(chk, type_type_id(typ), NODE_ENUM, err)
         if (err /= CAPNP_OK) return
         brand = type_brand(typ, err)
         if (err /= CAPNP_OK) return
         call dyn_check_brand(chk, brand, err)
      case (TYPE_INTERFACE)
         call dyn_note_kind(chk, type_type_id(typ), NODE_INTERFACE, err)
         if (err /= CAPNP_OK) return
         brand = type_brand(typ, err)
         if (err /= CAPNP_OK) return
         call dyn_check_brand(chk, brand, err)
      case (TYPE_LIST)
         child = type_list_element(typ, err)
         if (err /= CAPNP_OK) return
         call dyn_check_type(chk, child, err)
      end select
   end subroutine dyn_check_type

   recursive subroutine dyn_check_brand(chk, brand, err)
      type(dyn_check_t), intent(inout) :: chk
      type(capnp_ptr_t), intent(in) :: brand
      integer, intent(out) :: err
      type(capnp_ptr_t) :: scopes, scope, binds, binding, typ
      integer :: ns, nb, i, j
      call struct_or_null(brand, err)
      if (err /= CAPNP_OK) return
      scopes = brand_scopes(brand, err)
      if (err /= CAPNP_OK) return
      call dyn_bounded_list(scopes, ns, err)
      if (err /= CAPNP_OK) return
      do i = 0, ns - 1
         scope = capnp_list_get_struct(scopes, i, err)
         if (err /= CAPNP_OK) return
         if (scope_which(scope) /= SCOPE_BIND) cycle
         binds = scope_bindings(scope, err)
         if (err /= CAPNP_OK) return
         call dyn_bounded_list(binds, nb, err)
         if (err /= CAPNP_OK) return
         do j = 0, nb - 1
            binding = capnp_list_get_struct(binds, j, err)
            if (err /= CAPNP_OK) return
            if (binding_which(binding) /= BINDING_BOUND_TYPE) cycle
            typ = binding_type(binding, err)
            if (err /= CAPNP_OK) return
            call dyn_check_type(chk, typ, err)
            if (err /= CAPNP_OK) return
            if (.not. dyn_type_is_pointer(typ)) then
               err = CAPNP_ERR_ARG
               return
            end if
         end do
      end do
   end subroutine dyn_check_brand

   subroutine dyn_note_kind(chk, id, expected, err)
      type(dyn_check_t), intent(inout) :: chk
      integer(int64), intent(in) :: id
      integer, intent(in) :: expected
      integer, intent(out) :: err
      integer :: i, k, n, stat
      integer(int64), allocatable :: new_id(:)
      integer, allocatable :: new_kind(:)
      err = CAPNP_OK
      k = -1
      if (associated(chk%nodes)) then
         do i = 1, size(chk%nodes)
            if (node_id(chk%nodes(i)) == id) then
               k = node_which(chk%nodes(i))
               exit
            end if
         end do
      end if
      if (k >= 0) then
         if (k /= expected) err = CAPNP_ERR_ARG
         return
      end if
      do i = 1, chk%nunk
         if (chk%unk_id(i) == id) then
            if (chk%unk_kind(i) /= expected) err = CAPNP_ERR_ARG
            return
         end if
      end do
      if (.not. allocated(chk%unk_id)) then
         allocate (chk%unk_id(16), chk%unk_kind(16), stat=stat)
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            return
         end if
      else if (chk%nunk >= size(chk%unk_id)) then
         n = size(chk%unk_id)
         allocate (new_id(n*2), new_kind(n*2), stat=stat)
         if (stat /= 0) then
            err = CAPNP_ERR_ALLOC
            return
         end if
         new_id(1:n) = chk%unk_id
         new_kind(1:n) = chk%unk_kind
         call move_alloc(new_id, chk%unk_id)
         call move_alloc(new_kind, chk%unk_kind)
      end if
      chk%nunk = chk%nunk + 1
      chk%unk_id(chk%nunk) = id
      chk%unk_kind(chk%nunk) = expected
   end subroutine dyn_note_kind

   subroutine dyn_bounded_list(p, n, err)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(out) :: n
      integer, intent(out) :: err
      integer(int64) :: raw
      err = CAPNP_OK
      n = 0
      if (p%kind == CAPNP_PK_NULL) return
      if (p%kind /= CAPNP_PK_LIST) then
         err = CAPNP_ERR_KIND
         return
      end if
      raw = capnp_list_len(p)
      if (raw < 0_int64 .or. raw > int(huge(0), int64)) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      n = int(raw)
   end subroutine dyn_bounded_list

   subroutine struct_or_null(p, err)
      type(capnp_ptr_t), intent(in) :: p
      integer, intent(out) :: err
      if (p%kind == CAPNP_PK_NULL .or. p%kind == CAPNP_PK_STRUCT) then
         err = CAPNP_OK
      else
         err = CAPNP_ERR_KIND
      end if
   end subroutine struct_or_null

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function dyn_bytes_eq(a, b) result(y)
      character(len=*), intent(in) :: a, b
      logical :: y
      y = len(a) == len(b)
      if (y) y = a == b
   end function dyn_bytes_eq

   ! Convert to SIMPLE once gfortran, flang and LFortran support it.
   pure function dyn_bytes_gt(a, b) result(y)
      character(len=*), intent(in) :: a, b
      logical :: y
      integer :: i, n, ca, cb
      n = min(len(a), len(b))
      do i = 1, n
         ca = iachar(a(i:i))
         cb = iachar(b(i:i))
         if (ca /= cb) then
            y = ca > cb
            return
         end if
      end do
      y = len(a) > len(b)
   end function dyn_bytes_gt

   ! Read each member name once, sort by bytes, and reject adjacent equals.
   subroutine dyn_reject_dup_names(tag, list, n, err)
      integer, intent(in) :: tag, n
      type(capnp_ptr_t), intent(in) :: list
      integer, intent(out) :: err
      type(capnp_ptr_t) :: item
      type(dyn_nm), allocatable :: names(:)
      integer, allocatable :: ord(:)
      integer :: i, j, k, stat
      err = CAPNP_OK
      if (n < 1) return
      allocate (names(n), stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      do i = 1, n
         item = capnp_list_get_struct(list, i - 1, err)
         if (err /= CAPNP_OK) return
         call dyn_member_name(tag, item, names(i)%s, err)
         if (err /= CAPNP_OK) return
      end do
      if (n < 2) return
      allocate (ord(n), stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      do i = 1, n
         ord(i) = i
      end do
      do i = 2, n
         k = ord(i)
         j = i
         do while (j > 1)
            if (.not. dyn_bytes_gt(names(ord(j - 1))%s, names(k)%s)) exit
            ord(j) = ord(j - 1)
            j = j - 1
         end do
         ord(j) = k
      end do
      do i = 2, n
         if (dyn_bytes_eq(names(ord(i - 1))%s, names(ord(i))%s)) then
            err = CAPNP_ERR_ARG
            return
         end if
      end do
   end subroutine dyn_reject_dup_names

   subroutine dyn_member_name(tag, p, s, err)
      integer, intent(in) :: tag
      type(capnp_ptr_t), intent(in) :: p
      character(len=:), allocatable, intent(out) :: s
      integer, intent(out) :: err
      select case (tag)
      case (1)
         call field_name(p, s, err)
      case (2)
         call enumerant_name(p, s, err)
      case (3)
         call method_name(p, s, err)
      case default
         s = ''
         err = CAPNP_ERR_ARG
      end select
   end subroutine dyn_member_name

   subroutine dyn_reject_code_order(co, n, saw, err)
      integer, intent(in) :: co, n
      logical, intent(inout) :: saw(0:)
      integer, intent(out) :: err
      err = CAPNP_OK
      if (n <= 0 .or. co < 0 .or. co >= n) then
         err = CAPNP_ERR_ARG
         return
      end if
      if (saw(co)) then
         err = CAPNP_ERR_ARG
         return
      end if
      saw(co) = .true.
   end subroutine dyn_reject_code_order

   subroutine dyn_type_layout(tw, bits, is_ptr, known)
      integer, intent(in) :: tw
      integer, intent(out) :: bits
      logical, intent(out) :: is_ptr, known
      bits = 0
      is_ptr = .false.
      known = .true.
      select case (tw)
      case (TYPE_VOID)
      case (TYPE_BOOL)
         bits = 1
      case (TYPE_INT8, TYPE_UINT8)
         bits = 8
      case (TYPE_INT16, TYPE_UINT16, TYPE_ENUM)
         bits = 16
      case (TYPE_INT32, TYPE_UINT32, TYPE_FLOAT32)
         bits = 32
      case (TYPE_INT64, TYPE_UINT64, TYPE_FLOAT64)
         bits = 64
      case (TYPE_TEXT, TYPE_DATA, TYPE_LIST, TYPE_STRUCT, TYPE_INTERFACE, &
            TYPE_ANY_POINTER)
         is_ptr = .true.
      case default
         known = .false.
      end select
   end subroutine dyn_type_layout

   function dyn_type_is_pointer(typ) result(y)
      type(capnp_ptr_t), intent(in) :: typ
      logical :: y
      select case (type_which(typ))
      case (TYPE_VOID, TYPE_BOOL, TYPE_INT8, TYPE_INT16, TYPE_INT32, TYPE_INT64, &
            TYPE_UINT8, TYPE_UINT16, TYPE_UINT32, TYPE_UINT64, TYPE_FLOAT32, &
            TYPE_FLOAT64, TYPE_ENUM)
         y = .false.
      case default
         y = .true.
      end select
   end function dyn_type_is_pointer

end module capnp_dynamic

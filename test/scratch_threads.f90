!> Four non-OpenMP threads encode compact JSON and text.
!> Each result must match the string from a serial encode.
program scratch_threads
   use, intrinsic :: iso_c_binding, only: c_ptr, c_int, c_funptr, c_loc, &
      c_null_ptr, c_int64_t, c_funloc
   use capnp
   use capnp_dynamic
   use capnp_text
   use capnp_json
   use scratch_state
   use scratch_worker_if
   implicit none
   interface
      function pthread_create(thread, attr, start, arg) bind(C) result(rc)
         import :: c_ptr, c_funptr, c_int
         integer(c_int) :: rc
         type(c_ptr), value :: thread
         type(c_ptr), value :: attr
         type(c_funptr), value :: start
         type(c_ptr), value :: arg
      end function pthread_create
      function pthread_join(thread, retval) bind(C) result(rc)
         import :: c_ptr, c_int, c_int64_t
         integer(c_int) :: rc
         integer(c_int64_t), value :: thread
         type(c_ptr), value :: retval
      end function pthread_join
   end interface
   character(len=*), parameter :: src_a = &
      '(people = [(id = 1, name = "alpha")])'
   character(len=*), parameter :: src_b = &
      '(people = [(id = 2, name = "beta-beta-beta")])'
   integer(c_int64_t), target :: thr(nthread)
   integer, target :: slots(nthread)
   integer :: err, i, idx, total
   type(capnp_dyn_schema_t), target :: schema
   type(capnp_message_t), target :: msg
   type(capnp_ptr_t) :: root

   call capnp_read_file('test/fixtures/addressbook.cgr.bin', schema_bytes, err)
   if (err /= CAPNP_OK) error stop 'scratch threads: schema file'
   call capnp_dyn_load(schema, schema_bytes, err)
   if (err /= CAPNP_OK) error stop 'scratch threads: schema'
   idx = capnp_dyn_find(schema, 'AddressBook', err)
   if (err /= CAPNP_OK) error stop 'scratch threads: AddressBook'
   call store_message(src_a, msg_a, json_a, text_a, err)
   if (err /= CAPNP_OK) error stop 'scratch threads: message a'
   call store_message(src_b, msg_b, json_b, text_b, err)
   if (err /= CAPNP_OK) error stop 'scratch threads: message b'
   if (json_a == json_b) error stop 'scratch threads: same json'
   call capnp_dyn_free(schema)
   do i = 1, nthread
      slots(i) = i
      err = pthread_create(c_loc(thr(i)), c_null_ptr, c_funloc(scratch_worker), &
                           c_loc(slots(i)))
      if (err /= 0) error stop 'scratch threads: create'
   end do
   do i = 1, nthread
      err = pthread_join(thr(i), c_null_ptr)
      if (err /= 0) error stop 'scratch threads: join'
   end do
   total = sum(nbad)
   if (total /= 0) then
      print '(a,i0)', 'scratch threads: bad encodes ', total
      error stop 1
   end if
   print '(a,i0,a)', 'scratch threads: ', nthread*rounds, ' encodes match'
contains
   subroutine store_message(literal, bytes, json, text, err)
      character(len=*), intent(in) :: literal
      integer(int8), allocatable, intent(out) :: bytes(:)
      character(len=:), allocatable, intent(out) :: json, text
      integer, intent(out) :: err
      call capnp_text_decode(schema, idx, literal, msg, err)
      if (err /= CAPNP_OK) return
      call capnp_serialize_bytes(msg, bytes, err)
      if (err /= CAPNP_OK) return
      root = capnp_root(msg, err)
      if (err /= CAPNP_OK) return
      call capnp_json_encode(schema, idx, root, json, err, pretty=.false.)
      if (err /= CAPNP_OK) return
      call capnp_text_encode(schema, idx, root, text, err, pretty=.false.)
      call capnp_message_free(msg)
   end subroutine store_message
end program scratch_threads

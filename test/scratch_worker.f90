!> Interface only. The module imports no Cap'n Proto module.
module scratch_worker_if
   use, intrinsic :: iso_c_binding, only: c_ptr
   implicit none
   interface
      recursive function scratch_worker(arg) bind(C) result(r)
         import :: c_ptr
         type(c_ptr), value :: arg
         type(c_ptr) :: r
      end function scratch_worker
   end interface
end module scratch_worker_if

!> External worker. Cap'n Proto is used here, not in a module that
!> another unit reads, so Enc_flags_t is not copied into a new module file.
recursive function scratch_worker(arg) bind(C) result(r)
   use, intrinsic :: iso_c_binding, only: c_ptr, c_null_ptr, c_f_pointer
   use capnp
   use capnp_dynamic
   use capnp_text
   use capnp_json
   use scratch_state
   implicit none
   type(c_ptr), value :: arg
   type(c_ptr) :: r
   integer, pointer :: slot
   integer :: i, which
   r = c_null_ptr
   call c_f_pointer(arg, slot)
   which = slot
   nbad(which) = 0
   do i = 1, rounds
      if (.not. one_encode(which)) nbad(which) = nbad(which) + 1
   end do
contains
   recursive function one_encode(which) result(ok)
      integer, intent(in) :: which
      logical :: ok
      type(capnp_dyn_schema_t), target :: schema
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: root
      character(len=:), allocatable :: text, json, want_json, want_text
      integer(int8), allocatable :: bytes(:)
      integer :: err, idx
      ok = .false.
      if (mod(which, 2) == 1) then
         bytes = msg_a
         want_json = json_a
         want_text = text_a
      else
         bytes = msg_b
         want_json = json_b
         want_text = text_b
      end if
      call capnp_dyn_load(schema, schema_bytes, err)
      if (err /= CAPNP_OK) return
      idx = capnp_dyn_find(schema, 'AddressBook', err)
      if (err /= CAPNP_OK) return
      call capnp_deserialize_bytes(bytes, msg, err)
      if (err /= CAPNP_OK) return
      root = capnp_root(msg, err)
      if (err /= CAPNP_OK) return
      call capnp_json_encode(schema, idx, root, json, err, pretty=.false.)
      if (err /= CAPNP_OK .or. json /= want_json) then
         call capnp_message_free(msg)
         call capnp_dyn_free(schema)
         return
      end if
      call capnp_text_encode(schema, idx, root, text, err, pretty=.false.)
      ok = err == CAPNP_OK .and. text == want_text
      call capnp_message_free(msg)
      call capnp_dyn_free(schema)
   end function one_encode
end function scratch_worker

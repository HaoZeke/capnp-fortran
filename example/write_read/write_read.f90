program write_read
   use capnp
   use addressbook_capnp
   implicit none
   type(capnp_message_t), target :: msg, rmsg
   type(address_book_t) :: book
   type(person_t) :: alice
   type(capnp_ptr_t) :: people
   integer(int8), allocatable :: bytes(:)
   character(len=:), allocatable :: name
   integer(int64) :: id
   integer :: err

   call capnp_message_init_builder(msg, err)
   call check(err)
   book = address_book_new_root(msg, err)
   call check(err)
   people = address_book_people_init(book, 1_int64, err)
   call check(err)
   if (capnp_list_len(people) /= 1_int64) error stop 'wrong length'
   alice = address_book_people_get_elem(book, 0, err)
   call check(err)
   call person_id_set(alice, 123_int64, err)
   call check(err)
   call person_name_set(alice, 'Alice', err)
   call check(err)
   call capnp_serialize_bytes(msg, bytes, err)
   call check(err)

   call capnp_deserialize_bytes(bytes, rmsg, err)
   call check(err)
   book = address_book_read_root(rmsg, err)
   call check(err)
   alice = address_book_people_get_elem(book, 0, err)
   call check(err)
   call person_name_get(alice, name, err)
   call check(err)
   id = person_id_get(alice)
   print '(a)', name
   print '(i0)', id

   call capnp_message_free(msg)
   call capnp_message_free(rmsg)
contains
   subroutine check(err)
      integer, intent(in) :: err
      if (err /= CAPNP_OK) error stop 'capnp call failed'
   end subroutine check
end program write_read

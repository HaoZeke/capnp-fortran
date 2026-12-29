!> README example: build one AddressBook person and read the name back.
program readme_roundtrip
   use capnp
   use addressbook_capnp
   implicit none
   type(capnp_message_t), target :: msg, rmsg
   type(address_book_t) :: book
   type(person_t) :: alice
   type(capnp_ptr_t) :: people
   integer(int8), allocatable :: bytes(:)
   character(len=:), allocatable :: name
   integer :: err

   call capnp_message_init_builder(msg, err)
   if (err /= CAPNP_OK) error stop err
   book = address_book_new_root(msg, err)
   if (err /= CAPNP_OK) error stop err
   people = address_book_people_init(book, 1_int64, err)
   if (err /= CAPNP_OK) error stop err
   if (capnp_list_len(people) /= 1_int64) error stop 'people'
   alice = address_book_people_get_elem(book, 0, err)
   if (err /= CAPNP_OK) error stop err
   call person_id_set(alice, 123_int64, err)
   if (err /= CAPNP_OK) error stop err
   call person_name_set(alice, 'Alice', err)
   if (err /= CAPNP_OK) error stop err
   call capnp_serialize_bytes(msg, bytes, err)
   if (err /= CAPNP_OK) error stop err

   call capnp_deserialize_bytes(bytes, rmsg, err)
   if (err /= CAPNP_OK) error stop err
   book = address_book_read_root(rmsg, err)
   if (err /= CAPNP_OK) error stop err
   alice = address_book_people_get_elem(book, 0, err)
   if (err /= CAPNP_OK) error stop err
   call person_name_get(alice, name, err)
   if (err /= CAPNP_OK) error stop err
   if (name /= 'Alice') error stop name
   print '(a)', name
end program readme_roundtrip

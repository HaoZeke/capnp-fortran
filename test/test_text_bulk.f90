!> Bulk List(Text) keeps the bytes of one capnp_list_set_text per element.
!> Empty text, text past 1 word, an occupied slot, a far landing pad, and
!> the composite upgrade view are included.
program test_text_bulk
   use capnp
   implicit none
   integer :: fails

   fails = 0
   call check_pair(4, 20, 1024_int64, 'near20')
   call check_pair(512, 20, 1024_int64, 'far20')
   call check_pair(8, 0, 1024_int64, 'empty')
   call check_pair(6, 1, 1024_int64, 'one')
   call check_pair(5, 40, 1024_int64, 'long')
   call check_pair(8, 20, 4_int64, 'smallseg')
   call check_occupied()
   call check_composite()
   call check_dec()
   if (fails /= 0) then
      write (*, *) fails, 'text bulk checks failed'
      stop 1
   end if
   stop 0

contains

   subroutine note_at(buf, i)
      character(len=*), intent(out) :: buf
      integer, intent(in) :: i
      write (buf, '(a,i6.6,a)') 'note-', i, '-xxxxxxxx'
   end subroutine note_at

   subroutine fill_chars(buf, n, seed)
      character(len=*), intent(out) :: buf
      integer, intent(in) :: n, seed
      integer :: j
      do j = 1, n
         buf(j:j) = achar(ichar('a') + mod(seed + j, 26))
      end do
   end subroutine fill_chars

   subroutine check_pair(n, slen, first, tag)
      integer, intent(in) :: n, slen
      integer(int64), intent(in) :: first
      character(len=*), intent(in) :: tag
      character(len=:), allocatable, target :: texts(:)
      integer(int8), allocatable :: a(:), b(:)
      integer :: i
      allocate (character(len=slen) :: texts(0:n - 1))
      do i = 0, n - 1
         if (slen == 20) then
            call note_at(texts(i), i)
         else if (slen > 0) then
            call fill_chars(texts(i), slen, i)
         end if
      end do
      call build_elem(texts, first, a, .true.)
      call build_bulk(texts, first, b, .true.)
      call same(a, b, tag//'-canon')
      call build_elem(texts, first, a, .false.)
      call build_bulk(texts, first, b, .false.)
      call same(a, b, tag//'-frame')
   end subroutine check_pair

   subroutine build_elem(texts, first, bytes, canon)
      character(len=*), intent(in), target :: texts(0:)
      integer(int64), intent(in) :: first
      integer(int8), allocatable, intent(out) :: bytes(:)
      logical, intent(in) :: canon
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: bag, lst
      integer :: e, i
      call capnp_message_init_builder(msg, e, first_words=first)
      bag = capnp_new_struct(msg, 0, 1, e)
      lst = capnp_new_list(msg, CAPNP_SZ_PTR, size(texts, kind=int64), e)
      do i = 0, size(texts) - 1
         call capnp_list_set_text(lst, i, texts(i), e)
      end do
      call capnp_setp(bag, 0, lst, e)
      call capnp_set_root(msg, bag, e)
      if (canon) then
         call capnp_canonicalize(msg, bytes, e)
      else
         call capnp_serialize_bytes(msg, bytes, e)
      end if
      call capnp_message_free(msg)
      if (e /= CAPNP_OK) call boom('elem bytes')
   end subroutine build_elem

   subroutine build_bulk(texts, first, bytes, canon)
      character(len=*), intent(in), target :: texts(0:)
      integer(int64), intent(in) :: first
      integer(int8), allocatable, intent(out) :: bytes(:)
      logical, intent(in) :: canon
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: bag, lst
      integer :: e
      call capnp_message_init_builder(msg, e, first_words=first)
      bag = capnp_new_struct(msg, 0, 1, e)
      lst = capnp_new_list(msg, CAPNP_SZ_PTR, size(texts, kind=int64), e)
      call capnp_list_set_texts(lst, texts, e)
      call capnp_setp(bag, 0, lst, e)
      call capnp_set_root(msg, bag, e)
      if (canon) then
         call capnp_canonicalize(msg, bytes, e)
      else
         call capnp_serialize_bytes(msg, bytes, e)
      end if
      call capnp_message_free(msg)
      if (e /= CAPNP_OK) call boom('bulk bytes')
   end subroutine build_bulk

   subroutine check_occupied()
      character(len=20), target :: texts(0:3), one
      integer(int8), allocatable :: a(:), b(:)
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: bag, lst
      character(len=:), allocatable :: got
      integer :: e, i
      do i = 0, 3
         call note_at(texts(i), i + 10)
      end do
      call capnp_message_init_builder(msg, e)
      bag = capnp_new_struct(msg, 0, 1, e)
      lst = capnp_new_list(msg, CAPNP_SZ_PTR, 4_int64, e)
      call note_at(one, 1)
      call capnp_list_set_text(lst, 0, one, e)
      call capnp_list_set_texts(lst, texts, e)
      call capnp_list_get_text(lst, 0, got, e)
      if (e /= CAPNP_OK .or. got /= texts(0)) call boom('occupied read')
      call capnp_setp(bag, 0, lst, e)
      call capnp_set_root(msg, bag, e)
      call capnp_canonicalize(msg, a, e)
      call capnp_message_free(msg)
      call build_elem(texts, 1024_int64, b, .true.)
      call same(a, b, 'occupied')
   end subroutine check_occupied

   subroutine check_composite()
      character(len=20), target :: texts(0:3)
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: lst, el
      character(len=:), allocatable :: got
      integer :: e, i
      do i = 0, 3
         call note_at(texts(i), i)
      end do
      call capnp_message_init_builder(msg, e)
      lst = capnp_new_composite_list(msg, 4_int64, 0, 1, e)
      call capnp_list_set_texts(lst, texts, e)
      if (e /= CAPNP_OK) call boom('composite set')
      do i = 0, 3
         call capnp_list_get_text(lst, i, got, e)
         if (e /= CAPNP_OK .or. got /= texts(i)) call boom('composite read')
         el = capnp_list_get_struct(lst, i, e)
         if (e /= CAPNP_OK .or. el%pwords < 1) call boom('composite struct')
      end do
      call capnp_message_free(msg)
   end subroutine check_composite

   subroutine check_dec()
      character(len=20), allocatable, target :: texts(:)
      character(len=:), allocatable :: got
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: bag, lst
      integer(int8), allocatable :: a(:), b(:)
      integer :: e, i
      allocate (texts(0:511))
      do i = 0, 511
         call note_at(texts(i), i)
      end do
      call build_elem(texts, 1024_int64, a, .true.)
      call capnp_message_init_builder(msg, e)
      bag = capnp_new_struct(msg, 0, 1, e)
      lst = capnp_new_list(msg, CAPNP_SZ_PTR, 512_int64, e)
      do i = 0, 511
         call capnp_list_set_text_dec(lst, i, 'note-', int(i, int64), 6, &
                                      '-xxxxxxxx', e)
         if (e /= CAPNP_OK) call boom('dec set')
      end do
      call capnp_list_get_text(lst, 0, got, e)
      if (e /= CAPNP_OK .or. got /= 'note-000000-xxxxxxxx') call boom('dec zero')
      call capnp_list_get_text(lst, 511, got, e)
      if (e /= CAPNP_OK .or. got /= 'note-000511-xxxxxxxx') call boom('dec 511')
      call capnp_setp(bag, 0, lst, e)
      call capnp_set_root(msg, bag, e)
      call capnp_canonicalize(msg, b, e)
      call capnp_message_free(msg)
      call same(a, b, 'dec-canon')
   end subroutine check_dec

   subroutine same(a, b, tag)
      integer(int8), intent(in) :: a(:), b(:)
      character(len=*), intent(in) :: tag
      if (size(a) /= size(b)) then
         call boom(tag)
         return
      end if
      if (any(a /= b)) call boom(tag)
   end subroutine same

   subroutine boom(tag)
      character(len=*), intent(in) :: tag
      fails = fails + 1
      write (*, *) 'fail ', tag
   end subroutine boom

end program test_text_bulk

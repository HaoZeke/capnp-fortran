!> Bulk List(Text) keeps the bytes of one capnp_list_set_text per element.
!> Empty text, text past 1 word, an occupied slot, a far landing pad, and
!> the composite upgrade view are included.
!> A lower bound other than 0, a strided array, a short array, a frozen
!> handle, zero padding, and the decimal limits are included.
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
   call check_bounds()
   call check_stride()
   call check_reject()
   call check_zeros()
   call check_dec_limits()
   call check_reads()
   call check_decs()
   call check_decs_reader()
   call check_texts_reader()
   call check_slot_alloc()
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

   subroutine check_bounds()
      character(len=4), target :: one(1:3), five(5:7), neg(-1:1)
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: lst
      character(len=:), allocatable :: got
      integer :: e
      one = ['aa11', 'bb22', 'cc33']
      call capnp_message_init_builder(msg, e)
      lst = capnp_new_list(msg, CAPNP_SZ_PTR, 3_int64, e)
      call capnp_list_set_texts(lst, one, e)
      call capnp_list_get_text(lst, 0, got, e)
      if (e /= CAPNP_OK .or. got /= 'aa11') call boom('lbound 1 element 0')
      call capnp_list_get_text(lst, 2, got, e)
      if (e /= CAPNP_OK .or. got /= 'cc33') call boom('lbound 1 element 2')
      call capnp_message_free(msg)
      five = ['dd44', 'ee55', 'ff66']
      call capnp_message_init_builder(msg, e)
      lst = capnp_new_list(msg, CAPNP_SZ_PTR, 3_int64, e)
      call capnp_list_set_texts(lst, five, e)
      call capnp_list_get_text(lst, 0, got, e)
      if (e /= CAPNP_OK .or. got /= 'dd44') call boom('lbound 5 element 0')
      call capnp_list_get_text(lst, 1, got, e)
      if (e /= CAPNP_OK .or. got /= 'ee55') call boom('lbound 5 element 1')
      call capnp_message_free(msg)
      neg = ['gg77', 'hh88', 'ii99']
      call capnp_message_init_builder(msg, e)
      lst = capnp_new_list(msg, CAPNP_SZ_PTR, 3_int64, e)
      call capnp_list_set_texts(lst, neg, e)
      call capnp_list_get_text(lst, 0, got, e)
      if (e /= CAPNP_OK .or. got /= 'gg77') call boom('lbound -1 element 0')
      call capnp_list_get_text(lst, 2, got, e)
      if (e /= CAPNP_OK .or. got /= 'ii99') call boom('lbound -1 element 2')
      call capnp_message_free(msg)
   end subroutine check_bounds

   subroutine check_stride()
      character(len=4), target :: raw(1:8)
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: lst
      character(len=:), allocatable :: got
      integer :: e, i
      raw = 'xxxx'
      raw(1) = 'aaaa'
      raw(3) = 'bbbb'
      raw(5) = 'cccc'
      raw(7) = 'dddd'
      call capnp_message_init_builder(msg, e)
      lst = capnp_new_list(msg, CAPNP_SZ_PTR, 4_int64, e)
      call capnp_list_set_texts(lst, raw(1:7:2), e)
      if (e /= CAPNP_OK) call boom('stride status')
      do i = 0, 3
         call capnp_list_get_text(lst, i, got, e)
         if (e /= CAPNP_OK .or. got /= raw(1 + 2*i)) call boom('stride read')
      end do
      call capnp_message_free(msg)
   end subroutine check_stride

   subroutine check_reject()
      character(len=3), target :: two(1:2), three(1:3), none(1:0)
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: lst, st
      character(len=:), allocatable :: got
      integer(int8), allocatable :: before(:), after(:)
      integer :: e, es
      two = ['ab1', 'cd2']
      three = ['ab1', 'cd2', 'ef3']
      call capnp_message_init_builder(msg, e)
      lst = capnp_new_list(msg, CAPNP_SZ_PTR, 3_int64, e)
      call capnp_serialize_bytes(msg, before, e)
      call capnp_list_set_texts(lst, two, es)
      call capnp_serialize_bytes(msg, after, e)
      if (es /= CAPNP_ERR_ARG .or. e /= CAPNP_OK) then
         call boom('short array status')
      else if (.not. allocated(before) .or. .not. allocated(after)) then
         call boom('short array bytes')
      else if (size(before) /= size(after)) then
         call boom('short array bytes')
      else if (any(before /= after)) then
         call boom('short array bytes')
      end if
      call capnp_list_set_texts(lst, three, e)
      call capnp_list_get_text(lst, 0, got, e)
      if (e /= CAPNP_OK .or. got /= 'ab1') call boom('refill after short')
      lst%frozen = .true.
      call capnp_serialize_bytes(msg, before, e)
      call capnp_list_set_texts(lst, three, es)
      call capnp_serialize_bytes(msg, after, e)
      if (es /= CAPNP_ERR_ARG .or. e /= CAPNP_OK) then
         call boom('frozen status')
      else if (.not. allocated(before) .or. .not. allocated(after)) then
         call boom('frozen bytes')
      else if (size(before) /= size(after)) then
         call boom('frozen bytes')
      else if (any(before /= after)) then
         call boom('frozen bytes')
      end if
      call capnp_list_get_text(lst, 2, got, e)
      if (e /= CAPNP_OK .or. got /= 'ef3') call boom('frozen read')
      call capnp_message_free(msg)
      call capnp_message_init_builder(msg, e)
      lst = capnp_new_list(msg, CAPNP_SZ_EIGHT, 2_int64, e)
      call capnp_list_set_texts(lst, two, e)
      if (e /= CAPNP_ERR_KIND) call boom('int list kind')
      st = capnp_new_struct(msg, 0, 1, e)
      call capnp_list_set_texts(st, two, e)
      if (e /= CAPNP_ERR_KIND) call boom('struct kind')
      lst = capnp_new_list(msg, CAPNP_SZ_PTR, 0_int64, e)
      call capnp_list_set_texts(lst, none, e)
      if (e /= CAPNP_OK) call boom('empty list')
      call capnp_message_free(msg)
   end subroutine check_reject

   subroutine check_zeros()
      character(len=2), target :: short1(0:0)
      character(len=20), target :: long1(0:0)
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: lst
      integer(int8), pointer :: bytes(:)
      integer :: e
      integer(int64) :: len0, cap
      short1(0) = 'xy'
      call capnp_message_init_builder(msg, e)
      lst = capnp_new_list(msg, CAPNP_SZ_PTR, 1_int64, e)
      call seg_span(msg, lst%seg, bytes, len0, cap)
      if (associated(bytes) .and. len0 < cap) bytes(len0:cap - 1) = 90_int8
      call capnp_list_set_texts(lst, short1, e)
      if (e /= CAPNP_OK) call boom('zero short status')
      call expect_pad(lst, 0, 'xy')
      call capnp_message_free(msg)
      long1(0) = 'bbbbbbbbbbbbbbbbbbbb'
      call capnp_message_init_builder(msg, e)
      lst = capnp_new_list(msg, CAPNP_SZ_PTR, 1_int64, e)
      call seg_span(msg, lst%seg, bytes, len0, cap)
      if (associated(bytes) .and. len0 < cap) bytes(len0:cap - 1) = 90_int8
      call capnp_list_set_texts(lst, long1, e)
      if (e /= CAPNP_OK) call boom('zero long status')
      call expect_pad(lst, 0, long1(0))
      call capnp_message_free(msg)
      call capnp_message_init_builder(msg, e, first_words=1_int64)
      lst = capnp_new_list(msg, CAPNP_SZ_PTR, 1_int64, e)
      block
         type(capnp_ptr_t) :: spill
         spill = capnp_new_list(msg, CAPNP_SZ_BYTE, 8_int64, e)
      end block
      if (msg%nsegs < 2 .or. lst%seg == msg%nsegs) then
         call boom('zero far layout')
      else
         call seg_span(msg, msg%nsegs, bytes, len0, cap)
         if (associated(bytes) .and. len0 < cap) bytes(len0:cap - 1) = 90_int8
         call capnp_list_set_texts(lst, long1, e)
         if (e /= CAPNP_OK) call boom('zero far status')
         call expect_pad(lst, 0, long1(0))
      end if
      call capnp_message_free(msg)
   end subroutine check_zeros

   subroutine expect_pad(lst, i, text)
      type(capnp_ptr_t), intent(in) :: lst
      integer, intent(in) :: i
      character(len=*), intent(in) :: text
      integer(int8), pointer :: bytes(:)
      integer(int64) :: w, off, count, body, span, k, len0, cap
      integer :: seg, e
      character(len=:), allocatable :: got
      call capnp_list_get_text(lst, i, got, e)
      if (e /= CAPNP_OK .or. got /= text) then
         call boom('pad read')
         return
      end if
      seg = lst%seg
      call seg_span(lst%msg, seg, bytes, len0, cap)
      if (.not. associated(bytes)) then
         call boom('pad bytes')
         return
      end if
      w = load_word(bytes, lst%off + int(i, int64)*8_int64)
      if (iand(w, 3_int64) == 2_int64) then
         seg = int(ibits(w, 32, 32)) + 1
         off = ibits(w, 3, 29)*8_int64
         call seg_span(lst%msg, seg, bytes, len0, cap)
         if (.not. associated(bytes)) then
            call boom('pad far bytes')
            return
         end if
         w = load_word(bytes, off)
      else
         off = lst%off + int(i, int64)*8_int64
      end if
      if (iand(w, 3_int64) /= 1_int64) then
         call boom('pad pointer')
         return
      end if
      count = ibits(w, 35, 29)
      body = off + 8_int64 + int(ibits(w, 2, 30), int64)*8_int64
      if (count /= len(text) + 1) call boom('pad count')
      span = ((count + 7_int64)/8_int64)*8_int64
      do k = 0_int64, len(text, kind=int64) - 1_int64
         if (bytes(body + k) /= iachar(text(k + 1:k + 1))) &
            call boom('pad char')
      end do
      do k = len(text, kind=int64), span - 1_int64
         if (bytes(body + k) /= 0_int8) call boom('pad zero')
      end do
   end subroutine expect_pad

   subroutine seg_span(msg, idx, bytes, len, cap)
      type(capnp_message_t), intent(in) :: msg
      integer, intent(in) :: idx
      integer(int8), pointer, intent(out) :: bytes(:)
      integer(int64), intent(out) :: len, cap
      type(capnp_segment_t), pointer :: segs(:)
      bytes => null()
      len = 0_int64
      cap = 0_int64
      if (idx < 1 .or. idx > msg%nsegs) return
      call capnp_message_table(msg, segs)
      if (.not. associated(segs)) return
      if (idx > size(segs)) return
      len = capnp_seg_len(msg, idx)
      cap = segs(idx)%cap
      call capnp_seg_view(segs(idx), bytes, msg)
   end subroutine seg_span

   integer(int64) function load_word(bytes, off)
      integer(int8), intent(in) :: bytes(0:)
      integer(int64), intent(in) :: off
      load_word = transfer(bytes(off:off + 7), 0_int64)
   end function load_word

   subroutine check_dec_limits()
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: lst
      character(len=:), allocatable :: got, lead, trail
      character(len=250) :: big
      integer(int8), allocatable :: before(:), after(:)
      integer :: e, es
      call capnp_message_init_builder(msg, e)
      lst = capnp_new_list(msg, CAPNP_SZ_PTR, 8_int64, e)
      call capnp_list_set_text_dec(lst, 0, '', 0_int64, 6, '', e)
      call capnp_list_get_text(lst, 0, got, e)
      if (e /= CAPNP_OK .or. got /= '000000') call boom('dec digits zero')
      call capnp_list_set_text_dec(lst, 1, '', 12345_int64, 3, '', e)
      call capnp_list_get_text(lst, 1, got, e)
      if (e /= CAPNP_OK .or. got /= '12345') call boom('dec wider')
      call capnp_list_set_text_dec(lst, 2, 'n', 7_int64, 4, 't', e)
      call capnp_list_get_text(lst, 2, got, e)
      if (e /= CAPNP_OK .or. got /= 'n0007t') call boom('dec pad')
      call capnp_list_set_text_dec(lst, 3, '', -1_int64, 4, '', e)
      if (e /= CAPNP_ERR_ARG) call boom('dec negative')
      call capnp_list_set_text_dec(lst, 3, '', 1_int64, 0, '', e)
      if (e /= CAPNP_ERR_ARG) call boom('dec width 0')
      call capnp_list_set_text_dec(lst, 3, '', 1_int64, 21, '', e)
      if (e /= CAPNP_ERR_ARG) call boom('dec width 21')
      call capnp_list_set_text_dec(lst, 3, '', 1_int64, -3, '', e)
      if (e /= CAPNP_ERR_ARG) call boom('dec width negative')
      big = 'L'
      lead = big
      trail = repeat('T', 6)
      call capnp_list_set_text_dec(lst, 3, lead, 4_int64, 1, trail, e)
      if (e /= CAPNP_ERR_ARG) call boom('dec 257')
      trail = repeat('T', 5)
      call capnp_list_set_text_dec(lst, 3, lead, 4_int64, 1, trail, e)
      call capnp_list_get_text(lst, 3, got, e)
      if (e /= CAPNP_OK .or. len(got) /= 256) then
         call boom('dec 256 len')
      else if (got(1:250) /= lead .or. got(251:251) /= '4' .or. &
               got(252:256) /= trail) then
         call boom('dec 256 text')
      end if
      call capnp_list_set_text_dec(lst, 4, '', 0_int64, 20, '', e)
      call capnp_list_get_text(lst, 4, got, e)
      if (e /= CAPNP_OK .or. got /= repeat('0', 20)) call boom('dec width 20')
      lst%frozen = .true.
      call capnp_serialize_bytes(msg, before, e)
      call capnp_list_set_text_dec(lst, 5, 'z', 3_int64, 2, '', es)
      call capnp_serialize_bytes(msg, after, e)
      if (es /= CAPNP_ERR_ARG .or. e /= CAPNP_OK) then
         call boom('dec frozen')
      else if (.not. allocated(before) .or. .not. allocated(after)) then
         call boom('dec frozen bytes')
      else if (size(before) /= size(after)) then
         call boom('dec frozen bytes')
      else if (any(before /= after)) then
         call boom('dec frozen bytes')
      end if
      call capnp_message_free(msg)
   end subroutine check_dec_limits

   subroutine check_reads()
      character(len=20), target :: texts(1:4), got(1:4)
      character(len=4), target :: short(1:4)
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: lst
      integer :: e, i
      do i = 1, 4
         call note_at(texts(i), i - 1)
      end do
      call capnp_message_init_builder(msg, e)
      lst = capnp_new_list(msg, CAPNP_SZ_PTR, 4_int64, e)
      call capnp_list_set_texts(lst, texts, e)
      if (e /= CAPNP_OK) call boom('read set')
      call capnp_list_get_texts(lst, got, e)
      if (e /= CAPNP_OK) call boom('read status')
      do i = 1, 4
         if (got(i) /= texts(i)) call boom('read text')
      end do
      call capnp_list_get_texts(lst, short, e)
      if (e /= CAPNP_ERR_ARG) call boom('read short')
      call capnp_message_free(msg)
   end subroutine check_reads

   subroutine check_decs()
      integer(int64) :: nums(1:8), wide(0:3)
      character(len=:), allocatable :: got
      integer(int8), allocatable :: a(:), b(:)
      type(capnp_message_t), target :: msg, other
      type(capnp_ptr_t) :: bag, lst
      integer :: e, i
      nums = [0_int64, 7_int64, 42_int64, 1000_int64, 12_int64, 3_int64, &
              99_int64, 6_int64]
      call capnp_message_init_builder(msg, e)
      bag = capnp_new_struct(msg, 0, 1, e)
      lst = capnp_new_list(msg, CAPNP_SZ_PTR, 8_int64, e)
      call capnp_list_set_text_decs(lst, 'note-', nums, 6, '-xxxxxxxx', e)
      if (e /= CAPNP_OK) call boom('decs set')
      call capnp_list_get_text(lst, 0, got, e)
      if (e /= CAPNP_OK .or. got /= 'note-000000-xxxxxxxx') call boom('decs 0')
      call capnp_list_get_text(lst, 3, got, e)
      if (e /= CAPNP_OK .or. got /= 'note-001000-xxxxxxxx') call boom('decs 1000')
      call capnp_setp(bag, 0, lst, e)
      call capnp_set_root(msg, bag, e)
      call capnp_canonicalize(msg, a, e)
      call capnp_message_init_builder(other, e)
      bag = capnp_new_struct(other, 0, 1, e)
      lst = capnp_new_list(other, CAPNP_SZ_PTR, 8_int64, e)
      do i = 1, 8
         call capnp_list_set_text_dec(lst, i - 1, 'note-', nums(i), 6, &
                                      '-xxxxxxxx', e)
      end do
      call capnp_setp(bag, 0, lst, e)
      call capnp_set_root(other, bag, e)
      call capnp_canonicalize(other, b, e)
      call capnp_message_free(msg)
      call capnp_message_free(other)
      call same(a, b, 'decs-canon')
      wide = [1_int64, 1000000_int64, 8_int64, 20_int64]
      call capnp_message_init_builder(msg, e)
      lst = capnp_new_list(msg, CAPNP_SZ_PTR, 4_int64, e)
      call capnp_list_set_text_decs(lst, '', wide, 4, '', e)
      call capnp_list_get_text(lst, 1, got, e)
      if (e /= CAPNP_OK .or. got /= '1000000') call boom('decs wider')
      call capnp_message_free(msg)
   end subroutine check_decs

   subroutine check_decs_reader()
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: lst
      integer(int64) :: nums(0:3)
      integer(int8), allocatable :: before(:), after(:)
      integer :: e, es
      nums = [1_int64, 2_int64, 3_int64, 4_int64]
      call capnp_message_init_builder(msg, e)
      lst = capnp_new_list(msg, CAPNP_SZ_PTR, 4_int64, e)
      msg%is_builder = .false.
      call capnp_serialize_bytes(msg, before, e)
      call capnp_list_set_text_decs(lst, 'n', nums, 4, '', es)
      call capnp_serialize_bytes(msg, after, e)
      if (es /= CAPNP_ERR_ARG .or. e /= CAPNP_OK) then
         call boom('decs reader')
      else if (.not. allocated(before) .or. .not. allocated(after)) then
         call boom('decs reader bytes')
      else if (size(before) /= size(after)) then
         call boom('decs reader bytes')
      else if (any(before /= after)) then
         call boom('decs reader bytes')
      end if
      call capnp_message_free(msg)
   end subroutine check_decs_reader

   subroutine check_texts_reader()
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: lst
      character(len=4) :: texts(4)
      integer(int8), allocatable :: before(:), after(:)
      integer :: e, es
      texts = 'abcd'
      call capnp_message_init_builder(msg, e)
      lst = capnp_new_list(msg, CAPNP_SZ_PTR, 4_int64, e)
      msg%is_builder = .false.
      call capnp_serialize_bytes(msg, before, e)
      call capnp_list_set_texts(lst, texts, es)
      call capnp_serialize_bytes(msg, after, e)
      if (es /= CAPNP_ERR_ARG .or. e /= CAPNP_OK) then
         call boom('texts reader')
      else if (.not. allocated(before) .or. .not. allocated(after)) then
         call boom('texts reader bytes')
      else if (size(before) /= size(after)) then
         call boom('texts reader bytes')
      else if (any(before /= after)) then
         call boom('texts reader bytes')
      end if
      call capnp_message_free(msg)
   end subroutine check_texts_reader

   subroutine check_slot_alloc()
      type(capnp_message_t), target :: msg
      type(capnp_ptr_t) :: lst, st
      integer(int8), allocatable :: before(:), after(:)
      integer(int8) :: raw(0:1)
      integer(int64) :: nums(0:1)
      integer :: e, es
      nums = [4_int64, 5_int64]
      raw = [7_int8, 8_int8]
      call capnp_message_init_builder(msg, e)
      lst = capnp_new_list(msg, CAPNP_SZ_PTR, 2_int64, e)
      call capnp_serialize_bytes(msg, before, e)
      call capnp_list_set_text_dec(lst, 9, '', 4_int64, 2, '', es)
      call capnp_serialize_bytes(msg, after, e)
      call stayed(es, CAPNP_ERR_BOUNDS, before, after, e, 'dec index')
      call capnp_list_set_text(lst, -1, 'ab', es)
      call capnp_serialize_bytes(msg, after, e)
      call stayed(es, CAPNP_ERR_BOUNDS, before, after, e, 'text index')
      st = capnp_new_struct(msg, 1, 0, e)
      call capnp_serialize_bytes(msg, before, e)
      call capnp_set_text(st, 0, 'ab', es)
      call capnp_serialize_bytes(msg, after, e)
      call stayed(es, CAPNP_ERR_BOUNDS, before, after, e, 'text struct')
      call capnp_set_data(st, 0, raw, es)
      call capnp_serialize_bytes(msg, after, e)
      call stayed(es, CAPNP_ERR_BOUNDS, before, after, e, 'data struct')
      call capnp_message_free(msg)

      call capnp_message_init_builder(msg, e)
      lst = capnp_new_composite_list(msg, 2_int64, 1, 0, e)
      call capnp_serialize_bytes(msg, before, e)
      call capnp_list_set_text_decs(lst, '', nums, 2, '', es)
      call capnp_serialize_bytes(msg, after, e)
      call stayed(es, CAPNP_ERR_KIND, before, after, e, 'decs data composite')
      call capnp_list_set_text_dec(lst, 0, '', 4_int64, 2, '', es)
      call capnp_serialize_bytes(msg, after, e)
      call stayed(es, CAPNP_ERR_KIND, before, after, e, 'dec data composite')
      call capnp_message_free(msg)

      call capnp_message_init_builder(msg, e)
      lst = capnp_new_composite_list(msg, 2_int64, 0, 0, e)
      call capnp_serialize_bytes(msg, before, e)
      call capnp_list_set_text_decs(lst, '', nums, 2, '', es)
      call capnp_serialize_bytes(msg, after, e)
      call stayed(es, CAPNP_ERR_KIND, before, after, e, 'decs void composite')
      call capnp_message_free(msg)

      call capnp_message_init_builder(msg, e)
      lst = capnp_new_list(msg, CAPNP_SZ_PTR, 1_int64, e)
      call capnp_list_set_text_dec(lst, 0, '', 12_int64, 4, '', e)
      if (e /= CAPNP_OK) call boom('dec in range after reject')
      call capnp_message_free(msg)
   end subroutine check_slot_alloc

   subroutine stayed(got, want, before, after, wire_err, tag)
      integer, intent(in) :: got, want, wire_err
      integer(int8), intent(in) :: before(:), after(:)
      character(len=*), intent(in) :: tag
      if (got /= want .or. wire_err /= CAPNP_OK) then
         call boom(tag)
      else if (size(before) /= size(after)) then
         call boom(tag)
      else if (any(before /= after)) then
         call boom(tag)
      end if
   end subroutine stayed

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

!> Framed Cap'n Proto messages over a byte stream. The stream is a
!> concrete value. Callbacks are c_funptr components, so the module
!> does not use a polymorphic type. flang 18.1.3 does not lower those.
module capnp_rpc_transport
   use, intrinsic :: iso_c_binding, only: c_ptr, c_loc, c_funptr, c_null_funptr, &
      c_null_ptr, c_f_pointer, c_f_procpointer, c_funloc, c_associated
   use capnp_kinds
   use capnp_endian, only: cp_get_i32
   use capnp_arena, only: capnp_message_t, capnp_message_free
   use capnp_serialize, only: capnp_serialize_bytes, capnp_deserialize_bytes
   use capnp_posix, only: PX_BAD_FD, px_send_all, px_recv_all, px_poll_in, &
                          px_close, px_shutdown_wr, px_socketpair
   implicit none
   private

   public :: rpc_send_message, rpc_recv_message
   public :: rpc_byte_stream_t, rpc_fd_stream_t
   public :: rpc_fd_stream_init, rpc_byte_stream_init, rpc_socketpair_streams
   public :: rpc_stream_send, rpc_stream_recv, rpc_stream_poll, rpc_stream_close
   public :: rpc_stream_bind
   public :: as_byte_stream
   public :: rpc_stream_io_raw, rpc_stream_poll_raw, rpc_stream_close_raw

   type :: rpc_byte_stream_t
      integer :: fd = PX_BAD_FD
      logical :: owns_fd = .false.
      type(c_funptr) :: send_all = c_null_funptr
      type(c_funptr) :: recv_all = c_null_funptr
      type(c_funptr) :: poll_in = c_null_funptr
      type(c_funptr) :: do_close = c_null_funptr
      type(c_ptr) :: raw = c_null_ptr
   end type rpc_byte_stream_t

   !> Same layout as rpc_byte_stream_t. A distinct name keeps the
   !> socket-stream callsites. It is not an extension: flang 18.1.3
   !> cannot lower the polymorphic passed object an extension's
   !> type-bound procedure would need.
   type :: rpc_fd_stream_t
      integer :: fd = PX_BAD_FD
      logical :: owns_fd = .false.
      type(c_funptr) :: send_all = c_null_funptr
      type(c_funptr) :: recv_all = c_null_funptr
      type(c_funptr) :: poll_in = c_null_funptr
      type(c_funptr) :: do_close = c_null_funptr
      type(c_ptr) :: raw = c_null_ptr
   end type rpc_fd_stream_t

   abstract interface
      subroutine rpc_stream_io_raw(raw, bytes, err)
         import :: c_ptr, int8
         type(c_ptr), intent(in) :: raw
         integer(int8), intent(inout), target :: bytes(:)
         integer, intent(out) :: err
      end subroutine rpc_stream_io_raw

      subroutine rpc_stream_poll_raw(raw, timeout_ms, readable, err)
         import :: c_ptr
         type(c_ptr), intent(in) :: raw
         integer, intent(in) :: timeout_ms
         logical, intent(out) :: readable
         integer, intent(out) :: err
      end subroutine rpc_stream_poll_raw

      subroutine rpc_stream_close_raw(raw)
         import :: c_ptr
         type(c_ptr), intent(in) :: raw
      end subroutine rpc_stream_close_raw
   end interface

   interface rpc_send_message
      module procedure rpc_send_message_fd
      module procedure rpc_send_message_stream
      module procedure rpc_send_message_fdstream
   end interface rpc_send_message

   interface rpc_recv_message
      module procedure rpc_recv_message_fd
      module procedure rpc_recv_message_stream
      module procedure rpc_recv_message_fdstream
   end interface rpc_recv_message

contains

   subroutine rpc_byte_stream_init(stream, fd, owns_fd)
      type(rpc_byte_stream_t), intent(out), target :: stream
      integer, intent(in) :: fd
      logical, intent(in), optional :: owns_fd
      stream%fd = fd
      stream%owns_fd = .false.
      if (present(owns_fd)) stream%owns_fd = owns_fd
      stream%send_all = c_funloc(byte_send_all)
      stream%recv_all = c_funloc(byte_recv_all)
      stream%poll_in = c_funloc(byte_poll_in)
      stream%do_close = c_funloc(byte_close)
      stream%raw = c_loc(stream)
   end subroutine rpc_byte_stream_init

   subroutine byte_send_all(raw, bytes, err)
      type(c_ptr), intent(in) :: raw
      integer(int8), intent(inout), target :: bytes(:)
      integer, intent(out) :: err
      type(rpc_byte_stream_t), pointer :: self
      call c_f_pointer(raw, self)
      call px_send_all(self%fd, bytes, err)
   end subroutine byte_send_all

   subroutine byte_recv_all(raw, bytes, err)
      type(c_ptr), intent(in) :: raw
      integer(int8), intent(inout), target :: bytes(:)
      integer, intent(out) :: err
      type(rpc_byte_stream_t), pointer :: self
      call c_f_pointer(raw, self)
      call px_recv_all(self%fd, bytes, err)
   end subroutine byte_recv_all

   subroutine byte_poll_in(raw, timeout_ms, readable, err)
      type(c_ptr), intent(in) :: raw
      integer, intent(in) :: timeout_ms
      logical, intent(out) :: readable
      integer, intent(out) :: err
      type(rpc_byte_stream_t), pointer :: self
      call c_f_pointer(raw, self)
      call px_poll_in(self%fd, timeout_ms, readable, err)
   end subroutine byte_poll_in

   subroutine byte_close(raw)
      type(c_ptr), intent(in) :: raw
      type(rpc_byte_stream_t), pointer :: self
      call c_f_pointer(raw, self)
      if (self%fd /= PX_BAD_FD .and. self%owns_fd) then
         call px_shutdown_wr(self%fd)
         call px_close(self%fd)
      end if
      self%fd = PX_BAD_FD
   end subroutine byte_close

   subroutine rpc_fd_stream_init(stream, fd, owns_fd)
      type(rpc_fd_stream_t), intent(out), target :: stream
      integer, intent(in) :: fd
      logical, intent(in), optional :: owns_fd
      stream%fd = fd
      stream%owns_fd = .false.
      if (present(owns_fd)) stream%owns_fd = owns_fd
      stream%send_all = c_funloc(fd_send_all)
      stream%recv_all = c_funloc(fd_recv_all)
      stream%poll_in = c_funloc(fd_poll_in)
      stream%do_close = c_funloc(fd_close)
      stream%raw = c_loc(stream)
   end subroutine rpc_fd_stream_init

   subroutine rpc_socketpair_streams(a, b, err)
      type(rpc_fd_stream_t), intent(out) :: a, b
      integer, intent(out) :: err
      integer :: fda, fdb
      call px_socketpair(fda, fdb, err)
      if (err /= CAPNP_OK) return
      call rpc_fd_stream_init(a, fda, .true.)
      call rpc_fd_stream_init(b, fdb, .true.)
   end subroutine rpc_socketpair_streams

   function as_byte_stream(stream) result(out)
      type(rpc_fd_stream_t), intent(in) :: stream
      type(rpc_byte_stream_t) :: out
      out%fd = stream%fd
      out%owns_fd = stream%owns_fd
      out%send_all = stream%send_all
      out%recv_all = stream%recv_all
      out%poll_in = stream%poll_in
      out%do_close = stream%do_close
      out%raw = stream%raw
   end function as_byte_stream

   subroutine fd_send_all(raw, bytes, err)
      type(c_ptr), intent(in) :: raw
      integer(int8), intent(inout), target :: bytes(:)
      integer, intent(out) :: err
      type(rpc_fd_stream_t), pointer :: self
      call c_f_pointer(raw, self)
      call px_send_all(self%fd, bytes, err)
   end subroutine fd_send_all

   subroutine fd_recv_all(raw, bytes, err)
      type(c_ptr), intent(in) :: raw
      integer(int8), intent(inout), target :: bytes(:)
      integer, intent(out) :: err
      type(rpc_fd_stream_t), pointer :: self
      call c_f_pointer(raw, self)
      call px_recv_all(self%fd, bytes, err)
   end subroutine fd_recv_all

   subroutine fd_poll_in(raw, timeout_ms, readable, err)
      type(c_ptr), intent(in) :: raw
      integer, intent(in) :: timeout_ms
      logical, intent(out) :: readable
      integer, intent(out) :: err
      type(rpc_fd_stream_t), pointer :: self
      call c_f_pointer(raw, self)
      call px_poll_in(self%fd, timeout_ms, readable, err)
   end subroutine fd_poll_in

   subroutine fd_close(raw)
      type(c_ptr), intent(in) :: raw
      type(rpc_fd_stream_t), pointer :: self
      call c_f_pointer(raw, self)
      if (self%fd /= PX_BAD_FD .and. self%owns_fd) then
         call px_shutdown_wr(self%fd)
         call px_close(self%fd)
      end if
      self%fd = PX_BAD_FD
   end subroutine fd_close

   subroutine rpc_stream_send(stream, bytes, err)
      type(rpc_byte_stream_t), intent(in) :: stream
      integer(int8), intent(inout), target :: bytes(:)
      integer, intent(out) :: err
      procedure(rpc_stream_io_raw), pointer :: p
      if (.not. c_associated(stream%send_all)) then
         err = CAPNP_ERR_IO
         return
      end if
      call c_f_procpointer(stream%send_all, p)
      call p(stream%raw, bytes, err)
   end subroutine rpc_stream_send

   subroutine rpc_stream_recv(stream, bytes, err)
      type(rpc_byte_stream_t), intent(in) :: stream
      integer(int8), intent(inout), target :: bytes(:)
      integer, intent(out) :: err
      procedure(rpc_stream_io_raw), pointer :: p
      if (.not. c_associated(stream%recv_all)) then
         err = CAPNP_ERR_IO
         return
      end if
      call c_f_procpointer(stream%recv_all, p)
      call p(stream%raw, bytes, err)
   end subroutine rpc_stream_recv

   subroutine rpc_stream_poll(stream, timeout_ms, readable, err)
      type(rpc_byte_stream_t), intent(in) :: stream
      integer, intent(in) :: timeout_ms
      logical, intent(out) :: readable
      integer, intent(out) :: err
      procedure(rpc_stream_poll_raw), pointer :: p
      if (.not. c_associated(stream%poll_in)) then
         err = CAPNP_ERR_IO
         readable = .false.
         return
      end if
      call c_f_procpointer(stream%poll_in, p)
      call p(stream%raw, timeout_ms, readable, err)
   end subroutine rpc_stream_poll

   subroutine rpc_stream_close(stream)
      type(rpc_byte_stream_t), intent(in) :: stream
      procedure(rpc_stream_close_raw), pointer :: p
      if (.not. c_associated(stream%do_close)) return
      call c_f_procpointer(stream%do_close, p)
      call p(stream%raw)
   end subroutine rpc_stream_close

   !> Point a byte stream at callbacks. raw is the address those
   !> callbacks turn back into the caller's stream object.
   subroutine rpc_stream_bind(stream, send, recv, poll, do_close_proc, raw)
      type(rpc_byte_stream_t), intent(inout) :: stream
      procedure(rpc_stream_io_raw) :: send
      procedure(rpc_stream_io_raw) :: recv
      procedure(rpc_stream_poll_raw) :: poll
      procedure(rpc_stream_close_raw) :: do_close_proc
      type(c_ptr), intent(in) :: raw
      stream%send_all = c_funloc(send)
      stream%recv_all = c_funloc(recv)
      stream%poll_in = c_funloc(poll)
      stream%do_close = c_funloc(do_close_proc)
      stream%raw = raw
   end subroutine rpc_stream_bind

   subroutine rpc_send_message_fd(fd, msg, err)
      integer, intent(in) :: fd
      type(capnp_message_t), intent(in) :: msg
      integer, intent(out) :: err
      type(rpc_fd_stream_t) :: stream
      call rpc_fd_stream_init(stream, fd)
      call rpc_send_message_fdstream(stream, msg, err)
   end subroutine rpc_send_message_fd

   subroutine rpc_send_message_fdstream(stream, msg, err)
      type(rpc_fd_stream_t), intent(in) :: stream
      type(capnp_message_t), intent(in) :: msg
      integer, intent(out) :: err
      call rpc_send_message_stream(as_byte_stream(stream), msg, err)
   end subroutine rpc_send_message_fdstream

   subroutine rpc_send_message_stream(stream, msg, err)
      type(rpc_byte_stream_t), intent(in) :: stream
      type(capnp_message_t), intent(in) :: msg
      integer, intent(out) :: err
      integer(int8), allocatable :: bytes(:)
      call capnp_serialize_bytes(msg, bytes, err)
      if (err /= CAPNP_OK) return
      call rpc_stream_send(stream, bytes, err)
   end subroutine rpc_send_message_stream

   subroutine rpc_recv_message_fd(fd, msg, err, traversal_words, detail)
      integer, intent(in) :: fd
      type(capnp_message_t), intent(inout) :: msg
      integer, intent(out) :: err
      integer(int64), intent(in), optional :: traversal_words
      character(len=:), allocatable, intent(out), optional :: detail
      type(rpc_fd_stream_t) :: stream
      character(len=:), allocatable :: why
      call rpc_fd_stream_init(stream, fd)
      if (present(traversal_words)) then
         call rpc_recv_message_fdstream(stream, msg, err, &
            traversal_words=traversal_words, detail=why)
      else
         call rpc_recv_message_fdstream(stream, msg, err, detail=why)
      end if
      if (present(detail) .and. allocated(why)) detail = why
   end subroutine rpc_recv_message_fd

   subroutine rpc_recv_message_fdstream(stream, msg, err, traversal_words, detail)
      type(rpc_fd_stream_t), intent(in) :: stream
      type(capnp_message_t), intent(inout) :: msg
      integer, intent(out) :: err
      integer(int64), intent(in), optional :: traversal_words
      character(len=:), allocatable, intent(out), optional :: detail
      character(len=:), allocatable :: why
      if (present(traversal_words)) then
         call rpc_recv_message_stream(as_byte_stream(stream), msg, err, &
            traversal_words=traversal_words, detail=why)
      else
         call rpc_recv_message_stream(as_byte_stream(stream), msg, err, &
            detail=why)
      end if
      if (present(detail) .and. allocated(why)) detail = why
   end subroutine rpc_recv_message_fdstream

   subroutine rpc_recv_message_stream(stream, msg, err, traversal_words, detail)
      type(rpc_byte_stream_t), intent(in) :: stream
      type(capnp_message_t), intent(inout) :: msg
      integer, intent(out) :: err
      integer(int64), intent(in), optional :: traversal_words
      character(len=:), allocatable, intent(out), optional :: detail
      integer(int8), allocatable, target :: whole(:), first(:)
      integer(int64) :: raw_count, nsegs64, header_bytes, total_words, total_bytes
      integer(int64) :: limit, i, n
      integer :: astat
      character(len=:), allocatable :: why
      call capnp_message_free(msg)
      limit = CAPNP_DEFAULT_TRAVERSAL_WORDS
      if (present(traversal_words)) then
         if (traversal_words < 0_int64) then
            err = CAPNP_ERR_ARG
            return
         end if
         limit = traversal_words
      end if
      allocate (first(0:7))
      call rpc_stream_recv(stream, first(0:0), err)
      if (err /= CAPNP_OK) return
      call rpc_stream_recv(stream, first(1:7), err)
      if (err /= CAPNP_OK) then
         call cut_short(err, why)
         if (present(detail) .and. allocated(why)) detail = why
         return
      end if
      raw_count = iand(int(cp_get_i32(first, 0_int64), int64), 4294967295_int64)
      if (raw_count == 4294967295_int64) then
         err = CAPNP_ERR_FRAMING
         if (present(detail)) detail = 'Message segment count too large, caused overflow.'
         return
      end if
      nsegs64 = raw_count + 1_int64
      header_bytes = ((1_int64 + nsegs64)*4_int64 + 7_int64)/8_int64*8_int64
      if (header_bytes/CAPNP_WORD_BYTES > limit) then
         err = CAPNP_ERR_TRAVERSAL
         if (present(detail)) detail = 'incoming RPC message exceeds size limit'
         return
      end if
      allocate (whole(0:header_bytes - 1_int64), stat=astat)
      if (astat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      whole(0:7) = first
      if (header_bytes > 8_int64) then
         call rpc_stream_recv(stream, whole(8:header_bytes - 1_int64), err)
         if (err /= CAPNP_OK) then
            call cut_short(err, why)
            if (present(detail) .and. allocated(why)) detail = why
            return
         end if
      end if
      total_words = 0_int64
      do i = 1_int64, nsegs64
         n = iand(int(cp_get_i32(whole, i*4_int64), int64), 4294967295_int64)
         if (n > huge(total_words) - total_words) then
            call size_overflow(err, why)
            if (present(detail) .and. allocated(why)) detail = why
            return
         end if
         total_words = total_words + n
      end do
      if (total_words > limit) then
         err = CAPNP_ERR_TRAVERSAL
         if (present(detail)) detail = 'incoming RPC message exceeds size limit'
         return
      end if
      if (total_words > (huge(total_words) - header_bytes)/CAPNP_WORD_BYTES) then
         call size_overflow(err, why)
         if (present(detail) .and. allocated(why)) detail = why
         return
      end if
      total_bytes = total_words*CAPNP_WORD_BYTES
      call move_alloc(whole, first)
      allocate (whole(0:header_bytes + total_bytes - 1_int64), stat=astat)
      if (astat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      whole(0:header_bytes - 1_int64) = first
      deallocate (first)
      if (total_bytes > 0_int64) then
         call rpc_stream_recv(stream, whole(header_bytes:), err)
         if (err /= CAPNP_OK) then
            call cut_short(err, why)
            if (present(detail) .and. allocated(why)) detail = why
            return
         end if
      end if
      call capnp_deserialize_bytes(whole, msg, err, traversal_words=limit)
   end subroutine rpc_recv_message_stream

   subroutine size_overflow(err, detail)
      integer, intent(out) :: err
      character(len=:), allocatable, intent(inout), optional :: detail
      err = CAPNP_ERR_FRAMING
      if (present(detail)) detail = 'Message segment sizes overflow.'
   end subroutine size_overflow

   subroutine cut_short(err, detail)
      integer, intent(in) :: err
      character(len=:), allocatable, intent(inout), optional :: detail
      if (.not. present(detail)) return
      if (err == CAPNP_ERR_IO) detail = 'stream disconnected prematurely'
   end subroutine cut_short


end module capnp_rpc_transport

!> capnpc-fortran: Cap'n Proto schema compiler plugin.
!>
!>   capnp compile -o /path/to/capnpc-fortran schema.capnp
!>
!> reads an unpacked CodeGeneratorRequest on stdin and writes one
!> <schema>_capnp.f90 module per requested file. The module name is the
!> basename. A directory in the requested filename is kept, matching
!> capnpc-c++ writeFile, so two schemas can share a basename.
!> capnp compile -ocapnpc-fortran:DIR passes DIR as argv(1) and the request
!> on stdin. An existing regular file is an offline request instead:
!>
!>   capnp compile -o- schema.capnp > req.bin && capnpc-fortran req.bin
program capnpc_fortran
   use capnp
   use capnp_schema
   use capnpc_emit
   use, intrinsic :: iso_fortran_env, only: error_unit, output_unit
   implicit none

   type(capnp_message_t), target :: msg
   type(capnp_ptr_t) :: root, files, rf
   integer(int8), allocatable :: bytes(:)
   character(len=:), allocatable :: fname
   character(len=:), allocatable :: arg
   character(len=:), allocatable :: outdir
   logical :: exists
   integer(int64) :: n64
   integer :: err, i, n
   integer :: diagnostic_unit = error_unit

   if (command_argument_count() >= 1) then
      call full_arg(1, arg)
      if (len(arg) == 0) then
         call read_stdin(bytes, err)
      else if (path_is_dir(arg)) then
         outdir = arg
         call read_stdin(bytes, err)
      else
         inquire (file=arg, exist=exists)
         if (exists) then
            ! Offline callers read the report on stdout. Plugin stdout is reserved.
            diagnostic_unit = output_unit
            call capnp_read_file(arg, bytes, err)
         else
            outdir = arg
            call read_stdin(bytes, err)
         end if
      end if
   else
      call read_stdin(bytes, err)
   end if
   if (err /= CAPNP_OK) call die('cannot read CodeGeneratorRequest', err)

   ! Schema graphs run deep; give the reader generous guards.
   call capnp_deserialize_bytes(bytes, msg, err, &
                                traversal_words=1073741824_int64, depth_limit=256)
   if (err /= CAPNP_OK) call die('malformed CodeGeneratorRequest framing', err)

   root = capnp_root(msg, err)
   if (err /= CAPNP_OK) call die('cannot resolve request root', err)

   files = cgr_requested_files(root, err)
   if (err /= CAPNP_OK) call die('cannot read requestedFiles', err)
   n64 = capnp_list_len(files)
   call capnp_count_fits(files, n64, err)
   if (err /= CAPNP_OK) call die('requestedFiles exceeds the message', err)
   n = int(n64)
   if (n == 0) call die('no requested files', CAPNP_ERR_ARG)

   do i = 0, n - 1
      rf = capnp_list_get_struct(files, i, err)
      if (err /= CAPNP_OK) call die('cannot read requested file', err)
      call reqfile_filename(rf, fname, err)
      if (err /= CAPNP_OK) call die('cannot read filename', err)
      call qualify_output(fname)
      call emit_file(root, reqfile_id(rf), fname, err)
      if (err /= CAPNP_OK) call die('emit failed for '//fname, err)
   end do

   ! Main-program allocatables are not freed at exit; release them so leak
   ! checkers see a clean run. die() releases the same set.
   call release_cli()

contains

   subroutine full_arg(i, s)
      use, intrinsic :: iso_c_binding, only: c_int, c_char, c_size_t
      integer, intent(in) :: i
      character(len=:), allocatable, intent(out) :: s
      integer(c_size_t) :: n
      integer(c_int) :: st
      integer :: alen
      interface
         function capnp_cmdline_len(want, nbytes) bind(c, name="capnp_cmdline_len") result(st)
            import :: c_int, c_size_t
            integer(c_int), value :: want
            integer(c_size_t) :: nbytes
            integer(c_int) :: st
         end function capnp_cmdline_len
         function capnp_cmdline_copy(want, buf, cap) bind(c, name="capnp_cmdline_copy") result(st)
            import :: c_int, c_char, c_size_t
            integer(c_int), value :: want
            character(kind=c_char) :: buf(*)
            integer(c_size_t), value :: cap
            integer(c_int) :: st
         end function capnp_cmdline_copy
      end interface

      st = capnp_cmdline_len(int(i, c_int), n)
      if (st == 0) then
         allocate (character(len=int(n)) :: s)
         if (n > 0_c_size_t) then
            st = capnp_cmdline_copy(int(i, c_int), s, n)
         end if
         if (st == 0) return
         deallocate (s)
      end if
      call get_command_argument(i, length=alen)
      if (alen < 0) alen = 0
      allocate (character(len=alen) :: s)
      if (alen > 0) call get_command_argument(i, s)
   end subroutine full_arg

   subroutine release_cli()
      if (allocated(arg)) deallocate (arg)
      if (allocated(fname)) deallocate (fname)
      if (allocated(outdir)) deallocate (outdir)
      if (allocated(bytes)) deallocate (bytes)
      call capnp_message_free(msg)
   end subroutine release_cli


   !> Drain stdin (a pipe: no queryable size) into a byte buffer.
   subroutine read_stdin(b, err)
      integer(int8), allocatable, intent(out) :: b(:)
      integer, intent(out) :: err
      integer(int8), allocatable :: tmp(:)
      integer(int8) :: byte
      integer(int64) :: n, cap
      integer :: unit, ios, stat
      err = CAPNP_OK
      open (newunit=unit, file='/dev/stdin', access='stream', form='unformatted', &
            action='read', iostat=ios)
      if (ios /= 0) then
         err = CAPNP_ERR_IO
         return
      end if
      cap = 65536_int64
      allocate (b(0:cap - 1), stat=stat)
      if (stat /= 0) then
         close (unit)
         err = CAPNP_ERR_ALLOC
         return
      end if
      n = 0_int64
      do
         read (unit, iostat=ios) byte
         if (ios < 0) exit
         if (ios > 0) then
            close (unit)
            err = CAPNP_ERR_IO
            return
         end if
         if (n == cap) then
            allocate (tmp(0:2*cap - 1), stat=stat)
            if (stat /= 0) then
               close (unit)
               err = CAPNP_ERR_ALLOC
               return
            end if
            tmp(0:cap - 1) = b
            call move_alloc(tmp, b)
            cap = 2*cap
         end if
         b(n) = byte
         n = n + 1
      end do
      close (unit)
      allocate (tmp(0:max(n, 1_int64) - 1), stat=stat)
      if (stat /= 0) then
         err = CAPNP_ERR_ALLOC
         return
      end if
      if (n > 0_int64) tmp(0:n - 1) = b(0:n - 1)
      call move_alloc(tmp, b)
      if (n == 0_int64) err = CAPNP_ERR_IO
   end subroutine read_stdin

   subroutine die(what, code)
      character(len=*), intent(in) :: what
      integer, intent(in) :: code
      call release_cli()
      write (diagnostic_unit, '(a,a,a,i0)') 'capnpc-fortran: ', what, ', err=', code
      ! stop runs atexit handlers, so a leak checker reports an error-path leak.
      stop 1
   end subroutine die

   logical function path_is_dir(path)
      character(len=*), intent(in) :: path
      logical :: ex
      path_is_dir = .false.
      if (len_trim(path) == 0) return
      inquire (file=trim(path)//'/.', exist=ex)
      path_is_dir = ex
   end function path_is_dir

   subroutine qualify_output(name)
      character(len=:), allocatable, intent(inout) :: name
      if (.not. allocated(outdir)) return
      if (len(outdir) == 0) return
      if (len(name) > 0) then
         if (name(1:1) == '/') return
      end if
      if (outdir(len(outdir):len(outdir)) == '/') then
         name = outdir//name
      else
         name = outdir//'/'//name
      end if
   end subroutine qualify_output

end program capnpc_fortran

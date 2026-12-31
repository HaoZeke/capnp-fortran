!> Persistent.save against a C++ vat. Prints the same lines as the
!> client mode of persist_peer.c++, and checks each step.
program persist_client
   use capnp
   use rpc_capnp
   use capnp_posix
   use capnp_rpc
   implicit none

   integer(int64), parameter :: THING_IFACE = -1244212348052174829_int64
   integer(int64), parameter :: PLAIN_IFACE = -2118939553424277223_int64
   integer(int64), parameter :: VAULT_IFACE = -1423532628033105494_int64
   integer(int64), parameter :: SERIAL = int(z'F00DCAFE00000161', int64)
   integer, parameter :: WAIT_TRIES = 200

   type(rpc_conn_t), target :: conn
   type(rpc_server_t), pointer :: nosrv => null()
   type(rpc_cap_t) :: vault, thing, restored, opened, plain
   type(capnp_message_t), target :: m, owners
   type(payload_t) :: params
   type(capnp_ptr_t) :: s, holder, alice, bob, ref
   character(len=16) :: arg
   integer(int64) :: qboot, qthing, qsealed, qopen, qrest, qagain, qwrong, qopened, qplain, qpsave
   integer :: port, fd, err, i, nfail, etype

   nfail = 0
   port = 43120
   call get_command_argument(1, arg)
   if (len_trim(arg) > 0) read (arg, *) port

   fd = PX_BAD_FD
   do i = 1, 50
      call px_tcp_connect(port, fd, err)
      if (err == CAPNP_OK) exit
      call execute_command_line('sleep 0.2')
   end do
   if (fd == PX_BAD_FD) then
      print '(a)', 'FAIL: could not connect to C++ peer'
      error stop 1
   end if
   call rpc_conn_init(conn, fd, nosrv)

   call capnp_message_init_builder(owners, err)
   holder = capnp_new_struct(owners, 0, 2, err)
   call capnp_set_root(owners, holder, err)
   call capnp_set_text(holder, 0, 'alice', err)
   call capnp_set_text(holder, 1, 'bob', err)
   alice = capnp_getp(holder, 0, err)
   bob = capnp_getp(holder, 1, err)

   call rpc_bootstrap_send(conn, vault, err)
   call check_(err == CAPNP_OK, 'bootstrap sent')
   qboot = vault%id
   call settle(qboot, 'bootstrap')
   call rpc_result_cap(conn, qboot, [integer ::], vault, err)
   call check_(err == CAPNP_OK .and. vault%kind == RPC_CAP_IMPORT, 'bootstrap settles')

   call call0(vault, VAULT_IFACE, 0, qthing)
   call settle(qthing, 'Vault.thing')
   call rpc_result_cap(conn, qthing, [0], thing, err)
   call check_(err == CAPNP_OK, 'Vault.thing cap')
   call ask_name(thing, THING_IFACE, 'name')

   call rpc_persistent_save_begin(conn, thing, m, alice, qsealed, err)
   call check_(err == CAPNP_OK, 'sealed save begun')
   call rpc_call_send(conn, m, err)
   call settle(qsealed, 'sealed save')
   call rpc_persistent_save_wait(conn, qsealed, ref, err)
   call check_(err == CAPNP_OK .and. ref%kind == CAPNP_PK_STRUCT, 'sealed save returned a struct')
   call print_ref('save-sealed', ref, 'thing:main:alice')

   call rpc_persistent_save_begin(conn, thing, m, qid=qopen, err=err)
   call check_(err == CAPNP_OK, 'unsealed save begun')
   call rpc_call_send(conn, m, err)
   call settle(qopen, 'unsealed save')
   call rpc_persistent_save_wait(conn, qopen, ref, err)
   call check_(err == CAPNP_OK, 'unsealed save returned')
   call print_ref('save-unsealed', ref, 'thing:main')

   call rpc_persistent_save_wait(conn, qsealed, ref, err)
   call begin_restore(ref, alice, qrest)
   call settle(qrest, 'restore sealed')
   call rpc_result_cap(conn, qrest, [0], restored, err)
   call check_(err == CAPNP_OK, 'restored cap')
   call ask_name(restored, THING_IFACE, 'restore-sealed')

   call rpc_persistent_save_begin(conn, restored, m, bob, qagain, err)
   call rpc_call_send(conn, m, err)
   call settle(qagain, 'restored save')
   call rpc_persistent_save_wait(conn, qagain, ref, err)
   call check_(err == CAPNP_OK, 'restored save returned')
   call print_ref('restored-save', ref, 'thing:main:bob')
   call rpc_finish_send(conn, qagain, .false., err)

   call rpc_persistent_save_wait(conn, qsealed, ref, err)
   call capnp_set_text(holder, 0, 'mallory', err)
   alice = capnp_getp(holder, 0, err)
   call begin_restore(ref, alice, qwrong)
   call settle(qwrong, 'restore wrong owner')
   call print_failure('restore-wrong-owner', qwrong, EXCEPTION_TYPE_FAILED_E)
   call rpc_finish_send(conn, qwrong, .false., err)

   call rpc_persistent_save_wait(conn, qopen, ref, err)
   call begin_restore(ref, bob, qopened)
   call settle(qopened, 'restore unsealed')
   call rpc_result_cap(conn, qopened, [0], opened, err)
   call check_(err == CAPNP_OK, 'restored unsealed cap')
   call ask_name(opened, THING_IFACE, 'restore-unsealed')

   call call0(vault, VAULT_IFACE, 1, qplain)
   call settle(qplain, 'Vault.plain')
   call rpc_result_cap(conn, qplain, [0], plain, err)
   call check_(err == CAPNP_OK, 'Vault.plain cap')
   call ask_name(plain, PLAIN_IFACE, 'plain')

   call capnp_set_text(holder, 0, 'alice', err)
   alice = capnp_getp(holder, 0, err)
   call rpc_persistent_save_begin(conn, plain, m, alice, qpsave, err)
   call rpc_call_send(conn, m, err)
   call settle(qpsave, 'Plain save')
   call rpc_persistent_save_wait(conn, qpsave, ref, err, etype)
   call check_(err == RPC_ERR_EXCEPTION .and. etype == EXCEPTION_TYPE_UNIMPLEMENTED_E, &
               'Plain save raised unimplemented')
   call check_(ref%kind == CAPNP_PK_NULL, 'Plain save gave no sturdy ref')
   call print_failure('plain-save', qpsave, EXCEPTION_TYPE_UNIMPLEMENTED_E)
   call rpc_finish_send(conn, qpsave, .false., err)

   call rpc_finish_send(conn, qsealed, .false., err)
   call rpc_finish_send(conn, qopen, .false., err)
   call rpc_finish_send(conn, qrest, .true., err)
   call rpc_finish_send(conn, qopened, .true., err)
   call rpc_finish_send(conn, qplain, .true., err)
   call rpc_finish_send(conn, qthing, .true., err)
   call rpc_release_send(conn, restored, err)
   call rpc_release_send(conn, opened, err)
   call rpc_release_send(conn, plain, err)
   call rpc_release_send(conn, thing, err)
   call rpc_finish_send(conn, qboot, .true., err)
   call rpc_conn_close(conn)
   call capnp_message_free(owners)

   if (nfail > 0) then
      print '(a,i0,a)', 'FAILED: ', nfail, ' assertion(s)'
      error stop 1
   end if

contains

   subroutine check_(cond, what)
      logical, intent(in) :: cond
      character(len=*), intent(in) :: what
      if (.not. cond) then
         nfail = nfail + 1
         print '(a,a)', 'FAIL: ', what
      end if
   end subroutine check_

   subroutine settle(qid, what)
      integer(int64), intent(in) :: qid
      character(len=*), intent(in) :: what
      integer :: n, e, q
      logical :: handled
      if (qid < 0_int64 .or. qid >= int(size(conn%questions), int64)) then
         call check_(.false., what//' question')
         return
      end if
      q = int(qid)
      do n = 1, WAIT_TRIES
         if (conn%dead) exit
         if (conn%questions(q)%returned) return
         call rpc_pump_poll(conn, 50, handled, e)
         if (e /= CAPNP_OK .and. e /= RPC_ERR_DEAD) exit
      end do
      call check_(.false., what//' returned')
   end subroutine settle

   subroutine call0(target, iface, method, qid)
      type(rpc_cap_t), intent(in) :: target
      integer(int64), intent(in) :: iface
      integer, intent(in) :: method
      integer(int64), intent(out) :: qid
      integer :: e
      call rpc_call_begin(conn, target, iface, method, m, params, qid, e)
      if (e == CAPNP_OK) s = capnp_new_struct(m, 0, 0, e)
      if (e == CAPNP_OK) call payload_content_set(params, s, e)
      if (e == CAPNP_OK) call rpc_call_send(conn, m, e)
      call check_(e == CAPNP_OK, 'call sent')
   end subroutine call0

   subroutine ask_name(target, iface, step)
      type(rpc_cap_t), intent(in) :: target
      integer(int64), intent(in) :: iface
      character(len=*), intent(in) :: step
      integer(int64) :: q
      type(capnp_ptr_t) :: content
      character(len=:), allocatable :: name
      integer :: e
      call call0(target, iface, 0, q)
      call settle(q, step)
      call rpc_result_content(conn, q, content, e)
      if (e == CAPNP_OK) call capnp_get_text(content, 0, name, e)
      call check_(e == CAPNP_OK, step//' name read')
      if (e /= CAPNP_OK) name = ''
      print '(a,a,a)', step, ' name=', name
      call rpc_finish_send(conn, q, .false., e)
   end subroutine ask_name

   subroutine begin_restore(sturdy, owner, qid)
      type(capnp_ptr_t), intent(in) :: sturdy, owner
      integer(int64), intent(out) :: qid
      integer :: e
      call rpc_call_begin(conn, vault, VAULT_IFACE, 2, m, params, qid, e)
      if (e == CAPNP_OK) s = capnp_new_struct(m, 0, 2, e)
      if (e == CAPNP_OK) call capnp_setp(s, 0, sturdy, e)
      if (e == CAPNP_OK) call capnp_setp(s, 1, owner, e)
      if (e == CAPNP_OK) call payload_content_set(params, s, e)
      if (e == CAPNP_OK) call rpc_call_send(conn, m, e)
      call check_(e == CAPNP_OK, 'restore sent')
   end subroutine begin_restore

   subroutine print_ref(step, sturdy, want)
      character(len=*), intent(in) :: step, want
      type(capnp_ptr_t), intent(in) :: sturdy
      character(len=:), allocatable :: token
      character(len=16) :: hex
      integer(int64) :: serial_got
      integer :: e
      call capnp_get_text(sturdy, 0, token, e)
      if (e /= CAPNP_OK) token = ''
      serial_got = capnp_get_u64(sturdy, 0_int64)
      call check_(e == CAPNP_OK .and. token == want, step//' token')
      call check_(serial_got == SERIAL, step//' serial')
      write (hex, '(z16.16)') serial_got
      print '(a,a,a,a,a)', step, ' token=', token, ' serial=', hex
   end subroutine print_ref

   subroutine print_failure(step, qid, want)
      character(len=*), intent(in) :: step
      integer(int64), intent(in) :: qid
      integer, intent(in) :: want
      type(capnp_ptr_t) :: content
      character(len=*), parameter :: names(0:3) = [character(len=13) :: &
                                                   'failed', 'overloaded', 'disconnected', 'unimplemented']
      integer :: e
      etype = -1
      call rpc_result_content(conn, qid, content, e, etype)
      call check_(e == RPC_ERR_EXCEPTION .and. etype == want, step//' exception type')
      if (e /= RPC_ERR_EXCEPTION) then
         print '(a,a)', step, ' ok'
      else if (etype >= 0 .and. etype <= 3) then
         print '(a,a,a,a,a)', step, ' type=', trim(names(etype)), ' reason=', conn%abort_reason
      else
         print '(a,a,i0,a,a)', step, ' type=', etype, ' reason=', conn%abort_reason
      end if
   end subroutine print_failure

end program persist_client

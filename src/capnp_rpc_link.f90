subroutine capnp_rpc_link()
   use capnp_rpc, only: rpc_conn_t
   type(rpc_conn_t) :: conn
   integer :: bytes
   bytes = storage_size(conn)
   if (bytes < 0) stop 1
end subroutine capnp_rpc_link

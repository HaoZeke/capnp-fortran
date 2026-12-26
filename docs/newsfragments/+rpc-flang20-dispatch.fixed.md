flang 20 calls an extended server's type-bound dispatch when `dispatch_fp` is null.
flang 18.1.3 does not lower polymorphic procedures, so that build still uses `rpc_server_bind`.

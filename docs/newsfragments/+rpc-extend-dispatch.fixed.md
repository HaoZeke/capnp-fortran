An extended RPC server's type-bound `dispatch` runs again on gfortran and LFortran when `dispatch_fp` is null.
flang still dispatches only through the `c_funptr` set by `rpc_server_bind`.

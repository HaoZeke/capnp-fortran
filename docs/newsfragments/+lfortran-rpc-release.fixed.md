Releasing an owned RPC membrane compiles under LFortran.
The membrane is reached through `c_f_pointer` and deallocated from that pointer.
An export is released only when `held_live` reports a live server.

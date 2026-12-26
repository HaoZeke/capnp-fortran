A field load, field store, pointer store, or copy through a handle whose segment is past the message's segment count returns the default or `CAPNP_ERR_BOUNDS`.
A handle into segment 2 no longer faults after its message is started again as a default builder.

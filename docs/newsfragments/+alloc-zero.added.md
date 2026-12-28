`capnp_arena_alloc` and `capnp_new_list` take an optional `zero` argument.
The default is true.
False skips the zero fill of the object.
The landing pad is still zeroed.

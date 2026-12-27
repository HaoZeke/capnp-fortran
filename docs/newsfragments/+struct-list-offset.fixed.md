`capnp_list_set_struct_i32` returns `CAPNP_ERR_BOUNDS` for an empty list at the 4 offsets from `huge/8 - 3` through `huge/8`.
`(off + 4) * 8` overflows a signed int64 at those offsets, and the empty list is left unchanged.

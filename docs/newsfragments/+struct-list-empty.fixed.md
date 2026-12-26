`capnp_list_set_struct_i32` checks the list kind and the field offset when the length is 0.
A bit list and a pointer list still return `CAPNP_ERR_KIND`.
A 1 byte element and an offset outside the data section still return `CAPNP_ERR_BOUNDS`.

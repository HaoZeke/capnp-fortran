A slice copy checks kind, bounds, and the caller array once.
A whole-list copy checks kind and the caller length.
A passing check calls the slice copy.
That call checks kind and the caller array again.
That call also checks the bounds.
capnp_list_get_items_<T> copies a whole list into the caller array.
capnp_list_set_items_<T> writes a whole list from the caller array.
capnp_list_get_slice_<T> copies a slice into the caller array.
capnp_list_set_slice_<T> writes a slice from the caller array.
The slice is an offset plus a count.
T is i8, i16, i32, i64, f32, f64, or bool.
A null or zero-length list with an empty copy returns CAPNP_OK.
set_all checks the caller length.
A mismatched length returns before the slice copy.
A length of zero returns before the slice copy.
A positive length calls the slice copy.
U is i8, i16, i32, i64, or bool.

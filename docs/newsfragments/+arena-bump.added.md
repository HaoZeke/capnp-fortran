`capnp_arena_bump` takes a word count from the unused tail of one segment.
A short tail returns false and leaves that segment unchanged.

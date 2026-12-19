Pointer reads, totalSize, and copy keep the full 1.4.0 failure sentence.
The caller's why receives that sentence from the public entry.
A quiet copy allocates no sentence on the message.
A failed sentence allocation returns the allocation error.
The builder returns that error when its first segment table fails.
Growing the segment table returns the same error on the next allocation.
A copy reports that allocation error when its capability table fails.
Failed allocation of an empty byte table returns the allocation error.
A failed empty view table returns that same error.
A text read returns that error when its empty string allocation fails.
test/alloc_status.f90 keeps one row for each of those returns.

The `capnp_total_size` walk continues in place for a struct with one nonzero pointer.
It also continues in place for a list with one pointer slot, near or far.
A second nonzero pointer in a struct, or a second slot in a list, pushes a resume frame.
That frame stays while a later slot of the same struct or list is still pending.
The frame stack grows without bound when the walk enters the cycle while such a slot is pending.
That holds on a reader with depth `huge(0)` and `budget=.false.`.
A cycle entered only by the in-place step, or only as each last slot, loops without growing memory.
A pending slot also grows the frame stack on a builder with the default budget.
A builder skips the traversal charge.
A reader of untrusted data should keep the default budget or a finite depth.

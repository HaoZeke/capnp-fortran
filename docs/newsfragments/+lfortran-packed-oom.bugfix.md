Packed unpack reports an allocation failure instead of ending the process when the expanded bytes do not fit.
The growth buffer is obtained from the C allocator, which returns a null pointer on failure.

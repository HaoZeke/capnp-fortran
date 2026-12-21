An empty segment table is allocated with a length that is not a compile-time constant, so the allocation status stays checked when LFortran drops the check for a literal zero length.

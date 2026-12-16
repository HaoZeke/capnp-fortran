Under `__OPTIMIZE__`, contiguous little-endian `cp_get_i64` has a path.
That path assigns the buffer bytes to a local array and transfers it.
Any other `cp_get_i64` walks the bytes in source order.
Under `__OPTIMIZE__`, `cp_get_f64` has a contiguous little-endian path.
That branch assigns the buffer bytes to a local array and transfers it.
Under `__OPTIMIZE__`, any other `cp_get_f64` assembles an integer.
That branch transfers the integer.
Without `__OPTIMIZE__`, `cp_get_f64` calls `cp_get_i64`.
Under `__OPTIMIZE__`, `cp_put_i64` has a contiguous little-endian path.
That branch uses transfer and assigns the resulting bytes to the buffer.
Wall time depends on the host.
The table is big_build `cp_put_i64` on gfortran 13.3.
Each tip cost is lower.
The unit is the `Ir` count from `callgrind_annotate`.

    -O0 301001505 269001345
    -O1 119000595 67000335
    -O2 108000540 8000040
    -O3 54000270 8000040

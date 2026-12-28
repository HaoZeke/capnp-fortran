Under `__OPTIMIZE__`, contiguous little-endian `cp_get_i16` and `cp_put_i16` copy 2 bytes.
Under `__OPTIMIZE__`, contiguous little-endian `cp_get_i32` and `cp_put_i32` copy 4 bytes.
On a little-endian host, a list value of 1, 2, 4, or 8 bytes is copied at that width.
A bool element is 1 bit.

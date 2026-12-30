Printing a `Float64` or `Float32` value no longer multiplies two 32-bit values in a signed 64-bit integer, which overflowed for values such as 3.14159. The printed text is unchanged.

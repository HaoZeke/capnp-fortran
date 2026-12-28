A field narrower than 64 bits stores the low bits of a quoted JSON integer.
The decode reports a recoverable failure when those bits differ.
An unquoted JSON number of at least 2^63 stores 127, 32767, or 2147483647 in an Int8, Int16, or Int32 field.
That number stores 255, 65535, or 4294967295 in a Uint8, Uint16, or Uint32 field, and the decode reports a recoverable failure.

Decimal text is converted with `strtod_l` or `strtof_l` in the C locale.
An integer from -2^53 to 2^53 becomes a double directly.

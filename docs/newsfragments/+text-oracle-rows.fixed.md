A group shorthand that is not 1 value leaves the previous arm.
Junk after a nested struct keeps the previous pointer.
A bare number, `$4`, `@4`, or a finished double-quoted name still reads the next field.
An apostrophe, an open quote, `{`, `}`, `;`, `\`, or a broken `0x` writes 0 bytes.
A close parenthesis inside a string, then a group at depth 1, writes 0 bytes.

A finished unresolved text name writes 0 bytes, unless the name starts with a minus sign.
A number glued to a name writes 0 bytes.
Junk after an unresolved name still reads the next field.
An unfinished hex prefix writes 0 bytes.
A parenthesized group that is the junk after a number writes 0 bytes when a separator follows the group.
That separator is a comma, a close parenthesis, a close bracket, or the end of the input.
Junk after that group still reads the next field.
A ) inside a string or a comment stays in that group.

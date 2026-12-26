An unresolved text name, and a number glued to a name, write 0 bytes.
An unfinished hex prefix writes 0 bytes.
A parenthesized group that is the junk after a number writes 0 bytes when a separator follows the group.
That separator is a comma, a close parenthesis, a close bracket, or the end of the input.
Junk after that group still reads the next field.
A ) inside a string or a comment stays in that group.

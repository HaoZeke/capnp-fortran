+1, .5, 08, and a bare minus leave a union group arm unset.
0x"ab" still selects that arm. (foo,) writes 0 bytes.
(([1])) keeps the list element. -.foo keeps the message.
import "..."(x) and import "...".foo write 0 bytes.
A sigil in a named value keeps the later field.
A bracket inside a missed group is not the next list.

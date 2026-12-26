(.5(x)) selects a union group and stores the defaults.
(,) and ((,)) leave the struct pointer unset.
(,,) still adopts it.
(v = 1,, 2) stores v.
(n = 7,,) stores n.
A sigil on a group keeps the message.
([1] junk) does not drop a later list.

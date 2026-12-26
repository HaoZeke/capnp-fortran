A bracket where a struct is expected leaves that slot unset and still reads the next field.
([1], b = 2) keeps b.
([1], n = 2) on a nested struct stores n.

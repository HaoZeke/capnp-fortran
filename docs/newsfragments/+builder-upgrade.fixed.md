A builder get of a struct or a struct list now widens an older object to the schema size by moving its pointer words onto the same children and clearing only the old body.

Reserving segment bytes keeps the arena word count in a 64-bit integer.
A word count past the default integer range is no longer narrowed before the arena is allocated.

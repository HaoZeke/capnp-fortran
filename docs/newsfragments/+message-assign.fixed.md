Assigning a message duplicates unpooled owned bytes, and a failed copy does not free a block the source still owns.
A failed assignment leaves the destination unchanged.
Parent assignment copies those bytes because they live in an allocatable component.
Assigning one view message to another copies it even when both came from one parent copy.

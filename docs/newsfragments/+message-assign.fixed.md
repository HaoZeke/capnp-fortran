Assigning a message duplicates unpooled owned bytes, and a failed copy does not free a block the source still owns.
Parent assignment copies those bytes because they live in an allocatable component.

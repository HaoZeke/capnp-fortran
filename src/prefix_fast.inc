! Fast path only while segment 1 of msg is the prefix the ordinary setter writes.
! A handle on another message takes that setter.
! esize -2 is an unread pointer. That setter opens it before the store.
pfx_fast = cur%live .and. associated(root%msg, msg) .and. root%seg == 1 .and. &
           root%kind == CAPNP_PK_STRUCT .and. .not. root%frozen .and. &
           root%esize /= -2 .and. msg%nsegs >= 1 .and. msg%table_slot == 3 .and. &
           msg%arena_slot == 1 .and. allocated(msg%arena_a) .and. &
           msg%fix_a(1)%owned .and. msg%fix_a(1)%pool_chunk == 0 .and. &
           msg%fix_a(1)%pool_at == 0_int64 .and. &
           msg%bump_gen /= 0_int64 .and. msg%bump_cap >= 0_int64 .and. &
           msg%fix_a(1)%bump_at == msg%bump_gen

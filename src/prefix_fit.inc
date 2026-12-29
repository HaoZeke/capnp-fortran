if (.not. associated(root%msg)) then
   err = CAPNP_ERR_ARG
else
   span = int(root%dwords + root%pwords, int64)*8_int64
   nlen = msg%bump_len
   if (root%live_gen /= msg%live_gen .or. root%seg /= 1 .or. &
       root%off < 0_int64 .or. span < 0_int64 .or. nlen < 0_int64 .or. &
       root%off > nlen) then
      err = CAPNP_ERR_BOUNDS
   else if (span > nlen - root%off) then
      err = CAPNP_ERR_BOUNDS
   else if (pfit_mode == FIT_ROOT) then
      if (nlen < 8_int64) then
         err = CAPNP_ERR_BOUNDS
      else
         err = CAPNP_OK
      end if
   else if (pfit_mode /= FIT_FIELD) then
      err = CAPNP_OK
   else if (pfit_nbytes < 0_int64 .or. pfit_byte < root%off) then
      err = CAPNP_ERR_BOUNDS
   else
      if (root%dbits >= 0_int64) then
         nbits = root%dbits
      else
         nbits = int(root%dwords, int64)*64_int64
      end if
      dend = root%off + (nbits + 7_int64)/8_int64
      send = root%off + span
      if (dend > send) dend = send
      if (pfit_byte > dend) then
         err = CAPNP_ERR_BOUNDS
      else if (pfit_nbytes > dend - pfit_byte) then
         err = CAPNP_ERR_BOUNDS
      else
         err = CAPNP_OK
      end if
   end if
end if

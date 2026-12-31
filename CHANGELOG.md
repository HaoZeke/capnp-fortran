# Changelog

All notable changes to this project are documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).
Pre-1.0 minor releases may include breaking API changes.

<!-- towncrier release notes start -->

## [0.6.0] - 2026-12-31

### Security

- Handles opened before `capnp_segment_view` points a segment at a shorter buffer no longer read past that buffer. They also stay inside the storage that a later `capnp_seg_reserve` gives the segment. An element there reads as 0, a field reads as its default, and the get slices give `CAPNP_ERR_BOUNDS`. Copying such a handle into another message with `capnp_setp`, `capnp_set_root` or `capnp_copy` gives `CAPNP_ERR_BOUNDS`. An element of a pointer list gets the same check. A `capnp_setp` within the message to such a handle in another segment gives `CAPNP_ERR_BOUNDS` too. A handle kept across `capnp_message_init_builder` or `capnp_deserialize_bytes` on its message no longer reads past the new storage. Inside that storage it reads the bytes that the message now has there. Bytes between the segment length and the buffer size are still read as before.
- `capnp_segment_view` leaves the segment empty when a buffer of 2 or more elements is not contiguous, and `capnp_deserialize_view` refuses such a buffer with `CAPNP_ERR_ARG`. Both used to read the bytes that follow the first element in memory. For a reversed or strided pointer those bytes lie outside the array or between its elements.
- `px_send_all`, `px_recv_all` and `px_recv_some` give `CAPNP_ERR_ARG` for a strided or reversed buffer of 2 or more elements and move no byte. They used to send the bytes that follow the first element in memory, or receive into them. For a reversed buffer those bytes lie past the array, and for a strided one between its elements.

### Added

- `capnp_list_open_cursor` opens a struct list once. `capnp_cursor_get_<N>` and `capnp_cursor_set_<N>` then read and write one field of element `i` with the same values, errors and bytes as `capnp_list_get_struct` followed by `capnp_get_<N>` or `capnp_set_<N>`. Writing one field of every element of a 4096-element struct list takes 23963 ns through a cursor, against 92530 ns through `capnp_list_get_struct` and `capnp_set_<N>`.
- `capnp_list_view` opens a primitive list once, and `capnp_view_get_<T>` and `capnp_view_set_<T>` then read and write its elements with the same values, errors and bytes as `capnp_list_get_<T>` and `capnp_list_set_<T>`. Writing 262144 `Int32` values one at a time through a view takes 699618 ns, against 1038026 ns through `capnp_list_set_i32`. Reading them through a view takes 955684 ns, against 858240 ns through `capnp_list_get_i32`, so `capnp_list_get_i32` stays the faster read. Each call still checks the index, the element size, the message generation and the segment storage.

### Developer

- Export the homepage title in `docs/orgmode/index.org` as the single top-level heading, add explicit social preview image alternative text, and add repository standards files.
- The manual site serves `CITATION.cff`, `codemeta.json`, a Markdown copy of each page to a client that asks for `text/markdown`, a 404 page, and light and dark badges. Its Shields.io endpoint names the release version. The footer shows 4 service badges, and the navigation fits a tablet screen.

### Changed

- Text encode and JSON encode of a 256-element message take 2036 ns and 2110 ns instead of 1952 ns and 1994 ns. The 4- and 4096-element rows stay within 2 percent. In a portable build, the encoders run the same instructions per call with and without the struct-list cursor procedures. Against 0.5.1, the float printer fix adds 4 instructions per call. Those cursor procedures grow the `capnp_message` object and shift `capnp_append_i32` in the linked binary from a 32-byte boundary to 16 bytes past one.
- `capnp_list_get_<T>` and `capnp_list_set_<T>` for `i8`, `i16`, `i32`, `i64`, `f32` and `f64` run fewer tests per element on the default builder's storage. Reading 262144 `Int32` values one at a time takes 858240 ns instead of 1041225 ns, and writing them takes 1038026 ns instead of 1160622 ns. Every check and error code is unchanged.

### Fixed

- Compact JSON of a struct field and text that quotes a parenthesized external constant no longer stop a `-fcheck=all` build with a recursive call error. `json_emit` and `wrapped_external_body` are now `recursive`.
- Compact text no longer stops a `-fcheck=all` build with a recursive call error for 2 kinds of schema. The first is a group that contains a struct, or a list of structs, whose type has a group. The second is a nested struct of a generic with a field whose type is a nested struct of that generic. `enc_group_sink` and `emit_branded_struct` are now `recursive`.
- Printing a `Float64` or `Float32` value no longer multiplies two 32-bit values in a signed 64-bit integer, which overflowed for values such as 3.14159. The printed text is unchanged.
- `px_recv_all` and `px_recv_some` take their buffer as `intent(inout)`, so a refused receive leaves the caller's bytes as they were, and so do the bytes past `got` after a short `px_recv_some`. `px_recv_some` returns `got = 0` at once for an empty buffer, as `px_recv_all` and `px_send_all` do, instead of waiting in `recv`.


## [0.5.1] - 2026-12-29

### Fixed

- `capnp_text_decode` returns at a `)` or `]` with no open bracket instead of reading element 0 of its bracket stack.

### Changed

- A primitive list element get or set reads or writes the word in place. This holds in a builder message of 1 or 2 segments on a little-endian host. A 262144-element `int32` list builds in 2559105 ns, against 7373606 ns in 0.5.0.
- `capnp_set_data` copies a contiguous byte array with 1 `memcpy`. A 262144-byte Data field builds in 8734 ns, against 112762 ns in 0.5.0.
- Framing a message takes 130 ns, against 544 ns in 0.5.0.
- Canonicalization skips a null pointer word and charges no traversal budget for it. It takes 4402 ns, against 11082 ns in 0.5.0.

## [0.5.0] - 2026-12-28

### Breaking

- A generated server is a derived type with a c_funptr slot for each method.
  The root server keeps rpc_server_t, and a child extends that derived type.
  A capability setter takes the declared client type, so a child client is passed as that parent component.
- The remote procedure call (RPC) server and the byte stream are plain derived types.
  A server stores its call and free procedures in c_funptr components.
  A byte stream stores send, receive, poll, close.
  `rpc_byte_stream_init` and `rpc_stream_bind` set up that stream.
- The public `bytes` pointer on `capnp_segment_t` and the public `segs` array on `capnp_message_t` are gone. The message arena
  stores pooled segment bytes. Unpooled owned segments use the `loose` array. If allocating `loose` fails, the call returns an
  allocation error and the previous storage stays. A view aliases caller memory. The segment table no longer triggers LFortran
  0.71.0's unchecked descriptor allocation. Pass the message to `capnp_seg_bytes(seg, msg)` so pooled bytes come from that message's
  arena. `capnp_seg_view`, `capnp_message_table`, `capnp_seg_len` and `capnp_seg_reserve` cover the rest of that storage.

### Security

- A chain of 5000 inline groups encodes.
  The text matches Cap'n Proto 1.4.0, and a repeated group node still returns a depth error.
- Text decode rejects a token once 64 parentheses or brackets are already open.
  That matches the Cap'n Proto 1.6.1 lexer.
  64 empty parentheses still decode, and 65 are a parse error.
  capnp_text_span accepts 64 empty parentheses and returns CAPNP_ERR_ARG for a 65th open parenthesis or bracket.
- The schema loader rejects a field or `discriminant` offset outside the struct.
  It rejects a group whose scope differs from the struct that references it.
  A nested group raises each scope struct to at least the group's data-word and pointer counts.

### Added

- `capnp_arena_alloc` and `capnp_new_list` take an optional `zero` argument.
  The default is true.
  False skips the zero fill of the object.
  The landing pad is still zeroed.
- `capnp_arena_bump` takes a word count from the unused tail of one segment.
  A short tail returns false and leaves that segment unchanged.
- `capnp_list_set_struct_i32` writes 1 int32 field of every element of a struct list.
  The byte offset selects the field in the element data section.

### Developer

- Codegen parity accepts LLVM flang's `_QMcapnp_rpcP` module symbols.
- The codegen and bounds checks recompile with the compiler that wrote the module files.
- The codegen-rpc-name test takes `intent(out)` on its error argument, as the other testdrive cases do.
- The test driver treats an fpm profile named flang-new-20 as flang 20.
- The tutorial compiles `schema/addressbook.capnp` and runs `example/write_read/write_read.f90`.
  A performance page shows `capnp_list_set_items_i32` and `capnp_list_get_all_i32`.

### Changed

- A JSON integer of at most 15 digits becomes a double with no allocated token.
- Compact text encode of a plain struct is faster.
  Compact JSON encode of a plain struct is faster.
  The caller buffer is allocated once, at the final length.
  A plain struct encodes from the decoded field plan.
- On a builder, `text_near` writes the text at the tail of the pointer segment.
  The slot is an empty struct pointer or an empty pointer-list element.
  It runs when the index is in range and the handle is already read.
  The slot is empty and inside the segment.
  The text is below 536870911 bytes, and the tail has room.
  The pointer is then a near pointer.
  A text of 256 bytes or more uses that path when the conditions above hold.
  A text of 536870911 bytes or more is passed to `capnp_new_list`.
  The element count is the byte length plus 1 trailing null (NUL).
  A count of 536870912 or more is rejected.
  The longest accepted text is 536870910 bytes, Cap'n Proto C++ 1.4.0 `MAX_TEXT_SIZE`.
  Its element count adds 1 trailing NUL.
  After `text_near` returns false, that builder requests a text from the pointer segment.
  The handle is already read.
  That text is below 536870911 bytes.
  An occupied slot is left alone, so a replacement uses that request.
  The object is placed in that segment only when the segment can hold it.
  When the pointer segment is too short for the object, the latest segment is tried.
  That try puts 1 landing-pad word in front of the object.
  When that latest segment is also short, a new segment opens with the same 1 word pad.
  An unread handle calls the list allocator with no preferred segment.
- Text decode of a plain struct is faster.
  The struct fields are Bool, integer, float, Text, List(Int32).
  JSON decode of a plain struct is faster.
  The struct fields are Bool, Int64, Float64, Text, List(Int32).
- Under `__OPTIMIZE__`, contiguous little-endian `cp_get_i16` and `cp_put_i16` copy 2 bytes.
  Under `__OPTIMIZE__`, contiguous little-endian `cp_get_i32` and `cp_put_i32` copy 4 bytes.
  On a little-endian host, those list values are copied at their width.
  Those widths are the powers of 2 from 1 byte to 8 bytes.
  A bool element is 1 bit.

### Fixed

- ((foo).bar) on a list writes 0 bytes.
  Junk after that member keeps the message.
- ((n = 7,,)) stores n.
  One extra pair of parentheses keeps that named field.
- ((v = 1,, [2])) stores v.
  ((,), tag = 3) stores tag.
  (([2], v = 1)) stores v.
- (+) and () keep the inner struct.
  Junk after that group leaves the pointer unset.
- (.5(x)) selects a union group and stores the defaults.
  (,) and ((,)) leave the struct pointer unset. (,,) adopts it.
  (v = 1,, 2) stores v. (n = 7,,) stores n.
  A sigil on a group keeps the message.
  ([1] junk) keeps a later list.
- ([2],,) leaves the list unset.
  tag after that value stays.
- ([],,) leaves the list unset.
  ([2],, [3]) leaves the list unset.
  tag after that value stays.
- (red,) in a float list writes 0 bytes.
  The same row in a float32 list writes 0 bytes.
- (void,) is one positional value.
  A nested arm stays when its group is left.
  A non-union field stays when the new arm leaves it unchanged.
  The text pointer on a later value of the same union stays.
- +1 and .5 leave a union group arm unset.
  08 and a bare minus leave that arm unset.
  A lowercase hex prefix before a quote selects that arm.
  (foo,) writes 0 bytes.
  (([1])) keeps the list element.
  -.foo keeps the message.
  `import "..."(x)` and `import "...".foo` write 0 bytes.
  A sigil in a named value keeps the later field.
  A bracket inside a missed group stays outside the following list.
- -inf selects a union group arm and stores the float.
  -info, -nan, and +inf leave that arm unset.
- 1 empty slot keeps its enclosing struct.
  (inner = (,)) leaves inner unset and keeps the struct, and (,) junk drops it.
- 1 extra pair of parentheses around a list slot stores the named field.
  ((v = 1,, [2])) stores v, and that list stays inside the field.
- 1 trailing comma keeps a wrong literal as a hard error.
  (true,) in an enum list writes 0 bytes, and (red,) in a bool list does the same.
- 1.e2 on a group is one float.
  The message stays, and 1.foo writes 0 bytes.
- A JSON group adopts its active union arm and its non-union fields.
  An inactive pointer written inside that group stays out of the parent.
- A Uint64 field stores 18446744073709551615 when an unquoted JSON number's double equals 2^64.
- A backtick span reads the next character only after the index check.
  Each of the 5 loops stops on a newline or a carriage return inside the text.
- A bare dot fails the primary parse.
  ..foo and .(x) keep the message.
  .5(x) keeps the message.
  .5.foo writes 0 bytes.
- A bracket after a missed number stays out of that list value.
  The next list keeps its own elements.
- A bracket where a struct is expected leaves that slot unset and still reads the next field.
  ([1], b = 2) keeps b. ([1], n = 2) on a nested struct stores n.
- A call after a number writes 0 bytes on every field, including a bool or a list element.
  A spaced hex blob still prints the message.
  A JSON object on hex or base64 data prints the message too.
  (1, 2) leaves a struct empty, ((u8 = 1), i8 = 2) keeps i8, and - 1 sets a group.
- A closed call after a struct or list element writes 0 bytes.
- A comma after numeric junk keeps the nested struct.
  A later field inside that struct stays, and junk without a comma leaves that field unset.
- A command-line argument longer than the compiler's intrinsic limit is read in full on Linux.
  capnpc-fortran sees the whole offline request path, and capnpf sees the whole option.
  The message handle keeps npad as its last component. Its byte size is a compiler choice.
- A comment inside (,) leaves the struct unset.
  A closing parenthesis in that comment stays in the comment.
  A quote or a backtick there remains part of the comment.
- A comment inside the parentheses still opens the list.
  A newline comment before ([],) stores the empty list.
  The same comment before ([2]) stores [2].
- A comment or a backtick after a missed number stays inside that value.
  Junk after a parenthesized unsigned comma leaves that value unset.
  That value writes 0 bytes on a finished call, a non-token byte, or a non-ASCII byte.
  +(1) on a non-number keeps the message.
- A data store whose segment is outside 1:nsegs returns CAPNP_ERR_BOUNDS before the byte list is built.
  Generated init and set return before they allocate on a segment past 1:nsegs.
  Dynamic init and a same-message dynamic set return early, with no allocation.
  A codec struct allocation and a codec list allocation stop before any new object.
  A missed Int32 prefix returns before it allocates.
  An upgrade of a slot of at least 0 on a dropped host returns CAPNP_ERR_SEGMENT.
  The return comes before the new struct or list.
  An upgrade of slot -1 returns CAPNP_ERR_BOUNDS when the object segment is outside 1:nsegs.
  A null object returns before the segment read.
- The builder rejects a handle before allocating when its object lies outside the live bytes of its segment.
  `capnp_copy` rejects a dropped or truncated source before allocating.
- An old handle is rejected after reinit, rewind, free, deserialize, or assignment.
  A later allocation that reuses the old offset leaves that handle rejected.
  A resolved list store through that handle returns `CAPNP_ERR_BOUNDS` and leaves the bump length unchanged.
  `capnp_codec_new_struct` and `capnp_codec_alloc_list` do the same before they allocate.
  `capnp_list_set_slice` does the same before it writes.
  A union pointer init does the same before it allocates.
  `dyn_copy_default` and `dyn_copy_member` do the same before they allocate.
  `capnp_set` and `capnp_list_set` do the same before they write.
  `capnp_set_which` and `capnp_set_root` do the same before they write.
  `prefix_bool` and `prefix_i64` compare the field end with the data section.
  `prefix_f64` and `prefix_f32` do the same.
  `prefix_put_int` does the same.
  `prefix_root` requires its 8-byte word inside the live length.
  `prefix_text` and `prefix_i32_list` require the pointer word to end inside the struct.
  `prefix_i32_list` checks the slot before `capnp_place_list`.
  A slot outside the pointer section returns `CAPNP_ERR_BOUNDS` before that call.
  A host whose kind differs from a struct returns `CAPNP_ERR_KIND` before that call.
  The compare is inlined in each of those routines.
  Each compare requires the struct to end inside the live length.
  The compare returns `CAPNP_ERR_BOUNDS` before the call writes.
  A rejected call leaves the bump length and the arena bytes unchanged.
  A field that fits still stores.
  A `prefix_struct` whose cursor length differs from the live length uses `capnp_place_struct`.
  A zero-size `prefix_struct` keeps its offset inside the live length.
  The bump length stays the same on that zero-size call.
  A zero-length `prefix_i32_list` keeps its landing inside the live length.
  The bump length stays the same on that zero-length call.
  A cursor length of 24 with a live length of 16 does the same.
  A live handle on those calls still returns `CAPNP_OK`.
  A live struct on segment 1 uses the fast path.
  The bump generation must still name that segment.
  Every other call uses the ordinary setter.
  The fast path still reads the bump length before each store.
  A handle on another message uses the ordinary setter.
  A cold `prefix_i32_list` calls `capnp_seg_live` before `capnp_place_list`.
  A composite list host returns `CAPNP_ERR_KIND` before any write.
  A message with 0 segments returns `CAPNP_ERR_BOUNDS` before a prefix store writes.
  A public segment view shorter than the field returns `CAPNP_ERR_BOUNDS` before a write.
  `capnp_arena_alloc_in` on segment 1 drops the prefix.
  `capnp_segment_view` on segment 1 does the same.
  Rewind drops the prefix when segment 1 is loose storage.
  A cursor from before that rewind uses the ordinary setter.
  The stored bytes are in that segment.
  The next store uses the ordinary setter.
- The call returns the default or `CAPNP_ERR_BOUNDS` for a field load or a field store.
  A pointer store or a copy through that handle does the same.
  The handle's segment is past the message's segment count.
  A handle into segment 2 no longer faults after its message is started again as a default builder.
- A field narrower than 64 bits stores the low bits of a quoted JSON integer.
  The decode reports a recoverable failure when those bits differ.
  An unquoted JSON number of at least 2^63 stores 127, 32767, or 2147483647.
  The field is Int8, Int16, or Int32.
  That number stores 255, 65535, or 4294967295 in a Uint8, Uint16, or Uint32 field. The decode reports a recoverable failure.
- A finished member after a struct list element writes 0 bytes. Junk after that member keeps the list.
- A finished member in a struct list element writes 0 bytes.
  Junk after that element keeps the message.
- A finished name in a union list element writes 0 bytes.
  The same name at the root keeps the message.
- A finished parenthesis row reads the next byte only after the length check.
  (tag = 1) and (fs = [(red,)], tag = 1) stay inside the text.
- A finished unresolved text name writes 0 bytes, unless the name starts with a minus sign.
  A number glued to a name writes 0 bytes.
  Junk after an unresolved name still reads the next field.
  An unfinished hex prefix writes 0 bytes.
  A parenthesized group that is the junk after a number writes 0 bytes.
  That happens when a separator follows the group.
  That separator is a comma, a close parenthesis, a close bracket, or the end of the input.
  Junk after that group still reads the next field.
  A ) inside a string or a comment stays in that group.
- A generated interface named `Rpc` keeps its own `rpc_server_t`, apart from the RPC server base.
- A generated server whose interface has a method named `rpc` keeps that method apart from the server base.
- A group shorthand that is not 1 value leaves the previous arm.
  Junk after a nested struct keeps the previous pointer.
  A bare number, `$4`, `@4`, or a finished double-quoted name still reads the next field.
  An apostrophe, an open quote, `{`, `}`, `;`, `\`, or a broken `0x` writes 0 bytes.
  A close parenthesis inside a string, then a group at depth 1, writes 0 bytes.
- A leading comma in a struct list element leaves the later number unset.
  (items = [(,1)], tag = 7) leaves v at 0.
- A leading dot in a positional slot still reads the next name.
  (.5 junk, tag = 4) keeps tag. (.5.foo, tag = 4) writes 0 bytes.
- A leading-dot float where a list is expected keeps the later field.
  (.foo) and (.5.foo) still write 0 bytes.
- A list written on a field of another kind leaves a later list in place.
- A member after a finished root is an empty struct.
  A parenthesized float miss keeps the inner struct.
  A finished member on a list writes 0 bytes.
  (-1(x)) on a list or a bool writes 0 bytes.
  A tuple in a group keeps the later field.
- A missed scalar leaves the previous union arm in place.
  A stored scalar sets the `discriminant` and keeps the other arm's bits.
- A named union set again inside 1 group keeps the later value.
  A later value of the parent group keeps the text pointer.
- A negative text integer that fits in Int64 stores 0 on an unsigned field.
- A nested union set inside one group value keeps only the active arm's pointer.
  A later key of the parent union keeps the text pointer.
- A number token followed by a member or a call writes 0 bytes.
  That includes a case where 1 space separates them.
  08(x), -foo(x), and +1(x) still print the message.
  A closed (+1(x)) or (08(x)) on an integer still attaches the struct.
- A numeric text token that misses its field still reads the later struct fields.
  It also reads the later list elements.
- A parenthesized .5.e2 is a parse error, and the message stays.
  .5.foo inside parentheses still writes 0 bytes.
- A parenthesized `-.foo` keeps the message, the same as `-.foo`.
- A parenthesized hex blob where a list or a group was expected keeps the message.
  A finished call in that list writes 0 bytes.
- A parenthesized unsigned text integer above 2^63 still reads the next field.
- A parenthesized unsigned value keeps the message when a call has junk or a second element.
  That member writes 0 bytes for a nested group, a list, a string, or a blob.
- A positional comma still reads a later named field.
  (g = (,,1, n = 8), tag = 4) stores n.
- A positional list inside a tuple stays in that tuple.
  (v = 1, [2]) keeps v, and a later list stays.
- A positional tuple on a group or a nested struct stores nothing.
  A member after the root parentheses writes the empty struct.
- A positional uppercase hex prefix writes 0 bytes.
  (0X10, tag = 4) leaves the later field unset.
- A rejected group value keeps the previous group.
  `(g = (n = 8), g = @4, tag = 4)` stores n = 8. `.foo` still writes 0 bytes.
- A repeated union group arm clears every nested arm.
  A later key of that union keeps the text pointer.
- A segment view stores the caller's address when the buffer length exceeds a default integer.
  The last legal first segment is 4294967288 bytes.
- A signed .5.e2 is a parse error, and the message stays.
  (-.5.e2) keeps the defaults, and (.5).e2 writes 0 bytes.
- A struct pointer stays set when its union group ends on an empty slot.
  (mid = (inner = (.5(x)))) keeps the outer struct.
  (v = (1+) junk) leaves the value unset.
- At 2^63 or above, that text integer stores 255, 65535, or 4294967295.
  The field is UInt8, UInt16, or UInt32.
  The decode reports a failure.
- A text or data store whose pointer slot is out of range returns before it allocates.
  An out-of-range decimal element leaves the segment length unchanged.
- A token the 1.4.0 lexer rejects writes 0 bytes on every field.
  +(1) and -(1) with a later token keep the message.
  A closed call or member writes 0 bytes.
  (true, false) on an enum keeps the message.
  A hex blob in a list of lists leaves the inner pointer null.
- A token the Cap'n Proto 1.4.0 lexer rejects writes 0 bytes.
  Bytes after the root value write 0 bytes in the other cases.
  Whitespace, a comment, or the next message does not.
  A hex integer followed by a dot writes 0 bytes.
- A wrapped empty slot is 1 positional item, so the next name is read.
  ((,), z = 1) stores z, and (,) alone still leaves the pointer unset.
- A wrapped named field keeps its value when a hole is followed by a list.
  ((v = 1,, [2])) stores v.
  The list stays inside that field.
- A wrong-type literal, a union arm, and a non-list element now follow Cap'n Proto 1.4.0.
- An empty segment table is allocated with a length that is not a compile-time constant.
  The allocation status stays checked when LFortran drops the check for a literal zero length.
- `dispatch` runs again on gfortran and LFortran for an extended RPC server when `dispatch_fp` is null.
- An extra parenthesis keeps the unsigned range error.
  ((foo)) prints the empty struct, and ((0X10), tag = 4) writes 0 bytes.
- An integer or float value stores 0 when an unquoted JSON exponent has no digits.
  The decode reports a recoverable failure.
- An interface gets its own name in that case.
  The client or server type would otherwise take a struct handle's name.
  Both names would sit in the same module.
- An object of 536870911 words that overflows the current segment is rejected.
  The landing pad would make that segment 536870912 words, past the 29-bit cap.
  The rejection happens before the segment is allocated.
- An uppercase hex prefix before a quote fails the blob parse.
  (grid = [(0X"ab")], tag = 7) writes 0 bytes.
- Assigning a message duplicates unpooled owned bytes, and a failed copy leaves the source block allocated.
  A failed assignment leaves the destination unchanged.
  Parent assignment copies those bytes because they live in an allocatable component.
  Assigning one view message to another copies it even when both came from one parent copy.
- Decimal text is converted with `strtod_l` or `strtof_l` in the C locale.
  An integer from -2^53 to 2^53 becomes a double directly.
- Junk after $4 or @4 keeps the later field.
  ($4 junk, tag = 4) stores tag.
- Junk after a finished plain group keeps the previous value.
  A union arm still clears.
- Junk after a list element zeros every union arm.
  A group init still keeps every arm except `discriminant` 0.
- Junk after a list leaves a list stored earlier in that slot.
  A deferred name in an unfinished list stays fatal.
- Junk after a list prints the message when an element name is finished.
  A parenthesized name writes 0 bytes only when that group is one external constant.
  (foo, 1) and (foo) junk keep the message.
  A finished unsigned literal attaches a 1 field struct.
  A backtick or a comment keeps a bracket inside it, and the next field stays.
  Junk after -(1) keeps a list stored earlier in that slot.
- Meson can configure capnp-fortran with LFortran through `scripts/meson-lfortran`.
- On the statistics and citation pages, the matching badge opens the project report in SciMap.
  The old link returned to the top of the page.
- One unnamed parenthesized element is that element.
  ((v = 1,,)) stores v, and (((,,))) still adopts the struct.
- Packed unpack reports an allocation failure when the expanded bytes exceed the growth buffer.
  The process keeps running.
  The growth buffer is obtained from the C allocator, which returns a null pointer on failure.
- Releasing an owned RPC membrane compiles under LFortran.
  The membrane is reached through `c_f_pointer` and deallocated from that pointer.
  An export is released only when `held_live` reports a live server.
- Reserving segment bytes keeps the arena word count in a 64-bit integer.
  A word count past the default integer range is no longer narrowed before the arena is allocated.
- The CMake and compiler-only builds link `app/cmdline.c` into `capnpc-fortran` and `capnpf`.
  Both tools read long arguments through that file.
- The CMake build passes `-ffree-line-length-none` only to gfortran.
  LFortran's CMake build passes `--separate-compilation`, `--cpp` and `--realloc-lhs-arrays`.
  LFortran writes the module files into `fortran_mods`, and CMake's module copy reads them there.
  The LFortran module-directory flag is set again after `project()`, which replaces it.
  `cmake --install` copies the LFortran tools and the module files.
  Ninja can configure LFortran because the Fortran preprocess rule is set.
- The inf word is read only after its 3 characters sit inside the text.
  `(i32 = - 1)` stays inside the text.
  `(f64 = -inf)` stays -inf.
  A signed name reads inf only after its 3 characters sit inside the text.
  The character after inf is read only after its index sits inside the text.
- The segment table and owned segment bytes are released when a message leaves scope.
  Assignment of a message copies that table and copies owned segment bytes.
- Trailing junk leaves that field at its default and still reads a later field.
  A nested struct that finished after a numeric miss stays attached.
- `capnp_list_get_texts` returns `CAPNP_ERR_ARG` when 1 element is longer than the destination.
  The text is inside the segment, and the destination is too short.
- `capnp_list_set_struct_i32` checks the list kind and the field offset when the length is 0.
  A bit list and a pointer list return `CAPNP_ERR_KIND`.
  A 1 byte element and an offset outside the data section return `CAPNP_ERR_BOUNDS`.
- `capnp_list_set_struct_i32` returns `CAPNP_ERR_ARG` for a message whose builder flag is false.
- `capnp_list_set_struct_i32` returns `CAPNP_ERR_BOUNDS` for an empty list at the 4 offsets from `huge/8 - 3` through `huge/8`.
  `(off + 4) * 8` overflows a signed int64 at those offsets, and the empty list is left unchanged.
- `capnp_list_set_text_decs` returns `CAPNP_ERR_ARG` for a message whose builder flag is false.
- `capnp_set_i32` returns `CAPNP_ERR_BOUNDS` at the 4 offsets from `huge/8 - 3` through `huge/8`.
  `(off + 4) * 8` overflows a signed int64 at those offsets, and the struct bytes stay unchanged.
- flang 20 calls an extended server's type-bound dispatch when `dispatch_fp` is null.
  flang 18.1.3 stops on a polymorphic procedure, so that build uses `rpc_server_bind`.

## [0.4.5] - 2026-12-19

### Added

- The manual uses Atkinson Hyperlegible Next.
  Choose **One sentence per line** in the footer to change the reading layout.
  The control remembers your choice across pages.

### Fixed

- Keep packed runs inside each framing region so that messages with empty trailing segments
  round-trip.
  Reject runs that cross the segment table and validate far pointer tags during canonical checks.
  Text and JSON conversion read a Boolean list from wider data.
  The read matches the element reader.
  Decimal overflow follows the platform conversion routine.
  The offline generator writes its report to standard output and keeps diagnostics on standard
  error.
  The C interface checks buffer sizes and null pointers before copying data.
  Socket reads, writes and polls retry interrupted calls.
  The release tools keep `capnpf --version` in step with the fpm package.
- Pointer reads, totalSize, and copy keep the full 1.4.0 failure sentence.
  The caller's why receives that sentence from the public entry.
  A quiet copy allocates no sentence on the message.
  A failed sentence allocation returns the allocation error.
  The builder returns that error when its first segment table fails.
  Growing the segment table returns the same error on the next allocation.
  A copy reports that allocation error when its capability table fails.
  Failed allocation of an empty byte table returns the allocation error.
  A failed empty view table returns that same error.
  A text read returns that error when its empty string allocation fails.
  test/alloc_status.f90 keeps one row for each of those returns.

## [0.4.4] - 2026-12-16

### Added

- A slice copy checks kind, bounds, and the caller array once.
  A whole-list copy checks kind and the caller length.
  A passing check calls the slice copy.
  That call checks kind and the caller array again.
  That call also checks the bounds.
  capnp_list_get_items_<T> copies a whole list into the caller array.
  capnp_list_set_items_<T> writes a whole list from the caller array.
  capnp_list_get_slice_<T> copies a slice into the caller array.
  capnp_list_set_slice_<T> writes a slice from the caller array.
  The slice is an offset plus a count.
  T is i8, i16, i32, i64, f32, f64, or bool.
  A null or zero-length list with an empty copy returns CAPNP_OK.
  set_all checks the caller length.
  A mismatched length returns before the slice copy.
  A length of zero returns before the slice copy.
  A positive length calls the slice copy.
  U is i8, i16, i32, i64, or bool.

### Developer

- The compiler-only test build includes the depth suite.
  Its module check fails when a compiled file uses a module a later file defines.
  The check also fails when no file defines that module.
  The deep-walk helpers that carried a `noinline` attribute are submodule procedures.
  So the sources compile with gfortran 12 on the big-endian job.
- The deep-walk heap check counts requested bytes allocated minus requested bytes freed during the
  call.
  The difference is the total requested size of the blocks the call still holds.
  The walk-heap test program owns that counter.
- The manual includes a citation card from the release metadata.
  It also includes a BibTeX download.
  It links to the public release counts.

### Changed

- The `capnp_total_size` walk continues in place for a struct with one nonzero pointer.
  It also continues in place for a list with one pointer slot, near or far.
  A second nonzero pointer in a struct, or a second slot in a list, pushes a resume frame.
  That frame stays while a later slot of the same struct or list is still pending.
  The frame stack grows without bound when the walk enters the cycle while such a slot is pending.
  That holds on a reader with depth `huge(0)` and `budget=.false.`.
  A cycle entered only by the in-place step, or only as each last slot, loops without growing memory.
  A pending slot also grows the frame stack on a builder with the default budget.
  A builder skips the traversal charge.
  A reader of untrusted data should keep the default budget or a finite depth.
- Under `__OPTIMIZE__`, contiguous little-endian `cp_get_i64` has a path.
  That path passes the eight bytes to an explicit-shape helper that transfers them.
  Any other `cp_get_i64` walks the bytes in source order.
  Under `__OPTIMIZE__`, `cp_get_f64` has a contiguous little-endian path.
  That branch reads the bytes through the same helper.
  Under `__OPTIMIZE__`, any other `cp_get_f64` assembles an integer.
  That branch transfers the integer.
  Without `__OPTIMIZE__`, `cp_get_f64` calls `cp_get_i64`.
  Under `__OPTIMIZE__`, `cp_put_i64` has a contiguous little-endian path.
  That branch uses transfer and assigns the resulting bytes to the buffer.
  Wall time depends on the host.
  The table is big_build `cp_put_i64` on gfortran 13.3.
  Each tip cost is lower.
  The unit is the `Ir` count from `callgrind_annotate`.

      -O0 301001505 269001345
      -O1 119000595 67000335
      -O2 108000540 8000040
      -O3 54000270 8000040


## [0.4.3] - 2026-12-13

### Fixed

- A builder upgrade of a near struct pointer no longer indexes segment 0.
- Builder and reader total size and deep copy follow Cap'n Proto 1.4.0 nesting.
  The library default nesting limit is 64.
  A reader applies its configured depth_limit: a limit of 1024 still rejects a deeper chain.
  And a limit of the maximum integer sizes and copies a chain of 5000 links.
  Builder total size and copy walk the whole tree, matching a 1.4.0 builder, which has no nesting
  limit.
  Pointer zeroing stops after 64 levels.
  1.4.0 zeroObject has no nesting counter.
  1024 is only the suggested first-segment size.
  There is no library cap at 1024 or 4096.
  Cap'n Proto 1.4.0 sets the command-line nesting limit to the maximum integer.
  And that recursive copy then faults the stack on a self-pointer.
  capnpf stops that walk at 4096 so a cycle exits 1.
  A struct or list already in hand is counted and copied when its remaining nesting limit is zero.
  Total size skips a null pointer before the nesting check.
  A pointer list of nulls is counted at a limit of one.
  A composite list whose only pointer is null is counted at that limit.
  With no level left, total size reports a capability child and an out-of-bounds far child as
  nesting errors.
  With a level left, that far child is a bounds error.
  An untyped field read follows the far pad first.
  At a limit of one, an out-of-bounds far is CAPNP_ERR_BOUNDS (1).
  An unknown segment and a zero-length segment are CAPNP_ERR_SEGMENT (9).
  A double-far pad of another pointer kind is CAPNP_ERR_KIND (2).
  A capability reached through a far pad is returned.
  A struct or list field read nests before that follow.
  With no level left, an out-of-bounds far is CAPNP_ERR_DEPTH (3).
  An unknown segment is CAPNP_ERR_DEPTH (3).
  A zero-length segment is CAPNP_ERR_DEPTH (3).
  A double-far pad of another pointer kind is CAPNP_ERR_DEPTH (3).
  A level remains, and the traversal budget covers the landing pad.
  An out-of-bounds far is CAPNP_ERR_BOUNDS (1).
  An unknown segment and a zero-length segment are CAPNP_ERR_SEGMENT (9).
  A double-far pad of another pointer kind is CAPNP_ERR_KIND (2).
  The 1.4.0 sentence says the second word of a double-far pad must be a far pointer.
  totalSize nests before it inspects the pointer kind.
  So an unknown child at a limit of one is the short nesting sentence.
  When a level remains, a near void list adds no words to totalSize and charges zero words.
  A single-far void list adds no words and charges the one-word landing pad.
  A double-far void list adds no words and charges the two-word landing pad.
  The returned count is zero, so those pad words stay spent.
  pad-facts checks that kind error and this far void-list charge.
  A root struct read nests before it follows a far pad.
  A far capability at a limit of zero is a nesting error at a two-word budget.
  It is also a nesting error at a three-word budget.
  The root read follows a far or double-far pad first.
  It then checks nesting only for a struct or a list.
  A capability root is accepted at a limit of zero.
  That includes a root behind a double-far pad.
  An out-of-bounds root pad is a bounds error at that limit.
  Copy follows a far or double-far landing pad before the nesting check.
  So an unknown segment or a pad past the segment is reported even when no level remains.
  And then checks nesting only for a struct or list.
  A capability pointer, including one reached through a double-far pad, is copied with no nesting
  check.
  Reading a struct or list pointer at a limit of zero is rejected.
  capnp_root_why stores the 1.4.0 text of a failed root read, including a message with no segments.
  capnp_root returns the error code.
  An untyped read reports far pointer not followed?.
  The landing pad of that far pointer is another far pointer.
  totalSize and copy report Unexpected FAR pointer.
  Struct and list total size gives the counted words back to the traversal budget.
  Passing budget=.false.
  leaves that counter unchanged.
  Deep total size and copy keep 1024 resume frames on a fixed stack.
  After the recursive walk has already covered 1024 levels.
  That 1024-frame array is a local of the call.
  So two threads can copy one message at the same time and each result matches a serial copy.
  A nest that needs more frames uses the heap.
  It releases that buffer before the call returns.
  The release happens on success and on an error.
  capnp_get_text and capnp_get_data read a byte blob with no nesting check, matching readTextPointer
  and readDataPointer.
  So a struct held at nesting limit 1 still returns its text and its data.
  Root target size leaves that budget spent.
  capnp_copy_root writes the copied pointer into the destination root word.
  capnp_message_init_builder accepts a first segment of 536870911 words and rejects 536870912.
  capnp_arena_alloc accepts an object of 536870912 words.
  An inline-composite list whose elements overrun its word count reports total size.
  The report uses the actualSize check.
  The sentence says the struct list's elements overran size.
  The bounds paragraph follows that sentence.
  A list read reports upgradeBound<uint64_t>(size) * wordsPerElement.
  A root list read reports the same product.
  The sentence says the INLINE_COMPOSITE list's elements overrun its word count.
  Copy reports wordsPerElement * upgradeBound<uint64_t>(elementCount) and that same sentence.
  A non-struct inline-composite tag reports total size with the sentence that a non-STRUCT inline
  composite is unhandled.
  A list read or a copy reports that INLINE_COMPOSITE lists of non-STRUCT type are not supported.
- Copying a list of bits clears the unused bits of the last byte.
  The bits inside the element count are kept.
  And the rest of that byte is zero, matching Cap'n Proto 1.4.0.


## [0.4.2] - 2026-12-09

### Fixed

- Synchronized `capnpf --version` output in `app/capnpf.f90` with `fpm.toml` package version.

## [0.4.1] - 2026-12-08

### Added

- A membrane policy can redirect an inbound or outbound call to another
  capability. Result capabilities of that call follow capnp 1.4.0
  `MembraneHook` (`membrane.h` lines 69-71).
- JSON encode and decode (`capnp_json`) with the `capnp/compat/json.h`
  defaults and annotations (`$Json.name`, `$Json.flatten`,
  `$Json.discriminator`, `$Json.base64`, and `$Json.hex`).
- Methods with an implicit type parameter gain kind-specific accessors.
  The kinds are struct, text, data, list and interface.
  They also gain a client request helper.
  The helpers cover that method's parameter structs and result structs.
  Untyped pointer accessors stay as they are.
  A union arm keeps the which() check.
- Text-format encode and decode (`capnp_text`), matching `capnp decode` /
  `capnp encode` for structs, lists, unions, groups, enums, and Data.
- `capnp_dyn_has` reports field presence.
  The default mode is `CAPNP_HAS_NON_NULL` and follows C++: void, bool, numeric.
  And enum fields are present, and a selected group is present.
  `CAPNP_HAS_NON_DEFAULT` reports a data field whose encoded bits are non-zero.
  Pointer fields use the null word in both modes.
  An inactive union arm is absent.
- `capnpf` is a command-line encode, decode, convert and eval tool.
  It supports `binary`, `packed`, `flat`, `flat-packed` and `canonical`.
  It also supports `text` and `json`.
  Deep `eval` paths and binary `eval` outputs are included.
- `rpc_call_export_cap` passes a capability this vat hosts in an outgoing call.
  The capability sits in the call parameters.
  A client can hand a server a callback object, such as a subscriber's sink.
  The client then receives those calls while it pumps the connection.
  `rpc_ctx_keep_param_cap` lets a dispatch keep a capability from its parameters.
  The reference the call held moves to an import.
  The callee releases that import with `rpc_release_send`.

### Developer

- A capnp 1.3.0 pre-release is older than 1.3.0 in the regression gate.
  Any -rc, -dev, or other suffix marks that pre-release.
- A missing capnp tool fails these tests when CI is set and skips when CI is unset.
  The include directory is CAPNP_PREFIX/include when CAPNP_PREFIX is non-empty.
  That choice also requires the directory to exist.
  Otherwise it is the parent of the capnp bin directory after a readlink loop and cd -P.
  Shell expansions in that lookup are quoted.
- Add towncrier news fragments, cocogitto release config, release workflows, labels and issue and PR templates.
- Codec schema checks compare a fresh `capnp compile` with the checked-in request by decoded
  content.
  So capnp 1.0.1 and 1.4.0 both match.
  A list assigned to a group is skipped when capnp is older than 1.3.0, because that compiler
  aborts.
- Codegen parity skips a missing C++ compiler, pkg-config, or python3 only when `CI` is unset.
  When `CI` is set, a missing one fails the run.
- Float parsing tests give the strtod buffer dummy the target attribute.
  A bind(c) character dummy without that attribute lets points-to analysis fold c_associated.
  The two-argument form folds to false at -O1 and above.
  It happens when the end pointer addresses the buffer.
- Float scanning drops a repeated index test. The surrounding length check already keeps the next character inside the token.
- Migrated Sphinx documentation to Org-mode only and updated GitHub Actions artifact pins.
- Share the codegen handle lookup, assert the method-first box name, and rewrap the implicit-parameter paragraph.
- The `test` CI job installs valgrind and `libc6-dbg`, so the `test_gate2`
  leak check runs rather than skipping.
- The bare-compiler test build stops before compiling in one case.
  `test/tester.f90` uses a test module outside its source list.
  That list now includes the callback and membrane suites.
- The canonical-release and unloaded guard tests add `--coverage` when they link an instrumented
  `libcapnp.a`.
  So the coverage job builds them.
- The codegen round-trip drivers add `--coverage` when they link an instrumented `libcapnp.a`, so the coverage job builds them.
- When `CI` is set, a missing `capnp` binary or a missing dev schema fails the test run. When `CI` is unset, that gap skips.
- `test_gate2` prints skipped cases and exits 0, so `fpm test` no longer fails on a missing tool.
  A case skips only when a probe finds a tool or prerequisite missing.
  Any command the case runs that fails exits 1.

### Changed

- A JSON `\u` escape is stored as one WTF-8 sequence per UTF-16 code unit,
  matching capnp 1.4.0. A high surrogate followed by a low surrogate is no
  longer folded into a single UTF-8 scalar.

### Fixed

- A redirect chain walks at most eight hops and forwards the last redirect.
  And a client deny copies `reject_reason` from `rpc_membrane_reason_policy_t`.
  ([#75](https://github.com/HaoZeke/capnp-fortran/issues/75)).
- A `Resolve` for a promise import adopts a hosted cap, another promise, a
  local cap, or an exception. A reflected resolution after a call on the
  promise issues an embargo id. An unknown promise id is ignored.
  `CapDescriptor.none` and a `Resolve` for a settled import abort.
- A builder get of a struct now widens an older object to the schema size.
  A builder get of a struct list does the same.
  It moves the pointer words onto the same children.
  It clears only the old body.
- A call whose results cap table fails to flush is answered with an exception Return.
  The flush drops the exports it added and frees the owned servers those exports introduced.
  And it frees owned servers that stayed unexported.
  An export from before the flush keeps its refcount.
- A capability whose interface extends a field's interface can be stored in that field.
  That matches Cap'n Proto C++ 1.4.0.
  The generated client type of an interface with superclasses extends the client type of its first
  superclass.
  And interface field setters take `class(<iface>_client_t)`.
  `capnp_dyn_setp` checks a capability value that carries an interface id in `schema_id`.
  An interface that extends the field's interface is stored.
  An unrelated interface is rejected with `CAPNP_ERR_KIND`.
  C++ rejects that case the same way.
  A value without an interface id is stored as before.
- A generated group `_select` zeroes every data slot and pointer slot of the group.
  Nested groups and inner union discriminants are included.
  The clear runs after the discriminant is set.
  That matches the Cap'n Proto C++ 1.4.0 `init<Group>` accessor.
  Bytes from the previous union member no longer show through the group.
- A membrane named by the hop-cap redirect is asked before the call
  proceeds. A repeated policy fails the call.
- A method parameter Box(T) keeps its own instantiation when Box(AnyPointer) is also used, so its kind accessors remain.
- A plain Box(AnyPointer) keeps the name box_any in either declaration order.
  A method parameter Box(T) takes the next instantiation name.
- A pointer default on a generic struct keeps the blob of the instantiation that owns it.
  This holds when a plain Box(AnyPointer) and a method parameter Box(T) share a spelling.
- A received Join is answered with Unimplemented.
  An obsolete save, an obsolete delete, or another unknown message gets the same answer.
  That matches Cap'n Proto 1.4.0.
  The reply walks the message the way totalSize does and charges the read limit.
  A walk that returns adds that word count back.
  And words the walk charged beyond that count stay spent.
  The reply then copies the message with an empty cap table.
  If either step fails, the vat sends Abort with type failed and that step's reason.
  The vat then stops the connection.
- A rejected dynamic write to a union member now makes that member the active arm.
  An out-of-range integer is one such write.
  A value of the wrong type is another.
  That matches Cap'n Proto C++ 1.4.0.
  The rejected value is never stored, and the previous arm's data is left as it was.
- A revoked membrane still forwards a call when the policy returns a redirect capability, matching
  Cap'n Proto 1.4.0.
  A pass-through call fails with the revoke reason.
- A senderLoopback aimed at a capability this vat hosts aborts, because that object points at this
  vat.
  An unknown export id aborts with the export-id reason.
  A receiverLoopback aborts unless its embargo id is one this vat issued.
  A provide disembargo is honoured only from the connection that arranged it.
  A question id already in use aborts and keeps the earlier export.
  Question ids past the 64 slot table are answered, and capabilities they published stay callable
  until Finish.
  A second Return aborts and keeps the first result.
  Releasing an unknown export, or more references than it holds, aborts and leaves the count
  unchanged.
- A stream window counts message bodies and, on a socket, follows the send buffer.
  The window allows 1 message of slack.
- A successful dynamic write of a union member writes only the discriminant and the new value.
  A successful init of a union member does the same.
  That matches Cap'n Proto C++ 1.4.0.
  The data and pointer slots of the previous arm keep their bits.
  `capnp_dyn_select` still zeroes the previous arm when it switches.
- A superclass client conversion takes a numeric suffix when its name matches another symbol in the
  module.
  Other generated names do the same.
- An incoming message already complete in the 8192-word read buffer is read once.
  That read happens before the traversal walk.
  That matches Cap'n Proto 1.4.0.
  Each read fills until the current estimate is in hand, accepts up to the remaining buffer space.
  And stops at the frame end so later bytes stay in the socket.
  Call and Return put that root read back.
  When an incomplete frame's estimate exceeds 4096 words, the remainder is read into its own buffer.
  That read skips the root read.
  Boundary-count lists under the limit then echo.
  The abort stops for those lists.
  A Call's content is charged once per target object.
  The charge applies to a pointer, list, bulk, or copy accessor.
  `capnp_total_size` counts real object words.
  Zero-size list elements stay at zero words.
  That matches Cap'n Proto 1.4.0 `targetSize`.
  A failed traversal charge leaves a null list of length zero.
  It answers the call with the exception Return.
  A handler that skips params leaves the list budget unspent.
- An interface client with several superclasses converts to each further
  superclass client through `<iface>_as_<Super>(client)`. The result shares
  the capability handle, so that superclass's methods can be called. The
  client type still extends the first superclass.
- An introduction dial with no hook is refused. The hook is what allows a host.
- An unquoted JSON integer is rounded through a double, matching
  capnp 1.4.0. `9007199254740993` becomes `9007199254740992`.
  `{"big":9223372036854775807}` and `{"ubig":18446744073709551615}`
  are rejected. Quoted forms of those values stay exact.
  An out-of-range unquoted token stores the same recovered integer
  capnp 1.4.0 prints, and the decode fails. capnp 1.4.0 reports
  `Value out-of-range`. This decoder reports `json decode failed`.
- Answer-slot checks read a `Return.takeFromOtherQuestion` slot only after it is associated.
  Float scanning and general formatting read a character only while its index lies inside the
  string.
- Dynamic readers and generated code reject malformed messages before they read past a segment.
  List counts stay within the segment and traversal limit, matching Cap'n Proto C++ 1.4.0.
  Unknown list element types, invalid handles, and integers outside a field range report an error.
  Null struct pointers read as defaults, integer writes to float fields succeed.
  And clearing a group also clears the unions nested inside it.
- Float32 text matches capnp 1.4.0 on glibc.
  Subnormals are printed with eight digits.
  An integer token `-0` decodes as +0.
  A decimal literal is parsed as a double and then cast to float32.
  An integer token is converted to float32 in one rounding.
- Generated `has` for a union pointer arm returns false when `which()` names another arm.
  A pointer inside a group arm is absent when that arm is inactive.
  That includes a pointer of a union nested in the group.
- Generated `has` tests the pointer word. A non-null out-of-bounds or
  over-deep target stays present, and the following get reports the error.
- Generated getters for a union arm return `CAPNP_ERR_KIND` when `which()`
  names another arm. The check runs before the slot is read, for numeric,
  enum, and pointer arms. A scalar union getter takes an optional `err`.
  A field inside a group arm uses that arm's check. A union nested in the
  group keeps its own check as well.
- JSON union keys are applied in document order.
  An unknown discriminator leaves every arm unset, but a plain member key in the same object still
  does.
  A repeated known tag is rejected, and a void value accepts any payload.
  A flattened struct is reused for later keys in the same object.
  And a nested flattened union keeps the tag it already saw.
- Non-blocking connect flags are read from the host C library.
- Overwriting a pointer with a child of the object it points to keeps the
  child's data. The old object is cleared around the replacement.
- Pixi sets `CAPNP_FORTRAN_ROOT` to the repo root for the test task.
  The dev-schema probe reads that variable and, with it unset, uses `test/dev_schemas.sh` from the
  working directory.
- Reader pointer lookups store one cached copy of each defaulted field on the schema.
  `capnp_dyn_getp`, `capnp_dyn_get_any_struct`, and `capnp_dyn_get_any_list` take the schema as
  inout because of that cache.
  A routine that only holds the schema as in fails to compile against them.
- Resolving a promise releases that promise import once the Resolve is applied.
  And dropping the client releases the replacement import.
- Schema probes read `CAPNP_PREFIX` first.
  With that unset, they resolve the capnp binary through symlinks.
  All three dev schemas must be present, so a partial install fails the probe.
- Sockets that `px_tcp_connect_host` and `px_tcp_accept` open have `TCP_NODELAY` set.
  Without it, Nagle's algorithm held each small RPC message for about 40 milliseconds.
  The peer's delayed acknowledgement did the same.
  A call answered by a C++ server took 82 milliseconds on loopback.
  That call now takes 0.9 milliseconds.
- Stream readers free the target message before reading.
  So a failed read leaves an empty message and no stale root from an earlier read.
- Stream readers take a reader options value.
  That value holds the traversal budget and the nesting limit.
  Builder messages take a builder options value.
  That value holds the first segment size and the allocation strategy.
  The defaults stay 8 Mi words, nesting 64, a 1024-word first segment, and doubling of later
  segments.
  A first segment above the segment cap is rejected, later segments stop at that cap.
  And packed input is not expanded past the traversal budget.
- Text and JSON strings, and hex or base64 data, are copied into one buffer.
  A buffer that fails to grow reports an allocation error.
- The adder schema fixture and its generated module match `schema/adder.capnp`.
- The kindset codegen golden includes input_stanza_payload_has, matching capnpc-fortran.
- `capnp_dyn_get_text` and `capnp_dyn_get_data` on a builder copy a schema default into a null
  field.
  The default is a non-empty Text or Data value.
  That matches Cap'n Proto C++ 1.4.0.
  A reader returns that default and writes nothing.
- `capnp_dyn_init_list` on a Text or Data field allocates a zeroed blob of `n` bytes.
  It returns that blob as a byte list.
  That matches Cap'n Proto C++ 1.4.0 `init(field, size)`.
  A Text blob has one more byte for its trailing NUL.
- `capnp_dyn_init_struct` and `capnp_dyn_init_list` select a union member first.
  The type, size, element schema and allocation checks come after that.
  That matches Cap'n Proto C++ 1.4.0 `init`.
  A failed init therefore makes that member the active arm while storing nothing.
- `capnp_dyn_init_struct` initializes group and AnyPointer fields as Cap'n Proto C++ 1.4.0 `init`
  does.
  A group becomes the active arm, its discriminant-0 arm and non-union members are zeroed.
  And the struct handle is returned.
  An AnyPointer field is cleared and the returned handle is null.
  On a reader, a frozen view or a list handle, `capnp_dyn_init_struct` and `capnp_dyn_init_list`
  write nothing and return an error.
  A failed `capnp_dyn_init_struct` returns a null handle.
- `capnp_dyn_load` frees the partly built schema when a load fails.
  So a failed load leaves no segments or nodes behind.
- `capnp_dyn_load` returns `CAPNP_ERR_ARG` when one of these nodes fails a `SchemaLoader` check.
  The nodes are a const, an annotation, a group, or an interface method.
  A generic flag or a brand binding is included.
  The check is the Cap'n Proto C++ 1.4.0 check for a node kind this library reads.
- `capnp_dyn_load` returns `CAPNP_ERR_ARG` for a struct field offset outside its section.
  A union discriminant outside its section returns the same code.
  The section is the data section or the pointer section.
  That matches Cap'n Proto C++ 1.4.0 `SchemaLoader`.
- `capnp_dyn_load` returns `CAPNP_ERR_ARG` when a struct field, enumerant, or method codeOrder is
  outside that member list.
- `capnp_dyn_load` returns `CAPNP_ERR_ARG` when field, enumerant, or method names repeat.
  The same code is returned when code orders differ from the required sequence.
  Explicit ordinals get the same check.
  The sequence is the one Cap'n Proto C++ 1.4.0 `SchemaLoader` requires.
  Names match when their lengths and bytes match.
- `capnp_dyn_set_capability` takes an optional interface id.
  A non-zero id is stored when that interface extends the field, as Cap'n Proto C++ 1.4.0
  `DynamicStruct::Builder::set` does.
  A mismatch returns `CAPNP_ERR_KIND` and leaves the capability unset.
  An absent or zero id is stored with no interface check.
- `capnp_dyn_set_data` stores the bytes in an AnyPointer field, as Cap'n Proto
  C++ 1.4.0 does.
- `capnp_dyn_set_f64` now writes integer fields.
  The conversion matches Cap'n Proto C++ 1.4.0.
  The value must be a whole number within the field's range.
  So 2.0 stores 2.
  1.5, NaN and infinities return `CAPNP_ERR_ARG`.
  Enum and Bool fields still return `CAPNP_ERR_KIND`, as in C++.
- `capnp_dyn_set_text` accepts the same fields as Cap'n Proto C++ 1.4.0.
  An Enum field takes the enumerant with that exact name.
  An unknown enumerant returns `CAPNP_ERR_ARG`.
  A Data field stores the text bytes and omits the trailing NUL.
  An AnyPointer field stores the text.
  `capnp_dyn_setp` stores a struct, list or capability in any AnyPointer field, whatever its
  declared constraint.
- `capnp_dyn_setp` accepts a group field, as Cap'n Proto C++ 1.4.0 `DynamicStruct::Builder::set`
  does.
  The group becomes the active arm and is cleared.
  The active union member of the value is then copied into it.
  Each other member that has a value is copied into it too.
  A null active Text, Data, List or struct member is written as its default, as C++ writes it.
  Pointers are deep copies, also within one message.
  A value of another struct type clears the group and returns `CAPNP_ERR_KIND`.
- `capnp_dyn_setp` copies a struct, text, data, or list that already lives in the destination
  message.
  That matches Cap'n Proto C++ 1.4.0 `DynamicStruct::Builder::set`.
  A later write through the source leaves the stored value unchanged.
- `capnp_dyn_setp` rejects a capability whose interface walk passes 64
  visits, as Cap'n Proto C++ 1.4.0 `InterfaceSchema::extends` does. The
  counter increments before the identity check.
- `capnp_dyn_setp` stores a struct from an older or newer version of the schema.
  It also stores a list of such structs.
  That matches Cap'n Proto C++ 1.4.0.
  It checks the type by id.
  `capnp_dyn_getp` stamps a struct with its id.
  It stamps a struct list with its element id.
  A value of another struct type with the same layout is rejected with `CAPNP_ERR_KIND`.
  C++ rejects that value the same way.
  A handle without an id is checked by layout as before.
- `capnpc-fortran` emits a Void constant as an integer parameter equal to 0.
- `capnpc-fortran` frees the command argument, request buffer, file name.
  And message on success and on every error exit, so a leak checker sees a clean run.
- `capnpc-fortran` maps a schema under a `capnp/` directory to a library module in one case.
  The file id must match a schema bundled with Cap'n Proto.
  A user schema at such a path gets its own module.
  A generated shim keeps the name of a library module free.
- `capnpc-fortran` output now matches Cap'n Proto C++ 1.4.0 for the schema features it used to
  mishandle.
  Minimum signed integers and text constants with control characters keep their values.
  And list defaults are copied into the builder and read through the field getter.
  Generic instantiations keep every binding.
  Schemas with the same basename in different directories get separate modules.
  Servers receive the call context.
  Servers dispatch inherited interface ids.
  Annotations, `Data` annotations and typed `AnyPointer` fields are emitted.
  Schemas that import each other compile when both declare interfaces or `AnyPointer` fields.
  `any_struct_t`, `any_list_t` and `capability_client_t` now come from `capnp_any`.
  They come from that module under private aliases.
  Same-named annotations from different files get distinct parameters.
  Long text literals wrap.
  A generic interface may extend a plain one.
  Imported names that the importing module declares itself are renamed on use.
  Annotation constants stay clear of every other name of the module.
  Overridden methods get distinct bindings.
  Generated lines wrap at 132 columns.
  Stream procedure names fit 63 characters.
  Renamed imports are renamed at every use.
  Helper procedure names stay clear of annotation constants.
  Diamond import graphs generate in linear time.
  Generic arguments that are themselves instantiations stay distinct.
  That includes two imported types of the same name.
  The `rpc_capnp` symbols, names an importer re-exports and private helpers no longer meet the names
  of imported schemas.
  A schema in a directory gets a module named from its path.
  A run on one file and a run on all of them agree.
  A module of the plain basename re-exports it while that name is free.
  Schemas that compile one file at a time still do.
  Names for generic interface instances carry the module name.
  Names for annotation constants carry the module name.
  A module imported only for them is read with `use ..., only:`.
  Two files therefore declare or import one name at most once.
  Annotation value constants carry the module tag, the `rpc_capnp` symbols are private aliases.
  A generated procedure that shares a name with a constant of the module is renamed.
  That procedure then stays clear of every imported name.
  Generic instantiations keep the names they had, such as `box_box_t`.
  And only an instantiation that would repeat a taken name is spelled out in full.
- `capnpc-fortran` writes the most negative integer of each kind as a literal the compiler accepts.
  The literals cover file ids, constants and float bit patterns in annotations.
- `capnpf --version` prints the package version.
- `capnpf decode`, `convert`, and `encode` exit 1 when a write to stdout fails.
  The help and version options, and text eval, exit 0 in that case.
  JSON, binary, and packed eval exit 1.
  A write interrupted by a signal is retried.
- `capnpf` compiles a wrapper for the requested type when `schema-request` is absent.
  So an unused broken declaration no longer rejects that type.
- `capnpf` keeps flat input sizes and offsets in 64-bit integers.
  Input above 2 GiB fits in a 64-bit integer.
- `capnpf` quotes the standard include path, resolves `capnp` symlinks with `readlink` and `cd -P`.
  And falls back to that path when `CAPNP_PREFIX/include` is missing.
- `fpm test` skips live schema comparisons when the installed `capnp` has no standard schemas.
- `rpc_ctx_export_cap` accepts `owned=.true.` for a server this vat allocated.
  The export table frees that server when its refcount reaches zero.
  `rpc_conn_close` drops every export without a peer Release.
  A server is not freed while its `dispatch` is running; the free runs once after that call returns.
- `sendResultsTo` yourself runs the call and returns `resultsSentElsewhere`,
  and a later `takeFromOtherQuestion` returns those held results. A take
  from any other answer aborts. A third party tail call aborts the connection.


## [0.4.0] - 2026-11-21

### Added

- `capnp_is_canonical` reports whether a message is already in canonical form.
- `capnp_unpack_finish` rejects a packed stream that ended inside a tag, a word,
  or a run.
- `capnp_unpack` takes an optional `max_words` bound.
- `capnp_read_message`, `capnp_read_message_packed`, `capnp_read_message_unit`,
  and `capnp_read_message_packed_unit` take optional `traversal_words` and
  `depth_limit` arguments.
- `rpc_recv_message` takes an optional `traversal_words` argument.

### Fixed

- Reader framing now matches Cap'n Proto C++ edge cases more closely.
  Traversal accounting, pointer resolution and canonical form do the same.
  Packed boundaries and list-depth checks do the same.
  This includes empty flat arrays and empty stream files.
  It includes large flat segment tables and 511-segment stream limits.
  It includes far-pointer landing pads and malformed capability pointers.
  It includes zero-size lists.
- A list longer than `2^29-1` elements is rejected, and a composite list
  count is read as unsigned.
- Replacing or copying pointers now clears prior storage safely, including
  cross-message copy failures and cyclic far-pointer chains.
- RPC framing applies `AsyncMessageReader` segment limits before allocation.
  It applies traversal limits before allocation.
  A negative traversal limit is rejected.
  Invalid frames stay unread.
  POSIX reads retry after `EINTR`.
- The emitter's identifier hash uses a path free of signed 64-bit overflow.
  UBSan aborts on that overflow for long schema names.
  It computes the same two's-complement value from 32-bit halves, so generated names stay the same.
- `capnpc-fortran` frees its request buffer and file name before exit, so
  LeakSanitizer builds of the plugin run clean.
- Zero-copy Text and Data views associate through the segment byte pointer.
  The Fortran pointer target stays valid across compilers.
- RPC capability-table lengths convert explicitly to the loop-index kind, and
  dead temporaries no longer obscure the handoff path.
- Missing optional c-capnproto/cmocka golden dependencies leave in place the independent live
  capnp-C++ RPC interop target.
- The golden-master C harness is clean under strict compiler warnings.

### Changed

- Release validation checks that the fpm, Meson, CMake, citation, and Sphinx
  versions match the release tag before publication.

## [0.3.1] - 2026-08-15

### Fixed

- The meson install is complete enough to use.
  It shipped a static library and a `.pc` file.
  It shipped nothing else.
  There were no `.mod` files.
  A consumer had no way to `use capnp`.
  There was no `capnpc-fortran`.
  The build was written for the subproject case.
  Meson tracks the module directory itself there.
  The gap stays hidden.
  Now a shared library by default, the modules installed to `include/capnp-fortran`, and the schema
  plugin installed beside them.
  Found while packaging for conda-forge.

## [0.3.0] - 2026-08-15

The release to depend on.
0.2.1 through 0.2.4 were four patch tags cut in one afternoon.
WrapDB's matrix found real portability bugs that afternoon.
One of them, 0.2.3, describes itself as 0.2.2.
This supersedes the lot; their fixes are all in here.

- 0.2.1: sphinx release string lockstep.
- 0.2.2 pins the `cmocka` lookup to pkg-config.
  An optional test dependency then stops short of the CMake lookup.
  A build run with `--fatal-meson-warnings` stays clear of that failure.
- 0.2.3 clears RPC slots field by field.
  Flang rejects an empty structure constructor in that case.
  The derived-type component stays without a default initialiser.
- 0.2.4: version strings, which 0.2.3 left behind.

## [0.2.4] - 2026-08-15

### Fixed

- Version strings across the build files, which v0.2.3 left at 0.2.2.
  That tag carries the flang fix below and describes itself as the
  release before it; use this one.

## [0.2.3] - 2026-08-15

### Fixed

- The RPC question and answer slots are cleared field by field rather than by an empty structure
  constructor.
  Compilers disagree on default initialisation of a derived-type component.
  Flang rejects `rpc_question_slot_t()` when `retmsg` has no value.
  Gfortran accepts that constructor.
  Found by WrapDB's MSYS2 CLANG64 and CLANGARM64 runners, which have no gfortran and build with
  flang.

## [0.2.2] - 2026-08-15

### Fixed

- The optional `cmocka` lookup is pinned to pkg-config.
  Left to try every method it reaches the CMake one.
  That warns about the toolchain state wherever CMake finds no compiler probe.
  And a consumer building with `--fatal-meson-warnings` then fails on a dependency this project
  omits.
  Found by WrapDB's CI on Alpine, MSYS2 and MSVC.

## [0.2.1] - 2026-08-15

### Fixed

- The Sphinx release string is back in lockstep with `fpm.toml`. v0.2.0
  was tagged one commit early and its tree fails the repo's own check.

## [0.2.0] - 2026-08-15

The release covers RPC levels 1 through 4.
Level 3 runs over a network layer this family defines.
Packaging covers CMake, meson and pkg-config consumers.

### Added

- RPC level 3, both halves. `Provide` holds a capability under the
  recipient's nonce and `Accept` claims it; an `Accept` with `embargo`
  waits for `Disembargo` with `context.provide`. A `thirdPartyHosted`
  CapDescriptor records an introduction, handed over by
  `rpc_pending_introductions` and finished by `rpc_introduction_done`,
  which releases the vine. `rpc_provide_send`, `rpc_accept_send` and
  `rpc_disembargo_provide_send` are the introducer's side.
- `schema/rpc-threeparty.capnp`, the network layer for a third vat, shared verbatim with
  c-capnproto, capnp-janet and capnp-ts.
  `rpc.capnp` leaves those ids to the network.
  And `rpc-twoparty.capnp` declares them empty because a two-party connection has no third to name.
  A vat speaks one layer or the other, not both.
- `rpc_conn_set_vat` places level 3 arrangements on a vat.
  They belong to the vat rather than a connection.
  A handoff is made on one connection and claimed on another.
- Level 3 goldens the reference `capnp` CLI encodes
  (`test/fixtures/rpc-{provide,accept,introduce}.bin`), regenerated and
  verified by `scripts/gen-rpc-frames.sh`.

### Changed

- Sphinx RST is generated from `docs/orgmode/` at build time and is no
  longer tracked. Edit-this-page points at the org files.

### Fixed

- Packed `0xff` extra words follow the C++ and c-capnproto 0.3.0 rule.
  Keep a following word when it has fewer than two zero bytes.
  AddressBook packed bytes match `capnp convert binary:packed`.

### Added

- Schema-order AddressBook encode memcmp against
  `test/fixtures/addressbook.bin` and packed against
  `addressbook.packed.bin`.
- Empty struct encodes as B=-1 (`0xFFFFFFFC`), not a null pointer.

## [0.1.1] - 2026-07-09

Quality and packaging track after the first public release.

### Added

- **Testing**: [test-drive](https://github.com/fortran-lang/test-drive) (fortran-lang) as an fpm
  `dev-dependency`; all fpm unit suites under `test/test_*.f90` plus `test/tester.f90` (wire,
  addressbook, parity, RPC, ...).
  cmocka remains for the C interop golden-master tier only.
- **Coverage**: `scripts/coverage.sh` and `pixi run -e coverage coverage` (gfortran `--coverage` +
  matching `gcov`; LCOV/Cobertura/HTML under `coverage-report/`).
  CI posts an artifact, a job summary and a sticky PR comment.
  The comment lists the artifact and the PR comment.
  Codecov is free for public repos when `CODECOV_TOKEN` is set.
- **CMake**: top-level `CMakeLists.txt` builds the runtime as `capnp_fortran::capnp_fortran` (static
  by default) for `FetchContent` / `add_subdirectory` consumers - deliberately *not*
  `CapnProto::capnp` / `find_package(CapnProto)`.
  That belong to Cap'n Proto C++.
  Options use `CAPNP_FORTRAN_*` (not `CAPNP_*`).
  Optional `capnpc-fortran` plugin, shared library, and `find_package(capnp_fortran)` install
  config.
  Smoke tree under `cmake/fetchcontent_smoke/`.
  Fortran modules remain `use capnp`.

### Fixed

- **capnpc-fortran** clamps full accessor identifiers to Fortran's 63-character limit.
  An identifier is the field path plus a suffix.
  The clamp uses deterministic `head_hash_tail` compression in `ident_fit`.
  Previously only node names were shortened, so long CPMD-style field paths failed to compile (e.g.
  `..._couplings_finite_difference_displacement_get`).
- **capnpc-fortran**: enum enumerant constants now end with `_E`.
  They stay distinct from field accessors under case-insensitive Fortran.
  Nested `enum Kind { set @1; }` produced `..._KIND_SET`.
  That name clashed with `..._kind_set`.
  Call sites of generated enum constants need the `_E` suffix.
  Generated-code consumers must update those call sites.

## [0.1.0] - 2026-07-08

First public release of a native modern-Fortran (F2018) Cap'n Proto stack.
The stack has a wire runtime.
It has packed codecs and canonical codecs.
It has the `capnpc-fortran` schema plugin, an optional C ABI and two-party RPC.

### Added

#### Wire runtime

- Struct, list, far, double-far, and capability pointer codecs.
- Growable multi-segment arena with traversal and nested depth guards.
- Default-XOR field access; Text/Data; primitive, bit, pointer, and composite lists.
- Schema-evolution list upgrade/downgrade views (Cap'n Proto C++ semantics).
- Deep copy between messages; cross-message `capnp_setp` clone.
- Orphans (disown/adopt); zero-copy segment and Text/Data views.
- Stream segment-table framing; whole-buffer and incremental packed codecs.
- File helpers; multi-message packed stream reads.
- Canonical form with byte-parity against `capnp convert binary:canonical`.
- `capnp_total_size` word accounting.

#### Schema compiler (`capnpc-fortran`)

- Self-hosted `capnp compile -o` plugin reading `CodeGeneratorRequest`.
- Per-schema-file modules: handles, accessors, defaults (including pointer-valued constants as
  blobs).
- Enums, constants, unions/groups (tag constants), cross-file imports.
- `List(Text)` / `List(Data)` element helpers; anyPointer.
- Typed interface client stubs and server base types.
- Brand-resolved generic instantiations (including nested and list positions).

#### C ABI and interop

- `bind(c)` surface (`capnp_cabi`) aligned with common `capn_*` entry points.
- cmocka golden-master tier against vendored
  [c-capnproto](https://github.com/opensourcerouting/c-capnproto).
- Fixture interop with the official `capnp` encode/decode tool.

#### RPC

- Level 1 two-party vat: questions/answers, imports/exports, bootstrap.
- POSIX socket transport via `iso_c_binding` (no C sources in the core).
- Promise pipelining; embargo (Disembargo) echo; capability tables.
- Level 2 persistence hooks; unimplemented handling for higher levels.
- Streaming / flow-control hooks and typed generated RPC clients.
- Optional live peer test against capnp-C++ EzRpc when the interop feature is built.

#### Dynamic reflection

- SchemaLoader-style dynamic API (`capnp_dynamic`): load CGR, find fields, get/set, named union
  `which`.

#### Tooling and docs

- fpm package `capnp` with executable `capnpc-fortran`.
- pixi environments for default, interop, and docs.
- GitHub Actions workflows (fpm suite, codegen drift, self-host smoke, interop, big-endian s390x).
- Strict Fortran 2018 conformance script (`scripts/std-check.sh`).
- Sphinx documentation (tutorial, architecture, RPC, interop, API reference).
- README features, parity table, and install/tutorial.

### Notes

- Supported development platform for this release: little-endian x86_64 Linux (gfortran).
  A big-endian (s390x) workflow is provided; confirm on your CI after clone.
- The optional C++ RPC peer requires the `interop` pixi environment.
  The cmocka golden master requires it too.
  Both need system Cap'n Proto and C++ tooling.
  The `interop/` notes document that tooling.

[0.6.0]: https://github.com/HaoZeke/capnp-fortran/compare/v0.5.1...v0.6.0
[0.5.1]: https://github.com/HaoZeke/capnp-fortran/compare/v0.5.0...v0.5.1
[0.5.0]: https://github.com/HaoZeke/capnp-fortran/compare/v0.4.5...v0.5.0
[0.4.5]: https://github.com/HaoZeke/capnp-fortran/compare/v0.4.4...v0.4.5
[0.4.4]: https://github.com/HaoZeke/capnp-fortran/compare/v0.4.3...v0.4.4
[0.4.3]: https://github.com/HaoZeke/capnp-fortran/compare/v0.4.2...v0.4.3
[0.4.1]: https://github.com/HaoZeke/capnp-fortran/compare/v0.4.0...v0.4.1
[0.4.0]: https://github.com/HaoZeke/capnp-fortran/compare/v0.3.1...v0.4.0
[0.3.1]: https://github.com/HaoZeke/capnp-fortran/compare/v0.3.0...v0.3.1
[0.3.0]: https://github.com/HaoZeke/capnp-fortran/compare/v0.2.4...v0.3.0
[0.2.4]: https://github.com/HaoZeke/capnp-fortran/compare/v0.2.3...v0.2.4
[0.2.3]: https://github.com/HaoZeke/capnp-fortran/compare/v0.2.2...v0.2.3
[0.2.2]: https://github.com/HaoZeke/capnp-fortran/compare/v0.2.1...v0.2.2
[0.2.1]: https://github.com/HaoZeke/capnp-fortran/compare/v0.2.0...v0.2.1
[0.2.0]: https://github.com/HaoZeke/capnp-fortran/compare/v0.1.1...v0.2.0
[0.1.1]: https://github.com/HaoZeke/capnp-fortran/releases/tag/v0.1.1
[0.1.0]: https://github.com/HaoZeke/capnp-fortran/releases/tag/v0.1.0

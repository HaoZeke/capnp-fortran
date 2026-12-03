# API reference

`use capnp` exposes the serialization API: everything below except the C
ABI (`capnp_cabi`) and RPC (`capnp_rpc`, `capnp_posix`,
`capnp_rpc_transport`) sections, which are separate modules used
explicitly. Every fallible operation returns an `err` code; `CAPNP_OK` (0)
means success. Byte buffers are `integer(int8)` arrays, 0-based by
convention. Word offsets and lengths are `integer(int64)`.

## Error codes (`capnp_kinds`)

| Code | Meaning |
|------|---------|
| `CAPNP_OK` | success |
| `CAPNP_ERR_BOUNDS` | access outside a segment |
| `CAPNP_ERR_KIND` | pointer kind mismatch (e.g. list where struct expected) |
| `CAPNP_ERR_DEPTH` | nesting depth limit hit |
| `CAPNP_ERR_TRAVERSAL` | traversal word limit hit |
| `CAPNP_ERR_ALLOC` | builder allocation failure |
| `CAPNP_ERR_FRAMING` | malformed segment table |
| `CAPNP_ERR_PACKED` | malformed packed stream |
| `CAPNP_ERR_ARG` | invalid argument |
| `CAPNP_ERR_SEGMENT` | bad segment id in a far pointer |
| `CAPNP_ERR_IO` | file I/O failure |

Guards default to `CAPNP_DEFAULT_TRAVERSAL_WORDS` (8 Mi words) and
`CAPNP_DEFAULT_DEPTH_LIMIT` (64). `capnp_reader_options_t` carries both
(`traversal_words`, `nesting_limit`) into deserialize and stream readers.
Stream readers apply the traversal budget to the segment table before
allocating the body. Packed bytes are expanded only up to that budget
plus the largest segment table, so a zero-run cannot allocate without
bound. `capnp_builder_options_t` carries
`first_segment_words` (default `CAPNP_SUGGESTED_FIRST_SEGMENT_WORDS`, 1024)
and `allocation_strategy` (`CAPNP_ALLOC_GROW_HEURISTICALLY` doubles each
later segment; `CAPNP_ALLOC_FIXED_SIZE` repeats the first-segment size
unless one object is larger). A first segment above the segment word cap
is rejected, and heuristic growth stops at that cap. Omitting the options
keeps those defaults.

Element-size codes for `capnp_new_list`: `CAPNP_SZ_VOID` (0), `_BIT`,
`_BYTE`, `_TWO`, `_FOUR`, `_EIGHT`, `_PTR`, `_COMPOSITE` (7). Handle kinds:
`CAPNP_PK_NULL`, `_STRUCT`, `_LIST`, `_CAP`.

## Messages (`capnp_arena`)

Handles hold a pointer to their message, so message variables must carry
the `target` attribute.

| Procedure | Signature | Notes |
|-----------|-----------|-------|
| `capnp_message_init_builder` | `(msg, err [, first_words, options])` | fresh builder; reserves the zeroed root word. `options` is `capnp_builder_options_t` |
| `capnp_message_free` | `(msg)` | releases owned segments; safe on views |

## Objects and pointers (`capnp_message`)

`capnp_ptr_t` is a value-type handle: `kind`, position, and struct/list
geometry. `p%kind == CAPNP_PK_NULL` denotes a null pointer; readers treat
null structs and lists as empty/all-defaults, as the C++ implementation
does.

| Procedure | Signature | Notes |
|-----------|-----------|-------|
| `capnp_root` | `(msg, err) result(p)` | resolve the root pointer |
| `capnp_set_root` | `(msg, p, err)` | write the root pointer |
| `capnp_new_struct` | `(msg, dwords, pwords, err) result(p)` | |
| `capnp_new_list` | `(msg, esize, count, err) result(p)` | primitive/pointer lists |
| `capnp_new_composite_list` | `(msg, count, dwords, pwords, err) result(p)` | writes the tag word |
| `capnp_getp` | `(p, slot, err) result(q)` | read pointer slot; downgrades composite lists when asked for pointers |
| `capnp_setp` | `(p, slot, q, err)` | same-segment relative, cross-segment far, cross-message deep copy |
| `capnp_list_len` | `(l) result(int64)` | |
| `capnp_list_getp` | `(l, i, err) result(q)` | element of a PTR list |
| `capnp_list_get_struct` | `(l, i, err) result(q)` | composite element; upgrades primitive lists to struct views |
| `capnp_copy` | `(dstmsg, src, err [, caps, from_seg, src_ncaps, why]) result(q)` | recursive deep copy into another message |
| `capnp_upgrade` | `(host, slot, obj, dwords, pwords, err [, as_list])` | widen a builder struct or struct list in place |
| `capnp_disown` | `(p, i, err) result(q)` | orphan: zero the slot, return the object; re-link with `capnp_setp` |
| `capnp_total_size` | `(p, err [, why, budget]) result(int64)` | words reachable from `p` (C++ `totalSize()`); `budget=.false.` leaves the read limit alone |

`capnp_copy` optional arguments:

- `caps` (`integer(int64), allocatable, intent(inout)`): each capability pointer copied gets the next index of a new cap table, and `caps` lists the source cap index of each entry in order, as C++ `injectCap` numbers them.
- `from_seg` (`integer`, default 1): segment of the pointer that will hold the copy; objects go there first, otherwise into the latest or a new segment behind a landing-pad word, as `MallocMessageBuilder` places them.
- `src_ncaps` (`integer(int64)`, optional): length of the source cap table. A capability pointer whose index lies outside that length fails the copy. A passed `caps` argument still renumbers indexes. Omit `src_ncaps` and the range check is skipped.
- `why` (allocatable character, optional): on failure, the Cap'n Proto 1.4.0 text of the check that failed. Omit it and the error code is the only result.

`capnp_upgrade` is what a generated builder get calls when the stored
object is smaller than the schema. It copies the data words into a new
body and moves each pointer word onto the same child. A far word is
copied as bits. A near word in another segment becomes a far pointer, or
a double-far landing pad when the child's segment has no spare word.
Only the old body is cleared. A null struct becomes a zero struct. A
null list stays null. A bit list, including an empty one, and any other
pointer kind return `CAPNP_ERR_KIND` and do not allocate. `slot` below
zero is the root. `as_list` selects the struct-list rules. Readers and
frozen handles are not written.

## Field accessors (`capnp_message`)

Scalar accessors take byte offsets into the data section (bit offsets for
bool) and an optional `default` that is XORed on the wire, so generated
code passes declared defaults straight through:

- `capnp_get_i8/i16/i32/i64 (p, byte_off [, default])`,
  `capnp_set_i8/... (p, byte_off, v, err [, default])`
- unsigned views widen the result kind: `u8 -> int16`, `u16 -> int32`,
  `u32 -> int64`; `capnp_get_u64/set_u64` alias the i64 wire ops
- `capnp_get_f32/f64`, `capnp_set_f32/f64` (bit-pattern XOR defaults)
- `capnp_get_bool (p, bit_off [, default])`, `capnp_set_bool`

List element accessors mirror them: `capnp_list_get_<T> (l, i, err)` /
`capnp_list_set_<T> (l, i, v, err)` for i8..i64, f32, f64, plus
`capnp_list_get_bool/set_bool` for bit lists. Whole-list transfers
(`capn_getv`/`capn_setv` parity): `capnp_list_get_all_<T> (l, arr, err)`
allocates and fills `arr`; `capnp_list_set_all_<T>` requires
`size(arr)` equal to the list length. Element reads also work through
schema-evolution views (primitive list read as struct, composite list read
as primitive via field `@0`).

### Text and Data

| Procedure | Signature | Notes |
|-----------|-----------|-------|
| `capnp_get_text` | `(p, slot, str, err)` | null slot yields `''` and `CAPNP_OK` |
| `capnp_set_text` | `(p, slot, str, err)` | writes NUL-terminated byte list |
| `capnp_text_len` | `(p, slot, err) result(int64)` | length without copying, NUL excluded |
| `capnp_list_get_text` / `capnp_list_set_text` | `(l, i, str, err)` | `List(Text)` elements |
| `capnp_get_data` | `(p, slot, b, err)` | allocates and copies |
| `capnp_set_data` | `(p, slot, b, err)` | |
| `capnp_get_data_view` | `(p, slot, view, err)` | zero-copy pointer slice into the message segment |
| `capnp_get_text_view` | `(p, slot, view, err)` | zero-copy character bytes, NUL excluded |

## Unions (`capnp_union`)

| Procedure | Signature | Notes |
|-----------|-----------|-------|
| `capnp_which` | `(p, disc_off16) result(integer)` | discriminant at 16-bit offset `disc_off16` |
| `capnp_set_which` | `(p, disc_off16, w, err)` | generated setters call this before writing the member |

## Serialization (`capnp_serialize`, `capnp_stream`)

| Procedure | Signature | Notes |
|-----------|-----------|-------|
| `capnp_serialize_bytes` | `(msg, bytes, err)` | segment table + segments |
| `capnp_deserialize_bytes` | `(bytes, msg, err [, traversal_words, depth_limit, options])` | copies segments; frees `msg` first. `options` is `capnp_reader_options_t`; explicit limits override it |
| `capnp_deserialize_view` | `(bytes, msg, err [, ...])` | zero-copy: segments alias the caller's `target` buffer |
| `capnp_serialize_packed_bytes` | `(msg, bytes, err)` | packed framing |
| `capnp_deserialize_packed_bytes` | `(bytes, msg, err [, traversal_words, depth_limit, options])` | packed framing |
| `capnp_write_file` / `capnp_read_file` | `(path, bytes, err)` | raw byte I/O |
| `capnp_write_message` | `(path, msg, err)` | framed message file I/O |
| `capnp_read_message` | `(path, msg, err [, traversal_words, depth_limit, options])` | |
| `capnp_write_message_packed` | `(path, msg, err)` | |
| `capnp_read_message_packed` | `(path, msg, err [, traversal_words, depth_limit, options])` | |
| `capnp_read_message_unit` | `(unit, msg, err [, traversal_words, depth_limit, options])` | one framed message from an open stream unit; the segment table is bounded by the reader traversal budget |
| `capnp_read_message_packed_unit` | `(unit, msg, err [, traversal_words, depth_limit, options])` | same for packed streams (C++ `PackedMessageReader`) |

The reader limits are optional and positional in that order, so pass
`options` by keyword (`options=opts`). An explicit `traversal_words` or
`depth_limit` overrides the field in `options`.

## Packed codec (`capnp_packed`)

| Procedure | Signature | Notes |
|-----------|-----------|-------|
| `capnp_pack` / `capnp_unpack` | `(in, out, err)` | whole buffers |
| `capnp_unpacker_t` + `capnp_unpack_push` | `(u, chunk, out, outn, err)` | incremental; chunks may split anywhere |
| `capnp_packer_t` + `capnp_pack_push` / `capnp_pack_finish` | `(pk, chunk, out, outn, err)` | incremental; byte-identical to `capnp_pack` |

## Concurrency

Copy, total size, canonicalization, and the text and JSON codecs keep
their working state in locals, so they can run on several threads at once.
Each concurrent call needs its own messages and its own loaded schema: a
read bills the reader message's traversal budget, and a schema is a reader
message. `test/reentrancy.f90` checks this under OpenMP.

## Text format (`capnp_text`)

`use capnp_text`. This is the struct-literal format `capnp decode` prints and
`capnp encode` reads. `schema` is a loaded `capnp_dyn_schema_t`, `idx` its
node index (`capnp_dyn_find`), and `text` an allocatable deferred-length
string.

| Procedure | Signature | Notes |
|-----------|-----------|-------|
| `capnp_text_encode` | `(schema, idx, p, text, err [, pretty, brand_env, traversal_words, saw_cap])` | one struct; `CAPNP_ERR_KIND` keeps the partial text |
| `capnp_text_encode_list` | `(schema, et, lst, env, text, err [, pretty, traversal_words, saw_cap])` | a list of element type `et` |
| `capnp_text_encode_value` | `(schema, typ, val, text, err [, pretty, saw_cap])` | a schema `Value` |
| `capnp_text_encode_enum` | `(schema, tid, ord, text, err)` | enumerant name, or `(ord)` when it is unknown |
| `capnp_text_decode` | `(schema, idx, text, msg, err [, brand_env, hard_failed])` | frees `msg`, then builds the struct |
| `capnp_text_span` | `(text, from, beg, to, err)` | next top-level value; `beg = 0` at the end |
| `capnp_text_saw_capability` | `() result(logical)` | `saw_cap` of the last encode on this thread |
| `capnp_text_hard_failed` | `() result(logical)` | `hard_failed` of the last decode on this thread |

`saw_cap` is true when the output contains `<external capability>`.
`hard_failed` is true when capnp 1.4.0 would throw before printing the
recovered message. The two query functions read a per-thread copy only in
an OpenMP build; elsewhere pass the optional arguments.

`capnp_text_encode` writes a struct. Pretty output (the default) follows the C++ text codec:
primitives are always shown, null pointers are omitted, and only the active
union member is shown. `pretty=.false.` is the one-line form of `capnp decode
--short`. Floats use the same shortest round-trip spelling as KJ (`nan`,
`inf`, `-inf`). Data is a C-escaped string; bytes outside ASCII become
three-digit octal escapes.

`capnp_text_decode(schema, idx, text, msg, err)` parses one struct literal
into a new builder, applying schema defaults on the way in. Comments (`#`),
trailing commas, `0x"..."` data, and adjacent string literals are accepted.
`capnp_text_encode_value` renders a schema `Value` (a const or a field
default). `capnp_text_span` finds the next top-level value in a stream.
It tracks quoted strings, so parentheses inside a string do not end a
message, and `#` inside a string does not start a comment. capnp 1.4.0
`readOneText` starts a comment at that `#` and then fails on the next
message. capnpf keeps the string.

External constants and embedded files are not accepted. capnp 1.4.0
rejects them as well (`External constants not allowed.`,
`External embeds not allowed.`).

## JSON (`capnp_json`)

`use capnp_json`.

| Procedure | Signature | Notes |
|-----------|-----------|-------|
| `capnp_json_encode` | `(schema, idx, p, text, err [, pretty, brand_env, traversal_words])` | one struct; `CAPNP_ERR_KIND` keeps the partial text |
| `capnp_json_decode` | `(schema, idx, text, msg, err [, brand_env, number_failed])` | frees `msg`, then builds the struct; a NUL ends the input |
| `capnp_json_span` | `(text, from, beg, to, err)` | next top-level value; `beg = 0` at the end |
| `capnp_json_number_failed` | `() result(logical)` | `number_failed` of the last decode on this thread |

`number_failed` is true when `err` is `CAPNP_ERR_ARG` only because a number
was stored as zero, truncated, or saturated; the message is complete and
capnp 1.4.0 still prints it. The query function reads a per-thread copy
only in an OpenMP build; elsewhere pass the optional argument.

`capnp_json_encode` and `capnp_json_decode` follow the
defaults and annotations in `capnp/compat/json.h`. Field, group, union, and
enumerant names are the schema names unless `$Json.name` renames them.
`$Json.flatten` inlines sub-structs, groups, and discriminated union
variants with an optional `prefix`; `$Json.discriminator` tags unions with
an explicit variant field and optional `valueName`. 64-bit integers are
decimal strings. Data is a JSON array of byte values, or a base64 string
under `$Json.base64`, or lowercase hex under `$Json.hex`. Enums are names
and unknown ordinals are numbers. NaN and infinities are `"NaN"`,
`"Infinity"`, and `"-Infinity"`. Null pointers are omitted outside unions.
The active union arm is still written when its pointer is null: text and
data use the schema default, or are empty when the arm has none.
Primitives, groups, and that arm are written, with non-union fields
emitted before the union arm. An unknown discriminator string does not
select an arm. A known tag clears the arm it selects, so a member written
earlier does not survive. Plain member keys in that object are still
applied in document order, and a value that appears before the tag is
applied after it. A repeated known tag is rejected. A void value accepts
any payload. A flattened struct is reused for later keys in the same
object, and a nested flattened union keeps the tag it already saw.
A field whose type is `capnp/compat/json.capnp` `Value` is the JSON
value itself: an array, a string, null, a number, a boolean, an object,
or a raw text value. A non-string discriminator is rejected. Unknown JSON fields
are ignored on decode. Every occurrence of a key is decoded. A string
that is not a number becomes zero, later keys still apply, and the
decode fails. Raw control bytes inside a string are kept, as in capnp
1.4.0, and the encoder writes them back escaped (`\b`, `\f`, `\n`, `\r`, `\t`,
else `\u00XX`). Float strings
are read the way C `strtod` reads them in the C locale whatever the process
locale is, including hex floats, `inf`, `infinity`, and `nan(...)`.
Pretty output matches `capnp convert binary:json`; pass `pretty=.false.` for
`--short`, and use `capnp_json_span` to step through multi-value JSON streams.
The span routine tracks quoted strings, so braces and `#` inside a string
do not split a message, and `//` inside a string does not start a comment.
capnp 1.4.0 `readOneJson` starts a comment at that `//` and then fails on
the next message. capnpf keeps the string. Each JSON `\u` escape is one
UTF-16 code unit and is stored as WTF-8, including surrogates, matching
capnp 1.4.0. A high
surrogate followed by a low surrogate stays two units. An unquoted
integer is rounded through a double, matching capnp 1.4.0.
`9007199254740993` becomes `9007199254740992`. A rounded value that is not
an integer, or that does not fit the field, is an error.
`{"big":9223372036854775807}` and `{"ubig":18446744073709551615}` are
rejected. The quoted forms of those values stay exact and are accepted.
When an unquoted value is out of range, both tools still print a
recovered message and exit 1. The recovered integer matches, including
Int64 min for the double 2^63 and zero for the double 2^64. capnp 1.4.0
reports `Value out-of-range`. This decoder reports `json decode failed`.

## capnpf

`capnpf` is the command-line counterpart of `capnp encode`, `decode`,
`convert`, and `eval`. It compiles the schema with `capnp compile -o-`
and loads that CodeGeneratorRequest.

```
capnpf encode [-I DIR] [--packed] [--flat] [--segment-size=N] SCHEMA TYPE
capnpf decode [-I DIR] [--packed] [--flat] [--short] SCHEMA TYPE
capnpf convert [-I DIR] [--short] [--segment-size=N] FROM:TO [SCHEMA TYPE]
capnpf eval [-I DIR] [--short] [-b|-p|--flat|-o FORMAT] SCHEMA NAME
```

`FROM`, `TO`, and `FORMAT` are `binary`, `packed`, `flat`, `flat-packed`,
`canonical`, `text`, or `json` (`SCHEMA TYPE` may be omitted on `convert`
when neither side is `text` or `json`). The reader limits are the
maximum, matching the capnp tool. `--segment-size` repeats that word
count for every segment. Flat, flat-packed, and canonical output
write every message on the input, one after another. `eval` traverses
constants, struct field defaults, groups, and arbitrarily deep `.field` and
`[index]` paths, and emits struct targets in any supported format.
An empty `convert` or `decode` input exits 1 with `empty input` on
stderr. `--quiet` skips that read, matching capnp 1.4.0, and the empty
stream exits 0 with no output. `encode` has no `--quiet` option; the
flag is an error on both tools. User `-I` directories are searched
before the standard import path. `convert` compiles the requested type
and leaves an error in some other declaration uncompiled, matching
capnp 1.4.0. A partial trailing word of flat input is dropped. A null
root is written as a zero-size struct pointer. capnpf does not reject
plausible input based on a command-line format sniff before the
selected decoder runs.

## Canonical form (`capnp_canonical`)

`capnp_canonicalize (msg, bytes, err [, null_caps, saw_cap])` produces the
canonical single segment (no segment table): preorder layout, trailing-zero
truncation of data sections, uniform composite-element trimming.
Byte-compatible with `capnp convert binary:canonical`. A capability pointer
is `CAPNP_ERR_KIND` unless `null_caps=.true.`, which writes it as null and
sets `saw_cap`. `capnp_is_canonical (msg, err) result(logical)` checks a
single-segment message without copying it.

## Wire-level helpers (`capnp_endian`, `capnp_pointer`)

`cp_get_*`/`cp_put_*` compose little-endian scalars from individual bytes
(endianness-independent by construction); `cp_f32_bits`/`cp_bits_f32` and
the f64 pair convert between reals and bit patterns. `wp_*` build and field
raw pointer words; these exist for tests and the code generator, generated
code does not need them.

## C ABI (`capnp_cabi`)

`bind(c)` entry points named `cabi_*` mirror c-capnproto's `capn_*`
surface over pooled integer handles: builder lifecycle, struct/list
allocation (composite and primitive), pointer wiring, scalar and text/data
accessors, union discriminants, serialize/deserialize (flat and packed),
and canonicalization. See `interop/README.md` and the declarations at the
top of `interop/golden_master.c`.

## RPC (`capnp_rpc`, `capnp_posix`, `capnp_rpc_transport`)

Two-party RPC at level 1, single-threaded and message-driven. The
protocol layer (`rpc_capnp`, `rpc_twoparty_capnp`) is generated by
`capnpc-fortran` from the vendored `rpc.capnp` schemas.

| Procedure | Signature | Notes |
|-----------|-----------|-------|
| `rpc_conn_init` | `(conn, fd, bootstrap)` | `bootstrap` is a `class(rpc_server_t), pointer` (may be null) |
| `rpc_conn_close` | `(conn)` | half-closes and frees tables. An owned export is deallocated. One whose `dispatch` is running is deallocated when that call returns |
| `rpc_bootstrap_send` | `(conn, cap, err)` | returns a pipeline cap, usable immediately |
| `rpc_call_begin` | `(conn, target, interface_id, method_id, m, params, qid, err)` | fill `params` content, then send |
| `rpc_call_send` | `(conn, m, err)` | |
| `rpc_pipeline_cap` | `(conn, qid, field_indices) result(cap)` | promise pipelining into unreturned results |
| `rpc_wait` | `(conn, qid, err)` | pumps until the question returns |
| `rpc_result_content` | `(conn, qid, content, err)` | `RPC_ERR_EXCEPTION` on exception returns |
| `rpc_result_cap` | `(conn, qid, field_indices, cap, err)` | settles a result capability into an import |
| `rpc_finish_send` | `(conn, qid, retain_caps, err)` | |
| `rpc_release_send` | `(conn, cap, err)` | |
| `rpc_pump_once` | `(conn, err)` | handle exactly one incoming message (servers loop on this) |
| `rpc_ctx_export_cap` | `(ctx, srv, err [, owned]) result(idx)` | stage a capability in a dispatch's results. `owned=.true.` means this vat allocated `srv` and frees it when the export refcount reaches zero |
| `rpc_make_cap_ptr` | `(m, idx) result(p)` | capability pointer for content slots |
| `rpc_stream_t` + `rpc_stream_init` | `(stream [, window])` | `-> stream` flow control: message body bytes. A socket uses `SO_SNDBUF`; otherwise the window is 65536. An explicit `window` is fixed |
| `rpc_stream_send` | `(conn, stream, m, qid, err)` | send without waiting; blocks only to retire the oldest call when full |
| `rpc_stream_finish` | `(conn, stream, err)` | drain the window; first failure wins, later sends fail fast |

Capability implementations extend `rpc_server_t` and implement
`dispatch(ctx, err)`; `ctx` carries `interface_id`, `method_id`, the
resolved `params` content, and the results payload. Pass
`owned=.true.` to `rpc_ctx_export_cap` for a server this vat allocated.
The export table then frees that server when its refcount reaches zero,
and `rpc_conn_close` drops every export, because the peer will not
send Release. A server is not freed while one of its calls is inside
`dispatch`; the free runs after that call returns. If the results cap
table cannot be written, the call is answered with an exception Return.
The flush drops the exports it added and frees the owned servers those
exports introduced, and it frees owned servers that stayed unexported.
An export from before the flush keeps its refcount. Answering
`RPC_PERSISTENT_IFACE` / `RPC_PERSISTENT_SAVE` opts a capability into
level 2 persistence with application-defined SturdyRefs.

Level 3 has both halves. Hosting: `Provide` records the capability under
the recipient's nonce and answers empty; `Accept` matches that nonce,
consumes it, and returns the capability. An `Accept` with `embargo` is
claimed but not answered until the introducer sends `Disembargo` with
`context.provide` naming its own Provide question, since answering
sooner would let a call sent straight here overtake one still in flight
through the introducer.

Receiving: a `thirdPartyHosted` CapDescriptor in an incoming payload
records an introduction, which `rpc_pending_introductions` hands over
and `rpc_introduction_done` finishes by releasing the vine. Dialling the
third vat belongs to the network layer.

Introducing: `rpc_provide_send`, `rpc_accept_send` and
`rpc_disembargo_provide_send`. An arrangement is made on one connection
and claimed on another, so it belongs to the vat: `rpc_conn_set_vat`
shares one between a vat's connections, and it holds the capability
rather than an export id, since ids are per-connection.

The ids come from `rpc_threeparty_capnp`, the network layer this family
defines (`schema/rpc-threeparty.capnp`); it also carries the join keys,
so a vat speaks it instead of `rpc_twoparty_capnp`, not alongside.

A received level 4 `Join` is answered with `Message.unimplemented`, as in
Cap'n Proto 1.4.0. The obsolete save and delete messages, and any other
unknown tag, are answered the same way. The reply first walks the message
the way `totalSize` does. The walk charges the read limit. A walk that
returns adds that word count back, and words the walk charged beyond
that count stay spent. The reply then copies the message with an empty cap
table, and the connection keeps serving. When either step fails, the vat
sends Abort with type failed and that step's reason, then stops the connection.

A message already complete in the 8192-word read buffer is read once
before that walk. Call and Return put that read back. A message still
short of its end, whose size from the bytes in hand is already above
4096 words, is read into its own buffer and that first read is dropped.
A Call's content is charged when the application follows it: any far or
double-far landing pad and the list or struct it lands on. `capnp_list_len`
and `capnp_ptr_list_len` are that read for a list.
A failed charge leaves a null list and a length of zero, and the
message's traversal counter stays below zero. After the handler returns,
the call answers with the exception Return. The next call reads a new
message, so its counter starts at the default again. Bytes past the
current frame stay in the socket, including when the segment table
arrives a few bytes at a time. `capnp_ptr_t` is 80 bytes, with `frozen`
at offset 68. `capnp_message_t` is 248 bytes, with `npad` at offset 240.

`capnp_posix` provides the socket
surface (socketpair, TCP listen/accept/connect, poll) as pure
`iso_c_binding` interfaces into libc.

## Dynamic schema (`capnp_dynamic`)

Load a compiled schema (`capnp compile -o-`) with `capnp_dyn_load` and
read or write fields by name.
`capnp_dyn_load` returns `CAPNP_ERR_ARG` when a node fails a structural
check from Cap'n Proto C++ 1.4.0 `SchemaLoader` for a kind this library
reads.
Reader pointer lookups store one cached copy of each defaulted field on the schema.
`capnp_dyn_getp`,
`capnp_dyn_get_any_struct`, and `capnp_dyn_get_any_list` therefore take the
schema as `intent(inout)`. A routine that only holds the schema as
`intent(in)` cannot call them. Builders still copy a default into the
caller's own message. Writes through a reader handle are refused.

`capnp_dyn_has(schema, idx, struct, field, has, err, mode)` reports whether
a field is present. `mode` defaults to `CAPNP_HAS_NON_NULL` and follows
C++: void, bool, numeric, and enum fields are present, and a group is
present when its union arm is selected. `CAPNP_HAS_NON_DEFAULT` reports a
data field when its encoded bits are non-zero. A pointer field is present
when its pointer word is non-null, so a null text field still reads its
schema default from `capnp_dyn_get_text`. An inactive union arm is absent.

## Code generator (`capnpc-fortran`)

Run as a `capnp` plugin: `capnp compile -o <path-to-capnpc-fortran>
file.capnp`, one module per schema file (`<file>_capnp.f90`). A schema in a
directory, `dir/foo.capnp`, declares `dir__foo_capnp` and a module `foo_capnp`
that re-exports it while no other schema of the run uses that name and the
library provides no module of that name (`stream_capnp`, `rpc_capnp`,
`rpc_twoparty_capnp`, `rpc_threeparty_capnp`). A schema under a `capnp/`
directory maps to the library module of its plain name only when its file id
matches a schema bundled with Cap'n Proto, such as `capnp/stream.capnp`. Any
other schema at such a path, `capnp/foo.capnp`, gets its own module,
`capnp__foo_capnp`. Generated
surface per struct `Foo`: `foo_t` handle type, `FOO_DWORDS`/`FOO_PWORDS`,
`foo_new`/`foo_new_root`/`foo_read_root`, per-field
`<field>_get`/`<field>_set` (scalars carry declared defaults),
`<field>_init` for pointer fields, `_get_elem`/`_set_elem` for
`List(Text)`/`List(Data)`, a typed `_get_elem` handle accessor for
struct lists, `<union>_which` plus `<PFX>_<MEMBER>_TAG`
constants, group `_select` setters, enum `<TYPE>_<MEMBER>` constants, and
constants (scalar parameters; Data as byte arrays; struct/list consts as
accessor functions over embedded blobs). A group `_select` sets the
discriminant and zeroes every slot of the group, nested groups included.

Interfaces emit an `INTERFACE_ID` parameter, a `<iface>_client_t` handle,
per-method `_begin`/`_wait` helpers over the vat, and an abstract
`<iface>_server_t` whose generated dispatch routes method ordinals to
deferred typed procedures. `-> stream` methods pair the generated
`_begin` with `rpc_stream_send`/`rpc_stream_finish`. The client handle of an
interface that extends others extends the client handle of its first
superclass, so the setter of a field of that superclass type takes it.
Each further superclass `S`, transitive parents of those superclasses
included and duplicates dropped, has `<iface>_as_<S>(client)`. It returns
an `<S>_client_t` that shares the capability handle, so that superclass's
methods can be called. When the module already declares that name, the
conversion takes a numeric suffix.

Branded generic uses (`Box(Text)`) produce brand-resolved
instantiations: a `box_text_t` handle plus the generic's accessors with
type parameters substituted by their bindings (`box_text_value_get`
takes text). Substitution reaches list elements (`List(Box(Text))`
elements come back as `box_text_t` via `_get_elem`), list bindings
(`Box(List(Text))` gets the typed `List(Text)` surface including
element helpers), and brands nested inside another generic (`Box(T)`
fields of `Nest(T)` settle through the instantiation's own bindings).
Unbound parameters keep AnyPointer accessors. A method implicit
parameter is a field of that method's generated parameter or result
struct. The field keeps its AnyPointer accessors and adds kind accessors
`_get_text`, `_set_text`, `_get_data`, `_set_data`, `_get_struct`,
`_set_struct`, `_init_struct`, `_get_list`, `_set_list`, `_init_list`,
`_init_composite`, `_get_iface`, and `_set_iface`. The client helper is
`<iface>_<method>_request`. A union arm keeps the which() check on those
accessors. `Box(AnyPointer)` and a method parameter `Box(T)` stay
separate instantiations. The plain `Box(AnyPointer)` keeps the name
`box_any` in either declaration order, and the method parameter takes
the next name. A brand parameter of a generic struct keeps the
AnyPointer accessors alone. Interface-typed struct fields emit
capability-slot pointer accessors for use with
`rpc_make_cap_ptr`/`rpc_result_cap`.

An instantiation of a generic interface, and a struct instantiation met
only while writing one, takes its names from the module (`h_gen_box_text_client_t`
for `Gen(Box(Text))` in `h.capnp`), as do annotation constants
(`<MODULE>_<NAME>_ID`, and a value constant `<MODULE>_<OWNER>_<NAME>`). Two schemas compiled one file at a time cannot
then declare the same name, and a name that main's generator wrote
(`box_text_t`) is unchanged. A module imported only for such names, or
for a superclass, is read with `use <module>, only: ...`.

Typed `AnyStruct`, `AnyList` and capability fields use `any_struct_t`,
`any_list_t` and `capability_client_t` from the `capnp_any` module. A
generated module imports only the ones it uses, under private aliases, so
user code that declares such a variable needs `use capnp_any`, and a schema
may declare its own `AnyStruct`, `AnyList` or `CapabilityClient`. The
`rpc_capnp` symbols a module needs are private aliases too, apart from
`payload_t` and `payload_content_set` in a file with interfaces. A procedure
that would share a name with a constant of the module (`_has` beside
`const sFooHas`) takes an `_f` suffix.

An instantiation keeps the name the generator gave it before: the generic's
name plus the node name of each of its first four bindings, so
`Box(Box(Text))` is `box_box_t` and `Pair(Box(Text), Box(Data))` is
`pair_box_box_t`. A distinct instantiation that would repeat a taken name
is spelled out in full (`box_box_data_t`), and every binding is kept.

# Changelog

All notable changes to this project are documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).
Pre-1.0 minor releases may include breaking API changes.

<!-- towncrier release notes start -->

## [0.4.5] - 2026-12-19

### Added

- The manual uses Atkinson Hyperlegible Next. Choose **One sentence per line** in the footer to change the reading layout. The control remembers your choice across pages.

### Fixed

- Keep packed runs inside each framing region so that messages with empty
  trailing segments round-trip. Reject runs that cross the segment table
  and validate far pointer tags during canonical checks.
  Text and JSON conversion read a Boolean list from wider data in the same
  way as the element reader. Decimal overflow follows the platform conversion
  routine. The offline generator writes its report to standard output and
  keeps diagnostics on standard error.
  The C interface checks buffer sizes and null pointers before copying data.
  Socket reads, writes and polls retry interrupted calls. The release tools
  keep `capnpf --version` in step with the fpm package.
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

- The compiler-only test build includes the depth suite, and its module check now fails when any compiled file uses a module that a later file, or no file, defines. The deep-walk helpers that carried a `noinline` attribute are submodule procedures, so the sources compile with gfortran 12 on the big-endian job.
- The deep-walk heap check counts requested bytes allocated minus requested bytes freed during the call. The difference is the total requested size of the blocks the call still holds. The walk-heap test program owns that counter.
- The manual includes a citation card from the release metadata, a BibTeX download and a link to the public release counts.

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
- Builder and reader total size and deep copy follow Cap'n Proto 1.4.0 nesting. The library default nesting limit is 64. A reader applies its configured depth_limit: a limit of 1024 still rejects a deeper chain, and a limit of the maximum integer sizes and copies a chain of 5000 links. Builder total size and copy walk the whole tree, matching a 1.4.0 builder, which has no nesting limit. Pointer zeroing stops after 64 levels. 1.4.0 zeroObject has no nesting counter. 1024 is only the suggested first-segment size. There is no library cap at 1024 or 4096. Cap'n Proto 1.4.0 sets the command-line nesting limit to the maximum integer, and that recursive copy then faults the stack on a self-pointer. capnpf stops that walk at 4096 so a cycle exits 1. A struct or list already in hand is counted and copied when its remaining nesting limit is zero. Total size skips a null pointer before the nesting check, so a pointer list of nulls and a composite list whose only pointer is null are counted at a limit of one. With no level left, total size reports a capability child and an out-of-bounds far child as nesting errors. With a level left, that far child is a bounds error. An untyped field read follows the far pad first. At a limit of one, an out-of-bounds far is CAPNP_ERR_BOUNDS (1), an unknown segment and a zero-length segment are CAPNP_ERR_SEGMENT (9), and a double-far pad of another pointer kind is CAPNP_ERR_KIND (2). A capability reached through a far pad is returned. A struct or list field read nests before that follow. With no level left, an out-of-bounds far, an unknown segment, a zero-length segment, and a double-far pad of another pointer kind are CAPNP_ERR_DEPTH (3). With a level left and a traversal budget that covers the landing pad, an out-of-bounds far is CAPNP_ERR_BOUNDS (1), an unknown segment and a zero-length segment are CAPNP_ERR_SEGMENT (9), and a double-far pad of another pointer kind is CAPNP_ERR_KIND (2), the 1.4.0 sentence that the second word of a double-far pad must be a far pointer. totalSize nests before it inspects the pointer kind, so an unknown child at a limit of one is the short nesting sentence. When a level remains, a near void list adds no words to totalSize and charges zero words. A single-far void list adds no words and charges the one-word landing pad. A double-far void list adds no words and charges the two-word landing pad. The returned count is zero, so those pad words stay spent. pad-facts checks that kind error and this far void-list charge. A root struct read nests before it follows a far pad, so a far capability at a limit of zero is a nesting error at a two-word budget and at a three-word budget. The root read follows a far or double-far pad first and then checks nesting only for a struct or a list, so a capability root, including one behind a double-far pad, is accepted at a limit of zero, and an out-of-bounds root pad is a bounds error at that limit. Copy follows a far or double-far landing pad before the nesting check, so an unknown segment or a pad past the segment is reported even when no level remains, and then checks nesting only for a struct or list. A capability pointer, including one reached through a double-far pad, is copied with no nesting check. Reading a struct or list pointer at a limit of zero is rejected. capnp_root_why stores the 1.4.0 text of a failed root read, including a message with no segments. capnp_root returns the error code. An untyped read of a far pointer whose landing pad is another far pointer reports far pointer not followed?. totalSize and copy report Unexpected FAR pointer. Struct and list total size gives the counted words back to the traversal budget. Passing budget=.false. leaves that counter unchanged. Deep total size and copy keep 1024 resume frames on a fixed stack, after the recursive walk has already covered 1024 levels. That 1024-frame array is a local of the call, so two threads can copy one message at the same time and each result matches a serial copy. A nest that needs more frames uses the heap and releases that buffer before the call returns, on success and on an error. capnp_get_text and capnp_get_data read a byte blob with no nesting check, matching readTextPointer and readDataPointer, so a struct held at nesting limit 1 still returns its text and its data.  Root target size leaves that budget spent. capnp_copy_root writes the copied pointer into the destination root word. capnp_message_init_builder accepts a first segment of 536870911 words and rejects 536870912. capnp_arena_alloc accepts an object of 536870912 words. An inline-composite list whose elements overrun its word count reports total size with the actualSize check and the sentence that the struct list's elements overran size, followed by the bounds paragraph. A list read, including a root list read, reports upgradeBound<uint64_t>(size) * wordsPerElement and the sentence that the INLINE_COMPOSITE list's elements overrun its word count. Copy reports wordsPerElement * upgradeBound<uint64_t>(elementCount) and that same sentence. A non-struct inline-composite tag reports total size with the sentence that a non-STRUCT inline composite is unhandled. A list read or a copy reports that INLINE_COMPOSITE lists of non-STRUCT type are not supported.
- Copying a list of bits clears the unused bits of the last byte. The bits inside the element count are kept, and the rest of that byte is zero, matching Cap'n Proto 1.4.0.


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
- Methods with an implicit type parameter gain kind-specific struct, text, data, list and interface accessors, and a client request helper, on that method's parameter and result structs. Untyped pointer accessors stay as they are. A union arm keeps the which() check.
- Text-format encode and decode (`capnp_text`), matching `capnp decode` /
  `capnp encode` for structs, lists, unions, groups, enums, and Data.
- `capnp_dyn_has` reports field presence. The default mode is
  `CAPNP_HAS_NON_NULL` and follows C++: void, bool, numeric, and enum fields
  are present, and a selected group is present. `CAPNP_HAS_NON_DEFAULT`
  reports a data field whose encoded bits are non-zero. Pointer fields use
  the null word in both modes. An inactive union arm is absent.
- `capnpf`, a command-line encode, decode, convert, and eval tool
  supporting `binary`, `packed`, `flat`, `flat-packed`, `canonical`,
  `text`, and `json`, plus deep `eval` paths and binary `eval` outputs.
- `rpc_call_export_cap` passes a capability this vat hosts in the parameters of an outgoing call, so a client can hand a server a callback object (a subscriber's sink, for example) and receive its calls while it pumps the connection. `rpc_ctx_keep_param_cap` lets a dispatch keep a capability that arrived in its parameters: the reference the call held moves to an import, which the callee releases with `rpc_release_send`.

### Developer

- A capnp 1.3.0 pre-release, with any -rc, -dev, or other suffix, is older than 1.3.0 in the regression gate.
- A missing capnp tool fails these tests when CI is set and skips when CI is unset. The standard include directory is CAPNP_PREFIX/include when CAPNP_PREFIX is non-empty and that directory exists, and otherwise the parent of the capnp bin directory after a readlink loop and cd -P. Shell expansions in that lookup are quoted.
- Add towncrier news fragments, cocogitto release config, release workflows, labels and issue and PR templates.
- Codec schema checks compare a fresh `capnp compile` with the checked-in
  request by decoded content, so capnp 1.0.1 and 1.4.0 both match. A list
  assigned to a group is skipped when capnp is older than 1.3.0, because
  that compiler aborts.
- Codegen parity skips a missing C++ compiler, pkg-config, or python3 only when `CI` is unset. When `CI` is set, a missing one fails the run.
- Float parsing tests give the strtod buffer dummy the target attribute.
  A bind(c) character dummy without that attribute lets points-to analysis
  fold two-argument c_associated to false at -O1 and above when the end
  pointer addresses the buffer.
- Float scanning drops a repeated index test. The surrounding length check already keeps the next character inside the token.
- Migrated Sphinx documentation to Org-mode only and updated GitHub Actions artifact pins.
- Share the codegen handle lookup, assert the method-first box name, and rewrap the implicit-parameter paragraph.
- The `test` CI job installs valgrind and `libc6-dbg`, so the `test_gate2`
  leak check runs rather than skipping.
- The bare-compiler test build stops before compiling when `test/tester.f90`
  uses a test module that is not in its source list. That list now includes
  the callback and membrane suites.
- The canonical-release and unloaded guard tests add `--coverage` when they
  link an instrumented `libcapnp.a`, so the coverage job builds them.
- The codegen round-trip drivers add `--coverage` when they link an instrumented `libcapnp.a`, so the coverage job builds them.
- When `CI` is set, a missing `capnp` binary or a missing dev schema fails the test run. When `CI` is unset, that gap skips.
- `test_gate2` prints skipped cases and exits 0, so `fpm test` no longer
  fails on a missing tool. A case skips only when a probe finds a tool or
  prerequisite missing; any command the case runs that fails exits 1.

### Changed

- A JSON `\u` escape is stored as one WTF-8 sequence per UTF-16 code unit,
  matching capnp 1.4.0. A high surrogate followed by a low surrogate is no
  longer folded into a single UTF-8 scalar.

### Fixed

- A redirect chain walks at most eight hops and forwards the last
  redirect, and a client deny copies `reject_reason` from
  `rpc_membrane_reason_policy_t`. ([#75](https://github.com/HaoZeke/capnp-fortran/issues/75))
- A `Resolve` for a promise import adopts a hosted cap, another promise, a
  local cap, or an exception. A reflected resolution after a call on the
  promise issues an embargo id. An unknown promise id is ignored.
  `CapDescriptor.none` and a `Resolve` for a settled import abort.
- A builder get of a struct or a struct list now widens an older object to the schema size by moving its pointer words onto the same children and clearing only the old body.
- A call whose results cap table cannot be flushed is answered with an
  exception Return. The flush drops the exports it added and frees the
  owned servers those exports introduced, and it frees owned servers
  that stayed unexported. An export from before the flush keeps its
  refcount.
- A capability whose interface extends a field's interface can be stored in that
  field, as in Cap'n Proto C++ 1.4.0. The generated client type of an interface
  with superclasses extends the client type of its first superclass, and
  interface field setters take `class(<iface>_client_t)`. `capnp_dyn_setp`
  checks a capability value that carries an interface id in `schema_id`: an
  interface that extends the field's is stored, and an unrelated interface is
  rejected with `CAPNP_ERR_KIND`, as C++ rejects it. A value without an
  interface id is stored as before.
- A generated group `_select` zeroes every data and pointer slot of the group,
  nested groups and inner union discriminants included, after it sets the
  discriminant, as the Cap'n Proto C++ 1.4.0 `init<Group>` accessor does.
  Bytes from the previous union member no longer show through the group.
- A membrane named by the hop-cap redirect is asked before the call
  proceeds. A repeated policy fails the call.
- A method parameter Box(T) keeps its own instantiation when Box(AnyPointer) is also used, so its kind accessors remain.
- A plain Box(AnyPointer) keeps the name box_any in either declaration order. A method parameter Box(T) takes the next instantiation name.
- A pointer default on a generic struct keeps the blob of the instantiation that owns it when a plain Box(AnyPointer) and a method parameter Box(T) share a spelling.
- A received Join, obsolete save, obsolete delete, or other unknown message is answered with Unimplemented, as in Cap'n Proto 1.4.0. The reply walks the message the way totalSize does and charges the read limit. A walk that returns adds that word count back, and words the walk charged beyond that count stay spent. The reply then copies the message with an empty cap table. If either step fails, the vat sends Abort with type failed and that step's reason, then stops the connection.
- A rejected dynamic write to a union member, such as an out-of-range integer
  or a value of the wrong type, now makes that member the active arm, as Cap'n
  Proto C++ 1.4.0 does. The rejected value is never stored, and the previous
  arm's data is left as it was.
- A revoked membrane still forwards a call when the policy returns a redirect capability, matching Cap'n Proto 1.4.0. A pass-through call fails with the revoke reason.
- A senderLoopback aimed at a capability this vat hosts aborts, because
  that object does not point back at the sender. An unknown export id
  aborts with the export-id reason. A receiverLoopback
  aborts unless its embargo id is one this vat issued. A provide disembargo
  is honoured only from the connection that arranged it. A question id
  already in use aborts and keeps the earlier export. Question ids past
  the 64 slot table are answered, and capabilities they published stay
  callable until Finish. A second Return aborts and keeps the first result.
  Releasing an unknown export, or more references than it holds, aborts
  and leaves the count unchanged.
- A stream window counts message bodies and, on a socket, follows the send buffer, allowing one message of slack.
- A successful dynamic write or init of a union member now writes only the
  discriminant and the new value, as Cap'n Proto C++ 1.4.0 does. The data and
  pointer slots of the previous arm keep their bits. `capnp_dyn_select` still
  zeroes the previous arm when it switches.
- A superclass client conversion whose name matches another symbol in the module takes a numeric suffix, as other generated names do.
- An incoming message already complete in the 8192-word read buffer is read once before the traversal walk, as in Cap'n Proto 1.4.0. Each read fills until the current estimate is in hand, accepts up to the remaining buffer space, and stops at the frame end so later bytes stay in the socket. Call and Return put that root read back. When an incomplete frame's estimate exceeds 4096 words, the remainder is read into its own buffer and skips that root read, so boundary-count lists under the limit echo instead of aborting. A Call's content is charged once per target object when read through any pointer, list, bulk, or copy accessor; `capnp_total_size` counts real object words and leaves zero-size list elements at zero words, matching Cap'n Proto 1.4.0 `targetSize`. A failed traversal charge leaves a null list of length zero and answers the call with the exception Return, while a handler that skips params leaves the list budget unspent.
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
- Answer-slot checks read a `Return.takeFromOtherQuestion` slot only after it is associated. Float scanning and general formatting read a character only while its index lies inside the string.
- Dynamic readers and generated code reject malformed messages before they
  read past a segment. List counts stay within the segment and traversal
  limit, matching Cap'n Proto C++ 1.4.0. Unknown list element types, invalid
  handles, and integers that do not fit a field report an error. Null struct
  pointers read as defaults, integer writes to float fields succeed, and
  clearing a group also clears the unions nested inside it.
- Float32 text matches capnp 1.4.0 on glibc: subnormals are printed with
  eight digits, an integer token `-0` decodes as +0, and a decimal
  literal is parsed as a double and then cast to float32. An integer
  token is converted to float32 in one rounding.
- Generated `has` for a union pointer arm returns false when `which()`
  names another arm. A pointer inside a group arm is absent when that arm
  is inactive, including a pointer of a union nested in the group.
- Generated `has` tests the pointer word. A non-null out-of-bounds or
  over-deep target stays present, and the following get reports the error.
- Generated getters for a union arm return `CAPNP_ERR_KIND` when `which()`
  names another arm. The check runs before the slot is read, for numeric,
  enum, and pointer arms. A scalar union getter takes an optional `err`.
  A field inside a group arm uses that arm's check. A union nested in the
  group keeps its own check as well.
- JSON union keys are applied in document order. An unknown discriminator
  does not select an arm, but a plain member key in the same object still
  does. A repeated known tag is rejected, and a void value accepts any
  payload. A flattened struct is reused for later keys in the same
  object, and a nested flattened union keeps the tag it already saw.
- Non-blocking connect flags are read from the host C library.
- Overwriting a pointer with a child of the object it points to keeps the
  child's data. The old object is cleared around the replacement.
- Pixi sets `CAPNP_FORTRAN_ROOT` to the repo root for the test task. The dev-schema probe reads that variable and, with it unset, uses `test/dev_schemas.sh` from the working directory.
- Reader pointer lookups store one cached copy of each defaulted field on the schema.
  `capnp_dyn_getp`, `capnp_dyn_get_any_struct`, and `capnp_dyn_get_any_list` take
  the schema as inout because of that cache. A routine that only holds the schema
  as in does not compile against them.
- Resolving a promise releases that promise import once the Resolve is
  applied, and dropping the client releases the replacement import.
- Schema probes read `CAPNP_PREFIX` first. With that unset, they resolve the capnp binary through symlinks. All three dev schemas must be present, so a partial install fails the probe.
- Sockets that `px_tcp_connect_host` and `px_tcp_accept` open have `TCP_NODELAY` set. Without it, Nagle's algorithm and the peer's delayed acknowledgement held each small RPC message for about 40 ms; a call answered by a C++ server took 82 ms on loopback and now takes 0.9 ms.
- Stream readers free the target message before reading, so a failed read
  leaves an empty message and no stale root from an earlier read.
- Stream readers take a reader options value (traversal budget and nesting
  limit) and builder messages take a builder options value (first segment
  size and allocation strategy). The defaults stay 8 Mi words, nesting 64,
  a 1024-word first segment, and doubling of later segments. A first
  segment above the segment cap is rejected, later segments stop at that
  cap, and packed input is not expanded past the traversal budget.
- Text and JSON strings, and hex or base64 data, are copied into one
  buffer. A buffer that cannot grow reports an allocation error.
- The adder schema fixture and its generated module match `schema/adder.capnp`.
- The kindset codegen golden includes input_stanza_payload_has, matching capnpc-fortran.
- `capnp_dyn_get_text` and `capnp_dyn_get_data` on a builder copy a non-empty
  schema default into a null Text or Data field, as Cap'n Proto C++ 1.4.0
  does, while a reader returns that default without writing it.
- `capnp_dyn_init_list` on a Text or Data field allocates a zeroed blob of `n`
  bytes and returns it as a byte list, as Cap'n Proto C++ 1.4.0 `init(field,
  size)` does. A Text blob has one more byte for its trailing NUL.
- `capnp_dyn_init_struct` and `capnp_dyn_init_list` select a union member
  before checking the field type, the size, the element schema or the
  allocation, as Cap'n Proto C++ 1.4.0 `init` does. A failed init therefore
  makes that member the active arm while storing nothing.
- `capnp_dyn_init_struct` initializes group and AnyPointer fields as Cap'n Proto
  C++ 1.4.0 `init` does. A group becomes the active arm, its discriminant-0 arm
  and non-union members are zeroed, and the struct handle is returned. An
  AnyPointer field is cleared and the returned handle is null. On a reader, a
  frozen view or a list handle, `capnp_dyn_init_struct` and `capnp_dyn_init_list`
  write nothing and return an error. A failed `capnp_dyn_init_struct` returns a
  null handle.
- `capnp_dyn_load` frees the partly built schema when a load fails, so a
  failed load leaves no segments or nodes behind.
- `capnp_dyn_load` returns `CAPNP_ERR_ARG` when a const, annotation, group,
  interface method, generic flag, or brand binding fails a Cap'n Proto C++
  1.4.0 `SchemaLoader` check for a node kind this library reads.
- `capnp_dyn_load` returns `CAPNP_ERR_ARG` when a struct field offset or union
  discriminant falls outside the data or pointer section, as Cap'n Proto C++
  1.4.0 `SchemaLoader` does.
- `capnp_dyn_load` returns `CAPNP_ERR_ARG` when a struct field, enumerant, or
  method codeOrder falls outside that member list.
- `capnp_dyn_load` returns `CAPNP_ERR_ARG` when field, enumerant, or method
  names repeat, or when code orders and explicit ordinals are not the sequence
  Cap'n Proto C++ 1.4.0 `SchemaLoader` requires. Names match when their lengths
  and bytes match.
- `capnp_dyn_set_capability` takes an optional interface id. A non-zero id
  is stored when that interface extends the field, as Cap'n Proto C++ 1.4.0
  `DynamicStruct::Builder::set` does. A mismatch returns `CAPNP_ERR_KIND`
  and does not store the capability. An absent or zero id is stored with
  no interface check.
- `capnp_dyn_set_data` stores the bytes in an AnyPointer field, as Cap'n Proto
  C++ 1.4.0 does.
- `capnp_dyn_set_f64` now writes integer fields, converting the way Cap'n Proto
  C++ 1.4.0 does: the value must be a whole number within the field's range, so
  2.0 stores 2 while 1.5, NaN and infinities return `CAPNP_ERR_ARG`. Enum and
  Bool fields still return `CAPNP_ERR_KIND`, as in C++.
- `capnp_dyn_set_text` accepts the same fields as Cap'n Proto C++ 1.4.0: an Enum
  field takes the enumerant with that exact name and returns `CAPNP_ERR_ARG` for
  an unknown one, a Data field stores the text bytes without the trailing NUL,
  and an AnyPointer field stores the text. `capnp_dyn_setp` stores a struct,
  list or capability in any AnyPointer field, whatever its declared constraint.
- `capnp_dyn_setp` accepts a group field, as Cap'n Proto C++ 1.4.0
  `DynamicStruct::Builder::set` does. The group becomes the active arm and is
  cleared, then the active union member of the value and each other member that
  has a value are copied into it. A null active Text, Data, List or struct
  member is written as its default, as C++ writes it. Pointers are deep copies,
  also within one message. A value of another struct type clears the group and
  returns `CAPNP_ERR_KIND`.
- `capnp_dyn_setp` copies a struct, text, data, or list that already
  lives in the destination message, as Cap'n Proto C++ 1.4.0
  `DynamicStruct::Builder::set` does. A later write through the source
  leaves the stored value unchanged.
- `capnp_dyn_setp` rejects a capability whose interface walk passes 64
  visits, as Cap'n Proto C++ 1.4.0 `InterfaceSchema::extends` does. The
  counter increments before the identity check.
- `capnp_dyn_setp` stores a struct, or a list of structs, written by an older
  or newer version of the schema, as Cap'n Proto C++ 1.4.0 does. It checks the
  type by id: `capnp_dyn_getp` stamps a struct with its id and a struct list
  with its element id, so a value of another struct type with the same layout
  is rejected with `CAPNP_ERR_KIND`, as C++ rejects it. A handle without an id
  is checked by layout as before.
- `capnpc-fortran` emits a Void constant as an integer parameter equal to 0.
- `capnpc-fortran` frees the command argument, request buffer, file
  name, and message on success and on every error exit, so a leak
  checker sees a clean run.
- `capnpc-fortran` maps a schema under a `capnp/` directory to a library
  module only when its file id matches a schema bundled with Cap'n Proto.
  A user schema at such a path gets its own module, and no generated shim
  takes the name of a module the library provides.
- `capnpc-fortran` output now matches Cap'n Proto C++ 1.4.0 for the schema
  features it used to mishandle. Minimum signed integers and text constants with
  control characters keep their values, and list defaults are copied into the
  builder and read through the field getter. Generic instantiations keep every
  binding, schemas with the same basename in different directories get separate
  modules, and servers receive the call context and dispatch inherited interface
  ids. Annotations, `Data` annotations and typed `AnyPointer` fields are emitted. Schemas that
  import each other compile when both declare interfaces or `AnyPointer` fields,
  because `any_struct_t`, `any_list_t` and `capability_client_t` now come from
  the `capnp_any` module under private aliases. Same-named annotations from different files get distinct
  parameters, long text literals wrap, and a generic interface may extend a plain
  one.
  Imported names that the importing module declares itself are renamed on use,
  annotation constants never repeat another name of the module, overridden
  methods get distinct bindings, generated lines wrap at 132 columns, and
  stream procedure names fit 63 characters.
  Renamed imports are renamed at every use, helper procedure names stay clear of
  annotation constants, diamond import graphs generate in linear time, and generic
  arguments that are themselves instantiations stay distinct, including two
  imported types of the same name. The `rpc_capnp` symbols, names an importer
  re-exports and private helpers no longer meet the names of imported schemas. A
  schema in a directory gets a module named from its path, so a run on one file
  and a run on all of them agree, and a module of the plain basename re-exports
  it while that name is free.
  Schemas that compile one file at a time still do. Names written for generic
  interface instances and for annotation constants carry the module name, and a
  module imported only for them is read with `use ..., only:`, so two files never
  declare or import one name twice.
  Annotation value constants carry the module tag, the `rpc_capnp` symbols are
  private aliases, and a generated procedure that shares a name with a constant
  of the module is renamed, so none of them meets an imported name.
  Generic instantiations keep the names they had, such as `box_box_t`, and only
  an instantiation that would repeat a taken name is spelled out in full.
- `capnpc-fortran` writes the most negative integer of each kind as a
  literal the compiler accepts, for file ids, constants and float bit
  patterns in annotations.
- `capnpf --version` prints the package version.
- `capnpf decode`, `convert`, and `encode` exit 1 when stdout cannot be
  written. The help and version options, and text eval, exit 0 in that
  case. JSON, binary, and packed eval exit 1. A write interrupted by a
  signal is retried.
- `capnpf` compiles a wrapper for the requested type when `schema-request` is absent, so an unused broken declaration no longer rejects that type.
- `capnpf` keeps flat input sizes and offsets in 64-bit integers, so input
  above 2 GiB no longer overflows a default integer.
- `capnpf` quotes the standard include path, resolves `capnp` symlinks with `readlink` and `cd -P`, and falls back to that path when `CAPNP_PREFIX/include` is missing.
- `fpm test` skips live schema comparisons when the installed `capnp` has no standard schemas.
- `rpc_ctx_export_cap` accepts `owned=.true.` for a server this vat
  allocated. The export table frees that server when its refcount
  reaches zero, and `rpc_conn_close` drops every export the peer will
  not Release. A server is not freed while its `dispatch` is running;
  the free runs once after that call returns.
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

- Reader framing, traversal accounting, pointer resolution, canonical form,
  packed boundaries, and list-depth checks now match Cap'n Proto C++ edge
  cases more closely. This includes empty flat arrays, empty stream files,
  large flat segment tables, 511-segment stream limits, far-pointer landing
  pads, malformed capability pointers, and zero-size lists.
- A list longer than `2^29-1` elements is rejected, and a composite list
  count is read as unsigned.
- Replacing or copying pointers now clears prior storage safely, including
  cross-message copy failures and cyclic far-pointer chains.
- RPC framing applies `AsyncMessageReader` segment and traversal limits before
  allocation, rejects negative traversal limits, and leaves invalid frames
  unread. POSIX reads retry after `EINTR`.
- The emitter's identifier hash no longer relies on signed 64-bit overflow,
  which UBSan aborts on for long schema names. It computes the same
  two's-complement value from 32-bit halves, so generated names stay the same.
- `capnpc-fortran` frees its request buffer and file name before exit, so
  LeakSanitizer builds of the plugin run clean.
- Zero-copy Text and Data views associate through the segment byte pointer,
  preserving the Fortran pointer-target invariant across compilers.
- RPC capability-table lengths convert explicitly to the loop-index kind, and
  dead temporaries no longer obscure the handoff path.
- Missing optional c-capnproto/cmocka golden dependencies do not bypass the
  independent live capnp-C++ RPC interop target.
- The golden-master C harness is clean under strict compiler warnings.

### Changed

- Release validation checks that the fpm, Meson, CMake, citation, and Sphinx
  versions match the release tag before publication.

## [0.3.1] - 2026-08-15

### Fixed

- The meson install is complete enough to use. It shipped a static
  library and a `.pc` file and nothing else: no `.mod` files, so a
  consumer could not `use capnp` at all, and no `capnpc-fortran`. The
  build was written for the subproject case, where meson tracks the
  module directory itself and the gap does not show. Now a shared
  library by default, the modules installed to
  `include/capnp-fortran`, and the schema plugin installed beside them.
  Found while packaging for conda-forge.

## [0.3.0] - 2026-08-15

The release to depend on. 0.2.1 through 0.2.4 were four patch tags cut in
one afternoon while WrapDB's matrix found real portability bugs, and one
of them (0.2.3) describes itself as 0.2.2. This supersedes the lot; their
fixes are all in here.

- 0.2.1: sphinx release string lockstep
- 0.2.2: `cmocka` lookup pinned to pkg-config, so an optional test
  dependency cannot reach the CMake lookup and fail a build run with
  `--fatal-meson-warnings`
- 0.2.3: RPC slots cleared field by field, since flang rejects an empty
  structure constructor whose derived-type component it will not default
  initialise
- 0.2.4: version strings, which 0.2.3 left behind

## [0.2.4] - 2026-08-15

### Fixed

- Version strings across the build files, which v0.2.3 left at 0.2.2.
  That tag carries the flang fix below and describes itself as the
  release before it; use this one.

## [0.2.3] - 2026-08-15

### Fixed

- The RPC question and answer slots are cleared field by field rather
  than by an empty structure constructor. A component of derived type is
  where compilers disagree about whether default initialisation carries
  through: flang rejects `rpc_question_slot_t()` for lacking a value for
  `retmsg`, where gfortran accepts it. Found by WrapDB's MSYS2 CLANG64
  and CLANGARM64 runners, which have no gfortran and build with flang.

## [0.2.2] - 2026-08-15

### Fixed

- The optional `cmocka` lookup is pinned to pkg-config. Left to try
  every method it reaches the CMake one, which warns about the toolchain
  state wherever CMake cannot probe the compilers, and a consumer
  building with `--fatal-meson-warnings` then fails on a dependency this
  project does not need. Found by WrapDB's CI on Alpine, MSYS2 and MSVC.

## [0.2.1] - 2026-08-15

### Fixed

- The Sphinx release string is back in lockstep with `fpm.toml`. v0.2.0
  was tagged one commit early and its tree fails the repo's own check.

## [0.2.0] - 2026-08-15

RPC levels 1 through 4, with level 3 over a network layer this family
defines, and packaging for CMake, meson and pkg-config consumers.

### Added

- RPC level 3, both halves. `Provide` holds a capability under the
  recipient's nonce and `Accept` claims it; an `Accept` with `embargo`
  waits for `Disembargo` with `context.provide`. A `thirdPartyHosted`
  CapDescriptor records an introduction, handed over by
  `rpc_pending_introductions` and finished by `rpc_introduction_done`,
  which releases the vine. `rpc_provide_send`, `rpc_accept_send` and
  `rpc_disembargo_provide_send` are the introducer's side.
- `schema/rpc-threeparty.capnp`, the network layer that names a third
  vat, shared verbatim with c-capnproto, capnp-janet and capnp-ts.
  `rpc.capnp` leaves those ids to the network, and `rpc-twoparty.capnp`
  declares them empty because a two-party connection has no third to
  name. A vat speaks one layer or the other, not both.
- `rpc_conn_set_vat`: level 3 arrangements belong to a vat rather than a
  connection, since a handoff is made on one and claimed on another.
- Level 3 goldens the reference `capnp` CLI encodes
  (`test/fixtures/rpc-{provide,accept,introduce}.bin`), regenerated and
  verified by `scripts/gen-rpc-frames.sh`.

### Changed

- Sphinx RST is generated from `docs/orgmode/` at build time and is no
  longer tracked. Edit-this-page points at the org files.

### Fixed

- Packed `0xff` extra words follow the C++ / c-capnproto 0.3.0 rule:
  keep a following word when it has fewer than two zero bytes. AddressBook
  packed bytes match `capnp convert binary:packed`.

### Added

- Schema-order AddressBook encode memcmp against
  `test/fixtures/addressbook.bin` and packed against
  `addressbook.packed.bin`.
- Empty struct encodes as B=-1 (`0xFFFFFFFC`), not a null pointer.

## [0.1.1] — 2026-07-09

Quality and packaging track after the first public release.

### Added

- **Testing**: [test-drive](https://github.com/fortran-lang/test-drive) (fortran-lang)
  as an fpm `dev-dependency`; all fpm unit suites under `test/test_*.f90` plus
  `test/tester.f90` (wire, addressbook, parity, RPC, …). cmocka remains for
  the C interop golden-master tier only.
- **Coverage**: `scripts/coverage.sh` and `pixi run -e coverage coverage`
  (gfortran `--coverage` + matching `gcov`; LCOV/Cobertura/HTML under
  `coverage-report/`). CI posts artifact + job summary + sticky PR comment
  (artifact + PR comment; Codecov free for public repos when `CODECOV_TOKEN` is set).
- **CMake**: top-level `CMakeLists.txt` builds the runtime as
  `capnp_fortran::capnp_fortran` (static by default) for `FetchContent` /
  `add_subdirectory` consumers — deliberately *not* `CapnProto::capnp` /
  `find_package(CapnProto)`, which belong to Cap'n Proto C++. Options use
  `CAPNP_FORTRAN_*` (not `CAPNP_*`). Optional `capnpc-fortran` plugin, shared
  library, and `find_package(capnp_fortran)` install config. Smoke tree under
  `cmake/fetchcontent_smoke/`. Fortran modules remain `use capnp`.

### Fixed

- **capnpc-fortran**: full accessor identifiers (field path + suffix) are
  clamped to Fortran's 63-character limit via deterministic `head_hash_tail`
  compression (`ident_fit`). Previously only node names were shortened, so
  long CPMD-style field paths failed to compile (e.g.
  `..._couplings_finite_difference_displacement_get`).
- **capnpc-fortran**: enum enumerant constants now end with `_E` so they
  cannot collide with field accessors under case-insensitive Fortran
  (e.g. nested `enum Kind { set @1; }` produced `…_KIND_SET` which clashed
  with `…_kind_set`). Call sites of generated enum constants need the `_E`
  suffix (breaking for generated code consumers).

## [0.1.0] — 2026-07-08

First public release: a native modern-Fortran (F2018) Cap'n Proto stack
(wire runtime, packed and canonical codecs, `capnpc-fortran` schema plugin,
optional C ABI, and two-party RPC).

### Added

#### Wire runtime

- Struct, list, far, double-far, and capability pointer codecs
- Growable multi-segment arena with traversal and nested depth guards
- Default-XOR field access; Text/Data; primitive, bit, pointer, and composite lists
- Schema-evolution list upgrade/downgrade views (Cap'n Proto C++ semantics)
- Deep copy between messages; cross-message `capnp_setp` clone
- Orphans (disown/adopt); zero-copy segment and Text/Data views
- Stream segment-table framing; whole-buffer and incremental packed codecs
- File helpers; multi-message packed stream reads
- Canonical form with byte-parity against `capnp convert binary:canonical`
- `capnp_total_size` word accounting

#### Schema compiler (`capnpc-fortran`)

- Self-hosted `capnp compile -o` plugin reading `CodeGeneratorRequest`
- Per-schema-file modules: handles, accessors, defaults (including pointer-valued constants as blobs)
- Enums, constants, unions/groups (tag constants), cross-file imports
- `List(Text)` / `List(Data)` element helpers; anyPointer
- Typed interface client stubs and server base types
- Brand-resolved generic instantiations (including nested and list positions)

#### C ABI and interop

- `bind(c)` surface (`capnp_cabi`) aligned with common `capn_*` entry points
- cmocka golden-master tier against vendored [c-capnproto](https://github.com/opensourcerouting/c-capnproto)
- Fixture interop with the official `capnp` encode/decode tool

#### RPC

- Level 1 two-party vat: questions/answers, imports/exports, bootstrap
- POSIX socket transport via `iso_c_binding` (no C sources in the core)
- Promise pipelining; embargo (Disembargo) echo; capability tables
- Level 2 persistence hooks; unimplemented handling for higher levels
- Streaming / flow-control hooks and typed generated RPC clients
- Optional live peer test against capnp-C++ EzRpc when the interop feature is built

#### Dynamic reflection

- SchemaLoader-style dynamic API (`capnp_dynamic`): load CGR, find fields, get/set, named union `which`

#### Tooling and docs

- fpm package `capnp` with executable `capnpc-fortran`
- pixi environments for default, interop, and docs
- GitHub Actions workflows (fpm suite, codegen drift, self-host smoke, interop, big-endian s390x)
- Strict Fortran 2018 conformance script (`scripts/std-check.sh`)
- Sphinx documentation (tutorial, architecture, RPC, interop, API reference)
- README features, parity table, and install/tutorial

### Notes

- Supported development platform for this release: little-endian x86_64 Linux (gfortran).
  A big-endian (s390x) workflow is provided; confirm on your CI after clone.
- Optional C++ RPC peer and cmocka golden master require the `interop` pixi environment
  and system Cap'n Proto / C++ tooling as documented under `interop/`.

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

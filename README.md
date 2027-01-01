# capnp-fortran

[![codecov](https://codecov.io/gh/HaoZeke/capnp-fortran/graph/badge.svg)](https://codecov.io/gh/HaoZeke/capnp-fortran)
[![Cap'n Proto: capnp-fortran](https://capnp-fortran.rgoswami.me/capnp-fortran-shield.svg)](https://capnp-fortran.rgoswami.me/)
[![Mapped on SciMap](https://scimap.rgoswami.me/scimap-shield.svg)](https://scimap.rgoswami.me/#repo=capnp-fortran)
[![Cite with OokCite](https://ookcite.turtletech.us/ookcite-shield.svg)](https://capnp-fortran.rgoswami.me/citing.html)

A native Fortran 2018 implementation of [Cap'n Proto](https://capnproto.org)
serialization. It provides the wire format runtime, stream framing, the packed codec,
canonicalization, and a `capnpc-fortran` schema compiler backend. No C
library implements the wire format. The kinds come from `iso_fortran_env`.
The optional C API uses `iso_c_binding`.

Documentation: **https://capnp-fortran.rgoswami.me** (Sphinx site; sources under `docs/`).
Local docs: `pixi run -e docs docs`. Install detail: [docs/orgmode/install.org](docs/orgmode/install.org). Contributing: [CONTRIBUTING.md](CONTRIBUTING.md). Security: [SECURITY.md](SECURITY.md). Linkcheck: `pixi run -e docs linkcheck` (needs `lychee` on PATH). Hooks: `prek install` then `prek run -a` (config in `prek.toml`; version bumps via `python3 scripts/cog_bump.py`).

## Install

You need a Fortran 2018 compiler and [fpm](https://fpm.fortran-lang.org) 0.13 or newer.
gfortran builds this tree and runs the tests.
LFortran 0.71.0 runs the suite with the 3 flags below.
LLVM flang 18.1.3 does not lower a polymorphic procedure, so that compiler uses `rpc_server_bind`.
The sections below name each driver.
fpm's default compiler is gfortran.
`--compiler` selects another one, and `FPM_FC` sets the same choice.

`pixi.toml` pins gfortran 13 or newer, fpm, fypp, and the `capnp` tool on linux-64. Install [Pixi](https://pixi.sh/latest/installation/) when it is not on `PATH`:

```console
$ curl -fsSL https://pixi.sh/install.sh | bash
$ export PATH="$HOME/.pixi/bin:$PATH"
$ pixi install
$ pixi run build
$ pixi run test < /dev/null
```

Redirect standard input from `/dev/null` on that test.
`plugin-release` runs `capnpc-fortran` with 1 nonexistent path.
The plugin then reads `/dev/stdin`.
An open terminal keeps that read waiting.

`pixi shell` puts `gfortran`, `fpm`, and `capnp` on `PATH` for the example below.

gfortran, with the tools already on `PATH`:

```console
$ fpm build
$ fpm test < /dev/null
```

The `< /dev/null` is the same redirect as above.

LLVM flang. Ubuntu 24.04 installs flang 18.1.3 as `flang-new`.
The package named `flang` does not put a program named `flang` on `PATH`.
fpm 0.13.0 classifies `flang` and `flang-new` as LLVM flang, then executes the name you pass.

```console
$ fpm test --compiler flang-new < /dev/null
```

flang 18.1.3 does not lower a polymorphic procedure, so this tree calls `rpc_server_bind` for that compiler.
flang 20 calls type-bound `dispatch` when `dispatch_fp` is null.
A flang build writes module files under `build/flang-new_*` or `build/flang_*`.
A later `fpm test` runs cases that search `build`.
`canonical-release` exits 1 on `capnp_arena.mod` under `build/flang-new_*`.
`unloaded-guard` and `json-unloaded-guard` exit 1 on `capnp.mod` there.
8 codegen cases compile with `-I` on the directory of the newest `capnp.mod` and exit 1 on that file.
4 of the cases are `codegen-suffix-clamp`, `codegen-long-annotation-text`, `codegen-void-const`, and `codegen-implicit-roundtrip`.
4 more cases are `codegen-box-default`, `codegen-box-const`, `codegen-box-any-tag`, and `codegen-rpc-name`.
gfortran reports that the file is not a GNU Fortran module file.
Remove `build/flang-new_*` and `build/flang_*` before that test.

LFortran. The 3 flags are required. Redirect standard input from `/dev/null`.

```console
$ fpm test --compiler lfortran --flag "--separate-compilation --cpp --realloc-lhs-arrays" < /dev/null
```

LFortran 0.71.0 runs that command to the end of the suite.
The run writes `build/lfortran_*`, including module files gfortran cannot read.
`canonical-release` uses the directory of the newest `capnp_canonical.mod`.
gfortran opens `capnp_arena.mod` there and stops because the file is not a GNU Fortran module file.
Remove `build/flang-new_*`, `build/flang_*`, and `build/lfortran_*` before the gfortran suite.

```console
$ rm -rf build/flang-new_* build/flang_* build/lfortran_*
$ fpm test < /dev/null
```

`--separate-compilation` writes 1 object per file so fpm can link them. `--cpp` preprocesses the `.F90` sources: `src/capnp_endian.F90` (`#ifdef __OPTIMIZE__`), `src/capnp_arena.F90`, `src/capnp_message.F90`, and `src/capnp_rpc.F90`. `--realloc-lhs-arrays` reallocates allocatable arrays and deferred-length characters on assignment. `< /dev/null` closes standard input so an LFortran invocation that reads a program from the terminal does not wait. Flag-by-flag notes, Meson, CMake, and pkg-config are in the [install page](docs/orgmode/install.org).

Live codec and codegen comparisons need the standard schemas beside `capnp` (`include/capnp/compat/json.capnp`) and, for the C++ parity cases, `capnp.pc`, `g++`, `pkg-config`, and `python3`. Debian and Ubuntu put the compiler in `capnproto` and those schemas plus `capnp.pc` in `libcapnp-dev`:

```console
$ sudo apt install gfortran g++ pkg-config python3 capnproto libcapnp-dev
```

Without the schemas, comparisons that import them are skipped and `fpm test` exits 0.

To depend on this package, name the git source and the tag `v0.6.0` in your `fpm.toml`.
The package name is `capnp`.
`fortran-lang/fpm-registry` has merges through 20 December 2026.
The default branch tip `a7188fe4809167f9db01e8b2e79b7557233d4710` adds dseams releases through 2.19.0.
`registry.toml` has no `capnp` table, so a registry name is not available to depend on.

```toml
[dependencies]
capnp = { git = "https://github.com/HaoZeke/capnp-fortran", tag = "v0.6.0" }
```

Then `use capnp`.

### Meson subproject

Add `subprojects/capnp-fortran.wrap`:

```ini
[wrap-git]
url = https://github.com/HaoZeke/capnp-fortran.git
revision = v0.6.0
```

```meson
capnp_fortran_dep = dependency(
  'capnp-fortran',
  fallback: ['capnp-fortran', 'capnp_fortran_dep'],
)
executable('myapp', 'myapp.f90', dependencies: capnp_fortran_dep)
```

Meson installs `.mod` files under `include/capnp-fortran`.

Meson does not recognize LFortran.
Point `FC` at `scripts/meson-lfortran` when Meson builds this project with LFortran.
That driver answers Meson's GNU Fortran probes and calls LFortran.
`CAPNP_LFORTRAN` names the LFortran executable when it is not `lfortran` on `PATH`.

### CMake / FetchContent

Official Cap'n Proto C++ uses `find_package(CapnProto)` and `CapnProto::capnp`. This port uses a different CMake package so the two can link in one tree. Fortran code still does `use capnp`. The CMake target is `capnp_fortran::capnp_fortran`.

```cmake
include(FetchContent)
FetchContent_Declare(
  capnp_fortran
  GIT_REPOSITORY https://github.com/HaoZeke/capnp-fortran.git
  GIT_TAG        v0.6.0
)
FetchContent_MakeAvailable(capnp_fortran)
target_link_libraries(myapp PRIVATE capnp_fortran::capnp_fortran)
```

Standalone, with the compiler you want:

```console
$ cmake -S . -B build-cmake -DCMAKE_BUILD_TYPE=Release -DCMAKE_Fortran_COMPILER=gfortran
$ cmake --build build-cmake
$ cmake -S . -B build-flang -DCMAKE_BUILD_TYPE=Release -DCMAKE_Fortran_COMPILER=flang-new
$ cmake --build build-flang
```

CMake passes `-std=f2018` when the compiler id is GNU, LLVMFlang, or Flang.
It passes `-ffree-line-length-none` only when the id is GNU.
LFortran's executable name selects `--separate-compilation`, `--cpp`, and `--realloc-lhs-arrays`.
Those module files are written into `fortran_mods`, and the LFortran tools build with `BUILD_WITH_INSTALL_RPATH`.

`CAPNP_FORTRAN_BUILD_PLUGIN` defaults to ON for a top-level build and OFF under FetchContent. `CAPNP_FORTRAN_BUILD_SHARED` and `CAPNP_FORTRAN_INSTALL` are the other two options. CMake installs `.mod` files under `include/capnp_fortran` (with `_` rather than `-`). That directory name differs from the Meson directory `include/capnp-fortran`.

## Example

Build the library, compile `schema/addressbook.capnp` with `capnpc-fortran`,
then compile [docs/examples/readme_roundtrip.f90](docs/examples/readme_roundtrip.f90) against `libcapnp.a`.
fpm puts the plugin, the `.mod` files, and the archive in different `build/<compiler>_<hash>/` directories.
`fpm build --compiler flang-new` writes 1 more `capnp.mod`.
`find` with `-quit` returns 1 file, and that file can be the flang-new module.
`gfortran` then stops because the module is not a GNU Fortran module file.
The commands pass the gfortran directories.
`--src-prefix=schema` writes `addressbook_capnp.f90` in the output directory instead of under `schema/`.

The commands below use GNU find. Run them from the repository root, with `fpm`, `gfortran`, and `capnp` on `PATH` (`pixi shell` does that).

```console
$ fpm build
$ plugin=$(find build/gfortran_* -type f -name capnpc-fortran -print -quit)
$ mod=$(dirname "$(find build/gfortran_* -name capnp.mod -print -quit)")
$ lib=$(find build/gfortran_* -name libcapnp.a -print -quit)
$ out=$(mktemp -d)
$ capnp compile --src-prefix=schema -o"$plugin:$out" schema/addressbook.capnp
$ gfortran -std=f2018 -ffree-line-length-none -I"$out" -I"$mod" -J"$out" \
    "$out/addressbook_capnp.f90" docs/examples/readme_roundtrip.f90 \
    "$lib" -o "$out/readme"
$ "$out/readme"
```

`-I"$out"` is listed before `-I"$mod"`, and `-J"$out"` writes `addressbook_capnp.mod` under the temporary directory.
After `fpm test`, the directory containing `capnp.mod` also contains `addressbook_capnp`.
That module's procedures are in `schema__addressbook_capnp`.
With only `-I"$mod"`, the link fails on those symbols.

The program prints `Alice`.

```fortran
program readme_roundtrip
   use capnp
   use addressbook_capnp
   implicit none
   type(capnp_message_t), target :: msg, rmsg
   type(address_book_t) :: book
   type(person_t) :: alice
   type(capnp_ptr_t) :: people
   integer(int8), allocatable :: bytes(:)
   character(len=:), allocatable :: name
   integer :: err

   call capnp_message_init_builder(msg, err)
   if (err /= CAPNP_OK) error stop err
   book = address_book_new_root(msg, err)
   if (err /= CAPNP_OK) error stop err
   people = address_book_people_init(book, 1_int64, err)
   if (err /= CAPNP_OK) error stop err
   if (capnp_list_len(people) /= 1_int64) error stop 'people'
   alice = address_book_people_get_elem(book, 0, err)
   if (err /= CAPNP_OK) error stop err
   call person_id_set(alice, 123_int64, err)
   if (err /= CAPNP_OK) error stop err
   call person_name_set(alice, 'Alice', err)
   if (err /= CAPNP_OK) error stop err
   call capnp_serialize_bytes(msg, bytes, err)
   if (err /= CAPNP_OK) error stop err

   call capnp_deserialize_bytes(bytes, rmsg, err)
   if (err /= CAPNP_OK) error stop err
   book = address_book_read_root(rmsg, err)
   if (err /= CAPNP_OK) error stop err
   alice = address_book_people_get_elem(book, 0, err)
   if (err /= CAPNP_OK) error stop err
   call person_name_get(alice, name, err)
   if (err /= CAPNP_OK) error stop err
   if (name /= 'Alice') error stop name
   print '(a)', name
end program readme_roundtrip
```

`use capnp` provides `capnp_message_t`, `int8`, `int64`, `CAPNP_OK`, and `capnp_list_len`. The message variables carry `target` since a handle stores a pointer to its message. Each fallible call returns `err`. `CAPNP_OK` is 0.

## Features

- Full wire-format runtime: struct/list/far/double-far/capability pointers,
  growable segment arena, default-XOR field access, Text/Data, primitive,
  bit, pointer, and composite lists, traversal and depth guards.
- Schema-evolution semantics matching the C++ implementation: reads past a
  struct's data section return defaults, primitive lists upgrade to struct
  views (element as field `@0`), composite lists downgrade to primitive or
  pointer views.
- Deep copy between messages; cross-message `capnp_setp` clones, as C++
  `set()` does.
- Serialization: stream segment table, whole-buffer packed codec,
  incremental pack and unpack for chunked I/O, zero-copy segment and
  Text/Data views, orphans (disown/adopt), file helpers.
- Canonical form (`capnp convert binary:canonical` byte-parity, verified in
  the test suite).
- `capnpc-fortran`: a `capnp compile -o` plugin, self-hosted on this runtime.
  It reads `CodeGeneratorRequest` with accessors written in this runtime, as capnpc-c does.
  It writes 1 module per schema file: handle
  types, accessors with scalar defaults, Text/Data/struct/list pointer
  defaults embedded as blobs, enums, constants, unions and groups,
  cross-file imports, schema annotations, `List(Text)`/`List(Data)` element
  helpers, anyPointer.
- Text format and JSON codecs (`capnp_text`, `capnp_json`) and `capnpf`
  for encode, decode, convert, and eval.
- A `bind(c)` module (`capnp_cabi`) and a cmocka golden-master tier that
  builds identical messages with this runtime and with
  [c-capnproto](https://github.com/HaoZeke/c-capnproto), comparing
  wire bytes (see `interop/README.md`).
- RPC level 1: two-party vat over a POSIX socket transport
  and caller-supplied byte streams (`capnp_rpc`, `capnp_posix`,
  `capnp_rpc_transport`), cap tables,
  promise pipelining, embargo echo (same-process fpm suite), and level 2
  `Persistent<SturdyRef, Owner>.save` calls; bootstrap,
  pipelined/settled calls and `Persistent.save` with a restore are also
  protocol-tested against a running capnp-C++ peer when that interop tier is built.
- RPC level 4: a received `Join` is answered with `Unimplemented`, as in
  Cap'n Proto 1.6.1. `rpc_join_send` still emits a Join set.

## Parity

Feature coverage against the two reference serialization implementations,
capnp-c ([c-capnproto](https://github.com/HaoZeke/c-capnproto))
and capnp-C++:

| Feature | capnp-c | capnp-C++ | capnp-fortran |
|---------|---------|-----------|---------------|
| Wire format read/write (all pointer kinds) | yes | yes | yes |
| Stream framing | yes | yes | yes (caller-supplied byte stream, fd and socketpair adapters) |
| Packed codec | yes | yes | yes, plus incremental pack/unpack |
| Zero-copy reads from a caller buffer | yes | yes | yes (`capnp_deserialize_view`, `capnp_get_data_view`) |
| Traversal and depth limits | yes (0.2+) | yes | yes |
| Schema-evolution reads (defaults past end, list up/downgrades) | partial | yes | yes |
| Deep copy / cross-message set | no | yes | yes |
| Orphans (disown/adopt) | no | yes | yes |
| Canonical form | yes (0.3.0) | yes | yes (byte-parity tested) |
| Code generator plugin (`capnp compile -o`) | yes | yes | yes (`capnpc-fortran`) |
| Generated: unions, groups, defaults, imports, constants incl. pointer-valued | yes | yes | yes |
| Generated annotations and reflection metadata | no | yes | partial (annotation constants only) |
| Capability pointers on the wire | yes | yes | yes |
| RPC level 1 (calls, cap tables, promise pipelining, embargo echo) | no | yes | yes (`capnp_rpc`, two-party) |
| RPC level 2 (`Persistent.save`) | no | partial | yes (`rpc_persistent_save_begin` / `_wait`, app-defined SturdyRef and Owner) |
| RPC level 3 (three-party: `Provide`/`Accept`, vines, embargo) | no | no | yes (`rpc-threeparty.capnp`, VatId dialing, a 3-vat TCP handoff) |
| RPC level 4 (`Join`, reference equality) | no | no | sender emits Join; a received Join is answered with Unimplemented, as in 1.6.1 |
| `-> stream` flow control and cancellation | no | yes | yes (`rpc_stream_t`, windowed, Finish cancellation) |
| Capability membranes | no | yes | partial (call checks, redirect, shared revocation, recursive result caps, unwrap on return) |
| Typed interface stubs in generated code | no | yes | partial (`*_begin`/`*_wait` client helpers, typed `*_server_t` with 1 `c_funptr` per method, superclass `*_as_<S>` conversions) |
| Generics in generated code | no | yes | partial (brand-resolved instantiations; an unbound parameter stays AnyPointer) |
| Dynamic reflection API | no | yes | partial (named scalars, text, data, lists, structs, unions, brands, capability indexes, and annotation reads; no method calls and no orphan adopt/disown) |
| Text format (`capnp decode` / `encode`) | no | yes | yes (`capnp_text`) |
| JSON codec (`capnp/compat/json.h` defaults) | no | yes | yes (`capnp_json`, `$Json.name` / flatten / discriminator / base64 / hex) |
| `capnp` encode, decode, convert, eval | no | yes | yes (`capnpf`) |

The RPC tier is protocol-tested against a running capnp-C++ (`libcapnp-rpc`)
peer in the interop suite: the Fortran vat bootstraps an `EzRpcServer`
over TCP and calls it, pipelined and settled. It also calls
`Persistent.save` on a C++ vat, restores the saved reference, and checks
that each step matches the C++ client.

`rpc_byte_stream_t` is the transport boundary used by RPC connections.
Applications can implement its exact-read, exact-write, readiness, and
close bindings for another stream. `rpc_fd_stream_t` adapts an existing
descriptor, and `rpc_socketpair_streams` creates an owned loopback pair.
TCP remains an adapter choice rather than a requirement of the RPC
core. TLS can be supplied by a stream implementation; the library does
not impose a TLS stack or certificate policy.

Level 2 follows `capnp/persistent.capnp`: `rpc_persistent_save_begin`
sends `Persistent<AnyPointer, AnyPointer>.save`, including the optional
`SaveParams.sealFor` owner, and `rpc_persistent_save_wait` returns
`SaveResults.sturdyRef`. Both values are realm-defined. Capnp-C++ does
not define a universal restoration protocol or token format, so
restoring a SturdyRef remains an application service rather than an RPC
runtime operation in both implementations.

Level 3 is three-party introduction. `rpc.capnp` leaves `ProvisionId`,
`RecipientId` and `ThirdPartyCapId` as `AnyPointer` for the network layer
to define, and `rpc-twoparty.capnp` declares them empty, "never used,
because there is no third party". Defining them is the network layer's
job, so this family includes one: `schema/rpc-threeparty.capnp`, shared
verbatim by all four ports, names a vat by host and port and keys a
handoff by a nonce.

Alice has a capability that Bob hosts. She sends Bob
`Provide{target, recipient = RecipientId{carol, nonce}}` and sends Carol
the host, the port, and the nonce. Carol sends Bob
`Accept{ProvisionId{nonce}}` and gets the capability back in the Return.
The nonce is the arrangement. Bob can give Carol the capability without
a claim from Carol about which vat sent her. The nonce can be accepted
once. A nonce that can be accepted again would let a later caller who
learned it take the capability again.

A handoff is arranged on one connection and claimed on another, so the
arrangement belongs to the vat rather than the connection:
`rpc_conn_set_vat` shares it between a vat's connections, and it stores
the capability rather than an export id, since ids are per-connection.
`test/test_rpc_handoff.f90` runs the whole flow across three vats.
Connections given no vat get one to themselves, matching a
two-party deployment.

Hosting and receiving are both implemented. Hosting is `Provide` and
`Accept`, above. Receiving is the `thirdPartyHosted` CapDescriptor: a
payload can name a capability in a third vat and include a
vine, an ordinary import through the introducer, so calls work before
`Accept` returns that capability. The spec defines that behavior for a
receiver that cannot reach a third party, and the vine must not be
released until `Accept` has returned the capability. `rpc_pending_introductions` exposes
the network-layer VatId, `rpc_introduction_dial` opens its numeric IPv4
address, and `rpc_introduction_done` releases the vine after a successful
`Accept`. With a null `dial_allow` the introduction is refused, so a peer
cannot choose the address that gets connected. Applications using DNS
or a directory can resolve the VatId before supplying their own
connection adapter, and a `dial_allow` that sets allow true is what permits
`rpc_introduction_dial` to connect. A connection keeps at most
`MAXINTRO_HELD` introductions; past that a descriptor is only its vine,
as in Cap'n Proto C++, and a vine from call params is released once the
call is answered.

`Accept.embargo` is applied: an embargoed Accept claims the capability
but is not answered until the introducer sends `Disembargo` with
`context.provide` naming its own Provide question. Answering sooner
would let a call sent directly to this vat overtake one that has not
returned through the introducer.

The inbound answer array has 64 slots. A question id of 64 or higher
is stored in the overflow map and is still answered, and the answer,
including any capability it published, is kept until Finish. A question id already in use aborts
the connection rather than replacing the earlier answer. A Call with such an id first gets the
Return C++ 1.6.1 sends for it: `canceled`, `resultsSentElsewhere` for `sendResultsTo` yourself,
or none with `onlyPromisePipeline`. A second
Return for a question that already has one aborts with
`Duplicate Return.`. `sendResultsTo` yourself runs the call, stores the
results, and returns `resultsSentElsewhere`; a later return that takes
from that question returns them. A take from any other answer aborts.
A third party tail call aborts the connection. A `Resolve` for a
promise import adopts the replacement. When that replacement is a
capability this vat hosts and the promise has been called, the vat
sends `Disembargo` with `senderLoopback` and accepts only that embargo
id back.

The level 3 tests decode frames the reference `capnp` CLI encoded
(`test/fixtures/rpc-{provide,accept,introduce}.bin`, regenerated by
`scripts/gen-rpc-frames.sh`) alongside frames this library built: a
layout the vat shares with its own builder but the wire format does not
would pass every self-built test.

Cap'n Proto C++ 1.6.1 `handleMessage` has no `Provide`, `Accept`, or
`Join` case. The default arm answers each of those 3 messages with
`Message.unimplemented`. Cap'n Proto C++ 1.4.0 and 1.5.0 do the same.
On 2026-12-26, `refs/heads/master` is
`a375659ea6f8edb55e077b85b3aa0e94dfa573b8`.
That `rpc.c++` matches 1.6.1, so Provide, Accept, and Join use the default arm.
The repository default branch is `v2`, at
`1215c49738b3cb6249bec5a96a8cc870ae2693d9`.
That file's Provide case is line 3704 and calls `handleProvide` (line 3705).
The Accept case is line 3708 and calls `handleAccept` (line 3709).
The default arm starts at the switch fallback (line 3712) and sends `setUnimplemented` (line 3716).
A received Join uses that arm.
v2 `Accept.embargo` is `Disembargo.ThirdPartyEmbargoId` at `c++/src/capnp/rpc.capnp` line 870.
This library's `schema/rpc.capnp` keeps `Accept.embargo` as a bool and lifts it with `Disembargo.context.provide`.
`TwoPartyVatNetwork` uses `rpc-twoparty.capnp`, whose ids cannot name
a third party, so a level 3 handoff against the 1.6.1 release does not
complete.
This project's `rpc-threeparty.capnp` is a separate network
parameterization.

Level 4 is `Join`: asking whether multiple capabilities are one object.
A received Join is answered with Unimplemented, as in Cap'n Proto 1.6.1.
The reply walks the message the way `totalSize` does, then copies it with
an empty cap table, and the connection keeps serving. When either step
fails, the vat sends Abort with type failed and that step's reason, then
stops the connection. When the walk fails, nothing is added back before
the Abort; when the copy fails, only the `totalSize` word count is added
back. A message already complete in the 8192-word read buffer is read once
before that walk. Call and Return put that read back. A message that is
not yet complete, whose size from the bytes read so far is above
4096 words, is read into its own buffer and that read is discarded.
A Call's content is charged when the application reads it, including
through `capnp_list_len` and `capnp_ptr_list_len`. A failed charge leaves
a null list and a length of zero, and the call replies with the exception
Return.
`rpc_join_send`
still emits a Join set for a peer that implements it.

Generics are generated as brand-resolved instantiations.
`test/test_generic.f90` builds `Box(Text)`, `List(Box(Text))`,
`Box(List(Text))`, and `Nest(Text)`, then reads them back.
An unbound parameter stays an AnyPointer accessor. A brand parameter
of a generic struct, such as `Box(T).value`, stays an AnyPointer
accessor too. Generated reflection metadata is annotation constants.
`capnp_dynamic` loads a compiled schema (`capnp compile -o-`) and
reads or writes fields by name: scalars, text, data, lists, structs,
unions, brands, capability indexes, and annotation reads. It does not
call a method by name, and it does not adopt or disown an orphan.
capnpc-c generates neither the instantiations nor that metadata. The
wire format carries generic types either way, so a message a C++
program built with those features still reads here. The same check is
in [docs/orgmode/parity.org](docs/orgmode/parity.org).

Cancellation uses `Finish` with
`requireEarlyCancellationWorkaround = false`, matching Cap'n Proto 1.0
and newer. `rpc_request_cancellation` abandons one question and
`rpc_stream_cancel` applies the same request to every outstanding stream
call. A callee may still run application code to completion unless the
method is annotated `$Cxx.allowCancellation`. The running C++ interop
peer includes that method. It does not complete by itself. The Fortran
cancellation request discards the server-side promise, and the next
call reads `cancellationCount` equal to 1.

Membranes cover part of `capnp/membrane.h`. A policy can allow or reject
an inbound or outbound call. The `in_redir` and `out_redir` procedures
that `rpc_policy_bind` stores may name another capability, and the call
goes to that capability.
The server is borrowed: that server must outlive the call.
Server dispatch follows a redirect to a local server. A redirect
to an import, a local export, or a pipeline capability returns
`CAPNP_ERR_ARG` from that dispatch. `rpc_call_begin` accepts those three
kinds. A client deny copies `reject_reason` when the policy has
allocated it. `reject_reason` is a component of `rpc_membrane_policy_t`.
The redirect capability is outside the membrane, so capabilities it
places in results stay as it returned them (`membrane.h` lines 69-71,
`MembraneHook::newCall` and `MembraneHook::call` in `membrane.c++`).
A call that is allowed through still wraps result capabilities
recursively, and a wrapper that crosses back through the same policy
is unwrapped. Wrappers that share a policy share one revocation flag.
`rpc_membrane_cap` wraps an imported client capability and
`rpc_membrane_server_t` wraps a local server. An onRevoked promise
that cancels calls that have not returned, addRef policy ownership,
parameter-capability membranes, and shouldResolveBeforeRedirecting
are not implemented. Membranes are local capability machinery. Their
tests run between Fortran vats; no membrane state appears on the wire.

## Changelog

See [CHANGELOG.md](CHANGELOG.md) for release notes.

## Coverage

```console
$ pixi run -e coverage coverage < /dev/null
```

The `< /dev/null` is the same redirect as on `fpm test`.
That runs `fpm test` with gfortran `--coverage` and writes `coverage-report/`. CI (`.github/workflows/coverage.yml`) uploads that report as a GitHub Actions artifact and posts a job summary and a PR comment. A [Codecov](https://codecov.io) upload runs when the secret `CODECOV_TOKEN` is set. You create that token at [app.codecov.io](https://app.codecov.io). Without the secret the upload step does not fail the job.

## Layout

| Path | Contents |
|------|----------|
| `src/` | Runtime modules; `capnp_endian`/`capnp_message` generate from `.fypp` (`pixi run gen`) |
| `app/` | `capnpc-fortran` plugin (schema reader + emitter) |
| `schema/`, `test/fixtures/` | Fixture schemas and `capnp`-tool golden bytes |
| `test/` | fpm test programs, including generated-code and interop decoding tests |
| `interop/`, `meson.build` | cmocka golden-master tier against c-capnproto |
| `docs/` | Sphinx site (org to rst); published at https://capnp-fortran.rgoswami.me |
| `CMakeLists.txt`, `cmake/` | FetchContent / `capnp_fortran::capnp_fortran` (not CapnProto::) |

## Family

| Tree | Product |
|------|---------|
| C | [c-capnproto](https://github.com/HaoZeke/c-capnproto) |
| Janet | [capnp-janet](https://github.com/HaoZeke/capnp-janet) |
| TypeScript | [capnp-ts](https://github.com/HaoZeke/capnp-ts) |

All four share `schema/rpc-threeparty.capnp`, the level 3 network layer,
and the reference frames encoded from it.

## Citation and badges

Cite as: Rohit Goswami, *capnp-fortran: a native Fortran Cap'n Proto
implementation*, 2026,
[doi:10.5281/zenodo.25835567](https://doi.org/10.5281/zenodo.25835567). Machine-readable metadata is in
[`CITATION.cff`](CITATION.cff), and the manual carries copyable badge
snippets and machine-readable guides:

- Citing and badges: <https://capnp-fortran.rgoswami.me/citing.html>
- Downstream README shield: `https://capnp-fortran.rgoswami.me/uses-capnp-fortran.svg`
- Manual `llms.txt` integration guide: <https://capnp-fortran.rgoswami.me/llms.txt>
- SciMap bearings and badge builder: <https://scimap.rgoswami.me/#repo=capnp-fortran> ([badge builder](https://scimap.rgoswami.me/badges#stack=capnp-fortran))
- Shared OokCite bibliography record: <https://ookcite.turtletech.us/shared/-ncrROvWhZuA>

```markdown
[![Uses capnp-fortran](https://capnp-fortran.rgoswami.me/uses-capnp-fortran.svg)](https://capnp-fortran.rgoswami.me/)
```

## License

[MIT](LICENSE).

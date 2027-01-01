# C-interop golden-master tests

This tier builds the same Cap'n Proto message 2 ways. One way uses the reference C
encoder [`HaoZeke/c-capnproto`][ccapnp]. The other uses this project's
Fortran runtime through the `capnp_cabi` bind(c) module (`src/capnp_cabi.f90`).
The test asserts that the framed wire bytes are identical. A second test
decodes each encoder's output with the other decoder. A third test checks
c-capnproto's packed encoder against the spec example.

The build is [Meson][meson] (Fortran + C) and the tests use [cmocka][cmocka].
Everything needed is in the `interop` pixi environment.

## Fetch the reference sources

c-capnproto includes an autotools/cmake build we do not use. The Meson build
compiles its 3 runtime `.c` files directly from a vendored clone
(`third_party/`, untracked):

```console
$ git clone https://github.com/HaoZeke/c-capnproto third_party/c-capnproto
```

The sources must end up under `third_party/c-capnproto/lib/` (`capn.c`,
`capn-malloc.c`, `capn-stream.c`, `capnp_c.h`, `capnp_priv.h`). If they are
absent, `meson setup` still succeeds but the golden-master executable is
skipped with a message.

## Build and run

```console
$ pixi run -e interop meson setup build-interop .
$ pixi run -e interop meson compile -C build-interop
$ pixi run -e interop meson test -C build-interop
```

`meson test -C build-interop -v` prints the per-assertion cmocka output.

## What the tests cover

- **`test_golden_bytes`**. Build the message with both encoders in the same
  allocation order (root struct, then `name` text, then the composite list) and
  `memcmp` the framed output.
- **`test_cross_decode`**. Decode the c-capnproto bytes with the cabi getters
  and the cabi bytes with `capn_init_mem`, checking every field value.
- **`test_packed_vector`**. Run `capn_deflate` on the 2-word packing example
  from the [encoding spec][packing] and assert the output is
  `51 08 03 02 31 19 aa 01`.
- **`test_packed_golden`**. Pack the golden message with
  `cabi_serialize_packed` and with `capn_deflate` over the shared flat bytes,
  `memcmp` the two, then round-trip the reference's packed output through
  `cabi_deserialize_packed`.
- **`test_primitive_list_golden`**. A `List(Int32)` built with
  `capn_new_list32`/`capn_set32` on the reference side and
  `cabi_new_list`/`cabi_list_set_i32` on ours; framed bytes must match.
- **`test_canonical_form`**. `cabi_canonicalize` of the golden message:
  8-word preorder single segment with the composite elements' null pointer
  sections trimmed uniformly, root pointer word checked byte for byte.
- **`test_single_word_struct_list`**. `List(Struct)` whose element is 1
  data word with no pointer section, built with `cabi_new_composite_list` and
  with a composite list assembled from `capn_new_list` plus a tag the test
  writes. Both results are compared with the literal bytes `capnp encode` produces. This
  is the shape a reader would still accept down-encoded to `List(UInt64)`, so
  byte equality is the only check that catches a divergence.

## Schema and the composite-list check

The message is assembled without a schema compiler:

```capnp
root :Struct {
  value @0  :UInt32;      # data offset 0
  name  @0p :Text;        # pointer slot 0
  items @1p :List(Elem);  # pointer slot 1, composite, 2 elements
}
Elem :Struct {
  n @0  :UInt32;          # one data word, value at offset 0
  _ @0p :AnyPointer;      # spare pointer slot, left null
}
```

`Elem` carries a spare (null) pointer slot so the golden message exercises a
2-word composite element. c-capnproto's generic `capn_new_list` still
down-encodes `ptrs == 0 && datasz <= 8` to a primitive list. The narrower
element, with 1 data word and 0 pointer words, is covered separately by
`test_single_word_struct_list`, which writes the composite tag in the test so the
fixture builds against a c-capnproto that has no separate struct-list entry
point.

[ccapnp]: https://github.com/HaoZeke/c-capnproto
[meson]: https://mesonbuild.com/
[cmocka]: https://cmocka.org/
[packing]: https://capnproto.org/encoding.html#packing

---
name: capnp-fortran
description: Use capnp-fortran for native Fortran wire serialization and schema code generation.
---

# Using capnp-fortran

This package provides a native Fortran wire runtime, packed and canonical codecs, and the `capnpc-fortran` schema compiler plugin without requiring a C library.

## Canonical endpoints

- Documentation root: https://capnp-fortran.rgoswami.me/
- Markdown index: https://capnp-fortran.rgoswami.me/llms.txt
- Full Markdown reference: https://capnp-fortran.rgoswami.me/llms-full.txt
- Application programming interface catalog: https://capnp-fortran.rgoswami.me/.well-known/api-catalog
- Citation File Format metadata: https://capnp-fortran.rgoswami.me/CITATION.cff
- CodeMeta metadata: https://capnp-fortran.rgoswami.me/codemeta.json
- Source repository: https://github.com/HaoZeke/capnp-fortran

## Markdown negotiation

Send `Accept: text/markdown` to any documentation URL on `capnp-fortran.rgoswami.me` to receive a Markdown mirror with `x-markdown-tokens`, `Content-Signal`, and `Vary: Accept`.

## Installation and build

```sh
git clone https://github.com/HaoZeke/capnp-fortran.git
cd capnp-fortran
fpm build && fpm test < /dev/null
```

Redirect standard input from `/dev/null` when running tests because the schema compiler plugin reads `/dev/stdin` when invoked with a non-file argument.

## Runtime invariants

- Declare every message variable with the `target` attribute: `type(capnp_message_t), target :: msg`.
- Check the `err` status output after every fallible procedure call.
- Zero-based indexing applies to generated list accessors such as `address_book_people_get_elem`.
- Use bulk primitive list helpers (`capnp_list_set_items_*` and `capnp_list_get_all_*`) instead of per-element loops for numeric arrays.
- Remote procedure call (RPC) Level 3 Provide and Accept run natively; received Join requests return Unimplemented.

## Citation and archiving

Copy citation metadata verbatim from `/CITATION.cff` or `/codemeta.json` (Digital Object Identifier `10.5281/zenodo.25835567`, version `0.6.0`). Archive the `.capnp` schema alongside binary messages so readers can decode them reliably.

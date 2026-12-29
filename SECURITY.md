# Security Policy

## Supported versions

Security fixes are released through normal semantic-version tags.

| Version | Supported |
| ------- | --------- |
| 0.4.x   | yes       |
| Latest `main` | yes (fixes land here first) |

## Reporting a vulnerability

Please **do not** open a public GitHub issue for unfixed vulnerabilities.

1. Email the maintainer privately: **rgoswami@ieee.org**, **or**
2. Use GitHub **Security Advisories** / private vulnerability reporting if
   enabled for this repository.

Include: affected commit or tag, platform, compiler, a minimal reproducer
when one is available, and impact assessment.

We aim to acknowledge reports promptly and coordinate disclosure once a fix
is tagged.

## Scope

**In scope:** wire-format decoding of untrusted Cap'n Proto messages, the
`bind(c)` procedures in `capnp_cabi`, the packed/canonical codecs, and the RPC
transport when built.

**Out of scope (unless the fix is small):** issues only in unreleased
experimental branches; misconfiguration of peer applications; third-party
schema plugins unrelated to `capnpc-fortran`.

## Security boundary

`capnp-fortran` deserializes Cap'n Proto messages and can run an RPC vat over
sockets. A crafted message can request a large allocation, a deep pointer
graph, or an RPC call on an interface the application exported. The library
does not authenticate a peer and does not speak TLS.

Reader defaults are `CAPNP_DEFAULT_TRAVERSAL_WORDS` (8388608 words, 64 MiB)
and `CAPNP_DEFAULT_DEPTH_LIMIT` (64). A builder sets its depth limit to
`huge(0)`. An incoming RPC frame whose segment table or segment words exceed
the traversal budget is refused. `capnp_dyn_load` uses a wider default
(1073741824 words, depth 256). Pass a finite budget for bytes you did not
compile.

The caller-facing limits, the zero-copy alias rule, and the introduction
`dial_allow` procedure pointer are in [docs/orgmode/security.org](docs/orgmode/security.org).
Do not expose raw socket RPC to an untrusted network without authentication
and authorization in the application.

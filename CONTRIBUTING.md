# Contributing

Thanks for interest in **capnp-fortran**. This document is the short path for
local development; the full tutorial lives in the README and Sphinx docs.

## Prerequisites

- Fortran 2018 compiler (`gfortran` 12+ recommended)
- [fpm](https://fpm.fortran-lang.org/) and/or [pixi](https://pixi.sh/)
- [Cap'n Proto](https://capnproto.org/) `capnp` with its standard schemas
  (`libcapnp-dev` on Debian and Ubuntu) for codec and codegen comparisons.
  `g++`, `pkg-config`, and `python3` run the C++ parity cases. Without the
  schemas, comparisons that import them are skipped. A C compiler is required for the
  cmocka/c-capnproto interop suite.

If Pixi is not installed, follow its
[installation instructions](https://pixi.sh/latest/installation/) before
running the Pixi setup commands.

## Setup

```bash
git clone https://github.com/HaoZeke/capnp-fortran.git
cd capnp-fortran
# pixi (preferred for full matrix):
pixi install
pixi run test < /dev/null
# or fpm only:
fpm test < /dev/null
```

Redirect standard input on that test.
`plugin-release` runs `capnpc-fortran` with 1 argument that is not an existing file, and the plugin reads `/dev/stdin`.
An open terminal keeps that read waiting.

Docs: `pixi run -e docs docs`. Hooks: `prek install` then `prek run -a`
(config in `prek.toml`). Release steps, fragments, and labels are in
`CONVENTIONS.md`.

## Code style

- Free-form Fortran, `implicit none`, modern `iso_fortran_env` /
  `iso_c_binding` kinds
- Prefer small, tested modules; keep generated `*_capnp.f90` regeneration
  deterministic via `capnpc-fortran`
- Conventional Commits for subjects (`feat:`, `fix:`, `docs:`, `test:`, …)
- Do not commit secrets, machine-local paths, or agent/process narration in
  public commits

## Tests

| Command | What it covers |
| ------- | -------------- |
| `fpm test < /dev/null` | All unit suites via test-drive (`tester`) plus any other fpm test targets |
| `fpm test tester < /dev/null` | test-drive suites. 1 missing path in `plugin-release` makes `capnpc-fortran` read `/dev/stdin` |
| `fpm test tester -- wire endian < /dev/null` | selects the `wire endian` case |
| Interop tier (see `interop/README.md`) | Golden wire vs c-capnproto; optional C++ RPC peer |
| `scripts/std-check.sh` | `-std=f2018` compile gate |
| `pixi run -e coverage coverage < /dev/null` | gfortran `--coverage` + gcov → `coverage-report/` (LCOV/HTML) |
| Coverage in CI | Artifact + job summary + sticky PR comment |
| Codecov (optional, free for public) | Secret `CODECOV_TOKEN` from https://app.codecov.io |


A change that touches wire layout or codegen must keep `fpm test` green. If
you change the plugin, regenerate checked-in fixtures the same way CI does.

## Pull requests

1. Branch from current `main`.
2. Keep the diff focused; separate mechanical style from behavior when both
   appear.
3. Describe *what* and *why*; link issues when applicable.
4. Ensure `fpm test` (and any relevant interop tier) pass before asking for
   review.

## Security

See [SECURITY.md](SECURITY.md) for private vulnerability reporting. Do not
file public issues for unfixed security bugs.

## License

By contributing, you agree that your contributions are licensed under the
project’s MIT license (see [LICENSE](LICENSE)).

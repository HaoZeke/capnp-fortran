# Conventions for capnp-fortran

Versions follow Semantic Versioning, with the pre-1.0 note in the changelog
header. A new public procedure or a new argument on a public reader bumps the
minor version. A fix-only release bumps the patch. A wire or API break is
recorded under Breaking.

## Changelog

`docs/newsfragments/README.md` says how to name a changelog entry.
Write one entry for each change that a user notices.

## Release

[RELEASING.md](https://github.com/stackhands/.github/blob/main/RELEASING.md) describes a release.
fpm and CMake reject a version with a suffix, so `fpm.toml` and `CMakeLists.txt` state only the three numbers of a prerelease.

## Issues, pull requests, and labels

Open one issue per gap or bug against Cap'n Proto C++ 1.4.0. Give each a
reproducer or the C++ behaviour to match, and a plain statement of done.
Open one pull request per series, titled in the conventional-commit style of
the repo log. Its body says `Closes #N` for each issue it fixes.

The labels are the GitHub defaults plus `parity`, `wire`, `codegen`, `rpc`,
`dynamic`, `interop`, `security`, `ci`, `dependencies`, and
`skip-changelog`. `.github/labels.yml` defines the set.
`.github/workflows/labels-sync.yml` runs `scripts/sync-labels.sh` on pushes
to `main` that edit `.github/labels.yml` and on `workflow_dispatch`, so
merging updates the live labels automatically. You can also run
`scripts/sync-labels.sh` locally with `gh`. A pull request merges with
green CI and either a fragment, the `skip-changelog` label, or
`dependabot[bot]` as actor.

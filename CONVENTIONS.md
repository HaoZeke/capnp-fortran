# Conventions for capnp-fortran

Versions follow Semantic Versioning, with the pre-1.0 note in the changelog
header. A new public procedure or a new argument on a public reader bumps the
minor version. A fix-only release bumps the patch. A wire or API break is
recorded under Breaking.

## Changelog

News fragments live in `docs/newsfragments/`. Name them `<issue>.<type>.md`,
or `+slug.<type>.md` when there is no issue. The types are `breaking`,
`security`, `removed`, `deprecated`, `added`, `dev`, `changed`, and `fixed`.
`python3 scripts/changelog_build.py` reads the version from `fpm.toml`, writes
the fragments into `CHANGELOG.md` under the
`<!-- towncrier release notes start -->` marker, deletes the fragments, and
adds a compare link with the other links at the bottom of the file.

A pull request with a user-visible change needs a fragment. A docs-only or
CI-only pull request can carry a `dev` fragment or the `skip-changelog`
label. The towncrier check skips pull requests with that label and pull
requests from `dependabot[bot]`.

## Release

Prepare the release on `develop`. Set `VERSION` to the full release
number without the leading `v`. Preview the news before folding it into
the changelog. The scripts use Python 3.11 or newer and Towncrier 26.9.0.

```sh
python3 scripts/bump_versions.py "$VERSION"
python3 scripts/changelog_build.py --version "$VERSION" --draft
python3 scripts/changelog_build.py --version "$VERSION"
python3 scripts/check_version.py "v$VERSION"
python3 scripts/release_notes.py "$VERSION"
```

Check the compare link, installation examples and citation, then commit the
release files and the consumed fragments together. Run the package checks.
Fast-forward `main` to the tested commit and push it. The tag workflow
requires the tagged commit to be on `main`.

```sh
git tag -s "v$VERSION" -m "Release v$VERSION" main
git verify-tag "v$VERSION"
git push origin "refs/tags/v$VERSION"
```

For a bump managed by Cocogitto on `main`, `scripts/cog_bump.py` runs the
same hooks. It refuses a version already in the changelog. Use only one
bump procedure for a release.

The tag workflow runs the fpm, Meson, and packaging checks from
`.github/workflows/ci.yml`, then publishes the matching changelog section
and a source tarball with its sha256. `gh` is given
`--repo "$GITHUB_REPOSITORY"`. A second run updates the existing release.
A tag whose version contains a hyphen is marked as a prerelease, and the
release notes use that full version. A prerelease build keeps the news
fragments, so the final release includes them.

`fpm.toml`, `capnpf --version` and CMake `project(VERSION)` use `major.minor.patch`,
because fpm and CMake reject a prerelease suffix. Meson, the citation, and
Sphinx keep the suffix. The README install pins and the changelog section
use the full tag.

## Issues, pull requests, and labels

Open one issue per gap or bug against Cap'n Proto C++ 1.6.1. Give each a
reproducer or the C++ behaviour to match, and a plain statement of done.
Open one pull request per series, titled in the conventional-commit style of
the repo log. Its body says `Closes #N` for each issue it fixes.

The labels are the GitHub defaults plus `parity`, `wire`, `codegen`, `rpc`,
`dynamic`, `interop`, `security`, `ci`, `dependencies`, and
`skip-changelog`. `.github/labels.yml` defines the set.
`.github/workflows/labels-sync.yml` runs `scripts/sync-labels.sh` on pushes
to `main` that edit `.github/labels.yml` and on `workflow_dispatch`, so
merging updates the live labels automatically. Run `scripts/sync-labels.sh`
locally with `gh` when testing label changes. A pull request merges with
green CI and either a fragment, the `skip-changelog` label, or
`dependabot[bot]` as actor. Show the towncrier and release-prepare jobs
green before anyone pushes a tag.

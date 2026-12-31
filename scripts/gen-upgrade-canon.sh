#!/usr/bin/env bash
# Regenerate builder-upgrade goldens with Cap'n Proto C++ 1.4.0.
#
# test/fixtures/upgrade-*.canonical.bin and upgrade-*.framed.bin are what
# the suite compares a widened builder against. Pass --check to compile
# the oracle and fail when a fresh run differs.
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
FIX="$ROOT/test/fixtures"
SCHEMA="$ROOT/schema/upgrade.capnp"
SRC="$ROOT/tools/upgrade-canon.cpp"

if ! command -v capnp >/dev/null 2>&1; then
  echo "gen-upgrade-canon: no capnp on PATH" >&2
  exit 1
fi
if ! command -v g++ >/dev/null 2>&1; then
  echo "gen-upgrade-canon: no g++ on PATH" >&2
  exit 1
fi
if ! command -v pkg-config >/dev/null 2>&1; then
  echo "gen-upgrade-canon: no pkg-config on PATH" >&2
  exit 1
fi
if ! pkg-config --exists capnp; then
  if [[ -n "${CONDA_PREFIX:-}" && -f "$CONDA_PREFIX/lib/pkgconfig/capnp.pc" ]]; then
    export PKG_CONFIG_PATH="$CONDA_PREFIX/lib/pkgconfig${PKG_CONFIG_PATH:+:$PKG_CONFIG_PATH}"
  fi
fi
if ! pkg-config --exists capnp; then
  echo "gen-upgrade-canon: pkg-config cannot find capnp" >&2
  exit 1
fi

CHECK=0
[[ "${1:-}" == "--check" ]] && CHECK=1

ver="$(capnp --version)"
case "$ver" in
  *"1.4.0"*) ;;
  *)
    echo "gen-upgrade-canon: need Cap'n Proto 1.4.0, have $ver" >&2
    exit 1
    ;;
esac

workdir="$(mktemp -d)"
trap 'rm -rf "$workdir"' EXIT
capnp compile --src-prefix="$ROOT/schema" -oc++:"$workdir" "$SCHEMA"
test -s "$workdir/upgrade.capnp.h"
test -s "$workdir/upgrade.capnp.c++"

read -r -a cflags <<< "$(pkg-config --cflags capnp)"
read -r -a libs <<< "$(pkg-config --libs capnp)"
libdir="$(pkg-config --variable=libdir capnp)"
g++ -std=c++17 -O2 "${cflags[@]}" -I"$workdir" \
  "$SRC" "$workdir/upgrade.capnp.c++" \
  "${libs[@]}" -pthread -Wl,-rpath,"$libdir" -o "$workdir/upgrade-canon"

out="$FIX"
if [[ $CHECK -eq 1 ]]; then
  out="$workdir/out"
  mkdir -p "$out"
fi
"$workdir/upgrade-canon" "$out"

names=(
  upgrade-struct.canonical.bin
  upgrade-struct.framed.bin
  upgrade-list.canonical.bin
  upgrade-list.framed.bin
  upgrade-void.canonical.bin
  upgrade-void.framed.bin
  upgrade-wide.canonical.bin
  upgrade-wide.framed.bin
  upgrade-null.canonical.bin
  upgrade-null.framed.bin
  upgrade-far.framed.bin
  upgrade-dfar.framed.bin
)

if [[ $CHECK -eq 1 ]]; then
  rc=0
  for name in "${names[@]}"; do
    if cmp -s "$out/$name" "$FIX/$name"; then
      echo "ok   $name matches $ver"
    else
      echo "FAIL $name differs from $ver" >&2
      rc=1
    fi
  done
  exit $rc
fi

echo "wrote upgrade goldens under $FIX with $ver"

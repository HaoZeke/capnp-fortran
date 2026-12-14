#!/usr/bin/env bash
# Regenerate depth goldens with Cap'n Proto C++ 1.4.0.
#
# test/fixtures/depth-totals.bin is four little-endian word counts for
# chains of 1024, 1025, 1026, and 5000 structs. depth-copy-1026.bin is
# the flat copy of the 1026 chain. depth-blob.txt is getAs<Text> and
# getAs<Data> at nesting limits 1 and 2. Pass --check to compile the
# oracle and fail when a fresh run differs.
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
FIX="$ROOT/test/fixtures"
SRC="$ROOT/tools/depth-parity.cpp"

if ! command -v capnp >/dev/null 2>&1; then
  echo "gen-depth-parity: no capnp on PATH" >&2
  exit 1
fi
if ! command -v g++ >/dev/null 2>&1; then
  echo "gen-depth-parity: no g++ on PATH" >&2
  exit 1
fi
if ! command -v pkg-config >/dev/null 2>&1; then
  echo "gen-depth-parity: no pkg-config on PATH" >&2
  exit 1
fi
if ! pkg-config --exists capnp; then
  if [[ -n "${CONDA_PREFIX:-}" && -f "$CONDA_PREFIX/lib/pkgconfig/capnp.pc" ]]; then
    export PKG_CONFIG_PATH="$CONDA_PREFIX/lib/pkgconfig${PKG_CONFIG_PATH:+:$PKG_CONFIG_PATH}"
  fi
fi
if ! pkg-config --exists capnp; then
  echo "gen-depth-parity: pkg-config cannot find capnp" >&2
  exit 1
fi

CHECK=0
[[ "${1:-}" == "--check" ]] && CHECK=1

ver="$(capnp --version)"
case "$ver" in
  *"1.4.0"*) ;;
  *)
    echo "gen-depth-parity: need Cap'n Proto 1.4.0, have $ver" >&2
    exit 1
    ;;
esac

workdir="$(mktemp -d)"
trap 'rm -rf "$workdir"' EXIT

read -r -a cflags <<< "$(pkg-config --cflags capnp)"
read -r -a libs <<< "$(pkg-config --libs capnp)"
libdir="$(pkg-config --variable=libdir capnp)"
g++ -std=c++17 -O2 "${cflags[@]}" \
  "$SRC" \
  "${libs[@]}" -pthread -Wl,-rpath,"$libdir" -o "$workdir/depth-parity"

out="$FIX"
if [[ $CHECK -eq 1 ]]; then
  out="$workdir/out"
  mkdir -p "$out"
fi
"$workdir/depth-parity" "$out"

names=(
  depth-totals.bin
  depth-copy-1026.bin
  depth-blob.txt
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

echo "wrote depth goldens under $FIX with $ver"

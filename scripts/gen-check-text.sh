#!/usr/bin/env bash
# Regenerate the 1.4.0 error-text golden.
#
# test/fixtures/check-text.txt holds one record per (check site, operation).
# test/fixtures/check-precedence.txt holds every operation, pointer shape,
# nesting limit, and traversal budget. test/fixtures/check-why.txt holds
# each *_why entry point on hostile inputs, including a far pointer whose
# landing pad is another far pointer, with the layout.c++ line of the
# check. test/fixtures/check-copy-bytes.txt holds the flat bytes of a
# successful setRoot. All four are from a source build of Cap'n Proto
# 1.4.0. Pass --check to compile the generator and fail when a fresh run
# differs.
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
FIX="$ROOT/test/fixtures/check-text.txt"
PREC="$ROOT/test/fixtures/check-precedence.txt"
WHY="$ROOT/test/fixtures/check-why.txt"
COPYB="$ROOT/test/fixtures/check-copy-bytes.txt"
SRC="$ROOT/tools/check-text.cpp"

if ! command -v capnp >/dev/null 2>&1; then
  echo "gen-check-text: no capnp on PATH" >&2
  exit 1
fi
if ! command -v g++ >/dev/null 2>&1; then
  echo "gen-check-text: no g++ on PATH" >&2
  exit 1
fi
if ! command -v pkg-config >/dev/null 2>&1; then
  echo "gen-check-text: no pkg-config on PATH" >&2
  exit 1
fi
if ! pkg-config --exists capnp; then
  if [[ -n "${CONDA_PREFIX:-}" && -f "$CONDA_PREFIX/lib/pkgconfig/capnp.pc" ]]; then
    export PKG_CONFIG_PATH="$CONDA_PREFIX/lib/pkgconfig${PKG_CONFIG_PATH:+:$PKG_CONFIG_PATH}"
  fi
fi
if ! pkg-config --exists capnp; then
  echo "gen-check-text: pkg-config cannot find capnp" >&2
  exit 1
fi

CHECK=0
[[ "${1:-}" == "--check" ]] && CHECK=1

ver="$(capnp --version)"
case "$ver" in
  *"1.4.0"*) ;;
  *)
    echo "gen-check-text: need Cap'n Proto 1.4.0, have $ver" >&2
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
  "${libs[@]}" -pthread -Wl,-rpath,"$libdir" -o "$workdir/check-text"

out="$FIX"
pout="$PREC"
wout="$WHY"
cout="$COPYB"
if [[ $CHECK -eq 1 ]]; then
  out="$workdir/check-text.txt"
  pout="$workdir/check-precedence.txt"
  wout="$workdir/check-why.txt"
  cout="$workdir/check-copy-bytes.txt"
fi
"$workdir/check-text" "$out" "$pout" "$wout" "$cout"

if [[ $CHECK -eq 1 ]]; then
  if cmp -s "$out" "$FIX"; then
    echo "ok   check-text.txt matches $ver"
  else
    echo "FAIL check-text.txt differs from $ver" >&2
    exit 1
  fi
  if cmp -s "$pout" "$PREC"; then
    echo "ok   check-precedence.txt matches $ver"
  else
    echo "FAIL check-precedence.txt differs from $ver" >&2
    exit 1
  fi
  if cmp -s "$wout" "$WHY"; then
    echo "ok   check-why.txt matches $ver"
  else
    echo "FAIL check-why.txt differs from $ver" >&2
    exit 1
  fi
  if cmp -s "$cout" "$COPYB"; then
    echo "ok   check-copy-bytes.txt matches $ver"
  else
    echo "FAIL check-copy-bytes.txt differs from $ver" >&2
    exit 1
  fi
fi

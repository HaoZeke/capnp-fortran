#!/usr/bin/env bash
# Regenerate the deep-schema goldens with Cap'n Proto C++ 1.6.1.
#
# The 1.6.1 lexer stops at 64 nesting levels, so capnp no longer compiles
# the deep group chains the depth tests need. test/fixtures/deep/*.capnp
# are the same schemas with a chain 2 groups deep. tools/deep-schema.cpp
# repeats the first group of capnp's own CodeGeneratorRequest for each one
# until the chain has the depth the test uses, and writes
# test/fixtures/deep-<name>.cgr.bin. deep-dfud70.txt and deep-dfu65.txt
# are what `capnp convert json:text --short` prints for the JSON payloads
# of those tests, from SchemaLoader and JsonCodec in 1.6.1.
# json-value-depth70.bin is the json.capnp Value (array = [...]) nested 70
# deep, which capnp 1.6.1 no longer reads from text. Pass --check to fail
# when a fresh run differs.
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
FIX="$ROOT/test/fixtures"
SRC="$ROOT/tools/deep-schema.cpp"

for tool in capnp g++ pkg-config; do
  if ! command -v "$tool" >/dev/null 2>&1; then
    echo "gen-deep-schema: no $tool on PATH" >&2
    exit 1
  fi
done
if ! pkg-config --exists capnp-json; then
  if [[ -n "${CONDA_PREFIX:-}" && -f "$CONDA_PREFIX/lib/pkgconfig/capnp-json.pc" ]]; then
    export PKG_CONFIG_PATH="$CONDA_PREFIX/lib/pkgconfig${PKG_CONFIG_PATH:+:$PKG_CONFIG_PATH}"
  fi
fi
if ! pkg-config --exists capnp-json capnpc; then
  echo "gen-deep-schema: pkg-config cannot find capnp-json and capnpc" >&2
  exit 1
fi

CHECK=0
[[ "${1:-}" == "--check" ]] && CHECK=1

ver="$(capnp --version)"
case "$ver" in
  *"1.6.1"*) ;;
  *)
    echo "gen-deep-schema: need Cap'n Proto 1.6.1, have $ver" >&2
    exit 1
    ;;
esac

workdir="$(mktemp -d)"
trap 'rm -rf "$workdir"' EXIT

read -r -a cflags <<< "$(pkg-config --cflags capnp-json capnpc)"
read -r -a libs <<< "$(pkg-config --libs capnp-json capnpc)"
libdir="$(pkg-config --variable=libdir capnp)"
g++ -std=c++17 -O2 "${cflags[@]}" "$SRC" "${libs[@]}" -pthread \
  -Wl,-rpath,"$libdir" -o "$workdir/deep-schema"

INC="$("$ROOT/test/dev_schemas.sh" --include)"
out="$FIX"
if [[ $CHECK -eq 1 ]]; then
  out="$workdir/out"
  mkdir -p "$out"
fi

# name, first group of the chain, groups in the chain, field naming
specs=(
  "group-clear Deep.nest 101 same"
  "audit DeepAudit.nest 136 num0"
  "deepg DeepG.g0 70 num1"
  "flat DeepFlat.g0 70 num1"
  "dfud70 DFUD70.g0 70 num1"
  "dfu65 DFU65.g0 65 num1"
)
names=()
for spec in "${specs[@]}"; do
  read -r name chain depth mode <<< "$spec"
  (cd "$FIX/deep" && capnp compile -I"$INC" -o- "$name.capnp") > "$workdir/$name.cgr"
  "$workdir/deep-schema" expand "$workdir/$name.cgr" "$chain" "$depth" "$mode" \
    "$out/deep-$name.cgr.bin"
  names+=("deep-$name.cgr.bin")
done
"$workdir/deep-schema" json "$out/deep-dfud70.cgr.bin" DFUD70 '{"kind":"g0","v":7}' \
  > "$out/deep-dfud70.txt"
"$workdir/deep-schema" json "$out/deep-dfu65.cgr.bin" DFU65 '{"v": 7}' > "$out/deep-dfu65.txt"
"$workdir/deep-schema" value 70 "$out/json-value-depth70.bin"
names+=(deep-dfud70.txt deep-dfu65.txt json-value-depth70.bin)

if [[ $CHECK -eq 1 ]]; then
  fail=0
  for f in "${names[@]}"; do
    if cmp -s "$out/$f" "$FIX/$f"; then
      echo "ok   $f matches $ver"
    else
      echo "FAIL $f differs from $ver" >&2
      fail=1
    fi
  done
  exit $fail
fi

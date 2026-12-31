#!/usr/bin/env bash
# Regenerate the dynamic reflection fixtures for test/test_reflect.f90
# with Cap'n Proto C++ 1.6.1.
#
# capnp comes from PATH and the C++ headers and libraries from pkg-config,
# as in the pixi environment. The script
#   1. compiles schema/reflect.capnp into test/fixtures/reflect.cgr.bin,
#   2. encodes the Holder value with `capnp encode` into
#      test/fixtures/reflect-holder.bin,
#   3. builds probe/reflect_oracle.c++ with g++ and runs it on
#      the request. The probe prints the annotation lists, the wire kind
#      outcomes of DynamicStruct::Reader::get, the generic brand types and
#      the load result of mutated brands into
#      test/fixtures/reflect-oracle.txt, and writes reflect-kinds.bin,
#      reflect-holder-any.bin and reflect-brand-*.cgr.bin.
# The Holder the probe builds through DynamicStruct init without the
# AnyPointer field must equal the `capnp encode` bytes.
# Run with --check to compare a fresh run against the checked-in files.
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
FIX="$ROOT/test/fixtures"
for tool in capnp g++ pkg-config; do
  if ! command -v "$tool" >/dev/null 2>&1; then
    echo "gen-reflect: no $tool on PATH" >&2
    exit 1
  fi
done
if ! pkg-config --exists capnpc capnp-rpc; then
  if [[ -n "${CONDA_PREFIX:-}" && -f "$CONDA_PREFIX/lib/pkgconfig/capnpc.pc" ]]; then
    export PKG_CONFIG_PATH="$CONDA_PREFIX/lib/pkgconfig${PKG_CONFIG_PATH:+:$PKG_CONFIG_PATH}"
  fi
fi
if ! pkg-config --exists capnpc capnp-rpc; then
  echo "gen-reflect: pkg-config cannot find capnpc and capnp-rpc" >&2
  exit 1
fi
ver="$(capnp --version)"
case "$ver" in
  *"1.6.1"*) ;;
  *)
    echo "gen-reflect: need Cap'n Proto 1.6.1, have $ver" >&2
    exit 1
    ;;
esac

CHECK=0
[[ "${1:-}" == "--check" ]] && CHECK=1

OUT="$FIX"
WORK=$(mktemp -d)
trap 'rm -rf "$WORK"' EXIT
[[ $CHECK -eq 1 ]] && OUT="$WORK/out" && mkdir -p "$OUT"

cd "$ROOT"
capnp compile -o- schema/reflect.capnp >"$OUT/reflect.cgr.bin"
capnp encode schema/reflect.capnp Holder >"$OUT/reflect-holder.bin" <<'EOF'
( child = (x = 5, y = -6),
  ints = [1, -2, 2147483647],
  texts = ["one", "", "three"],
  points = [(x = 1, y = 2), (x = 3, y = 4)],
  name = "holder",
  blob = 0x"deadbeef00",
  count = 9 )
EOF

read -r -a cflags <<< "$(pkg-config --cflags capnpc capnp-rpc)"
read -r -a libs <<< "$(pkg-config --libs capnpc capnp-rpc)"
libdir="$(pkg-config --variable=libdir capnp)"
g++ -std=c++20 -O1 "${cflags[@]}" probe/reflect_oracle.c++ "${libs[@]}" -pthread \
  -Wl,-rpath,"$libdir" -o "$WORK/reflect_oracle"
"$WORK/reflect_oracle" "$OUT/reflect.cgr.bin" "$OUT" >"$OUT/reflect-oracle.txt"

if ! cmp -s "$OUT/reflect-holder-noany.bin" "$OUT/reflect-holder.bin"; then
  echo "gen-reflect: DynamicStruct init bytes differ from capnp encode" >&2
  exit 1
fi
rm -f "$OUT/reflect-holder-noany.bin"

if [[ $CHECK -eq 1 ]]; then
  rc=0
  for f in "$OUT"/*; do
    b=$(basename "$f")
    if cmp -s "$f" "$FIX/$b"; then
      echo "ok   $b matches $(capnp --version)"
    else
      echo "FAIL $b differs from $(capnp --version)" >&2
      rc=1
    fi
  done
  exit $rc
fi

echo "wrote reflection fixtures under $FIX with $(capnp --version)"

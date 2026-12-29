#!/usr/bin/env bash
# Strict standard-conformance gate: every source must parse under
# gfortran -std=f2018 with no extensions. Syntax-only; no objects.
set -euo pipefail

# shellcheck source=fortran-modflag.sh
. "$(dirname "$0")/fortran-modflag.sh"

FC=${FC:-gfortran}
OUT=build/stdcheck
mkdir -p "$OUT"

SOURCES=(
  src/capnp_kinds.f90
  src/capnp_endian.F90
  src/capnp_pointer.f90
  src/capnp_arena.F90
  src/capnp_message.F90
  src/capnp_any.f90
  src/capnp_serialize.f90
  src/capnp_packed.f90
  src/capnp_union.f90
  src/capnp_stream.f90
  src/capnp_canonical.f90
  src/capnp.f90
  src/capnp_cabi.f90
  src/capnp_posix.f90
  src/capnp_rpc_transport.f90
  src/rpc_capnp.f90
  src/rpc_twoparty_capnp.f90
  src/rpc_threeparty_capnp.f90
  src/capnp_rpc.F90
  src/capnp_schema.f90
  src/capnp_dynamic.f90
  src/capnp_codec.f90
  src/capnp_text_i32.f90
  src/capnp_text.f90
  src/capnp_json_i32.f90
  src/capnp_json.f90
  src/stream_capnp.f90
  app/capnpc_emit.f90
  app/main.f90
  app/os_errno.f90
  app/capnpf.f90
  test/addressbook_schema.f90
  test/generated/common_capnp.f90
  test/generated/addressbook_capnp.f90
  test/generated/kitchen_capnp.f90
  test/generated/adder_capnp.f90
  test/generated/box_capnp.f90
  test/generated/streamer_capnp.f90
  test/generated/dual_capnp.f90
  test/generated/holder_capnp.f90
  test/generated/dynamic_capnp.f90
  test/generated/idents_capnp.f90
  test/generated/upgrade_capnp.f90
  test/rpc_servers.f90
  test/rpc_adder_impl.f90
  test/rpc_writer_impl.f90
  test/reentrancy.f90
  test/rpc_extend_echo.F90
  interop/rpc_client.f90
)

# Modules must exist for use-association, so compile (not just parse)
# in dependency order, but discard objects.
status=0
for f in "${SOURCES[@]}"; do
  modflag=$(fortran_modflag "$FC")
  if ! "$FC" -std=f2018 -Wall -Wextra -fmax-errors=5 "$modflag" "$OUT" \
       -c "$f" -o "$OUT/stdcheck.o" 2> "$OUT/err.txt"; then
    echo "== $f"
    cat "$OUT/err.txt"
    status=1
  fi
done
rm -f "$OUT/stdcheck.o"
if [ $status -ne 0 ]; then
  exit $status
fi
echo "All sources conform to -std=f2018."

# The unit suites use fpm's default flags. No extra line-length switch.
root=$(cd "$(dirname "$0")/.." && pwd)
(cd "$root" && fpm test < /dev/null)

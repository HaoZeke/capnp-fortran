#!/usr/bin/env bash
# Build the library, the CLI tools, and the test-drive suites with a bare
# Fortran compiler, no fpm, then run selected suites. Exists for
# environments where fpm is unavailable, e.g. emulated big-endian CI
# (qemu s390x). Run from the repository root; test programs read fixtures
# via paths relative to it.
#
# TESTDRIVE_DIR names a test-drive v0.6.1 checkout (default: the one fpm
# fetched under build/dependencies). NOFPM_SUITES lists the tester suites
# to run (default: codecs regress).
#
# Exit status 3 means a suite or test program failed; any other nonzero
# status comes from a compile or link step.
#
# Under qemu, gfortran can occasionally segfault mid-compile (exit 139).
# Defaults favour reliability: -O0, no -fcheck, and per-unit retries.
set -euo pipefail

# shellcheck source=fortran-modflag.sh
. "$(dirname "$0")/fortran-modflag.sh"

FC=${FC:-gfortran}
CC=${CC:-gcc}
AR=${AR:-ar}
# Prefer -O0 under emulation; callers may override FFLAGS.
FFLAGS=${FFLAGS:--O0 -g}
OUT=build/nofpm
RETRIES=${COMPILE_RETRIES:-3}
TESTDRIVE_DIR=${TESTDRIVE_DIR:-build/dependencies/test-drive}
read -r -a SUITES <<< "${NOFPM_SUITES:-codecs regress}"

# Library modules in dependency order.
LIB_SOURCES=(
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
  src/capnp_rpc_link.f90
  src/capnp_schema.f90
  src/capnp_dynamic.f90
  src/capnp_codec.f90
  src/capnp_text_i32.f90
  src/capnp_text.f90
  src/capnp_json_i32.f90
  src/capnp_json.f90
  src/stream_capnp.f90
)

# Modules shared by the two executables.
APP_MODULES=(
  app/os_errno.f90
  app/capnpc_emit.f90
)

# Test framework, support modules, and test-drive suites, in dependency order.
TEST_MODULES=(
  "$TESTDRIVE_DIR/src/testdrive_version.f90"
  "$TESTDRIVE_DIR/src/testdrive.F90"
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
  test/cli_path.f90
  test/test_wire.f90
  test/test_addressbook.f90
  test/test_canonical.f90
  test/test_codecs.f90
  test/test_dynamic.f90
  test/test_annotated.f90
  test/test_generated.f90
  test/test_generic.f90
  test/test_holder.f90
  test/test_interop.f90
  test/test_kitchen.f90
  test/test_parity.f90
  test/test_parity161.f90
  test/test_rpc.f90
  test/test_rpc_handoff.f90
  test/test_rpc_typed.f90
  test/test_stream.f90
  test/test_codegen_parity.f90
  test/test_idents.f90
  test/test_regress.f90
  test/test_edges.f90
  test/test_limits.f90
  test/test_schema_validate.f90
  test/test_codegen.f90
  test/test_net.f90
  test/test_rpc_lifetime.f90
  test/test_rpc_peer.f90
  test/test_rpc_callback.f90
  test/test_membrane_redirect.f90
  test/test_upgrade.f90
  test/test_depth.f90
  test/test_fastpath.f90
  test/test_list_view.f90
  test/test_struct_cursor.f90
  test/test_reflect.f90
  test/test_wire_parity.f90
)

# Standalone test programs, run after the suites.
TEST_PROGRAMS=(
  test/reentrancy.f90
  test/rpc_extend_echo.F90
  test/scratch_state.f90
  test/scratch_worker.f90
  test/scratch_threads.f90
)

# Run one command with retries (qemu/gfortran occasional SIGSEGV).
with_retries() {
  local attempt=1 rc=0
  while true; do
    set +e
    "$@"
    rc=$?
    set -e
    if [ "$rc" -eq 0 ]; then
      return 0
    fi
    echo "failed rc=$rc: $*" >&2
    if [ "$attempt" -ge "$RETRIES" ]; then
      return "$rc"
    fi
    attempt=$((attempt + 1))
    echo "retry $attempt/$RETRIES" >&2
    sleep 1
  done
}

compile_unit() {
  local f=$1 o=$2
  local modflag
  modflag=$(fortran_modflag "$FC")
  echo "compile: $f"
  with_retries "$FC" $FFLAGS "$modflag" "$OUT" -c "$f" -o "$o"
}

link_exe() {
  local out=$1
  shift
  echo "link: $out"
  with_retries "$FC" $FFLAGS -I "$OUT" "$@" -o "$out"
}

# Every Fortran file this script compiles must come after the files that
# define the modules it uses. Names are compared in lowercase. The scan
# reads the statement forms this tree uses: "module name", "use name"
# (optionally "use, non_intrinsic ::" or "use ::"), "use, intrinsic",
# and "submodule (ancestor[:parent]) child". Continuation lines are
# skipped. --check-modules runs this check and stops.
require_module_order() {
  local f missing=0
  local -a files=(
    "${LIB_SOURCES[@]}" "${APP_MODULES[@]}" app/capnpf.f90 app/main.f90
    "${TEST_MODULES[@]}" test/tester.f90 "${TEST_PROGRAMS[@]}"
  )
  for f in "${files[@]}"; do
    if [ ! -f "$f" ]; then
      echo "build-nofpm: ${f} does not exist" >&2
      missing=1
    fi
  done
  [ "$missing" -eq 0 ] || exit 1
  # Each file is read twice: pass one records definitions, pass two
  # checks uses against them.
  awk -v nfiles="${#files[@]}" '
    function name_at(s) {
      return match(s, /^[a-z_][a-z0-9_]*/) ? substr(s, 1, RLENGTH) : ""
    }
    function builtin(m) {
      return m == "iso_fortran_env" || m == "iso_c_binding" || m == "omp_lib" || m ~ /^ieee_/
    }
    function need(key, label) {
      if (!(key in at)) {
        printf "build-nofpm: %s uses %s but no compiled file defines %s\n", FILENAME, label, label
        bad = 1
      } else if (at[key] > fno) {
        printf "build-nofpm: %s uses %s but %s defines it later\n", FILENAME, label, path[at[key]]
        bad = 1
      }
    }
    FNR == 1 { k++; fno = (k - 1) % nfiles + 1; path[fno] = FILENAME; cont = 0 }
    {
      s = tolower($0)
      sub(/^[ \t]+/, "", s)
      was_cont = cont
      t = s
      sub(/![^"'\'']*$/, "", t)
      cont = (t ~ /&[ \t]*$/)
      if (was_cont) next
    }
    s ~ /^submodule[ \t]*\(/ {
      x = s
      sub(/^submodule[ \t]*\([ \t]*/, "", x)
      ancestor = name_at(x); x = substr(x, length(ancestor) + 1); sub(/^[ \t]*/, "", x)
      par = ""
      if (x ~ /^:/) { sub(/^:[ \t]*/, "", x); par = name_at(x); x = substr(x, length(par) + 1); sub(/^[ \t]*/, "", x) }
      if (ancestor == "" || x !~ /^\)/) next
      sub(/^\)[ \t]*/, "", x)
      child = name_at(x)
      if (k <= nfiles) {
        if (child != "" && !((ancestor ":" child) in at)) at[ancestor ":" child] = fno
      } else {
        need(ancestor, ancestor)
        if (par != "") need(ancestor ":" par, "submodule " ancestor ":" par)
      }
      next
    }
    k <= nfiles && s ~ /^module[ \t]+[a-z_][a-z0-9_]*[ \t]*(!.*)?$/ {
      x = s; sub(/^module[ \t]+/, "", x); m = name_at(x)
      if (!(m in at)) at[m] = fno
      next
    }
    k > nfiles && s ~ /^use[ \t,:]/ {
      if (s ~ /^use[ \t]*,[ \t]*intrinsic/) next
      x = s
      sub(/^use[ \t]*/, "", x)
      sub(/^,[ \t]*non_intrinsic[ \t]*/, "", x)
      sub(/^::[ \t]*/, "", x)
      m = name_at(x)
      if (m == "" || builtin(m)) next
      need(m, m)
    }
    END { exit bad }
  ' "${files[@]}" "${files[@]}" >&2 || exit 1
}

require_module_order
if [ "${1:-}" = "--check-modules" ]; then
  exit 0
fi

mkdir -p "$OUT/app" "$OUT/test"
if [ ! -f "$TESTDRIVE_DIR/src/testdrive.F90" ]; then
  echo "test-drive sources not found under $TESTDRIVE_DIR; set TESTDRIVE_DIR" >&2
  exit 2
fi

LIB_OBJS=()
for f in "${LIB_SOURCES[@]}"; do
  o="$OUT/$(basename "${f%.*}").o"
  compile_unit "$f" "$o"
  LIB_OBJS+=("$o")
done
# capnp_posix binds to these C helpers for socket calls and errno values.
echo "compile: src/capnp_posix_os.c"
with_retries "$CC" -O0 -g -c src/capnp_posix_os.c -o "$OUT/capnp_posix_os.o"
LIB_OBJS+=("$OUT/capnp_posix_os.o")
# The regress guard tests link helpers against build/**/libcapnp.a.
echo "archive: $OUT/libcapnp.a"
rm -f "$OUT/libcapnp.a"
"$AR" rcs "$OUT/libcapnp.a" "${LIB_OBJS[@]}"

echo "compile: app/os_errno.c"
with_retries "$CC" -O0 -g -c app/os_errno.c -o "$OUT/os_errno_c.o"
echo "compile: app/cmdline.c"
with_retries "$CC" -O0 -g -c app/cmdline.c -o "$OUT/cmdline.o"
APP_OBJS=("$OUT/os_errno_c.o" "$OUT/cmdline.o")
for f in "${APP_MODULES[@]}"; do
  o="$OUT/$(basename "${f%.*}").o"
  compile_unit "$f" "$o"
  APP_OBJS+=("$o")
done

# cli_path finds the tools as ../app/<name> beside the tester.
link_exe "$OUT/app/capnpf" app/capnpf.f90 "${APP_OBJS[@]}" "${LIB_OBJS[@]}"
link_exe "$OUT/app/capnpc-fortran" app/main.f90 "${APP_OBJS[@]}" "${LIB_OBJS[@]}"

TEST_OBJS=()
for f in "${TEST_MODULES[@]}"; do
  o="$OUT/$(basename "${f%.*}").o"
  compile_unit "$f" "$o"
  TEST_OBJS+=("$o")
done
# fpm links every C file under test/ into each test program.
# rpc_frame_io.c defines rpc_frame_* and needs pthread.
# fresh_stack.c defines capnp_test_call_on_stack for parity161.
TEST_C_OBJS=()
for c in test/*.c; do
  echo "compile: $c"
  o="$OUT/$(basename "${c%.c}").o"
  with_retries "$CC" -O0 -g -c "$c" -o "$o"
  TEST_C_OBJS+=("$o")
done
TEST_OBJS+=("${TEST_C_OBJS[@]}")
link_exe "$OUT/test/tester" test/tester.f90 "${TEST_OBJS[@]}" "${LIB_OBJS[@]}" -lpthread

status=0
for suite in "${SUITES[@]}"; do
  echo "== tester $suite"
  if ! "$OUT/test/tester" "$suite"; then
    echo "suite failed: $suite" >&2
    status=3
  fi
done

prog_objs=("${TEST_C_OBJS[@]}")
for prog in "${TEST_PROGRAMS[@]}"; do
  name=$(basename "$prog")
  name="${name%.f90}"
  name="${name%.F90}"
  if grep -Eq '^[[:space:]]*program[[:space:]]' "$prog"; then
    link_exe "$OUT/test/$name" "$prog" "${prog_objs[@]}" "${LIB_OBJS[@]}" -lpthread
    echo "== $name"
    if ! "$OUT/test/$name"; then
      echo "test program failed: $name" >&2
      status=3
    fi
  else
    compile_unit "$prog" "$OUT/$name.o"
    prog_objs+=("$OUT/$name.o")
  fi
done
exit $status

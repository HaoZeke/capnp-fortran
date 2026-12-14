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
  src/capnp_endian.f90
  src/capnp_pointer.f90
  src/capnp_arena.f90
  src/capnp_message.f90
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
  src/capnp_rpc.f90
  src/capnp_schema.f90
  src/capnp_dynamic.f90
  src/capnp_codec.f90
  src/capnp_text.f90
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
)

# Standalone test programs, run after the suites.
TEST_PROGRAMS=(
  test/reentrancy.f90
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
  echo "compile: $f"
  with_retries "$FC" $FFLAGS -J "$OUT" -c "$f" -o "$o"
}

link_exe() {
  local out=$1
  shift
  echo "link: $out"
  with_retries "$FC" $FFLAGS -I "$OUT" "$@" -o "$out"
}

# Every Fortran file this script compiles is checked in that order.
# Free-form .f90 and .F90 are read as raw text. Each file becomes
# statements: comments outside quotes are removed, continuation lines
# are joined (a leading & on the next line included), and a continued
# statement stays open across blank lines and comment lines. Semicolons
# outside quotes split statements. Names are compared in lowercase.
# A use statement counts, with or without a comma attribute list, a
# double colon, and an only list. A use in a comment or a string does
# not count. Quotes keep an exclamation mark from hiding a later
# use on that line. Continuation keeps that later use as well.
# The check ignores use, intrinsic and the modules
# iso_fortran_env, iso_c_binding, ieee_*, and omp_lib. A statement
# defines a module only when it is exactly "module name", with one
# name and nothing after that name. Any other statement that starts
# with module defines nothing. end module defines nothing. A submodule
# statement's parent starts with the ancestor module. An optional
# second name is the parent submodule of that ancestor. Writing
# submodule (m) c depends on module m and records the pair m:c. With a
# parent submodule, submodule (m:p) c also depends on the pair m:p and
# records m:c. Only a module statement satisfies a use. A listed file
# that does not exist fails the check and the
# message names that path.
# Modules come only from those exact module statements in files that
# exist. A use of a module a
# later file defines fails. A use of a module no compiled file defines
# fails and names that module. --check-modules runs this check and stops.

# Intrinsic and compiler-provided modules. A use of one of these is
# available before any file in this build is compiled.
fortran_builtin() {
  case "$1" in
    iso_fortran_env|iso_c_binding|omp_lib|ieee_*) return 0 ;;
  esac
  return 1
}

# Print lowercased use names, or module names, one per line.
# mode is "use" or "def". .f90 and .F90 are scanned as raw text.
scan_fortran_names() {
  python3 - "$1" "$2" <<'PY'
import re
import sys

path, mode = sys.argv[1], sys.argv[2]


def strip_comments(text):
    lines = []
    for line in text.splitlines():
        out = []
        quote = None
        i = 0
        n = len(line)
        while i < n:
            c = line[i]
            if quote:
                out.append(c)
                if c == quote:
                    if i + 1 < n and line[i + 1] == quote:
                        out.append(line[i + 1])
                        i += 2
                        continue
                    quote = None
                i += 1
                continue
            if c == "!":
                break
            if c in ("'", '"'):
                quote = c
            out.append(c)
            i += 1
        lines.append("".join(out))
    return lines


def join_continuations(lines):
    out = []
    buf = None
    for line in lines:
        # Comment-only lines are blank once comments are stripped.
        # Free form keeps a trailing-& statement open across those lines.
        if buf is not None and line.strip() == "":
            continue
        piece = line
        if buf is not None:
            piece = piece.lstrip()
            if piece.startswith("&"):
                piece = piece[1:]
        body = piece.rstrip()
        if body.endswith("&"):
            piece = body[:-1]
            buf = piece if buf is None else buf + piece
            continue
        if buf is None:
            out.append(piece)
        else:
            out.append(buf + piece)
            buf = None
    if buf is not None:
        out.append(buf)
    return out


def split_semicolons(line):
    parts = []
    buf = []
    quote = None
    i = 0
    n = len(line)
    while i < n:
        c = line[i]
        if quote:
            buf.append(c)
            if c == quote:
                if i + 1 < n and line[i + 1] == quote:
                    buf.append(line[i + 1])
                    i += 2
                    continue
                quote = None
            i += 1
            continue
        if c in ("'", '"'):
            quote = c
            buf.append(c)
            i += 1
            continue
        if c == ";":
            parts.append("".join(buf))
            buf = []
            i += 1
            continue
        buf.append(c)
        i += 1
    parts.append("".join(buf))
    return parts


def statements(text):
    found = []
    for line in join_continuations(strip_comments(text)):
        for part in split_semicolons(line):
            stmt = part.strip().lower()
            if stmt:
                found.append(stmt)
    return found


use_intrinsic = re.compile(r"^use\s*,\s*intrinsic(?:\s|$|,|:)")
use_non = re.compile(r"^use\s*,\s*non_intrinsic\s*::\s*([a-z_][a-z0-9_]*)")
use_colon = re.compile(r"^use\s*::\s*([a-z_][a-z0-9_]*)")
use_name = re.compile(r"^use\s+([a-z_][a-z0-9_]*)")
name_re = re.compile(r"[a-z_][a-z0-9_]*")
token_re = re.compile(r"[a-z_][a-z0-9_]*|::|[():,&]")


def tokens_of(stmt):
    return token_re.findall(stmt)


def is_name(tok):
    return name_re.fullmatch(tok) is not None


def defined_module(tokens):
    # Exactly "module <name>" and nothing after the name.
    if len(tokens) == 2 and tokens[0] == "module" and is_name(tokens[1]):
        return tokens[1]
    return None


def submodule_stmt(tokens):
    # submodule (ancestor) child
    # submodule (ancestor:parent) child
    # The first name is the ancestor module. The optional second name
    # is the parent submodule of that ancestor. The child is not a module.
    if not tokens or tokens[0] != "submodule" or len(tokens) < 5 or tokens[1] != "(":
        return None
    if tokens[3] == ")" and len(tokens) == 5 and is_name(tokens[2]) and is_name(tokens[4]):
        return (tokens[2], None, tokens[4])
    if (
        len(tokens) == 7
        and tokens[3] == ":"
        and tokens[5] == ")"
        and is_name(tokens[2])
        and is_name(tokens[4])
        and is_name(tokens[6])
    ):
        return (tokens[2], tokens[4], tokens[6])
    return None


with open(path, newline="") as fh:
    text = fh.read()
for stmt in statements(text):
    tokens = tokens_of(stmt)
    parsed = submodule_stmt(tokens)
    if mode == "use":
        if parsed:
            ancestor, parent, _child = parsed
            print("module", ancestor)
            if parent:
                print("sub", ancestor, parent)
            continue
        if use_intrinsic.match(stmt):
            continue
        matched = use_non.match(stmt) or use_colon.match(stmt) or use_name.match(stmt)
        if matched:
            print("module", matched.group(1))
    elif mode == "def":
        defined = defined_module(tokens)
        if defined:
            print("module", defined)
        if parsed:
            ancestor, _parent, child = parsed
            print("sub", ancestor, child)
PY
}

extract_use_names() {
  scan_fortran_names "$1" use
}

extract_defined_modules() {
  scan_fortran_names "$1" def
}

require_tester_modules() {
  local -a compile_files=()
  local -A defined_mod=()
  local -A defined_sub=()
  local f i line kind rest name ancestor child key missing=0
  for f in "${LIB_SOURCES[@]}"; do
    compile_files+=("$f")
  done
  for f in "${APP_MODULES[@]}"; do
    compile_files+=("$f")
  done
  compile_files+=(app/capnpf.f90 app/main.f90)
  for f in "${TEST_MODULES[@]}"; do
    compile_files+=("$f")
  done
  compile_files+=(test/tester.f90)
  for f in "${TEST_PROGRAMS[@]}"; do
    compile_files+=("$f")
  done

  i=0
  for f in "${compile_files[@]}"; do
    if [ ! -f "$f" ]; then
      echo "build-nofpm: ${f} does not exist" >&2
      missing=1
    else
      while IFS= read -r line; do
        [ -n "$line" ] || continue
        kind=${line%% *}
        rest=${line#* }
        if [ "$kind" = module ]; then
          if [ -z "${defined_mod[$rest]+x}" ]; then
            defined_mod[$rest]=$i
          fi
        elif [ "$kind" = sub ]; then
          ancestor=${rest%% *}
          child=${rest#* }
          key="${ancestor}:${child}"
          if [ -z "${defined_sub[$key]+x}" ]; then
            defined_sub[$key]=$i
          fi
        fi
      done < <(extract_defined_modules "$f")
    fi
    i=$((i + 1))
  done

  i=0
  for f in "${compile_files[@]}"; do
    if [ -f "$f" ]; then
      while IFS= read -r line; do
        [ -n "$line" ] || continue
        kind=${line%% *}
        rest=${line#* }
        if [ "$kind" = module ]; then
          name=$rest
          if fortran_builtin "$name"; then
            continue
          fi
          if [ -z "${defined_mod[$name]+x}" ]; then
            echo "build-nofpm: ${f} uses ${name} but no compiled file defines ${name}" >&2
            missing=1
            continue
          fi
          if [ "${defined_mod[$name]}" -gt "$i" ]; then
            echo "build-nofpm: ${f} uses ${name} but ${compile_files[${defined_mod[$name]}]} defines it later" >&2
            missing=1
          fi
        elif [ "$kind" = sub ]; then
          ancestor=${rest%% *}
          child=${rest#* }
          key="${ancestor}:${child}"
          if [ -z "${defined_sub[$key]+x}" ]; then
            echo "build-nofpm: ${f} uses submodule ${key} but no compiled file defines ${key}" >&2
            missing=1
            continue
          fi
          if [ "${defined_sub[$key]}" -gt "$i" ]; then
            echo "build-nofpm: ${f} uses submodule ${key} but ${compile_files[${defined_sub[$key]}]} defines it later" >&2
            missing=1
          fi
        fi
      done < <(extract_use_names "$f")
    fi
    i=$((i + 1))
  done
  if [ "$missing" -ne 0 ]; then
    exit 1
  fi
}

require_tester_modules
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
APP_OBJS=("$OUT/os_errno_c.o")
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
# fpm links every C file under test/ into each test program; rpc_frame_io.c defines rpc_frame_* and needs pthread.
echo "compile: test/rpc_frame_io.c"
with_retries "$CC" -O0 -g -c test/rpc_frame_io.c -o "$OUT/rpc_frame_io.o"
TEST_OBJS+=("$OUT/rpc_frame_io.o")
link_exe "$OUT/test/tester" test/tester.f90 "${TEST_OBJS[@]}" "${LIB_OBJS[@]}" -lpthread

status=0
for suite in "${SUITES[@]}"; do
  echo "== tester $suite"
  if ! "$OUT/test/tester" "$suite"; then
    echo "suite failed: $suite" >&2
    status=3
  fi
done

for prog in "${TEST_PROGRAMS[@]}"; do
  name=$(basename "${prog%.f90}")
  link_exe "$OUT/test/$name" "$prog" "$OUT/rpc_frame_io.o" "${LIB_OBJS[@]}" -lpthread
  echo "== $name"
  if ! "$OUT/test/$name"; then
    echo "test program failed: $name" >&2
    status=3
  fi
done
exit $status

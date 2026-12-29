#!/usr/bin/env bash
# Each altered compiler-only module list must make
# build-nofpm.sh --check-modules exit 1 and name the module or path at
# fault. The list as committed must exit 0. Run from the repository root
# after fpm has fetched test-drive, or set TESTDRIVE_DIR.
set -euo pipefail

cd "$(dirname "$0")/.."
SCRIPT=scripts/build-nofpm.sh
WORK=$(mktemp -d)
trap 'rm -rf "$WORK"' EXIT
# The edited script sources fortran-modflag.sh from its own directory.
cp scripts/fortran-modflag.sh "$WORK/"
fail=0

# expect_reject name message sed-expression
expect_reject() {
  local name=$1 want=$2 expr=$3
  sed -e "$expr" "$SCRIPT" > "$WORK/build.sh"
  if cmp -s "$SCRIPT" "$WORK/build.sh"; then
    echo "$name: edit changed nothing" >&2
    fail=1
    return
  fi
  if bash "$WORK/build.sh" --check-modules 2> "$WORK/err"; then
    echo "$name: accepted" >&2
    fail=1
  elif ! grep -qF "$want" "$WORK/err"; then
    echo "$name: message lacks '$want'" >&2
    cat "$WORK/err" >&2
    fail=1
  else
    echo "$name: rejected"
  fi
}

bash "$SCRIPT" --check-modules
echo "committed list: accepted"

expect_reject drop-depth \
  "test/tester.f90 uses test_depth but no compiled file defines test_depth" \
  '\#^  test/test_depth.f90$#d'
expect_reject arena-after-message \
  "src/capnp_message.f90 uses capnp_arena but src/capnp_arena.F90 defines it later" \
  '\#^  src/capnp_arena.F90$#d; \#^  src/capnp_message.f90$#a\  src/capnp_arena.F90'
expect_reject kitchen-before-common \
  "uses schema__common_capnp but test/generated/common_capnp.f90 defines it later" \
  '\#^  test/generated/kitchen_capnp.f90$#d; \#^  test/generated/common_capnp.f90$#i\  test/generated/kitchen_capnp.f90'
expect_reject testdrive-after-suites \
  "testdrive.F90 defines it later" \
  '\#^  "$TESTDRIVE_DIR/src/testdrive.F90"$#d; \#^  test/test_depth.f90$#a\  "$TESTDRIVE_DIR/src/testdrive.F90"'
expect_reject missing-test-drive \
  "build/no-such-test-drive/src/testdrive.F90 does not exist" \
  's#^TESTDRIVE_DIR=.*#TESTDRIVE_DIR=build/no-such-test-drive#'

exit "$fail"

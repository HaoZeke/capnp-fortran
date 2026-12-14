#!/usr/bin/env bash
# Replay the compiler-only module orders gfortran rejects.
# Each altered list must make --check-modules exit 1, and gfortran -c
# in that same order must fail on the module the check names.
# A use in a comment or a string must not count: that list exits 0
# and gfortran -c of the edited file succeeds.
# A continued statement stays open across one or several comment lines
# and blank lines, with or without a leading & on the next line.
# submodule (m) c requires module m earlier and defines m:c.
# submodule (m:p) c requires module m and submodule m:p earlier and
# defines m:c. A submodule name does not satisfy a use.
# A module definition is exactly "module name". A use of a name that
# only appears in another module statement must exit 1, and gfortran
# -c of that use must fail.
# The list in scripts/build-nofpm.sh must exit 0.
# A TESTDRIVE_DIR with no checkout must make --check-modules exit 1
# and name the missing path. gfortran -c of that path must fail.
set -euo pipefail

ROOT=$(cd "$(dirname "$0")/.." && pwd)
GFC=${FC:-gfortran}
command -v "$GFC" >/dev/null
command -v python3 >/dev/null

if [ -z "${TESTDRIVE_DIR:-}" ]; then
  TESTDRIVE_DIR="$ROOT/build/dependencies/test-drive"
fi
if [ ! -f "$TESTDRIVE_DIR/src/testdrive.F90" ]; then
  echo "test-drive sources not found under $TESTDRIVE_DIR" >&2
  exit 1
fi
export TESTDRIVE_DIR

echo "real list"
(cd "$ROOT" && ./scripts/build-nofpm.sh --check-modules)

WORK=$(mktemp -d)
trap 'rm -rf "$WORK"' EXIT

echo "missing test-drive checkout"
missing_dir="$WORK/no-such-test-drive"
missing_file="$missing_dir/src/testdrive.F90"
missing_ver="$missing_dir/src/testdrive_version.f90"
set +e
(cd "$ROOT" && TESTDRIVE_DIR="$missing_dir" ./scripts/build-nofpm.sh --check-modules) \
  >"$WORK/missing.out" 2>"$WORK/missing.err"
rc=$?
set -e
if [ "$rc" -ne 1 ]; then
  echo "missing test-drive: --check-modules exited $rc" >&2
  cat "$WORK/missing.err" >&2
  exit 1
fi
if ! grep -F "$missing_file" "$WORK/missing.err" >/dev/null \
    || ! grep -F "$missing_ver" "$WORK/missing.err" >/dev/null; then
  echo "missing test-drive: check did not name both paths" >&2
  cat "$WORK/missing.err" >&2
  exit 1
fi
echo "missing test-drive check exit 1"
cat "$WORK/missing.err"
if "$GFC" -c -O0 "$missing_file" -o "$WORK/missing.o" \
    >"$WORK/gf-missing.out" 2>"$WORK/gf-missing.err"; then
  echo "missing test-drive: gfortran -c succeeded" >&2
  exit 1
fi
if ! grep -F "$missing_file" "$WORK/gf-missing.err" >/dev/null; then
  echo "missing test-drive: gfortran did not name $missing_file" >&2
  cat "$WORK/gf-missing.err" >&2
  exit 1
fi
echo "gfortran -c missing testdrive.F90 failed"
cat "$WORK/gf-missing.err"
mkdir -p "$WORK/pristine"
cp -a "$ROOT/src" "$ROOT/test" "$ROOT/app" "$ROOT/scripts" "$WORK/pristine/"

run_cases() {
  python3 - "$WORK" "$TESTDRIVE_DIR" "$1" <<'PY'
import os, re, shutil, subprocess, sys

work, testdrive, phase = sys.argv[1:]
pristine = os.path.join(work, "pristine")
gfc = os.environ.get("FC", "gfortran")
libmods = os.path.join(work, "libmods")
script_name = os.path.join("scripts", "build-nofpm.sh")

def lines_of(path):
    with open(path, newline="") as fh:
        return fh.readlines()

def write_lines(path, lines):
    with open(path, "w", newline="") as fh:
        fh.writelines(lines)

def pop_exact(lines, exact):
    hits = [i for i, line in enumerate(lines) if line == exact]
    if len(hits) != 1:
        raise SystemExit(f"{exact!r} occurs {len(hits)} times")
    return lines.pop(hits[0])

def insert_before(lines, exact, pred):
    item = pop_exact(lines, exact)
    hits = [i for i, line in enumerate(lines) if pred(line)]
    if len(hits) != 1:
        raise SystemExit(f"anchor for {exact!r} occurs {len(hits)} times")
    lines.insert(hits[0], item)

def insert_after(lines, exact, anchor):
    item = pop_exact(lines, exact)
    hits = [i for i, line in enumerate(lines) if line == anchor]
    if len(hits) != 1:
        raise SystemExit(f"{anchor!r} occurs {len(hits)} times")
    lines.insert(hits[0] + 1, item)

def replace_once(path, old, new):
    with open(path, newline="") as fh:
        text = fh.read()
    count = text.count(old)
    if count != 1:
        raise SystemExit(f"{path} contains {old!r} {count} times")
    with open(path, "w", newline="") as fh:
        fh.write(text.replace(old, new, 1))

def is_testdrive(line):
    return (
        line.startswith('  "')
        and "testdrive.F90" in line
        and "testdrive_version" not in line
    )

def drop_testdrive(lines):
    exact = next(line for line in lines if is_testdrive(line))
    pop_exact(lines, exact)

DEPTH = "  test/test_depth.f90\n"
KITCHEN = "  test/generated/kitchen_capnp.f90\n"
COMMON = "  test/generated/common_capnp.f90\n"
CLI = "  test/cli_path.f90\n"
CODECS = "  test/test_codecs.f90\n"
REGRESS = "  test/test_regress.f90\n"
UPGRADE = "  test/generated/upgrade_capnp.f90\n"
TEST_UPGRADE = "  test/test_upgrade.f90\n"
RPC = "  test/test_rpc.f90\n"
SERVERS = "  test/rpc_servers.f90\n"
USE_TD = "   use testdrive, only: unittest_type, error_type, check, test_failed"
USE_DEPTH = "   use test_depth, only: collect_depth"
USE_RPC = "\n   use rpc_servers\n"

cases = [
    {
        "name": "kitchen-before-common",
        "edit": lambda lines: insert_before(lines, KITCHEN, lambda line: line == COMMON),
        "sources": [],
        "check": ("schema__common_capnp", "defines it later"),
        "mod": "schema__common_capnp.mod",
    },
    {
        "name": "depth-before-testdrive",
        "edit": lambda lines: insert_before(lines, DEPTH, is_testdrive),
        "sources": [],
        "check": ("testdrive", "defines it later"),
        "mod": "testdrive.mod",
    },
    {
        "name": "depth-before-testdrive-TestDrive",
        "edit": lambda lines: insert_before(lines, DEPTH, is_testdrive),
        "sources": [("test/test_depth.f90", USE_TD, "   use TestDrive, only: unittest_type, error_type, check, test_failed")],
        "check": ("testdrive", "defines it later"),
        "mod": "testdrive.mod",
    },
    {
        "name": "depth-before-testdrive-USE",
        "edit": lambda lines: insert_before(lines, DEPTH, is_testdrive),
        "sources": [("test/test_depth.f90", USE_TD, "   USE testdrive")],
        "check": ("testdrive", "defines it later"),
        "mod": "testdrive.mod",
    },
    {
        "name": "depth-before-testdrive-colon",
        "edit": lambda lines: insert_before(lines, DEPTH, is_testdrive),
        "sources": [("test/test_depth.f90", USE_TD, "   use :: testdrive")],
        "check": ("testdrive", "defines it later"),
        "mod": "testdrive.mod",
    },
    {
        "name": "depth-before-testdrive-non-intrinsic",
        "edit": lambda lines: insert_before(lines, DEPTH, is_testdrive),
        "sources": [("test/test_depth.f90", USE_TD, "   use, non_intrinsic :: testdrive")],
        "check": ("testdrive", "defines it later"),
        "mod": "testdrive.mod",
    },
    {
        "name": "drop-testdrive",
        "edit": drop_testdrive,
        "sources": [],
        "check": ("testdrive", "no compiled file defines"),
        "mod": "testdrive.mod",
    },
    {
        "name": "drop-depth",
        "edit": lambda lines: pop_exact(lines, DEPTH),
        "sources": [],
        "check": ("test_depth", "no compiled file defines"),
        "mod": "test_depth.mod",
        "share": "drop-depth",
    },
    {
        "name": "drop-depth-TEST_DEPTH",
        "edit": lambda lines: pop_exact(lines, DEPTH),
        "sources": [("test/tester.f90", USE_DEPTH, "   use TEST_DEPTH, only: collect_depth")],
        "check": ("test_depth", "no compiled file defines"),
        "mod": "test_depth.mod",
        "share": "drop-depth",
    },
    {
        "name": "rpc-before-servers",
        "edit": lambda lines: insert_before(lines, RPC, lambda line: line == SERVERS),
        "sources": [],
        "check": ("rpc_servers", "defines it later"),
        "mod": "rpc_servers.mod",
    },
    {
        "name": "rpc-before-servers-RPC_SERVERS",
        "edit": lambda lines: insert_before(lines, RPC, lambda line: line == SERVERS),
        "sources": [("test/test_rpc.f90", USE_RPC, "\n   use RPC_SERVERS\n")],
        "check": ("rpc_servers", "defines it later"),
        "mod": "rpc_servers.mod",
    },
    {
        "name": "cli-after-regress",
        "edit": lambda lines: insert_after(lines, CLI, REGRESS),
        "sources": [],
        "check": ("cli_path", "defines it later"),
        "mod": "cli_path.mod",
    },
    {
        "name": "cli-after-codecs-USE",
        "edit": lambda lines: insert_after(lines, CLI, CODECS),
        "sources": [("test/test_codecs.f90", "   use cli_path, only:", "   USE cli_path, only:")],
        "check": ("cli_path", "defines it later"),
        "mod": "cli_path.mod",
    },
    {
        "name": "upgrade-after-test-Upgrade_Capnp",
        "edit": lambda lines: insert_after(lines, UPGRADE, TEST_UPGRADE),
        "sources": [("test/test_upgrade.f90", "   use upgrade_capnp", "   use Upgrade_Capnp")],
        "check": ("upgrade_capnp", "defines it later"),
        "mod": "upgrade_capnp.mod",
    },
    {
        "name": "kitchen-semicolon-use",
        "edit": lambda lines: insert_before(lines, KITCHEN, lambda line: line == COMMON),
        "sources": [(
            "test/generated/kitchen_capnp.f90",
            "   use schema__common_capnp",
            "   use iso_fortran_env; use schema__common_capnp",
        )],
        "check": ("schema__common_capnp", "defines it later"),
        "mod": "schema__common_capnp.mod",
    },
    {
        "name": "kitchen-continued-use",
        "edit": lambda lines: insert_before(lines, KITCHEN, lambda line: line == COMMON),
        "sources": [(
            "test/generated/kitchen_capnp.f90",
            "   use schema__common_capnp",
            "   use &\n   & schema__common_capnp",
        )],
        "check": ("schema__common_capnp", "defines it later"),
        "mod": "schema__common_capnp.mod",
    },
    {
        "name": "kitchen-cont-comment",
        "edit": lambda lines: insert_before(lines, KITCHEN, lambda line: line == COMMON),
        "sources": [(
            "test/generated/kitchen_capnp.f90",
            "   use schema__common_capnp",
            "   use &\n   ! note\n   & schema__common_capnp",
        )],
        "check": ("schema__common_capnp", "defines it later"),
        "mod": "schema__common_capnp.mod",
    },
    {
        "name": "kitchen-cont-comment-nolead",
        "edit": lambda lines: insert_before(lines, KITCHEN, lambda line: line == COMMON),
        "sources": [(
            "test/generated/kitchen_capnp.f90",
            "   use schema__common_capnp",
            "   use &\n   ! note\n   schema__common_capnp",
        )],
        "check": ("schema__common_capnp", "defines it later"),
        "mod": "schema__common_capnp.mod",
    },
    {
        "name": "kitchen-cont-comments",
        "edit": lambda lines: insert_before(lines, KITCHEN, lambda line: line == COMMON),
        "sources": [(
            "test/generated/kitchen_capnp.f90",
            "   use schema__common_capnp",
            "   use &\n   ! note\n   ! still open\n   & schema__common_capnp",
        )],
        "check": ("schema__common_capnp", "defines it later"),
        "mod": "schema__common_capnp.mod",
    },
    {
        "name": "kitchen-cont-comments-nolead",
        "edit": lambda lines: insert_before(lines, KITCHEN, lambda line: line == COMMON),
        "sources": [(
            "test/generated/kitchen_capnp.f90",
            "   use schema__common_capnp",
            "   use &\n   ! note\n   ! still open\n   schema__common_capnp",
        )],
        "check": ("schema__common_capnp", "defines it later"),
        "mod": "schema__common_capnp.mod",
    },
    {
        "name": "kitchen-cont-blank",
        "edit": lambda lines: insert_before(lines, KITCHEN, lambda line: line == COMMON),
        "sources": [(
            "test/generated/kitchen_capnp.f90",
            "   use schema__common_capnp",
            "   use &\n\n   & schema__common_capnp",
        )],
        "check": ("schema__common_capnp", "defines it later"),
        "mod": "schema__common_capnp.mod",
    },
    {
        "name": "kitchen-cont-blank-nolead",
        "edit": lambda lines: insert_before(lines, KITCHEN, lambda line: line == COMMON),
        "sources": [(
            "test/generated/kitchen_capnp.f90",
            "   use schema__common_capnp",
            "   use &\n\n   schema__common_capnp",
        )],
        "check": ("schema__common_capnp", "defines it later"),
        "mod": "schema__common_capnp.mod",
    },
    {
        "name": "kitchen-cont-blanks",
        "edit": lambda lines: insert_before(lines, KITCHEN, lambda line: line == COMMON),
        "sources": [(
            "test/generated/kitchen_capnp.f90",
            "   use schema__common_capnp",
            "   use &\n\n\n   & schema__common_capnp",
        )],
        "check": ("schema__common_capnp", "defines it later"),
        "mod": "schema__common_capnp.mod",
    },
    {
        "name": "kitchen-cont-blanks-nolead",
        "edit": lambda lines: insert_before(lines, KITCHEN, lambda line: line == COMMON),
        "sources": [(
            "test/generated/kitchen_capnp.f90",
            "   use schema__common_capnp",
            "   use &\n\n\n   schema__common_capnp",
        )],
        "check": ("schema__common_capnp", "defines it later"),
        "mod": "schema__common_capnp.mod",
    },
    {
        "name": "kitchen-cont-gap",
        "edit": lambda lines: insert_before(lines, KITCHEN, lambda line: line == COMMON),
        "sources": [(
            "test/generated/kitchen_capnp.f90",
            "   use schema__common_capnp",
            "   use &\n   ! note\n\n   ! still open\n   & schema__common_capnp",
        )],
        "check": ("schema__common_capnp", "defines it later"),
        "mod": "schema__common_capnp.mod",
    },
    {
        "name": "kitchen-cont-gap-nolead",
        "edit": lambda lines: insert_before(lines, KITCHEN, lambda line: line == COMMON),
        "sources": [(
            "test/generated/kitchen_capnp.f90",
            "   use schema__common_capnp",
            "   use &\n   ! note\n\n   ! still open\n   schema__common_capnp",
        )],
        "check": ("schema__common_capnp", "defines it later"),
        "mod": "schema__common_capnp.mod",
    },
    {
        "name": "kitchen-bang-print-use",
        "edit": lambda lines: insert_before(lines, KITCHEN, lambda line: line == COMMON),
        "sources": [(
            "test/generated/kitchen_capnp.f90",
            "   use schema__common_capnp",
            '   print *, "hi!"; use schema__common_capnp',
        )],
        "check": ("schema__common_capnp", "defines it later"),
        "mod": "use schema__common_capnp",
    },
    {
        "name": "kitchen-bang-print-continued",
        "edit": lambda lines: insert_before(lines, KITCHEN, lambda line: line == COMMON),
        "sources": [(
            "test/generated/kitchen_capnp.f90",
            "   use schema__common_capnp",
            '   print *, &\n      & "hi!"; use schema__common_capnp',
        )],
        "check": ("schema__common_capnp", "defines it later"),
        "mod": "use schema__common_capnp",
    },
    {
        "name": "kitchen-bang-literal-use",
        "edit": lambda lines: insert_before(lines, KITCHEN, lambda line: line == COMMON),
        "sources": [(
            "test/generated/kitchen_capnp.f90",
            "   use schema__common_capnp",
            '   character(len=*), parameter :: bang_use = "hi!"; use schema__common_capnp',
        )],
        "check": ("schema__common_capnp", "defines it later"),
        "mod": "use schema__common_capnp",
    },
    {
        "name": "comment-use-not-counted",
        "edit": lambda lines: None,
        "sources": [(
            "test/addressbook_schema.f90",
            "   implicit none\n",
            "   implicit none\n   ! use schema__common_capnp\n",
        )],
        "accept": True,
        "decoy": "schema__common_capnp",
    },
    {
        "name": "string-use-not-counted",
        "edit": lambda lines: None,
        "sources": [(
            "test/addressbook_schema.f90",
            "   implicit none\n",
            "   implicit none\n   character(len=*), parameter :: decoy_use = \"use schema__common_capnp\"\n",
        )],
        "accept": True,
        "decoy": "schema__common_capnp",
    },
    {
        "name": "module-procedure-not-definition",
        "edit": lambda lines: pop_exact(lines, DEPTH),
        "sources": [
            (
                "test/addressbook_schema.f90",
                "contains\n",
                "   interface probe_iface\n      module procedure test_depth\n   end interface\ncontains\n",
            ),
            (
                "test/addressbook_schema.f90",
                "end module addressbook_schema\n",
                "   subroutine test_depth()\n   end subroutine test_depth\nend module addressbook_schema\n",
            ),
        ],
        "check": ("test_depth", "no compiled file defines"),
        "mod": "test_depth.mod",
    },
]


def add_false_module(name, use_name, insert=None, host="src/capnp_any.f90", extra=None, isolate=False, mod_suffix=".mod"):
    sources = []
    if insert:
        sources.append((
            "src/capnp_message.f90",
            "module capnp_message\n   use capnp_kinds\n",
            "module capnp_message\n" + insert + "\n   use capnp_kinds\n",
        ))
    if host == "src/capnp_any.f90":
        sources.append((
            "src/capnp_any.f90",
            "   use capnp_kinds\n",
            "   use capnp_kinds\n   use " + use_name + "\n",
        ))
    else:
        sources.append((
            host,
            "module capnp_rpc\n   use capnp\n",
            "module capnp_rpc\n   use capnp\n   use " + use_name + "\n",
        ))
    if extra:
        sources.extend(extra)
    cases.append({
        "name": name,
        "edit": lambda lines: None,
        "sources": sources,
        "check": (use_name, "no compiled file defines"),
        "mod": use_name + mod_suffix,
        "unit": host,
        "isolate": isolate,
    })


# Prefix forms that already occur in src/. The second token and the
# procedure name are not modules.
add_false_module("use-recursive", "recursive", extra=[(
    "src/capnp_any.f90",
    "end module capnp_any\n",
    "end module capnp_any\nend module recursive\n",
)])
add_false_module("use-function", "function")
add_false_module("use-size-walk-struct", "size_walk_struct")
add_false_module("use-size-far-plain", "size_far_plain")
add_false_module("use-procedure", "procedure", host="src/capnp_rpc.f90")
add_false_module("use-module-procedure-name", "rpc_send_message_fd", host="src/capnp_rpc.f90")

# Prefix forms named with the src forms. Inserting them must not create
# a module from a prefix or from the procedure name.
add_false_module(
    "use-pure",
    "pure",
    insert="   module pure function probe_pure()",
)
add_false_module(
    "use-probe-pure",
    "probe_pure",
    insert="   module pure function probe_pure()",
)
add_false_module(
    "use-elemental",
    "elemental",
    insert="   module elemental subroutine probe_elem()",
)
add_false_module(
    "use-probe-elem",
    "probe_elem",
    insert="   module elemental subroutine probe_elem()",
)
add_false_module(
    "use-integer-function",
    "integer",
    insert="   module integer function probe_int()",
)
add_false_module(
    "use-probe-int",
    "probe_int",
    insert="   module integer function probe_int()",
)
add_false_module(
    "use-recursive-pure",
    "probe_rp",
    insert="   module recursive pure subroutine probe_rp()",
)
add_false_module(
    "use-impure",
    "impure",
    insert="   module impure subroutine probe_impure()",
)
add_false_module(
    "use-probe-impure",
    "probe_impure",
    insert="   module impure subroutine probe_impure()",
)
add_false_module(
    "use-non-recursive",
    "non_recursive",
    insert="   module non_recursive function probe_nr()",
)
add_false_module(
    "use-probe-nr",
    "probe_nr",
    insert="   module non_recursive function probe_nr()",
)

cases.append({
    "name": "submodule-needs-parent",
    "edit": lambda lines: None,
    "sources": [(
        "src/capnp_kinds.f90",
        "end module capnp_kinds\n",
        "end module capnp_kinds\nsubmodule (capnp_message) probe_child\nend submodule\n",
    )],
    "check": ("capnp_message", "defines it later"),
    "mod": "capnp_message.smod",
    "unit": "src/capnp_kinds.f90",
    "isolate": True,
})
cases.append({
    "name": "submodule-needs-ancestor",
    "edit": lambda lines: None,
    "sources": [(
        "src/capnp_any.f90",
        "end module capnp_any\n",
        "end module capnp_any\nsubmodule (capnp_message:missing_anc) probe_anc\nend submodule\n",
    )],
    "check": ("capnp_message:missing_anc", "no compiled file defines"),
    "mod": "capnp_message@missing_anc.smod",
    "unit": "src/capnp_any.f90",
})

PARENT_SRC = """module probe_parent
   implicit none
   interface
      module subroutine probe_sub()
      end subroutine probe_sub
   end interface
end module
"""
MID_SRC = """submodule (probe_parent) probe_mid
end submodule
"""
DIRECT_SRC = """submodule (probe_parent) probe_child
contains
   module subroutine probe_sub()
   end subroutine probe_sub
end submodule
"""
CHILD_SRC = """submodule (probe_parent:probe_mid) probe_child
contains
   module subroutine probe_sub()
   end subroutine probe_sub
end submodule
"""
B_SRC = """submodule (probe_parent:probe_mid) probe_b
end submodule
"""
DEEP_SRC = """submodule (probe_parent:probe_b) probe_deep
contains
   module subroutine probe_sub()
   end subroutine probe_sub
end submodule
"""
ANC_SRC = """module probe_ancestor
end module
"""
BAD_SRC = """submodule (probe_parent:probe_ancestor) probe_child
end submodule
"""
OTHER_SRC = """module probe_other
   implicit none
   interface
      module subroutine probe_side()
      end subroutine probe_side
   end interface
end module
"""
OTHER_MID_SRC = """submodule (probe_other) probe_mid
contains
   module subroutine probe_side()
   end subroutine probe_side
end submodule
"""
DIFF_SRC = """submodule (probe_parent:probe_mid) probe_child
end submodule
"""
SWAP_SRC = """submodule (probe_mid:probe_parent) probe_swap
end submodule
"""
USE_SRC = """module probe_use
   use probe_mid
end module
"""

def add_sub_case(name, created, order, accept=False, check=None, mod=None):
    def edit(lines, order=tuple(order)):
        hits = [i for i, line in enumerate(lines) if line.startswith("LIB_SOURCES=")]
        if len(hits) != 1:
            raise SystemExit(f"LIB_SOURCES occurs {len(hits)} times")
        at = hits[0] + 1
        for rel in order:
            lines.insert(at, f"  {rel}\n")
            at += 1
    spec = {
        "name": name,
        "edit": edit,
        "sources": [],
        "create": list(created),
        "chain": list(order),
    }
    if accept:
        spec["accept"] = True
    else:
        spec["check"] = check
        spec["mod"] = mod
    cases.append(spec)

add_sub_case(
    "sub-chain-m",
    [("src/probe_parent.f90", PARENT_SRC), ("src/probe_child.f90", DIRECT_SRC)],
    ["src/probe_parent.f90", "src/probe_child.f90"],
    accept=True,
)
add_sub_case(
    "sub-chain-depth-2",
    [
        ("src/probe_parent.f90", PARENT_SRC),
        ("src/probe_mid.f90", MID_SRC),
        ("src/probe_child.f90", CHILD_SRC),
    ],
    ["src/probe_parent.f90", "src/probe_mid.f90", "src/probe_child.f90"],
    accept=True,
)
add_sub_case(
    "sub-chain-depth-3",
    [
        ("src/probe_parent.f90", PARENT_SRC),
        ("src/probe_mid.f90", MID_SRC),
        ("src/probe_b.f90", B_SRC),
        ("src/probe_deep.f90", DEEP_SRC),
    ],
    ["src/probe_parent.f90", "src/probe_mid.f90", "src/probe_b.f90", "src/probe_deep.f90"],
    accept=True,
)
add_sub_case(
    "sub-missing-m",
    [("src/probe_child.f90", DIRECT_SRC)],
    ["src/probe_child.f90"],
    check=("probe_parent", "no compiled file defines"),
    mod="probe_parent.smod",
)
add_sub_case(
    "sub-later-m",
    [("src/probe_child.f90", DIRECT_SRC), ("src/probe_parent.f90", PARENT_SRC)],
    ["src/probe_child.f90", "src/probe_parent.f90"],
    check=("probe_parent", "defines it later"),
    mod="probe_parent.smod",
)
add_sub_case(
    "sub-missing-p",
    [("src/probe_parent.f90", PARENT_SRC), ("src/probe_child.f90", CHILD_SRC)],
    ["src/probe_parent.f90", "src/probe_child.f90"],
    check=("probe_parent:probe_mid", "no compiled file defines"),
    mod="probe_parent@probe_mid.smod",
)
add_sub_case(
    "sub-later-p",
    [
        ("src/probe_parent.f90", PARENT_SRC),
        ("src/probe_child.f90", CHILD_SRC),
        ("src/probe_mid.f90", MID_SRC),
    ],
    ["src/probe_parent.f90", "src/probe_child.f90", "src/probe_mid.f90"],
    check=("probe_parent:probe_mid", "defines it later"),
    mod="probe_parent@probe_mid.smod",
)
add_sub_case(
    "sub-other-ancestor",
    [
        ("src/probe_parent.f90", PARENT_SRC),
        ("src/probe_other.f90", OTHER_SRC),
        ("src/probe_mid.f90", OTHER_MID_SRC),
        ("src/probe_child.f90", DIFF_SRC),
    ],
    ["src/probe_parent.f90", "src/probe_other.f90", "src/probe_mid.f90", "src/probe_child.f90"],
    check=("probe_parent:probe_mid", "no compiled file defines"),
    mod="probe_parent@probe_mid.smod",
)
add_sub_case(
    "sub-swapped",
    [
        ("src/probe_parent.f90", PARENT_SRC),
        ("src/probe_mid.f90", MID_SRC),
        ("src/probe_swap.f90", SWAP_SRC),
    ],
    ["src/probe_parent.f90", "src/probe_mid.f90", "src/probe_swap.f90"],
    check=("probe_mid:probe_parent", "no compiled file defines"),
    mod="probe_mid@probe_parent.smod",
)
add_sub_case(
    "sub-use-name",
    [
        ("src/probe_parent.f90", PARENT_SRC),
        ("src/probe_mid.f90", MID_SRC),
        ("src/probe_use.f90", USE_SRC),
    ],
    ["src/probe_parent.f90", "src/probe_mid.f90", "src/probe_use.f90"],
    check=("probe_mid", "no compiled file defines"),
    mod="probe_mid.mod",
)
add_sub_case(
    "sub-module-as-parent",
    [
        ("src/probe_parent.f90", PARENT_SRC),
        ("src/probe_ancestor.f90", ANC_SRC),
        ("src/probe_child.f90", BAD_SRC),
    ],
    ["src/probe_parent.f90", "src/probe_ancestor.f90", "src/probe_child.f90"],
    check=("probe_parent:probe_ancestor", "no compiled file defines"),
    mod="probe_parent@probe_ancestor.smod",
)

def prepare(spec):
    case = os.path.join(work, spec["name"])
    if phase == "check":
        if os.path.isdir(case):
            shutil.rmtree(case)
        shutil.copytree(pristine, case)
        script = os.path.join(case, script_name)
        lines = lines_of(script)
        spec["edit"](lines)
        write_lines(script, lines)
        for rel, old, new in spec["sources"]:
            replace_once(os.path.join(case, rel), old, new)
        for rel, content in spec.get("create", []):
            path = os.path.join(case, rel)
            os.makedirs(os.path.dirname(path), exist_ok=True)
            with open(path, "w", newline="\n") as fh:
                fh.write(content)
    return case

def gfortran_c(mods, src, err_path, out_path, link_lib=True):
    cmd = [gfc, "-c", "-O0", "-J", mods, "-I", mods]
    if link_lib:
        cmd.append("-I")
        cmd.append(libmods)
    cmd.extend([src, "-o", os.path.join(mods, "unit.o")])
    with open(out_path, "w") as out, open(err_path, "w") as err:
        return subprocess.run(cmd, stdout=out, stderr=err).returncode

def bash_words(body):
    words = []
    for raw in body.splitlines():
        line = raw.split("#", 1)[0].strip()
        if not line:
            continue
        if len(line) >= 2 and line[0] == '"' and line[-1] == '"':
            line = line[1:-1]
        words.append(line)
    return words

def compile_files(case, spec):
    script = os.path.join(case, script_name)
    text = open(script).read()
    found = re.search(r"(?m)^TEST_MODULES=\((.*?)\n\)", text, re.S)
    if not found:
        raise SystemExit("TEST_MODULES missing")
    ordered = []
    for item in bash_words(found.group(1)):
        ordered.append(item.replace("$TESTDRIVE_DIR", testdrive))
    if len(ordered) < 10:
        raise SystemExit(f"{spec['name']}: parsed {len(ordered)} test files")
    ordered.append("test/tester.f90")
    ordered.append("test/reentrancy.f90")
    mods = os.path.join(case, "mods")
    os.makedirs(mods, exist_ok=True)
    share = spec.get("share")
    cache = os.path.join(work, "cache-" + share) if share else None
    ready = os.path.join(cache, "ready") if cache else None
    start = 0
    if ready and os.path.isdir(ready):
        for name in os.listdir(cache):
            src = os.path.join(cache, name)
            if os.path.isfile(src):
                shutil.copy2(src, os.path.join(mods, name))
        start = ordered.index("test/tester.f90")
    failed = False
    err_path = os.path.join(case, "gf.err")
    out_path = os.path.join(case, "gf.out")
    for item in ordered[start:]:
        src = item if item.startswith("/") else os.path.join(case, item)
        rc = gfortran_c(mods, src, err_path, out_path)
        if rc != 0:
            failed = True
            err = open(err_path).read()
            print(f"gfortran -c {item} failed", flush=True)
            sys.stdout.write(err)
            if spec["mod"].lower() not in err.lower():
                raise SystemExit(f"{spec['name']}: gfortran failed without {spec['mod']}")
            if cache and os.path.basename(item) == "tester.f90" and not os.path.isdir(ready):
                os.makedirs(cache, exist_ok=True)
                for name in os.listdir(mods):
                    srcm = os.path.join(mods, name)
                    if os.path.isfile(srcm) and name != "unit.o":
                        shutil.copy2(srcm, os.path.join(cache, name))
                os.makedirs(ready, exist_ok=True)
            break
    if not failed:
        raise SystemExit(f"{spec['name']}: gfortran -c succeeded")

for spec in cases:
    print(f"case {spec['name']}", flush=True)
    case = prepare(spec)
    if phase == "check":
        proc = subprocess.run(
            ["./scripts/build-nofpm.sh", "--check-modules"],
            cwd=case,
            env={**os.environ, "TESTDRIVE_DIR": testdrive},
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
        )
        if spec.get("accept"):
            if proc.returncode != 0:
                sys.stderr.write(proc.stderr)
                raise SystemExit(f"{spec['name']}: --check-modules exited {proc.returncode}")
            decoy = spec.get("decoy")
            if decoy and decoy in proc.stderr:
                sys.stderr.write(proc.stderr)
                raise SystemExit(f"{spec['name']}: check counted {decoy}")
            print(f"case {spec['name']} check exit 0", flush=True)
            continue
        if proc.returncode != 1:
            sys.stderr.write(proc.stderr)
            raise SystemExit(f"{spec['name']}: --check-modules exited {proc.returncode}")
        mod_name, phrase = spec["check"]
        if mod_name not in proc.stderr or phrase not in proc.stderr:
            sys.stderr.write(proc.stderr)
            raise SystemExit(f"{spec['name']}: check did not report {mod_name!r} / {phrase!r}")
        print(proc.stderr, end="", flush=True)
        print(f"case {spec['name']} check exit 1", flush=True)
    else:
        if spec.get("chain"):
            err_path = os.path.join(case, "gf.err")
            out_path = os.path.join(case, "gf.out")
            mods = os.path.join(case, "mods")
            os.makedirs(mods, exist_ok=True)
            failed = False
            for rel in spec["chain"]:
                src = os.path.join(case, rel)
                rc = gfortran_c(mods, src, err_path, out_path, link_lib=False)
                if rc != 0:
                    failed = True
                    err = open(err_path).read()
                    if spec.get("accept"):
                        sys.stdout.write(err)
                        raise SystemExit(f"{spec['name']}: gfortran -c {rel} failed")
                    if spec["mod"].lower() not in err.lower():
                        sys.stdout.write(err)
                        raise SystemExit(f"{spec['name']}: gfortran failed without {spec['mod']}")
                    print(f"gfortran -c {rel} failed", flush=True)
                    sys.stdout.write(err)
                    break
            if spec.get("accept"):
                print(f"case {spec['name']} gfortran exit 0", flush=True)
                continue
            if not failed:
                raise SystemExit(f"{spec['name']}: gfortran -c succeeded")
            print(f"case {spec['name']} gfortran exit 1", flush=True)
            continue
        if spec.get("unit"):
            err_path = os.path.join(case, "gf.err")
            out_path = os.path.join(case, "gf.out")
            mods = os.path.join(case, "mods")
            os.makedirs(mods, exist_ok=True)
            src = os.path.join(case, spec["unit"])
            rc = gfortran_c(mods, src, err_path, out_path, link_lib=not spec.get("isolate"))
            err = open(err_path).read()
            if rc == 0:
                raise SystemExit(f"{spec['name']}: gfortran -c succeeded")
            if spec["mod"].lower() not in err.lower():
                sys.stdout.write(err)
                raise SystemExit(f"{spec['name']}: gfortran failed without {spec['mod']}")
            print(f"gfortran -c {spec['unit']} failed", flush=True)
            sys.stdout.write(err)
            print(f"case {spec['name']} gfortran exit 1", flush=True)
            continue
        if spec.get("accept"):
            err_path = os.path.join(case, "gf.err")
            out_path = os.path.join(case, "gf.out")
            mods = os.path.join(case, "mods")
            os.makedirs(mods, exist_ok=True)
            seen = set()
            for rel, _old, _new in spec["sources"]:
                if rel in seen:
                    continue
                seen.add(rel)
                src = os.path.join(case, rel)
                rc = gfortran_c(mods, src, err_path, out_path)
                if rc != 0:
                    sys.stdout.write(open(err_path).read())
                    raise SystemExit(f"{spec['name']}: gfortran -c {rel} failed")
            print(f"case {spec['name']} gfortran exit 0", flush=True)
            continue
        compile_files(case, spec)
        print(f"case {spec['name']} gfortran exit 1", flush=True)
PY
}

echo "altered lists"
run_cases check

LIBMODS=$WORK/libmods
mkdir -p "$LIBMODS"
echo "precompile library"
python3 - "$ROOT/scripts/build-nofpm.sh" <<'PY' >"$WORK/lib-sources.txt"
import re, sys
text = open(sys.argv[1]).read()
found = re.search(r"(?m)^LIB_SOURCES=\((.*?)\n\)", text, re.S)
if not found:
    raise SystemExit("LIB_SOURCES missing")
count = 0
for raw in found.group(1).splitlines():
    line = raw.split("#", 1)[0].strip()
    if not line:
        continue
    if len(line) >= 2 and line[0] == '"' and line[-1] == '"':
        line = line[1:-1]
    print(line)
    count += 1
if count < 10:
    raise SystemExit(f"parsed {count} library sources")
PY
while IFS= read -r src; do
  [ -n "$src" ] || continue
  echo "  gfortran -c $src"
  if ! "$GFC" -c -O0 -J "$LIBMODS" -I "$LIBMODS" "$ROOT/$src" -o "$LIBMODS/unit.o" \
      >"$WORK/lib.out" 2>"$WORK/lib.err"; then
    echo "library compile failed: $src" >&2
    cat "$WORK/lib.err" >&2
    exit 1
  fi
done <"$WORK/lib-sources.txt"

echo "gfortran altered lists"
run_cases compile

echo "module order check ok"

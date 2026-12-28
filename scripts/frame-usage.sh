#!/bin/bash
# Frame numbers for the depth report.
# Usage: scripts/frame-usage.sh TIP_SRC DEV_SRC OUT_DIR
#
# Compilers come from FC12, FC13, and FC15 when those variables are set.
# Otherwise the script uses gfortran-12, gfortran-13, and gfortran from
# PATH. gfortran-15 is used for FC15 when it is on PATH.
# Object compiles pass -fimplicit-none, -Werror=implicit-interface,
# and -ffree-form, then the chosen -O level, -g, -fstack-usage,
# -fcallgraph-info=su, -J, -c, and -o.
# The message file also passes -fopt-info-inline-optimized-missed and -I.
# The step probe passes -fimplicit-none, -Werror=implicit-interface,
# -ffree-form, the chosen -O level, -g, -I, and -o.
#
# Required tools: gdb, objdump, nm, python3.
#
# Each build directory stores a stamp of this script, the compiler, the
# flags, and the source hashes. A reused OUT_DIR rebuilds a directory
# whose stamp differs, so a stale stack-usage file is not reported.
set -eu
# shellcheck source=fortran-modflag.sh
. "$(dirname "$0")/fortran-modflag.sh"
TIP=${1:?tip source}
DEV=${2:?develop source}
OUT=${3:?output directory}
mkdir -p "$OUT"

need() {
  command -v "$1" >/dev/null 2>&1 || {
    echo "required tool missing: $1" >&2
    exit 1
  }
}
need gdb
need objdump
need nm
need python3

if [[ -z ${FC12:-} ]]; then
  FC12=$(command -v gfortran-12 || true)
fi
if [[ -z ${FC13:-} ]]; then
  FC13=$(command -v gfortran-13 || true)
fi
if [[ -z ${FC15:-} ]]; then
  if command -v gfortran-15 >/dev/null 2>&1; then
    FC15=$(command -v gfortran-15)
  else
    FC15=$(command -v gfortran || true)
  fi
fi
if [[ -z $FC12 || -z $FC13 || -z $FC15 ]]; then
  echo "Set FC12, FC13, and FC15, or put gfortran-12, gfortran-13, and gfortran on PATH." >&2
  exit 1
fi

# Manifest flags. -g, -fstack-usage, and -fcallgraph-info=su are added at compile.
FPM_FLAGS=(-fimplicit-none -Werror=implicit-interface -ffree-form)

short_ver() {
  "$1" -dumpfullversion | awk -F. '{print $1 "." $2}'
}
short_ver "$FC12" > "$OUT/c12.version"
short_ver "$FC13" > "$OUT/c13.version"
short_ver "$FC15" > "$OUT/c15.version"

source_stamp() {
  local src=$1 fc=$2 opt=$3
  {
    printf '%s\n' "$fc" "$opt" "${FPM_FLAGS[*]}"
    sha256sum "$0"
    sha256sum \
      "$src/src/capnp_kinds.f90" \
      "$src/src/capnp_endian.F90" \
      "$src/src/capnp_pointer.f90" \
      "$src/src/capnp_arena.F90" \
      "$src/src/capnp_message.f90"
  } | sha256sum | awk '{print $1}'
}

compile_one() {
  local fc=$1 opt=$2 src=$3 dest=$4
  local modflag
  modflag=$(fortran_modflag "$fc")
  mkdir -p "$dest"
  (
    cd "$dest"
    "$fc" "${FPM_FLAGS[@]}" "$opt" -g -fstack-usage -fcallgraph-info=su \
      "$modflag" . \
      -c "$src/src/capnp_kinds.f90" -o capnp_kinds.o
    "$fc" "${FPM_FLAGS[@]}" "$opt" -g -fstack-usage -fcallgraph-info=su \
      "$modflag" . \
      -c "$src/src/capnp_endian.F90" -o capnp_endian.o
    "$fc" "${FPM_FLAGS[@]}" "$opt" -g -fstack-usage -fcallgraph-info=su \
      "$modflag" . \
      -c "$src/src/capnp_pointer.f90" -o capnp_pointer.o
    "$fc" "${FPM_FLAGS[@]}" "$opt" -g -fstack-usage -fcallgraph-info=su \
      "$modflag" . \
      -c "$src/src/capnp_arena.F90" -o capnp_arena.o
    "$fc" "${FPM_FLAGS[@]}" "$opt" -g -fstack-usage -fcallgraph-info=su \
      -fopt-info-inline-optimized-missed=inline.txt -I . "$modflag" . \
      -c "$src/src/capnp_message.f90" -o capnp_message.o
  )
}

echo "compiling stack-usage objects"
for side in tip dev; do
  if [[ $side == tip ]]; then src=$TIP; else src=$DEV; fi
  for comp in 12 13 15; do
    case $comp in
      12) fc=$FC12 ;;
      13) fc=$FC13 ;;
      15) fc=$FC15 ;;
    esac
    for n in 0 1 2 3; do
      dest=$OUT/$side-c${comp}O$n
      stamp=$(source_stamp "$src" "$fc" "-O$n")
      if [[ -f $dest/stamp && $(cat "$dest/stamp") == "$stamp" && -f $dest/capnp_message.su ]]; then
        continue
      fi
      rm -rf "$dest"
      compile_one "$fc" "-O$n" "$src" "$dest"
      printf '%s\n' "$stamp" > "$dest/stamp"
    done
  done
done

cat > "$OUT/step_probe.f90" << 'EOF'
program step_probe
   use, intrinsic :: iso_fortran_env, only: int32, int64
   use capnp_arena
   use capnp_message
   implicit none
   type(capnp_message_t), target :: msg
   type(capnp_ptr_t) :: root, cur, nxt
   integer :: err, i
   integer(int64) :: words
   call capnp_message_init_builder(msg, err)
   root = capnp_new_struct(msg, 1, 1, err)
   call capnp_set_i32(root, 0_int64, 1_int32, err)
   call capnp_set_root(msg, root, err)
   cur = root
   do i = 2, 40
      nxt = capnp_new_struct(msg, 1, 1, err)
      call capnp_set_i32(nxt, 0_int64, int(i, int32), err)
      call capnp_setp(cur, 0, nxt, err)
      cur = nxt
   end do
   words = capnp_total_size(root, err)
   print *, err, words
   call capnp_message_free(msg)
end program step_probe
EOF

cat > "$OUT/rsp.gdb" << 'EOF'
set pagination off
set confirm off
set breakpoint pending on
break __capnp_message_MOD_size_struct_rec
commands
silent
printf "rsp %p\n", $rsp
continue
end
break __capnp_message_MOD_size_struct_rec.isra.0
commands
silent
printf "rsp %p\n", $rsp
continue
end
run
quit
EOF

echo "measuring rsp steps"
for side in tip dev; do
  for n in 0 1 2 3; do
    dest=$OUT/$side-c12O$n
    if [[ -f $dest/rsp.txt ]]; then
      continue
    fi
    "$FC12" -O$n "${FPM_FLAGS[@]}" -g -I "$dest" "$OUT/step_probe.f90" \
      "$dest/capnp_kinds.o" "$dest/capnp_endian.o" "$dest/capnp_pointer.o" \
      "$dest/capnp_arena.o" "$dest/capnp_message.o" -o "$dest/step_probe"
    gdb -batch -nx -x "$OUT/rsp.gdb" --args "$dest/step_probe" > "$dest/rsp.txt"
  done
done

python3 - "$OUT" << 'PY'
import re, subprocess, sys
from collections import defaultdict
from pathlib import Path

out = Path(sys.argv[1])
tags = [f"c{c}O{o}" for c in (12, 13, 15) for o in range(4)]
comps = {name: (out / f"{name}.version").read_text().strip() for name in ("c12", "c13", "c15")}


def fold_name(name):
    name = name.rsplit(":", 1)[-1]
    name = re.sub(r"^__capnp_(?:message|arena)_MOD_", "", name)
    return re.sub(r"\.(?:constprop|isra|part)(?:\.\d+)?$", "", name)


def load_su(path):
    rows = []
    best = {}
    for line in Path(path).read_text().splitlines():
        bits = line.split("\t")
        if len(bits) < 2:
            continue
        loc, size = bits[0], int(bits[1])
        qual = bits[2] if len(bits) > 2 else ""
        name = loc.rsplit(":", 1)[-1]
        lineno = int(loc.split(":")[-2])
        folded = fold_name(name)
        rows.append((folded, name, size, lineno, qual))
        prev = best.get(folded)
        if prev is None or size > prev[0]:
            best[folded] = (size, name, qual, lineno)
    return best, rows


def load_graph(path):
    text = Path(path).read_text(errors="replace")
    nodes = {}
    for m in re.finditer(r'node:\s*\{\s*title:\s*"([^"]+)"\s*label:\s*"([^"]*)"', text):
        nodes[m.group(1)] = m.group(2).split("\\n")[0]
    g = defaultdict(set)
    for m in re.finditer(
        r'edge:\s*\{\s*sourcename:\s*"([^"]+)"\s*targetname:\s*"([^"]+)"', text
    ):
        g[m.group(1)].add(m.group(2))
        g[m.group(2)]
    return nodes, g


def cyclic_names(path):
    nodes, g = load_graph(path)
    idx, low, on, stack = {}, {}, set(), []
    comps, index = [], 0

    def strong(v):
        nonlocal index
        idx[v] = low[v] = index
        index += 1
        stack.append(v)
        on.add(v)
        for w in g.get(v, ()):
            if w not in idx:
                strong(w)
                low[v] = min(low[v], low[w])
            elif w in on:
                low[v] = min(low[v], idx[w])
        if low[v] == idx[v]:
            comp = []
            while True:
                w = stack.pop()
                on.remove(w)
                comp.append(w)
                if w == v:
                    break
            comps.append(comp)

    for v in list(g):
        if v not in idx:
            strong(v)
    names = set()
    self_loops = []
    for comp in comps:
        self_edge = len(comp) == 1 and comp[0] in g.get(comp[0], ())
        if len(comp) > 1 or self_edge:
            for n in comp:
                names.add(fold_name(nodes.get(n, n)))
            if self_edge:
                self_loops.append(fold_name(nodes.get(comp[0], comp[0])))
    return names, sorted(set(self_loops))


def prologue(obj, su_name):
    text = subprocess.check_output(["nm", str(obj)], text=True, errors="replace")
    addr = None
    names = [su_name]
    if not su_name.startswith("__"):
        names.append("__capnp_message_MOD_" + su_name)
    for line in text.splitlines():
        parts = line.split()
        if len(parts) < 3:
            continue
        if parts[2] in names:
            addr = parts[0]
            break
    if addr is None:
        return -1
    start = int(addr, 16)
    dump = subprocess.check_output(
        ["objdump", "-d", f"--start-address={start}", f"--stop-address={start + 160}", str(obj)],
        text=True,
        errors="replace",
    )
    pushes = 0
    sub = None
    for line in dump.splitlines():
        if re.search(r"\bpushq?\b", line):
            pushes += 8
        m = re.search(r"\bsub\s+\$(0x[0-9a-fA-F]+|\d+),%rsp", line)
        if m:
            imm = m.group(1)
            sub = int(imm, 16) if imm.startswith("0x") else int(imm)
            break
    if sub is None and pushes == 0:
        return 8
    return pushes + (0 if sub is None else sub) + 8


def opened_inlines(path):
    if not path.exists():
        return 0
    n = 0
    for line in path.read_text(errors="replace").splitlines():
        if "Inlined opened" in line and "capnp_list_len" in line:
            n += 1
    return n


def size_of(table, name):
    row = table.get(name)
    if row is None:
        return None
    return row[0]


cycle_over = []
nonrec_over = []
copy_fast = []
pull_rows = []
cycle_flags = defaultdict(lambda: ["n"] * len(tags))
list_lines = [
    "compiler\topt\ttip_su\ttip_symbol\ttip_qual\ttip_prologue\ttip_opened"
    "\tdev_su\tdev_symbol\tdev_qual\tdev_prologue"
]
opened_lines = [
    "compiler\topt\ttip_inlines\tdev_inlines\topened_qual\topened_su"
    "\tdev_opened_qual\tdev_opened_su"
]
struct_lines = ["tag\tside\tsu\tsymbol\tqual"]
step_lines = ["side\topt\tbytes\tcount\tunique"]
list_over = []

for i, tag in enumerate(tags):
    comp = comps[tag[:3]]
    opt = "-" + tag[3:]
    tip_dir = out / f"tip-{tag}"
    dev_dir = out / f"dev-{tag}"
    tb, trows = load_su(tip_dir / "capnp_message.su")
    db, drows = load_su(dev_dir / "capnp_message.su")
    cyc, self_loops = cyclic_names(tip_dir / "capnp_message.ci")
    (out / f"self-{tag}.txt").write_text("\n".join(self_loops) + "\n")
    for name in sorted(set(tb) | set(db) | cyc):
        if name not in tb and name not in cyc:
            continue
        tip = size_of(tb, name)
        dev = size_of(db, name)
        if tip is None:
            continue
        on = name in cyc
        if dev is None:
            above = on
            delta = 0
            dev_n = -1
        else:
            delta = tip - dev
            above = delta > 0
            dev_n = dev
        if on and above:
            cycle_over.append((tag, name, tip, dev_n, delta, 1))
        if (not on) and above:
            nonrec_over.append((tag, name, tip, dev_n, delta))
    for name in cyc:
        cycle_flags[name][i] = "Y"
    copy_fast.append((tag, size_of(tb, "copy_fast") or -1, size_of(db, "copy_fast") or -1))

    def pulls(rows):
        found = [(ln, sz) for folded, name, sz, ln, qual in rows if folded == "pull"]
        found.sort()
        return found

    for order, (ln, sz) in enumerate(pulls(trows)):
        pull_rows.append((tag, "tip", order, ln, sz))
    for order, (ln, sz) in enumerate(pulls(drows)):
        pull_rows.append((tag, "develop", order, ln, sz))

    def frame_of(table, obj):
        size, symbol, qual, _ln = table["capnp_list_len"]
        return size, symbol, qual, prologue(obj, symbol)

    tsize, tsym, tqual, tpro = frame_of(tb, tip_dir / "capnp_message.o")
    dsize, dsym, dqual, dpro = frame_of(db, dev_dir / "capnp_message.o")
    opened = opened_inlines(tip_dir / "inline.txt")
    dev_opened = opened_inlines(dev_dir / "inline.txt")
    def opened_frame(table):
        row = table.get("opened")
        if row is None:
            return "", -1
        size, _sym, qual, _ln = row
        return qual, size

    oqual, osize = opened_frame(tb)
    doqual, dosize = opened_frame(db)
    opened_lines.append(
        f"{comp}\t{opt}\t{opened}\t{dev_opened}\t{oqual}\t{osize}\t{doqual}\t{dosize}"
    )
    list_lines.append(
        f"{comp}\t{opt}\t{tsize}\t{tsym}\t{tqual}\t{tpro}\t{opened}"
        f"\t{dsize}\t{dsym}\t{dqual}\t{dpro}"
    )
    if tsize > dsize or (tpro >= 0 and dpro >= 0 and tpro > dpro):
        list_over.append((comp, opt, tsize, dsize, tpro, dpro))
    for side, table in (("tip", tb), ("dev", db)):
        row = table.get("size_struct_rec")
        if row:
            ssize, ssym, squal, _ln = row
            struct_lines.append(f"{tag}\t{side}\t{ssize}\t{ssym}\t{squal}")


def arena_size(path):
    best = None
    for line in Path(path).read_text().splitlines():
        bits = line.split("\t")
        if len(bits) < 2:
            continue
        if fold_name(bits[0].rsplit(":", 1)[-1]) != "capnp_arena_alloc":
            continue
        size = int(bits[1])
        best = size if best is None else max(best, size)
    return best


for tag in tags:
    tip_a = arena_size(out / f"tip-{tag}" / "capnp_arena.su")
    dev_a = arena_size(out / f"dev-{tag}" / "capnp_arena.su")
    if tip_a is None or dev_a is None or tip_a <= dev_a:
        continue
    nonrec_over.append((tag, "capnp_arena_alloc", tip_a, dev_a, tip_a - dev_a))

for side, opt in [(s, f"-O{n}") for s in ("tip", "dev") for n in range(4)]:
    text = (out / f"{side}-c12O{opt[2]}" / "rsp.txt").read_text(errors="replace")
    vals = [int(m.group(1), 16) for m in re.finditer(r"rsp (0x[0-9a-fA-F]+)", text)]
    gaps = [vals[i] - vals[i + 1] for i in range(len(vals) - 1)]
    gaps = [g for g in gaps if g > 0]
    uniq = sorted(set(gaps))
    if len(uniq) != 1 or len(gaps) < 2:
        print("RSP", side, opt, uniq, len(vals))
        sys.exit(1)
    step_lines.append(f"{side}\t{opt}\t{uniq[0]}\t{len(gaps)}\t{uniq[0]}")


def write(name, rows):
    (out / name).write_text("\n".join(rows) + "\n")


write("listlen.tsv", list_lines)
write("struct-su.tsv", struct_lines)
write("steps.tsv", step_lines)
lines = ["tag\tname\ttip\tdevelop\tdelta\tcyclic"]
for rec in cycle_over:
    lines.append("\t".join(str(x) for x in rec))
write("cycle-above.tsv", lines)
lines = ["tag\tname\ttip\tdevelop\tdelta"]
for rec in nonrec_over:
    lines.append("\t".join(str(x) for x in rec))
write("nonrec-above.tsv", lines)
lines = ["name\tflags"]
for name in sorted(cycle_flags):
    lines.append(name + "\t" + "".join(cycle_flags[name]))
write("cycles.tsv", lines)
lines = ["tag\ttip\tdevelop\tdelta"]
for tag, tip, dev in copy_fast:
    lines.append(f"{tag}\t{tip}\t{dev}\t{tip - dev}")
write("copy-fast.tsv", lines)
lines = ["tag\tside\torder\tline\tsize"]
for rec in pull_rows:
    lines.append("\t".join(str(x) for x in rec))
write("pulls.tsv", lines)
write("opened.tsv", opened_lines)

acc = [r for r in cycle_over if r[0] == "c12O3" and r[1].startswith("capnp_list_")]
far = [r for r in cycle_over if r[0] == "c15O3" and r[1] == "copy_far_struct_slot"]
dep = [r for r in cycle_over if r[1] == "copy_depth"]
arena = [r for r in nonrec_over if r[1] == "capnp_arena_alloc" and r[0].endswith("O3")]
named = len(acc) + len(far) + len(dep)
if named != len(cycle_over):
    print("OPT CELLS unclassified", len(cycle_over) - named)
    sys.exit(1)
opt_lines = [
    "kind\tcount",
    f"c12O3_list_accessor\t{len(acc)}",
    f"copy_far_struct_slot_c15O3\t{len(far)}",
    f"copy_depth\t{len(dep)}",
    f"cyclic\t{len(cycle_over)}",
    f"capnp_arena_alloc_O3\t{len(arena)}",
]
write("opt-cells.tsv", opt_lines)

print("FOLD constprop isra part")
print("SIZE_STRUCT_REC_RSP")
print("\n".join(step_lines))
print("CAPNP_LIST_LEN")
print("\n".join(list_lines))
print("LIST_OVER", len(list_over))
for rec in list_over:
    print("LIST_OVER", "\t".join(str(x) for x in rec))
print("SIZE_STRUCT_REC_SU")
print("\n".join(struct_lines))
print("OPT_CELLS")
print("\n".join(opt_lines))
print("OPENED")
print("\n".join(opened_lines))
print(f"cycle above {len(cycle_over)}")
print(f"nonrec above {len(nonrec_over)}")
for rec in cycle_over:
    print("CYCLE", "\t".join(str(x) for x in rec))
PY

echo FRAME_USAGE_OK

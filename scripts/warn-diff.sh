#!/bin/bash
# New warnings of the tip library against develop.
# Usage: scripts/warn-diff.sh TIP_SRC DEV_SRC OUT_DIR
#
# Compilers come from FC12, FC13, and FC15 when those variables are set.
# Otherwise the script uses gfortran-12, gfortran-13, and gfortran from
# PATH. gfortran-15 is used for FC15 when it is on PATH.
# fpm must be on PATH.
#
# The library build passes fpm --compiler, --build-dir, and --flag.
# The flag value is -O0, -Wall, -Wextra, and -Wunused-dummy-argument.
# A differing test passes those four flags, then -I, -J, -c, and -o.
# A warning is new when that warning text is more common on the tip.
# Test warnings count as new.
set -eu
# shellcheck source=fortran-modflag.sh
. "$(dirname "$0")/fortran-modflag.sh"
TIP=${1:?tip source}
DEV=${2:?develop source}
OUT=${3:?output directory}
mkdir -p "$OUT"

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
FPM=$(command -v fpm || true)
if [[ -z $FPM ]]; then
  echo "fpm is required" >&2
  exit 1
fi

FLAGS="-O0 -Wall -Wextra -Wunused-dummy-argument"

build_one() {
  local fc=$1 tree=$2 dest=$3
  rm -rf "$dest"
  mkdir -p "$dest"
  (
    cd "$tree"
    "$FPM" build --compiler "$fc" --build-dir "$dest" --flag "$FLAGS"
  ) > "$dest/build.log" 2>&1
}

echo "compiling warning builds"
for comp in 12 13 15; do
  case $comp in
    12) fc=$FC12 ;;
    13) fc=$FC13 ;;
    15) fc=$FC15 ;;
  esac
  build_one "$fc" "$TIP" "$OUT/c${comp}-tip"
  build_one "$fc" "$DEV" "$OUT/c${comp}-dev"
  ver=$("$fc" -dumpfullversion | awk -F. '{print $1 "." $2}')
  printf '%s\n' "$ver" > "$OUT/c${comp}.version"
  mod=$(find "$OUT/c${comp}-tip" -name capnp.mod -printf '%h\n' -quit)
  mkdir -p "$OUT/c${comp}-tests"
  : > "$OUT/c${comp}-tests/tests.log"
  for src in "$TIP"/test/*.f90; do
    base=$(basename "$src")
    if [[ -f $DEV/test/$base ]] && cmp -s "$src" "$DEV/test/$base"; then
      continue
    fi
    "$fc" $FLAGS -I "$mod" "$(fortran_modflag "$fc")" "$OUT/c${comp}-tests" -c "$src" \
      -o "$OUT/c${comp}-tests/${base}.o" >> "$OUT/c${comp}-tests/tests.log" 2>&1 || true
  done
done

python3 - "$OUT" << 'PY'
import sys
from collections import Counter
from pathlib import Path

out = Path(sys.argv[1])

def warnings(path):
    counts = Counter()
    if not path.exists():
        return counts
    for line in path.read_text(errors="replace").splitlines():
        if "Warning:" not in line:
            continue
        counts[line.split("Warning:", 1)[1].strip()] += 1
    return counts

rows = []
new_total = 0
for comp in ("12", "13", "15"):
    ver = (out / f"c{comp}.version").read_text().strip()
    tip = warnings(out / f"c{comp}-tip" / "build.log")
    dev = warnings(out / f"c{comp}-dev" / "build.log")
    tests = warnings(out / f"c{comp}-tests" / "tests.log")
    extra = []
    for text, count in sorted(tip.items()):
        over = count - dev.get(text, 0)
        if over > 0:
            extra.extend([text] * over)
    for text, count in sorted(tests.items()):
        extra.extend([text] * count)
    new_total += len(extra)
    rows.append(
        f"WARN compiler={ver} tip={sum(tip.values())} "
        f"develop={sum(dev.values())} tests={sum(tests.values())} new={len(extra)}"
    )
    for text in extra:
        rows.append(f"NEW {ver} {text}")
rows.append(f"WARN new={new_total}")
(out / "warns.log").write_text("\n".join(rows) + "\n")
print("\n".join(rows))
if new_total != 0:
    sys.exit(1)
PY

echo WARN_DIFF_OK

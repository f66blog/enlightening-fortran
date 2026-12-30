#!/bin/sh
# -gpu with Metal on a Mac with Apple silicon: every test of the GPU is made twice, with -mac (the CPU) and with
# -mac -gpu-always, and the outputs (without the lines of time) must be the same.
#   sh tests/compare_metal.sh [outdir]            FLAGS="-fast" for further options for both
# Tests with subnormal numbers may differ, because the GPU takes them as 0 (MANUAL.md, "MacのGPU").
# Every program gets a new name, because macOS remembers the signature of a file with an old name.
cd "$(dirname "$0")/.." || exit 1
SRC=$(pwd)
OUT=${1-out_metal}
rm -rf "$OUT"; mkdir -p "$OUT" || exit 1
ID=$(date +%Y%m%d%H%M%S)
same=0; bad=0
for f in tests/x7[4-9]_*.f90 tests/x8[0-9]_*.f90 tests/x9[0-8]_*.f90 tests/x113_ieee.f90 tests/x115_axpy.f90 \
         tests/x116_long.f90 tests/x117_borrow.f90; do
  b=$(basename "$f" .f90)
  ./enfor -mac $FLAGS "$f" -o "$OUT/$b-c-$ID" > "$OUT/$b.c.log" 2>&1 || { echo "--   $b: $(head -1 "$OUT/$b.c.log")"; continue; }
  if ! ./enfor -mac -gpu-always $FLAGS "$f" -o "$OUT/$b-g-$ID" > "$OUT/$b.g.log" 2>&1; then
    echo "FAIL $b: $(head -1 "$OUT/$b.g.log")"; bad=$((bad + 1)); continue
  fi
  chmod +x "$OUT/$b-c-$ID" "$OUT/$b-g-$ID"           # if the compiler was not made for this system
  (cd "$OUT" && "./$b-c-$ID" < /dev/null 2> "$b.c.err"; echo "exit $?") | grep -v '^time:' > "$OUT/$b.c.out"
  (cd "$OUT" && ENFOR_GPU_REPORT=1 "./$b-g-$ID" < /dev/null 2> "$b.g.err"; echo "exit $?") | grep -v '^time:' \
    > "$OUT/$b.g.out"
  n=$(grep -c ' iterations in ' "$OUT/$b.g.err")
  if cmp -s "$OUT/$b.c.out" "$OUT/$b.g.out"; then
    echo "OK   $b: the GPU ran $n times"; same=$((same + 1))
  else
    echo "FAIL $b: the GPU ran $n times"; diff "$OUT/$b.c.out" "$OUT/$b.g.out" | head -10; bad=$((bad + 1))
  fi
done
echo "same: $same  different: $bad  (all in $OUT)"
[ "$bad" = 0 ]

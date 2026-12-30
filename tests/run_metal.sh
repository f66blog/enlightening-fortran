#!/bin/bash
# -gpu with Metal, without a Mac: the programs made with -mac -gpu-always run in tests/macload.c, which has a strict
# replacement of Metal and of the Objective-C runtime (tests/fake_metal.c). It translates the programs for the GPU (MSL)
# with g++ for AArch64 and tests/msl_shim.h, and runs them on the CPU. The output must be the same as with -linux (CPU).
# usage: ./run_metal.sh [files]      needs Linux (x86-64), qemu-aarch64-static and g++-aarch64-linux-gnu
#   default: all tests of the GPU (29); FLAGS="-fast": further options for both; FAKE_METAL_REPORT=1: what is left of the objects
#   at the end; ENFOR_GPU_REPORT=1 is set
cd "$(dirname "$0")" || exit 1
HERE=$(pwd)
L=$(mktemp); aarch64-linux-gnu-gcc -O1 -w -o $L macload.c -Wl,--no-as-needed -lm -lpthread -ldl || exit 1
QEMU=${QEMU-qemu-aarch64-static -L /usr/aarch64-linux-gnu $L}
export FAKE_METAL_SHIM=$HERE ENFOR_GPU_REPORT=1
D=$(mktemp -d); same=0; bad=0
[ $# = 0 ] && set -- x7[4-9]_*.f90 x8[0-9]_*.f90 x9[0-8]_*.f90 x113_ieee.f90 x115_axpy.f90 x116_long.f90 x117_borrow.f90
for f in "$@"; do b=$(basename "$f" .f90)
  mkdir -p "$D/$b.l" "$D/$b.m"
  timeout 60 ../enfor -linux $FLAGS "$f" -o "$D/$b.l/p" > "$D/$b.l.log" 2>&1 || { echo "--   $b: $(head -1 "$D/$b.l.log")"; continue; }
  timeout 60 ../enfor -mac -gpu-always $FLAGS "$f" -o "$D/$b.m/p" > "$D/$b.m.log" 2>&1 || { echo "FAIL $b: $(head -1 "$D/$b.m.log")"; bad=$((bad+1)); continue; }
  chmod +x "$D/$b.l/p" "$D/$b.m/p"
  (cd "$D/$b.l"; TZ=UTC timeout ${T:-600} ./p < /dev/null 2> /dev/null | grep -v '^time:' > ../$b.l.out; echo "code ${PIPESTATUS[0]}" >> ../$b.l.out)
  (cd "$D/$b.m"; TZ=UTC timeout ${T:-600} $QEMU ./p < /dev/null 2> ../$b.m.err | grep -v '^time:' > ../$b.m.out; echo "code ${PIPESTATUS[0]}" >> ../$b.m.out)
  sed -i '/ld.so.preload/d' "$D/$b.m.err"
  runs=$(grep -c ' iterations in ' "$D/$b.m.err")
  if ! grep -q 'can run on the GPU' "$D/$b.m.log"; then
    if cmp -s "$D/$b.l.out" "$D/$b.m.out"; then same=$((same+1)); echo "--   $b: the same, without constructs for the GPU"
    else bad=$((bad+1)); echo "DIFF $b: without constructs for the GPU"; fi
  elif cmp -s "$D/$b.l.out" "$D/$b.m.out" && [ $runs -gt 0 ] && ! grep -q -e '^fake metal' -e '^metal: the' -e 'note: the CPU' "$D/$b.m.err"; then
    same=$((same+1)); echo "OK   $b: the GPU ran $runs times"
  else bad=$((bad+1)); echo "DIFF $b: $(diff "$D/$b.l.out" "$D/$b.m.out" | grep -c '^>') lines, the GPU ran $runs times; $(grep -m1 -e 'fake metal' -e 'metal: the' -e 'note: the CPU' "$D/$b.m.err" | cut -c1-100)"; fi
done
rm -f $L
echo "$same the same, $bad different; results in $D"

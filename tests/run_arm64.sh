#!/bin/bash
# Compares the programs of tests and samples: -arm64 (or TARGET=riscv64) with -linux (both from the same compiler).
# TARGET=mac: the programs for macOS run in the loader tests/macload.c, which has the functions of libSystem; tests/compare_mac.sh
# does the same on a Mac.
# usage: [FLAGS="-check"] ./run_arm64.sh [files]        needs Linux (x86-64) and qemu-aarch64-static (qemu-riscv64-static)
TARGET=${TARGET-arm64}
[ $TARGET = riscv64 ] && QEMU=${QEMU-qemu-riscv64-static -L /usr/riscv64-linux-gnu}
cd "$(dirname "$0")" || exit 1
if [ $TARGET = mac ]; then
  L=$(mktemp); aarch64-linux-gnu-gcc -O1 -w -o $L macload.c -Wl,--no-as-needed -lm -lpthread -ldl || exit 1
  QEMU=${QEMU-qemu-aarch64-static -L /usr/aarch64-linux-gnu $L}
fi
D=$(mktemp -d); same=0; bad=0
[ $# = 0 ] && set -- t[0-9]*.f90 s[0-9]*.f90 x1*.f90 x7[238]*.f90 ../samples/*.f90
for f in "$@"; do b=$(basename "$f" .f90); s=$f
  case $b in heat_mod) continue;; heat) s="../samples/heat_mod.f90 $f";; esac
  mkdir -p "$D/$b.l" "$D/$b.w"
  timeout 60 ../enfor -linux $FLAGS $s -o "$D/$b.l/p" > "$D/$b.l.log" 2>&1 || { echo "--   $b: $(grep -m1 error "$D/$b.l.log" | cut -c1-90)"; continue; }
  timeout 60 ../enfor -$TARGET $FLAGS $s -o "$D/$b.w/p" > "$D/$b.w.log" 2>&1 || { echo "FAIL $b: $(head -1 "$D/$b.w.log")"; bad=$((bad+1)); continue; }
  chmod +x "$D/$b.l/p" "$D/$b.w/p"
  (cd "$D/$b.l"; TZ=UTC timeout ${T:-60} ./p < /dev/null > ../$b.l.out 2> ../$b.l.err; echo "code $?" >> ../$b.l.out)
  (cd "$D/$b.w"; TZ=UTC timeout ${T:-60} ${QEMU-qemu-aarch64-static -L /usr/aarch64-linux-gnu} ./p < /dev/null > ../$b.w.out 2> ../$b.w.err; echo "code $?" >> ../$b.w.out)
  sed -i '/ld.so.preload/d' "$D/$b.w.err"
  if cmp -s "$D/$b.l.out" "$D/$b.w.out" && cmp -s "$D/$b.l.err" "$D/$b.w.err"; then same=$((same+1))
  else bad=$((bad+1)); echo "DIFF $b: $(diff "$D/$b.l.out" "$D/$b.w.out" | grep -c '^>') lines; $(head -1 "$D/$b.w.err" | cut -c1-100)"; fi
done
echo "$same the same, $bad different; results in $D"

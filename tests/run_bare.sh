#!/bin/bash
# Compares the programs of tests and samples: -riscv32 (without an operating system, on the computer virt of QEMU) with
# -linux (both from the same compiler). There is one output only, the serial port, so both outputs are put together.
# usage: [FLAGS="-check"] ./run_bare.sh [files]        needs Linux (x86-64) and qemu-system-riscv32
cd "$(dirname "$0")" || exit 1
C=${C-../enfor}
D=$(mktemp -d); same=0; bad=0
[ $# = 0 ] && set -- t[0-9]*.f90 s[0-9]*.f90 x1*.f90 x7[238]*.f90 ../samples/*.f90
for f in "$@"; do b=$(basename "$f" .f90); s=$f
  case $b in heat_mod|corep4x|screen*|touch|interrupt*|ripples|tasks*|windows|console|shell|sdcard|card_test|app|apps|stars|wc|zeta_window|note|speed) continue;; heat) s="../samples/heat_mod.f90 $f";; esac
  mkdir -p "$D/$b.l"
  timeout 60 $C -linux $FLAGS $s -o "$D/$b.l/p" > "$D/$b.l.log" 2>&1 || { echo "--   $b: $(grep -m1 error "$D/$b.l.log" | cut -c1-90)"; continue; }
  timeout 60 $C -riscv32 $FLAGS $s -o "$D/$b.w" > "$D/$b.w.log" 2>&1 || { echo "FAIL $b: $(head -1 "$D/$b.w.log")"; bad=$((bad+1)); continue; }
  chmod +x "$D/$b.l/p"
  (cd "$D/$b.l"; TZ=UTC timeout ${T:-60} ./p < /dev/null > ../$b.l.out 2>&1; echo "code $?" >> ../$b.l.out)
  (printf '\004' | timeout ${T:-60} qemu-system-riscv32 -M virt -bios none -m ${M:-512} -display none -monitor none -serial stdio -kernel "$D/$b.w" 2>&1; echo "code ${PIPESTATUS[1]}") | tr -d '\r' > "$D/$b.w.out"
  if cmp -s "$D/$b.l.out" "$D/$b.w.out"; then same=$((same+1))
  else bad=$((bad+1)); echo "DIFF $b: $(diff -a "$D/$b.l.out" "$D/$b.w.out" | grep -a '^>' | head -${N:-2} | cut -c1-110 | tr '\n' '|')"; fi
done
echo "$same the same, $bad different; results in $D"

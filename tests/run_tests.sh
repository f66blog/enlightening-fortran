#!/bin/bash
# Compares every tNN program under DOSBox with gfortran.
# usage: CWSDPMI=/path/CWSDPMI.EXE [FLAGS=-check] ./run_tests.sh
cd "$(dirname "$0")" || exit 1
D=$(mktemp -d)
cp "${CWSDPMI:-../CWSDPMI.EXE}" "$D/CWSDPMI.EXE" || exit 1
for f in t[0-9]*.f90; do b=$(echo "${f%%_*}" | tr a-z A-Z)
  ../enfor -dos $FLAGS "$f" -o "$D/$b.EXE" || exit 1
  printf "$b.EXE > $b.OUT\r\n" >> "$D/RUN.BAT"
done
cat > "$D/dosbox.conf" <<C
[cpu]
cputype=386_slow
cycles=max
[dosbox]
memsize=16
[autoexec]
mount c $D
c:
call run.bat
exit
C
SDL_VIDEODRIVER=dummy SDL_AUDIODRIVER=dummy timeout ${T:-150} dosbox -conf "$D/dosbox.conf" -noconsole > "$D/dosbox.log" 2>&1
for f in t[0-9]*.f90; do b=$(echo "${f%%_*}" | tr a-z A-Z)
  gfortran -w -O0 -fno-range-check -J"$D" "$f" -o "$D/ref" && "$D/ref" > "$D/$b.ref" 2>/dev/null
  tr -d '\r' < "$D/$b.OUT" > "$D/$b.dos"
  if cmp -s "$D/$b.ref" "$D/$b.dos"; then echo "OK   $f ($(wc -l < "$D/$b.ref") lines)"
  else echo "DIFF $f: $(diff "$D/$b.ref" "$D/$b.dos" | grep -c '^>') of $(wc -l < "$D/$b.ref") lines differ"; fi
done
echo "results in $D"

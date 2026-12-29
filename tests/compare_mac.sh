#!/bin/sh
# Compare the -mac port against the -linux reference, test by test.
#
#   on a Linux box (enfor built there):   sh tests/compare_mac.sh -linux out_linux
#   on this Mac (enfor built here):        sh tests/compare_mac.sh -mac   out_mac
#   (with FLAGS="-parallel" for more options)
#   then, on either machine:                diff -rq out_linux out_mac
#
# Each test's stdout (plus a final "exit N") goes to <outdir>/<name>.out, and compiler/runtime messages to
# <outdir>/<name>.err. A unique binary path per test is used because macOS caches a code signature per path
# (reusing one path makes the second run die with Killed: 9). Only the portable tests are run (not the GPU,
# parallel, C-binding or Windows ones, which -mac does not translate yet).
cd "$(dirname "$0")/.." || exit 1          # the source/ directory
SRC=$(pwd)
T=$1; OUT=$2
command -v timeout > /dev/null || timeout() { shift; "$@"; }       # macOS has none
[ -n "$OUT" ] || { echo "usage: $0 <-linux|-arm64|-mac> <outdir>"; exit 2; }
rm -rf "$OUT"; mkdir -p "$OUT" "$OUT/bin"
for f in tests/t[0-9]*.f90 tests/s[0-9]*.f90 tests/x10*.f90 tests/x11*.f90; do
  b=$(basename "$f" .f90)
  bin="$SRC/$OUT/bin/$b"
  if ./enfor $T $FLAGS "$f" -o "$bin" > "$OUT/$b.err" 2>&1; then
    chmod +x "$bin"
    rm -rf "$OUT/w"; mkdir -p "$OUT/w"       # a clean working directory per test (they make temp files)
    (cd "$OUT/w"; TZ=UTC timeout 60 $QEMU "$bin" < /dev/null > "$SRC/$OUT/$b.out" 2>> "$SRC/$OUT/$b.err"
     echo "exit $?" >> "$SRC/$OUT/$b.out")
  else
    echo "COMPILE-FAIL" > "$OUT/$b.out"
  fi
done
rm -rf "$OUT/bin" "$OUT/w"
echo "wrote $OUT (set QEMU=qemu-aarch64-static ... when using -arm64 on x86-64 Linux)"

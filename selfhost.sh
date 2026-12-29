#!/bin/sh
# Compiles the compiler with itself under Linux or macOS, twice, and compares the results.
#   self/enfor       made by the present ./enfor for this system (or for the one in $1, like -riscv64)
#   self/gen3         made by self/enfor - must be the same, byte for byte
#   self/m_lib64.f90  the runtime library lib/*.f90 - must be the same as src/m_lib64.f90
#   self/enfor.exe   the compiler as a Windows program
case "${1:-$(uname -s)-$(uname -m)}" in
  -*) T=$1;; Darwin-*) T=-mac;; Linux-aarch64) T=-arm64;; Linux-riscv64) T=-riscv64;; *) T=-linux;;
esac
cd "$(dirname "$0")/src" || exit 1
mkdir -p ../self/a ../self/b
rm -f ../self/a/enfor ../self/b/enfor ../self/enfor       # macOS remembers the signature of an old file
../enfor -v $T -o ../self/a/enfor @files.txt || exit 1
chmod +x ../self/a/enfor                                    # if the first one was made by gfortran
../self/a/enfor -v -o ../self/b/enfor @files.txt || exit 1
cmp ../self/a/enfor ../self/b/enfor && echo "generations 2 and 3 are the same"
cp ../self/b/enfor ../self/enfor
../self/enfor -library -o ../self/m_lib64.f90 ../lib/r_num.f90 ../lib/r_io.f90 ../lib/r_mem.f90 r_math.f90
cmp ../self/m_lib64.f90 m_lib64.f90 && echo "the library is the same"
../self/enfor -v -win -o ../self/enfor.exe @files.txt

# Compares the output of all tests with -rv32linux (on qemu-riscv32, a processor without registers for real numbers) with
# that of -linux. sh run_rv32linux.sh; programs that show times or need C functions, a screen or 1.6 GB of memory differ
Q="qemu-riscv32 -cpu rv32,f=off,d=off,v=off,c=off,zca=off,zfa=off,zcf=off,zcd=off"
D=${TMPDIR:-/tmp}/rv32linux; T=$(pwd); same=0
mkdir -p $D
for f in t[0-9]*.f90 s[0-9]*.f90 x[0-9]*.f90; do
  rm -rf $D/a $D/b; mkdir $D/a $D/b
  ../enfor -linux $f -o $D/a/p > /dev/null 2>&1 || continue
  ../enfor -rv32linux $f -o $D/b/p > /dev/null 2>&1 || { echo "not translated: $f"; continue; }
  chmod +x $D/a/p $D/b/p
  (cd $D/a; TZ=UTC timeout 60 ./p < /dev/null > ../a.txt 2>&1; echo "code $?" >> ../a.txt)
  (cd $D/b; TZ=UTC timeout 300 $Q ./p < /dev/null > ../b.txt 2>&1; echo "code $?" >> ../b.txt)
  if cmp -s $D/a.txt $D/b.txt; then same=$((same+1)); else echo "different: $f"; fi
done
echo "same: $same"

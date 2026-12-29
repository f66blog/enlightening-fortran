# makes bare32.bin (QEMU) and bare32p4.bin (ESP32-P4): the pieces for RISC-V with 32 bits. The C code must not use the
# registers for real(4), because the translated program has its numbers there
CC=${CC:-riscv64-linux-gnu-gcc}
K="-fcall-saved-a5 -fcall-saved-a6 -fcall-saved-a7 -fcall-saved-t3 -fcall-saved-t4 -fcall-saved-t5 -fcall-saved-t6"
F="-march=rv32ima_zicsr_zifencei -mabi=ilp32 -mcmodel=medany -mno-relax -nostdlib -static -ffreestanding -fno-pic -fno-jump-tables"
O="-O2 -fno-tree-loop-distribute-patterns -fno-strict-aliasing -msmall-data-limit=0 -fno-asynchronous-unwind-tables -ffixed-gp"
for v in "bare32" "bare32p4 -DP4"; do
set -- $v
$CC $F $O $K $2 $T -Wall -o $1.elf -Wl,--build-id=none -Wl,-Ttext=0 -Wl,-N -Wl,--no-warn-rwx-segments bare32.s bare32.c &&
riscv64-linux-gnu-objcopy -O binary -j .text -j .rodata $1.elf $1.bin && ls -l $1.bin
done

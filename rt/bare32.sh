# makes bare32.bin (QEMU), bare32p4.bin (ESP32-P4), bare32s31.bin (ESP32-S31) and lin32.bin (Linux): the pieces for RISC-V
# with 32 bits. The C code must not use the registers for real(4), because the translated program has its numbers there
CC=${CC:-riscv64-linux-gnu-gcc}
K="-fcall-saved-a5 -fcall-saved-a6 -fcall-saved-a7 -fcall-saved-t3 -fcall-saved-t4 -fcall-saved-t5 -fcall-saved-t6"
F="-march=rv32ima_zicsr_zifencei -mabi=ilp32 -mcmodel=medany -mno-relax -nostdlib -static -ffreestanding -fno-pic -fno-jump-tables"
O="-O2 -fno-tree-loop-distribute-patterns -fno-strict-aliasing -msmall-data-limit=0 -fno-asynchronous-unwind-tables -ffixed-gp"
for v in "bare32" "bare32p4 -DP4" "bare32s31 -DP4 -DS31" "lin32"; do
set -- $v
C=bare32.c; A=; [ $1 = lin32 ] && C=lin32.c && A=-Wa,--defsym,LIN32=1
$CC $F $O $K $2 $3 $T -Wall -o $1.elf -Wl,--build-id=none -Wl,-Ttext=0 -Wl,-N -Wl,--no-warn-rwx-segments $A bare32.s $C &&
riscv64-linux-gnu-objcopy -O binary -j .text -j .rodata $1.elf $1.bin && ls -l $1.bin
done

# generic subprograms (Fortran 2028): programs that check themselves and print PASS
# usage: python3 valid.py [compiler [option ...]]      needs Linux (x86-64); valid.txt: "!@ name" starts a program,
# "!> text" at its end is the expected output (without regard to blanks)
import os, re, subprocess, sys, tempfile
args = sys.argv[1:] or ['../enfor']
here = os.path.dirname(os.path.abspath(__file__))
parts = re.split(r'(?m)^!@ (\S+)\n', open(os.path.join(here, 'valid.txt'), encoding='latin-1', newline='').read().replace('\r', ''))
bad = 0
arm = 'ARM' in os.environ                    # ARM=1: with -arm64 under qemu, ARM=riscv64: with -riscv64
riscv = os.environ.get('ARM') == 'riscv64'
bare = os.environ.get('ARM') == 'riscv32'     # ARM=riscv32: with -riscv32 on qemu-system-riscv32
with tempfile.TemporaryDirectory() as d:
    for name, text in zip(parts[1::2], parts[2::2]):
        f, x = os.path.join(d, name + '.f90'), os.path.join(d, name)
        open(f, 'w', encoding='latin-1', newline='\n').write(text)
        p = subprocess.run(args + ['-riscv32' if bare else '-riscv64' if riscv else '-arm64' if arm else '-linux', f, '-o', x], capture_output=True, timeout=60)
        out = p.stdout + p.stderr
        ok = p.returncode == 0
        if ok:
            os.chmod(x, 0o755)
            if bare:
                p = subprocess.run('qemu-system-riscv32 -M virt -bios none -m 512 -display none -monitor none -serial stdio -kernel'.split() + [x],
                                   capture_output=True, timeout=60, cwd=d, input=b'\x04')
            else:
                p = subprocess.run((['qemu-riscv64-static' if riscv else 'qemu-aarch64-static'] if arm else []) + [x], capture_output=True, timeout=60, cwd=d)
            out = p.stdout + p.stderr
            ok = p.returncode == 0 and (b'PASS' in out or b'PASS' not in text.encode('latin-1'))
            want = re.findall(r'(?m)^!> (.*)', text)     # expected output, if given
            if want and out.decode('latin-1').split() != ' '.join(want).split():
                ok = False
        if not ok:
            bad += 1
            print(name + ':', out.decode('latin-1').strip()[:200])
print('programs', len(parts) // 2, ' bad', bad)

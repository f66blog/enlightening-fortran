# traceback after run time errors: python3 traceback.py [compiler [option ...]]      needs Linux (x86-64)
# traceback.txt: "!@ name [options]" starts a program, "!& file" a further source file of it (the first one without),
# "!> text" is a line of the expected error output; "*" stands for any number. The options say how the programs are
# translated, one after the other ("." for nothing); without them four times: as they are, with -O0, -fast and -check.
# WIN=path of tests/runpe64 (gcc -O1 -pie runpe64.c -o runpe64): the same with the programs for Windows
# GFORTRAN=1: compares the lines with those of gfortran -g -fbacktrace
# SYSTEMS="-arm64 -mac ...": other systems than -linux (and -win with WIN): -arm64 and -riscv64 with qemu-aarch64 and
# qemu-riscv64 (QEMU_ARM64, QEMU_RISCV64 to change them), -mac with qemu-aarch64 and MACLOAD=path of tests/macload.c made
# for AArch64 (aarch64-linux-gnu-gcc -O1 -w -o macload macload.c -Wl,--no-as-needed -lm -lpthread -ldl), -32 with
# RUNPE=path of tests/runpe.c, -dos with RUNHW=path of tests/runhw.c (only the errors that are not exceptions), -wasm
# with Node.js and wasm/run.js (NODE to change it), or with BROWSER=chromium (firefox, webkit) in a browser by
# tests/run_browser.js; -wasm -fast without -check has no table: only the message
import os, re, shlex, subprocess, sys, tempfile
args = sys.argv[1:] or ['../enfor']
here = os.path.dirname(os.path.abspath(__file__))
parts = re.split(r'(?m)^!@ ([^\n]+)\n', open(os.path.join(here, 'traceback.txt'), encoding='latin-1').read())
win = os.environ.get('WIN')
arm = shlex.split(os.environ.get('QEMU_ARM64', 'qemu-aarch64 -L /usr/aarch64-linux-gnu'))
runners = {'-linux': [], '-win': [win], '-arm64': arm, '-mac': arm + [os.environ.get('MACLOAD', 'macload')],
           '-riscv64': shlex.split(os.environ.get('QEMU_RISCV64', 'qemu-riscv64 -L /usr/riscv64-linux-gnu')),
           '-32': [os.environ.get('RUNPE', 'runpe')], '-dos': [os.environ.get('RUNHW', 'runhw')],
           '-wasm': shlex.split(os.environ.get('NODE', 'node')) + [os.path.join(here, '..', 'wasm', 'run.js')
                                                                if not os.environ.get('BROWSER') else
                                                                os.path.join(here, 'run_browser.js')]}
WASM_PLAIN = {m: 'Runtime error: invalid memory access or stack overflow (see option -stack)' for m in
              ('Runtime error: invalid memory access', 'Runtime error: stack overflow (see option -stack)')}
CRASHES = ('Runtime error: integer division', 'Runtime error: stack overflow', 'Runtime error: invalid memory')
systems = ['-linux'] + (['-win'] if win else []) + os.environ.get('SYSTEMS', '').split()
bad = runs = 0


def same(want, got):
    if len(want) != len(got):
        return False
    return all(re.fullmatch(re.escape(w).replace(r'\*', r'\d+'), g) for w, g in zip(want, got))


def gfortran_lines(d, files, x):            # names and lines of the frames of the program
    if subprocess.run(['gfortran', '-g', '-fbacktrace', '-O0', '-J', d] + files + ['-o', x], capture_output=True).returncode:
        return None
    p = subprocess.run([x], capture_output=True, cwd=d, timeout=60)
    found, name = [], None
    for l in p.stderr.decode('latin-1').split('\n'):
        m = re.search(r' in (\S+)', l)
        if m:
            name = re.sub(r'^__\w+_MOD_', '', m.group(1))
        m = re.search(r'at \S*?([^/\s]+):(\d+)', l)
        if m and name not in (None, 'main') and m.group(1) in [os.path.basename(f) for f in files]:
            found.append((name, m.group(1), int(m.group(2))))
    return found


with tempfile.TemporaryDirectory() as d:
    for head, text in zip(parts[1::2], parts[2::2]):
        name, *options = head.split()
        files = []
        for k, piece in enumerate(re.split(r'(?m)^!& (\S+)\n', '!& ' + name + '\n' + text)[1:]):
            if k % 2 == 0:
                fname = piece
            else:
                files.append((fname, piece))
        if files[0][1].strip() == '' or files[0][1].lstrip().startswith('!&'):
            files = files[1:]
        paths = []
        for fname, body in files:
            body = re.sub(r'(?m)^!>.*\n?', '', body)
            path = os.path.join(d, fname + '.f90')
            open(path, 'w', encoding='latin-1', newline='\n').write(body)
            paths.append(path)
        want = re.findall(r'(?m)^!> (.*)$', text)
        for opt in [[o] if o != '.' else [] for o in options] or [[], ['-O0'], ['-fast'], ['-check']]:
            for system in systems:
                if system in ('-32', '-dos') and ('-fast' in opt or '-parallel' in opt):
                    continue                # only for 64-bit programs
                if system in ('-win', '-wasm') and '-parallel' in opt:
                    continue                # tests/runpe64.c has no threads, WebAssembly no -parallel
                if system == '-dos' and want and want[0].startswith(CRASHES):
                    continue                # DOS programs leave exceptions to the DPMI host
                runs += 1
                expect = want
                if system == '-wasm' and '-fast' in opt and '-check' not in opt:
                    expect = want[:1]       # -wasm -fast: no table, as -notraceback; then the old messages
                x = os.path.join(d, name + ('.exe' if system in ('-win', '-32', '-dos') else ''))
                p = subprocess.run(args + [system] + opt + paths + ['-o', x], capture_output=True, timeout=120)
                if p.returncode:
                    bad += 1
                    print(name, ' '.join(opt), system, 'not translated:', p.stdout.decode('latin-1').strip()[:200])
                    continue
                os.chmod(x, 0o755)
                p = subprocess.run(runners[system] + [x], capture_output=True, cwd=d, timeout=60)
                got = p.stderr.decode('latin-1').replace('\r', '').split('\n')
                got = [l for l in got if l and 'ld.so' not in l]
                if os.environ.get('SHOW'):
                    print('!@', name, ' '.join(opt), system, *got, sep='\n')
                if expect != want and got == [WASM_PLAIN.get(w, w) for w in expect]:
                    got = expect
                if not same(expect, got):
                    bad += 1
                    print(name, ' '.join(opt), system, 'differs:')
                    print('  ' + '\n  '.join(got[:12]))
        if os.environ.get('GFORTRAN') and want and '-check' not in options:
            ours = []
            for l in want[1:]:
                m = re.fullmatch(r'  (\S+) +(\S+):(\d+)(  \((\S+) times\))?', l)
                if not m or m.group(5) == '*' or l.strip().startswith('...'):
                    ours = None
                    break
                ours += [(m.group(1), m.group(2), int(m.group(3)))] * int(m.group(5) or 1)
            g = gfortran_lines(d, paths, os.path.join(d, name + '.g'))
            if ours is not None and g is not None and ours != g:
                bad += 1
                print(name, 'differs from gfortran:', g[:6])


def big_program(n):                         # n procedures that are all used, then a recursion until the stack overflows
    lines = ['module filler', '  implicit none', 'contains']    # (the translation puts deep behind all of them)
    for k in range(1, n + 1):
        lines += [f'  integer function f{k}(x)', '    integer, intent(in) :: x', f'    f{k} = x + {k}',
                  f'    if (f{k} > 1000000) f{k} = f{k} / 3', f'  end function f{k}']
    lines += ['end module filler', 'program big', '  use filler', '  implicit none', '  integer :: s', '  s = 0']
    lines += [f'  s = f{k}(s)' for k in range(1, n + 1)]
    lines += ['  print *, s', '  print *, deep(1)', 'contains',
              '  recursive integer function deep(k) result(r)', '    integer, intent(in) :: k', '    integer :: a(4)',
              '    a = k', '    r = deep(k + 1) + a(2)', '  end function deep', 'end program big']
    at = {l.strip(): i + 1 for i, l in enumerate(lines)}
    want = ['Runtime error: stack overflow (see option -stack)',
            '  deep      big.f90:*',              # the start of deep or a = k: where the stack runs out
            f"  deep      big.f90:{at['r = deep(k + 1) + a(2)']}  (* times)", f"  big       big.f90:{at['print *, deep(1)']}"]
    return '\n'.join(lines) + '\n', want


# a large map and a deep recursion: the traceback has to be quick (BIG_TIME seconds for each run, BIG=0: not this one)
if os.environ.get('BIG', '1') != '0':
    with tempfile.TemporaryDirectory() as d:
        text, want = big_program(int(os.environ.get('BIG_PROCEDURES', '3000')))
        path = os.path.join(d, 'big.f90')
        open(path, 'w').write(text)
        for system in systems:
            if system == '-dos':
                continue
            runs += 1
            x = os.path.join(d, 'big' + ('.exe' if system in ('-win', '-32', '-dos') else ''))
            p = subprocess.run(args + [system, '-stack', '2048', path, '-o', x], capture_output=True, timeout=600)
            if p.returncode:
                bad += 1
                print('big', system, 'not translated:', p.stdout.decode('latin-1').strip()[:200])
                continue
            os.chmod(x, 0o755)
            try:
                p = subprocess.run(runners[system] + [x], capture_output=True, cwd=d,
                                   timeout=float(os.environ.get('BIG_TIME', '20')))
            except subprocess.TimeoutExpired:
                bad += 1
                print('big', system, 'too slow')
                continue
            got = [l for l in p.stderr.decode('latin-1').replace('\r', '').split('\n') if l and 'ld.so' not in l]
            if os.environ.get('SHOW'):
                print('!@ big', system, *got, sep='\n')
            if not same(want, got):
                bad += 1
                print('big', system, 'differs:')
                print('  ' + '\n  '.join(got[:12]))
print('runs', runs, ' bad', bad)

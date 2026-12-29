# programs with one mistake each: python3 invalid.py [-v] [compiler [option ...]]
# invalid.txt: "!@ name" starts a program, "!E text" marks the line of the message and gives a part of it
import re, subprocess, sys, tempfile, os
args = sys.argv[1:]
verbose = '-v' in args
gf = '-g' in args                          # what does gfortran say?
args = [a for a in args if a not in ('-v', '-g')] or ['../enfor']
here = os.path.dirname(os.path.abspath(__file__))
parts = re.split(r'(?m)^!@ (\S+)[^\n]*\n', open(os.path.join(here, 'invalid.txt'), encoding='latin-1').read())


def complete(text):                        # adds implicit none (on the same line) and a main program
    if 'implicit none' not in text and not re.search(r'(?m)^ +use\b.*!E', text):
        text = re.sub(r'(?m)^((?:program|module) \w+(?:\n +use [^\n!]*)*)$', r'\1; implicit none', text)
    if not re.search(r'(?m)^program', text):
        text += 'program main; implicit none; end program\n'
    return text


bad = 0
with tempfile.TemporaryDirectory() as d:
    for name, text in zip(parts[1::2], parts[2::2]):
        f = os.path.join(d, name + '.f90')
        text = complete(text)
        open(f, 'w', encoding='latin-1', newline='\n').write(text)
        want = [(i + 1, l.split('!E')[1].strip()) for i, l in enumerate(text.split('\n')) if '!E' in l]
        p = subprocess.run(args + [f, '-o', os.path.join(d, 'x.exe')], capture_output=True, timeout=60)
        out = (p.stdout + p.stderr).decode('latin-1').replace('\r', '')
        m = re.search(r':(\d+): error: (.*)', out)
        if not want:                       # a valid one
            ok = p.returncode == 0 and not m
        else:
            ok = m is not None and int(m[1]) == want[0][0] and want[0][1] in m[2]
        bad += not ok
        if verbose or not ok:
            print(name + ':', 'ok  ' if ok else 'BAD ', m[1] + ': ' + m[2] if m else out.strip()[:200] or 'accepted')
        if gf:
            g = subprocess.run(['gfortran', '-w', '-std=f2018', '-fsyntax-only', '-J' + d, f], capture_output=True, text=True).stderr
            g1 = re.search(r'Error: .*', g)
            if (g1 is None) == bool(want):
                print('    gfortran:', g1[0] if g1 else 'accepts')
print('programs', len(parts) // 2, ' bad', bad)

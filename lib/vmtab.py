# vmtab.py - writes rt/vmath.inc, the constants of rt/vmath.asm, from the numbers in src/r_math.f90
# usage: python3 vmtab.py < ../src/r_math.f90 > ../rt/vmath.inc
import re, struct, sys
text = re.sub(r'!.*', '', sys.stdin.read())
text = re.sub(r'&\s*\n\s*', ' ', text)
val = {}
for kind, names in re.findall(r'(real\(8\)|integer\(8\)), parameter :: (.*)', text):
    if '[' in names:
        m = re.match(r'(\w+)\(0:\d+\) = \[(.*)\]', names)
        items = [(m.group(1), m.group(2).split(','))]
    else:
        items = [(a.strip(), [b]) for a, b in re.findall(r'([\w ]+)=([^,]*)', names)]
    for name, v in items:
        if kind[0] == 'r':
            val[name] = [struct.unpack('<Q', struct.pack('<d', float(x.replace('d', 'e'))))[0] for x in v]
        else:
            val[name] = [int(x.strip().replace('_8', '')) & (2**64 - 1) for x in v]
h = lambda x: '0x%016X' % x
print('; made by lib/vmtab.py - do not edit')
def table(name, columns):
    print(name + ':')
    for row in zip(*columns):
        print('        dq ' + ','.join(map(h, row)))
print('        align 32,db 0')
table('LOG_TAB', [val['log_c'], val['log_inv'], val['log_high'], val['log_low']])
table('EXP_TAB', [val['power_bits'], val['power_low']])
table('ATAN_TAB', [val['atan_high'], val['atan_low']])
print('        align 32,db 0')
for name in ('SHIFTER LARGEST SMALLEST UPPER PER_STEP STEP_HIGH STEP_LOW EXP_C LN2_HIGH LN2_LOW LOG_A LOG_B LOG_N '
             'LOG10_HIGH LOG10_LOW TWO_BY_PI PIO2_1 PIO2_2 PIO2_3 PIO2_HIGH PIO2_LOW SIN_C COS_C ATAN_C SINH_C COSH_C ASIN_C PI_LOW').split():
    v = val[name]
    for i, x in enumerate(v):
        print('        same %s, %s' % (name if len(v) == 1 else '%s%d' % (name, i), h(x)))

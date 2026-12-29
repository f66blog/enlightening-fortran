# mathgen.py - prints the constants of r_math.f90 (needs mpmath): tables, and polynomials that are nearly the best
# ones (Chebyshev interpolation of the function divided by its first terms)
from mpmath import *
import struct
mp.prec=300
def d(x): return float(mpf(x))
def bits(x):
    n=struct.unpack('<q',struct.pack('<d',x))[0]; return n
def lit(x):
    x=float(x); s=repr(x)
    if 'e' in s: return s.replace('e','d')
    return s+'d0'
out=[]
def scalar(name,x): out.append('  real(8), parameter :: %s = %s'%(name,lit(x)))
def table(name,first,v,kind='real(8)'):
    f=(lambda x: lit(x)) if kind=='real(8)' else (lambda x:'%d_8'%x if kind=='integer(8)' else '%d'%x)
    out.append('  %s, parameter :: %s(%d:%d) = [ &'%(kind,name,first,first+len(v)-1))
    line='   '
    for i,x in enumerate(v):
        t=' '+f(x)+(',' if i<len(v)-1 else ']')
        if len(line+t)>118: out.append(line+' &'); line='   '
        line+=t
    out.append(line)
def trunc(x,b):   # b bits, rounded
    x=mpf(x); e=floor(log(abs(x),2)); s=mpf(2)**(b-1-e); return nint(x*s)/s
def cheb(f,a,b,n):
    # polynomial of degree n-1 for f on [a,b], coefficients in ascending order
    c=chebyfit(f,[a,b],n); return [mpf(x) for x in reversed(c)]
def refine(f,a,b,n,name):
    cs=[d(x) for x in cheb(f,a,b,n)]
    err=max(abs(polyval([mpf(c) for c in reversed(cs)],x)-f(x)) for x in linspace(a+(b-a)*mpf('1e-9'),b,300))
    out.append('  ! error 2**(%.1f)'%float(log(err,2)))
    table(name,0,cs)
def note(s): out.append('  ! '+s)
# ---- exp
N=64
note('exp: 2**(j/64) = the number with the bits power_bits(j) + j * 2**46, times 1 + power_low(j)')
scalar('PER_STEP',N/log(2))
h=trunc(log(2)/N,53-20); scalar('STEP_HIGH',h); scalar('STEP_LOW',log(2)/N-h)
b=[];l=[]
for j in range(N):
    t=mpf(2)**(mpf(j)/N); f=d(t); b.append(bits(f)-(j<<46)); l.append(t/mpf(f)-1)
table('power_bits',0,b,'integer(8)'); table('power_low',0,l)
r0=log(2)/N/2*mpf('1.001')
def ex(r): return (exp(r)-1-r)/r**2 if abs(r)>mpf('1e-30') else mpf(1)/2
refine(ex,-r0,r0,4,'EXP_C')
# ---- log
note('log: for bits from OFF + i * 2**45 the centre c = log_c(i), 1/c, log(c)')
OFF=0x3fe6000000000000
cs=[];iv=[];lh=[];ll=[]
for i in range(128):
    c=struct.unpack('<d',struct.pack('<q',OFF+(2*i+1<<44)))[0]
    cs.append(c); iv.append(1/mpf(c)); hh=nint(log(mpf(c))*mpf(2)**42)/mpf(2)**42; lh.append(hh); ll.append(log(mpf(c))-hh)
table('log_c',0,cs); table('log_inv',0,iv); table('log_high',0,lh); table('log_low',0,ll)
h=nint(log(2)*mpf(2)**42)/mpf(2)**42; scalar('LN2_HIGH',h); scalar('LN2_LOW',log(2)-h)
r1=mpf(2)**-8*mpf('1.001')
def l1(r): return (log1p(r)-r+r*r/2)/r**3 if abs(r)>mpf('1e-25') else mpf(1)/3
def log1p(r): return log(1+mpf(r))
note('(log(1+r) - r + r**2/2) / r**3 for |r| < 2**-8, 2**-7 (more accurate) and 2**-4')
refine(l1,-r1,r1,4,'LOG_A')
r2=mpf(2)**-7*mpf('1.001'); refine(l1,-r2,r2,7,'LOG_B')
r3=mpf(2)**-4*mpf('1.0001'); refine(l1,-r3,r3,11,'LOG_N')
i10=1/log(10); h=trunc(i10,26); scalar('LOG10_HIGH',h); scalar('LOG10_LOW',i10-h)
# ---- sin, cos
note('pi/2 in pieces of 33 bits')
scalar('TWO_BY_PI',2/pi)
p=pi/2; p1=floor(p*mpf(2)**32)/mpf(2)**32; p2=floor((p-p1)*mpf(2)**66)/mpf(2)**66; p3=p-p1-p2
scalar('PIO2_1',p1); scalar('PIO2_2',p2); scalar('PIO2_3',p3)
scalar('PIO2_HIGH',d(p)); scalar('PIO2_LOW',p-mpf(d(p))); scalar('PI_LOW',pi-mpf(d(pi)))
ph=trunc(p,26)
if ph>p: ph-=mpf(2)**-25
scalar('PIO2_UPPER',ph); scalar('PIO2_REST',mpf(d(p))-ph)
note('2/pi in digits to the base 2**30')
q=2/pi; w=[]
mp.prec=1600; q=2/pi
for i in range(46): q=q*2**30; k=int(floor(q)); w.append(k); q-=k
mp.prec=300
table('two_pi',1,w,'integer')
z0=(pi/4)**2*mpf('1.0001')
def s(z): x=sqrt(z); return (sin(x)-x+x**3/6)/x**5 if z>mpf('1e-20') else mpf(1)/120
def s1(z): x=sqrt(z); return (sin(x)-x)/x**3 if z>mpf('1e-25') else -mpf(1)/6
def c(z): return (cos(sqrt(z))-1+z/2)/z**2 if z>mpf('1e-25') else mpf(1)/24
note('(sin(x) - x) / x**3 and (cos(x) - 1 + x**2/2) / x**4 as functions of x**2')
refine(s1,mpf('1e-24'),z0,6,'SIN_C'); refine(c,mpf('1e-24'),z0,6,'COS_C')
# ---- atan
note('atan(j/64)')
v=[atan(mpf(j)/64) for j in range(65)]
table('atan_high',0,[d(x) for x in v]); table('atan_low',0,[x-mpf(d(x)) for x in v])
def at(z): x=sqrt(z); return (atan(x)-x)/x**3 if z>mpf('1e-25') else -mpf(1)/3
note('(atan(x) - x) / x**3 as a function of x**2, |x| < 1/16')
refine(at,mpf('1e-24'),(mpf(1)/15.9)**2,6,'ATAN_C')
def asn(z): x=sqrt(z); return (asin(x)-x)/x**3 if z>mpf('1e-25') else mpf(1)/6
note('(asin(x) - x) / x**3 as a function of x**2, |x| <= 1/2')
refine(asn,mpf('1e-24'),mpf('0.2500001'),13,'ASIN_C')
def sh(z): x=sqrt(z); return (sinh(x)-x)/x**3 if z>mpf('1e-25') else mpf(1)/6
def ch(z): x=sqrt(z); return (cosh(x)-1)/x**2 if z>mpf('1e-25') else mpf(1)/2
note('(sinh(x) - x) / x**3, (cosh(x) - 1) / x**2, |x| <= 1/2')
refine(sh,mpf('1e-24'),mpf('0.2500001'),6,'SINH_C'); refine(ch,mpf('1e-24'),mpf('0.2500001'),7,'COSH_C')
print('\n'.join(out))

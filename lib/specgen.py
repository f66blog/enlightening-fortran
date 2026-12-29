# specgen.py - prints the coefficients of lib/f_intrinsics.f90 (needs mpmath): polynomials that are nearly the best ones
from mpmath import *
mp.prec=300
def lit(x):
    s=repr(float(x))
    return s.replace('e','d') if 'e' in s else s+'d0'
def lines(v,end):
    line='   '
    for i,x in enumerate(v):
        t=' '+lit(x)+(',' if i<len(v)-1 else end)
        if len(line+t)>96: print(line+' &'); line='   '
        line+=t
    return line
def fit(f,a,b,n):
    return [mpf(float(x)) for x in reversed(chebyfit(f,[mpf(a),mpf(b)],n))]
def poly(name,f,a,b,n):
    c=fit(f,a,b,n)
    e=max(abs(polyval(c[::-1],x)/f(x)-1) for x in linspace(mpf(a)+mpf(10)**-12,mpf(b)-mpf(10)**-12,200))
    print('  ! error 2**(%.1f)'%float(log(e,2)))
    print('  real(8), parameter :: %s(0:%d) = [ &'%(name,n-1)); print(lines(c,']'))
def scalar(name,x): print('  real(8), parameter :: %s = %s'%(name,lit(x)))
h=1/sqrt(pi); scalar('SQRT_PI_INV',h); scalar('SQRT_PI_LOW',h-mpf(float(h)))
# erf(x) = x + x * P(x**2), |x| < 1/2
poly('ERF_C',lambda z: erf(sqrt(z))/sqrt(z)-1,mpf(10)**-20,0.25,12)
# exp(x**2) * erfc(x) for x = 0.5 (j + 1) + 0.25 + t, |t| <= 1/4
def cx(x): return exp(x*x)*erfc(x)
rows=[]; worst=0
N=17
low=[]
for j in range(11):
    m=mpf(j+1)/2+mpf(1)/4
    c=fit(lambda t: cx(m+t),-0.25,0.25,N)
    worst=max(worst,max(abs(polyval(c[::-1],t)/cx(m+t)-1) for t in linspace(-0.25,0.25,60)))
    low.append(cx(m)-c[0]); rows+=c
print('  ! error 2**(%.1f)'%float(log(worst,2)))
print('  real(8), parameter :: ERFCX_LOW(0:10) = [ &'); print(lines(low,']'))
print('  real(8), parameter :: ERFCX_C(0:%d) = [ &'%(len(rows)-1)); print(lines(rows,']'))
# exp(x**2) * erfc(x) * x * sqrt(pi) = 1 + z * P(z), z = 1 / x**2, x >= 6
def tail(z): x=1/sqrt(z); return (cx(x)*x*sqrt(pi)-1)/z
mp.prec=700
poly('ERFCX_T',tail,mpf(1)/2000,mpf(1)/36,10)
mp.prec=300
# gamma(2 + t) = 1 + t * P(t), log(gamma(2 + t)) = t * P(t), |t| <= 1/2
poly('GAMMA_C',lambda t: (gamma(2+t)-1)/t if t!=0 else digamma(2),-0.5,0.5,20)
poly('LOG2_C',lambda t: loggamma(2+t)/t if t!=0 else digamma(2),-0.5,0.5,20)
# log(gamma(1 + t)) = t * P(t), |t| <= 1/4; log(gamma(1.5 + t)) = P(t), |t| <= 1/4
poly('LOG1_C',lambda t: loggamma(1+t)/t if t!=0 else digamma(1),-0.25,0.25,20)
poly('LOG15_C',lambda t: loggamma(1.5+t),-0.25,0.25,17)
# log(gamma(x)) = (x - 1/2) * (log(x) - 1) + (log(2 pi) - 1)/2 + P(1/x**2) / x, x >= 12
poly('LOG06_C',lambda t: loggamma(mpf(5)/8+t),-0.125,0.125,17)
scalar('STIRLING',(log(2*pi)-1)/2)
poly('STIRLING_C',lambda z: (loggamma(1/sqrt(z))-(1/sqrt(z)-0.5)*(log(1/sqrt(z))-1)-(log(2*pi)-1)/2)/sqrt(z),mpf(10)**-8,mpf(1)/144,6)
# asinh(x) = x + x**3 * P(x**2), atanh likewise, |x| < 1/2
poly('ASINH_C',lambda z: (asinh(sqrt(z))/sqrt(z)-1)/z,mpf(10)**-20,0.25,14)
poly('ATANH_C',lambda z: (atanh(sqrt(z))/sqrt(z)-1)/z,mpf(10)**-20,0.25,15)
# acosh(1 + t) = sqrt(2 t) * (1 + t * P(t)), t < 1/2
poly('ACOSH_C',lambda t: (acosh(1+t)/sqrt(2*t)-1)/t,mpf(10)**-20,0.5,14)
# Bessel functions: polynomials in t = x - (j + 1/2), |t| <= 1/2, for x = j ... j + 1; y0, y1 from x = 2
def pieces(name,f,first,last,N,g=None):
    rows=[]; worst=0
    for j in range(first,last):
        m=j+mpf(1)/2
        c=fit(lambda t: f(m+t),-0.5,0.5,N)
        worst=max(worst,max(abs(polyval(c[::-1],t)-f(m+t)) for t in linspace(-0.5,0.5,40)))
        rows+=c
    print('  ! absolute error 2**(%.1f)'%float(log(worst,2)))
    print('  real(8), parameter :: %s(0:%d) = [ &'%(name,len(rows)-1)); print(lines(rows,']'))
pieces('J0_C',lambda x:besselj(0,x),0,8,15)
pieces('J1_C',lambda x:besselj(1,x)/x if x!=0 else mpf(1)/2,0,8,15)
pieces('Y0_C',lambda x:bessely(0,x),2,8,18)
pieces('Y1_C',lambda x:bessely(1,x),2,8,18)
# x < 2: y0 = 2/pi log(x) j0 + P(x**2), y1 = 2/pi (log(x) j1 - 1/x) + x P(x**2)
def y0r(z): x=sqrt(z); return bessely(0,x)-2/pi*log(x)*besselj(0,x)
def y1r(z): x=sqrt(z); return (bessely(1,x)-2/pi*(log(x)*besselj(1,x)-1/x))/x
poly('Y0_R',y0r,mpf(10)**-20,4,11)
poly('Y1_R',y1r,mpf(10)**-20,4,11)
# x > 8: sqrt(2 / (pi x)) * (P cos(w) - Q sin(w)), w = x - n pi/2 - pi/4; P and x Q as functions of 1/x**2
def pq(n,z,k):
    x=1/sqrt(z); w=x-n*pi/2-pi/4; s=sqrt(pi*x/2); j=besselj(n,x)*s; y=bessely(n,x)*s
    return j*cos(w)+y*sin(w) if k==0 else x*(y*cos(w)-j*sin(w))
for n in (0,1):
    for k in (0,1):
        poly('AS%d%s'%(n,'PQ'[k]),lambda z:pq(n,z,k),mpf(10)**-8,mpf(1)/64,14)
scalar('TWO_BY_PI',2/pi)

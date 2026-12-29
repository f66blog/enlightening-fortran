# gpugen.py - the coefficients of the functions in lib/f_gpu.f90 (needs mpmath; not needed for building).
# Minimax polynomials by the exchange algorithm of Remez, then rounded to single precision one after the other
import mpmath as mp, struct, sys
mp.mp.prec = 200


def single(x):
    return struct.unpack('f', struct.pack('f', float(x)))[0]


def remez(f, a, b, n, w=lambda x: mp.mpf(1)):
    """p of degree n with the smallest maximum of |w*(p - f)| on [a, b]"""
    a, b = mp.mpf(a), mp.mpf(b)
    x = [(a + b) / 2 - (b - a) / 2 * mp.cos(mp.pi * i / (n + 1)) for i in range(n + 2)]
    for turn in range(12):
        m = mp.matrix(n + 2, n + 2)
        r = mp.matrix(n + 2, 1)
        for i in range(n + 2):
            for j in range(n + 1):
                m[i, j] = x[i] ** j
            m[i, n + 1] = (-1) ** i / w(x[i])
            r[i] = f(x[i])
        c = mp.lu_solve(m, r)
        c = [c[j] for j in range(n + 1)]
        err = lambda t: w(t) * (mp.polyval(c[::-1], t) - f(t))
        g = [a + (b - a) * i / 600 for i in range(601)]
        e = [err(t) for t in g]
        new, start = [], 0
        while start <= 600:                    # one extremum for every sign
            end = start
            while end < 600 and (e[end + 1] > 0) == (e[start] > 0):
                end += 1
            k = max(range(start, end + 1), key=lambda i: abs(e[i]))
            new.append(g[k])
            start = end + 1
        if len(new) < n + 2:
            break
        while len(new) > n + 2:
            new.pop(0 if abs(err(new[0])) < abs(err(new[-1])) else -1)
        x = new
    return c, max(abs(v) for v in e)


def rounded(f, a, b, n, w=lambda x: mp.mpf(1)):
    """the same with single precision coefficients: fix the lowest one, fit the rest again"""
    out = []
    g = f
    for k in range(n + 1):
        c, e = remez(g, a, b, n - k, (lambda k: lambda x: w(x) * x ** k)(k))
        out.append(single(c[0]))
        g = (lambda g, c0: lambda x: (g(x) - c0) / x)(g, mp.mpf(out[-1]))
    t = [mp.mpf(a) + (mp.mpf(b) - a) * i / 997 for i in range(998)]
    e = max(abs(w(x) * (mp.polyval([mp.mpf(v) for v in out[::-1]], x) - f(x))) for x in t)
    return out, e


def direct(f, a, b, n, w):
    """for intervals around 0: every coefficient is rounded by itself"""
    c, e = remez(f, a, b, n, w)
    out = [single(v) for v in c]
    t = [mp.mpf(a) + (mp.mpf(b) - a) * i / 997 for i in range(998)]
    return out, max(abs(w(x) * (mp.polyval([mp.mpf(v) for v in out[::-1]], x) - f(x))) for x in t)


def show(name, r):
    c, e = r
    print('%s  ! error 2**(%.1f)' % (name, float(mp.log(e, 2))))
    print('   ', ', '.join(repr(float('%.9g' % v)) for v in c))


E = mp.mpf(10) ** -12
q = (mp.pi / 4 * mp.mpf('1.01')) ** 2
s = mp.sqrt
show('sin(x) = x + x**3 * P(x**2)', rounded(lambda z: (mp.sin(s(z)) - s(z)) / (z * s(z)), E * 1e6, q, 3,
                                            lambda z: z * s(z) / mp.sin(s(z))))
show('cos(x) = 1 - x**2/2 + x**4 * P(x**2)', rounded(lambda z: (mp.cos(s(z)) - 1 + z / 2) / z ** 2, 1e-6, q, 2, lambda z: z ** 2))
L = mp.log(2) / 2 * mp.mpf('1.01')
show('exp(x) = 1 + x + x**2 * P(x)', direct(lambda x: (mp.exp(x) - 1 - x) / x ** 2 if abs(x) > 1e-9 else mp.mpf(1) / 2 + x / 6,
                                             -L, L, 4, lambda x: x ** 2 * mp.exp(-x) + mp.mpf(10) ** -14))
a, b = s(mp.mpf(1) / 2) * mp.mpf('0.999') - 1, s(mp.mpf(2)) * mp.mpf('1.001') - 1
show('log(1 + f) = f - f**2/2 + f**3 * P(f)', direct(lambda f: (mp.log(1 + f) - f + f * f / 2) / f ** 3 if abs(f) > 1e-9
     else mp.mpf(1) / 3 - f / 4, a, b, 7, lambda f: abs(f * f * f / mp.log(1 + f)) + mp.mpf(10) ** -14 if abs(f) > 1e-9 else mp.mpf(10) ** -14))
t = (mp.tan(mp.pi / 8) * mp.mpf('1.01')) ** 2
show('atan(x) = x + x**3 * P(x**2)', rounded(lambda z: (mp.atan(s(z)) - s(z)) / (z * s(z)), 1e-6, t, 3, lambda z: z * s(z) / mp.atan(s(z))))
show('asin(x) = x + x**3 * P(x**2)', rounded(lambda z: (mp.asin(s(z)) - s(z)) / (z * s(z)), 1e-6, 0.2525, 4, lambda z: z * s(z) / mp.asin(s(z))))
show('sinh(x) = x + x**3 * P(x**2), |x| < 1', rounded(lambda z: (mp.sinh(s(z)) - s(z)) / (z * s(z)), 1e-6, 1.02, 2, lambda z: z * s(z) / mp.sinh(s(z))))
show('tanh(x) = x + x**3 * P(x**2), |x| < 0.625', rounded(lambda z: (mp.tanh(s(z)) - s(z)) / (z * s(z)), 1e-6, 0.4, 4, lambda z: z * s(z) / mp.tanh(s(z))))
# parts of pi/2: the first ones have few bits, so that their products with small integers are exact
x = mp.pi / 2
for bits in (11, 11, 24):
    u = mp.mpf(2) ** (bits - 1 - mp.floor(mp.log(x, 2)))
    y = mp.floor(x * u) / u if bits < 24 else mp.mpf(single(x))
    print('pi/2 part', repr(float(y)))
    x -= y
y = mp.floor(mp.log(2) * 512) / 512
print('log(2) parts', float(y), '%.9g' % single(mp.log(2) - y))

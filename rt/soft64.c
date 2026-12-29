/* soft64.c - real(8) and integer(8) for processors with 32 bits: exactly the results of IEEE 754 with rounding to the nearest,
   as SSE2 gives them (a NaN is always the same one). See src/m_riscv32.f90. The helpers are in rt/bare32.s
   Numbers: a real(8) is a u64. A mantissa is worked on with 3 more bits, bit 55 is the first one; the last bit collects
   everything that was lost. */
typedef unsigned int u32;
typedef int s32;
typedef unsigned long long u64;
typedef long long s64;

#define HI(x) ((u32)((x) >> 32))
#define LO(x) ((u32)(x))
#define PAIR(h, l) (((u64)(u32)(h) << 32) | (u32)(l))
#define NAN64 0x7FF8000000000000ull

static inline int clz32(u32 x) {
    int n = 0;
    if (!(x >> 16)) { n += 16; x <<= 16; }
    if (!(x >> 24)) { n += 8; x <<= 8; }
    if (!(x >> 28)) { n += 4; x <<= 4; }
    if (!(x >> 30)) { n += 2; x <<= 2; }
    return n + (int)(1 - (x >> 31));
}
static inline int clz64(u64 x) { return HI(x) ? clz32(HI(x)) : 32 + clz32(LO(x)); }

static inline u64 shl(u64 x, int n) {           /* 0 to 63 */
    u32 h = HI(x), l = LO(x);
    if (n & 32) return PAIR(l << (n & 31), 0);
    if (!n) return x;
    return PAIR(h << n | l >> (32 - n), l << n);
}
static inline u64 shr(u64 x, int n) {
    u32 h = HI(x), l = LO(x);
    if (n & 32) return h >> (n & 31);
    if (!n) return x;
    return PAIR(h >> n, l >> n | h << (32 - n));
}
static inline u64 sar(u64 x, int n) {
    s32 h = (s32)HI(x);
    u32 l = LO(x);
    if (n & 32) return PAIR(h >> 31, h >> (n & 31));
    if (!n) return x;
    return PAIR(h >> n, l >> n | (u32)h << (32 - n));
}
static inline u64 shr_sticky(u64 x, int n) {
    u64 y;
    if (n > 63) return x != 0;
    y = shr(x, n);
    return y | (shl(y, n) != x);
}

/* sign (bit 31), exponent at least 1, mantissa with bit 55 or less if the exponent is 1 */
static inline u64 pack(u32 sign, int e, u64 m) {
    u32 r = LO(m) & 7;
    m >>= 3;
    if (e >= 2047) return PAIR(sign | 0x7FF00000, 0);
    m += r > 4 || (r == 4 && (LO(m) & 1));
    m += PAIR((u32)(e - 1) << 20, 0);
    return m | PAIR(sign, 0);
}
static inline u64 pack_small(u32 sign, int e, u64 m) {      /* the exponent may be too small */
    if (e < 1) { m = shr_sticky(m, 1 - e); e = 1; }
    return pack(sign, e, m);
}
static inline int is_nan(u64 a) { return (HI(a) & 0x7FFFFFFF) > 0x7FF00000 || ((HI(a) & 0x7FFFFFFF) == 0x7FF00000 && LO(a)); }

u64 d_add(u64 a, u64 b) {
    u32 sa, sb;
    int ea, eb;
    u64 ma, mb, m;
    if ((a & 0x7FFFFFFFFFFFFFFFull) < (b & 0x7FFFFFFFFFFFFFFFull)) { m = a; a = b; b = m; }
    sa = HI(a) & 0x80000000;
    sb = HI(b) & 0x80000000;
    ea = HI(a) >> 20 & 2047;
    eb = HI(b) >> 20 & 2047;
    ma = a & 0xFFFFFFFFFFFFFull;
    mb = b & 0xFFFFFFFFFFFFFull;
    if (ea == 2047) {
        if (ma || (eb == 2047 && sa != sb)) return NAN64;
        return a;
    }
    if (ea) ma |= 0x10000000000000ull; else ea = 1;
    if (eb) mb |= 0x10000000000000ull; else eb = 1;
    ma <<= 3;
    mb <<= 3;
    if (ea != eb) mb = shr_sticky(mb, ea - eb);
    if (sa == sb) {
        m = ma + mb;
        if (HI(m) >> 24) { m = m >> 1 | (LO(m) & 1); ea++; }
    } else {
        int n;
        m = ma - mb;
        if (!m) return 0;
        n = clz64(m) - 8;
        if (n > ea - 1) n = ea - 1;
        m = shl(m, n);
        ea -= n;
    }
    return pack(sa, ea, m);
}
u64 d_sub(u64 a, u64 b) { return d_add(a, is_nan(b) ? b : b ^ 0x8000000000000000ull); }

static inline int normal(u64 *m, int e) {       /* mantissa with bit 52 */
    int n;
    if (e) { *m |= 0x10000000000000ull; return e; }
    n = clz64(*m) - 11;
    *m = shl(*m, n);
    return 1 - n;
}

u64 d_mul(u64 a, u64 b) {
    u32 sign = (HI(a) ^ HI(b)) & 0x80000000;
    int ea = HI(a) >> 20 & 2047, eb = HI(b) >> 20 & 2047, e;
    u64 ma = a & 0xFFFFFFFFFFFFFull, mb = b & 0xFFFFFFFFFFFFFull, p, mid, low;
    if (ea == 2047 || eb == 2047) {
        if (is_nan(a) || is_nan(b) || !(ea | ma) || !(eb | mb)) return NAN64;
        return PAIR(sign | 0x7FF00000, 0);
    }
    if (!(ea | ma) || !(eb | mb)) return PAIR(sign, 0);
    ea = normal(&ma, ea);
    eb = normal(&mb, eb);
    e = ea + eb - 1023;
    ma <<= 11;
    mb <<= 11;
    low = (u64)LO(ma) * LO(mb);
    mid = (u64)HI(ma) * LO(mb) + HI(low);       /* no overflow */
    p = (u64)LO(ma) * HI(mb) + LO(mid);
    low = PAIR(p, low);
    p = (u64)HI(ma) * HI(mb) + HI(mid) + HI(p);
    if (HI(p) >> 31) { e++; p = p >> 8 | ((LO(p) & 255) != 0 || low != 0); }
    else p = p >> 7 | ((LO(p) & 127) != 0 || low != 0);
    return pack_small(sign, e, p);
}

u64 d_div(u64 a, u64 b) {
    u32 sign = (HI(a) ^ HI(b)) & 0x80000000, h, l, bh, bl, q1 = 0, q0 = 0, c;
    int ea = HI(a) >> 20 & 2047, eb = HI(b) >> 20 & 2047, e, k;
    u64 ma = a & 0xFFFFFFFFFFFFFull, mb = b & 0xFFFFFFFFFFFFFull;
    if (is_nan(a) || is_nan(b)) return NAN64;
    if (ea == 2047) return eb == 2047 ? NAN64 : PAIR(sign | 0x7FF00000, 0);
    if (eb == 2047) return PAIR(sign, 0);
    if (!(eb | mb)) return (ea | ma) ? PAIR(sign | 0x7FF00000, 0) : NAN64;
    if (!(ea | ma)) return PAIR(sign, 0);
    ea = normal(&ma, ea);
    eb = normal(&mb, eb);
    e = ea - eb + 1023;
    if (ma < mb) { ma <<= 1; e--; }
    h = HI(ma); l = LO(ma);                     /* one bit of the quotient after the other: bits 55 to 0 */
    bh = HI(mb); bl = LO(mb);
    for (k = 24; k; k--) {
        q1 <<= 1;
        if (h > bh || (h == bh && l >= bl)) { c = l < bl; l -= bl; h -= bh + c; q1 |= 1; }
        h = h << 1 | l >> 31;
        l <<= 1;
    }
    for (k = 32; k; k--) {
        q0 <<= 1;
        if (h > bh || (h == bh && l >= bl)) { c = l < bl; l -= bl; h -= bh + c; q0 |= 1; }
        h = h << 1 | l >> 31;
        l <<= 1;
    }
    if (h | l) q0 |= 1;
    return pack_small(sign, e, PAIR(q1, q0));
}

u64 d_sqrt(u64 a) {
    int e = HI(a) >> 20 & 2047, k;
    u64 m = a & 0xFFFFFFFFFFFFFull, r = 0, t, b;
    if (!(e | m)) return a;
    if (is_nan(a) || HI(a) >> 31) return NAN64;
    if (e == 2047) return a;
    e = normal(&m, e);
    if (!(e & 1)) { m <<= 1; e--; }             /* the exponent without 1023 is even */
    e = (e - 1023) / 2 + 1023;
    /* root of m * 2^58, so that its first bit is bit 55: two bits of the number give one of the root */
    m <<= 10;
    t = 0;
    for (k = 56; k; k--) {
        t = t << 2 | HI(m) >> 30;
        m <<= 2;
        b = r << 2 | 1;
        r <<= 1;
        if (t >= b) { t -= b; r |= 1; }
    }
    return pack(0, e, r | (t != 0));
}

/* 1 less, 2 equal, 4 greater, 8 not comparable */
u32 d_cmp(u64 a, u64 b) {
    if (is_nan(a) || is_nan(b)) return 8;
    if (a == b || !((a | b) << 1)) return 2;
    if ((s64)(a & b) < 0) return a < b ? 4 : 1;
    return (s64)a < (s64)b ? 1 : 4;
}
u64 d_min(u64 a, u64 b) { return d_cmp(a, b) == 1 ? a : b; }
u64 d_max(u64 a, u64 b) { return d_cmp(a, b) == 4 ? a : b; }

u64 d_from_int(s32 i) {
    u32 sign = (u32)i & 0x80000000, u = i < 0 ? 0u - (u32)i : (u32)i;
    int n;
    u64 m;
    if (!u) return 0;
    n = clz32(u);
    u <<= n;                                    /* bit 31 to bit 52 */
    m = (u64)u << 21;
    return PAIR(sign, 0) | (m + PAIR((u32)(1023 + 31 - n - 1) << 20, 0));
}
static inline u64 magnitude(u64 i) { return (s64)i < 0 ? 0 - i : i; }
u64 d_from_long(u64 i) {
    u64 u = magnitude(i);
    int n;
    if (!u) return 0;
    n = clz64(u);
    u = shl(u, n);
    u = u >> 8 | ((LO(u) & 255) != 0);
    return pack(HI(i) & 0x80000000, 1023 + 63 - n, u);
}
u64 d_from_single(u32 f) {
    u32 sign = f & 0x80000000, e = f >> 23 & 255, m = f & 0x7FFFFF;
    if (e == 255) return m ? NAN64 : PAIR(sign | 0x7FF00000, 0);
    if (!e) {
        int n;
        if (!m) return PAIR(sign, 0);
        n = clz32(m) - 8;
        m = m << n & 0x7FFFFF;
        e = 1 - n;
    }
    return PAIR(sign | (e + 896) << 20 | m >> 3, m << 29);
}

/* mantissa with bit 26 (3 more bits) */
static inline u32 pack_single(u32 sign, int e, u32 m) {
    u32 r;
    if (e < 1) {
        int n = 1 - e;
        if (n > 31) m = m != 0; else m = m >> n | ((m << (32 - n)) != 0);
        e = 1;
    }
    if (e >= 255) return sign | 0x7F800000;
    r = m & 7;
    m >>= 3;
    m += r > 4 || (r == 4 && (m & 1));
    return sign | (((u32)(e - 1) << 23) + m);
}
u32 d_to_single(u64 a) {
    u32 sign = HI(a) & 0x80000000, h;
    int e = HI(a) >> 20 & 2047;
    if (e == 2047) return is_nan(a) ? 0x7FC00000 : sign | 0x7F800000;
    if (e < 800) return sign;                   /* also zero */
    h = (HI(a) & 0xFFFFF) | 0x100000;           /* bit 52 to bit 26 */
    return pack_single(sign, e - 896, h << 6 | LO(a) >> 26 | ((LO(a) << 6) != 0));
}
u32 s_from_long(u64 i) {
    u64 u = magnitude(i);
    int n;
    if (!u) return 0;
    n = clz64(u);
    u = shl(u, n);
    return pack_single(HI(i) & 0x80000000, 127 + 63 - n, HI(u) >> 5 | ((HI(u) & 31) != 0 || LO(u) != 0));
}

/* toward zero; what does not fit is the smallest number, as in x64 */
u64 d_to_long(u64 a) {
    int e = (HI(a) >> 20 & 2047) - 1075;
    u64 m = (a & 0xFFFFFFFFFFFFFull) | 0x10000000000000ull;
    if (e < -52) return 0;
    if (e > 10) return 0x8000000000000000ull;
    m = e < 0 ? shr(m, -e) : shl(m, e);
    return HI(a) >> 31 ? 0 - m : m;
}
s32 d_to_int(u64 a) {
    int e = (HI(a) >> 20 & 2047) - 1023;
    u32 m;
    if (e < 0) return 0;
    if (e > 30) return (s32)0x80000000;
    m = 0x80000000 | HI(a) << 11 | LO(a) >> 21;
    m >>= 31 - e;
    return HI(a) >> 31 ? (s32)(0u - m) : (s32)m;
}
u64 s_to_long(u32 f) { return d_to_long(d_from_single(f)); }

u64 l_shl(u64 a, u32 n) { return shl(a, n & 63); }
u64 l_shr(u64 a, u32 n) { return shr(a, n & 63); }
u64 l_sar(u64 a, u32 n) { return sar(a, n & 63); }

static u64 divide(u64 a, u64 b, u64 *rest) {
    u64 q = 0;
    int n;
    if (!(HI(a) | HI(b))) { *rest = LO(a) % LO(b); return LO(a) / LO(b); }
    if (a < b) { *rest = a; return 0; }
    if (!HI(b) && LO(b) < 65536) {              /* digits with 16 bits */
        u32 d = LO(b), r, t;
        u32 q1 = HI(a) / d;
        r = HI(a) % d;
        t = r << 16 | LO(a) >> 16;
        q = t / d;
        r = t % d;
        t = r << 16 | (LO(a) & 65535);
        *rest = t % d;
        return PAIR(q1, (LO(q) << 16) | t / d);
    }
    n = clz64(b) - clz64(a);
    b = shl(b, n);
    for (; n >= 0; n--) {
        q <<= 1;
        if (a >= b) { a -= b; q |= 1; }
        b >>= 1;
    }
    *rest = a;
    return q;
}
/* quotient in a0, a1; the rest is written to p */
u64 l_div(u64 a, u64 b, u64 *p) {
    u64 q, r;
    q = divide(magnitude(a), magnitude(b), &r);
    *p = (s64)a < 0 ? 0 - r : r;
    return (s64)(a ^ b) < 0 ? 0 - q : q;
}
u64 l_udiv(u64 a, u64 b, u64 *p) { return divide(a, b, p); }

u32 l_highest(u64 a) { return 63 - clz64(a); }
u32 l_lowest(u64 a) { return 63 - clz64(a & (0 - a)); }

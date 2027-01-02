/* psram.c - the ESP32-P4 has 32 MB (or 16) of further memory in its case, 16 data lines with both edges of a clock of 200 MHz.
   After a reset it has no power, and the program in ROM knows nothing about it. This starts it: voltage, clock (MPLL), the
   memory's own registers, the delays between data and strobes, the controller (MSPI), the table of pages, the second cache.
   Then it is at 48000000h.
   Included by bare32.c with -DP4. The order of the steps and the registers are those of ESP-IDF, the software of Espressif;
   20 MHz needs no measuring of delays; so it begins with that, then it looks for delays with 200 MHz, 100 and 50, and takes
   the first speed that works. Only for revision 3.1 and later of the chip.
   No functions of the ROM: those for the controller and the caches go through tables in RAM which are not there after a
   download. What they do to the registers is done here.
   With -DS31 for the ESP32-S31: 16 or 32 MB, 8 data lines, at 50000000h. The controller is the same one at other addresses; other
   are the voltage, the MPLL, the first cache (there is no second one) and the attributes of the memory. */
#define PSRAM PSRAM_START
#ifdef S31
#define ANALOG 0x2010F800u
#define MODEM_LP 0x2010F000u
#define MODEM 0x20109C00u
#define EFUSE 0x20715000u
#define PINS 0x20584000u
#define MSPI 0x20502000u                        /* for the cache */
#define MSPI3 0x20503000u                       /* for single transactions */
#define CACHE 0x2C000000u
#else
#define PMU 0x50115000u
#define LP_CLOCK 0x50111000u
#define LP_PERI 0x50120000u
#define ANALOG 0x50124000u
#define EFUSE 0x5012D000u
#define HP_CLOCK 0x500E6000u
#define PINS 0x500E1200u
#define MSPI 0x5008E000u                        /* for the cache */
#define MSPI3 0x5008F000u                       /* for single transactions */

#define CACHE 0x3FF10000u
#endif

#ifdef TRACE                                    /* sh bare32.sh with T=-DTRACE: what happens step by step */
#define STEP(text, value) (put_text(0, text " "), put_hex(0, value), put_text(0, "\n"))
#elif defined KEEP
#define STEP(text, value) step_kept(text " ", value)
#else
#define STEP(text, value)
#endif

static void change(u32 at, u32 mask, u32 bits) { W32(at) = (W32(at) & ~mask) | bits; }
static void wait_us(u32 n) {
    u64 t = ticks();
    while (ticks() - t < n * 16) ;
}

#ifdef S31
/* a register of the MPLL (0Bh), by the internal I2C of the analog part; that belongs to the radio, whose clocks are off */
static int analog(u32 reg, u32 mask, u32 bits) {
    u32 at = W32(ANALOG + 0x20) & 1 << 16 ? ANALOG : ANALOG + 4, k, v;
    W32(ANALOG + 0x1C) = ~(1u << 14) & 0xFFFFFF;
    for (k = 0; W32(at) >> 25 & 1; k++) if (k > 100000) return 0;
    W32(at) = 0x0B | reg << 8;
    for (k = 0; W32(at) >> 25 & 1; k++) if (k > 100000) return 0;
    v = (W32(at) >> 16 & 255 & ~mask) | bits;
    W32(at) = 0x0B | reg << 8 | 1 << 24 | v << 16;
    for (k = 0; W32(at) >> 25 & 1; k++) if (k > 100000) return 0;
    return 1;
}
static int start_mpll(void) {                   /* 400 MHz = 40 MHz * 2 * (19 + 1) / (1 + 1) */
    u32 k;
    change(HP_CLOCK + 0x40, 0, 1);              /* clocks of the radio: the crystal */
    change(HP_CLOCK + 0x1E0, 1 << 1, 5);
    change(HP_CLOCK + 0x1E0, 1 << 3, 1 << 5);
    change(MODEM + 0x0C, 15u << 28, 4u << 28);  /* on in the active state, that has the code 2 */
    change(MODEM_LP + 0x20, 0xFFu << 24, 0x44u << 24);
    change(PMU + 0x14, 3u << 30, 2u << 30);
    W32(PMU + 0x104) = 1u << 31;
    W32(PMU + 0xF8) = 1 << 28;
    change(MODEM_LP + 0x18, 0, 1 << 2);
    wait_us(20);
    change(PMU + 0xF4, 0, 1 << 22);
    change(PMU + 0xF4, 0, 1 << 30 | 1 << 26);
    change(ALIVE, 0, 1u << 31);
    change(PMU + 0x1C, 0, 1 << 30 | 1 << 26);
    if (!analog(1, 3, 3)) return 0;
    analog(1, 1 << 2, 1 << 2);
    change(LP_CLOCK + 0x54, 31 << 3, 9 << 3);
    analog(3, 3 << 4, 3 << 4);
    analog(1, 1 << 2, 0);
    change(HP_CLOCK + 0x174, 1 << 9, 0);
    change(LP_CLOCK + 0x54, 255, 19 << 3 | 1);
    for (k = 0; k < 500 && !(W32(HP_CLOCK + 0x174) & 1 << 8); k++) wait_us(20);
    change(HP_CLOCK + 0x174, 0, 1 << 9);
    change(MODEM_LP + 0x18, 1 << 2, 0);
    wait_us(10);
    return k < 500;
}
#else
/* a register of the MPLL (63h), the CPLL (67h), the regulators (6Dh) or their reference (6Ah), by the internal I2C of the analog part */
static int analog_of(u32 pll, u32 reg, u32 mask, u32 bits) {
    u32 k, v;
    change(ANALOG + 0x20, 0xFFFFFF, 0);
    change(ANALOG + 0x1C, 0xFFFFFF, 0);
    change(ANALOG + 0x20, 0, pll == 0x67 ? 1 << 11 : pll == 0x6D ? 1 << 10 : pll == 0x6A ? 1 << 12 : 1 << 9);
    for (k = 0; W32(ANALOG) >> 25 & 1; k++) if (k > 100000) return 0;
    W32(ANALOG) = pll | reg << 8;
    for (k = 0; W32(ANALOG) >> 25 & 1; k++) if (k > 100000) return 0;
    v = (W32(ANALOG) >> 16 & 255 & ~mask) | bits;
    W32(ANALOG) = pll | reg << 8 | 1 << 24 | v << 16;
    for (k = 0; W32(ANALOG) >> 25 & 1; k++) if (k > 100000) return 0;
    return 1;
}
static int analog(u32 reg, u32 mask, u32 bits) { return analog_of(0x63, reg, mask, bits); }
static int calibrate(void) {
    int k, done = 0;
    change(HP_CLOCK + 0xBC, 1 << 9, 0);
    for (k = 0; k < 10 && !done; k++) {
        wait_us(20);
        done = W32(HP_CLOCK + 0xBC) >> 8 & 1;
    }
    change(HP_CLOCK + 0xBC, 0, 1 << 9);
    return done;
}
static int restart_mpll(void) { return analog(1, 1 << 5, 0) && analog(1, 0, 1 << 5) && calibrate(); }
static int start_mpll(void) {                   /* 400 MHz; first 500 MHz, as in the original */
    change(PMU + 0x15C, 0, 1 << 24);
    change(LP_CLOCK + 0x40, 0, 1 << 28);
    change(LP_PERI, 0, 1 << 27);
    change(HP_CLOCK + 0xBC, 0, 1 << 9);
    if (!analog(1, 3, 3)) return 0;
    analog(3, 3 << 4, 3 << 4);
    analog(1, 1 << 2, 0);
    analog(2, 31 << 3, 24 << 3);
    if (!restart_mpll()) {
        analog(1, 1 << 2, 1 << 2);
        analog(2, 31 << 3, 9 << 3);
        calibrate();
    }
    analog(1, 1 << 2, 0);
    analog(2, 31 << 3, 19 << 3);
    if (!restart_mpll()) return 0;
    change(LP_PERI, 1 << 27, 0);
    return 1;
}
#endif

/* one transaction, 8 lines and both edges of the clock. bits > 0: they are written, < 0: read, this gives the first 32.
   (Not more than 5 arguments: a5 must keep its value in calls, see bare32.sh, and the compiler does not know that here) */
static void wait_bits(u32 at, u32 mask, u32 bits) {
    u64 t = ticks();
    while ((W32(at) & mask) != bits) if (ticks() - t > 160000) { g->late = 1; return; }          /* 10 ms */
}
static u32 transact(u32 command, u32 address, u32 dummy, u32 out, int bits) {
    u32 out_bits = bits > 0 ? bits : 0, in_bits = bits < 0 ? -bits : 0;
    u32 v;
    change(MSPI3 + 0x08, 0x01906370, 0x2270);   /* the mode */
    change(MSPI3 + 0x18, 0xF000, 0);
    change(MSPI3 + 0x44, 0x0C000000, 0);
    change(MSPI3 + 0xD4, 0x10, 1);
    wait_bits(MSPI3, 0xFFFFFFFF, 0);
    change(MSPI3 + 0x20, 0xF000FFFF, 15u << 28 | command);                  /* 16 bits of command, 32 of address */
    change(MSPI3 + 0x1C, 0xFC00003F, 31u << 26 | (dummy ? dummy - 1 : 0));
    W32(MSPI3 + 0x04) = address;
    change(MSPI3 + 0x3C, 0, 2);
    if (out_bits) W32(MSPI3 + 0x58) = out;
    change(MSPI3 + 0x24, 0x3FF, out_bits ? out_bits - 1 : 0);
    change(MSPI3 + 0x28, 0x3FF, in_bits ? in_bits - 1 : 0);
    change(MSPI3 + 0x18, 0xF8000000, 3u << 30 | (dummy ? 1 << 29 : 0) | (in_bits ? 1 << 28 : 0) | (out_bits ? 1 << 27 : 0));
    change(MSPI3 + 0x34, 3, 1);                 /* the second select is the memory's */
    W32(MSPI3) |= 1 << 18;
    wait_bits(MSPI3, 0xFFFFFFFF, 0);
    v = W32(MSPI3 + 0x58);
    change(MSPI3 + 0x34, 3, 2);
    return in_bits < 32 ? v & ((1u << in_bits) - 1) : v;
}
#ifdef S31
/* the cache for data. what: 1: it forgets this area, 4: it writes what has changed, 8: both */
static void sync(u32 what, u32 from, u32 bytes) {
    W32(CACHE + 0xA0) = 16;
    W32(CACHE + 0xA4) = from;
    W32(CACHE + 0xA8) = bytes;
    change(CACHE + 0x9C, 15 << 5, 0);
    change(CACHE + 0x9C, 0, what);
    wait_bits(CACHE + 0x9C, 16, 16);
}
/* the processor's own table of what is allowed: the program in ROM forbids writing there. The first entry that fits counts */
#define ENTRIES(X) X(0) X(1) X(2) X(3) X(4) X(5) X(6) X(7) X(8) X(9) X(10) X(11) X(12) X(13) X(14) X(15)
static void allow_writing(void) {
    u32 kind[16], end[16], k, from = 0, size, found;
#define X(n) kind[n] = CSRR(0xBC0 + n); end[n] = CSRR(0xBD0 + n);
    ENTRIES(X)
#undef X
    for (k = 0; k < 16; from = end[k++]) {
        if (kind[k]) { STEP("attributes", kind[k]); STEP("       of", end[k]); }
        if (!(kind[k] & 1)) continue;
        size = end[k] ^ (end[k] + 1);           /* the ones at the end and the zero before */
        found = kind[k] >> 30 == 3 ? (end[k] & ~size) <= PSRAM / 4 && (end[k] | size) >= PSRAM / 4
              : kind[k] >> 30 == 1 && from <= PSRAM / 4 && end[k] > PSRAM / 4;
        if (!found) continue;
#define X(n) if (k == n) { CSRW(0xBC0 + n, (kind[n] & ~(15u << 24)) | 0x1C); found = CSRR(0xBC0 + n); }
        ENTRIES(X)
#undef X
        STEP("it is now", found);
        if ((found & 0x1C) == 0x1C) return;
        break;
    }
    CSRW(0xBC2, 0);
    CSRW(0xBD2, (PSRAM | (0x4000000 / 2 - 1)) >> 2);
    CSRW(0xBC2, 3u << 30 | 0x1C | 1);
}
#else
/* the caches forget what they have; which: 13h the first ones, 20h the second; bytes = 0: everything */
static void forget(u32 which, u32 from, u32 bytes) {
    W32(CACHE + 0xA0) = from;
    W32(CACHE + 0xA4) = bytes;
    W32(CACHE + 0x9C) = which;
    change(CACHE + 0x98, 15 << 5, 0);
    change(CACHE + 0x98, 0, 1);
    wait_bits(CACHE + 0x98, 16, 16);
}
#endif

/* bus clock = 400 MHz / n */
static void set_clock(u32 n) {
    u32 v = (n - 1) << 16 | (n / 2 - 1) << 8 | (n - 1);
    W32(MSPI3 + 0x14) = v;
    W32(MSPI + 0x50) = v;
}
/* the moment when the data are taken: phase of the two strobes; delays from -15 (data later) to 15 (strobes later) */
static void set_delay(u32 phase, int delay) {
    u32 data = delay < 0 ? -delay : 0, strobe = delay > 0 ? delay : 0, k;
#ifdef S31
    for (k = 0x1C; k < 0x3C; k += 4) change(PINS + k, 15 << 4, data << 4);
    change(PINS + 0x3C, 15 << 18 | 15 << 7 | 3 << 1, strobe << 18 | strobe << 7 | phase << 1);
#else
    for (k = 0x1C; k <= 0x68; k += 4) {
        if (k == 0x3C || k == 0x68) change(PINS + k, 15 << 17 | 15 << 7 | 3 << 1, strobe << 17 | strobe << 7 | phase << 1);
        else change(PINS + k, 15 << 4, data << 4);
    }
#endif
}
static u32 pattern(u32 k) { u32 v = (k + 1) * 0x9E3779B1u; return k & 1 ? ~(v >> 7 | v << 25) : v ^ v >> 15; }
#ifdef S31
#define HEX 0u                                  /* 1: 16 data lines */
#else
#define HEX 1u
#endif
#define SAMPLE 0x80                             /* 128 bytes at this address */
static void write_sample(void) {
    u32 i, k;
    for (i = 0; i < 32; i += 16) {
        for (k = 1; k < 16; k++) W32(MSPI3 + 0x58 + 4 * k) = pattern(i + k);
        transact(0x8080, SAMPLE + 4 * i, 12, pattern(i), 512);
    }
}
static int sample_right(u32 times) {
    u32 i, k;
    while (times--)
        for (i = 0; i < 32; i += 16) {
            for (k = 0; k < 16; k++) W32(MSPI3 + 0x58 + 4 * k) = 0;
            transact(0, SAMPLE + 4 * i, 26, 0, -512);
            for (k = 0; k < 16; k++) if (W32(MSPI3 + 0x58 + 4 * k) != pattern(i + k)) return 0;
        }
    return 1;
}
/* the middle of the longest row of delays that work, 0: there is none */
static int tune(void) {
    u32 phase, good = 0, k, n = 0, most = 0, end = 0;
    int d;
    for (phase = 0; phase < 4; phase++) {
        set_delay(phase, 0);
        good |= sample_right(1) << phase;
    }
    for (k = 0; k < 4; k++) {                   /* the first one of the longest row */
        n = good >> k & 1 ? n + 1 : 0;
        if (n > most) { most = n; end = k; }
    }
    phase = most ? end + 1 - most : 0;
    STEP("phases that work", good);
    good = 0;
    for (d = -15; d <= 15; d++) {
        set_delay(phase, d);
        good |= sample_right(100) << (d + 15);
    }
    for (k = 0, n = 0, most = 0; k < 31; k++) {
        n = good >> k & 1 ? n + 1 : 0;
        if (n > most) { most = n; end = k; }
    }
    STEP("delays that work", good);
    if (most < 2) { set_delay(0, 0); return 0; }
    set_delay(phase, (int)(end + 1 - most + most / 2) - 15);
    return 1;
}
/* a test of 512 KB, more than the cache can hold, and of one word in every 2 MB; the address of an error */
static u32 wrong(u32 size, u32 seed) {
    u32 k;
    for (k = 0; k < 0x80000; k += 60) W32(PSRAM + k) = (k ^ seed) * 0x9E3779B1u;
    for (k = 0; k < size; k += 0x200000) W32(PSRAM + k + 0x100004) = k ^ seed;
    for (k = 0; k < 0x80000; k += 60) if (W32(PSRAM + k) != (k ^ seed) * 0x9E3779B1u) return PSRAM + k;
    for (k = 0; k < size; k += 0x200000) if (W32(PSRAM + k + 0x100004) != (k ^ seed)) return PSRAM + k + 0x100004;
    return 0;
}

/* the size, 0 if it does not work; why: a number for the message */
static u32 start_psram(u32 *why) {
#ifdef S31
    u32 k, v, n, m0, m4, m8, size, dref, mul;
    /* 1.8 V for the memory and the MPLL */
    v = W32(EFUSE + 0x78);
    dref = v >> 10 & 15;
    mul = v >> 14 & 7;
    if (!dref || !mul) { dref = 6; mul = 5; }   /* (1.0 + 0.1 * dref) / 2 * (4 + mul) / 4 */
    change(PMU + 0x218, 0, 1 << 2);
    change(PMU + 0x218, 0x7F << 3 | 1, dref << 6 | mul << 3);
    change(PMU + 0x218, 0, 1 << 1);
    change(PMU + 0x1E8, 0, 1u << 31);
    change(PMU + 0x218, 1 << 2, 0);
    wait_us(5000);
    *why = 1;
    STEP("voltage", W32(PMU + 0x218));
    if (!start_mpll()) return 0;
    STEP("mpll", W32(HP_CLOCK + 0x174));
    /* clocks and pins of the controller */
    change(HP_CLOCK + 0x68, 0, 1 << 7 | 1);
    change(HP_CLOCK + 0x68, 0, 3 << 1);
    change(HP_CLOCK + 0x68, 3 << 1, 0);
    change(HP_CLOCK + 0x68, 3 << 5, 1 << 5);
    change(HP_CLOCK + 0x68, 0xFF << 9, 1 << 8);
    for (k = 0x1C; k <= 0x44; k += 4)
        if (k == 0x3C) change(PINS + k, 7 << 15, 2 << 15);
        else change(PINS + k, 7 << 12, 2 << 12);
    change(PINS + 0x3C, 0, 1);
#else
    static const unsigned char drive[] = { 0x1C, 0x20, 0x24, 0x28, 0x2C, 0x30, 0x34, 0x38, 0x48, 0x4C, 0x50, 0x54, 0x58, 0x5C,
                                           0x60, 0x64, 0x3C, 0x68, 0x40, 0x44 };
    u32 revision, dref, mul, k, v, n, m0, m4, m8, size;
    v = W32(EFUSE + 0x4C);
    revision = ((v >> 23 & 1) << 2 | (v >> 4 & 3)) * 100 + (v & 15);
    *why = revision;
#ifdef TRACE
    {
        u32 c = CSRR(mcycle);
        wait_us(1000);
        c = CSRR(mcycle) - c;
        STEP("cycles in 1 ms", c);
    }
#endif
    STEP("revision", revision);
    if (revision < 301) return 0;
    /* 1.8 V for the memory and the MPLL */
    dref = v >> 28;
    mul = W32(EFUSE + 0x50) >> 3 & 7;
    if (!dref || !mul) { dref = 6; mul = 5; }
    change(PMU + 0x1D4, 0, 1 << 27);
    change(PMU + 0x1D0, 1 << 14, 0);
    change(PMU + 0x1D4, 0xFu << 28, dref << 28);
    change(PMU + 0x1D4, 7 << 23, mul << 23);
    change(PMU + 0x1D0, 7 << 9, 1 << 7);
    change(PMU + 0x1D4, 0, 1 << 26);
    change(PMU + 0x1D0, 0, 1 << 8);
    change(PMU + 0x1D4, 1 << 27, 0);
    wait_us(5000);                              /* until the voltage is there, also just after the power has come */
    *why = 1;
    STEP("voltage", W32(PMU + 0x1D4));
    if (!start_mpll()) return 0;
    STEP("mpll", W32(HP_CLOCK + 0xBC));
    /* clocks and pins of the controller */
    change(HP_CLOCK + 0x14, 0, 1u << 31);
    change(HP_CLOCK + 0x30, 0, 1 << 14);
    change(HP_CLOCK + 0x30, 0, 1 << 15);
    change(HP_CLOCK + 0xC0, 0, 1 << 23);
    change(HP_CLOCK + 0xC0, 0, 1 << 25);
    change(HP_CLOCK + 0xC0, 1 << 25, 0);
    change(HP_CLOCK + 0xC0, 1 << 23, 0);
    change(HP_CLOCK + 0x30, 3 << 12, 1 << 12);
    for (k = 0; k < sizeof drive; k++) {
        u32 at = k == 16 || k == 17 ? 15 : 12;    /* the two data strobes */
        change(PINS + drive[k], 3 << at, 2 << at);
    }
    change(PINS + 0x3C, 0, 1);
    change(PINS + 0x68, 0, 1);
#endif
    /* distances between select, commands and data; pages with 2 KB; no error correction */
    change(MSPI + 0x1A0, 0xFE010FFF, 0x8400018F);
    change(MSPI + 0x174, 7 << 18, 3 << 18);
    change(MSPI + 0x130, 7, 3);
    set_clock(20);
    set_delay(0, 0);
    change(MSPI + 0x190, 0, 1 << 5);
    change(MSPI + 0x180, 0, 1 << 5);
    /* registers of the memory: latencies, linear bursts, 16 data lines */
#ifdef S31
    STEP("clocks", W32(HP_CLOCK + 0x68));
#else
    STEP("pins, clocks", W32(HP_CLOCK + 0x30));
#endif
    m0 = transact(0x4040, 0, 12, 0, -16);
    m4 = transact(0x4040, 4, 12, 0, -16);
    STEP("MR0, MR1", m0);
    STEP("MR4", m4);
    STEP("late", g->late);
    transact(0xC0C0, 0, 0, (m0 & 0xFFC0) | 1 << 5 | 4 << 2, 16);
    transact(0xC0C0, 4, 0, (m4 & 0xFF1F) | 1 << 5, 16);
    m8 = transact(0x4040, 8, 12, 0, -8);
    transact(0xC0C0, 8, 0, (m8 & 0xB0) | HEX << 6 | 1 << 3 | 3, 16);
    transact(0x8080, 0, 12, 0x5A6B7C8D, 32);
    v = transact(0x0000, 0, 26, 0, -32);
    *why = v;
    STEP("single write and read", v);
    if (v != 0x5A6B7C8D) return 0;
    v = transact(0x4040, 2, 12, 0, -16) & 7;
    *why = v;
    size = v == 1 ? 4 : v == 3 ? 8 : v == 5 ? 16 : v == 7 ? 32 : v == 6 ? 64 : 0;
    if (!size) return 0;
    /* the controller does the same for the cache */
    W32(MSPI + 0x40) = (W32(MSPI + 0x40) & ~0x0FFFCFF9) | 0x02F7C679;
    W32(MSPI + 0x4C) = (W32(MSPI + 0x4C) & ~0xF000FFFF) | 0xF0008080;
    W32(MSPI + 0x48) = (W32(MSPI + 0x48) & ~0xF000FFFF) | 0xF0000000;
    change(MSPI + 0x44, 3 << 26, HEX << 27 | HEX << 26 | 0xBC0000);
    change(MSPI + 0xD8, 0xC, 2);
    change(MSPI + 0xD8, 0, 1);
    change(MSPI + 0x3C, 1u << 31, 1);
    change(MSPI + 0x0C, 0, 1 << 26);
    change(MSPI + 0x0C, 0, 1 << 25);
#ifndef S31
    change(HP_CLOCK + 0x30, 0xFF << 16, 0);
#endif
    for (k = 0; k < size << 4; k++) {           /* pages with 64 KB */
        W32(MSPI + 0x380) = k;
        W32(MSPI + 0x37C) = k | 3 << 10;
    }
    size <<= 20;
#ifdef S31
    STEP("size in MB", size >> 20);
    change(HP_CLOCK + 0x38, 0, 1 << 1 | 1 << 4 | 1 << 7 | 1 << 10);         /* the cache: clocks, not closed, empty */
    change(CACHE + 0x30, 1 << 16, 0);
    change(CACHE + 0x04, 15, 0);
    allow_writing();
    sync(1, PSRAM, size);
    STEP("cache is ready, late", g->late);
    g->late = 0;
    W32(PSRAM) = size;                          /* an error is possible here, see trap_c */
    STEP("cache is on, first word", W32(PSRAM));
    if (g->late) { *why = 2; return 0; }
#else
    /* the second cache: 128 KB of the internal memory that this program does not use, lines with 64 bytes */
    STEP("size in MB, cache", size >> 20);
    change(0x5008C03C, 1u << 31, 0);
    forget(0x13, PSRAM, 0x4000000);
    W32(CACHE + 0x278) = 1 << 9;
    W32(CACHE + 0x27C) = 1 << 3;
    forget(0x20, 0, 0);
    STEP("cache is ready, late", g->late);
    STEP("cache is on, first word", W32(PSRAM));
    STEP("processor clocks", W32(HP_CLOCK + 0x04));
    STEP("bus clocks", W32(HP_CLOCK + 0x08));
#endif
    write_sample();
    for (n = 2; ; n = n == 2 ? 4 : n == 4 ? 8 : 20) {
        STEP("clock in MHz", 400 / n);
        change(MSPI3 + 0xD4, 2, 0);
        set_clock(n);
        if (n == 20) set_delay(0, 0);
        else if (!tune()) continue;
        change(MSPI3 + 0xD4, 0, 2);
        k = 0;
        for (v = 1; v < 4 && !k; v++) k = wrong(size, v * 0x5A5A5A5Bu);
#ifdef S31
        sync(1, PSRAM, size);
#else
        forget(0x13, PSRAM, 0x4000000);
        forget(0x20, 0, 0);
#endif
        if (!k) break;
        STEP("error at", k);
        *why = k;
        if (n == 20) return 0;
        set_clock(20);
        set_delay(0, 0);
        change(MSPI3 + 0xD4, 2, 0);
        write_sample();
    }
    g->clock = 400 / n;
#ifdef TRACE
    for (k = 0, v = CSRR(mcycle); k < 0x100000; k += 64) W32(PSRAM + k) = k;
    STEP("cycles for 1 MB, writing", CSRR(mcycle) - v);
    for (k = 0, v = CSRR(mcycle); k < 0x100000; k += 64) (void)W32(PSRAM + k);
    STEP("cycles for 1 MB, reading", CSRR(mcycle) - v);
#endif
    STEP("all right", size);
    return size;
}

#ifndef S31
/* ---- the clock of the processor: 400 MHz. After the power has come it runs with 40 MHz, too slow for the external memory;
   later the settings stay, also over a reset. The order is that of ESP-IDF: rtc_clk_init. First the voltage: about 1.25 V
   from the converter on the board in place of the regulator in the chip */
static void more_voltage(void) {
    u32 v = W32(EFUSE + 0x54), k;
    analog_of(0x6A, 0, 15 << 4, 10 << 4);
    analog_of(0x6A, 1, 15, 10);
    analog_of(0x6D, 10, 0, 3);
    analog_of(0x6D, 13, 3 << 2, 0);
    analog_of(0x6A, 4, 15, 0);
    k = v >> 16 & 15;
    change(PMU + 0x28, 0, 1 << 18);
    change(PMU + 0x28, 31u << 27, (k ? k + 16 : 24) << 27);
    k = v >> 20 & 15;
    k = k ? k + 20 : 29;
    change(PMU + 0x9C, 31u << 27, (k > 31 ? 31 : k) << 27);
    k = W32(PMU + 0x28) >> 9 & 31;
    if (k < 27) k = 27;
    change(PMU + 0x204, 0, 1 << 11);
    change(PMU + 0x204, 1 << 7, 0);
    change(PMU + 0x204, 0, 1);
    change(PMU + 0x10C, 3, 0);
    change(PMU + 0x18, 31 << 18, k << 18);
    wait_us(2000);
    change(0x50110008, 255 << 21, 0xEF << 21);
    change(PMU + 0x204, 1 << 11, 0);
    wait_us(20);
    change(PMU + 0x28, 1 << 18, 0);
}
static u32 speed(void) {                        /* in MHz */
    u64 t = ticks();
    u32 c = CSRR(mcycle);
    while (ticks() - t < 16000) ;
    return (CSRR(mcycle) - c) / 1000;
}
static void set_divider(u32 at, u32 mask, u32 bits) {
    change(at, mask, bits);
    change(HP_CLOCK + 4, 0, 1 << 4);
    for (u32 k = 0; k < 100000 && W32(HP_CLOCK + 4) & 1 << 4; k++) ;
}
static u32 full_speed(void) {
    u32 mhz = speed(), from = W32(LP_CLOCK + 0x40) & 3, k;
    if (mhz >= 300) return mhz;
    change(LP_CLOCK + 0x40, 3, 0);              /* the crystal, meanwhile */
    change(LP_PERI, 0, 1 << 27);
    STEP("more voltage, before", W32(PMU + 0x28));
    more_voltage();
    STEP("now", W32(PMU + 0x18));
    W32(PMU + 0xCC) = 1 << 27 | 1 << 23;
    W32(PMU + 0xCC) = 1 << 17;
    change(HP_CLOCK + 0xBC, 1 << 3, 0);
    analog_of(0x67, 2, 255, 5 << 4);
    analog_of(0x67, 3, 255, 10);
    analog_of(0x67, 6, 255, 1 << 6 | 3 << 4 | 3);
    for (k = 0; k < 500 && !(W32(HP_CLOCK + 0xBC) & 1 << 2); k++) wait_us(20);
    wait_us(10);
    change(HP_CLOCK + 0xBC, 0, 1 << 3);
    STEP("calibration, 500: no", k);
    if (k == 500) {                             /* as before */
        change(LP_CLOCK + 0x40, 3, from);
        return speed();
    }
    set_divider(HP_CLOCK + 0x0C, 255 << 16, 1 << 16);        /* devices: 100 MHz, system and memory: 200 MHz */
    set_divider(HP_CLOCK + 0x08, 255u << 24, 0);
    set_divider(HP_CLOCK + 0x08, 255, 1);
    set_divider(HP_CLOCK + 0x04, 0xFFFFFF << 5, 0);
    change(LP_CLOCK + 0x40, 3, 1);
    return speed();
}

/* ---- the flash memory, after the start from there: single transactions with 64 bytes, one line, a quarter of its clock */
#define FLASH1 0x5008D000u
static int read_flash(u32 from, u32 to, u32 n) {
    u32 k, i;
    W32(FLASH1 + 0x08) = 1 << 21;
    W32(FLASH1 + 0x14) = 3 << 16 | 1 << 8 | 3;
    change(FLASH1 + 0x18, 0xF8000000, 1u << 31 | 1 << 30 | 1 << 28);
    W32(FLASH1 + 0x1C) = 23u << 26;
    W32(FLASH1 + 0x20) = 7u << 28 | 3;
    W32(FLASH1 + 0x28) = 511;
    for (k = 0; k < n; k += 64) {
        W32(FLASH1 + 0x04) = from + k;
        W32(FLASH1) = 1 << 18;
        for (i = 0; W32(FLASH1) & 1 << 18; i++) if (i > 1000000) return 0;
        for (i = 0; i < 64 && k + i < n; i += 4) W32(to + k + i) = W32(FLASH1 + 0x58 + i);
    }
    return 1;
}
#endif

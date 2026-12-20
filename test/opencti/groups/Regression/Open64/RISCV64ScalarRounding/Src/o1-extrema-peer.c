/* Independent freestanding caller. Use integer bit comparisons for signed
   zero and quiet NaNs, including each possible unordered operand. */
extern float maximum_f(float, float), minimum_f(float, float);
extern double maximum_d(double, double), minimum_d(double, double);
extern float memory_f(float *, float *);
extern double memory_d(double *, double *);

typedef unsigned long long u64;
typedef unsigned int u32;
union F { float value; u32 bits; };
union D { double value; u64 bits; };

static u64 selected(u64 a, u64 b, u64 sign, u64 infinity, int maximum)
{
    u64 x = a & ~sign, y = b & ~sign;
    if (x > infinity || y > infinity) return b;
    if (x == 0 && y == 0) return a;
    u64 ka = a & sign ? (~a & (sign | (sign - 1))) : (a ^ sign);
    u64 kb = b & sign ? (~b & (sign | (sign - 1))) : (b ^ sign);
    return (maximum ? ka >= kb : ka <= kb) ? a : b;
}

static int verify(void)
{
    const u32 f[] = {0x3f800000, 0xbf800000, 0x40000000,
#ifndef RELAXED
        0, 0x80000000, 0x7f800000, 0xff800000, 0x7fc00025,
#endif
    };
    const u64 d[] = {0x3ff0000000000000ULL, 0xbff0000000000000ULL, 0x4000000000000000ULL,
#ifndef RELAXED
        0, 0x8000000000000000ULL, 0x7ff0000000000000ULL,
        0xfff0000000000000ULL, 0x7ff8000000000025ULL,
#endif
    };
    for (unsigned i = 0; i < sizeof(f) / sizeof(f[0]); ++i)
        for (unsigned j = 0; j < sizeof(f) / sizeof(f[0]); ++j) {
            union F a = {.bits = f[i]}, b = {.bits = f[j]}, r;
            r.value = maximum_f(a.value, b.value);
            if (r.bits != selected(a.bits, b.bits, 0x80000000ULL, 0x7f800000, 1)) return 1;
            r.value = minimum_f(a.value, b.value);
            if (r.bits != selected(a.bits, b.bits, 0x80000000ULL, 0x7f800000, 0)) return 2;
        }
    for (unsigned i = 0; i < sizeof(d) / sizeof(d[0]); ++i)
        for (unsigned j = 0; j < sizeof(d) / sizeof(d[0]); ++j) {
            union D a = {.bits = d[i]}, b = {.bits = d[j]}, r;
            r.value = maximum_d(a.value, b.value);
            if (r.bits != selected(a.bits, b.bits, 0x8000000000000000ULL, 0x7ff0000000000000ULL, 1)) return 3;
            r.value = minimum_d(a.value, b.value);
            if (r.bits != selected(a.bits, b.bits, 0x8000000000000000ULL, 0x7ff0000000000000ULL, 0)) return 4;
        }
    float f1 = 2, f2 = 3;
    double d1 = 2, d2 = 3;
    if (memory_f(&f1, &f2) != 4 || f1 != 2 || f2 != 7) return 5;
    if (memory_f(&f1, &f1) != 9 || f1 != 7) return 6;
    if (memory_d(&d1, &d2) != 4 || d1 != 2 || d2 != 7) return 7;
    if (memory_d(&d1, &d1) != 9 || d1 != 7) return 8;
    return 0;
}

void _start(void)
{
    register long status __asm__("a0") = verify();
    register long syscall __asm__("a7") = 93;
    __asm__ volatile("ecall" : : "r"(status), "r"(syscall) : "memory");
    __builtin_unreachable();
}

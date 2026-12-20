/* Scalar C peers for the RV64GC screen. The CALLER half is built with GCC
   and checks each compiler's object against fixed values. No target libc. */
#ifdef CALLER
#include "array-entry.c"

#if defined(EXIT)
/* Verify that the hosted main actually calls exit with its source status. */
void exit(int status)
{
    finish(status);
    __builtin_unreachable();
}
#elif defined(COUNT) || defined(WORD)
#ifdef COUNT
typedef unsigned long word;
#else
typedef unsigned int word;
#endif
extern int foo(word);
extern int bar(word);

/* A single set bit gives independent leading and trailing counts. C leaves
   zero undefined, so exercise every nonzero power of two and the full mask. */
int main(void)
{
    const int width = sizeof(word) * 8;
    for (int bit = 0; bit < width; ++bit) {
        word x = (word)1 << bit;
        if (foo(x) != width - 1 - bit || bar(x) != bit)
            return bit + 1;
    }
    return foo(~(word)0) || bar(~(word)0);
}
#elif defined(SWAP)
extern unsigned foo32(unsigned);
extern unsigned foo32_1(unsigned);
extern unsigned long foo64(unsigned long);
extern unsigned long foo64_1(unsigned long);

/* Check both the explicit expression and the builtin, including high bits. */
int main(void)
{
    const unsigned x = 0x89abcdefU;
    const unsigned long y = 0x0123456789abcdefUL;
    return foo32(x) != 0xefcdab89U || foo32_1(x) != 0xefcdab89U ||
           foo64(y) != 0xefcdab8967452301UL || foo64_1(y) != 0xefcdab8967452301UL ||
           foo64_1(1UL << 63) != 128 || foo32_1(0) != 0;
}
#elif defined(CAS)
extern int exchange(unsigned short *, unsigned short *, unsigned short);

/* On failure only expected changes. On success only the chosen lane changes. */
int main(void)
{
    _Alignas(4) unsigned short lanes[] = { 0x4657, 0x8103 };
    unsigned short expected = 123;
    if (exchange(lanes + 1, &expected, 17) || expected != 0x8103 ||
        lanes[0] != 0x4657 || lanes[1] != 0x8103)
        return 1;
    return !exchange(lanes + 1, &expected, 17) || expected != 0x8103 ||
           lanes[0] != 0x4657 || lanes[1] != 17;
}
#elif defined(UPDATE)
/* Put the two named atomic objects in opposite lanes of the same word. */
__asm__(".pushsection .bss\n.balign 4\n.globl low, high\n"
        "low: .zero 2\nhigh: .zero 2\n.popsection");
extern _Atomic _Float16 low, high;
extern _Float16 post_inc(void), pre_dec(void), post_dec(void), pre_inc(void);
extern float __real___extendhfsf2(_Float16);
static volatile int inject;

/* Force a mismatch between load and CAS once. A correct retry must recompute
   the desired bits and return the old value of the successful attempt. */
float __wrap___extendhfsf2(_Float16 x)
{
    if (inject) {
        inject = 0;
        low = 4.0f16;
    }
    return __real___extendhfsf2(x);
}

/* Observe the exact binary16 result including the sign bit of zero. */
static unsigned bits(_Float16 x)
{
    union { _Float16 value; unsigned short payload; } u = { x };
    return u.payload;
}

/* Verify both return conventions, lane isolation, a forced retry and a tie. */
int main(void)
{
    low = -0.0f16;
    high = -2.0f16;
    if (bits(post_inc()) != 0x8000 || bits(low) != 0x3c00 || bits(high) != 0xc000)
        return 1;
    if (bits(pre_dec()) != 0xc200 || bits(high) != 0xc200 || bits(low) != 0x3c00)
        return 2;
    if (bits(post_dec()) != 0x3c00 || bits(low) != 0 || bits(high) != 0xc200)
        return 3;
    if (bits(pre_inc()) != 0xc000 || bits(high) != 0xc000 || bits(low) != 0)
        return 4;
    inject = 1;
    if (bits(post_inc()) != 0x4400 || inject || bits(low) != 0x4500 || bits(high) != 0xc000)
        return 5;
    low = 2048.0f16;
    return bits(post_inc()) != 0x6800 || bits(low) != 0x6800;
}
#endif
#elif defined(WORD)
/* A 32-bit input must not count the additional high bits of the helper. */
int foo(unsigned x) { return __builtin_clz(x); }
int bar(unsigned x) { return __builtin_ctz(x); }
#elif defined(CAS)
/* Exercise the explicit CAS writeback path shared with the implicit update. */
int exchange(unsigned short *p, unsigned short *expected, unsigned short desired)
{
    return __atomic_compare_exchange_n(p, expected, desired, 0, 5, 5);
}
#elif defined(UPDATE)
/* Exercise initialized external objects instead of reading an indeterminate
   local as in the compile-only GCC case. */
extern _Atomic _Float16 low, high;
_Float16 post_inc(void) { return low++; }
_Float16 pre_dec(void) { return --high; }
_Float16 post_dec(void) { return low--; }
_Float16 pre_inc(void) { return ++high; }
#else
#error Select a scalar operation or its driver
#endif

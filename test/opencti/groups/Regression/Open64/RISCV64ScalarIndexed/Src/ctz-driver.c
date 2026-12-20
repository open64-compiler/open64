/* Standalone scalar references for GCC and Open64 objects. The existing
   entry point returns the first failing condition to QEMU. */
#include "array-entry.c"

#if defined(CHECK_PROGRAM)
/* The upstream program also uses the libc ffs entry points. Forward
   both widths to LLVM compiler-rt, including the defined zero case. */
extern int __ffsdi2(long long);

/* Preserve the word's low bits when crossing the signed runtime ABI. */
int ffs(int value)
{
    return __ffsdi2((unsigned)value);
}

/* Forward all 64 bits and the one-based index without conversion. */
int ffsll(long long value)
{
    return __ffsdi2(value);
}
#elif defined(CHECK_PAIR)
extern int count_pair(unsigned *, unsigned long *);

/* Distinguish word and XLEN counts and catch repeated evaluation. */
int main(void)
{
    unsigned word = 1U << 31;
    unsigned long wide = 1UL << 63;
    int result = count_pair(&word, &wide);
    return result != 94 || word != (1U << 31) + 1 || wide != (1UL << 63) + 1;
}
#else
#include <stdint-gcc.h>
extern void LOOP(DEST *, SRC *, int);

/* Each selected GCC loop converts its input to unsigned int before CTZ.
   Exercise every possible low set bit and keep zero outside the domain. */
int main(void)
{
    SRC src[66];
    DEST dst[68];
    unsigned expected[66];
    int count = 0;
    for (unsigned shift = 0; shift < 32 && shift < sizeof(SRC) * 8; ++shift) {
        src[count++] = (SRC)(1U << shift);
        src[count++] = (SRC)(~0UL << shift);
    }
    if (sizeof(SRC) == 8) {
        src[count++] = (SRC)((1UL << 44) | 24);
        src[count++] = (SRC)((1UL << 63) | (1UL << 31));
    }
    for (int i = 0; i < count; ++i) {
        unsigned word = (unsigned)src[i];
        if (!word)
            return 1;
        expected[i] = 0;
        while ((word & 1U) == 0) {
            ++expected[i];
            word >>= 1;
        }
    }
    for (int i = 0; i < count + 2; ++i)
        dst[i] = 77;
    LOOP(dst + 1, src, 0);
    if (dst[1] != 77)
        return 2;
    LOOP(dst + 1, src, count);
    if (dst[0] != 77 || dst[count + 1] != 77)
        return 3;
    for (int i = 0; i < count; ++i)
        if (dst[i + 1] != (DEST)expected[i])
            return 4;
    return 0;
}
#endif

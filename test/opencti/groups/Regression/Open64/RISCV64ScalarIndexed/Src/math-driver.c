/* Independent binary16 inputs and answers for scalar library-call loops.
   A generated header instantiates every half signature in the input. */
typedef _Float16 half;
typedef unsigned short word;
typedef union { half value; word bits; } sample;
enum operation { FABS, SQRT, NEG, COPYSIGN, NCOPYSIGN, XORSIGN };

static half a[2048], b[2048], dest[2050], pred[2048];
static int enabled[2048];
static const word input[] = { 0, 0x8000, 1, 0x8001, 0x3c01, 0xc300, 0x7bff, 0xfc00 };
static const word squares[] = { 0, 0x8000, 0x3400, 0x3c00, 0x4400, 0x4880, 0x4c00, 0x7c00 };
static const word roots[] = { 0, 0x8000, 0x3800, 0x3c00, 0x4000, 0x4200, 0x4400, 0x7c00 };

/* Build a fresh, disjoint call frame. Vary the phase so even a one-element
   loop sees both signs, and exercise both outcomes of each predicate. */
static void prepare(enum operation op, unsigned n, unsigned phase)
{
    dest[0] = dest[n + 1] = 13;
    for (unsigned i = 0; i < n; ++i) {
        unsigned index = (i + phase) % 8;
        unsigned flag = (i + phase / 2) % 4;
        a[i] = (sample){ .bits = op == SQRT ? squares[index] : input[index] }.value;
        b[i] = (sample){ .bits = input[(i * 3 + phase + 1) % 8] }.value;
        pred[i] = (sample){ .bits = flag == 0 ? 0 : flag == 1 ? 0x8000 :
                                    flag == 2 ? 1 : 0x7e00 }.value;
        enabled[i] = (i + phase / 2) & 1;
        dest[i + 1] = 29;
    }
}

/* Compare payloads without calling any of the functions under test. */
static int verify(enum operation op, unsigned n, unsigned phase, int scalar)
{
    if (dest[0] != 13 || dest[n + 1] != 13)
        return 1;
    for (unsigned i = 0; i < n; ++i) {
        word x = (sample){ a[i] }.bits;
        word y = (sample){ b[scalar ? 0 : i] }.bits;
        word expected;
        if (CONDITIONAL && !enabled[i])
            expected = 0x4f40; /* 29 */
        else if (VARIANT && !((sample){ pred[i] }.bits & 0x7fff))
            expected = VARIANT == 1 ? x : VARIANT == 2 ? y : VARIANT == 3 ? 0x4500 : 0;
        else if (op == SQRT)
            expected = roots[(i + phase) % 8];
        else if (op == FABS)
            expected = x & 0x7fff;
        else if (op == NEG)
            expected = x ^ 0x8000;
        else if (op == XORSIGN)
            expected = x ^ (y & 0x8000);
        else
            expected = (x & 0x7fff) | ((y & 0x8000) ^ (op == NCOPYSIGN ? 0x8000 : 0));
        if ((sample){ dest[i + 1] }.bits != expected)
            return 2;
    }
    return 0;
}

/* Preserve the original C prototypes, including scalar and array sign inputs. */
#define FIXED(fn, n) extern void fn(half *, half *); fn(dest + 1, a)
#define BOTH(fn, n) extern void fn(half *, half *, half *); fn(dest + 1, a, b)
#define VALUE(fn, n) extern void fn(half *, half *, half); fn(dest + 1, a, b[0])
#define ARRAY(fn, n) extern void fn(half *, half *, int); fn(dest + 1, a, n)
#if VARIANT == 2
#define CHOOSE(fn, n) extern void fn(half *, half *, half *, half *, int); \
    fn(dest + 1, a, b, pred, n)
#else
#define CHOOSE(fn, n) extern void fn(half *, half *, half *, int); fn(dest + 1, a, pred, n)
#endif
#if CONDITIONAL
#define PAIR(fn, n) extern void fn(half *, half *, half *, int *, int); \
    fn(dest + 1, a, b, enabled, n)
#define SCALAR(fn, n) extern void fn(half *, half *, half, int *, int); \
    fn(dest + 1, a, b[0], enabled, n)
#else
#define PAIR(fn, n) extern void fn(half *, half *, half *, int); fn(dest + 1, a, b, n)
#define SCALAR(fn, n) extern void fn(half *, half *, half, int); fn(dest + 1, a, b[0], n)
#endif
#define SCALAR_FIXED 0
#define SCALAR_BOTH 0
#define SCALAR_VALUE 1
#define SCALAR_ARRAY 0
#define SCALAR_CHOOSE 0
#define SCALAR_PAIR 0
#define SCALAR_SCALAR 1
#define CHECK(fn, signature, op, n) \
    for (unsigned phase = 0; phase < 8; ++phase) { \
        prepare(op, n, phase); \
        signature(fn, n); \
        if (verify(op, n, phase, SCALAR_##signature)) return __LINE__; \
    }

/* Return the failing generated row to the freestanding entry point. */
static int run(void)
{
#include "math-cases.h"
    return 0;
}

/* Report the result through Linux exit without a C startup dependency. */
void _start(void)
{
    register long status __asm__("a0") = run();
    register long syscall __asm__("a7") = 93;
    __asm__ volatile("ecall" : : "r"(status), "r"(syscall) : "memory");
    __builtin_unreachable();
}

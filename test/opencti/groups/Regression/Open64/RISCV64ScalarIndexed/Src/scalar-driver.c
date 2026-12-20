/* Match the binary16 instantiation in each external scalar loop. */
#include <stdint-gcc.h>
#if INDEX_CASE == 1 || INDEX_CASE == 5
typedef uint16_t index_type;
#elif INDEX_CASE == 2 || INDEX_CASE == 6
typedef int16_t index_type;
#elif INDEX_CASE == 3
typedef uint8_t index_type;
#elif INDEX_CASE == 4
typedef int8_t index_type;
#elif INDEX_CASE == 7
typedef uint32_t index_type;
#elif INDEX_CASE == 8
typedef int32_t index_type;
#elif INDEX_CASE == 9
typedef uint64_t index_type;
#elif INDEX_CASE == 10
typedef int64_t index_type;
#else
#error Unknown scalar index profile
#endif

#if MASKED
extern void f__Float16(_Float16 *, _Float16 *, index_type *, index_type *);
#else
extern void f__Float16(_Float16 *, _Float16 *, index_type *);
#endif

/* Use negative signed offsets and unsigned offsets above 127. Check all
   results, the two adjacent objects, and the all-false path with no source. */
static int verify(void)
{
    enum { origin = INDEX_CASE % 2 ? 0 : 128 };
    _Float16 src[256], dest[130], expected[128];
    index_type indices[128], cond[128];
    dest[0] = -8.0f16;
    dest[129] = 8.0f16;
    for (int i = 0; i < 256; ++i)
        src[i] = (_Float16)((float)(i - 100) * 0.125f);
    for (int i = 0; i < 128; ++i) {
        int offset = (37 * i + 19) % 256;
        indices[i] = offset - origin;
        cond[i] = i % 3;
        dest[i + 1] = (i & 1) ? 1.5f16 : -2.5f16;
        expected[i] = dest[i + 1];
        if (!MASKED || cond[i])
            expected[i] = (_Float16)((float)expected[i] + (float)src[offset]);
    }
#if MASKED
    f__Float16(dest + 1, src + origin, indices, cond);
    for (int i = 0; i < 128; ++i)
        cond[i] = 0;
    f__Float16(dest + 1, 0, 0, cond);
#else
    f__Float16(dest + 1, src + origin, indices);
#endif
    if (dest[0] != -8.0f16 || dest[129] != 8.0f16)
        return 1;
    for (int i = 0; i < 128; ++i)
        if (dest[i + 1] != expected[i])
            return 2 + i;
    return 0;
}

/* Freestanding Linux exit for both the GCC oracle and the Open64 object. */
void _start(void)
{
    register long status __asm__("a0") = verify();
    register long syscall __asm__("a7") = 93;
    __asm__ volatile("ecall" : : "r"(status), "r"(syscall) : "memory");
    __builtin_unreachable();
}

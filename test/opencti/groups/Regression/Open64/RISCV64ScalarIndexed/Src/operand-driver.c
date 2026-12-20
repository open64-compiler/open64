/* Supply an independent scalar oracle for compile-only kernels. For min
   and max, also run the upstream main before checking both signatures. */
#ifdef EXTREMA
#define main check_extrema
#endif
#include "array-entry.c"
#ifdef EXTREMA
#undef main
extern int main(void);
extern void PAIR(_Float16 *, _Float16 *, _Float16 *, int);
extern void SCALAR(_Float16 *, _Float16 *, _Float16, int);

/* The upstream assertions compare with a relational expression. Check
   the actual result independently for both orderings and equal inputs. */
int check_extrema(void)
{
    int status = main();
    if (status)
        return status;
    _Float16 a[] = {-3, 1, 7}, b[] = {2, 1, -2}, out[3];
    PAIR(out, a, b, 3);
    if (out[0] != (MAXIMUM ? 2 : -3) || out[1] != 1 ||
        out[2] != (MAXIMUM ? 7 : -2))
        return 1;
    SCALAR(out, a, 1, 3);
    if (out[0] != (MAXIMUM ? 1 : -3) || out[1] != 1 ||
        out[2] != (MAXIMUM ? 7 : 1))
        return 2;
    return 0;
}
#else
#if VARIANT == 5
#define EXTRA_PARAMETER _Float16 *,
#define EXTRA_ARGUMENT merged,
#else
#define EXTRA_PARAMETER
#define EXTRA_ARGUMENT
#endif

/* Drive both predicate outcomes using exactly representable values.
   The false arm varies independently of the arithmetic constant. */
static int check(void (*kernel)(_Float16 *, _Float16 *, short *,
                                EXTRA_PARAMETER int), int twice_constant)
{
    _Float16 a[] = {-4, 6, 10}, out[3];
    short pred[] = {0, 1, 2};
#if VARIANT == 5
    _Float16 merged[] = {9, -7, 9};
    int otherwise = -7;
#elif VARIANT == 4
    int otherwise = 0;
#elif VARIANT == 3
    int otherwise = MULTIPLY ? 8 : 4;
#else
    int otherwise = 6;
#endif
    kernel(out, a, pred, EXTRA_ARGUMENT 3);
    return 2 * (float)out[0] != (MULTIPLY ? -4 * twice_constant : -8 + twice_constant) ||
           out[1] != otherwise ||
           2 * (float)out[2] != (MULTIPLY ? 10 * twice_constant : 20 + twice_constant);
}

/* Exercise each scalar half specialization of the selected source. */
int main(void)
{
#define CHECK(name, value)                                                     \
    extern void test__Float16_##name(_Float16 *, _Float16 *, short *,          \
                                     EXTRA_PARAMETER int);                     \
    if (check(test__Float16_##name, value)) return 1
    CHECK(half, 1);
    CHECK(two, 4);
#if MULTIPLY
    CHECK(four, 8);
#else
    CHECK(one, 2);
    CHECK(minus_half, -1);
    CHECK(minus_one, -2);
    CHECK(minus_two, -4);
#endif
    return 0;
}
#endif

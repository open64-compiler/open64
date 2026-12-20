/* A single caller exercises the Open64 and GCC implementations separately. */
typedef _Float16 half;
typedef union { unsigned short bits; half value; } half_bits;
extern void choose_arithmetic(half *, int, volatile half *, volatile half *, half *, int *);
extern void choose_int(int *, int *, int *, int *);
extern void choose_float(float *, float *, float *, float *);
extern void choose_double(double *, double *, double *, double *);
extern void choose_half(half *, half *, half *, half *);

/* Verify lazy accesses, ties-to-even narrowing and direct floating truth.
   Use independent control types to catch regressions in shared selection. */
static int verify(void)
{
    half out, a = 1, b = 3, y = 0x1p-11f16;
    int indices[] = { 0, 0 };
    choose_arithmetic(&out, 1, &a, 0, &y, indices);
    if (out != 1 || indices[0] != 1 || indices[1] != 0) return 1;
    choose_arithmetic(&out, 0, 0, &a, &b, indices);
    half_bits third = { .value = out };
    if (third.bits != 0x3555 || indices[0] != 1 || indices[1] != 1) return 2;

    half_bits flags[] = { { 0 }, { 0x8000 }, { 1 }, { 0x7e01 } };
    for (int i = 0; i < 4; ++i) {
        choose_half(&out, &flags[i].value, &a, &b);
        if (out != (i < 2 ? -2 : 3)) return 3 + i;
    }
    for (int i = 0; i < 2; ++i) {
        int x = 5, z = 2, result, expected = i ? 10 : 3;
        float fx = x, fz = z, ff = i, single;
        double dx = x, dz = z, df = i, wide;
        choose_int(&result, &i, &x, &z);
        choose_float(&single, &ff, &fx, &fz);
        choose_double(&wide, &df, &dx, &dz);
        if (result != expected || single != expected || wide != expected) return 7 + i;
    }
    return 0;
}

/* Pass the first failed check to Linux without a target C library. */
void _start(void)
{
    register long status __asm__("a0") = verify();
    register long syscall __asm__("a7") = 93;
    __asm__ volatile("ecall" : : "r"(status), "r"(syscall) : "memory");
    __builtin_unreachable();
}

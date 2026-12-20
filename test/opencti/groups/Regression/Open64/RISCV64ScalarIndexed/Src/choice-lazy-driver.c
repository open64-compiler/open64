/* Call both compilers' definitions with inaccessible unselected arms. */
extern void choose(_Float16 *, _Float16 *, _Float16 *,
                   volatile _Float16 *, volatile _Float16 *, int *);
extern void choose_value(_Float16 *, _Float16 *, _Float16 *, _Float16);

/* Check branch-local increments, signed zero equality and the selected
   NaN payload. Return a distinct exit status for each failure. */
static int verify(void)
{
    typedef union { unsigned short bits; _Float16 value; } half_bits;
    _Float16 out[2], x = -2.0f16, y = 1.0f16, a = 5.0f16, b = 6.0f16;
    int indices[] = { 0, 0 };
    choose(out, &x, &y, &a, 0, indices);
    if (out[0] != a || indices[0] != 1 || indices[1] != 0) return 1;
    choose(out, &y, &x, 0, &b, indices);
    if (out[0] != b || indices[0] != 1 || indices[1] != 1) return 2;
    half_bits payload = { 0xfe53 };
    choose_value(out, &x, &y, payload.value);
    if (out[0] != x || out[1] != y) return 3;
    x = -0.0f16;
    y = 0.0f16;
    choose_value(out, &x, &y, payload.value);
    for (int i = 0; i < 2; ++i) {
        half_bits result = { .value = out[i] };
        if (result.bits != payload.bits) return 4 + i;
    }
    return 0;
}

/* Pass the result to Linux without a target C library. */
void _start(void)
{
    register long status __asm__("a0") = verify();
    register long syscall __asm__("a7") = 93;
    __asm__ volatile("ecall" : : "r"(status), "r"(syscall) : "memory");
    __builtin_unreachable();
}

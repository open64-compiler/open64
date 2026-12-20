extern void inc(volatile _Float16 *, const _Float16 *);
extern void dec(volatile _Float16 *, const _Float16 *);
extern void mul(volatile _Float16 *, const _Float16 *);
extern void divide(volatile _Float16 *, const _Float16 *);
extern int indexed(_Float16 *, const _Float16 *);

/* Check the stored bits independently of the compiler's half comparisons. */
static int verify(void)
{
    union { _Float16 value; unsigned short bits; } x, y;
    _Float16 pair[2];
    x.bits = 0x3c00;
    y.bits = 0x1000;
    inc(&x.value, &y.value);
    if (x.bits != 0x3c00) return 1;  /* 1 + 2^-11 rounds to even. */
    x.bits = 0x3c01;
    inc(&x.value, &y.value);
    if (x.bits != 0x3c02) return 2;
    x.bits = 1;
    y.bits = 1;
    inc(&x.value, &y.value);
    if (x.bits != 2) return 3;
    x.bits = 0x3c00;
    y.bits = 0x4000;
    dec(&x.value, &y.value);
    if (x.bits != 0xbc00) return 4;
    mul(&x.value, &y.value);
    if (x.bits != 0xc000) return 5;
    y.bits = 0x4200;
    divide(&x.value, &y.value);
    if (x.bits != 0xb955) return 6;  /* -2 / 3 */
    pair[0] = 1.5f16;
    pair[1] = -4.0f16;
    if (indexed(pair, pair) != 1) return 7;
    if (pair[0] != 3.0f16 || pair[1] != -4.0f16) return 8;
    return 0;
}

/* Return the first failure code directly to QEMU. */
void _start(void)
{
    register long status __asm__("a0") = verify();
    register long syscall __asm__("a7") = 93;
    __asm__ volatile("ecall" : : "r"(status), "r"(syscall) : "memory");
    __builtin_unreachable();
}

/* Exercise Open64 and GCC through the same LP64D call sites. */
extern double lp64d_add64(double, double);
extern float lp64d_div32(float, float);
extern double reference_add64(double, double);
extern float reference_div32(float, float);

/* Check the rounded bits, including signed zero, using an independent result. */
static int check_add(double (*add)(double, double))
{
    const union { double value; unsigned long bits; } negative_zero = { -0.0 };
    union { double value; unsigned long bits; } result;
    result.value = add(1.25, -2.5);
    if (result.value != -1.25) {
        return 1;
    }
    result.value = add(negative_zero.value, negative_zero.value);
    if (result.bits != negative_zero.bits) {
        return 2;
    }
    /* Set rounding toward +infinity. The sum is halfway between two doubles. */
    __asm__ volatile("csrwi frm, 3" ::: "memory");
    result.value = add(1.0, 0x1p-53);
    __asm__ volatile("csrwi frm, 0" ::: "memory");
    return result.bits == 0x3ff0000000000001UL ? 0 : 3;
}

/* Check the F result's sign and the architectural divide-by-zero flag. */
static int check_div(float (*divide)(float, float))
{
    union { float value; unsigned int bits; } result;
    unsigned long flags;
    if (divide(7.0f, 2.0f) != 3.5f) {
        return 4;
    }
    __asm__ volatile("csrwi fflags, 0" ::: "memory");
    result.value = divide(-1.0f, 0.0f);
    __asm__ volatile("frflags %0" : "=r"(flags) :: "memory");
    return result.bits == 0xff800000U && flags == 8 ? 0 : 5;
}

/* Called by the freestanding entry stub. Report whether either compiler differs. */
int lp64d_check(void)
{
    return check_add(lp64d_add64) || check_div(lp64d_div32) ||
           check_add(reference_add64) || check_div(reference_div32);
}

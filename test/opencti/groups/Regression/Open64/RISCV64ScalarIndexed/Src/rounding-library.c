/* Freestanding test callees for GCC and Open64. Implement the sampled value
   semantics only, without libm exception flags or signaling NaN handling. */
#define JOIN_INNER(a, b) a##b
#define JOIN(a, b) JOIN_INNER(a, b)

/* Round an IEEE payload without an FP conversion or a recursive builtin.
   Preserve signed zero and nonfinite inputs. Mode 5 reads the caller's frm. */
static unsigned long round_bits(unsigned long bits, unsigned frac, unsigned exp_bits)
{
    unsigned long sign = bits & (1UL << (frac + exp_bits));
    unsigned long mag = bits ^ sign;
    unsigned bias = (1U << (exp_bits - 1)) - 1;
    unsigned exp = mag >> frac;
    unsigned mode = MODE;
    unsigned long unit, half, whole, rem;
    int odd;
    if (mag == 0 || exp >= bias + frac)
        return bits;
    if (mode == 5)
        __asm__ volatile("csrr %0, frm" : "=r"(mode));
    if (exp < bias) {
        /* Below one, compare magnitudes directly with the encoding of 0.5. */
        unit = (unsigned long)bias << frac;
        half = (unsigned long)(bias - 1) << frac;
        whole = 0;
        rem = mag;
        odd = 0;
    } else {
        unit = 1UL << (bias + frac - exp);
        half = unit >> 1;
        rem = mag & (unit - 1);
        whole = mag - rem;
        odd = (whole & unit) != 0 || exp == bias;
    }
    if (rem && ((mode == 3 && !sign) || (mode == 2 && sign) ||
                (mode == 4 && rem >= half) ||
                (mode == 0 && (rem > half || (rem == half && odd)))))
        whole += unit;
    return sign | whole;
}

#ifdef RESULT
/* Model the long or long long ABI for finite inputs. Widen the exact
   rounded half before converting it to the signed integer result. */
RESULT JOIN(OP, f16)(_Float16 x)
{
    union { _Float16 value; unsigned short bits; } arg = { x };
    arg.bits = round_bits(arg.bits, 10, 5);
    return (RESULT)(float)arg.value;
}
#else
/* Expose the ordinary typed ABI of each external floating result. */
#define DEFINE(fn, T, U, frac, exp) \
    T fn(T x) \
    { \
        union { T value; U bits; } arg = { x }; \
        arg.bits = round_bits(arg.bits, frac, exp); \
        return arg.value; \
    }
DEFINE(JOIN(OP, f16), _Float16, unsigned short, 10, 5)
DEFINE(JOIN(OP, f), float, unsigned int, 23, 8)
DEFINE(OP, double, unsigned long, 52, 11)
#endif

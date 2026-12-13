typedef _Float16 (*half_function)(_Float16);
extern _Float16 oracle_half(_Float16);

_Float16 half_local(_Float16 a, _Float16 b)
{
    _Float16 slot = a;
    slot = b;
    return oracle_half(slot);
}

_Float16 half_indirect(half_function callee, _Float16 a)
{
    return callee(a);
}

_Float16 half_integer_slot(double a, double b, double c, double d,
                           double e, double f, double g, double h, _Float16 i)
{
    return i;
}

_Float16 half_stack_slot(unsigned long a, unsigned long b, unsigned long c,
                         unsigned long d, unsigned long e, unsigned long f,
                         unsigned long g, unsigned long h,
                         double i, double j, double k, double l,
                         double m, double n, double o, double p, _Float16 q)
{
    return q;
}

extern _Float16 oracle_half_stack(unsigned long, unsigned long, unsigned long, unsigned long,
                                  unsigned long, unsigned long, unsigned long, unsigned long,
                                  double, double, double, double, double, double, double,
                                  double, _Float16);

_Float16 half_outgoing(unsigned long a, unsigned long b, unsigned long c,
                       unsigned long d, unsigned long e, unsigned long f,
                       unsigned long g, unsigned long h,
                       double i, double j, double k, double l,
                       double m, double n, double o, double p, _Float16 q)
{
    return oracle_half_stack(a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q);
}


#ifdef TEST_HALF_LP64
extern _Float16 oracle_unboxed_half(void);

/* Capture a full integer result whose ABI only defines the low halfword. */
_Float16 half_read_unboxed(void)
{
    return oracle_unboxed_half();
}
#endif

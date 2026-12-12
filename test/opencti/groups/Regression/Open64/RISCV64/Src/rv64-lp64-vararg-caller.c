extern unsigned long lp64_vararg_callee(unsigned long, unsigned long,
    unsigned long, unsigned long, unsigned long, unsigned long, unsigned long, ...);

unsigned long lp64_vararg_caller(unsigned long a, unsigned long b) {
    unsigned long result = lp64_vararg_callee(1UL, 2UL, 3UL, 4UL, 5UL, 6UL, 7UL, b, a);
    return result;
}

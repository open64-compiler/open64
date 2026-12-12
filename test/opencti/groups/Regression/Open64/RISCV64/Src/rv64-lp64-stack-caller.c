extern unsigned long lp64_stack_callee(unsigned long, unsigned long, unsigned long,
    unsigned long, unsigned long, unsigned long, unsigned long, unsigned long,
    unsigned long, unsigned long);
unsigned long lp64_stack_caller(unsigned long a, unsigned long b) {
    unsigned long result = lp64_stack_callee(1, 2, 3, 4, 5, 6, 7, 8, b, a);
    return result;
}

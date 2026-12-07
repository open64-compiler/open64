struct Payload { unsigned long x, y; };
extern unsigned long lp64_pair_callee(unsigned long, unsigned long, unsigned long,
    unsigned long, unsigned long, unsigned long, unsigned long, struct Payload);

unsigned long lp64_pair_caller(const struct Payload *p)
{
    unsigned long result = lp64_pair_callee(1, 2, 3, 4, 5, 6, 7, *p);
    return result;
}

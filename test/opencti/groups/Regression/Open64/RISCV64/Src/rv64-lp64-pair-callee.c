struct Payload { unsigned long x, y; };

unsigned long lp64_pair_callee(unsigned long a0, unsigned long a1, unsigned long a2,
    unsigned long a3, unsigned long a4, unsigned long a5, unsigned long a6, struct Payload pair)
{
    /* The aggregate straddles the final argument register and the stack. */
    return pair.x / pair.y;
}

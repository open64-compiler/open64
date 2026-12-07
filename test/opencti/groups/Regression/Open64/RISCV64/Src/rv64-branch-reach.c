/* The WHIRL fixture expands both loops using the counts selected by OpenCTI. */
#ifndef LARGE_STEPS
#define LARGE_STEPS 113
#endif
#ifndef SMALL_STEPS
#define SMALL_STEPS 4
#endif

unsigned long branch_reach(unsigned long a, unsigned long b)
{
    if (a < b) {
        for (unsigned i = 0; i < LARGE_STEPS; ++i)
            a += 0x123456789abcdefUL;
        for (unsigned i = 0; i < SMALL_STEPS; ++i)
            a += 1;
        return a;
    }
    return 29;
}

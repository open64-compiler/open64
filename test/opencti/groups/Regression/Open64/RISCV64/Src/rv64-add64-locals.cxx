// Keep the two operands and the result in stack storage at -O0.
extern "C" unsigned long add64_locals(unsigned long a, unsigned long b)
{
    volatile unsigned long left = a;
    volatile unsigned long right = b;
    volatile unsigned long sum = left + right;
    return sum;
}

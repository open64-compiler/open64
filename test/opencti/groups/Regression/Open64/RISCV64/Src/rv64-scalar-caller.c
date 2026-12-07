extern unsigned long scalar_callee(unsigned long a, unsigned long b);
unsigned long scalar_caller(unsigned long a, unsigned long b)
{
    unsigned long result = scalar_callee(b, a);
    return result + a + b;
}

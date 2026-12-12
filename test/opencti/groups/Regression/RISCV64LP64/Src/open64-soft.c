extern double gcc_soft_double(unsigned long tag, double a, double b);
extern float gcc_soft_float(unsigned long tag, float a, float b);

/* Interleave integer and floating parameters in the same LP64 register bank. */
double open64_soft_double(unsigned long tag, double a, double b)
{
    return a + b;
}

float open64_soft_float(unsigned long tag, float a, float b)
{
    return a * b;
}

double open64_forward_double(unsigned long tag, double a, double b)
{
    return gcc_soft_double(tag, a, b);
}

float open64_forward_float(unsigned long tag, float a, float b)
{
    return gcc_soft_float(tag, a, b);
}

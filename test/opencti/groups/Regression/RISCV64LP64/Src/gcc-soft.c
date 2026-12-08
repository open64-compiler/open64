extern double open64_soft_double(unsigned long tag, double a, double b);
extern float open64_soft_float(unsigned long tag, float a, float b);
extern double open64_forward_double(unsigned long tag, double a, double b);
extern float open64_forward_float(unsigned long tag, float a, float b);

double gcc_soft_double(unsigned long tag, double a, double b)
{
    return tag == 17 ? a - b : 0.0;
}

float gcc_soft_float(unsigned long tag, float a, float b)
{
    return tag == 23 ? a / b : 0.0f;
}

/* Separate entry points let QEMU report which direction failed. */
int check_gcc_to_open64(void)
{
    if (open64_soft_double(17, -2.25, 5.5) != 3.25)
        return 1;
    if (open64_soft_float(23, -1.5f, 2.5f) != -3.75f)
        return 2;
    return 0;
}

int check_open64_to_gcc(void)
{
    if (open64_forward_double(17, 4.5, 9.25) != -4.75)
        return 3;
    if (open64_forward_float(23, -9.0f, 2.0f) != -4.5f)
        return 4;
    return 0;
}

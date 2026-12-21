/* Strict selects must preserve the selected operand through VHO and CG. */
float maximum_f(float a, float b) { return a >= b ? a : b; }
float minimum_f(float a, float b) { return a <= b ? a : b; }
double maximum_d(double a, double b) { return a >= b ? a : b; }
double minimum_d(double a, double b) { return a <= b ? a : b; }

/* Exercise F4 and F8 dependence widths for aliased and disjoint accesses. */
float memory_f(float *a, float *b)
{
    float before = *a;
    *b = 7.0f;
    return before + *a;
}

double memory_d(double *a, double *b)
{
    double before = *a;
    *b = 7.0;
    return before + *a;
}

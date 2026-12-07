extern double lp64d_external(unsigned long, double, unsigned long);

double lp64d_forward(unsigned long tag, double value, unsigned long scale)
{
    return lp64d_external(tag, value, scale);
}

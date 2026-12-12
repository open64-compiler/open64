extern double lp64d_add64(double, double);

/* Call the C-to-WHIRL-to-assembly result from a GCC-linked Linux program. */
int main(void)
{
    if (lp64d_add64(1.875, 0.625) != 2.5) {
        return 1;
    }
    return lp64d_add64(-1.25, 3.5) != 2.25;
}

/* Round the selected double directly to half. Neither the unchosen
   pointer nor its index may be evaluated, even inside a comparison. */
static int matches(_Float16 *expected, int pick, volatile double *left,
                   volatile float *right, int *index)
{
    return *expected == (pick ? (_Float16)left[index[0]++]
                              : (_Float16)right[index[1]++]);
}

/* A value just above the halfway point would round down via F4. The
   implicit integer conversion tests the even tie at 2048 separately. */
int main(void)
{
    volatile double d = 0x1.0020008p0;
    volatile float f = -2.0f;
    volatile int i = 2048;
    _Float16 a[] = {0x1.004p0f16}, b[] = {-2.0f16}, c = 2048.0f16;
    int index[2] = {0};
    if (!matches(a, 1, &d, 0, index) || index[0] != 1 || index[1] != 0)
        return 1;
    if (!matches(b, 0, 0, &f, index) || index[0] != 1 || index[1] != 1)
        return 2;
    if (c != i + 1)
        return 3;
    return 0;
}

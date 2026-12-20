/* Only the chosen arm may read through its pointer or advance its index.
   Round the integer to half before subtracting the by-value operand. */
static void choose(_Float16 *out, int flag, volatile _Float16 *left,
                   volatile _Float16 *right, int *index, int scale,
                   _Float16 offset)
{
    _Float16 value = flag ? left[index[0]++] + (_Float16)scale - offset
                          : right[index[1]++] + offset;
    *out = value;
}

/* An unselected null pointer detects speculation. Both the argument and
   the explicit cast must round 2049 to 2048 before the arithmetic. */
int main(void)
{
    volatile _Float16 a[1] = {1.0f16}, b[1] = {-2048.0f16};
    _Float16 out[1], offset = 2048.0f16;
    int index[2] = {0};
    choose(out, 1, a, 0, index, 2049, offset);
    if (out[0] != 1 || index[0] != 1 || index[1] != 0)
        return 1;
    choose(out, 0, 0, b, index, 0, 2049);
    if (out[0] != 0 || index[0] != 1 || index[1] != 1)
        return 2;
    return 0;
}

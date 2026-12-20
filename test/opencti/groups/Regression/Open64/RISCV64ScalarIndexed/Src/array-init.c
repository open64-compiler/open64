/* Check the whole object before any ordinary store, including the tail
   after explicit elements. Leave nonzero values for the next invocation. */
static int check(int value)
{
    _Float16 empty[7] = {};
    _Float16 zero[128] = {0};
    _Float16 partial[9] = {value, 2049, 1.5f16};
    if (partial[0] != 5 || partial[1] != 2048 || partial[2] != 1.5f16)
        return 1;
    for (int i = 0; i < 7; ++i) {
        if (empty[i] != 0)
            return 2;
        empty[i] = value;
    }
    for (int i = 0; i < 128; ++i) {
        if (zero[i] != 0)
            return 3;
        zero[i] = value;
    }
    for (int i = 3; i < 9; ++i) {
        if (partial[i] != 0)
            return 4;
        partial[i] = value;
    }
    return 0;
}

/* At the half-way point 2049, an explicit cast rounds to 2048 while
   the uncast sum is still evaluated in single precision. */
int main(void)
{
    _Float16 a[2] = {2048, 1};
    return check(5) || check(5) || a[0] != (_Float16)(a[0] + a[1]) ||
           a[0] == a[0] + a[1];
}

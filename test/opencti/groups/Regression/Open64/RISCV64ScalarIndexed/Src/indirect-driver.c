/* The same freestanding caller verifies GCC and Open64 objects. */
#include "array-entry.c"

#ifdef UPSTREAM
extern void f__Float16(_Float16 *, _Float16 **);

/* Reverse the row order and leave a gap between consecutive pointees.
   Check the complete source and both destination guards after the call. */
int main(void)
{
    _Float16 input[256], output[130], *rows[128];
    for (int i = 0; i < 256; ++i)
        input[i] = (i & 1) ? -99 : i / 2;
    for (int i = 0; i < 128; ++i) {
        rows[i] = input + 2 * (127 - i);
        output[i + 1] = 2 * i;
    }
    output[0] = output[129] = -77;
    f__Float16(output + 1, rows);
    for (int i = 0; i < 128; ++i) {
        if (output[i + 1] != 127 + i)
            return 1;
        if (input[2 * i] != i || input[2 * i + 1] != -99)
            return 2;
    }
    return output[0] != -77 || output[129] != -77;
}
#else
extern int update(_Float16 **, _Float16 *, unsigned, unsigned);

/* Use exact expected values for copy, add, subtract, multiply and divide.
   Check the source, the unselected row, the neighbors and the two indices. */
int main(void)
{
    static const _Float16 expected[2][5] = {
        {2, 8, 4, 12, 3}, {0.5, -1, -2, -0.75, -3}
    };
    for (int test = 0; test < 2; ++test) {
        _Float16 data[5] = {71, 72, 73, 74, 75};
        _Float16 flat[3] = {81, 82, 83};
        _Float16 guard[3] = {91, 92, 93};
        _Float16 *rows[3] = {guard, data + 1, guard};
#if defined(READ_STAR) || defined(WRITE_STAR)
        const int cell = 1;
#else
        const int cell = 2;
#endif
#if defined(READ_STAR) || defined(READ_INDEX) || defined(READ_OFFSET) || defined(READ_ALIAS)
        _Float16 *dst = flat + 1, *src = data + cell;
#else
        _Float16 *dst = data + cell, *src = flat + 1;
#endif
        *dst = test ? -1.5 : 6;
        *src = test ? 0.5 : 2;
        int indices = update(rows, flat, 1, 1);
#ifdef WRITE_ONCE
        if (indices != 22)
#else
        if (indices != 11)
#endif
            return 1;
        if (*dst != expected[test][OP] || *src != (test ? 0.5f : 2.0f))
            return 2;
        for (int i = 0; i < 5; ++i)
            if (i != cell && data[i] != 71 + i)
                return 3;
        for (int i = 0; i < 3; ++i)
            if (guard[i] != 91 + i || (i != 1 && flat[i] != 81 + i))
                return 4;
    }
    return 0;
}
#endif

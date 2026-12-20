/* Both arithmetic arms own a volatile read and an index increment.
   The caller makes the unselected pointer inaccessible. */
void choose_arithmetic(_Float16 *out, int flag, volatile _Float16 *left,
                       volatile _Float16 *right, _Float16 *y, int *indices)
{
    *out = flag ? left[indices[0]++] + *y : right[indices[1]++] / *y;
}

/* Store the product for a nonzero predicate and the difference otherwise.
   Each instantiation uses the same conditional with typed loads and store. */
#define DEFINE_CHOICE(type, name)                                     \
    void name(type *out, type *flag, type *x, type *y)                 \
    {                                                                 \
        *out = *flag ? *x * *y : *x - *y;                             \
    }

DEFINE_CHOICE(int, choose_int)
DEFINE_CHOICE(float, choose_float)
DEFINE_CHOICE(double, choose_double)
DEFINE_CHOICE(_Float16, choose_half)

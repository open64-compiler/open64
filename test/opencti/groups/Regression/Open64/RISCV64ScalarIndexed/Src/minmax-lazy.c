/* Only the selected arm may read a volatile element or advance its index.
   The caller passes a null pointer for the other arm. */
void choose_extreme(_Float16 *out, int take_min, volatile _Float16 *x,
                    volatile _Float16 *y, int *i, int *j, _Float16 limit)
{
    *out = take_min ? __builtin_fminf16(x[(*i)++], limit)
                    : __builtin_fmaxf16(y[(*j)++], limit);
}

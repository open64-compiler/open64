/* The two arms refer to independent objects. Only the selected pointer
   may be dereferenced, even with volatile reads and index side effects. */
void choose(_Float16 *out, _Float16 *x, _Float16 *y,
            volatile _Float16 *a, volatile _Float16 *b, int *indices)
{
    *out = *x < *y ? a[indices[0]++] : b[indices[1]++];
}

/* A scalar argument can be selected by either arm, independently of
   the operands of the comparison. */
void choose_value(_Float16 *out, _Float16 *x, _Float16 *y, _Float16 value)
{
    out[0] = *x == *y ? value : *x;
    out[1] = *x != *y ? *y : value;
}

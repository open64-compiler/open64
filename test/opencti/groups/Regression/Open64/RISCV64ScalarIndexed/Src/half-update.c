/* Keep object accesses observable for the four scalar half updates. */
void inc(volatile _Float16 *x, const _Float16 *y) { x[0] += y[0]; }
void dec(volatile _Float16 *x, const _Float16 *y) { x[0] -= y[0]; }
void mul(volatile _Float16 *x, const _Float16 *y) { x[0] *= y[0]; }
void divide(volatile _Float16 *x, const _Float16 *y) { x[0] /= y[0]; }

/* The read and write must use the same original destination address. */
int indexed(_Float16 *x, const _Float16 *y)
{
    int i = 0;
    x[i++] += y[0];
    return i;
}

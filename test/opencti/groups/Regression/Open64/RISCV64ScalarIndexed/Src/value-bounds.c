/* Check numeric truth independently of the binary16 payload. A false
   predicate must not access the input pointer. */
int truth(_Float16 predicate, const _Float16 *input)
{
    if (predicate)
        return *input != 0;
    return 0;
}

/* Round at the store, after multiplying in double. The index and the
   volatile element must each be evaluated exactly once. */
void update(volatile _Float16 *values, int *index, double factor)
{
    values[(*index)++] *= factor;
}

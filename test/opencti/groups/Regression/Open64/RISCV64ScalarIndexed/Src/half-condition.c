/* A consumed update needs floating truth semantics, including -0. */
int condition(_Float16 *x, const _Float16 *y)
{
    if (x[0] *= y[0])
        return 1;
    return 0;
}

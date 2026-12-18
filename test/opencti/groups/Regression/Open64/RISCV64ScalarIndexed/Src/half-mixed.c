/* Sema chooses float arithmetic here. The right operand is not a half. */
void mixed(_Float16 *x, float y)
{
    x[0] += y;
}

/* No binary128 arithmetic may pass the mixed update check. */
void extended(_Float16 *out, long double input)
{
    *out *= input;
}

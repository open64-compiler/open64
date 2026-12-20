/* Round the XLEN input at the named half argument boundary. */
static void add(_Float16 *out, _Float16 value)
{
    *out = *out + value;
}

void wide(_Float16 *out, long value)
{
    add(out, value);
}

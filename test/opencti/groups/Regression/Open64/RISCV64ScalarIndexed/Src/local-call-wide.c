/* The visible definition is valid, but the caller must diagnose an
   integer beyond the supported width before constructing the call. */
static void add(_Float16 *out, _Float16 value)
{
    *out = *out + value;
}

void wide(_Float16 *out, long value)
{
    add(out, value);
}

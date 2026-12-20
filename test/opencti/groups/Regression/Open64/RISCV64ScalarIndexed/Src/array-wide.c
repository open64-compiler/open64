/* The store rounds the signed XLEN input to binary16. */
void store_wide(_Float16 *out, long value)
{
    *out = (_Float16)value;
}

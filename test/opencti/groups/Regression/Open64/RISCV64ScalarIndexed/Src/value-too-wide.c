/* Keep conversions outside the single-register path out of WHIRL. */
void too_wide(_Float16 *out, __int128 input)
{
    *out = (_Float16)input;
}

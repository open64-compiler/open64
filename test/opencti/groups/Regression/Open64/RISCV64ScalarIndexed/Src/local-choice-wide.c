/* A cast within an initializer must obey the integer width check even
   when another arm of the conditional needs no conversion. */
void wide(_Float16 *out, int flag, _Float16 *input, long value)
{
    _Float16 selected = flag ? *input : (_Float16)value;
    *out = selected;
}

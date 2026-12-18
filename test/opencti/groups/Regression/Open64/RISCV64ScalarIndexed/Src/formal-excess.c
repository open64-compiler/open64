/* The ninth incoming half requires fallback beyond the FP argument bank. */
void excess(_Float16 *dest, _Float16 a, _Float16 b, _Float16 c, _Float16 d,
            _Float16 e, _Float16 f, _Float16 g, _Float16 h, _Float16 i)
{
    dest[0] = dest[0] + i;
}

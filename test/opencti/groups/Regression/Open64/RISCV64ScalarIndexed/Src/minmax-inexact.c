/* 2049 must round before selection. Reject an unqualified conversion
   instead of silently comparing the unrounded F4 value. */
void inexact(_Float16 *out, _Float16 *x)
{
    *out = __builtin_fminf16(*x, 2049);
}

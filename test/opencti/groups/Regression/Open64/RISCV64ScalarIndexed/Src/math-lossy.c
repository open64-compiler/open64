/* The implicit double-to-half argument conversion must round 2049. */
void copy_lossy(_Float16 *out, _Float16 *sign)
{
    *out = __builtin_copysignf16(2049.0, *sign);
}

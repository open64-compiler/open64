/* Discarding the result must not erase a narrowing argument conversion. */
void discard_lossy(void)
{
    (void)__builtin_copysignf16(2049.0, 1.0);
}

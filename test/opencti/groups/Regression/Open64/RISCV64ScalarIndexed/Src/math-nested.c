/* The inner __fp16 result is a call, not an implicit argument cast. */
void discard_nested(void)
{
    (void)__builtin_sqrtf16(__builtin_fabsf16(1.0));
}

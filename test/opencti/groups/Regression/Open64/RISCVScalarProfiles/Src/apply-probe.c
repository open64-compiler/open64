/* Read GCC's RV32 result capsule while the applying activation is live. */
void apply_probe(void *function, void *args, unsigned long bytes,
                 unsigned long *integer, double *real)
{
    unsigned char *result = __builtin_apply(function, args, bytes);
    *integer = *(unsigned long *)result;
#ifdef HARD_FLOAT
    *real = *(double *)(result + 8);
#endif
}

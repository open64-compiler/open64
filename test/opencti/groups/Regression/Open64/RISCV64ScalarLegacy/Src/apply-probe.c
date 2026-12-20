/* Consume the result inside its owning invocation, before its stack
   lifetime ends. The caller supplies a GCC-generated argument record. */
void apply_probe(void *function, void *args, unsigned long bytes,
                 unsigned long *output)
{
    unsigned long *result = __builtin_apply(function, args, bytes);
    output[0] = result[0];
    output[1] = result[1];
#ifdef HARD_FLOAT
    output[2] = result[2];
    output[3] = result[3];
#endif
}

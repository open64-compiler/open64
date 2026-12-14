/* Model the volatile reads in float16-basic.c with a callback between two reads. */
volatile _Float16 half_global = 2.5f16;
extern void observe_volatile_global(_Float16 value);

_Float16 half_read_global(void)
{
    (void)half_global;
    observe_volatile_global(-half_global);
    return half_global;
}

_Float16 half_add_global(void)
{
    return half_global + half_global;
}

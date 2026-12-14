/* A separately compiled, prototyped caller checks the same ABI entry points. */
extern volatile _Float16 half_kr_input;
extern _Float16 half_kr_add(_Float16 value);
extern _Float16 half_kr_multiply(_Float16 value);
extern _Float16 half_kr_call(void);

int check_half_expressions(void)
{
    if (half_kr_call() != 10.5f16)
        return 1;
    half_kr_input = -1.5f16;
    if (half_kr_call() != -1.5f16)
        return 2;
    if (half_kr_add(-2.5f16) != -1.5f16 ||
        half_kr_multiply(-1.5f16) != -4.5f16)
        return 3;
    half_kr_input = 2048.0f16;
    if (half_kr_call() != 6144.0f16)
        return 4;
    return 0;
}

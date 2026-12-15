extern _Float16 add_variadic_half(_Float16 named, ...);
extern _Float16 last_variadic_half(_Float16 named, ...);
extern _Float16 stack_variadic_half(unsigned long, unsigned long, unsigned long,
                                  unsigned long, unsigned long, unsigned long,
                                  unsigned long, unsigned long, ...);
volatile _Float16 variadic_negative_zero = -0.0f16;

/* Use an exact arithmetic result to check the named and variadic arguments. */
_Float16 call_add_variadic_half(void)
{
    return add_variadic_half(1.0f16, 2.5f16);
}

/* Test the full slot stride with mixed widths and the exact sign of zero. */
_Float16 call_last_variadic_half(void)
{
    return last_variadic_half(1.0f16, 2.5f16, 1UL, 2UL, 3UL, 4UL, 5UL,
                             6UL, 7UL, variadic_negative_zero);
}

/* Reach the stack when named integer formals exhaust all eight registers. */
_Float16 call_stack_variadic_half(void)
{
    return stack_variadic_half(1UL, 2UL, 3UL, 4UL, 5UL, 6UL, 7UL, 8UL,
                              0x1p-24f16);
}

extern int store_variadic_half(int code, ...);

/* A signed half literal is transported with its sign bit intact. */
int call_store_variadic_half(void)
{
    return store_variadic_half(17, 1.5, -0.0f16);
}

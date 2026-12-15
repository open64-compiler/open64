/* This definition supplies the ABI even though the calls have no prototype. */
_Float16 kr_half_add(value)
    _Float16 value;
{
    return value + 1;
}

/* A prior prototype supplies the same ABI for this old-style definition. */
_Float16 kr_half_multiply(_Float16);
_Float16 kr_half_multiply(value)
    _Float16 value;
{
    return value * 3;
}

/* Use the equivalent arithmetic form in a regular prototyped function. */
_Float16 half_divide_three(_Float16 value)
{
    return value / 3;
}

volatile _Float16 kr_half_input = 2.5f16;
volatile _Float16 kr_half_result;

/* Read a halfword from volatile storage and forward a known K&R result. */
_Float16 kr_half_return(void)
{
    return kr_half_add(kr_half_input);
}

/* Store only the binary16 payload returned by the callee. */
void kr_half_store(void)
{
    kr_half_result = kr_half_add(kr_half_input);
}

/* The external caller sees prototypes so it can link against either compiler. */
extern _Float16 kr_half_add(_Float16);
extern _Float16 kr_half_multiply(_Float16);
extern _Float16 half_divide_three(_Float16);

_Float16 call_kr_half_add(_Float16 value)
{
    return kr_half_add(value);
}

_Float16 call_kr_half_multiply(_Float16 value)
{
    return kr_half_multiply(value);
}

_Float16 call_half_divide_three(_Float16 value)
{
    return half_divide_three(value);
}

#ifdef UNKNOWN_KR_CALLEE
/* A bare declaration supplies no ABI contract for its parameters. */
extern _Float16 kr_unsafe();
#else
/* The caller below passes double under C default argument promotions. */
_Float16 kr_unsafe(value)
    _Float16 value;
{
    return value;
}
#endif

_Float16 call_kr_unsafe(void)
{
    return kr_unsafe(2.5);
}

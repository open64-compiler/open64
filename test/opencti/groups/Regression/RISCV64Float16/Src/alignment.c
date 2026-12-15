typedef _Float16 aligned_half __attribute__((aligned(8)));

_Static_assert(_Alignof(_Float16) == 2, "RV64 binary16 alignment");
_Static_assert(_Alignof(aligned_half) == 8, "explicit binary16 alignment");

int natural_half_alignment(void)
{
    return _Alignof(_Float16);
}

int required_half_alignment(void)
{
    return _Alignof(aligned_half);
}

int half_size(void)
{
    return sizeof(_Float16);
}

/* Scalar binary16 storage, conversions and value operations shared by both ABI tests. */
union half_storage {
    unsigned short bits;
    _Float16 value;
};

_Float16 half_negate(_Float16 value)
{
    return -value;
}

_Float16 half_abs(_Float16 value)
{
    return __builtin_fabsf16(value);
}

_Float16 half_copy_sign(_Float16 magnitude, _Float16 sign)
{
    return __builtin_copysignf16(magnitude, sign);
}

_Float16 half_union(unsigned int bits)
{
    union half_storage slot;
    slot.bits = bits;
    return slot.value;
}

_Float16 half_select(unsigned int flag, _Float16 left, _Float16 right)
{
    return flag ? left : right;
}

_Float16 half_from_unsigned(unsigned int value)
{
    return (_Float16)value;
}

_Float16 half_from_double(double value)
{
    return (_Float16)value;
}

_Float16 half_from_negated_float(float value)
{
    return (_Float16)-value;
}

_Float16 half_from_negated_double(double value)
{
    return (_Float16)-value;
}

int half_to_int(_Float16 value)
{
    return (int)value;
}

float half_to_float(_Float16 value)
{
    return (float)value;
}

double half_to_double(_Float16 value)
{
    return (double)half_to_float(value);
}

int half_compare(_Float16 left, _Float16 right)
{
    int result = 0;
    if (left != right)
        result = 1;
    return result;
}

_Float16 half_update(_Float16 *values, unsigned int *index, _Float16 increment)
{
    return values[(*index)++] += increment;
}

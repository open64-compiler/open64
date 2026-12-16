union HalfBits { unsigned short bits; _Float16 half; };
struct Field { unsigned int tag; _Float16 half; };

_Float16 half_from_bits(unsigned short input)
{
    union HalfBits value;
    value.bits = input;
    return value.half;
}

_Float16 return_half_field(const struct Field *input)
{
    return input->half;
}

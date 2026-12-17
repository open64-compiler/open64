// Freestanding RV32I address scaling across shared CG and ILP32 calls.
// See doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

struct Pair { unsigned first, second; };

template <class T, class Index>
static T *advance(T *base, Index index)
{
    return base + index;
}

extern "C" unsigned char *scale_byte(unsigned char *p, unsigned index)
{
    return advance(p, index);
}

extern "C" unsigned short *scale_half(unsigned short *p, unsigned index)
{
    return advance(p, index);
}

extern "C" unsigned *scale_word(unsigned *p, int index)
{
    return advance(p, index);
}

extern "C" Pair *scale_pair(Pair *p, unsigned index)
{
    return advance(p, index);
}

extern "C" unsigned *scale_back(unsigned *p, int index)
{
    return p - index;
}

extern "C" unsigned load_word(const unsigned *p, int index)
{
    return p[index];
}

extern "C" void store_word(unsigned *p, int index, unsigned value)
{
    p[index] = value;
}

extern "C" unsigned local_word(unsigned index)
{
    unsigned values[4];
    values[0] = 11;
    values[1] = 22;
    values[2] = 33;
    values[3] = 44;
    return values[index];
}

extern "C" {
unsigned scale_global_values[4];
}

extern "C" unsigned global_word(unsigned index, unsigned value)
{
    scale_global_values[index] = value;
    return scale_global_values[index];
}

extern "C" unsigned *scale_index_once(unsigned *base, int *index)
{
    return base + (*index)++;
}

extern "C" unsigned scale_left_literal(unsigned value)
{
    return 4u * value;
}

extern "C" unsigned scale_top_bit(unsigned value)
{
    return value * 0x80000000u;
}

extern _Float16 half_volatile_local(_Float16 first, _Float16 second);

static unsigned short observed[2];
static unsigned count;

static unsigned short half_bits(_Float16 value)
{
    unsigned short bits;
    __builtin_memcpy(&bits, &value, sizeof bits);
    return bits;
}

static _Float16 half_value(unsigned short bits)
{
    _Float16 value;
    __builtin_memcpy(&value, &bits, sizeof value);
    return value;
}

void observe_half(_Float16 value)
{
    if (count < 2)
        observed[count] = half_bits(value);
    ++count;
}

static int check_payloads(unsigned short first, unsigned short second)
{
    count = 0;
    _Float16 result = half_volatile_local(half_value(first), half_value(second));
    return count == 2 && observed[0] == first && observed[1] == second &&
           half_bits(result) == second;
}

int check(void)
{
    if (!check_payloads(0x8000, 0x0001))
        return 1;
    if (!check_payloads(0x3c00, 0x7e35))
        return 2;
    return 0;
}

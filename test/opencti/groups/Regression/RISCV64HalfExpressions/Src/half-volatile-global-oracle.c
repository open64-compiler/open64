/* Check exact payloads and a volatile update performed by a separate caller. */
#include <stdint.h>

extern volatile _Float16 half_global;
extern _Float16 half_read_global(void);
extern _Float16 half_add_global(void);

static uint16_t observed;
static _Float16 next;

static _Float16 half(uint16_t bits)
{
    union { uint16_t bits; _Float16 value; } object = { .bits = bits };
    return object.value;
}

static uint16_t payload(_Float16 value)
{
    union { uint16_t bits; _Float16 value; } object = { .value = value };
    return object.bits;
}

void observe_volatile_global(_Float16 value)
{
    observed = payload(value);
    half_global = next;
}

int check_half_expressions(void)
{
    if (payload(half_add_global()) != 0x4500)
        return 1;

    next = half(0x8000);
    if (payload(half_read_global()) != 0x8000 || observed != 0xc100)
        return 2;

    next = half(1);
    if (payload(half_read_global()) != 1 || observed != 0)
        return 3;

    next = half(0x7e35);
    if (payload(half_read_global()) != 0x7e35 || observed != 0x8001)
        return 4;
    return 0;
}

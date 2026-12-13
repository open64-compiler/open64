struct half_record {
    unsigned short head;
    _Float16 value;
    unsigned short tail;
};
typedef _Complex _Float16 half_pair;
typedef union { _Float16 value; unsigned short bits; } half_bits;
typedef union { half_pair value; unsigned short bits[2]; } half_pair_bits;

extern _Float16 half_record_local(_Float16);
extern void half_record_copy(struct half_record *, const struct half_record *);
extern half_pair half_pair_load(const half_pair *);
extern void half_pair_store(half_pair *, half_pair);
extern void half_pair_copy(half_pair *, const half_pair *);
extern half_pair half_pair_read_global(void);
extern void half_pair_write_global(half_pair);
extern _Float16 half_scalar_read_global(void);
extern void half_scalar_write_global(_Float16);

/* Check exact halfword access widths and contents through both ABI directions. */
int check(void)
{
    const half_bits payload = {.bits = 0x7e49};
    const half_bits local = {.value = half_record_local(payload.value)};
    if (local.bits != payload.bits)
        return 1;
    struct half_record from = {0x1111, payload.value, 0x2222};
    struct half_record to = {0x3333, 0.0F16, 0x4444};
    half_record_copy(&to, &from);
    const half_bits member = {.value = to.value};
    if (to.head != 0x3333 || to.tail != 0x4444 || member.bits != payload.bits)
        return 2;
    const half_pair_bits input = {.bits = {0x8000, 0x7e35}};
    struct { unsigned short head; half_pair_bits pair; unsigned short tail; } buffer =
        {0x1234, {.bits = {0, 0}}, 0xabcd};
    half_pair_bits loaded = {.value = half_pair_load(&input.value)};
    if (loaded.bits[0] != input.bits[0] || loaded.bits[1] != input.bits[1])
        return 3;
    half_pair_store(&buffer.pair.value, loaded.value);
    if (buffer.pair.bits[0] != input.bits[0] || buffer.pair.bits[1] != input.bits[1])
        return 4;
    half_pair_copy(&buffer.pair.value, &buffer.pair.value);
    if (buffer.head != 0x1234 || buffer.tail != 0xabcd ||
        buffer.pair.bits[0] != input.bits[0] || buffer.pair.bits[1] != input.bits[1])
        return 5;
    half_pair_write_global(input.value);
    loaded.value = half_pair_read_global();
    if (loaded.bits[0] != input.bits[0] || loaded.bits[1] != input.bits[1])
        return 6;
    half_scalar_write_global(payload.value);
    const half_bits scalar_global = {.value = half_scalar_read_global()};
    return scalar_global.bits == payload.bits ? 0 : 7;
}

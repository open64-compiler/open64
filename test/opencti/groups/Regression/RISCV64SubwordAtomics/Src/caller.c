unsigned char load_byte(const unsigned char *);
short load_half(_Atomic short *);
int load_half_to_int(const unsigned short *);
void store_byte(unsigned char *, unsigned char);
void store_half(_Atomic short *, short);
void load_into_byte(unsigned char *, unsigned char *);
void store_from_half(short *, short *);
int check_abi_extension(const unsigned char *, _Atomic short *);

int check_narrow_atomics(void)
{
    unsigned char bytes[] = {0x12, 0xe9, 0xcd, 0x76};
    unsigned short unsigned_halves[] = {0xabcd, 0xe191, 0x5678};
    short signed_halves[] = {15023, -29384, -26213};
    struct {
        unsigned short before;
        _Atomic short cell;
        unsigned short after;
    } atomic_half;
    atomic_half.before = 0x9e88;
    atomic_half.after = 0x7788;
    __c11_atomic_init(&atomic_half.cell, -32765);

    if (load_byte(&bytes[1]) != 0xe9 || load_half(&atomic_half.cell) != -32765 ||
        load_half_to_int(&unsigned_halves[1]) != 0xe191 ||
        check_abi_extension(&bytes[1], &atomic_half.cell) != 0)
        return 1;
    store_byte(&bytes[1], 0xb2);
    if (bytes[0] != 0x12 || bytes[1] != 0xb2 || bytes[2] != 0xcd || bytes[3] != 0x76)
        return 2;
    load_into_byte(&bytes[1], &bytes[2]);
    if (bytes[0] != 0x12 || bytes[2] != 0xb2 || bytes[3] != 0x76)
        return 3;
    store_half(&atomic_half.cell, -29853);
    if (atomic_half.before != 0x9e88 || atomic_half.after != 0x7788 ||
        __c11_atomic_load(&atomic_half.cell, __ATOMIC_RELAXED) != -29853)
        return 4;
    short input = -30317;
    store_from_half(&signed_halves[1], &input);
    if (signed_halves[0] != 15023 || signed_halves[1] != -30317 || signed_halves[2] != -26213)
        return 5;
    return 0;
}

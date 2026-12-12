void exchange_byte(unsigned char *, unsigned char *, unsigned char *);
void exchange_half(short *, short *, short *);
void exchange_word(unsigned *, unsigned *, unsigned *);
void exchange_xlen(unsigned long *, unsigned long *, unsigned long *);

int check_exchange(void)
{
    _Alignas(4) unsigned char bytes[4] = {21, 22, 23, 241};
    struct {
        unsigned char before, value, after;
    } desired = {91, 201, 67}, old = {24, 219, 81};
    exchange_byte(&bytes[3], &desired.value, &old.value);
    if (bytes[0] != 21 || bytes[1] != 22 || bytes[2] != 23 || bytes[3] != 201 ||
        old.before != 24 || old.value != 241 || old.after != 81 || desired.value != 201)
        return 1;
    exchange_byte(&bytes[2], &desired.value, &desired.value);
    if (bytes[2] != 201 || bytes[3] != 201 ||
        desired.before != 91 || desired.value != 23 || desired.after != 67)
        return 2;

    _Alignas(4) short halves[2] = {-23101, 11911};
    short desired_half = -31001;
    short old_half = 17;
    exchange_half(&halves[0], &desired_half, &old_half);
    if (halves[0] != -31001 || halves[1] != 11911 || old_half != -23101 || desired_half != -31001)
        return 3;

    unsigned word = 0xf0123456U, cursor = 0x87654321U;
    exchange_word(&word, &cursor, &cursor);
    if (word != 0x87654321U || cursor != 0xf0123456U)
        return 4;

    unsigned long wide = 0xFEDCBA9876543210UL;
    unsigned long desired_wide = 0x8123456789ABCDEFUL;
    unsigned long old_wide = 0;
    exchange_xlen(&wide, &desired_wide, &old_wide);
    if (wide != 0x8123456789ABCDEFUL || desired_wide != 0x8123456789ABCDEFUL ||
        old_wide != 0xFEDCBA9876543210UL)
        return 5;
    return 0;
}

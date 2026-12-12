_Bool cas_word(_Atomic unsigned *, unsigned *, unsigned);
_Bool cas_xlen(unsigned long *, unsigned long *, unsigned long);
void cas_discard(unsigned *, unsigned *, unsigned);
_Bool cas_indirect(int *, int *, int *);
int cas_formals(int, int, int);

int check_cas(void)
{
    struct {
        unsigned before, expected, after;
    } word = {0x12345678U, 0xf1234567U, 0x87654321U};
    _Atomic unsigned target = word.expected;
    if (!cas_word(&target, &word.expected, 0x81234567U) ||
        target != 0x81234567U || word.expected != 0xf1234567U)
        return 1;
    if (cas_word(&target, &word.expected, 0x55555555U) ||
        target != 0x81234567U || word.expected != 0x81234567U)
        return 2;
    if (!cas_word(&target, &word.expected, 0x55555555U) ||
        target != 0x55555555U || word.before != 0x12345678U || word.after != 0x87654321U)
        return 3;

    unsigned long wide = 0xFEDCBA0987654321UL;
    unsigned long expected = 0xA000000000000000UL;
    if (cas_xlen(&wide, &expected, 15) || wide != 0xFEDCBA0987654321UL ||
        expected != 0xFEDCBA0987654321UL)
        return 4;
    if (!cas_xlen(&wide, &expected, 15) || wide != 15 ||
        expected != 0xFEDCBA0987654321UL)
        return 5;

    unsigned discarded = 0xf0003210U;
    word.expected = 0;
    cas_discard(&discarded, &word.expected, 13);
    if (discarded != 0xf0003210U || word.expected != 0xf0003210U)
        return 6;
    cas_discard(&discarded, &word.expected, 13);
    if (discarded != 13 || word.expected != 0xf0003210U ||
        word.before != 0x12345678U || word.after != 0x87654321U)
        return 7;
    int signed_target = -2139062144;
    int signed_expected = 0;
    int signed_desired = -17;
    if (cas_indirect(&signed_target, &signed_expected, &signed_desired) ||
        signed_target != -2139062144 || signed_expected != -2139062144)
        return 8;
    if (!cas_indirect(&signed_target, &signed_expected, &signed_desired) ||
        signed_target != -17 || signed_expected != -2139062144 || signed_desired != -17)
        return 9;
    if (cas_formals(7, 7, 3) != (7 ^ 3) || cas_formals(7, 11, 3) != 0)
        return 10;
    return 0;
}

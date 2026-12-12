_Bool cas_byte(_Atomic signed char *, signed char *, signed char);
_Bool cas_half(unsigned short *, unsigned short *, unsigned short);
void cas_byte_discard(unsigned char *, unsigned char *, unsigned char);
_Bool cas_half_indirect(short *, short *, short *);

int check_cas(void)
{
    _Alignas(4) _Atomic signed char bytes[4] = {11, -120, 23, -117};
    signed char expected[3] = {-43, 0, 108};
    if (cas_byte(&bytes[1], &expected[1], -23) || bytes[1] != -120 || expected[1] != -120)
        return 1;
    if (!cas_byte(&bytes[1], &expected[1], -23) || bytes[1] != -23 || expected[1] != -120)
        return 2;
    if (bytes[0] != 11 || bytes[2] != 23 || bytes[3] != -117 ||
        expected[0] != -43 || expected[2] != 108)
        return 3;
    expected[1] = -117;
    if (!cas_byte(&bytes[3], &expected[1], -13) || bytes[3] != -13 || expected[1] != -117)
        return 4;
    if (bytes[0] != 11 || bytes[1] != -23 || bytes[2] != 23)
        return 5;

    _Alignas(4) unsigned short halves[2] = {0x7a7a, 0xfabc};
    unsigned short expected_half = 23;
    if (cas_half(&halves[1], &expected_half, 0xbabe) ||
        halves[0] != 0x7a7a || halves[1] != 0xfabc || expected_half != 0xfabc)
        return 6;
    if (!cas_half(&halves[1], &expected_half, 0xbabe) ||
        halves[0] != 0x7a7a || halves[1] != 0xbabe || expected_half != 0xfabc)
        return 7;

    _Alignas(4) unsigned char discarded[4] = {254, 1, 19, 101};
    unsigned char expected_byte = 0;
    cas_byte_discard(&discarded[0], &expected_byte, 17);
    if (discarded[0] != 254 || expected_byte != 254)
        return 8;
    cas_byte_discard(&discarded[0], &expected_byte, 17);
    if (discarded[0] != 17 || expected_byte != 254 ||
        discarded[1] != 1 || discarded[2] != 19 || discarded[3] != 101)
        return 9;
    expected_byte = 19;
    cas_byte_discard(&discarded[2], &expected_byte, 21);
    if (discarded[0] != 17 || discarded[1] != 1 || discarded[2] != 21 || discarded[3] != 101)
        return 10;

    _Alignas(4) short indirect[2] = {-31744, 1701};
    short indirect_expected = 0;
    short desired = -263;
    if (cas_half_indirect(&indirect[0], &indirect_expected, &desired) ||
        indirect[0] != -31744 || indirect[1] != 1701 || indirect_expected != -31744)
        return 12;
    if (!cas_half_indirect(&indirect[0], &indirect_expected, &desired) ||
        indirect[0] != -263 || indirect[1] != 1701 || indirect_expected != -31744 || desired != -263)
        return 13;
    return 0;
}

unsigned char byte_fetch_add(unsigned char *, unsigned char);
unsigned char byte_fetch_sub(unsigned char *, unsigned char);
unsigned char byte_and_fetch(unsigned char *, unsigned char);
unsigned char byte_exchange(unsigned char *, unsigned char);
short half_add_fetch(short *, short);
unsigned short half_fetch_or(unsigned short *, unsigned short);
unsigned short half_xor_fetch(unsigned short *, unsigned short);
void half_discard_nand(unsigned short *, unsigned short);
unsigned short half_nand_fetch(unsigned short *, unsigned short);

int check_masked(void)
{
    _Alignas(4) unsigned char bytes[4] = {250, 3, 235, 231};
    if (byte_fetch_add(&bytes[0], 10) != 250 || bytes[0] != 4 || bytes[1] != 3)
        return 1;
    if (byte_fetch_sub(&bytes[1], 4) != 3 || bytes[0] != 4 || bytes[1] != 255 || bytes[2] != 235)
        return 2;
    if (byte_and_fetch(&bytes[2], 0xf0) != 224 || bytes[1] != 255 || bytes[2] != 224 || bytes[3] != 231)
        return 3;
    if (byte_exchange(&bytes[3], 77) != 231 || bytes[2] != 224 || bytes[3] != 77)
        return 4;

    _Alignas(4) short signed_halves[2] = {4711, 32767};
    if (half_add_fetch(&signed_halves[1], 1) != -32768 ||
        signed_halves[0] != 4711 || signed_halves[1] != -32768)
        return 5;

    _Alignas(4) unsigned short halves[2] = {0x1234, 0xCDEF};
    if (half_fetch_or(&halves[0], 0x8000) != 0x1234 || halves[0] != 0x9234 || halves[1] != 0xCDEF)
        return 6;
    if (half_xor_fetch(&halves[1], 0xFFFF) != 0x3210 || halves[0] != 0x9234 || halves[1] != 0x3210)
        return 7;
    half_discard_nand(&halves[0], 0xF00F);
    if (halves[0] != 0x6FFB || halves[1] != 0x3210)
        return 8;
    if (half_nand_fetch(&halves[1], 0xF0F0) != 0xCFEF || halves[0] != 0x6FFB || halves[1] != 0xCFEF)
        return 9;
    return 0;
}

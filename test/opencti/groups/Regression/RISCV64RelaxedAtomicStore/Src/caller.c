/* Freestanding Clang caller with guard words around the tested writes. */
void foo(int, int);
void store_word(unsigned int *, unsigned int);
void store_word_at_offset(unsigned int *, unsigned int);
void store_xlen(unsigned long, volatile unsigned long *);
void forward_updated_word(int, int *, int);
void forward_updated_xlen(unsigned long *, unsigned long, unsigned long,
                          unsigned long *);
void store_order(int *, int *);

int check_stores(void)
{
    unsigned int word[] = {0x12345678U, 0, 0xaabbccddU};
    unsigned long xlen[] = {0xfedcba9876543210UL, 0, 0, 0xffee88773645abcdUL};
    int output = 0;

    foo(-7, 0x12345678);
    store_word(&word[1], 0xf0e1d2c3U);
    if (word[0] != 0x12345678U || word[1] != 0xf0e1d2c3U ||
        word[2] != 0xaabbccddU)
        return 1;

    store_xlen(0x8172635445362718UL, &xlen[1]);
    if (xlen[0] != 0xfedcba9876543210UL || xlen[1] != 0x8172635445362718UL ||
        xlen[2] != 0)
        return 2;

    forward_updated_word(53, &output, -87001);
    if (output != -87001)
        return 3;

    forward_updated_xlen(&xlen[1], 0xabcd000001234567UL, 0xfedc7654b3210010UL,
                         &xlen[2]);
    if (xlen[0] != 0xfedcba9876543210UL || xlen[1] != 0xabcd000001234567UL ||
        xlen[2] != 0xfedc7654b3210010UL || xlen[3] != 0xffee88773645abcdUL)
        return 4;

    store_order(&output, &output);
    if (output != -127)
        return 5;

    store_word_at_offset(word, 0x89abcdefU);
    return word[0] == 0x12345678U && word[1] == 0x89abcdefU &&
           word[2] == 0xaabbccddU ? 0 : 7;
}

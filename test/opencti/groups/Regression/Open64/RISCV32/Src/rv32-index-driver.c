/* Check both GCC and Open64 against independent expected values. */
struct Pair { unsigned first, second; };

extern unsigned char *scale_byte(unsigned char *, unsigned);
extern unsigned short *scale_half(unsigned short *, unsigned);
extern unsigned *scale_word(unsigned *, int);
extern struct Pair *scale_pair(struct Pair *, unsigned);
extern unsigned *scale_back(unsigned *, int);
extern unsigned load_word(const unsigned *, int);
extern void store_word(unsigned *, int, unsigned);
extern unsigned local_word(unsigned);
extern unsigned global_word(unsigned, unsigned);
extern unsigned scale_global_values[4];
extern unsigned *scale_index_once(unsigned *, int *);
extern unsigned scale_left_literal(unsigned);
extern unsigned scale_top_bit(unsigned);

int rv32_test(void)
{
    unsigned char bytes[4];
    unsigned short halves[4];
    struct Pair pairs[3];
    unsigned words[4] = { 17, 37, 0x81234567u, 93 };
    int offset = -2;

    if (scale_byte(bytes, 3) != &bytes[3]) return 1;
    if (scale_half(halves, 3) != &halves[3]) return 2;
    if (scale_word(&words[2], -2) != &words[0]) return 3;
    if (scale_word(words, 2) != &words[2]) return 4;
    if (scale_pair(pairs, 2) != &pairs[2]) return 5;
    if (scale_back(&words[3], 2) != &words[1]) return 6;
    if (load_word(&words[3], -1) != 0x81234567u) return 7;
    store_word(&words[2], -1, 0xfedcba98u);
    if (words[1] != 0xfedcba98u || words[2] != 0x81234567u) return 8;
    if (local_word(2) != 33u) return 9;
    if (global_word(3, 57u) != 57u || scale_global_values[3] != 57u ||
        scale_global_values[2] != 0u) return 10;
    if (scale_index_once(&words[3], &offset) != &words[1] || offset != -1) return 11;
    if (scale_left_literal(0x40000003u) != 12u) return 12;
    if (scale_top_bit(3) != 0x80000000u || scale_top_bit(2) != 0u) return 13;
    return 0;
}

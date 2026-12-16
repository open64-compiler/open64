extern unsigned rv32_add(unsigned, unsigned);
extern long rv32_sum9(long, long, long, long, long, long, long, long, long);
extern unsigned rv32_update(unsigned, signed char);
extern volatile unsigned rv32_total;
extern short rv32_store(unsigned *, short, unsigned);
extern void rv32_clear(unsigned *);

int rv32_test(void)
{
    if (rv32_add(0xffffffffU, 2U) != 1U)
        return 1;
    if (rv32_sum9(1, 2, 3, 4, 5, 6, 7, 8, -9) != 27)
        return 2;
    if (rv32_update(1U, -1) != 0x12348080U || rv32_total != 0x12348080U)
        return 3;
    unsigned out = 7;
    short (*volatile store)(unsigned *, short, unsigned) = rv32_store;
    if (store(&out, -9, 3) != -3 || out != 0xfffffffdU)
        return 4;
    rv32_clear(&out);
    if (out != 0)
        return 5;
    return 0;
}

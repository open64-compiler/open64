#if __riscv_zbb < 1000000
#error Zbb must be enabled in the frontend
#endif

int trailing_word(unsigned value)
{
    return __builtin_ctz(value);
}

int trailing_xlen(unsigned long value)
{
    return __builtin_ctzl(value);
}

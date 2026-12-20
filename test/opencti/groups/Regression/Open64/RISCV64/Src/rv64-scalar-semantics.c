long signed_cast(double x) { return (long)x; }
unsigned int unsigned_cast(float x) { return (unsigned int)x; }
long current_round(double x) { return __builtin_lrint(x); }
long round_up(double x) { return __builtin_lceil(x); }
long round_down(float x) { return __builtin_lfloorf(x); }

int quiet_lt(double a, double b) { return __builtin_isless(a, b); }
int quiet_le(float a, float b) { return __builtin_islessequal(a, b); }
int unordered(double a, double b) { return __builtin_isunordered(a, b); }
unsigned short swap16(unsigned short x) { return __builtin_bswap16(x); }

unsigned long asm_large_immediate(void)
{
    unsigned long value;
    __asm__("li %0, %1\n# %%A0" : "=r"(value) : "i"(0xff00ff00ff001f01UL));
    return value;
}

unsigned long asm_tied(unsigned long value, unsigned long addend)
{
    __asm__("add %0, %0, %1" : "+r"(value) : "r"(addend));
    return value;
}

void asm_clobber_registers(void)
{
    __asm__ volatile("li ra, 0\nli s1, 0" : : : "ra", "s1");
}

float asm_float_add(float value, float addend)
{
    float sum;
    __asm__("fadd.s %0, %1, %2" : "=&f"(sum) : "f"(value), "f"(addend));
    return sum;
}

double asm_double_tied(double value, double addend)
{
    __asm__("fadd.d %0, %0, %1" : "+f"(value) : "f"(addend));
    return value;
}

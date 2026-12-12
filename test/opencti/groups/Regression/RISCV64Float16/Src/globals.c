_Float16 half_one_and_half = 1.5;
_Float16 half_minus_zero = -0.0;
_Float16 half_min_subnormal = 0x1p-24;
_Float16 half_round_even = 1.00048828125;
_Float16 half_explicit_zero = 0.0;
_Float16 half_zero_initialized;
const _Float16 half_read_only = -2.0;
static _Float16 half_local __attribute__((used)) = 2.0;

#ifndef DATA_ONLY
unsigned long globals_control(void)
{
    return 23;
}
#endif

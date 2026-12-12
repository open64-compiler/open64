// Share scalar lane values and QEMU VLEN checks across the RVV test oracles.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#ifndef RVV_ARRAY_REFERENCE_H
#define RVV_ARRAY_REFERENCE_H

#ifndef RVV_LANE_BITS
#define RVV_LANE_BITS 32
#endif

#if RVV_LANE_BITS == 64
typedef unsigned long RVV_LANE;
static const RVV_LANE rvv_guard = 0x987612abfedc4567UL;
#else
typedef unsigned int RVV_LANE;
static const RVV_LANE rvv_guard = 0x987612abU;
#endif

/* Alternate U64 input pairs that carry through bit 31 and wrap through bit 63. */
static RVV_LANE rvv_left_input(unsigned int index)
{
#if RVV_LANE_BITS == 64
    return (index % 2 ? 0x12345678ffffffffUL : 0xfffffffffffffffeUL) - index;
#else
    return 0xfffffffeU - index;
#endif
}

/* Supply the matching right input at the selected lane width. */
static RVV_LANE rvv_right_input(unsigned int index)
{
#if RVV_LANE_BITS == 64
    return (index % 2 ? 0x200000000000000bUL : 0x8000000000000007UL) + 3UL * index;
#else
    return 0x80000007U + 3U * index;
#endif
}

/* Match the two-digit byte count passed by the test runner against vlenb. */
static int rvv_has_expected_vlen(unsigned long argc, const char *expected_vlenb)
{
    unsigned long vlenb;
    __asm__ volatile("csrr %0, 0xc22" : "=r"(vlenb));
    return argc == 2 && expected_vlenb[0] >= '0' && expected_vlenb[0] <= '9' &&
        expected_vlenb[1] >= '0' && expected_vlenb[1] <= '9' && expected_vlenb[2] == '\0' &&
        vlenb == 10UL * (expected_vlenb[0] - '0') + (expected_vlenb[1] - '0');
}

#endif

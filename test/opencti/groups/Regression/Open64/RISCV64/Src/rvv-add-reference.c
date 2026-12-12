#include "rvv-array-reference.h"

#if RVV_LANE_BITS == 64
#define RVV_ADD rvv_add_u64
#else
#define RVV_ADD rvv_add_u32
#endif
extern unsigned long RVV_ADD(RVV_LANE *, const RVV_LANE *, const RVV_LANE *, unsigned long);

enum { capacity = 66 };

/* Compare against scalar unsigned lane addition and check both guard regions. */
static int check_count(unsigned long count, int alias_inputs)
{
    RVV_LANE left[capacity], right[capacity], out[capacity];
    for (unsigned int index = 0; index < capacity; ++index) {
        left[index] = rvv_left_input(index);
        right[index] = rvv_right_input(index);
        out[index] = rvv_guard;
    }
    if (RVV_ADD(out + 1, left + 1, (alias_inputs ? left : right) + 1, count) != count) {
        return 1;
    }
    for (unsigned int index = 0; index < capacity; ++index) {
        const RVV_LANE expected = index > 0 && index <= count
            ? rvv_left_input(index) + (alias_inputs ? rvv_left_input(index) : rvv_right_input(index))
            : rvv_guard;
        if (out[index] != expected || left[index] != rvv_left_input(index) ||
            right[index] != rvv_right_input(index)) {
            return 2;
        }
    }
    return 0;
}

/* Verify hardware VLEN from vlenb, then probe zero-length and uneven tails. */
int rvv_check(unsigned long argc, const char *expected_vlenb)
{
    if (!rvv_has_expected_vlen(argc, expected_vlenb)) {
        return 30;
    }
    if (RVV_ADD(0, 0, 0, 0) != 0) {
        return 31;
    }
    const unsigned long counts[] = { 0, 1, 2, 3, 4, 5, 7, 8, 9, 17, 37, 64 };
    for (unsigned int index = 0; index < sizeof(counts) / sizeof(counts[0]); ++index) {
        if (check_count(counts[index], 0) || check_count(counts[index], 1)) {
            return 40 + index;
        }
    }
    return 0;
}

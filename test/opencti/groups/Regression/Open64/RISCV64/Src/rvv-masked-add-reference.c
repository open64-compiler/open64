#include "rvv-array-reference.h"

#if RVV_LANE_BITS == 64
#define RVV_MASKED_ADD rvv_masked_add_u64
#else
#define RVV_MASKED_ADD rvv_masked_add_u32
#endif
extern unsigned long RVV_MASKED_ADD(RVV_LANE *, const RVV_LANE *, const RVV_LANE *,
                                    const RVV_LANE *, unsigned long);

enum { capacity = 66 };
#define RVV_LANE_HIGH_BIT ((RVV_LANE)1 << (RVV_LANE_BITS - 1))

/* Exercise all-disabled, all-enabled, and mixed masks with high bits set. */
static RVV_LANE mask_value(unsigned int index, unsigned int pattern)
{
    static const RVV_LANE mixed[] = {
        0, 2, RVV_LANE_HIGH_BIT, 0, ~(RVV_LANE)0,
#if RVV_LANE_BITS == 64
        0x100000000UL
#endif
    };
    if (pattern < 2) {
        return pattern;
    }
    return mixed[index % (sizeof(mixed) / sizeof(mixed[0]))];
}

/* Compare scalar lane results and confirm that skipped lanes and inputs survive. */
static int check_count(unsigned long count, unsigned int pattern)
{
    RVV_LANE left[capacity], right[capacity], mask[capacity], out[capacity];
    for (unsigned int index = 0; index < capacity; ++index) {
        left[index] = rvv_left_input(index);
        right[index] = rvv_right_input(index);
        mask[index] = mask_value(index, pattern);
        out[index] = rvv_guard;
    }
    if (RVV_MASKED_ADD(out + 1, left + 1, right + 1, mask + 1, count) != count) {
        return 1;
    }
    for (unsigned int index = 0; index < capacity; ++index) {
        const RVV_LANE original_left = rvv_left_input(index);
        const RVV_LANE original_right = rvv_right_input(index);
        const RVV_LANE original_mask = mask_value(index, pattern);
        const RVV_LANE expected = index > 0 && index <= count && original_mask != 0
            ? original_left + original_right : rvv_guard;
        if (out[index] != expected || left[index] != original_left ||
            right[index] != original_right || mask[index] != original_mask) {
            return 2;
        }
    }
    return 0;
}

/* Invoke the RV64 Linux syscall directly in the freestanding test executable. */
static long linux_syscall(long number, long arg0, long arg1, long arg2,
                          long arg3, long arg4, long arg5)
{
    register long a0 __asm__("a0") = arg0;
    register long a1 __asm__("a1") = arg1;
    register long a2 __asm__("a2") = arg2;
    register long a3 __asm__("a3") = arg3;
    register long a4 __asm__("a4") = arg4;
    register long a5 __asm__("a5") = arg5;
    register long a7 __asm__("a7") = number;
    __asm__ volatile("ecall" : "+r"(a0) : "r"(a1), "r"(a2), "r"(a3),
                     "r"(a4), "r"(a5), "r"(a7) : "memory");
    return a0;
}

/* Put the skipped lane on a guard page, with the preceding lane still active. */
static int check_inaccessible_lane(void)
{
    enum {
        page_size = 4096, prot_none = 0, prot_read_write = 3, map_private_anonymous = 0x22,
        sys_munmap = 215, sys_mmap = 222, sys_mprotect = 226
    };
    const long mapping = linux_syscall(sys_mmap, 0, 2 * page_size, prot_read_write,
                                       map_private_anonymous, -1, 0);
    if (mapping < 0) {
        return 60;
    }
    int status = 0;
    if (linux_syscall(sys_mprotect, mapping + page_size, page_size, prot_none, 0, 0, 0) != 0) {
        status = 61;
    } else {
        RVV_LANE *boundary = (RVV_LANE *)(mapping + page_size) - 1;
        const RVV_LANE mask[] = {RVV_LANE_HIGH_BIT, 0};
        const RVV_LANE input[] = {3, 91};
        RVV_LANE out[] = {rvv_guard, rvv_guard};
        *boundary = ~(RVV_LANE)0;
        if (RVV_MASKED_ADD(out, boundary, boundary, mask, 2) != 2 ||
            out[0] != ~(RVV_LANE)1 || out[1] != rvv_guard) {
            status = 62;
        } else if (RVV_MASKED_ADD(boundary, input, input, mask, 2) != 2 || *boundary != 6) {
            status = 63;
        }
    }
    const long released = linux_syscall(sys_munmap, mapping, 2 * page_size, 0, 0, 0, 0);
    return status != 0 ? status : released != 0 ? 64 : 0;
}

/* Confirm QEMU's VLEN before running the count, mask, and memory-access checks. */
int rvv_check(unsigned long argc, const char *expected_vlenb)
{
    if (!rvv_has_expected_vlen(argc, expected_vlenb)) {
        return 30;
    }
    static const RVV_LANE disabled[37] = {0};
    if (RVV_MASKED_ADD(0, 0, 0, 0, 0) != 0 ||
        RVV_MASKED_ADD(0, 0, 0, disabled, 37) != 37) {
        return 31;
    }
    const unsigned long counts[] = {0, 1, 2, 3, 4, 5, 7, 8, 9, 17, 37, 64};
    for (unsigned int index = 0; index < sizeof(counts) / sizeof(counts[0]); ++index) {
        for (unsigned int pattern = 0; pattern < 3; ++pattern) {
            if (check_count(counts[index], pattern)) {
                return 40 + index;
            }
        }
    }
    return check_inaccessible_lane();
}

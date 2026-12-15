/* Exercise comparisons of volatile half objects in ordinary if statements. */
volatile _Float16 half_branch_lhs;
volatile _Float16 half_branch_rhs;
volatile int half_branch_result;

#define HALF_BRANCH(NAME, CONDITION) \
    int NAME(void) \
    { \
        volatile _Float16 r = half_branch_lhs; \
        if (CONDITION) \
            half_branch_result = 1; \
        else \
            half_branch_result = 0; \
        return half_branch_result; \
    }

HALF_BRANCH(half_ne, r != half_branch_rhs)
HALF_BRANCH(half_eq, r == half_branch_rhs)
HALF_BRANCH(half_lt, r < half_branch_rhs)
HALF_BRANCH(half_le, r <= half_branch_rhs)
HALF_BRANCH(half_gt, r > half_branch_rhs)
HALF_BRANCH(half_ge, r >= half_branch_rhs)
HALF_BRANCH(half_literal, r == -0.0f16)
HALF_BRANCH(half_short_circuit, r == 0.0f16 && r < half_branch_rhs)

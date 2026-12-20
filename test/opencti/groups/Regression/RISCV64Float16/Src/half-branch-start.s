    .text
    .globl _start
    .type _start, @function

    # Install the two binary16 payloads without passing through arithmetic.
    .macro operands lhs, rhs
        la t0, half_branch_lhs
        li t1, \lhs
        sh t1, 0(t0)
        la t0, half_branch_rhs
        li t1, \rhs
        sh t1, 0(t0)
    .endm

    # Return the failing check's number as the QEMU exit status.
    .macro check function, expected, failure
        call \function
        li t0, \expected
        beq a0, t0, 1f
        li a0, \failure
        j 2f
1:
    .endm
_start:
    # Equal finite values.
    operands 0x3c00, 0x3c00
    check half_eq, 1, 1
    check half_ne, 0, 2
    check half_lt, 0, 3
    check half_le, 1, 4
    check half_gt, 0, 5
    check half_ge, 1, 6

    # Unequal finite values, in both operand orders.
    operands 0x3c00, 0x4000
    check half_eq, 0, 7
    check half_ne, 1, 8
    check half_lt, 1, 9
    check half_ge, 0, 10
    operands 0x4000, 0x3c00
    check half_gt, 1, 11
    check half_le, 0, 12

    # Positive and negative zeros are equal, including a signed literal.
    operands 0x0000, 0x8000
    check half_eq, 1, 13
    check half_ne, 0, 14
    check half_literal, 1, 15

    # Unordered comparisons only make inequality true.
    operands 0x7e00, 0x3c00
    check half_eq, 0, 16
    check half_ne, 1, 17
    check half_lt, 0, 18
    check half_le, 0, 19
    check half_gt, 0, 20
    check half_ge, 0, 21
    check half_literal, 0, 22
    operands 0x3c00, 0x7e00
    check half_ne, 1, 23

    # FLT raises invalid on a quiet NaN only if the RHS of && runs.
    fsflags zero
    check half_short_circuit, 0, 24
    frflags t0
    li a0, 25
    bnez t0, 2f
    operands 0x0000, 0x7e00
    fsflags zero
    check half_short_circuit, 0, 26
    frflags t0
    li t1, 16
    li a0, 27
    bne t0, t1, 2f

    li a0, 0
2:
    li a7, 93
    ecall
    .size _start, .-_start
    .section .note.GNU-stack,"",@progbits

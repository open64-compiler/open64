    .text
    .globl _start
    .type _start, @function
    # Check each returned payload, including all LP64D NaN-box bits.
    .macro check function, bits, code
        call \function
        li t0, \bits
        .if HALF_LP64
            slli a0, a0, 48
            srli a0, a0, 48
        .else
            fmv.x.d a0, fa0
            li t1, -65536
            or t0, t0, t1
        .endif
        beq a0, t0, 1f
        li a0, \code
        j 2f
1:
    .endm
_start:
    check call_add_variadic_half, 0x4300, 1
    check call_last_variadic_half, 0x8000, 2
    check call_stack_variadic_half, 1, 3
    call call_store_variadic_half
    li t0, 17
    bne a0, t0, 3f
    la t0, variadic_observed
    lhu t1, 0(t0)
    li t0, 0x8000
    bne t1, t0, 3f
    la t0, variadic_marker
    ld t1, 0(t0)
    li t0, 0x3ff8000000000000
    bne t1, t0, 3f
    li a0, 0
    j 2f
3:
    li a0, 4
2:
    li a7, 93
    ecall
    .size _start, .-_start
    .section .note.GNU-stack,"",@progbits

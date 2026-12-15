    .text
    .globl _start
    .type _start, @function

    # Load a binary16 argument using the selected ABI.
    .macro argument bits
        .if HALF_LP64
            li a0, \bits
        .else
            li t0, -65536
            li t1, \bits
            or t0, t0, t1
            fmv.d.x fa0, t0
        .endif
    .endm

    # Test the payload and, for LP64D, all 48 high NaN-box bits.
    .macro check_return function, bits, error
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
        li a0, \error
        j 2f
1:
    .endm
_start:
    argument 0x1000
    check_return call_kr_half_add, 0x3c00, 1
    argument 0x3c00
    check_return call_kr_half_multiply, 0x4200, 2
    argument 0x0003
    check_return call_half_divide_three, 1, 3
    check_return kr_half_return, 0x4300, 4
    call kr_half_store
    la t0, kr_half_result
    lhu t1, 0(t0)
    li a0, 5
    li t0, 0x4300
    bne t1, t0, 2f
    li a0, 0
2:
    li a7, 93
    ecall
    .size _start, .-_start
    .section .note.GNU-stack,"",@progbits

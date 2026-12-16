    .text
    .globl _start
    .type _start, @function
# Call the generated component accessors and compare the returned bit patterns.
_start:
    call c4_real
    fmv.x.w t0, fa0
    li t1, 0x3f800000
    li a0, 1
    bne t0, t1, .Lexit

    call c4_imag
    fmv.x.w t0, fa0
    li t1, -2147483647
    li a0, 2
    bne t0, t1, .Lexit

    call c8_real
    fmv.x.d t0, fa0
    li t1, 0xc008000000000000
    li a0, 3
    bne t0, t1, .Lexit

    call c8_imag
    fmv.x.d t0, fa0
    li t1, 1
    li a0, 4
    bne t0, t1, .Lexit

    lla t0, complex_c8_ro
    ld t1, 0(t0)
    li t2, 0x8000000000000000
    li a0, 5
    bne t1, t2, .Lexit
    ld t1, 8(t0)
    li t2, 0x4010000000000000
    bne t1, t2, .Lexit

    li a0, 0
.Lexit:
    li a7, 93
    ecall
    .size _start, .-_start
    .section .note.GNU-stack,"",@progbits

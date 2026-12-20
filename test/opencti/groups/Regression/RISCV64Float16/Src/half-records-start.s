    .text
    .globl _start
    .type _start, @function
# Check the union payload and a field at nonzero offset using the callee's ABI.
_start:
    li a0, 0x7e55
    call half_from_bits
    li t0, 0x7e55
    .if HALF_LP64
    slli t1, a0, 48
    srli t1, t1, 48
    .else
    fmv.x.d t1, fa0
    li t2, -65536
    or t0, t0, t2
    .endif
    li a0, 1
    bne t0, t1, .Lexit

    lla a0, .Lfield
    call return_half_field
    li t0, 0x8001
    .if HALF_LP64
    slli t1, a0, 48
    srli t1, t1, 48
    .else
    fmv.x.d t1, fa0
    li t2, -65536
    or t0, t0, t2
    .endif
    li a0, 2
    bne t0, t1, .Lexit
    li a0, 0
.Lexit:
    li a7, 93
    ecall
    .size _start, .-_start

    .section .rodata
    .p2align 2
.Lfield:
    .4byte 0x11223344
    .2byte 0x8001
    .2byte 0x5a5a
    .section .note.GNU-stack,"",@progbits

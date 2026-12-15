    .text
    .globl _start

    .macro arguments left, right
    .if HALF_LP64
    li a0,\left
    li a1,\right
    .else
    li t0,(0xffffffffffff0000 | \left)
    fmv.d.x fa0,t0
    li t0,(0xffffffffffff0000 | \right)
    fmv.d.x fa1,t0
    .endif
    .endm

    .macro expect_half payload, fail
    .if HALF_LP64
    slli t0,a0,48
    srli t0,t0,48
    li t1,\payload
    .else
    fmv.x.d t0,fa0
    li t1,(0xffffffffffff0000 | \payload)
    .endif
    bne t0,t1,\fail
    .endm

_start:
    arguments 0x3e00,0x4000
    call half_add
    expect_half 0x4300,.Lfail

    arguments 0x3e00,0x4000
    call half_sub
    expect_half 0xb800,.Lfail

    arguments 0x3e00,0x4000
    call half_mul
    expect_half 0x4200,.Lfail

    arguments 0x4000,0x4400
    call half_div
    expect_half 0x3800,.Lfail

    arguments 0x3e00,0x4000
    call half_less
    li t0,1
    bne a0,t0,.Lfail

    arguments 0x7e00,0x4000
    call half_less
    bne a0,zero,.Lfail

    li a0,0
    j .Lexit
.Lfail:
    li a0,1
.Lexit:
    li a7,93
    ecall

    .section .note.GNU-stack,"",@progbits

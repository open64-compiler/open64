    .text
    .globl _start
_start:
    la t0,half_initialized
    lhu t1,0(t0)
    li t2,0x3c00
    bne t1,t2,.Lfail
    lhu t1,2(t0)
    li t2,0x8000
    bne t1,t2,.Lfail
    lhu t1,4(t0)
    li t2,1
    bne t1,t2,.Lfail
    lhu t1,6(t0)
    bne t1,zero,.Lfail

    la t0,half_tentative
    lhu t1,0(t0)
    lhu t2,2(t0)
    or t1,t1,t2
    lhu t2,4(t0)
    or t1,t1,t2
    bne t1,zero,.Lfail

    li a0,0
    li a1,1
    call half_array_element
    .if HALF_LP64
    slli t0,a0,48
    srli t0,t0,48
    li t1,0x8000
    .else
    fmv.x.d t0,fa0
    li t1,0xffffffffffff8000
    .endif
    bne t0,t1,.Lfail

    li a0,0
    j .Lexit
.Lfail:
    li a0,1
.Lexit:
    li a7,93
    ecall

    .section .note.GNU-stack,"",@progbits

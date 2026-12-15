    .text
    .globl _start
_start:
    la t0,c2_data
    lhu t1,0(t0)
    li t2,0x8000
    bne t1,t2,.Lfail
    lhu t1,2(t0)
    li t2,1
    bne t1,t2,.Lfail

    la t0,c2_const
    lhu t1,0(t0)
    li t2,0x3e00
    bne t1,t2,.Lfail
    lhu t1,2(t0)
    li t2,0xc000
    bne t1,t2,.Lfail

    la t0,c2_bss
    andi t1,t0,1
    bne t1,zero,.Lfail
    lhu t1,0(t0)
    lhu t2,2(t0)
    or t1,t1,t2
    bne t1,zero,.Lfail

    li a0,0
    j .Lexit
.Lfail:
    li a0,1
.Lexit:
    li a7,93
    ecall

    .section .note.GNU-stack,"",@progbits

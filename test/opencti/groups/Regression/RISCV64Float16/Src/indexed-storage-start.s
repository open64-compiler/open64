    .text
    .globl _start
_start:
    la a0,out
    la a1,left
    la a2,right
    li a3,1
    call half_sum

    la t0,out
    lhu t1,2(t0)
    li t2,0x4300
    bne t1,t2,.Lfail

    la a0,out
    la a1,left
    li a2,1
    call half_copy

    la t0,out
    lhu t1,2(t0)
    li t2,0x3e00
    bne t1,t2,.Lfail

    la a0,out
    la a1,right
    li a2,1
    call half_volatile_copy
    li t0,17
    bne a0,t0,.Lfail

    la t0,out
    lhu t1,2(t0)
    li t2,0x4000
    bne t1,t2,.Lfail
    lhu t1,0(t0)
    li t2,0x5555
    bne t1,t2,.Lfail
    lhu t1,4(t0)
    li t2,0xaaaa
    bne t1,t2,.Lfail

    li a0,0
    j .Lexit
.Lfail:
    li a0,1
.Lexit:
    li a7,93
    ecall

    .data
    .balign 2
out:
    .2byte 0x5555,0,0xaaaa
left:
    .2byte 0,0x3e00,0
right:
    .2byte 0,0x4000,0
    .section .note.GNU-stack,"",@progbits

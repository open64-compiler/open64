    .text
    .globl _start
_start:
    la a0,out
    la a1,in
    li a2,1
    call copy_volatile_global

    la t0,out
    lhu t1,2(t0)
    li t2,0x8000
    bne t1,t2,.Lfail
    lhu t1,0(t0)
    li t2,0x5555
    bne t1,t2,.Lfail
    lhu t1,4(t0)
    li t2,0xaaaa
    bne t1,t2,.Lfail

    la t0,observed_half
    lhu t1,0(t0)
    li t2,1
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
in:
    .2byte 0,1,0
    .section .note.GNU-stack,"",@progbits

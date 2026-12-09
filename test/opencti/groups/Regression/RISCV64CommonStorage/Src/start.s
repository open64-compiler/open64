.text
.globl _start
_start:
    la t0,tentative
    lw t1,0(t0)
    bne t1,zero,fail
    li t2,63
    sw t2,0(t0)
    lw t1,0(t0)
    bne t1,t2,fail

    la t0,extern_then_tentative
    lw t1,0(t0)
    li t2,37
    bne t1,t2,fail

    la t0,tentative_then_init
    lw t1,0(t0)
    li t2,17
    bne t1,t2,fail

    la t0,const_tentative
    lw t1,0(t0)
    bne t1,zero,fail

    li a0,0
    j exit
fail:
    li a0,1
exit:
    li a7,93
    ecall

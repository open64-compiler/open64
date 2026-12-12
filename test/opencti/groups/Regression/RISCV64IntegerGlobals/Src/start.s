.text
.globl _start
_start:
    la t0,data_byte
    lbu t1,0(t0)
    li t2,0x80
    bne t1,t2,fail

    la t0,data_half
    lhu t1,0(t0)
    li t2,0x8001
    bne t1,t2,fail

    la t0,data_word
    lwu t1,0(t0)
    li t2,0x80000001
    bne t1,t2,fail

    la t0,data_dword
    ld t1,0(t0)
    li t2,0x8877665544332211
    bne t1,t2,fail

    la t0,read_only_word
    lwu t1,0(t0)
    li t2,0x10203040
    bne t1,t2,fail

    la t0,zero_byte
    lbu t1,0(t0)
    bne t1,zero,fail
    li t1,255
    sb t1,0(t0)
    lbu t2,0(t0)
    bne t1,t2,fail

    la t0,zero_dword
    ld t1,0(t0)
    bne t1,zero,fail

    li a0,0
    j exit
fail:
    li a0,1
exit:
    li a7,93
    ecall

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

    la t0,zero_record
    lw t1,0(t0)
    ld t2,8(t0)
    or t1,t1,t2
    bne t1,zero,fail
    li t1,7
    sw t1,0(t0)
    lw t2,0(t0)
    bne t1,t2,fail

    la t0,zero_array
    lhu t1,0(t0)
    lhu t2,2(t0)
    lhu t3,4(t0)
    or t1,t1,t2
    or t1,t1,t3
    bne t1,zero,fail

    la t0,zero_pointer
    ld t1,0(t0)
    bne t1,zero,fail
    sd t0,0(t0)
    ld t1,0(t0)
    bne t0,t1,fail

    la t0,aligned_zero
    andi t1,t0,31
    bne t1,zero,fail
    lw t1,0(t0)
    bne t1,zero,fail

    li a0,0
    j exit
fail:
    li a0,1
exit:
    li a7,93
    ecall

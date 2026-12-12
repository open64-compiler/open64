    .option norvc
    .option norelax
    .section .text.start,"ax",@progbits
    .globl _start
_start:
    # Both compiled readers must observe the same full-width value.
    li s0,0x89abcdef01234567
    call pcrel_before
    bne a0,s0,bad_before
    call pcrel_after
    bne a0,s0,bad_after

    # Change the word between rounds to distinguish a load from a constant.
    lla t0,pcrel_data
    li s0,0xfedcba9876543210
    sd s0,0(t0)
    call pcrel_after
    bne a0,s0,bad_after
    call pcrel_before
    bne a0,s0,bad_before
    li a0,0
    j exit

bad_before:
    li a0,1
    j exit
bad_after:
    li a0,2
exit:
    li a7,93
    ecall

    .text
    .globl _start
_start:
    li a0, 0x80000000
    call trailing_word
    li t0, 31
    bne a0, t0, failed
    li a0, 0x10000000000
    call trailing_xlen
    li t0, 40
    bne a0, t0, failed
    li a0, 0
    j finish
failed:
    li a0, 1
finish:
    li a7, 93
    ecall

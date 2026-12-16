    .text
    .globl _start
_start:
    call rv32_test
    li a7, 93
    ecall

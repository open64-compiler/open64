    .text
    .globl _start
_start:
    call CHECK_ENTRY
    li a7, 93
    ecall

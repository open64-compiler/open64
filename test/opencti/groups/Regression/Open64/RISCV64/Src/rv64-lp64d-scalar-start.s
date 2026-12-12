    .text
    .globl _start
    .type _start,@function
_start:
    call lp64d_check
    li a7,93
    ecall
    .size _start,.-_start

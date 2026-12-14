    .text
    .globl _start
    .type _start, @function
_start:
    call check_half_expressions
    li a7, 93
    ecall
    unimp
    .size _start, .-_start
    .section .note.GNU-stack,"",@progbits

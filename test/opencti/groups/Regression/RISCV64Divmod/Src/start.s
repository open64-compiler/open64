    .text
    .globl _start
    .type _start,@function
_start:
    call check_divmod
    li a7,93
    ecall
    .size _start,.-_start
    .section .note.GNU-stack,"",@progbits

    .text
    .globl _start
    .type _start, @function
_start:
    call main
    tail exit
    .size _start, .-_start

    .globl abort
    .type abort, @function
abort:
    li a0, 1
    tail exit
    .size abort, .-abort

    .globl exit
    .type exit, @function
exit:
    li a7, 93
    ecall
    unimp
    .size exit, .-exit
    .section .note.GNU-stack,"",@progbits

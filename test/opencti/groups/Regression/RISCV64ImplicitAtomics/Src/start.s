.text
.globl _start
_start:
    mv s0, sp
    call check_implicit_atomics
    bne sp, s0, stack_error
exit:
    li a7, 93
    ecall
stack_error:
    li a0, 10
    j exit

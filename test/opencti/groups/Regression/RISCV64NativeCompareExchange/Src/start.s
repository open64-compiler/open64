.text
.globl _start
_start:
    mv s0, sp
    call check_cas
    bne sp, s0, stack_error
exit:
    li a7, 93
    ecall
stack_error:
    li a0, 11
    j exit

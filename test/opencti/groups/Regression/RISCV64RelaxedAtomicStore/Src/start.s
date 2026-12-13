# Call the test harness with the kernel stack and check restoration on return.
.text
.globl _start
_start:
    addi s0, sp, 0
    andi t0, sp, 15
    bnez t0, stack_error
    call check_stores
    bne sp, s0, stack_error
    j exit
stack_error:
    li a0, 6
exit:
    li a7, 93
    ecall

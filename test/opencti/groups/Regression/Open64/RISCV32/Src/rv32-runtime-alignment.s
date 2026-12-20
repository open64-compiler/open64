    .text
    .globl __wrap___mulsi3
    .type __wrap___mulsi3, @function
__wrap___mulsi3:
    # Check the ILP32 call boundary and deliberately clobber caller-saved TNs.
    andi t0, sp, 15
    bnez t0, .Lbad_stack
    li a4, 44
    li a5, 55
    li a6, 66
    li a7, 77
    li t2, 22
    li t3, 33
    li t4, 44
    li t5, 55
    li t6, 66
    tail __real___mulsi3
.Lbad_stack:
    li a0, 99
    li a7, 93
    ecall

    .option norvc
    .option norelax

    .macro check lhs,rhs,expected,fail
    li a0,\lhs
    li a1,\rhs
    call branch_reach
    li t0,\expected
    bne a0,t0,\fail
    .endm

    .text
    .globl _start
    .type _start,@function
_start:
    # The fallthrough must execute every addition. Reversing the operands
    # exercises the branch target and distinguishes unsigned comparison.
    check 5,-1,FALLTHROUGH,.Lbad_fallthrough
    check -1,5,29,.Lbad_target
    check 5,5,29,.Lbad_target
    li a0,0
    j .Lexit
.Lbad_fallthrough:
    li a0,1
    j .Lexit
.Lbad_target:
    li a0,2
.Lexit:
    li a7,93
    ecall
    .size _start,.-_start

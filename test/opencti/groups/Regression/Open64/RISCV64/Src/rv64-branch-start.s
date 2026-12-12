.option norvc
.option norelax

# Feed identical XLEN patterns to both callees. Only the expected ordering varies.
.ifdef SIGNED_BRANCH
    .equ FIRST_RESULT,17
    .equ SECOND_RESULT,29
.else
    .equ FIRST_RESULT,29
    .equ SECOND_RESULT,17
.endif

.macro check lhs,rhs,expected
    li a0,\lhs
    li a1,\rhs
.ifdef SIGNED_BRANCH
    call signed_branch
.else
    call unsigned_branch
.endif
    li t0,\expected
    bne a0,t0,.Lbad_return
.endm

.text
.globl _start
.type _start,@function
_start:
    check -1,1,FIRST_RESULT
    check 1,-1,SECOND_RESULT
    check -1,-1,29

    li a0,0
    j .Lexit
.Lbad_return:
    li a0,1
.Lexit:
    li a7,93
    ecall
.size _start,.-_start

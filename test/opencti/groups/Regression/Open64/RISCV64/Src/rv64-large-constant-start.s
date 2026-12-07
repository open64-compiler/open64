.option norvc
.option norelax
.text
.globl _start
.type _start,@function
_start:
    call large_constant
    li t0,EXPECTED_CONSTANT
    bne a0,t0,.Lbad_return
    li a0,0
    j .Lexit
.Lbad_return:
    li a0,1
.Lexit:
    li a7,93
    ecall
.size _start,.-_start

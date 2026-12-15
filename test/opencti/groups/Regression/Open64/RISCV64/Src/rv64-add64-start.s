.option norvc
.option norelax
.text
.globl _start
.type _start,@function
_start:
    li a0,ADD64_A
    li a1,1
    .ifdef ADD64_LOCALS
    call add64_locals
    .else
    call add64
    .endif
    li t0,ADD64_EXPECTED
    bne a0,t0,.Lbad_result
    li a0,0
    j .Lexit
.Lbad_result:
    li a0,1
.Lexit:
    li a7,93
    ecall
.size _start,.-_start

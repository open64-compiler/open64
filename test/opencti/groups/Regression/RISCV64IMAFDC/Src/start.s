    .text
    .globl _start
    .type _start,@function
_start:
    mv s1,sp
    li s0,85
    li a0,-7
    call foo
    bne sp,s1,.Lfail
    li t0,85
    bne s0,t0,.Lfail
    li a0,0
    j .Lexit
.Lfail:
    li a0,1
.Lexit:
    li a7,93
    ecall
    .size _start,.-_start
    .section .note.GNU-stack,"",@progbits

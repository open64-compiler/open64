    .text
    .globl _start
    .type _start,@function
_start:
    ld a0,0(sp)
    ld a1,16(sp)
    call rvv_check
    li a7,93
    ecall
    .size _start,.-_start
    .section .note.GNU-stack,"",@progbits

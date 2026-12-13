    .text
    .globl _start
    .type _start,@function
_start:
    mv s2,tp
    la s0,.Lfirst_thread
    la s1,.Lsecond_thread
    mv tp,s0
    call get_tp
    bne a0,s0,.Lfail
    bne tp,s0,.Lfail
    mv tp,s1
    call get_tp
    bne a0,s1,.Lfail
    bne tp,s1,.Lfail
    call read_tp_bits
    bne a0,s1,.Lfail
    bne tp,s1,.Lfail
    mv a0,s0
    mv a1,s1
    call pass_first_pointer
    bne a0,s0,.Lfail
    li a0,7
    mv a1,s0
    mv a2,s1
    call pass_late_pointer
    bne a0,s1,.Lfail
    li a0,0
    j .Lexit
.Lfail:
    li a0,1
.Lexit:
    mv tp,s2
    li a7,93
    ecall
    .size _start,.-_start

    .bss
    .p2align 4
.Lfirst_thread:
    .zero 16
.Lsecond_thread:
    .zero 16
    .section .note.GNU-stack,"",@progbits

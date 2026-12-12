.text
.globl _start
_start:
    mv s0, sp
    call check_ordered_atomics
    bne s0, sp, invalid_stack
exit:
    li a7, 93
    ecall
invalid_stack:
    li a0, 6
    j exit

.globl check_word_extension
check_word_extension:
    addi sp, sp, -16
    sd ra, 8(sp)
    call load_acquire
    srai a0, a0, 32
    addi a0, a0, 1
    snez a0, a0
    ld ra, 8(sp)
    addi sp, sp, 16
    ret

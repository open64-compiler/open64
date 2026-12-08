    .text
    .globl _start
    .type _start,@function
_start:
    la a0,word
    call load_word
    li t0,0x89abcdef01234567
    bne a0,t0,bad_load

    la a0,word
    li a1,0xfedcba9876543210
    call store_word
    li t0,0xfedcba9876543210
    bne a0,t0,bad_store

    # Compare every written byte independently and check both neighbors.
    la t1,word
    lbu t2,0(t1)
    li t3,0x5a
    bne t2,t3,bad_store
    lbu t2,9(t1)
    li t3,0xa5
    bne t2,t3,bad_store
    addi t1,t1,1
    li t4,8
1:
    lbu t2,0(t1)
    andi t3,t0,255
    bne t2,t3,bad_store
    srli t0,t0,8
    addi t1,t1,1
    addi t4,t4,-1
    bnez t4,1b

    la a0,word
    call load_half
    li t0,0x3210
    bne a0,t0,bad_load
    la a0,word
    call load_int
    li t0,0x76543210
    bne a0,t0,bad_load

    la a0,word
    li a1,0x1234567890abbbaa
    call store_half
    li t0,0x1234567890abbbaa
    bne a0,t0,bad_store
    la a0,word
    call load_word
    li t0,0xfedcba987654bbaa
    bne a0,t0,bad_store

    la a0,word
    li a1,0xabcdeff0ddccbbaa
    call store_int
    li t0,0xabcdeff0ddccbbaa
    bne a0,t0,bad_store
    la a0,word
    call load_word
    li t0,0xfedcba98ddccbbaa
    bne a0,t0,bad_store

    call return_int
    li t0,-17
    bne a0,t0,bad_return
    call return_unsigned
    li t0,0xfffffffffedcba98
    bne a0,t0,bad_return
    li a0,0
    j exit
bad_load:
    li a0,1
    j exit
bad_store:
    li a0,2
    j exit
bad_return:
    li a0,3
exit:
    li a7,93
    ecall
    .size _start,.-_start

    .data
    .p2align 3
word:
    .byte 0x5a
    .8byte 0x89abcdef01234567
    .byte 0xa5
    .section .note.GNU-stack,"",@progbits

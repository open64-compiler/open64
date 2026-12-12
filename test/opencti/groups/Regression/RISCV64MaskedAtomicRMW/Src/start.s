.text
.globl _start
_start:
    addi sp, sp, -16
    mv s0, sp
    li t0, 0x7f03fa11
    sw t0, 0(sp)
    addi a0, sp, 1
    li a1, 10
    call byte_fetch_add
    li t0, 250
    bne a0, t0, byte_error
    lw t1, 0(sp)
    li t0, 0x7f030411
    bne t1, t0, byte_error

    li t0, 0x7fff1267
    sw t0, 0(sp)
    addi a0, sp, 2
    li a1, 1
    call half_add_fetch
    li t0, -32768
    bne a0, t0, half_error
    lw t1, 0(sp)
    li t0, 0xffffffff80001267
    bne t1, t0, half_error
    call check_masked
    bne sp, s0, stack_error
exit:
    addi sp, sp, 16
    li a7, 93
    ecall
byte_error:
    li a0, 10
    j exit
half_error:
    li a0, 11
    j exit
stack_error:
    li a0, 12
    j exit

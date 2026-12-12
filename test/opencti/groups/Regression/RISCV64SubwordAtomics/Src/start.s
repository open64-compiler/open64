.text
.globl _start
_start:
    mv s0, sp
    call check_narrow_atomics
    bne sp, s0, stack_error
exit:
    li a7, 93
    ecall
stack_error:
    li a0, 6
    j exit

.globl check_abi_extension
check_abi_extension:
    addi sp, sp, -16
    sd ra, 8(sp)
    sd a1, 0(sp)
    call load_byte
    li t0, 0xe9
    bne t0, a0, bad_extension
    ld a0, 0(sp)
    call load_half
    li t0, -32765
    bne t0, a0, bad_extension
    li a0, 0
    j finish_extension
bad_extension:
    li a0, 1
finish_extension:
    ld ra, 8(sp)
    addi sp, sp, 16
    ret

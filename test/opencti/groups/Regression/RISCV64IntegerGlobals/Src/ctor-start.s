    .text
    .globl get_initial_address
    .type get_initial_address,@function
get_initial_address:
    la a0, seed_data
    ret
    .size get_initial_address, .-get_initial_address

    .globl _start
    .type _start,@function
_start:
    # Execute the single ELF init-array entry as the startup code would.
    la t0, __init_array_start
    la t1, __init_array_end
    sub t1, t1, t0
    li t2, 8
    bne t1, t2, fail
    ld t0, 0(t0)
    jalr ra, 0(t0)

    la t0, dynamic_global
    ld t1, 0(t0)
    la t2, seed_data
    bne t1, t2, fail
    li a0, 0
    j exit
fail:
    li a0, 1
exit:
    li a7, 93
    ecall
    .size _start, .-_start

    .data
    .balign 8
seed_data:
    .dword 19

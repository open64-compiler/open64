# Read the linked binary16 data as unsigned halfwords to check the object bits.
.macro check_half symbol, bits
    lla t0,\symbol
    andi t1,t0,1
    bnez t1,fail
    lhu t1,0(t0)
    li t2,\bits
    bne t1,t2,fail
.endm

.text
.globl _start
.type _start,@function
_start:
    check_half half_one_and_half, 0x3e00
    check_half half_minus_zero, 0x8000
    check_half half_min_subnormal, 0x0001
    check_half half_round_even, 0x3c00
    check_half half_explicit_zero, 0x0000
    check_half half_zero_initialized, 0x0000
    check_half half_read_only, 0xc000
    lla t0,half_zero_initialized
    li t1,0x7e01
    sh t1,0(t0)
    check_half half_zero_initialized, 0x7e01
    li a0,0
    j exit
fail:
    li a0,1
exit:
    li a7,93
    ecall
.size _start,.-_start

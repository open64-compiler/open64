    .text
    .globl _start
    .type _start, @function

# Set concrete FP rounding and flag state, then check the generated functions.
_start:
    fsrmi zero, 3
    li t0, 0x3ffc000000000000
    fmv.d.x fa0, t0
    call signed_cast
    mv t0, a0
    li t1, 1
    li a0, 1
    bne t0, t1, .Lexit

    li t0, 0x3ffc000000000000
    fmv.d.x fa0, t0
    call current_round
    mv t0, a0
    li t1, 2
    li a0, 2
    bne t0, t1, .Lexit

    fsrmi zero, 2
    li t0, 0x3ffc000000000000
    fmv.d.x fa0, t0
    call round_up
    mv t0, a0
    li t1, 2
    li a0, 3
    bne t0, t1, .Lexit

    fsrmi zero, 3
    li t0, 0xbfe00000
    fmv.w.x fa0, t0
    call round_down
    mv t0, a0
    li t1, -2
    li a0, 4
    bne t0, t1, .Lexit

    li t0, 0x3fe00000
    fmv.w.x fa0, t0
    call unsigned_cast
    mv t0, a0
    li t1, 1
    li a0, 5
    bne t0, t1, .Lexit

    # Quiet NaN: preserve a preexisting divide-by-zero flag.
    fsflagsi zero, 8
    li t0, 0x7ff8000000000001
    fmv.d.x fa0, t0
    fmv.d.x fa1, zero
    call quiet_lt
    mv t0, a0
    li a0, 6
    bnez t0, .Lexit
    frflags t0
    li t1, 8
    bne t0, t1, .Lexit

    # Signaling NaN: unordered is true and invalid remains accrued.
    li t0, 0x7ff0000000000001
    fmv.d.x fa0, t0
    fmv.d.x fa1, zero
    call unordered
    mv t0, a0
    li t1, 1
    li a0, 7
    bne t0, t1, .Lexit
    frflags t0
    li t1, 24
    bne t0, t1, .Lexit

    # The ordinary ordered relation treats the two signed zeros as equal.
    li t0, 0x80000000
    fmv.w.x fa0, t0
    fmv.w.x fa1, zero
    call quiet_le
    mv t0, a0
    li t1, 1
    li a0, 8
    bne t0, t1, .Lexit

    li a0, 0xf081
    call swap16
    mv t0, a0
    li t1, 0x81f0
    li a0, 9
    bne t0, t1, .Lexit

    call asm_large_immediate
    mv t0, a0
    li t1, 0xff00ff00ff001f01
    li a0, 10
    bne t0, t1, .Lexit

    li a0, 35
    li a1, 7
    call asm_tied
    mv t0, a0
    li t1, 42
    li a0, 11
    bne t0, t1, .Lexit

    li s1, 42
    call asm_clobber_registers
    li t1, 42
    li a0, 12
    bne s1, t1, .Lexit
    # Call through the LP64D FP argument and return registers.
    li t0, 0x420c0000
    fmv.w.x fa0, t0
    li t0, 0x40e00000
    fmv.w.x fa1, t0
    call asm_float_add
    fmv.x.w t0, fa0
    li t1, 0x42280000
    li a0, 13
    bne t0, t1, .Lexit

    li t0, 0x4041800000000000
    fmv.d.x fa0, t0
    li t0, 0x401c000000000000
    fmv.d.x fa1, t0
    call asm_double_tied
    fmv.x.d t0, fa0
    li t1, 0x4045000000000000
    li a0, 14
    bne t0, t1, .Lexit
    li a0, 0
.Lexit:
    li a7, 93
    ecall
    .size _start, .-_start
    .section .note.GNU-stack,"",@progbits

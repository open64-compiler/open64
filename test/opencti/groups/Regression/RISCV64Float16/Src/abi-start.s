    .text
    .globl _start
    .type _start,@function

    # Compare the full ABI register, including all 48 box bits.
    .macro expect_box payload, failure
    fmv.x.d t0,fa0
    li t1,(0xffffffffffff0000 | \payload)
    bne t0,t1,\failure
    .endm

    .macro pass_box register, payload
    li t0,(0xffffffffffff0000 | \payload)
    fmv.d.x \register,t0
    .endm

_start:
    pass_box fa0,0x3e00
    call half_identity
    expect_box 0x3e00,bad_identity
    pass_box fa0,0x7d35
    call half_identity
    expect_box 0x7d35,bad_identity

    li a0,0x5555
    li t0,0x3ff8000000000000
    fmv.d.x fa0,t0
    pass_box fa1,0x0001
    call half_select
    expect_box 0x0001,bad_mixed

    pass_box fa0,0x3c00
    pass_box fa1,0x4000
    pass_box fa2,0x4200
    pass_box fa3,0x4400
    pass_box fa4,0x4500
    pass_box fa5,0x4600
    pass_box fa6,0x4700
    pass_box fa7,0x8000
    call half_eighth
    expect_box 0x8000,bad_eighth

    li a0,0x5555
    pass_box fa0,0x8000
    pass_box fa1,0x7e71
    mv s2,sp
    li s0,0x731
    call half_forward
    bne sp,s2,bad_frame
    li t0,0x731
    bne s0,t0,bad_frame
    expect_box 0x7e35,bad_forward_result

    call half_literal
    expect_box 0x8000,bad_literal
    call half_subnormal_literal
    expect_box 0x0001,bad_literal
    li a0,0
    j exit
bad_identity:
    li a0,1
    j exit
bad_mixed:
    li a0,2
    j exit
bad_eighth:
    li a0,3
    j exit
bad_forward_result:
    li a0,4
    j exit
bad_literal:
    li a0,5
    j exit
bad_forward_arguments:
    li a0,6
    j exit
bad_frame:
    li a0,7
exit:
    li a7,93
    ecall
    .size _start,.-_start

    .globl oracle_half
    .type oracle_half,@function
oracle_half:
    # Check the Open64 caller's stack, GPR, and both complete FPR values.
    andi t0,sp,15
    bnez t0,bad_forward_arguments
    li t0,0x5555
    bne a0,t0,bad_forward_arguments
    expect_box 0x8000,bad_forward_arguments
    fmv.x.d t0,fa1
    li t1,0xffffffffffff7e71
    bne t0,t1,bad_forward_arguments
    pass_box fa0,0x7e35
    ret
    .size oracle_half,.-oracle_half

    .section .note.GNU-stack,"",@progbits

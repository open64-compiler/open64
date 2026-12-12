.option norvc
.option norelax

.macro check_equal reg,value
    li t0,\value
    bne \reg,t0,.Lbad_value
.endm

.macro check_word offset,value
    ld t1,\offset(sp)
    check_equal t1,\value
.endm

.text
.globl _start
.type _start,@function
_start:
    addi sp,sp,-64
    mv s0,sp
    li s1,0x1234567887654321
    li s2,0xabcdef0187654321
    li gp,0x1122334455667788
    li tp,0x8877665544332211

    li t0,0x8000000000000003
    sd t0,0(sp)
    li t0,2
    sd t0,8(sp)
    li t0,0xfedcba9876543210
    sd t0,16(sp)
    li t0,0x1122334400000000
    sd t0,24(sp)
    sd t0,56(sp)
.ifdef RV64_REGISTER_RESULT
    mv a0,sp
    call lp64_return_pair_caller
    bne sp,s0,.Lbad_restore
    check_equal a0,0x8000000000000003
    check_equal a1,2
.else
.ifdef RV64_HIDDEN_RESULT
    addi a0,sp,32
    mv a1,sp
    call lp64_hidden_caller
    bne sp,s0,.Lbad_restore
    check_word 32,0x8000000000000003
    check_word 40,2
    check_word 48,0xfedcba9876543210
.else
    mv a0,sp
    call lp64_pair_caller
    bne sp,s0,.Lbad_restore
    check_equal a0,0x4000000000000001
.endif
.endif
    check_word 0,0x8000000000000003
    check_word 8,2
    check_word 16,0xfedcba9876543210
    check_word 24,0x1122334400000000
    check_word 56,0x1122334400000000
    check_equal s1,0x1234567887654321
    check_equal s2,0xabcdef0187654321
    check_equal gp,0x1122334455667788
    check_equal tp,0x8877665544332211

    addi sp,sp,64
    li a0,0
    j .Lexit
.Lbad_value:
    li a0,1
    j .Lexit
.Lbad_alignment:
    li a0,2
    j .Lexit
.Lbad_restore:
    li a0,3
.Lexit:
    li a7,93
    ecall
.size _start,.-_start

.ifdef RV64_REGISTER_RESULT
.globl __wrap_lp64_return_pair_callee
.type __wrap_lp64_return_pair_callee,@function
__wrap_lp64_return_pair_callee:
    andi t0,sp,15
    bne t0,zero,.Lbad_alignment
    jal zero,__real_lp64_return_pair_callee
.size __wrap_lp64_return_pair_callee,.-__wrap_lp64_return_pair_callee
.else
.ifdef RV64_HIDDEN_RESULT
.globl __wrap_lp64_hidden_callee
.type __wrap_lp64_hidden_callee,@function
__wrap_lp64_hidden_callee:
    andi t0,sp,15
    bne t0,zero,.Lbad_alignment
    jal zero,__real_lp64_hidden_callee
.size __wrap_lp64_hidden_callee,.-__wrap_lp64_hidden_callee
.else
.globl __wrap_lp64_pair_callee
.type __wrap_lp64_pair_callee,@function
__wrap_lp64_pair_callee:
    andi t0,sp,15
    bne t0,zero,.Lbad_alignment
    check_equal a0,1
    check_equal a1,2
    check_equal a2,3
    check_equal a3,4
    check_equal a4,5
    check_equal a5,6
    check_equal a6,7
    check_equal a7,0x8000000000000003
    check_word 0,2
    jal zero,__real_lp64_pair_callee
.size __wrap_lp64_pair_callee,.-__wrap_lp64_pair_callee
.endif
.endif

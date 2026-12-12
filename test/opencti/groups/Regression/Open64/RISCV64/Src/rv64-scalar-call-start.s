.option norvc
.option norelax

# Check the result, callee saves, stack, and reserved registers after each call.
.macro check a,b,expected
    li a0,\a
    li a1,\b
.ifdef RV64_STACK_ARGUMENT_CASE
.ifdef RV64_VARIADIC_CASE
    call lp64_vararg_caller
.else
    call lp64_stack_caller
.endif
.else
    call scalar_caller
.endif
    li t0,\expected
    bne a0,t0,.Lbad_result
    bne sp,s0,.Lbad_restore
    ld t0,0(sp)
    bne s1,t0,.Lbad_restore
    ld t0,8(sp)
    bne s2,t0,.Lbad_restore
    li t0,0x1122334455667788
    bne gp,t0,.Lbad_reserved
    li t0,0x8877665544332211
    bne tp,t0,.Lbad_reserved
.endm

.text
.globl _start
.type _start,@function
_start:
    addi sp,sp,-16
    addi s0,sp,0
    li s1,0x1234567887654321
    li s2,0xabcdef0187654321
    sd s1,0(sp)
    sd s2,8(sp)
    li gp,0x1122334455667788
    li tp,0x8877665544332211

.ifdef RV64_STACK_ARGUMENT_CASE
    check 4,27,6
    check 2,0x8000000000000003,0x4000000000000001
    check 3,-1,0x5555555555555555
    check -1,16,0
.else
    check 4,27,37
    check 2,0x8000000000000003,0xc000000000000006
    check -1,-1,-1
    check 9,4,13
.endif

    addi sp,sp,16
    li a0,0
    j .Lexit
.Lbad_result:
    li a0,1
    j .Lexit
.Lbad_alignment:
    li a0,2
    j .Lexit
.Lbad_restore:
    li a0,3
    j .Lexit
.Lbad_reserved:
    li a0,4
.Lexit:
    li a7,93
    ecall
.size _start,.-_start

# The static linker routes the compiled call through this entry probe.
# Preserve the arguments and return address while exercising scratch clobbers.
.ifdef RV64_STACK_ARGUMENT_CASE
.macro check_arg arg,value
    li t0,\value
    bne \arg,t0,.Lbad_argument
.endm
.ifdef RV64_VARIADIC_CASE
.globl __wrap_lp64_vararg_callee
.type __wrap_lp64_vararg_callee,@function
__wrap_lp64_vararg_callee:
.else
.globl __wrap_lp64_stack_callee
.type __wrap_lp64_stack_callee,@function
__wrap_lp64_stack_callee:
.endif
    andi t0,sp,15
    bne t0,zero,.Lbad_alignment
    check_arg a0,1
    check_arg a1,2
    check_arg a2,3
    check_arg a3,4
    check_arg a4,5
    check_arg a5,6
    check_arg a6,7
.ifdef RV64_VARIADIC_CASE
    jal zero,__real_lp64_vararg_callee
.size __wrap_lp64_vararg_callee,.-__wrap_lp64_vararg_callee
.else
    check_arg a7,8
    jal zero,__real_lp64_stack_callee
.size __wrap_lp64_stack_callee,.-__wrap_lp64_stack_callee
.endif
.Lbad_argument:
    li a0,5
    j .Lexit
.else
.globl __wrap_scalar_callee
.type __wrap_scalar_callee,@function
__wrap_scalar_callee:
    andi t0,sp,15
    bne t0,zero,.Lbad_alignment
    li t0,24
    li t1,25
    li t2,26
    jal zero,__real_scalar_callee
.size __wrap_scalar_callee,.-__wrap_scalar_callee
.endif

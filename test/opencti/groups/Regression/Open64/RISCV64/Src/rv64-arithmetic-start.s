.option norvc
.option norelax

# Compare all XLEN bits independently of the emitted instruction. Division
# cases use nonzero divisors and avoid signed quotient overflow.
.macro check callee,lhs,rhs,expected
    li a0,\lhs
    li a1,\rhs
    call \callee
    li t0,\expected
    bne a0,t0,.Lbad_return
.endm

.text
.globl _start
.type _start,@function
_start:
.if CHECK_ARITHMETIC == 1
    check mul64,0x123456789,7,0x7f6e5d4bf
    check mul64,0x100000001,0x100000001,0x200000001
    check mul64,0xffffffffffffffff,2,0xfffffffffffffffe
.elseif CHECK_ARITHMETIC == 2
    check div64,-17,5,-3
    check div64,17,-5,-3
    check div64,-17,-5,3
    check div64,-0x8000000000000000,2,-0x4000000000000000
.elseif CHECK_ARITHMETIC == 3
    check udiv64,0x8000000000000005,3,0x2aaaaaaaaaaaaaac
    check udiv64,0x8000000000000005,0x8000000000000000,1
    check udiv64,7,9,0
.elseif CHECK_ARITHMETIC == 4
    check rem64,-17,5,-2
    check rem64,17,-5,2
    check rem64,-17,-5,-2
    check rem64,-0x8000000000000000,3,-2
.elseif CHECK_ARITHMETIC == 5
    check urem64,0x8000000000000005,7,6
    check urem64,0x8000000000000005,0x8000000000000000,5
    check urem64,7,9,7
.else
    .error "Missing arithmetic case selector"
.endif
    li a0,0
    j .Lexit
.Lbad_return:
    li a0,1
.Lexit:
    li a7,93
    ecall
.size _start,.-_start

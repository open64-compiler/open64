.option norvc
.option norelax

# Check the arithmetic result, caller stack, and the caller's two canaries.
.macro check a,b,expected
    li a0,\a
    li a1,\b
    call stack_spill
    li t0,\expected
    bne a0,t0,.Lbad_return
    bne sp,s0,.Lbad_return
    ld t0,0(sp)
    bne t0,s1,.Lbad_return
    ld t0,8(sp)
    bne t0,s2,.Lbad_return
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
    check 9,3,120
    check 0,42,1764
    check 0x8000000000000001,3,8
    check 0xffffffffffffffff,2,0xfffffffffffffffd
    addi sp,sp,16
    li a0,0
    j .Lexit
.Lbad_return:
    li a0,1
.Lexit:
    li a7,93
    ecall
.size _start,.-_start

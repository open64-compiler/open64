.option norvc
.option norelax

# Check the full register result for zero, one and multiple trips.
.macro check count,expected
    li a0,\count
    call counted_loop
    li t0,\expected
    bne a0,t0,.Lbad_return
    bne sp,s0,.Lbad_state
    li t0,0x123456789abcdef0
    bne s1,t0,.Lbad_state
    li t0,0xfedcba9876543210
    bne s2,t0,.Lbad_state
.endm

.text
.globl _start
.type _start,@function
_start:
    mv s0,sp
    li s1,0x123456789abcdef0
    li s2,0xfedcba9876543210
    check 0,0
    check 1,1
    check 5,15
    check 10,55
    check 100000,5000050000
    li a0,0
    j .Lexit
.Lbad_return:
    li a0,1
    j .Lexit
.Lbad_state:
    li a0,2
.Lexit:
    li a7,93
    ecall
.size _start,.-_start

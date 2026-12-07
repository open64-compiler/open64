.option norvc
.option norelax

# Exercise independent add and multiply producers feeding an XOR consumer.
.macro check a,b,expected
    li a0,\a
    li a1,\b
    call scheduled_integer
    li t0,\expected
    bne a0,t0,.Lbad_result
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
    check 2,3,3
    check 0x100000001,0x100000001,3
    check -1,2,-1
    check 0,0x8000000000000000,0x8000000000000000
    li a0,0
    j .Lexit
.Lbad_result:
    li a0,1
    j .Lexit
.Lbad_state:
    li a0,2
.Lexit:
    li a7,93
    ecall
.size _start,.-_start

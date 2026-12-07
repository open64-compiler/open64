.option norvc
.option norelax
.text
.globl _start
.type _start,@function
_start:
    li a0,-1
    call u32_to_u64
    li t0,0xffffffff
    bne a0,t0,.Lbad_return

    li a0,-2147483648
    call u32_to_u64
    li t0,0x80000000
    bne a0,t0,.Lbad_return

    li a0,0x7fffffff
    call u32_to_u64
    li t0,0x7fffffff
    bne a0,t0,.Lbad_return

    li a0,0
    j .Lexit
.Lbad_return:
    li a0,1
.Lexit:
    li a7,93
    ecall
.size _start,.-_start

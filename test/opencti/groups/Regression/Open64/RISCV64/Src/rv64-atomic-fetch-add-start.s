    .option norvc
    .option norelax
    .text
    .globl _start
    .type _start,@function

    # Check old and new values separately for Open64 and the GCC reference.
    # The memory cell is naturally aligned and surrounded by guard words.
    .macro check_fetch function, old, delta, new
    li t0, \old
    sd t0,8(sp)
    addi a0,sp,8
    li a1,\delta
    call \function
    bne sp,s0,.Lfailed
    li t0,\old
    bne a0,t0,.Lfailed
    ld t0,8(sp)
    li t1,\new
    bne t0,t1,.Lfailed
    ld t0,0(sp)
    bne t0,s1,.Lfailed
    ld t0,16(sp)
    bne t0,s2,.Lfailed
    .endm

    .macro check_vectors function
    check_fetch \function, 0xffffffff, 1, 0x100000000
    check_fetch \function, -1, 1, 0
    check_fetch \function, 0x8000000000000001, 0x8000000000000000, 1
    check_fetch \function, 17, -5, 12
    .endm

_start:
    addi sp,sp,-32
    andi t0,sp,15
    bnez t0,.Lfailed
    mv s0,sp
    li s1,0x1234abcddcba4321
    li s2,0x2222333344445555
    sd s1,0(sp)
    sd s2,16(sp)
    check_vectors atomic_fetch_add64
    check_vectors reference_fetch_add64
    li a0,0
    j .Lexit
.Lfailed:
    li a0,1
.Lexit:
    li a7,93
    ecall
    .size _start,.-_start

.text
.globl _start
_start:
    # RV64 passes the 32-bit argument with its sign extended to XLEN.
    li a0,-1
    call shift_one
    li t0,0x7fffffff
    bne a0,t0,fail

    li a0,-2147483648
    call shift_thirty_one
    li t0,1
    bne a0,t0,fail

    li a0,0x7fffffff
    call shift_thirty_one
    bne a0,zero,fail

    li a0,-1
    call widen
    li t0,0xffffffff
    bne a0,t0,fail

    li a0,0
    j exit
fail:
    li a0,1
exit:
    li a7,93
    ecall

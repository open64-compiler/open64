    .option norvc
    .option norelax
    .text

    # Pass the address in a0 and value in a1, then check preserved state.
    .macro check_call target, input, expected
    lla a0, \target
    li a1, \input
    call indirect_caller
    li t1, \expected
    bne a0,t1,bad_result
    bne sp,s3,bad_restore
    li t1,0x123456789abcdef
    bne s2,t1,bad_restore
    li t1,0x1122334455667788
    bne gp,t1,bad_reserved
    li t1,0x8877665544332211
    bne tp,t1,bad_reserved
    .endm

    .globl _start
_start:
    mv s3,sp
    li s2,0x123456789abcdef
    li gp,0x1122334455667788
    li tp,0x8877665544332211
    check_call indirect_three,5,13
    check_call indirect_seven,5,17
    check_call aligned_three,-1,1
    check_call aligned_seven,0x8000000000000000,7
    li a0,0
    j exit

    # Observe alignment at the indirect target and clobber caller-save
    # registers before tail-transferring to the compiled leaf.
    .macro checked_entry name, target
\name:
    andi t0,sp,15
    bnez t0,bad_alignment
    li t0,91
    li t1,89
    li a1,97
    j \target
    .endm
    checked_entry aligned_three,indirect_three
    checked_entry aligned_seven,indirect_seven

bad_result:
    li a0,1
    j exit
bad_alignment:
    li a0,2
    j exit
bad_restore:
    li a0,3
    j exit
bad_reserved:
    li a0,4
exit:
    li a7,93
    ecall

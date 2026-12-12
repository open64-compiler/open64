.option norvc
.option norelax

# Match the actual effective address independently using a full register add.
.equ pattern,0xfedcba988765c3e1
.if ACCESS_WIDTH == 1
    .equ expected,0xe1
.elseif ACCESS_WIDTH == 2
    .equ expected,0xc3e1
.elseif ACCESS_WIDTH == 4
    .equ expected,0x8765c3e1
.elseif ACCESS_WIDTH == 8
    .equ expected,pattern
.else
    .error "Invalid memory test width"
.endif

.text
.globl _start
.type _start,@function
_start:
    lla a0,buffer_base
    li s0,ACCESS_OFFSET
    add s0,a0,s0

.ifdef ACCESS_STORE
    li s1,pattern
    addi a1,s1,0
    call offset_store
    bne a0,s1,.Lbad
    .if ACCESS_WIDTH == 1
        lbu a0,0(s0)
    .elseif ACCESS_WIDTH == 2
        lhu a0,0(s0)
    .elseif ACCESS_WIDTH == 4
        lwu a0,0(s0)
    .else
        ld a0,0(s0)
    .endif
    lbu t0,-1(s0)
    li t1,0x5a
    bne t0,t1,.Lbad
    lbu t0,ACCESS_WIDTH(s0)
    bne t0,t1,.Lbad
.else
    li t0,pattern
    .if ACCESS_WIDTH == 1
        sb t0,0(s0)
    .elseif ACCESS_WIDTH == 2
        sh t0,0(s0)
    .elseif ACCESS_WIDTH == 4
        sw t0,0(s0)
    .else
        sd t0,0(s0)
    .endif
    call offset_load
.endif
    li t0,expected
    bne a0,t0,.Lbad
    li a0,0
    j .Lexit
.Lbad:
    li a0,1
.Lexit:
    li a7,93
    ecall
.size _start,.-_start

.data
.balign 8
.space 4096,0x5a
buffer_base:
.space 4096,0x5a

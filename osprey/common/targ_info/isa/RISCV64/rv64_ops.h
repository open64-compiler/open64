// Share RV64 instruction families and fixed encoding bits across table generators.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#ifndef OPEN64_RV64_OPS_H
#define OPEN64_RV64_OPS_H

// The instruction forms admitted by the assembly-first RV64 port.
// Each entry has its mnemonic and fixed instruction bits. Consumers supply
// the variable fields from the format named by the containing list.
#define RISCV_BASE_R(X) \
  X(add, 0x00000033) X(sub, 0x40000033) X(sll, 0x00001033) \
  X(slt, 0x00002033) X(sltu, 0x00003033) X(xor, 0x00004033) \
  X(srl, 0x00005033) X(sra, 0x40005033) X(or, 0x00006033) \
  X(and, 0x00007033)

#define RV64_WORD_R(X) \
  X(addw, 0x0000003b) X(subw, 0x4000003b) \
  X(sllw, 0x0000103b) X(srlw, 0x0000503b) X(sraw, 0x4000503b)

#define RISCV_M_R(X) \
  X(mul, 0x02000033) X(mulh, 0x02001033) X(mulhsu, 0x02002033) \
  X(mulhu, 0x02003033) X(div, 0x02004033) X(divu, 0x02005033) \
  X(rem, 0x02006033) X(remu, 0x02007033)
#define RV64_M_R(X) RISCV_M_R(X) \
  X(mulw, 0x0200003b) \
  X(divw, 0x0200403b) X(divuw, 0x0200503b) X(remw, 0x0200603b) \
  X(remuw, 0x0200703b)

#define RV64_R(X) RISCV_BASE_R(X) RV64_WORD_R(X) RV64_M_R(X)
#define RISCV_BASE_I(X) \
  X(addi, 0x00000013) X(slti, 0x00002013) X(sltiu, 0x00003013) \
  X(xori, 0x00004013) X(ori, 0x00006013) X(andi, 0x00007013)
#define RV64_WORD_I(X) X(addiw, 0x0000001b)
#define RV64_I(X) RISCV_BASE_I(X) RV64_WORD_I(X)

#define RV64_SHIFT6(X) \
  X(slli, 0x00001013) X(srli, 0x00005013) X(srai, 0x40005013)

#define RV64_SHIFT5(X) \
  X(slliw, 0x0000101b) X(srliw, 0x0000501b) X(sraiw, 0x4000501b)

#define RISCV_SIGNED_LOAD(X) X(lb, 0x00000003) X(lh, 0x00001003) X(lw, 0x00002003)
#define RISCV_NARROW_UNSIGNED_LOAD(X) X(lbu, 0x00004003) X(lhu, 0x00005003)
#define RV64_DOUBLE_LOAD(X) X(ld, 0x00003003)
#define RV64_UNSIGNED_WORD_LOAD(X) X(lwu, 0x00006003)
#define RV64_LOAD(X) RISCV_SIGNED_LOAD(X) RV64_DOUBLE_LOAD(X) \
  RISCV_NARROW_UNSIGNED_LOAD(X) RV64_UNSIGNED_WORD_LOAD(X)

#define RISCV_BASE_STORE(X) X(sb, 0x00000023) X(sh, 0x00001023) X(sw, 0x00002023)
#define RV64_DOUBLE_STORE(X) X(sd, 0x00003023)
#define RV64_STORE(X) RISCV_BASE_STORE(X) RV64_DOUBLE_STORE(X)

#define RV64_BRANCH(X) \
  X(beq, 0x00000063) X(bne, 0x00001063) X(blt, 0x00004063) \
  X(bge, 0x00005063) X(bltu, 0x00006063) X(bgeu, 0x00007063)

#define RV64_U(X) X(lui, 0x00000037) X(auipc, 0x00000017)
#define RV64_J(X) X(jal, 0x0000006f)
#define RV64_JR(X) X(jalr, 0x00000067)
// Trap returns read the privileged EPC, not the integer link register.
#define RV64_TRAP_RETURNS(X) X(mret, 0x30200073) X(sret, 0x10200073) X(uret, 0x00200073)
// PAUSE remains a legal HINT on base I. Both assembler forms encode
// FENCE W,0 with zero source and destination registers.
#define RV64_PAUSE(X) X(pause, 0x0100000f) X(pause_raw, 0x0100000f)
#define RV64_FIXED(X) RV64_PAUSE(X) X(nop, 0x00000013) X(ecall, 0x00000073) X(ebreak, 0x00100073) \
  RV64_TRAP_RETURNS(X)

#define RV64_REAL_OPS(X) \
  RV64_R(X) RV64_I(X) RV64_SHIFT6(X) RV64_SHIFT5(X) \
  RV64_LOAD(X) RV64_STORE(X) RV64_BRANCH(X) RV64_U(X) \
  RV64_J(X) RV64_JR(X) RV64_FIXED(X)

#define RV64_DUMMY_OPS(X) \
  X(begin_pregtn, 0) X(end_pregtn, 0) X(fwd_bar, 0) X(bwd_bar, 0) \
  X(label, 0) X(noop, 0)

#define RV64_FIXED_SIMULATED_OPS(X) X(intrncall, 0) X(asm, 0)
#define RV64_SIMULATED_OPS(X) RV64_FIXED_SIMULATED_OPS(X) X(spadjust, 0) X(frame_addr, 0)
// Late reservation sequences require the A extension and are kept intact
// during shared allocation and scheduling.
#define RV64_ATOMIC_PSEUDOS(X) \
  X(cmpxchg_rmw_w, 0) X(cmpxchg_rmw_d, 0) X(cmpxchg_masked_w, 0) \
  X(atomic_masked_rmw_w, 0) X(atomic_nand_w, 0) X(atomic_nand_d, 0)

// Native RMW functions and the four architectural aq/rl combinations.
#define RV64_RMW_FUNCTIONS(ADAPT, X) \
  ADAPT(X, amoadd, 0x00000000) ADAPT(X, amoswap, 0x08000000) \
  ADAPT(X, amoxor, 0x20000000) ADAPT(X, amoor, 0x40000000) \
  ADAPT(X, amoand, 0x60000000)
#define RV64_AMO_ORDERS(X, op, width, bits) \
  X(op##_##width, (bits)) X(op##_##width##_aq, ((bits) | 0x04000000)) \
  X(op##_##width##_rl, ((bits) | 0x02000000)) X(op##_##width##_aqrl, ((bits) | 0x06000000))
#define RV64_AMO_WORD(X, op, bits) RV64_AMO_ORDERS(X, op, w, ((bits) | 0x202f))
#define RV64_AMO_XLEN(X, op, bits) RV64_AMO_ORDERS(X, op, d, ((bits) | 0x302f))
#define RV64_ATOMIC_WORD(X) RV64_RMW_FUNCTIONS(RV64_AMO_WORD, X)
#define RV64_ATOMIC_XLEN(X) RV64_RMW_FUNCTIONS(RV64_AMO_XLEN, X)
#define RV64_ATOMIC(X) RV64_ATOMIC_WORD(X) RV64_ATOMIC_XLEN(X)
// Keep LR and SC separate from the AMOs because LR has no rs2 operand.
#define RV64_LR(X) \
  X(lr_w, 0x1000202f) X(lr_w_aq, 0x1400202f) X(lr_w_aqrl, 0x1600202f) \
  X(lr_d, 0x1000302f) X(lr_d_aq, 0x1400302f) X(lr_d_aqrl, 0x1600302f)
#define RV64_SC(X) \
  X(sc_w, 0x1800202f) X(sc_w_rl, 0x1a00202f) \
  X(sc_d, 0x1800302f) X(sc_d_rl, 0x1a00302f)
// A6S data fences. The fm field is nonzero for the TSO fence.
#define RV64_FENCE(X) \
  X(fence_rw_rw, 0x0330000f) X(fence_r_rw, 0x0230000f) \
  X(fence_rw_w, 0x0310000f) X(fence_tso, 0x8330000f)
// Scalar arithmetic uses the dynamic rounding mode. Sign injection copies
// a value when both inputs are the same register and preserves its payload.
#define RV64_FP_ARITH(X) \
  X(fadd_s, 0x00007053) X(fadd_d, 0x02007053) \
  X(fsub_s, 0x08007053) X(fsub_d, 0x0a007053) \
  X(fmul_s, 0x10007053) X(fmul_d, 0x12007053) \
  X(fdiv_s, 0x18007053) X(fdiv_d, 0x1a007053)
// Min/max can raise invalid but bits 14:12 select the operation, not rounding.
#define RV64_FP_MINMAX(X) \
  X(fmin_s, 0x28000053) X(fmax_s, 0x28001053) \
  X(fmin_d, 0x2a000053) X(fmax_d, 0x2a001053)
#define RV64_FP(X) RV64_FP_ARITH(X) RV64_FP_MINMAX(X) \
  X(fsgnj_s, 0x20000053) X(fsgnj_d, 0x22000053)
// Scalar F/D comparisons use two FPR sources and write a Boolean to a GPR.
#define RV64_FP_COMPARE(X) \
  X(feq_s, 0xa0002053) \
  X(flt_s, 0xa0001053) \
  X(fle_s, 0xa0000053) \
  X(feq_d, 0xa2002053) X(flt_d, 0xa2001053) X(fle_d, 0xa2000053)
// Bits 14:12 select the rounding mode for each FP-to-integer operation.
#define RISCV_FP_INT_WORD_MODES(F, X) \
  F(X, w_s, w, s, 0xc0000053) F(X, wu_s, wu, s, 0xc0100053) \
  F(X, w_d, w, d, 0xc2000053) F(X, wu_d, wu, d, 0xc2100053)
#define RV64_FP_INT_MODES(F, X) \
  F(X, w_s, w, s, 0xc0000053) F(X, wu_s, wu, s, 0xc0100053) \
  F(X, l_s, l, s, 0xc0200053) F(X, lu_s, lu, s, 0xc0300053) \
  F(X, w_d, w, d, 0xc2000053) F(X, wu_d, wu, d, 0xc2100053) \
  F(X, l_d, l, d, 0xc2200053) F(X, lu_d, lu, d, 0xc2300053)
#define RV64_FP_INT_RNE(X, op, dst, src, bits) X(fcvt_##op##_rne, bits)
#define RV64_FP_INT_RTZ(X, op, dst, src, bits) X(fcvt_##op, bits | 0x1000)
#define RV64_FP_INT_RDN(X, op, dst, src, bits) X(fcvt_##op##_rdn, bits | 0x2000)
#define RV64_FP_INT_RUP(X, op, dst, src, bits) X(fcvt_##op##_rup, bits | 0x3000)
#define RV64_FP_INT_RMM(X, op, dst, src, bits) X(fcvt_##op##_rmm, bits | 0x4000)
#define RV64_FP_INT_DYN(X, op, dst, src, bits) X(fcvt_##op##_dyn, bits | 0x7000)
#define RV64_FP_TRUNC_INT(X) RV64_FP_INT_MODES(RV64_FP_INT_RTZ, X)
#define RV64_FP_DYNAMIC_INT(X) RV64_FP_INT_MODES(RV64_FP_INT_DYN, X)
#define RV64_FP_TO_INT(X) RV64_FP_TRUNC_INT(X) RV64_FP_DYNAMIC_INT(X) \
  RV64_FP_INT_MODES(RV64_FP_INT_RNE, X) RV64_FP_INT_MODES(RV64_FP_INT_RDN, X) \
  RV64_FP_INT_MODES(RV64_FP_INT_RUP, X) RV64_FP_INT_MODES(RV64_FP_INT_RMM, X)
#define RISCV_FP_TO_INT_WORD(X) \
  RISCV_FP_INT_WORD_MODES(RV64_FP_INT_RTZ, X) RISCV_FP_INT_WORD_MODES(RV64_FP_INT_DYN, X) \
  RISCV_FP_INT_WORD_MODES(RV64_FP_INT_RNE, X) RISCV_FP_INT_WORD_MODES(RV64_FP_INT_RDN, X) \
  RISCV_FP_INT_WORD_MODES(RV64_FP_INT_RUP, X) RISCV_FP_INT_WORD_MODES(RV64_FP_INT_RMM, X)
#define RV64_FP_FROM_INT(X) \
  X(fcvt_s_w, 0xd0007053) X(fcvt_s_wu, 0xd0107053) \
  X(fcvt_s_l, 0xd0207053) X(fcvt_s_lu, 0xd0307053) \
  X(fcvt_d_w, 0xd2000053) X(fcvt_d_wu, 0xd2100053) \
  X(fcvt_d_l, 0xd2207053) X(fcvt_d_lu, 0xd2307053)
#define RV64_FP_CONVERT(X) X(fcvt_d_s, 0x42000053) X(fcvt_s_d, 0x40107053)
// Integer-to-FP bit copies do not round or set FP flags.
#define RV64_FP_MOVE_FROM_INT(X) X(fmv_w_x, 0xf0000053) X(fmv_d_x, 0xf2000053)
#define RV64_FP_MOVE_TO_INT(X) X(fmv_x_w, 0xe0000053) X(fmv_x_d, 0xe2000053)
#define RV64_FP_MOVES(X) RV64_FP_MOVE_FROM_INT(X) RV64_FP_MOVE_TO_INT(X)
#define RV64_FP_NEGATE(X) X(fsgnjn_s, 0x20001053) X(fsgnjn_d, 0x22001053)
#define RV64_FP_CONVERSIONS(X) RV64_FP_FROM_INT(X) RV64_FP_TO_INT(X) RV64_FP_CONVERT(X)
// F/D memory uses the same offset encodings as the integer forms.
#define RV64_FP_LOAD(X) X(flw, 0x00002007) X(fld, 0x00003007)
#define RV64_FP_STORE(X) X(fsw, 0x00002027) X(fsd, 0x00003027)
#define RV64_FP_MEMORY(X) RV64_FP_LOAD(X) RV64_FP_STORE(X)
// Relocated forms of the same real instructions. The low operand names
// the label on the AUIPC that owns the high relocation.
#define RV64_PCREL_HI(X) X(auipc_pcrel, 0x00000017) X(auipc_got, 0x00000017)
#define RISCV_PCREL_ADD(X) X(addi_pcrel, 0x00000013)
#define RV64_PCREL_LOAD(X) X(ld_pcrel, 0x00003003)
#define RV32_PCREL_LOAD(X) X(lw_pcrel, 0x00002003)
#define RV64_PCREL_LO(X) RISCV_PCREL_ADD(X) RV64_PCREL_LOAD(X)
#define RV64_IM_OPS(X) RV64_REAL_OPS(X) RV64_DUMMY_OPS(X) RV64_SIMULATED_OPS(X) \
  RV64_PCREL_HI(X) RV64_PCREL_LO(X)
// Common base instructions are inherited by the RV64 subsets.
#define RISCV_BASE_OPS(X) RISCV_BASE_R(X) RISCV_BASE_I(X) RV64_SHIFT6(X) \
  RISCV_SIGNED_LOAD(X) RISCV_NARROW_UNSIGNED_LOAD(X) RISCV_BASE_STORE(X) \
  RV64_BRANCH(X) RV64_U(X) RV64_J(X) RV64_JR(X) RV64_FIXED(X) \
  RV64_DUMMY_OPS(X) RV64_SIMULATED_OPS(X) RV64_PCREL_HI(X) RISCV_PCREL_ADD(X) \
  RV32_PCREL_LOAD(X) RV64_LINK_TRANSFERS(X)
#define RV64_I_EXTRA_OPS(X) RV64_WORD_R(X) RV64_WORD_I(X) \
  RV64_SHIFT5(X) RV64_DOUBLE_LOAD(X) RV64_UNSIGNED_WORD_LOAD(X) \
  RV64_DOUBLE_STORE(X) RV64_PCREL_LOAD(X)

// Each RVV configuration fixes SEW, LMUL=1 and agnostic register policies.
#define RV64_VSET(X) X(vsetvli_e32m1, 0x0d007057)
#define RV64_VLOAD(X) X(vle32_v, 0x02006007)
#define RV64_VSTORE(X) X(vse32_v, 0x02006027)
#define RV64_VADD(X) X(vadd_vv, 0x02000057)
// Masked operations clear vm. Their v0 operand has no register field.
#define RV64_VMASK(X) X(vmsne_vi_zero, 0x66003057)
#define RV64_VLOAD_MASKED(X) X(vle32_v_masked, 0x00006007)
#define RV64_VSTORE_MASKED(X) X(vse32_v_masked, 0x00006027)
#define RV64_VADD_MASKED(X) X(vadd_vv_masked, 0x00000057)
// E64 needs its own configuration and memory encodings. Add and compare
// use SEW from vtype, so they share the existing TOPs.
#define RV64_VSET64(X) X(vsetvli_e64m1, 0x0d807057)
#define RV64_VLOAD64(X) X(vle64_v, 0x02007007)
#define RV64_VSTORE64(X) X(vse64_v, 0x02007027)
#define RV64_VLOAD64_MASKED(X) X(vle64_v_masked, 0x00007007)
#define RV64_VSTORE64_MASKED(X) X(vse64_v_masked, 0x00007027)
#define RV64_VECTOR(X) RV64_VSET(X) RV64_VLOAD(X) RV64_VSTORE(X) RV64_VADD(X) \
  RV64_VMASK(X) RV64_VLOAD_MASKED(X) RV64_VSTORE_MASKED(X) RV64_VADD_MASKED(X) \
  RV64_VSET64(X) RV64_VLOAD64(X) RV64_VSTORE64(X) RV64_VLOAD64_MASKED(X) RV64_VSTORE64_MASKED(X)
// CG calls define a link register. The return reads the link register and
// encodes rd=x0 and an immediate of zero.
#define RV64_CALL_DIRECT(X) X(jal_call, 0x0000006f)
#define RV64_CALL_INDIRECT(X) X(jalr_call, 0x00000067)
#define RV64_RETURN(X) X(ret, 0x00000067)
// Late assembly transfers use the psABI millicode convention. The assembler
// expands each to a relocatable AUIPC/JALR pair and the linker may relax it.
#define RV64_FRAME_HELPERS(X) X(save_gprs, 0x00000297) X(restore_gprs, 0x00000317)
#define RV64_LINK_TRANSFERS(X) RV64_CALL_DIRECT(X) RV64_CALL_INDIRECT(X) RV64_RETURN(X) \
  RV64_FRAME_HELPERS(X)
// Cache block operations use rs1, with rd fixed at zero. Prefetch offsets
// encode their upper seven bits and require the low five bits to be zero.
#define RV64_ZICBOM(X) \
  X(cbo_inval, 0x0000200f) X(cbo_clean, 0x0010200f) X(cbo_flush, 0x0020200f)
#define RV64_ZICBOZ(X) X(cbo_zero, 0x0040200f)
#define RV64_ZICBOP(X) \
  X(prefetch_i, 0x00006013) X(prefetch_r, 0x00106013) X(prefetch_w, 0x00306013)
#define RV64_CACHE_BLOCK(X) RV64_ZICBOM(X) RV64_ZICBOZ(X)

#define RISCV_ZBKB_PACK(X) X(pack, 0x08004033) X(packh, 0x08007033)
#define RV64_ZBKB_PACK(X) RISCV_ZBKB_PACK(X) X(packw, 0x0800403b)

#define RV64_ZBB_CTZ(X) X(ctz, 0x60101013) X(ctzw, 0x6010101b)

#define RV64_ALL_OPS(X) RV64_IM_OPS(X) RV64_ATOMIC(X) RV64_LR(X) RV64_SC(X) \
  RV64_FENCE(X) RV64_ATOMIC_PSEUDOS(X) RV64_FP(X) RV64_VECTOR(X) RV64_FP_MEMORY(X) RV64_FP_COMPARE(X) \
  RV64_FP_CONVERSIONS(X) RV64_FP_MOVES(X) RV64_FP_NEGATE(X) RV64_LINK_TRANSFERS(X) \
  RV64_CACHE_BLOCK(X) RV64_ZICBOP(X) RV64_ZBB_CTZ(X) RV32_PCREL_LOAD(X)
#define RV64_TOP(name, bits) TOP_##name,

#endif

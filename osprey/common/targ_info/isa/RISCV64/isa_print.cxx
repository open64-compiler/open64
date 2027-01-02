// Generate assembly printer forms for the RV64 scalar and vector TOPs.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include "topcode.h"
#include "isa_print_gen.h"
#include "rv64_ops.h"
#include "corev_ops.h"

// TOP identifiers use underscores where the assembler expects dots.
static const char *RV64_Asm_Name(TOP top)
{
  switch (top) {
#define CORE_V_ASM(name, bits) case TOP_cv_##name: return "cv." #name;
    XCVALU_OPS(CORE_V_ASM)
    XCVMAC_OPS(CORE_V_ASM)
    XCVELW_OPS(CORE_V_ASM)
#undef CORE_V_ASM
    case TOP_jal_call: return "jal";
    case TOP_auipc_pcrel: case TOP_auipc_got: return "auipc";
    case TOP_addi_pcrel: return "addi";
    case TOP_ld_pcrel: return "ld";
    case TOP_lw_pcrel: return "lw";
    case TOP_save_gprs: return "call";
    case TOP_restore_gprs: return "tail";
    case TOP_jalr_call:
    case TOP_ret: return "jalr";
    case TOP_pause_raw: return ".insn 4, 0x0100000f";
    // LLVM dropped the legacy URET mnemonic. Keep the instruction in .text.
    case TOP_uret: return ".insn 4, 0x00200073 # uret";
#define RV64_AMO_ASM(op, width) \
    case TOP_##op##_##width: return #op "." #width; \
    case TOP_##op##_##width##_aq: return #op "." #width ".aq"; \
    case TOP_##op##_##width##_rl: return #op "." #width ".rl"; \
    case TOP_##op##_##width##_aqrl: return #op "." #width ".aqrl";
#define RV64_AMO_ASM_FOR(unused, op, bits) RV64_AMO_ASM(op, w) RV64_AMO_ASM(op, d)
    RV64_RMW_FUNCTIONS(RV64_AMO_ASM_FOR, unused)
#undef RV64_AMO_ASM_FOR
#undef RV64_AMO_ASM
    case TOP_lr_w: return "lr.w";
    case TOP_lr_w_aq: return "lr.w.aq";
    case TOP_lr_w_aqrl: return "lr.w.aqrl";
    case TOP_lr_d: return "lr.d";
    case TOP_lr_d_aq: return "lr.d.aq";
    case TOP_lr_d_aqrl: return "lr.d.aqrl";
    case TOP_sc_w: return "sc.w";
    case TOP_sc_w_rl: return "sc.w.rl";
    case TOP_sc_d: return "sc.d";
    case TOP_sc_d_rl: return "sc.d.rl";
    case TOP_fence_rw_rw: return "fence rw,rw";
    case TOP_fence_r_rw: return "fence r,rw";
    case TOP_fence_rw_w: return "fence rw,w";
    case TOP_fence_tso: return "fence.tso";
    case TOP_cbo_inval: return "cbo.inval";
    case TOP_cbo_clean: return "cbo.clean";
    case TOP_cbo_flush: return "cbo.flush";
    case TOP_cbo_zero: return "cbo.zero";
    case TOP_prefetch_i: return "prefetch.i";
    case TOP_prefetch_r: return "prefetch.r";
    case TOP_prefetch_w: return "prefetch.w";
    case TOP_fadd_s: return "fadd.s";
    case TOP_fadd_d: return "fadd.d";
    case TOP_fsub_s: return "fsub.s";
    case TOP_fsub_d: return "fsub.d";
    case TOP_fmul_s: return "fmul.s";
    case TOP_fmul_d: return "fmul.d";
    case TOP_fdiv_s: return "fdiv.s";
    case TOP_fdiv_d: return "fdiv.d";
    case TOP_fmin_s: return "fmin.s";
    case TOP_fmax_s: return "fmax.s";
    case TOP_fmin_d: return "fmin.d";
    case TOP_fmax_d: return "fmax.d";
    case TOP_fsgnj_s: return "fsgnj.s";
    case TOP_fsgnj_d: return "fsgnj.d";
    case TOP_feq_s: return "feq.s";
    case TOP_flt_s: return "flt.s";
    case TOP_fle_s: return "fle.s";
    case TOP_feq_d: return "feq.d";
    case TOP_flt_d: return "flt.d";
    case TOP_fle_d: return "fle.d";
    case TOP_fmv_w_x: return "fmv.w.x";
    case TOP_fmv_d_x: return "fmv.d.x";
    case TOP_fmv_x_w: return "fmv.x.w";
    case TOP_fmv_x_d: return "fmv.x.d";
    case TOP_fsgnjn_s: return "fsgnjn.s";
    case TOP_fsgnjn_d: return "fsgnjn.d";
    case TOP_fcvt_s_w: return "fcvt.s.w";
    case TOP_fcvt_s_wu: return "fcvt.s.wu";
    case TOP_fcvt_s_l: return "fcvt.s.l";
    case TOP_fcvt_s_lu: return "fcvt.s.lu";
    case TOP_fcvt_d_w: return "fcvt.d.w";
    case TOP_fcvt_d_wu: return "fcvt.d.wu";
    case TOP_fcvt_d_l: return "fcvt.d.l";
    case TOP_fcvt_d_lu: return "fcvt.d.lu";
#define RV64_FP_INT_ASM_NAME(unused, op, dst, src, bits) \
    case TOP_fcvt_##op: case TOP_fcvt_##op##_rne: case TOP_fcvt_##op##_rdn: \
    case TOP_fcvt_##op##_rup: case TOP_fcvt_##op##_rmm: case TOP_fcvt_##op##_dyn: return "fcvt." #dst "." #src;
    RV64_FP_INT_MODES(RV64_FP_INT_ASM_NAME, unused)
#undef RV64_FP_INT_ASM_NAME
    case TOP_fcvt_d_s: return "fcvt.d.s";
    case TOP_fcvt_s_d: return "fcvt.s.d";
    case TOP_vsetvli_e32m1:
    case TOP_vsetvli_e64m1: return "vsetvli";
    case TOP_vle32_v:
    case TOP_vle32_v_masked: return "vle32.v";
    case TOP_vse32_v:
    case TOP_vse32_v_masked: return "vse32.v";
    case TOP_vle64_v:
    case TOP_vle64_v_masked: return "vle64.v";
    case TOP_vse64_v:
    case TOP_vse64_v_masked: return "vse64.v";
    case TOP_vadd_vv:
    case TOP_vadd_vv_masked: return "vadd.vv";
    case TOP_vmsne_vi_zero: return "vmsne.vi";
    default: return TOP_Name(top);
  }
}

// Generate assembly spellings, including the explicit encoded mask qualifier.
int main()
{
  ISA_Print_Begin("RISCV64");
  // Shared emitter syntax hooks. RV64 has neither predicated instructions
  // nor scheduled instruction groups.
  Define_Macro("PREDICATE", "%s");
  Define_Macro("END_GROUP", "");
  Set_AsmName_Func(RV64_Asm_Name);

  ISA_PRINT_TYPE alu = ISA_Print_Type_Create("alu", "%s %s,%s,%s");
  Name();
  Result(0);
  Operand(0);
  Operand(1);
  Instruction_Print_Group(alu, RV64_R(RV64_TOP) RV64_ZBKB_PACK(RV64_TOP) RV64_FP(RV64_TOP) RV64_FP_COMPARE(RV64_TOP)
                          RV64_FP_NEGATE(RV64_TOP) RV64_I(RV64_TOP) TOP_vadd_vv,
                          RV64_SHIFT6(RV64_TOP) RV64_SHIFT5(RV64_TOP)
                          XCVALU_BINARY(CORE_V_TOP) XCVALU_CLIP_IMMEDIATE(CORE_V_TOP)
                          XCVALU_NORMALIZE_REGISTER(CORE_V_TOP) XCVMAC_REGISTER(CORE_V_TOP)
                          TOP_UNDEFINED);

  ISA_PRINT_TYPE unary = ISA_Print_Type_Create("unary register operation", "%s %s,%s");
  Name();
  Result(0);
  Operand(0);
  Instruction_Print_Group(unary, RV64_FP_FROM_INT(RV64_TOP) RV64_FP_CONVERT(RV64_TOP)
                          RV64_FP_MOVES(RV64_TOP) RV64_ZBB_CTZ(RV64_TOP)
                          XCVALU_UNARY(CORE_V_TOP) TOP_UNDEFINED);

  ISA_PRINT_TYPE corev_normalize = ISA_Print_Type_Create("CORE-V normalize", "%s %s,%s,%s,%s");
  Name();
  Result(0);
  Operand(0);
  Operand(1);
  Operand(2);
  Instruction_Print_Group(corev_normalize, XCVALU_NORMALIZE_IMMEDIATE(CORE_V_TOP)
                          XCVMAC_MULTIPLY_IMMEDIATE(CORE_V_TOP)
                          XCVMAC_ACCUMULATE_IMMEDIATE(CORE_V_TOP) TOP_UNDEFINED);

  ISA_PRINT_TYPE truncate = ISA_Print_Type_Create("floating-point truncation", "%s %s,%s,rtz");
  Name();
  Result(0);
  Operand(0);
  Instruction_Print_Group(truncate, RV64_FP_TRUNC_INT(RV64_TOP) TOP_UNDEFINED);

#define RV64_PRINT_FP_INT_MODE(kind, form, mode) \
  ISA_PRINT_TYPE kind = ISA_Print_Type_Create("floating-point conversion " mode, "%s %s,%s," mode); \
  Name(); \
  Result(0); \
  Operand(0); \
  Instruction_Print_Group(kind, form TOP_UNDEFINED);
  RV64_PRINT_FP_INT_MODE(round_nearest, RV64_FP_INT_MODES(RV64_FP_INT_RNE, RV64_TOP), "rne")
  RV64_PRINT_FP_INT_MODE(round_down, RV64_FP_INT_MODES(RV64_FP_INT_RDN, RV64_TOP), "rdn")
  RV64_PRINT_FP_INT_MODE(round_up, RV64_FP_INT_MODES(RV64_FP_INT_RUP, RV64_TOP), "rup")
  RV64_PRINT_FP_INT_MODE(round_away, RV64_FP_INT_MODES(RV64_FP_INT_RMM, RV64_TOP), "rmm")
  RV64_PRINT_FP_INT_MODE(round_dynamic, RV64_FP_DYNAMIC_INT(RV64_TOP), "dyn")
#undef RV64_PRINT_FP_INT_MODE

  ISA_PRINT_TYPE load = ISA_Print_Type_Create("load", "%s %s,%s(%s)");
  Name();
  Result(0);
  Operand(1);
  Operand(0);
  Instruction_Print_Group(load, RV64_LOAD(RV64_TOP) RV64_FP_LOAD(RV64_TOP)
                          XCVELW_OPS(CORE_V_TOP)
                          RV64_JR(RV64_TOP) RV64_CALL_INDIRECT(RV64_TOP) TOP_UNDEFINED);

  // t0 links the prologue without destroying ra. The epilogue returns directly.
  ISA_PRINT_TYPE save = ISA_Print_Type_Create("save_gprs", "%s t0,__riscv_save_%s");
  Name();
  Operand(0);
  Instruction_Print_Group(save, TOP_save_gprs, TOP_UNDEFINED);
  ISA_PRINT_TYPE restore = ISA_Print_Type_Create("restore_gprs", "%s __riscv_restore_%s");
  Name();
  Operand(0);
  Instruction_Print_Group(restore, TOP_restore_gprs, TOP_UNDEFINED);

  ISA_PRINT_TYPE ret = ISA_Print_Type_Create("return", "%s zero,0(%s)");
  Name();
  Operand(0);
  Instruction_Print_Group(ret, TOP_ret, TOP_UNDEFINED);

  ISA_PRINT_TYPE store = ISA_Print_Type_Create("store", "%s %s,%s(%s)");
  Name();
  Operand(0);
  Operand(2);
  Operand(1);
  Instruction_Print_Group(store, RV64_STORE(RV64_TOP) RV64_FP_STORE(RV64_TOP) TOP_UNDEFINED);

  ISA_PRINT_TYPE atomic = ISA_Print_Type_Create("atomic", "%s %s,%s,(%s)");
  Name();
  Result(0);
  Operand(0);
  Operand(1);
  Instruction_Print_Group(atomic, RV64_ATOMIC(RV64_TOP) RV64_SC(RV64_TOP) TOP_UNDEFINED);

  ISA_PRINT_TYPE reservation = ISA_Print_Type_Create("load reserved", "%s %s,(%s)");
  Name();
  Result(0);
  Operand(0);
  Instruction_Print_Group(reservation, RV64_LR(RV64_TOP) TOP_UNDEFINED);

  ISA_PRINT_TYPE vector_config = ISA_Print_Type_Create("vector config", "%s %s,%s,e32,m1,ta,ma");
  Name();
  Result(0);
  Operand(0);
  Instruction_Print_Group(vector_config, TOP_vsetvli_e32m1, TOP_UNDEFINED);

  ISA_PRINT_TYPE vector_config64 = ISA_Print_Type_Create("vector config e64", "%s %s,%s,e64,m1,ta,ma");
  Name();
  Result(0);
  Operand(0);
  Instruction_Print_Group(vector_config64, TOP_vsetvli_e64m1, TOP_UNDEFINED);

  ISA_PRINT_TYPE vector_load = ISA_Print_Type_Create("vector load", "%s %s,(%s)");
  Name();
  Result(0);
  Operand(0);
  Instruction_Print_Group(vector_load, TOP_vle32_v, TOP_vle64_v, TOP_UNDEFINED);

  ISA_PRINT_TYPE vector_store = ISA_Print_Type_Create("vector store", "%s %s,(%s)");
  Name();
  Operand(0);
  Operand(1);
  Instruction_Print_Group(vector_store, TOP_vse32_v, TOP_vse64_v, TOP_UNDEFINED);

  ISA_PRINT_TYPE vector_mask = ISA_Print_Type_Create("vector nonzero predicate", "%s %s,%s,0");
  Name();
  Result(0);
  Operand(0);
  Instruction_Print_Group(vector_mask, TOP_vmsne_vi_zero, TOP_UNDEFINED);

  ISA_PRINT_TYPE masked_load = ISA_Print_Type_Create("masked vector load", "%s %s,(%s),%s.t");
  Name();
  Result(0);
  Operand(0);
  Operand(1);
  Instruction_Print_Group(masked_load, TOP_vle32_v_masked, TOP_vle64_v_masked, TOP_UNDEFINED);

  ISA_PRINT_TYPE masked_store = ISA_Print_Type_Create("masked vector store", "%s %s,(%s),%s.t");
  Name();
  Operand(0);
  Operand(1);
  Operand(2);
  Instruction_Print_Group(masked_store, TOP_vse32_v_masked, TOP_vse64_v_masked, TOP_UNDEFINED);

  ISA_PRINT_TYPE masked_alu = ISA_Print_Type_Create("masked vector ALU", "%s %s,%s,%s,%s.t");
  Name();
  Result(0);
  Operand(0);
  Operand(1);
  Operand(2);
  Instruction_Print_Group(masked_alu, TOP_vadd_vv_masked, TOP_UNDEFINED);

  ISA_PRINT_TYPE branch = ISA_Print_Type_Create("branch", "%s %s,%s,%s");
  Name();
  Operand(0);
  Operand(1);
  Operand(2);
  Instruction_Print_Group(branch, RV64_BRANCH(RV64_TOP) TOP_UNDEFINED);

  ISA_PRINT_TYPE upper_or_jump = ISA_Print_Type_Create("upper_or_jump", "%s %s,%s");
  Name();
  Result(0);
  Operand(0);
  Instruction_Print_Group(upper_or_jump, RV64_U(RV64_TOP) RV64_J(RV64_TOP)
                          RV64_CALL_DIRECT(RV64_TOP) TOP_UNDEFINED);

  ISA_PRINT_TYPE pcrel_high = ISA_Print_Type_Create("PC-relative high", "%s %s,%%pcrel_hi(%s)");
  Name();
  Result(0);
  Operand(0);
  Instruction_Print_Group(pcrel_high, TOP_auipc_pcrel, TOP_UNDEFINED);

  ISA_PRINT_TYPE got_high = ISA_Print_Type_Create("GOT high", "%s %s,%%got_pcrel_hi(%s)");
  Name();
  Result(0);
  Operand(0);
  Instruction_Print_Group(got_high, TOP_auipc_got, TOP_UNDEFINED);

  ISA_PRINT_TYPE pcrel_add = ISA_Print_Type_Create("PC-relative low add", "%s %s,%s,%%pcrel_lo(%s)");
  Name();
  Result(0);
  Operand(0);
  Operand(1);
  Instruction_Print_Group(pcrel_add, TOP_addi_pcrel, TOP_UNDEFINED);

  ISA_PRINT_TYPE pcrel_load = ISA_Print_Type_Create("PC-relative low load", "%s %s,%%pcrel_lo(%s)(%s)");
  Name();
  Result(0);
  Operand(1);
  Operand(0);
  Instruction_Print_Group(pcrel_load, TOP_ld_pcrel, TOP_lw_pcrel, TOP_UNDEFINED);

  ISA_PRINT_TYPE cache_block = ISA_Print_Type_Create("cache block management", "%s (%s)");
  Name();
  Operand(0);
  Instruction_Print_Group(cache_block, RV64_CACHE_BLOCK(RV64_TOP) TOP_UNDEFINED);

  ISA_PRINT_TYPE prefetch = ISA_Print_Type_Create("cache block prefetch", "%s %s(%s)");
  Name();
  Operand(1);
  Operand(0);
  Instruction_Print_Group(prefetch, RV64_ZICBOP(RV64_TOP) TOP_UNDEFINED);

  ISA_PRINT_TYPE fixed = ISA_Print_Type_Create("fixed", "%s");
  Name();
  Instruction_Print_Group(fixed, RV64_FIXED(RV64_TOP) RV64_FENCE(RV64_TOP) TOP_UNDEFINED);

  ISA_Print_End();
  return 0;
}

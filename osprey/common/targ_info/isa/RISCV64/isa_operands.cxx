// Describe RV64 register, address, immediate, and predicate operands.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include "topcode.h"
#include "targ_isa_lits.h"
#include "targ_isa_registers.h"
#include "isa_operands_gen.h"
#include "rv64_ops.h"
#include "corev_ops.h"

// Describe explicit operands, including mixed register classes for FP
// comparisons and dependencies on the fixed RVV predicate.
int main()
{
  ISA_Operands_Begin("RISCV64");
  const OPERAND_VALUE_TYPE gpr = ISA_Reg_Opnd_Type_Create(
    "gpr", ISA_REGISTER_CLASS_integer, ISA_REGISTER_SUBCLASS_UNDEFINED,
    64, SIGNED, INVALID);
  const OPERAND_VALUE_TYPE gpr32 = ISA_Reg_Opnd_Type_Create(
    "gpr32", ISA_REGISTER_CLASS_integer, ISA_REGISTER_SUBCLASS_UNDEFINED,
    32, SIGNED, INVALID);
  const OPERAND_VALUE_TYPE fpr = ISA_Reg_Opnd_Type_Create(
    "fpr", ISA_REGISTER_CLASS_float, ISA_REGISTER_SUBCLASS_UNDEFINED,
    64, SIGNED, INVALID);
  const OPERAND_VALUE_TYPE vr = ISA_Reg_Opnd_Type_Create(
    "vr", ISA_REGISTER_CLASS_vector, ISA_REGISTER_SUBCLASS_UNDEFINED,
    128, UNSIGNED, INVALID);
  const OPERAND_VALUE_TYPE mask = ISA_Reg_Opnd_Type_Create(
    "mask", ISA_REGISTER_CLASS_vector, ISA_REGISTER_SUBCLASS_v0,
    128, UNSIGNED, INVALID);
  const OPERAND_VALUE_TYPE simm12 =
    ISA_Lit_Opnd_Type_Create("simm12", 12, SIGNED, LC_simm12);
  const OPERAND_VALUE_TYPE shamt5 =
    ISA_Lit_Opnd_Type_Create("shamt5", 5, UNSIGNED, LC_uimm5);
  const OPERAND_VALUE_TYPE shamt6 =
    ISA_Lit_Opnd_Type_Create("shamt6", 6, UNSIGNED, LC_uimm6);
  const OPERAND_VALUE_TYPE uimm20 =
    ISA_Lit_Opnd_Type_Create("uimm20", 20, UNSIGNED, LC_uimm20);
  const OPERAND_VALUE_TYPE branch =
    ISA_Lit_Opnd_Type_Create("branch", 13, PCREL, LC_pcrel13);
  const OPERAND_VALUE_TYPE jump =
    ISA_Lit_Opnd_Type_Create("jump", 21, PCREL, LC_pcrel21);
  const OPERAND_USE_TYPE opnd1 = Create_Operand_Use("opnd1");
  const OPERAND_USE_TYPE opnd2 = Create_Operand_Use("opnd2");
  const OPERAND_USE_TYPE base = Create_Operand_Use("base");
  const OPERAND_USE_TYPE offset = Create_Operand_Use("offset");
  const OPERAND_USE_TYPE storeval = Create_Operand_Use("storeval");
  const OPERAND_USE_TYPE target = Create_Operand_Use("target");
  // Dependence analysis queries for this operand. No RV64IM TOP uses it.
  Create_Operand_Use("postincr");
  const OPERAND_USE_TYPE predicate = Create_Operand_Use("predicate");

  Instruction_Group("register ALU", RV64_R(RV64_TOP) RV64_ZBKB_PACK(RV64_TOP) TOP_UNDEFINED);
  Result(0, gpr);
  Operand(0, gpr, opnd1);
  Operand(1, gpr, opnd2);

  Instruction_Group("CORE-V unary", XCVALU_UNARY(CORE_V_TOP) TOP_UNDEFINED);
  Result(0, gpr32);
  Operand(0, gpr32, opnd1);

  Instruction_Group("CORE-V binary", XCVALU_BINARY(CORE_V_TOP) TOP_UNDEFINED);
  Result(0, gpr32);
  Operand(0, gpr32, opnd1);
  Operand(1, gpr32, opnd2);

  Instruction_Group("CORE-V clip immediate", XCVALU_CLIP_IMMEDIATE(CORE_V_TOP) TOP_UNDEFINED);
  Result(0, gpr32);
  Operand(0, gpr32, opnd1);
  Operand(1, shamt5, opnd2);

  Instruction_Group("CORE-V normalize and multiply immediate",
                    XCVALU_NORMALIZE_IMMEDIATE(CORE_V_TOP)
                    XCVMAC_MULTIPLY_IMMEDIATE(CORE_V_TOP) TOP_UNDEFINED);
  Result(0, gpr32);
  Operand(0, gpr32, opnd1);
  Operand(1, gpr32, opnd2);
  Operand(2, shamt5);

  // The last operand is the read side of rd. Only the result encodes rd.
  Instruction_Group("CORE-V read/write destination",
                    XCVALU_NORMALIZE_REGISTER(CORE_V_TOP)
                    XCVMAC_REGISTER(CORE_V_TOP) TOP_UNDEFINED);
  Result(0, gpr32);
  Operand(0, gpr32, opnd1);
  Operand(1, gpr32, opnd2);
  Operand(2, gpr32);

  Instruction_Group("CORE-V accumulate and normalize",
                    XCVMAC_ACCUMULATE_IMMEDIATE(CORE_V_TOP) TOP_UNDEFINED);
  Result(0, gpr32);
  Operand(0, gpr32, opnd1);
  Operand(1, gpr32, opnd2);
  Operand(2, shamt5);
  Operand(3, gpr32);

  Instruction_Group("integer bit count", RV64_ZBB_CTZ(RV64_TOP) TOP_UNDEFINED);
  Result(0, gpr);
  Operand(0, gpr, opnd1);

  Instruction_Group("floating-point ALU", RV64_FP(RV64_TOP) RV64_FP_NEGATE(RV64_TOP) TOP_UNDEFINED);
  Result(0, fpr);
  Operand(0, fpr, opnd1);
  Operand(1, fpr, opnd2);

  Instruction_Group("floating-point comparison", RV64_FP_COMPARE(RV64_TOP) TOP_UNDEFINED);
  Result(0, gpr);
  Operand(0, fpr, opnd1);
  Operand(1, fpr, opnd2);

  Instruction_Group("integer to floating-point", RV64_FP_FROM_INT(RV64_TOP) TOP_UNDEFINED);
  Result(0, fpr);
  Operand(0, gpr, opnd1);

  Instruction_Group("copy bits from integer to floating-point",
                    RV64_FP_MOVE_FROM_INT(RV64_TOP) TOP_UNDEFINED);
  Result(0, fpr);
  Operand(0, gpr, opnd1);

  Instruction_Group("copy bits from floating-point to integer",
                    RV64_FP_MOVE_TO_INT(RV64_TOP) TOP_UNDEFINED);
  Result(0, gpr);
  Operand(0, fpr, opnd1);

  Instruction_Group("floating-point to integer", RV64_FP_TO_INT(RV64_TOP) TOP_UNDEFINED);
  Result(0, gpr);
  Operand(0, fpr, opnd1);

  Instruction_Group("floating-point conversion", RV64_FP_CONVERT(RV64_TOP) TOP_UNDEFINED);
  Result(0, fpr);
  Operand(0, fpr, opnd1);

  // The symbolic displacement is resolved before any instruction is emitted.
  Instruction_Group("frame address", TOP_frame_addr, TOP_UNDEFINED);
  Result(0, gpr);
  Operand(0, gpr, base);
  Operand(1, simm12, offset);

  Instruction_Group("immediate ALU", RV64_I(RV64_TOP) TOP_UNDEFINED);
  Result(0, gpr);
  Operand(0, gpr, opnd1);
  Operand(1, simm12, opnd2);

  Instruction_Group("XLEN immediate shift", RV64_SHIFT6(RV64_TOP) TOP_UNDEFINED);
  Result(0, gpr);
  Operand(0, gpr, opnd1);
  Operand(1, shamt6, opnd2);

  Instruction_Group("word immediate shift", RV64_SHIFT5(RV64_TOP) TOP_UNDEFINED);
  Result(0, gpr);
  Operand(0, gpr, opnd1);
  Operand(1, shamt5, opnd2);

  Instruction_Group("CORE-V event load", XCVELW_OPS(CORE_V_TOP) TOP_UNDEFINED);
  Result(0, gpr32);
  Operand(0, gpr32, base);
  Operand(1, simm12, offset);

  Instruction_Group("load", RV64_LOAD(RV64_TOP) TOP_UNDEFINED);
  Result(0, gpr);
  Operand(0, gpr, base);
  Operand(1, simm12, offset);
  Relocatable(1);

  Instruction_Group("store", RV64_STORE(RV64_TOP) TOP_UNDEFINED);
  Operand(0, gpr, storeval);
  Operand(1, gpr, base);
  Operand(2, simm12, offset);
  Relocatable(2);

  Instruction_Group("floating-point load", RV64_FP_LOAD(RV64_TOP) TOP_UNDEFINED);
  Result(0, fpr);
  Operand(0, gpr, base);
  Operand(1, simm12, offset);
  Relocatable(1);

  Instruction_Group("floating-point store", RV64_FP_STORE(RV64_TOP) TOP_UNDEFINED);
  Operand(0, fpr, storeval);
  Operand(1, gpr, base);
  Operand(2, simm12, offset);
  Relocatable(2);

  Instruction_Group("atomic read-modify-write or store conditional",
                    RV64_ATOMIC(RV64_TOP) RV64_SC(RV64_TOP) TOP_UNDEFINED);
  Result(0, gpr);
  Operand(0, gpr, storeval);
  Operand(1, gpr, base);

  Instruction_Group("load reserved", RV64_LR(RV64_TOP) TOP_UNDEFINED);
  Result(0, gpr);
  Operand(0, gpr, base);

  Instruction_Group("vector length and type setup", TOP_vsetvli_e32m1, TOP_vsetvli_e64m1,
                    TOP_UNDEFINED);
  Result(0, gpr);
  Operand(0, gpr, opnd1);

  Instruction_Group("vector unit-stride load", TOP_vle32_v, TOP_vle64_v, TOP_UNDEFINED);
  Result(0, vr);
  Operand(0, gpr, base);

  Instruction_Group("vector unit-stride store", TOP_vse32_v, TOP_vse64_v, TOP_UNDEFINED);
  Operand(0, vr, storeval);
  Operand(1, gpr, base);

  Instruction_Group("vector register ALU", TOP_vadd_vv, TOP_UNDEFINED);
  Result(0, vr);
  Operand(0, vr, opnd1);
  Operand(1, vr, opnd2);

  Instruction_Group("vector nonzero predicate", TOP_vmsne_vi_zero, TOP_UNDEFINED);
  Result(0, mask);
  Operand(0, vr, opnd1);

  Instruction_Group("masked vector unit-stride load", TOP_vle32_v_masked, TOP_vle64_v_masked,
                    TOP_UNDEFINED);
  Result(0, vr);
  Operand(0, gpr, base);
  Operand(1, mask, predicate);

  Instruction_Group("masked vector unit-stride store", TOP_vse32_v_masked, TOP_vse64_v_masked,
                    TOP_UNDEFINED);
  Operand(0, vr, storeval);
  Operand(1, gpr, base);
  Operand(2, mask, predicate);

  Instruction_Group("masked vector register ALU", TOP_vadd_vv_masked, TOP_UNDEFINED);
  Result(0, vr);
  Operand(0, vr, opnd1);
  Operand(1, vr, opnd2);
  Operand(2, mask, predicate);

  Instruction_Group("conditional branch", RV64_BRANCH(RV64_TOP) TOP_UNDEFINED);
  Operand(0, gpr, opnd1);
  Operand(1, gpr, opnd2);
  Operand(2, branch, target);
  Relocatable(2);

  Instruction_Group("upper immediate", RV64_U(RV64_TOP) TOP_UNDEFINED);
  Result(0, gpr);
  Operand(0, uimm20, opnd1);
  Relocatable(0);

  Instruction_Group("PC-relative high address", RV64_PCREL_HI(RV64_TOP) TOP_UNDEFINED);
  Result(0, gpr);
  Operand(0, uimm20, offset);
  Relocatable(0);

  Instruction_Group("PC-relative low address", RV64_PCREL_LO(RV64_TOP) RV32_PCREL_LOAD(RV64_TOP) TOP_UNDEFINED);
  Result(0, gpr);
  Operand(0, gpr, base);
  Operand(1, simm12, offset);
  Relocatable(1);

  Instruction_Group("direct jump or call", RV64_J(RV64_TOP) RV64_CALL_DIRECT(RV64_TOP)
                    TOP_UNDEFINED);
  Result(0, gpr);
  Operand(0, jump, target);
  Relocatable(0);

  Instruction_Group("register jump or call", RV64_JR(RV64_TOP) RV64_CALL_INDIRECT(RV64_TOP)
                    TOP_UNDEFINED);
  Result(0, gpr);
  Operand(0, gpr, base);
  Operand(1, simm12, offset);
  Relocatable(1);

  // The operand is the ABI helper suffix, not a general call argument.
  Instruction_Group("integer frame helpers", RV64_FRAME_HELPERS(RV64_TOP) TOP_UNDEFINED);
  Operand(0, simm12, opnd1);

  Instruction_Group("return", TOP_ret, TOP_UNDEFINED);
  Operand(0, gpr, target);

  // The stack adjustment is a CG pseudo, expanded after its frame is known.
  Instruction_Group("stack adjustment pseudo", TOP_spadjust, TOP_UNDEFINED);
  Result(0, gpr);
  Operand(0, gpr, opnd1);
  Operand(1, simm12, opnd2);

  // Two unique results hold the observed value and the SC retry status.
  Instruction_Group("compare-exchange reservation",
                    TOP_cmpxchg_rmw_w, TOP_cmpxchg_rmw_d, TOP_UNDEFINED);
  Result(0, gpr);
  Result(1, gpr);
  Operand(0, gpr, base);
  Operand(1, gpr, opnd1);
  Operand(2, gpr, storeval);
  Operand(3, simm12, offset);

  Instruction_Group("masked compare-exchange reservation", TOP_cmpxchg_masked_w, TOP_UNDEFINED);
  Result(0, gpr);
  Result(1, gpr);
  Operand(0, gpr, base);
  Operand(1, gpr, opnd1);
  Operand(2, gpr, storeval);
  Operand(3, gpr, opnd2);
  Operand(4, simm12, offset);

  Instruction_Group("masked read-modify-write reservation", TOP_atomic_masked_rmw_w, TOP_UNDEFINED);
  Result(0, gpr);
  Result(1, gpr);
  Operand(0, gpr, base);
  Operand(1, gpr, storeval);
  Operand(2, gpr, opnd2);
  Operand(3, simm12, offset);
  Operand(4, simm12, opnd1);

  Instruction_Group("NAND reservation", TOP_atomic_nand_w, TOP_atomic_nand_d, TOP_UNDEFINED);
  Result(0, gpr);
  Result(1, gpr);
  Operand(0, gpr, base);
  Operand(1, gpr, storeval);
  Operand(2, simm12, offset);

  Instruction_Group("cache block management", RV64_CACHE_BLOCK(RV64_TOP) TOP_UNDEFINED);
  Operand(0, gpr, base);

  Instruction_Group("cache block prefetch", RV64_ZICBOP(RV64_TOP) TOP_UNDEFINED);
  Operand(0, gpr, base);
  Operand(1, simm12, offset);

  Instruction_Group("fixed and dummy", RV64_FIXED(RV64_TOP) RV64_FENCE(RV64_TOP)
                    RV64_DUMMY_OPS(RV64_TOP) RV64_FIXED_SIMULATED_OPS(RV64_TOP) TOP_UNDEFINED);
  ISA_Operands_End();
  return 0;
}

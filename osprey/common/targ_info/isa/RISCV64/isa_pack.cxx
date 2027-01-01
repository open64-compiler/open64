// Generate the RV64 fixed encodings and register-field placement.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include "topcode.h"
#include "isa_pack_gen.h"
#include "rv64_ops.h"
#include "corev_ops.h"

#define RV64_PACK(name, bits) TOP_##name, static_cast<unsigned long long>(bits),

// Generate fixed fields and operand placements for shared target-info
// consumers. Object emission and symbol relocations belong to the assembler.
int main()
{
  ISA_Pack_Begin("RISCV64", 32);

  ISA_PACK_TYPE format = ISA_Pack_Type_Create("register ALU");
  Result(0, 7, 5);
  Operand(0, 0, 15, 5);
  Operand(1, 0, 20, 5);
  Instruction_Pack_Group(format, RV64_R(RV64_PACK) RV64_ZBKB_PACK(RV64_PACK) RV64_FP(RV64_PACK)
                         RV64_FP_COMPARE(RV64_PACK) RV64_FP_NEGATE(RV64_PACK)
                         XCVALU_BINARY(CORE_V_PACK) XCVALU_NORMALIZE_REGISTER(CORE_V_PACK)
                         XCVMAC_REGISTER(CORE_V_PACK) TOP_UNDEFINED);

  format = ISA_Pack_Type_Create("unary register operation");
  Result(0, 7, 5);
  Operand(0, 0, 15, 5);
  Instruction_Pack_Group(format, RV64_FP_CONVERSIONS(RV64_PACK) RV64_FP_MOVES(RV64_PACK)
                         RV64_ZBB_CTZ(RV64_PACK) XCVALU_UNARY(CORE_V_PACK) TOP_UNDEFINED);

  format = ISA_Pack_Type_Create("CORE-V clip immediate");
  Result(0, 7, 5);
  Operand(0, 0, 15, 5);
  Operand(1, 0, 20, 5);
  Instruction_Pack_Group(format, XCVALU_CLIP_IMMEDIATE(CORE_V_PACK) TOP_UNDEFINED);

  format = ISA_Pack_Type_Create("CORE-V normalize immediate");
  Result(0, 7, 5);
  Operand(0, 0, 15, 5);
  Operand(1, 0, 20, 5);
  Operand(2, 0, 25, 5);
  Instruction_Pack_Group(format, XCVALU_NORMALIZE_IMMEDIATE(CORE_V_PACK)
                         XCVMAC_MULTIPLY_IMMEDIATE(CORE_V_PACK)
                         XCVMAC_ACCUMULATE_IMMEDIATE(CORE_V_PACK) TOP_UNDEFINED);

  format = ISA_Pack_Type_Create("immediate ALU, load and register jump");
  Result(0, 7, 5);
  Operand(0, 0, 15, 5);
  Operand(1, 0, 20, 12);
  Instruction_Pack_Group(format, RV64_I(RV64_PACK) RV64_LOAD(RV64_PACK)
                         RV64_FP_LOAD(RV64_PACK) RV64_JR(RV64_PACK)
                         RV64_CALL_INDIRECT(RV64_PACK) RV64_PCREL_LO(RV64_PACK)
                         RV32_PCREL_LOAD(RV64_PACK) XCVELW_OPS(CORE_V_PACK) TOP_UNDEFINED);

  // Assembly-only helper references have no standalone object encoding.
  format = ISA_Pack_Type_Create("frame helper");
  Operand(0, 0, 20, 4);
  Instruction_Pack_Group(format, RV64_FRAME_HELPERS(RV64_PACK) TOP_UNDEFINED);

  format = ISA_Pack_Type_Create("return");
  Operand(0, 0, 15, 5);
  Instruction_Pack_Group(format, RV64_RETURN(RV64_PACK) TOP_UNDEFINED);

  format = ISA_Pack_Type_Create("XLEN immediate shift");
  Result(0, 7, 5);
  Operand(0, 0, 15, 5);
  Operand(1, 0, 20, 6);
  Instruction_Pack_Group(format, RV64_SHIFT6(RV64_PACK) TOP_UNDEFINED);

  format = ISA_Pack_Type_Create("word immediate shift");
  Result(0, 7, 5);
  Operand(0, 0, 15, 5);
  Operand(1, 0, 20, 5);
  Instruction_Pack_Group(format, RV64_SHIFT5(RV64_PACK) TOP_UNDEFINED);

  format = ISA_Pack_Type_Create("store");
  Operand(0, 0, 20, 5);
  Operand(1, 0, 15, 5);
  Operand(2, 0, 7, 5);
  Operand(2, 5, 25, 7);
  Instruction_Pack_Group(format, RV64_STORE(RV64_PACK) RV64_FP_STORE(RV64_PACK) TOP_UNDEFINED);

  format = ISA_Pack_Type_Create("atomic read-modify-write");
  Result(0, 7, 5);
  Operand(0, 0, 20, 5);
  Operand(1, 0, 15, 5);
  Instruction_Pack_Group(format, RV64_ATOMIC(RV64_PACK) RV64_SC(RV64_PACK) TOP_UNDEFINED);

  format = ISA_Pack_Type_Create("cache block management");
  Operand(0, 0, 15, 5);
  Instruction_Pack_Group(format, RV64_CACHE_BLOCK(RV64_PACK) TOP_UNDEFINED);

  format = ISA_Pack_Type_Create("cache block prefetch");
  Operand(0, 0, 15, 5);
  Operand(1, 5, 25, 7);
  Instruction_Pack_Group(format, RV64_ZICBOP(RV64_PACK) TOP_UNDEFINED);

  format = ISA_Pack_Type_Create("load reserved");
  Result(0, 7, 5);
  Operand(0, 0, 15, 5);
  Instruction_Pack_Group(format, RV64_LR(RV64_PACK) TOP_UNDEFINED);

  format = ISA_Pack_Type_Create("vector configuration and load");
  Result(0, 7, 5);
  Operand(0, 0, 15, 5);
  Instruction_Pack_Group(format, RV64_VSET(RV64_PACK) RV64_VLOAD(RV64_PACK)
                         RV64_VLOAD_MASKED(RV64_PACK) RV64_VSET64(RV64_PACK)
                         RV64_VLOAD64(RV64_PACK) RV64_VLOAD64_MASKED(RV64_PACK) TOP_UNDEFINED);

  // Register fields are the same on masked operations. The v0 operand
  // expresses a CG dependency and is implied by the fixed vm bit.
  format = ISA_Pack_Type_Create("vector store");
  Operand(0, 0, 7, 5);
  Operand(1, 0, 15, 5);
  Instruction_Pack_Group(format, RV64_VSTORE(RV64_PACK) RV64_VSTORE_MASKED(RV64_PACK)
                         RV64_VSTORE64(RV64_PACK) RV64_VSTORE64_MASKED(RV64_PACK) TOP_UNDEFINED);

  format = ISA_Pack_Type_Create("vector register ALU");
  Result(0, 7, 5);
  Operand(0, 0, 20, 5);
  Operand(1, 0, 15, 5);
  Instruction_Pack_Group(format, RV64_VADD(RV64_PACK) RV64_VADD_MASKED(RV64_PACK)
                         TOP_UNDEFINED);

  format = ISA_Pack_Type_Create("vector nonzero predicate");
  Result(0, 7, 5);
  Operand(0, 0, 20, 5);
  Instruction_Pack_Group(format, RV64_VMASK(RV64_PACK) TOP_UNDEFINED);

  // The low bit of a branch or jump displacement is implicit.
  format = ISA_Pack_Type_Create("conditional branch");
  Operand(0, 0, 15, 5);
  Operand(1, 0, 20, 5);
  Operand(2, 1, 8, 4);
  Operand(2, 5, 25, 6);
  Operand(2, 11, 7, 1);
  Operand(2, 12, 31, 1);
  Instruction_Pack_Group(format, RV64_BRANCH(RV64_PACK) TOP_UNDEFINED);

  format = ISA_Pack_Type_Create("upper immediate");
  Result(0, 7, 5);
  Operand(0, 0, 12, 20);
  Instruction_Pack_Group(format, RV64_U(RV64_PACK) RV64_PCREL_HI(RV64_PACK) TOP_UNDEFINED);

  format = ISA_Pack_Type_Create("direct jump");
  Result(0, 7, 5);
  Operand(0, 1, 21, 10);
  Operand(0, 11, 20, 1);
  Operand(0, 12, 12, 8);
  Operand(0, 20, 31, 1);
  Instruction_Pack_Group(format, RV64_J(RV64_PACK) RV64_CALL_DIRECT(RV64_PACK) TOP_UNDEFINED);

  format = ISA_Pack_Type_Create("fixed");
  Instruction_Pack_Group(format, RV64_FIXED(RV64_PACK) RV64_FENCE(RV64_PACK) TOP_UNDEFINED);
  ISA_Pack_End();
  return 0;
}

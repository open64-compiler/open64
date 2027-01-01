// Generate membership of RISC-V TOPs in each admitted ISA profile.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include "topcode.h"
#include "isa_subset_gen.h"
#include "rv64_ops.h"
#include "corev_ops.h"

int main()
{
  ISA_Subset_Begin("RISCV64");
  // The generated membership table walks from an extension to its base ISA.
  ISA_SUBSET rv32i = ISA_Subset_Create(0, "rv32i");
  // XLEN, M and A are independent. Keep the multiply-free A branch a
  // sibling of IM and share its atomic instructions with IMA.
  ISA_SUBSET rv64i = ISA_Subset_Create(rv32i, "rv64i");
  ISA_SUBSET rv64ia = ISA_Subset_Create(rv64i, "rv64ia");
  ISA_SUBSET rv64im = ISA_Subset_Create(rv64i, "rv64im");
  ISA_SUBSET rv64ima = ISA_Subset_Create(rv64im, "rv64ima");
  ISA_SUBSET rv64gc = ISA_Subset_Create(rv64ima, "rv64gc");
  ISA_SUBSET rv64gcv = ISA_Subset_Create(rv64gc, "rv64gcv");
  ISA_SUBSET zicbom = ISA_Subset_Create(rv64gc, "rv64gc_zicbom");
  ISA_SUBSET zicbop = ISA_Subset_Create(rv64gc, "rv64gc_zicbop");
  ISA_SUBSET zicboz = ISA_Subset_Create(rv64gc, "rv64gc_zicboz");
  ISA_SUBSET zbb = ISA_Subset_Create(rv64gc, "rv64gc_zbb");
  ISA_SUBSET xcvalu = ISA_Subset_Create(rv32i, "rv32i_xcvalu");
  ISA_SUBSET xcvmac = ISA_Subset_Create(rv32i, "rv32i_xcvmac");
  ISA_SUBSET xcvelw = ISA_Subset_Create(rv32i, "rv32i_xcvelw");
  ISA_SUBSET zbkb = ISA_Subset_Create(rv64gc, "rv64gc_zbkb");
  Instruction_Group(zbkb, RV64_ZBKB_PACK(RV64_TOP) TOP_UNDEFINED);
  Instruction_Group(xcvalu, XCVALU_OPS(CORE_V_TOP) TOP_UNDEFINED);
  Instruction_Group(xcvmac, XCVMAC_OPS(CORE_V_TOP) TOP_UNDEFINED);
  Instruction_Group(xcvelw, XCVELW_OPS(CORE_V_TOP) TOP_UNDEFINED);
  Instruction_Group(zbb, RV64_ZBB_CTZ(RV64_TOP) TOP_UNDEFINED);
  Instruction_Group(zicbom, RV64_ZICBOM(RV64_TOP) TOP_UNDEFINED);
  Instruction_Group(zicbop, RV64_ZICBOP(RV64_TOP) TOP_UNDEFINED);
  Instruction_Group(zicboz, RV64_ZICBOZ(RV64_TOP) TOP_UNDEFINED);
  Instruction_Group(rv32i, RISCV_BASE_OPS(RV64_TOP) TOP_UNDEFINED);
  Instruction_Group(rv64i, RV64_I_EXTRA_OPS(RV64_TOP) TOP_UNDEFINED);
  Instruction_Group(rv64im, RV64_M_R(RV64_TOP) TOP_UNDEFINED);
  Instruction_Group(rv64ima, RV64_ATOMIC(RV64_TOP) RV64_LR(RV64_TOP) RV64_SC(RV64_TOP)
                    RV64_FENCE(RV64_TOP) RV64_ATOMIC_PSEUDOS(RV64_TOP) TOP_UNDEFINED);
  Instruction_Group_Additional(rv64ia, RV64_ATOMIC(RV64_TOP) RV64_LR(RV64_TOP) RV64_SC(RV64_TOP)
      RV64_FENCE(RV64_TOP) RV64_ATOMIC_PSEUDOS(RV64_TOP) TOP_UNDEFINED);
  Instruction_Group(rv64gc, RV64_FP(RV64_TOP) RV64_FP_COMPARE(RV64_TOP)
                    RV64_FP_MEMORY(RV64_TOP) RV64_FP_CONVERSIONS(RV64_TOP)
                    RV64_FP_MOVES(RV64_TOP) RV64_FP_NEGATE(RV64_TOP) TOP_UNDEFINED);
  Instruction_Group(rv64gcv, RV64_VECTOR(RV64_TOP) TOP_UNDEFINED);
  // RV32 profiles inherit the base integer TOPs with a 32-bit GPR class.
  // Reuse only instructions that are valid on both XLENs.
  ISA_SUBSET rv32imac = ISA_Subset_Create(rv32i, "rv32imac");
  ISA_SUBSET rv32gc = ISA_Subset_Create(rv32imac, "rv32gc");
  ISA_SUBSET rv32zicbom = ISA_Subset_Create(rv32gc, "rv32gc_zicbom");
  ISA_SUBSET rv32zicbop = ISA_Subset_Create(rv32gc, "rv32gc_zicbop");
  ISA_SUBSET rv32zicboz = ISA_Subset_Create(rv32gc, "rv32gc_zicboz");
  ISA_SUBSET rv32zbkb = ISA_Subset_Create(rv32gc, "rv32gc_zbkb");
  Instruction_Group_Additional(rv32imac, RISCV_M_R(RV64_TOP)
      RV64_ATOMIC_WORD(RV64_TOP) TOP_lr_w, TOP_lr_w_aq, TOP_lr_w_aqrl,
      TOP_sc_w, TOP_sc_w_rl, RV64_FENCE(RV64_TOP)
      TOP_cmpxchg_rmw_w, TOP_cmpxchg_masked_w, TOP_atomic_masked_rmw_w,
      TOP_atomic_nand_w, TOP_UNDEFINED);
  Instruction_Group_Additional(rv32gc, RV64_FP(RV64_TOP)
      RV64_FP_COMPARE(RV64_TOP) RV64_FP_MEMORY(RV64_TOP)
      RV64_FP_NEGATE(RV64_TOP) RV64_FP_CONVERT(RV64_TOP)
      RISCV_FP_TO_INT_WORD(RV64_TOP) TOP_fmv_w_x, TOP_fmv_x_w,
      TOP_fcvt_s_w, TOP_fcvt_s_wu, TOP_fcvt_d_w, TOP_fcvt_d_wu,
      TOP_UNDEFINED);
  Instruction_Group_Additional(rv32zicbom, RV64_ZICBOM(RV64_TOP) TOP_UNDEFINED);
  Instruction_Group_Additional(rv32zicbop, RV64_ZICBOP(RV64_TOP) TOP_UNDEFINED);
  Instruction_Group_Additional(rv32zicboz, RV64_ZICBOZ(RV64_TOP) TOP_UNDEFINED);
  Instruction_Group_Additional(rv32zbkb, RISCV_ZBKB_PACK(RV64_TOP) TOP_UNDEFINED);
  ISA_Subset_End();
  return 0;
}

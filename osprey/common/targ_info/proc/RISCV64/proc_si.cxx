// Generate conservative scheduling information for the generic RV64 processor.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include "topcode.h"
#include "targ_isa_subset.h"
#include "si_gen.h"
#include "rv64_ops.h"
#include "corev_ops.h"

// Describe a one-issue scheduling model for each scalar CORE-V subset.
// Machine uses the subset to validate scheduling coverage. XCVelw has a
// structural issue entry. The Event Unit controls its completion time.
static void Describe_CORE_V_Machine(const char *name, ISA_SUBSET subset)
{
  Machine(name, subset);
  RESOURCE issue = RESOURCE_Create("issue", 1);
  Instruction_Group("base integer", RISCV_BASE_OPS(RV64_TOP) TOP_UNDEFINED);
  Any_Operand_Access_Time(0);
  Any_Result_Available_Time(1);
  Resource_Requirement(issue, 0);

  if (subset == ISA_SUBSET_rv32i_xcvalu) {
    Instruction_Group("scalar XCValu", XCVALU_OPS(CORE_V_TOP) TOP_UNDEFINED);
  } else if (subset == ISA_SUBSET_rv32i_xcvmac) {
    Instruction_Group("scalar XCVmac", XCVMAC_OPS(CORE_V_TOP) TOP_UNDEFINED);
  } else {
    Instruction_Group("scalar XCVelw", XCVELW_OPS(CORE_V_TOP) TOP_UNDEFINED);
  }
  Any_Operand_Access_Time(0);
  Any_Result_Available_Time(1);
  Resource_Requirement(issue, 0);
  Machine_Done();
}

// Use the same conservative model for the baseline, Zbkb and Zicbop. The
// selected subset determines which TOPs receive active scheduling rows.
static void Describe_Generic_Machine(const char *name, ISA_SUBSET subset)
{
  Machine(name, subset);
  RESOURCE issue = RESOURCE_Create("issue", 1);
  Instruction_Group("scalar", RV64_REAL_OPS(RV64_TOP) RV64_PCREL_HI(RV64_TOP) RV64_PCREL_LO(RV64_TOP)
                    RV32_PCREL_LOAD(RV64_TOP)
                    RV64_ATOMIC(RV64_TOP) RV64_LR(RV64_TOP) RV64_SC(RV64_TOP)
                    RV64_FENCE(RV64_TOP) RV64_FP(RV64_TOP) RV64_FP_COMPARE(RV64_TOP)
                    RV64_CACHE_BLOCK(RV64_TOP) RV64_ZICBOP(RV64_TOP) RV64_ZBKB_PACK(RV64_TOP)
                    RV64_FP_MEMORY(RV64_TOP) RV64_VECTOR(RV64_TOP) RV64_SIMULATED_OPS(RV64_TOP)
                    RV64_FP_CONVERSIONS(RV64_TOP) RV64_FP_MOVES(RV64_TOP) RV64_FP_NEGATE(RV64_TOP)
                    RV64_LINK_TRANSFERS(RV64_TOP)
                    TOP_UNDEFINED);
  Any_Operand_Access_Time(0);
  Any_Result_Available_Time(1);
  Resource_Requirement(issue, 0);

  // Schedule each late reservation as a unit. The last instruction is
  // the tagged continuation, and retries stay inside the same pseudo.
  Instruction_Group("native compare-exchange", TOP_cmpxchg_rmw_w, TOP_cmpxchg_rmw_d, TOP_UNDEFINED);
  Any_Operand_Access_Time(0);
  Any_Result_Available_Time(5);
  for (int cycle = 0; cycle < 5; ++cycle)
    Resource_Requirement(issue, cycle);

  Instruction_Group("word and doubleword NAND", TOP_atomic_nand_w, TOP_atomic_nand_d, TOP_UNDEFINED);
  Any_Operand_Access_Time(0);
  Any_Result_Available_Time(5);
  for (int cycle = 0; cycle < 5; ++cycle)
    Resource_Requirement(issue, cycle);

  // The longest masked arithmetic window is NAND, with two update OPs.
  Instruction_Group("masked read-modify-write", TOP_atomic_masked_rmw_w, TOP_UNDEFINED);
  Any_Operand_Access_Time(0);
  Any_Result_Available_Time(8);
  for (int cycle = 0; cycle < 8; ++cycle)
    Resource_Requirement(issue, cycle);

  Instruction_Group("masked compare-exchange", TOP_cmpxchg_masked_w, TOP_UNDEFINED);
  Any_Operand_Access_Time(0);
  Any_Result_Available_Time(9);
  for (int cycle = 0; cycle < 9; ++cycle)
    Resource_Requirement(issue, cycle);

  Machine_Done();
}

int main()
{
  Targ_SI();
  Describe_Generic_Machine("generic", ISA_SUBSET_rv64gcv);
  Describe_CORE_V_Machine("generic_xcvalu", ISA_SUBSET_rv32i_xcvalu);
  Describe_CORE_V_Machine("generic_xcvmac", ISA_SUBSET_rv32i_xcvmac);
  Describe_CORE_V_Machine("generic_xcvelw", ISA_SUBSET_rv32i_xcvelw);
  Describe_Generic_Machine("generic_zbkb", ISA_SUBSET_rv64gc_zbkb);
  // Zicbop is a sibling of the baseline scheduling subset. Its prefetch
  // TOPs need their own active rows in the shared one-issue model.
  Describe_Generic_Machine("generic_zicbop", ISA_SUBSET_rv64gc_zicbop);
  Targ_SI_Done("targ_si");
  return 0;
}

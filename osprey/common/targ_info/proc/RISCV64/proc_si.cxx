// Generate conservative scheduling information for the generic RV64 processor.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include "topcode.h"
#include "targ_isa_subset.h"
#include "si_gen.h"
#include "rv64_ops.h"

int main()
{
  // The initial one-issue model provides structural scheduling information
  // for shared target initialization. A future selected processor supplies
  // measured resource and latency data.
  Targ_SI();
  // All ISA selections use the same generic processor. The larger
  // subset supplies scheduling rows for all admitted instructions.
  Machine("generic", ISA_SUBSET_rv64gcv);
  RESOURCE issue = RESOURCE_Create("issue", 1);
  Instruction_Group("scalar", RV64_REAL_OPS(RV64_TOP)
                    RV64_ATOMIC(RV64_TOP) RV64_LR(RV64_TOP) RV64_SC(RV64_TOP)
                    RV64_FENCE(RV64_TOP) RV64_FP(RV64_TOP) RV64_FP_COMPARE(RV64_TOP)
                    RV64_FP_MEMORY(RV64_TOP) RV64_VECTOR(RV64_TOP) RV64_SIMULATED_OPS(RV64_TOP)
                    RV64_FP_CONVERSIONS(RV64_TOP) RV64_FP_NEGATE(RV64_TOP)
                    TOP_UNDEFINED);
  Any_Operand_Access_Time(0);
  Any_Result_Available_Time(1);
  Resource_Requirement(issue, 0);

  // A PC-relative address owns its adjacent instruction pair.
  Instruction_Group("PC-relative address", RV64_ADDRESS_PSEUDOS(RV64_TOP) TOP_UNDEFINED);
  Any_Operand_Access_Time(0);
  Any_Result_Available_Time(2);
  Resource_Requirement(issue, 0);
  Resource_Requirement(issue, 1);

  // A reservation attempt expands to at most five instructions. A retry
  // stays inside the pseudo and has no scheduling boundary.
  Instruction_Group("reservation loop", RV64_DIRECT_RESERVATION_PSEUDOS(RV64_TOP) TOP_UNDEFINED);
  Any_Operand_Access_Time(0);
  Any_Result_Available_Time(5);
  for (int cycle = 0; cycle < 5; ++cycle)
    Resource_Requirement(issue, cycle);
  // The masked NAND and CAS attempts expand to at most eight instructions.
  Instruction_Group("masked reservation loop", RV64_MASKED_RESERVATION_PSEUDOS(RV64_TOP) TOP_UNDEFINED);
  Any_Operand_Access_Time(0);
  Any_Result_Available_Time(8);
  for (int cycle = 0; cycle < 8; ++cycle)
    Resource_Requirement(issue, cycle);
  Machine_Done();
  Targ_SI_Done("targ_si");
  return 0;
}

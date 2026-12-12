// Supply the RV64 hazard table used by generated target information.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include "topcode.h"
#include "targ_isa_subset.h"
#include "isa_hazards_gen.h"

int main()
{
  ISA_Hazards_Begin("RISCV64");
  Hazard_Create("result");
  Hazard_Create("operand");
  Hazard_Create("errata");
  ISA_Hazards_End();
  return 0;
}

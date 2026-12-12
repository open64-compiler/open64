// Generate the enum interface required by the RV64 ISA tables.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include "isa_enums_gen.h"

int main()
{
  ISA_Enums_Begin();
  ISA_Enums_End();
  return 0;
}

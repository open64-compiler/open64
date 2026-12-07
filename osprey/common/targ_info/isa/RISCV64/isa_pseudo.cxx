// Provide the RV64 pseudo-instruction table interface.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include "topcode.h"
#include "isa_pseudo_gen.h"

int main()
{
  ISA_Pseudo_Begin("RISCV64");
  ISA_Pseudo_End();
  return 0;
}

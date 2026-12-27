// Declare the generic processor for RV64 target-info generation.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include <stddef.h>
#include "proc_gen.h"

int main()
{
  PROC_Create("RISCV64", "generic", "generic_xcvalu", "generic_xcvmac", "generic_xcvelw",
              "generic_zbkb", "generic_zicbop", NULL);
  return 0;
}

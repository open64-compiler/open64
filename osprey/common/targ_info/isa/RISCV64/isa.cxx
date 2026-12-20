// Generate the RV64 TOP names from the shared target instruction list.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include <stddef.h>
#include "isa_gen.h"
#include "rv64_ops.h"
#include "corev_ops.h"

int main()
{
#define RV64_NAME(name, bits) #name,
  ISA_Create("RISCV64", RV64_ALL_OPS(RV64_NAME) XCVALU_OPS(CORE_V_ISA) XCVMAC_OPS(CORE_V_ISA)
             XCVELW_OPS(CORE_V_ISA) RV64_ZBKB_PACK(RV64_NAME) NULL);
#undef RV64_NAME
  return 0;
}

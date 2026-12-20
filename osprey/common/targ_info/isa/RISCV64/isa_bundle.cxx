// Describe RV64 instruction grouping for the generated target tables.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include <stddef.h>
#include "topcode.h"
#include "isa_bundle_gen.h"
#include "rv64_ops.h"

int main()
{
  // A single 32-bit slot models instruction width, not hardware bundling.
  ISA_Bundle_Begin("RISCV64", 32);
  ISA_Bundle_Pack_Create(ISA_Bundle_Pack_Little_Endian);
  Pack_Slot(0, 0, 0, 32);
  ISA_EXEC_UNIT_TYPE scalar = ISA_Exec_Unit_Type_Create("scalar", NULL);
  Instruction_Exec_Unit_Group(scalar, RV64_ALL_OPS(RV64_TOP) RV64_ZBKB_PACK(RV64_TOP) TOP_UNDEFINED);
  ISA_Bundle_Type_Create("scalar", "", 1);
  Slot(0, scalar);
  ISA_Bundle_End();
  return 0;
}

// Describe generic RV64 processor properties for shared target queries.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include "targ_proc.h"
#include "proc_properties_gen.h"

int main()
{
  PROC_Properties_Begin("RISCV64");
  PROC_Property_Create("has_branch_delay_slot");
  PROC_Property_Create("has_same_cycle_branch_shadow");
  PROC_Property_Create("is_out_of_order");
  PROC_Property_Create("is_superscalar");
  PROC_Property_Create("has_bundles");
  PROC_Property_Create("has_delayed_exception");
  PROC_Property_Create("has_fast_recip");
  PROC_Properties_End();
  return 0;
}

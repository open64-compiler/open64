// Generate RV64 register files and the fixed vector predicate subclass.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include <stddef.h>
#include "isa_registers_gen.h"
#include "targ_isa_subset.h"

// Provide stable register-class indices for all profiles. Scalar profiles
// use a v0 placeholder for the common tables. The V bank uses the minimum
// supported register size as allocator metadata without fixing hardware VL.
// The predicate subclass constrains masked OPs to the architectural v0.
int main()
{
  ISA_Registers_Begin("RISCV64");
  const int profiles = (1 << ISA_SUBSET_rv64im) | (1 << ISA_SUBSET_rv64ima) |
                       (1 << ISA_SUBSET_rv64gc);
  const int vector_profile = 1 << ISA_SUBSET_rv64gcv;
  const ISA_REGISTER_CLASS gpr = ISA_Register_Class_Create("integer", 64, true, false);
  const ISA_REGISTER_CLASS fpr = ISA_Register_Class_Create("float", 64, true, false);
  const ISA_REGISTER_CLASS vr = ISA_Register_Class_Create("vector", 128, true, false);
  ISA_Register_Set(gpr, 0, 31, "x%d", NULL, profiles | vector_profile);
  ISA_Register_Set(fpr, 0, 31, "f%d", NULL, profiles | vector_profile);
  ISA_Register_Set(vr, 0, 0, "v%d", NULL, profiles);
  ISA_Register_Set(vr, 0, 31, "v%d", NULL, vector_profile);
  const int mask_reg[] = {0};
  ISA_Register_Subclass_Create("v0", vr, 1, mask_reg, NULL);
  ISA_Registers_End();
  return 0;
}

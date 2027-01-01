// Generate RISC-V register files and the fixed vector predicate subclass.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include <stddef.h>
#include "isa_registers_gen.h"
#include "targ_isa_subset.h"

// Provide stable register-class indices for all profiles. An unavailable
// register bank has one placeholder, which common CG excludes from allocation.
// The V bank uses its minimum size as metadata without fixing hardware VL.
// The predicate subclass constrains masked OPs to the architectural v0.
int main()
{
  ISA_Registers_Begin("RISCV64");
  const int ilp32_profile = (1 << ISA_SUBSET_rv32i) |
      (1 << ISA_SUBSET_rv32i_xcvalu) | (1 << ISA_SUBSET_rv32i_xcvmac) |
      (1 << ISA_SUBSET_rv32i_xcvelw);
  const int rv32_fd_profiles = (1 << ISA_SUBSET_rv32gc) |
      (1 << ISA_SUBSET_rv32gc_zicbom) | (1 << ISA_SUBSET_rv32gc_zicbop) |
      (1 << ISA_SUBSET_rv32gc_zicboz) | (1 << ISA_SUBSET_rv32gc_zbkb);
  const int rv32_integer_profiles = (1 << ISA_SUBSET_rv32e) | (1 << ISA_SUBSET_rv32em) |
      ilp32_profile | (1 << ISA_SUBSET_rv32imac);
  const int integer_profiles = (1 << ISA_SUBSET_rv64em) | (1 << ISA_SUBSET_rv64i) | (1 << ISA_SUBSET_rv64ia) |
      (1 << ISA_SUBSET_rv64im) | (1 << ISA_SUBSET_rv64ima);
  const int fd_profiles = (1 << ISA_SUBSET_rv64gc) | (1 << ISA_SUBSET_rv64gc_zicbom) |
                          (1 << ISA_SUBSET_rv64gc_zicbop) | (1 << ISA_SUBSET_rv64gc_zicboz) |
                          (1 << ISA_SUBSET_rv64gc_zbb) | (1 << ISA_SUBSET_rv64gc_zbkb);
  const int rv32_f_profiles = (1 << ISA_SUBSET_rv32if) | (1 << ISA_SUBSET_rv32imaf);
  const int f_profiles = 1 << ISA_SUBSET_rv64imf;
  const int vector_profile = 1 << ISA_SUBSET_rv64gcv;
  const ISA_REGISTER_CLASS gpr = ISA_Register_Class_Create("integer", 64, true, false);
  const ISA_REGISTER_CLASS fpr = ISA_Register_Class_Create("float", 64, true, false);
  const ISA_REGISTER_CLASS vr = ISA_Register_Class_Create("vector", 128, true, false);
  ISA_Register_Set(gpr, 0, 31, "x%d", NULL, integer_profiles | fd_profiles | f_profiles | vector_profile);
  ISA_Register_Set(gpr, 0, 31, "x%d", NULL, rv32_integer_profiles | rv32_fd_profiles | rv32_f_profiles, 32);
  ISA_Register_Set(fpr, 0, 0, "f%d", NULL, integer_profiles | rv32_integer_profiles);
  ISA_Register_Set(fpr, 0, 31, "f%d", NULL, fd_profiles | rv32_fd_profiles | vector_profile);
  ISA_Register_Set(fpr, 0, 31, "f%d", NULL, f_profiles | rv32_f_profiles, 32);
  ISA_Register_Set(vr, 0, 0, "v%d", NULL, rv32_integer_profiles | rv32_fd_profiles | integer_profiles | fd_profiles |
      f_profiles | rv32_f_profiles);
  ISA_Register_Set(vr, 0, 31, "v%d", NULL, vector_profile);
  const int mask_reg[] = {0};
  ISA_Register_Subclass_Create("v0", vr, 1, mask_reg, NULL);
  ISA_Registers_End();
  return 0;
}

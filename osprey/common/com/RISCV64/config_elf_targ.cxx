// Implement mapped-WHIRL ELF identity and ABI checks for RV64.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include "rv64_whirl_elf.h"
#include "defs.h"
#include "config_targ.h"
#include "config_elf_targ.h"
#include "errors.h"

// Check the mapped ABI flag against the configured register convention.
// A configured phase owns the ISA. Standalone readers retain the legacy
// default ISA for the header's ABI because that header contains no ISA.
void Config_Target_From_ELF(Elf64_Word flags, BOOL *is_64bit, INT *isa)
{
  const TARGET_ABI abi = flags == RV64_WHIRL_FLAGS ? ABI_lp64 :
      flags == RV64_WHIRL_LP64D_FLAGS ? ABI_lp64d : ABI_UNDEF;
  *is_64bit = abi != ABI_UNDEF && (Target_ABI == ABI_UNDEF || Target_ABI == abi);
  *isa = Target_ISA != TARGET_ISA_UNDEF ? Target_ISA :
      abi == ABI_lp64d ? TARGET_ISA_rv64gc : TARGET_ISA_rv64im;
}

// The existing mapped-image writer owns EI_CLASS and the section layout.
// Encode the register convention independently of the available instructions.
Elf32_Word Config_ELF_From_Target(BOOL is_64bit, BOOL old_abi, INT isa)
{
  FmtAssert(is_64bit && !old_abi && (isa == TARGET_ISA_rv64im || isa == TARGET_ISA_rv64ima ||
                                   isa == TARGET_ISA_rv64gc || isa == TARGET_ISA_rv64gcv) &&
            (Target_ABI == ABI_lp64 || Target_ABI == ABI_lp64d),
            ("RV64 WHIRL requires a supported LP64 ABI"));
  return Target_ABI == ABI_lp64d ? RV64_WHIRL_LP64D_FLAGS : RV64_WHIRL_FLAGS;
}

// Supply the RISC-V machine identity to the mapped-image writer.
Elf32_Half Get_Elf_Target_Machine(void)
{
  return RV64_WHIRL_MACHINE;
}

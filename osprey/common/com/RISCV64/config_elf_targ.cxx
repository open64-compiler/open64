// Implement the mapped-WHIRL ELF target identity and ABI hooks for RV64.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include "rv64_whirl_elf.h"
#include "defs.h"
#include "config_targ.h"
#include "config_elf_targ.h"
#include "errors.h"

// Resolve the PREG convention from the mapped ABI flag. Within each ABI,
// keep the phase's explicit ISA selection and use the scalar profile for inspection.
void Config_Target_From_ELF(Elf64_Word flags, BOOL *is_64bit, INT *isa)
{
  *is_64bit = flags == RV64_WHIRL_FLAGS || flags == RV64_WHIRL_LP64D_FLAGS;
  if (flags == RV64_WHIRL_LP64D_FLAGS) {
    *isa = Target_ISA == TARGET_ISA_rv64gcv ? TARGET_ISA_rv64gcv : TARGET_ISA_rv64gc;
  } else {
    *isa = Target_ISA == TARGET_ISA_rv64ima ? TARGET_ISA_rv64ima : TARGET_ISA_rv64im;
  }
}

// The existing mapped-image writer owns EI_CLASS and the section layout.
// Encode which PREG convention its mapped tables use. RVV uses the scalar LP64D ABI.
Elf32_Word Config_ELF_From_Target(BOOL is_64bit, BOOL old_abi, INT isa)
{
  FmtAssert(is_64bit && !old_abi && (isa == TARGET_ISA_rv64im || isa == TARGET_ISA_rv64ima ||
                                   isa == TARGET_ISA_rv64gc || isa == TARGET_ISA_rv64gcv),
            ("RV64 WHIRL requires a supported LP64 ABI"));
  return isa == TARGET_ISA_rv64gc || isa == TARGET_ISA_rv64gcv
      ? RV64_WHIRL_LP64D_FLAGS : RV64_WHIRL_FLAGS;
}

// Supply the RISC-V machine identity to the mapped-image writer.
Elf32_Half Get_Elf_Target_Machine(void)
{
  return RV64_WHIRL_MACHINE;
}

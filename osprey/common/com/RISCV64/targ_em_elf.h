// Define RV64 symbol relocations for the shared ELF emitter. Direct
// object output is gated in CG. See doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#ifndef OPEN64_RISCV_TARG_EM_ELF_INCLUDED
#define OPEN64_RISCV_TARG_EM_ELF_INCLUDED

extern "C" {
#include "em_elf_section.h"

// Older host ELF headers may lack RISC-V relocation declarations.
#define R_NONE 0
#define R_WORD32 1
#define R_WORD64 2

// RISC-V uses the standard ELF identification fields.
inline void Set_Elf_Version(unsigned char *ident)
{
  ident[EI_VERSION] = EV_CURRENT;
}
}

#endif

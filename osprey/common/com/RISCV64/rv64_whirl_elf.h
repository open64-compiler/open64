// Validate the ELF header for a mapped RISC-V WHIRL image independently of object emission.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#ifndef OPEN64_RV64_WHIRL_ELF_H
#define OPEN64_RV64_WHIRL_ELF_H

#include <stdint.h>
#include "defs.h"
#include "elf_stuff.h"

enum {
  // EM_RISCV is absent from some of the older ELF headers used by Open64.
  RV64_WHIRL_MACHINE = 243,
  RV64_WHIRL_FLAGS = 0,
  RV64_WHIRL_SINGLE_FLAGS = 0x2,
  RV64_WHIRL_RVE_FLAGS = 0x8,
  RV64_WHIRL_LP64D_FLAGS = 0x4
};

// Resolve ELF32 using the configured ABI, or a compatible standalone default.
// An ABI mismatch returns an undefined ISA for the shared reader to reject.
extern void RISCV_Config_Target_From_ELF32(Elf64_Word flags, BOOL *is_64bit, INT *isa);

enum RV64_WHIRL_HEADER_STATUS {
  RV64_WHIRL_HEADER_VALID,
  RV64_WHIRL_WRONG_FILE_TYPE,
  RV64_WHIRL_WRONG_TARGET
};

// Classify the typed ELF header after the caller checks magic and size.
// The shared mapped image uses ET_IR. Read fields in the validated byte order.
template <class ELF_HEADER>
inline RV64_WHIRL_HEADER_STATUS RV64_WHIRL_Check_Header(const ELF_HEADER &header,
                                                      bool /* elf64 */)
{
  if (header.e_ident[EI_DATA] != ELFDATA2LSB) {
    return RV64_WHIRL_WRONG_TARGET;
  }
  if (header.e_type != ET_IR) {
    return RV64_WHIRL_WRONG_FILE_TYPE;
  }
  if (header.e_machine != RV64_WHIRL_MACHINE ||
      (header.e_flags != RV64_WHIRL_FLAGS &&
       header.e_flags != RV64_WHIRL_SINGLE_FLAGS &&
       header.e_flags != RV64_WHIRL_RVE_FLAGS &&
       header.e_flags != RV64_WHIRL_LP64D_FLAGS)) {
    return RV64_WHIRL_WRONG_TARGET;
  }
  return RV64_WHIRL_HEADER_VALID;
}

#endif

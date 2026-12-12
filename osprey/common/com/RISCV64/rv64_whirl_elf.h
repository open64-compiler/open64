// Validate the ELF header for a mapped RV64 WHIRL image independently of object emission.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#ifndef OPEN64_RV64_WHIRL_ELF_H
#define OPEN64_RV64_WHIRL_ELF_H

#include <stdint.h>
#include "elf_stuff.h"

enum {
  // EM_RISCV is absent from some of the older ELF headers used by Open64.
  RV64_WHIRL_MACHINE = 243,
  RV64_WHIRL_FLAGS = 0,
  RV64_WHIRL_LP64D_FLAGS = 0x4
};

enum RV64_WHIRL_HEADER_STATUS {
  RV64_WHIRL_HEADER_VALID,
  RV64_WHIRL_WRONG_FILE_TYPE,
  RV64_WHIRL_WRONG_TARGET
};

// Classify the RV64 LP64 or LP64D ELF header after the caller has
// verified the magic and that an ELF64 header fits in the input. The mapped
// image remains ET_IR. Check byte order before reading multi-byte fields.
inline RV64_WHIRL_HEADER_STATUS RV64_WHIRL_Check_Header(const Elf64_Ehdr &header)
{
  if (header.e_ident[EI_CLASS] != ELFCLASS64 ||
      header.e_ident[EI_DATA] != ELFDATA2LSB) {
    return RV64_WHIRL_WRONG_TARGET;
  }
  if (header.e_type != ET_IR) {
    return RV64_WHIRL_WRONG_FILE_TYPE;
  }
  if (header.e_machine != RV64_WHIRL_MACHINE ||
      (header.e_flags != RV64_WHIRL_FLAGS && header.e_flags != RV64_WHIRL_LP64D_FLAGS)) {
    return RV64_WHIRL_WRONG_TARGET;
  }
  return RV64_WHIRL_HEADER_VALID;
}

#endif

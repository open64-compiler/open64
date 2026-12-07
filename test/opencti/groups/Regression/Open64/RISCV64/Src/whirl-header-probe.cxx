// Exercise shared RV64 mapped-WHIRL header validation in OpenCTI.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include <assert.h>
#include <stdio.h>
#include "rv64_whirl_elf.h"

int main()
{
  Elf64_Ehdr header = {};
  header.e_ident[EI_CLASS] = ELFCLASS64;
  header.e_ident[EI_DATA] = ELFDATA2LSB;
  header.e_type = ET_IR;
  header.e_machine = 243;
  header.e_flags = 0;
  assert(RV64_WHIRL_Check_Header(header) == RV64_WHIRL_HEADER_VALID);

  Elf64_Ehdr altered = header;
  altered.e_machine = 62;
  assert(RV64_WHIRL_Check_Header(altered) == RV64_WHIRL_WRONG_TARGET);
  altered = header;
  altered.e_ident[EI_CLASS] = ELFCLASS32;
  assert(RV64_WHIRL_Check_Header(altered) == RV64_WHIRL_WRONG_TARGET);
  altered = header;
  altered.e_ident[EI_DATA] = ELFDATA2MSB;
  assert(RV64_WHIRL_Check_Header(altered) == RV64_WHIRL_WRONG_TARGET);
  altered = header;
  altered.e_flags = 4;  // EF_RISCV_FLOAT_ABI_DOUBLE
  assert(RV64_WHIRL_Check_Header(altered) == RV64_WHIRL_HEADER_VALID);
  altered.e_flags = 2;  // EF_RISCV_FLOAT_ABI_SINGLE
  assert(RV64_WHIRL_Check_Header(altered) == RV64_WHIRL_WRONG_TARGET);
  altered.e_flags = 1;  // EF_RISCV_RVC
  assert(RV64_WHIRL_Check_Header(altered) == RV64_WHIRL_WRONG_TARGET);
  altered = header;
  altered.e_type = ET_REL;
  assert(RV64_WHIRL_Check_Header(altered) == RV64_WHIRL_WRONG_FILE_TYPE);
  puts("RV64 WHIRL header accepted; six incompatible headers rejected");
  return 0;
}

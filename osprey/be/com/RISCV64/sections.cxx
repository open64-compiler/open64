// Declare RV64 section properties for the shared backend and assembly emitter.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include "defs.h"
#include "elf_stuff.h"
#include "sections.h"

// The shared layout code indexes this table by _sec_kind. Use ordinary
// ELF section flags and leave GP-relative section selection disabled.
SECTION Sections[_SEC_INDEX_MAX] = {
  {_SEC_UNKNOWN, NULL, 0, SHT_NULL, 0, 0, ".unknown", 0},
  {_SEC_TEXT, NULL, SHF_ALLOC | SHF_EXECINSTR, SHT_PROGBITS, 0, INT64_MAX, ".text", 0},
  {_SEC_DATA, NULL, SHF_ALLOC | SHF_WRITE, SHT_PROGBITS, 0, INT64_MAX, ".data", 0},
  {_SEC_SDATA, NULL, SHF_ALLOC | SHF_WRITE, SHT_PROGBITS, 0, INT64_MAX, ".sdata", 0},
#ifdef KEY
  {_SEC_LDATA_MIPS_LOCAL, NULL, SHF_ALLOC | SHF_WRITE, SHT_PROGBITS, 0, INT64_MAX,
   ".data.openmp_local", 0},
#endif
  {_SEC_LDATA, NULL, SHF_ALLOC | SHF_WRITE | SHF_TLS, SHT_PROGBITS, 0, INT64_MAX, ".tdata", 0},
  {_SEC_RDATA, NULL, SHF_ALLOC, SHT_PROGBITS, 0, INT64_MAX, ".rodata", 0},
  {_SEC_SRDATA, NULL, SHF_ALLOC, SHT_PROGBITS, 0, INT64_MAX, ".srodata", 0},
  {_SEC_LIT4, NULL, SHF_ALLOC | SHF_MERGE, SHT_PROGBITS, 4, INT64_MAX, ".rodata.cst4", 0},
  {_SEC_LIT8, NULL, SHF_ALLOC | SHF_MERGE, SHT_PROGBITS, 8, INT64_MAX, ".rodata.cst8", 0},
  {_SEC_LIT16, NULL, SHF_ALLOC | SHF_MERGE, SHT_PROGBITS, 16, INT64_MAX, ".rodata.cst16", 0},
  {_SEC_BSS, NULL, SHF_ALLOC | SHF_WRITE, SHT_NOBITS, 0, INT64_MAX, ".bss", 0},
  {_SEC_SBSS, NULL, SHF_ALLOC | SHF_WRITE, SHT_NOBITS, 0, INT64_MAX, ".sbss", 0},
  {_SEC_LBSS, NULL, SHF_ALLOC | SHF_WRITE | SHF_TLS, SHT_NOBITS, 0, INT64_MAX, ".tbss", 0},
  {_SEC_GOT, NULL, SHF_ALLOC | SHF_WRITE, SHT_PROGBITS, 0, INT64_MAX, ".got", 0},
  {_SEC_CPLINIT, NULL, SHF_ALLOC | SHF_WRITE, SHT_PROGBITS, 0, INT64_MAX, "__cplinit", 0},
  {_SEC_EH_REGION, NULL, SHF_ALLOC, SHT_PROGBITS, 0, INT64_MAX, ".except_table", 0},
  {_SEC_EH_REGION_SUPP, NULL, SHF_ALLOC, SHT_PROGBITS, 0, INT64_MAX, ".except_table_supp", 0},
  {_SEC_DISTR_ARRAY, NULL, SHF_ALLOC | SHF_WRITE, SHT_PROGBITS, 0, INT64_MAX, ".data.distr_array", 0},
  // Relocate the ABI pointers at load time, then let ELF RELRO protect them.
  {_SEC_DATA_REL_RO, NULL, SHF_ALLOC | SHF_WRITE, SHT_PROGBITS, 0, INT64_MAX, ".data.rel.ro", 0},
  {_SEC_THREAD_PRIVATE_FUNCS, NULL, SHF_ALLOC | SHF_EXECINSTR, SHT_PROGBITS, 0, INT64_MAX,
   ".text.thread_private", 0}
};

// No GP-relative small area is selected for the generic target.
SECTION_IDX Corresponding_Short_Section(SECTION_IDX section)
{
  return section;
}

// Sections do not require GP-relative addressing.
BOOL SEC_is_gprel(SECTION_IDX)
{
  return FALSE;
}

// Report the ELF merge flag used for fixed-size literals.
BOOL SEC_is_merge(SECTION_IDX section)
{
  return (SEC_flags(section) & SHF_MERGE) != 0;
}

// Report whether the section can contain executable code.
BOOL SEC_is_exec(SECTION_IDX section)
{
  return (SEC_flags(section) & SHF_EXECINSTR) != 0;
}

// NOBITS sections reserve space without storing bytes in the file.
BOOL SEC_is_nobits(SECTION_IDX section)
{
  return SEC_type(section) == SHT_NOBITS;
}

// Report whether the section contributes to thread-local storage.
BOOL SEC_is_tls(SECTION_IDX section)
{
  return (SEC_flags(section) & SHF_TLS) != 0;
}

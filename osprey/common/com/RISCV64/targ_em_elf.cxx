// Supply the target ELF callbacks used by shared CG. RISC-V has no
// IRIX reginfo, options, event or content records.
// See doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include "defs.h"
#include "elf_stuff.h"
#include "em_elf.h"

INT GP_DISP = 0;
pSCNINFO Interface_Scn;

void Em_Write_Reginfo(Elf64_Addr, Elf64_Word, Elf64_Word, BOOL) {}
void Em_Add_New_Option(Elf32_Byte, Elf32_Section, Elf32_Word, void *, Elf32_Byte) {}
void Em_Add_New_Event(Elf64_Word, Elf64_Word, Elf64_Word, Elf64_Word,
                      Elf64_Word, pSCNINFO) {}
void Em_Add_New_Content(Elf64_Word, Elf64_Xword, Elf64_Word, Elf64_Word,
                        pSCNINFO) {}
void Em_Cleanup_Unwind() {}

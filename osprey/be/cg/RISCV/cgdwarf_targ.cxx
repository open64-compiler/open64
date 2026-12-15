// Implement the shared CG unwind hooks in RV64 assembly-only mode.
// Output validation disables the legacy DWARF producer before PU emission.
// See doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include "defs.h"
#include "elf_stuff.h"
#include "elfaccess.h"
#include "em_elf.h"
#include "em_dwarf.h"
#include "cgir.h"
#include "cgdwarf_targ.h"
#include "errors.h"

void Init_Unwind_Info(BOOL) {}
void Finalize_Unwind_Info() {}
void Emit_Unwind_Directives_For_OP(OP *, FILE *) {}

Dwarf_P_Fde Build_Fde_For_Proc(Dwarf_P_Debug, BB *, LABEL_IDX, LABEL_IDX,
                               INT32, INT, INT)
{
  FmtAssert(FALSE, ("RV64 FDE requested after output validation"));
  return NULL;
}

void Check_Dwarf_Rel(const Elf32_Rel &) {
  FmtAssert(FALSE, ("RV64 DWARF REL record requested"));
}
void Check_Dwarf_Rel(const Elf64_AltRel &) {
  FmtAssert(FALSE, ("RV64 DWARF REL record requested"));
}
void Check_Dwarf_Rela(const Elf32_Rela &) {
  FmtAssert(FALSE, ("RV64 DWARF RELA record requested"));
}
void Check_Dwarf_Rela(const Elf64_AltRela &) {
  FmtAssert(FALSE, ("RV64 DWARF RELA record requested"));
}

BOOL Is_Dwarf_Section_To_Emit(const char *)
{
  return FALSE;
}

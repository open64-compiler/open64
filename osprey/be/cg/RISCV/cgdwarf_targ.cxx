// RV64 supplies only ABI column numbers and enables the shared assembly
// frame service for the qualified address size. See
// doc/OPEN64-RISCV-SHARED-CG-DESIGN.md. No ELF producer is needed.

#include "defs.h"
#include "elf_stuff.h"
#include "elfaccess.h"
#include "em_elf.h"
#include "em_dwarf.h"
#include "cgir.h"
#include "cgdwarf_targ.h"
#include "errors.h"
#include "config.h"
#include "glob.h"
#include "register.h"
#include "vstring.h"
#include "cgemit_targ.h"

// The RV32 frame ABI is outside the qualified transit profile.
BOOL CGEMIT_Use_Asm_Cfi()
{
  return !Is_Target_32bit();
}

// The psABI DWARF columns use hardware numbers, not one-based CG registers.
INT CGEMIT_Dwarf_Column(ISA_REGISTER_CLASS bank, REGISTER reg)
{
  const INT number = REGISTER_machine_id(bank, reg);
  return bank == ISA_REGISTER_CLASS_float ? number + 32 : number;
}

// The shared assembly emitter owns frame state for this target. These
// producer hooks stay inert when there is no integrated DWARF producer.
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

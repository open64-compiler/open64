// Guard the legacy object-DWARF relocation interface. RV64 currently emits
// assembly without debug records. See doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include "defs.h"
#include "elf_stuff.h"
#include "em_elf.h"
#include "em_dwarf.h"
#include "errors.h"

Dwarf_Ptr Em_Dwarf_Symbolic_Relocs_To_Elf(next_buffer_retriever,
    next_bufsize_retriever, advancer_to_next_stream, Dwarf_Signed,
    Dwarf_Relocation_Data, Dwarf_Unsigned, int, Cg_Dwarf_Sym_To_Elfsym_Ofst,
    Dwarf_Unsigned *)
{
  FmtAssert(FALSE, ("RV64 object DWARF relocation requested after output validation"));
  return NULL;
}

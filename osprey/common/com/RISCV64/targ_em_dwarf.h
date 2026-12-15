// Describe RV64 DWARF to the common emitter. The legacy libdwarf producer
// is gated for RV64 until symbolic relocations are supported.
// See doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#ifndef OPEN64_RISCV_TARG_EM_DWARF_INCLUDED
#define OPEN64_RISCV_TARG_EM_DWARF_INCLUDED

#define DWARF_TARGET_FLAG 0
#define DWARF_RETURN_REGISTER 1
#define TARG_INIT_BYTES { DW_CFA_def_cfa, 2, 0 }

typedef void (*Cg_Dwarf_Sym_To_Elfsym_Ofst)(Dwarf_Unsigned, Dwarf_Unsigned *,
                                          Dwarf_Unsigned *);
typedef Dwarf_Unsigned (*symbol_index_recorder)(Elf64_Word);
typedef int (*advancer_to_next_stream)(Dwarf_Signed);
typedef Dwarf_Ptr (*next_buffer_retriever)(void);
typedef Dwarf_Unsigned (*next_bufsize_retriever)(void);

Dwarf_Ptr Em_Dwarf_Symbolic_Relocs_To_Elf(next_buffer_retriever,
    next_bufsize_retriever, advancer_to_next_stream, Dwarf_Signed,
    Dwarf_Relocation_Data, Dwarf_Unsigned, int, Cg_Dwarf_Sym_To_Elfsym_Ofst,
    Dwarf_Unsigned *);

#endif

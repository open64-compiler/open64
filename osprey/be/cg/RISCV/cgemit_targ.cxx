// Print RV64 ELF assembler directives from the common CG emitter.
// CG retains ownership of layout, symbols and instruction emission.
// See doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include "defs.h"
#include "elf_stuff.h"
#include "errors.h"
#include "glob.h"
#include "config_asm.h"
#include "cgir.h"
#include "em_elf.h"
#include "vstring.h"
#include "cgemit.h"
#include "cgemit_targ.h"
#include "expand_riscv.h"

// Section attributes were obtained from the shared section descriptor.
void CGEMIT_Prn_Scn_In_Asm(FILE *file, const char *name, Elf64_Word type,
                         Elf64_Word flags, Elf64_Xword entry_size,
                         Elf64_Word alignment, const char *)
{
  char attributes[7];
  char *end = attributes;
  if (flags & SHF_ALLOC) *end++ = 'a';
  if (flags & SHF_WRITE) *end++ = 'w';
  if (flags & SHF_EXECINSTR) *end++ = 'x';
  if (flags & SHF_MERGE) *end++ = 'M';
  if (flags & SHF_STRINGS) *end++ = 'S';
  if (flags & SHF_TLS) *end++ = 'T';
  *end = '\0';
  const char *section_type = type == SHT_NOBITS ? "nobits" : "progbits";
  fprintf(file, "\t.section %s,\"%s\",@%s", name, attributes, section_type);
  if (flags & SHF_MERGE) fprintf(file, ",%llu", (unsigned long long)entry_size);
  fputc('\n', file);
  if (alignment > 1) fprintf(file, "\t.balign %u\n", (unsigned)alignment);
}

void CGEMIT_Prn_Scn_In_Asm(ST *st, Elf64_Word type, Elf64_Word flags,
                         Elf64_Xword entry_size, ST *previous)
{
  CGEMIT_Prn_Scn_In_Asm(Asm_File, ST_name(st), type, flags, entry_size,
                       STB_align(st), previous ? ST_name(previous) : NULL);
}

// Associate the ELF function type with the same qualified name common CG
// uses for the entry label.
void CGEMIT_Prn_Ent_In_Asm(ST *pu)
{
  fprintf(Asm_File, "\t%s ", AS_TYPE);
  EMT_Write_Qualified_Name(Asm_File, pu);
  fprintf(Asm_File, ",%s\n", AS_TYPE_FUNC);
}

// RV64 has no target .frame/.mask directives. Debug line emission is gated.
void CGEMIT_Gen_Asm_Frame(INT64) {}
void CGEMIT_Prn_File_Dir_In_Asm(USRCPOS, const char *, const char *) {}
void CGEMIT_Prn_Line_Dir_In_Asm(USRCPOS) {}

// RV64 scalar FP registers have no x87 register-stack fixup.
void STACK_FP_Fixup_PU() {}

// Native ELF output carries no uwasm patch table or x87 control setup.
void CGEMIT_Uwasm_Nat_Data(FILE *) {}
void CGEMIT_Setup_Ctrl_Register(FILE *) {}

void CGEMIT_Alias(ST *sym, ST *strong)
{
  fprintf(Asm_File, "\t.set %s,%s\n", ST_name(sym), ST_name(strong));
}

void CGEMIT_Weak_Alias(ST *sym, ST *strong)
{
  fprintf(Asm_File, "\t.weak %s\n", ST_name(sym));
  CGEMIT_Alias(sym, strong);
}

// Constants have storage but no assembler symbol of their own. Ask shared
// emission to use the allocated section symbol and include the constant's
// offset in the high relocation addend.
BOOL CGEMIT_Use_Base_ST_For_Reloc(INT reloc, ST *symbol)
{
  return reloc == TN_RELOC_RV64_NAMED_SYMBOL && ST_class(symbol) == CLASS_CONST;
}

// Shared CG appends the addend. The ISA print template owns the enclosing
// %pcrel_hi or %got_pcrel_hi syntax.
INT CGEMIT_Relocs_In_Asm(TN *tn, ST *symbol, vstring *buffer, INT64 *)
{
  FmtAssert(TN_relocs(tn) == TN_RELOC_RV64_NAMED_SYMBOL,
            ("unexpected RV64 assembly relocation"));
  EMT_Append_Qualified_Name(buffer, symbol);
  return 0;
}

void CGEMIT_Relocs_In_Object(TN *, ST *, INT32, pSCNINFO, INT64 *)
{
  FmtAssert(FALSE, ("RV64 object relocation requested after output validation"));
}

// RISC-V has no IRIX call-event records.
void CGEMIT_Add_Call_Information(OP *, BB *, INT32, pSCNINFO) {}

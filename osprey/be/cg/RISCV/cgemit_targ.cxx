// Print RV64 ELF assembler directives from the common CG emitter.
// CG retains ownership of layout, symbols and instruction emission.
// See doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include "defs.h"
#include "elf_stuff.h"
#include "errors.h"
#include "erglob.h"
#include "glob.h"
#include "config_asm.h"
#include "cgir.h"
#include "em_elf.h"
#include "vstring.h"
#include <string.h>
#include "cgemit.h"
#include "cgtarget.h"
#include "label_util.h"
#include "ti_asm.h"
#include "cgemit_targ.h"
#include "expand_riscv.h"

// The helper places ra at CFA-8 followed by the callee-save prefix.
// Return the additional CFA displacement for the shared frame tracker.
// The restore tail has no fallthrough PC inside the caller.
INT CGEMIT_Frame_Helper_CFI(FILE *file, OP *op)
{
  if (OP_code(op) != TOP_save_gprs) return 0;
  const INT count = TN_value(OP_opnd(op, 0));
  const INT bytes = ((count + 2) / 2) * 16;
  fprintf(file, "\t.cfi_def_cfa_offset %d\n\t.cfi_offset 1, -8\n", bytes);
  for (INT i = 0; i < count; ++i) {
    const INT column = i < 2 ? 8 + i : 18 + i - 2;
    fprintf(file, "\t.cfi_offset %d, -%d\n", column, 8 * (i + 2));
  }
  return bytes;
}

char *RISCV_Arch_Extensions = NULL;
BOOL RISCV_Strict_Align = TRUE;

// Describe the selected ISA and scalar access policy once per assembly file.
// The frontend slow-misalignment macro covers both default and relaxed modes.
void CGEMIT_File_Attributes(FILE *file)
{
  // A file attribute overrides the assembler's -march. Preserve extensions
  // even when the target uses a base scheduling profile. The internal CG
  // option can also be set directly, so never quote unchecked assembly text.
  const char *suffix = RISCV_Arch_Extensions;
  if (suffix && (!*suffix || suffix[strspn(suffix, "abcdefghijklmnopqrstuvwxyz0123456789_")])) {
    ErrMsg(EC_Misc_User_Abort, "Invalid scalar RISC-V architecture suffix");
    return;
  }
  fprintf(file, "\t.attribute arch, \"%s%s%s\"\n", Isa_Name(Target_ISA),
          suffix ? "_" : "", suffix ? suffix : "");
  fprintf(file, "\t.attribute unaligned_access, %d\n", RISCV_Strict_Align ? 0 : 1);
}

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

// Source line output still requires independent debug support.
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

// Record only local BB transfers. Calls, indirect transfers and the internal
// tags emitted by reservation sequences use their existing instruction paths.
static TN *Local_Branch_Target(OP *op)
{
  if (OP_code(op) != TOP_jal && !(OP_xfer(op) && OP_cond(op)))
    return NULL;
  const INT target = OP_find_opnd_use(op, OU_target);
  Is_True(target >= 0, ("RV64 local transfer has no target operand"));
  TN *tn = OP_opnd(op, target);
  return TN_is_label(tn) ? tn : NULL;
}

// Each local transfer contributes its maximum size to the span of other
// transfers. Inline assembly can emit arbitrary bytes and has no size here.
static INT Maximum_Asm_Words(const OP *op, const TN *target)
{
  // call and tail can each occupy an unrelaxed AUIPC/JALR pair.
  if (OP_code(op) == TOP_save_gprs || OP_code(op) == TOP_restore_gprs) return 2;
  return target ? (OP_cond(op) ? 3 : 2) : OP_Real_Inst_Words(op);
}

// Use an upper bound on the absolute span. Compressed encodings may shorten
// the span, so also check the endpoint where intervening bytes shrink away.
static BOOL Branch_Reach(INT64 disp, INT64 minimum_span, ISA_LIT_CLASS reach)
{
  return ISA_LC_Value_In_Class(disp, reach) &&
         ISA_LC_Value_In_Class(minimum_span, reach);
}

// Choose the shortest form that covers the conservative span. A forward
// target includes our own reserved size. Substitute the tested form's size
// before measuring from the actual branch or jump instruction.
static INT Branch_Extra_Words(BOOL conditional, INT max_words, INT64 span,
                              INT64 addend)
{
  const BOOL forward = span > 0;
  const INT64 direct = span + addend - (forward ? (max_words - 1) * INST_BYTES : 0);
  if (!conditional)
    return Branch_Reach(direct, addend, LC_pcrel21) ? 0 : 1;
  if (Branch_Reach(direct, addend, LC_pcrel13))
    return 0;

  const INT64 jump = span + addend - INST_BYTES -
                     (forward ? (max_words - 2) * INST_BYTES : 0);
  const INT64 shortest = forward ? addend : addend - INST_BYTES;
  return Branch_Reach(jump, shortest, LC_pcrel21) ? 1 : 2;
}

// Plan encodings for the current PU without changing its CFG. Prefix bounds
// account for all possible branch growth in one sizing pass. Across opaque
// assembly or sections, PC-relative high/low relocations resolve the span
// when the assembler and linker can see the actual addresses.
op_map *CGEMIT_Plan_Asm_Branches(BB *first, BOOL (*in_cold_section)(BB *),
                                 INT32 *hot_bytes, INT32 *cold_bytes)
{
  BB_MAP positions = BB_MAP64_Create();
  BB_MAP opaque_counts = BB_MAP32_Create();
  INT64 pc[2] = {0, 0};
  INT32 opaque[2] = {0, 0};
  for (BB *bb = first; bb; bb = BB_next(bb)) {
    const INT section = in_cold_section(bb) ? 1 : 0;
    BB_MAP64_Set(positions, bb, pc[section]);
    BB_MAP32_Set(opaque_counts, bb, opaque[section]);
    for (OP *op = BB_first_op(bb); op; op = OP_next(op)) {
      pc[section] += Maximum_Asm_Words(op, Local_Branch_Target(op)) * INST_BYTES;
      opaque[section] += OP_code(op) == TOP_asm;
    }
  }

  INT32 *extra_bytes[2] = {hot_bytes, cold_bytes};
  OP_MAP expansions = NULL;
  for (BB *bb = first; bb; bb = BB_next(bb)) {
    const INT section = in_cold_section(bb) ? 1 : 0;
    INT64 pos = BB_MAP64_Get(positions, bb);
    INT32 num_opaque = BB_MAP32_Get(opaque_counts, bb);
    for (OP *op = BB_first_op(bb); op; op = OP_next(op)) {
      TN *target = Local_Branch_Target(op);
      const INT max_words = Maximum_Asm_Words(op, target);
      if (target) {
        BB *dest = Get_Label_BB(TN_label(target));
        const INT extra = dest && in_cold_section(bb) == in_cold_section(dest) &&
                          num_opaque == BB_MAP32_Get(opaque_counts, dest)
            ? Branch_Extra_Words(OP_cond(op), max_words,
                                  BB_MAP64_Get(positions, dest) - pos, TN_offset(target))
            : max_words - 1;
        if (extra) {
          if (!expansions) expansions = OP_MAP32_Create();
          OP_MAP32_Set(expansions, op, extra);
          *extra_bytes[section] += extra * INST_BYTES;
        }
      }
      pos += max_words * INST_BYTES;
      num_opaque += OP_code(op) == TOP_asm;
    }
  }
  BB_MAP_Delete(opaque_counts);
  BB_MAP_Delete(positions);
  return expansions;
}

// Print the inverted branch over a local jump. The far form uses the
// compiler-reserved t6 and pairs the low relocation with the AUIPC label.
INT CGEMIT_Print_Expanded_Branch(OP *op, const char *opnd[], INT extra_words, FILE *file)
{
  const BOOL conditional = OP_cond(op);
  const INT target_idx = OP_find_opnd_use(op, OU_target);
  const char *target = opnd[target_idx];
  if (conditional) {
    const TOP inverse = CGTARG_Invert(OP_code(op));
    Is_True(inverse != TOP_UNDEFINED, ("RV64 conditional branch has no inverse"));
    const char *operands[] = {opnd[0], opnd[1], "1f"};
    TI_ASM_Print_Inst(inverse, NULL, operands, file);
    fputs("\n\t", file);
  }
  INT length;
  if (conditional && extra_words == 1) {
    const char *result[] = {"zero"};
    const char *operands[] = {target};
    length = TI_ASM_Print_Inst(TOP_jal, result, operands, file);
  } else {
    Is_True(!ABI_PROPERTY_Is_allocatable(ISA_REGISTER_CLASS_integer, 31),
            ("RV64 far jump requires allocator-reserved t6"));
    fprintf(file, "2:\n\tauipc t6,%%pcrel_hi(%s)\n", target);
    length = fprintf(file, "\tjalr zero,%%pcrel_lo(2b)(t6)");
  }
  return conditional ? fprintf(file, "\n1:") : length;
}

// RISC-V has no IRIX call-event records.
void CGEMIT_Add_Call_Information(OP *, BB *, INT32, pSCNINFO) {}

// RV64 assembler call-frame rows for synchronous transit through scalar PUs.
// Shared CG owns the allocated OPs and frame slots. The assembler owns FDEs.
// See doc/OPEN64-RISCV-SHARED-CG-DESIGN.md. No ELF/DWARF producer is used.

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
#include "tn.h"
#include "op.h"
#include "bb.h"
#include "calls.h"
#include "stblock.h"
#include "data_layout.h"
#include "cgemit.h"

namespace {

// Track post-allocation addresses only within one block. Large frame references
// use LUI/ADDIW/ADD temporaries, so a raw store displacement is not a CFA offset.
enum Location { Unknown, Literal, Frame };
struct Address {
  Location kind;
  INT64 value;

  // A register has no established frame address until its defining OP.
  Address(Location source = Unknown, INT64 offset = 0) : kind(source), value(offset) {}
};

struct Frame_State {
  INT64 sp;
  BOOL fp;
};

static struct {
  FILE *file;
  BB *block;
  Frame_State row;
  Frame_State saved;
  BOOL remembered;
  Address regs[32];
} frame;

// The psABI DWARF columns use hardware numbers, not one-based CG registers.
static INT Column(ISA_REGISTER_CLASS bank, REGISTER reg)
{
  const INT number = REGISTER_machine_id(bank, reg);
  return bank == ISA_REGISTER_CLASS_float ? number + 32 : number;
}

// Map a final physical TN, including allocated temporaries used for saves.
static INT Column(TN *tn)
{
  return Column(TN_register_class(tn), TN_register(tn));
}

// Read an integer operand before its instruction overwrites a tied result.
static Address Operand(TN *tn)
{
  if (TN_is_register(tn) && TN_register_class(tn) == ISA_REGISTER_CLASS_integer)
    return frame.regs[Column(tn)];
  if (TN_has_value(tn)) return Address(Literal, TN_value(tn));
  // Small frame displacements keep their spill symbols through printing.
  // Use the very same final layout as the memory instruction.
  if (TN_is_symbol(tn)) {
    ST *base;
    INT64 offset;
    Base_Symbol_And_Offset_For_Addressing(TN_var(tn), TN_offset(tn), &base, &offset);
    if (base == SP_Sym || base == FP_Sym) return Address(Literal, offset);
  }
  return Address(Unknown, 0);
}

// Track only the address forms produced by frame adjustment and legalization.
// Ordinary arithmetic kills provenance. It never creates an unwind rule.
static Address Evaluate(OP *op)
{
  const TOP top = OP_code(op);
  if (top == TOP_lui && TN_has_value(OP_opnd(op, 0)))
    return Address(Literal, (INT32)((UINT64)TN_value(OP_opnd(op, 0)) << 12));
  if (top != TOP_addi && top != TOP_addiw && top != TOP_add &&
      top != TOP_sub && top != TOP_slli)
    return Address(Unknown, 0);

  Address a = Operand(OP_opnd(op, 0));
  Address b = Operand(OP_opnd(op, 1));
  if (top == TOP_add && a.kind == Literal && b.kind == Frame)
    return Address(Frame, b.value + a.value);
  if (b.kind != Literal || a.kind == Unknown) return Address(Unknown, 0);
  if (top == TOP_addiw || top == TOP_slli) {
    if (a.kind != Literal) return Address(Unknown, 0);
    if (top == TOP_addiw) return Address(Literal, (INT32)(a.value + b.value));
    return Address(Literal, (INT64)((UINT64)a.value << b.value));
  }
  const UINT64 lhs = a.value;
  const UINT64 rhs = b.value;
  return Address(a.kind, (INT64)(top == TOP_sub ? lhs - rhs : lhs + rhs));
}

} // namespace

// The shared PU lifecycle also runs for assembly without a debug producer.
void Init_Unwind_Info(BOOL)
{
  frame.file = NULL;
}

// Start at the function label. Actual SP changes establish the CFA, even
// when a frame adjustment needs more than one instruction.
void CGEMIT_Gen_Asm_Frame(INT64)
{
  if (!CG_emit_unwind_directives || Is_Target_32bit()) return;
  frame.file = Asm_File;
  frame.block = NULL;
  frame.remembered = FALSE;
  frame.row.sp = 0;
  frame.row.fp = FALSE;
  fprintf(frame.file, "\t.cfi_startproc\n\t.cfi_def_cfa 2, 0\n");
}

// The assembler computes the PC range in text before shared CG emits data.
void CGEMIT_End_Asm_Frame()
{
  if (!frame.file) return;
  // A trailing empty BB has no first OP to balance the final exit.
  if (frame.remembered) fprintf(frame.file, "\t.cfi_restore_state\n");
  fprintf(frame.file, "\t.cfi_endproc\n");
  frame.file = NULL;
}

// Assembly frame ownership ends with the last emitted block, before this
// legacy producer cleanup hook is reached.
void Finalize_Unwind_Info()
{
  Is_True(!frame.file, ("RISC-V assembly frame still open after PU emission"));
}

// An earlier textual epilogue must not change the caller rules on the
// following path. Keep the assembler state stack and the CFA model in sync.
void Emit_Unwind_Directives_For_OP(OP *op, FILE *file)
{
  if (!frame.file || OP_bb(op) == frame.block) return;
  if (frame.remembered) {
    fprintf(file, "\t.cfi_restore_state\n");
    frame.row = frame.saved;
    frame.remembered = FALSE;
  }
  frame.block = OP_bb(op);
  if (BB_exit(frame.block) && BB_next(frame.block)) {
    fprintf(file, "\t.cfi_remember_state\n");
    frame.saved = frame.row;
    frame.remembered = TRUE;
  }
  // Discard scratch values across branches. Only the established frame
  // registers have known relationships to the CFA at a new block.
  for (INT reg = 0; reg < 32; ++reg) frame.regs[reg] = Address();
  frame.regs[0] = Address(Literal, 0);
  frame.regs[2] = Address(Frame, frame.row.sp);
  if (frame.row.fp) frame.regs[8] = Address(Frame, 0);
}

// Describe changes at the instruction boundary. The shared save TN tells
// which caller register a store preserves even after RA or FP is copied.
void CGEMIT_Asm_Cfi_After_Op(OP *op, TN *save, FILE *file)
{
  if (!frame.file) return;
  if (save && OP_store(op)) {
    const Address base = Operand(OP_opnd(op, OP_find_opnd_use(op, OU_base)));
    Address disp = Operand(OP_opnd(op, OP_find_opnd_use(op, OU_offset)));
    FmtAssert(base.kind == Frame && disp.kind == Literal,
              ("RV64 CFI cannot locate saved register at OP %s", TOP_Name(OP_code(op))));
    const INT reg = Column(TN_save_rclass(save), TN_save_reg(save));
    fprintf(file, "\t.cfi_offset %d, %lld\n", reg,
            (long long)(base.value + disp.value));
  }
  if (!OP_results(op)) return;
  TN *result = OP_result(op, 0);
  const INT reg = Column(result);
  if (reg == 0) return;
  if (reg < 32) {
    Address value = Evaluate(op);
    frame.regs[reg] = value;
    if (reg == 2 && (BB_entry(OP_bb(op)) || BB_exit(OP_bb(op)))) {
      if (value.kind == Frame) {
        frame.row.sp = value.value;
        frame.row.fp = FALSE;
        fprintf(file, "\t.cfi_def_cfa 2, %lld\n", (long long)-value.value);
      }
    } else if (reg == 8 && BB_entry(OP_bb(op)) &&
               value.kind == Frame && value.value == 0) {
      frame.row.fp = TRUE;
      fprintf(file, "\t.cfi_def_cfa 8, 0\n");
    }
  }
  // A dedicated destination can lose the save tag on the final copy
  // back from an allocated temporary. The source still owns that tag.
  if (!save && OP_copy(op) && OP_opnds(op)) {
    TN *source = OP_opnd(op, 0);
    if (TN_is_register(source) && TN_is_save_reg(source) &&
        reg == Column(TN_save_rclass(source), TN_save_reg(source)))
      save = source;
  }
  if (save && (OP_load(op) || OP_copy(op))) {
    const INT original = Column(TN_save_rclass(save), TN_save_reg(save));
    if (reg != original)
      fprintf(file, "\t.cfi_register %d, %d\n", original, reg);
    else
      fprintf(file, "\t.cfi_restore %d\n", original);
  }
}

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

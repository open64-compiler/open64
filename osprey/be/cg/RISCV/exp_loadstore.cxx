// Expand scalar RV64 addressing from shared symbol and frame layout.
// Stack offsets are finalized by the shared emitter. Assembler relocations
// resolve addresses of objects with static storage duration.
// See doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include "defs.h"
#include "errors.h"
#include "erglob.h"
#include "cgexp.h"
#include "cgexp_internals.h"
#include "config.h"
#include "data_layout.h"
#include "op.h"
#include "op_map.h"
#include "stblock.h"
#include "targ_isa_lits.h"
#include "tn.h"
#include "tag.h"

// Select the memory width and extension. An LP64 real value held in an
// integer ABI register is transported at its existing width.
static TOP Load_TOP(TYPE_ID result_type, TYPE_ID storage_type, const TN *result)
{
  switch (storage_type) {
    case MTYPE_I1: return TOP_lb;
    case MTYPE_U1: return TOP_lbu;
    case MTYPE_I2: return TOP_lh;
    case MTYPE_U2: return TOP_lhu;
    case MTYPE_I4: return TOP_lw;
    case MTYPE_U4: return MTYPE_byte_size(result_type) == 8 ? TOP_lwu : TOP_lw;
    case MTYPE_I8: case MTYPE_U8: case MTYPE_A8: return TOP_ld;
    case MTYPE_F4: return TN_is_float(result) ? TOP_flw : TOP_lw;
    case MTYPE_F8: return TN_is_float(result) ? TOP_fld : TOP_ld;
    default: FmtAssert(FALSE, ("unsupported RV64 scalar load type %d", storage_type));
  }
  return TOP_UNDEFINED;
}

// Store the memory object's width from the register class carrying the bits.
static TOP Store_TOP(TYPE_ID storage_type, const TN *value)
{
  switch (storage_type) {
    case MTYPE_I1: case MTYPE_U1: return TOP_sb;
    case MTYPE_I2: case MTYPE_U2: return TOP_sh;
    case MTYPE_I4: case MTYPE_U4: return TOP_sw;
    case MTYPE_I8: case MTYPE_U8: case MTYPE_A8: return TOP_sd;
    case MTYPE_F4: return TN_is_float(value) ? TOP_fsw : TOP_sw;
    case MTYPE_F8: return TN_is_float(value) ? TOP_fsd : TOP_sd;
    default: FmtAssert(FALSE, ("unsupported RV64 scalar store type %d", storage_type));
  }
  return TOP_UNDEFINED;
}

// Use the existing OP tag service to pair the high relocation with its
// consumer. The GOT path materializes the symbol itself before adding offsets.
static void Expand_Static_Address(TN *result, ST *symbol, INT64 offset, OPS *ops)
{
  if (ST_is_thread_local(symbol)) {
    ErrMsg(EC_Misc_User_Abort, "RV64 shared CG does not support TLS addresses");
    return;
  }
  const bool got = Gen_PIC_Shared &&
      (ST_export(symbol) == EXPORT_PREEMPTIBLE || ST_export(symbol) == EXPORT_OPTIONAL ||
       ST_is_weak_symbol(symbol));
  TN *high = Build_TN_Of_Mtype(Pointer_Mtype);
  const LABEL_IDX tag = Gen_Tag();
  Build_OP(got ? TOP_auipc_got : TOP_auipc_pcrel, high,
           Gen_Symbol_TN(symbol, got ? 0 : offset, TN_RELOC_NONE), ops);
  Set_OP_Tag(OPS_last(ops), tag);
  TN *address = got && offset != 0 ? Build_TN_Of_Mtype(Pointer_Mtype) : result;
  Build_OP(got ? TOP_ld_pcrel : TOP_addi_pcrel, address, high, Gen_Tag_TN(tag), ops);
  if (address != result) {
    Expand_Add(result, address, Gen_Literal_TN(offset, 8), Pointer_Mtype, ops);
  }
}

// Preserve a symbolic frame displacement for late resolution. A static
// symbol instead uses a relocated address and a zero memory displacement.
static void Resolve_Symbol_Address(ST *symbol, INT64 offset, TN *&base, TN *&disp, OPS *ops)
{
  Allocate_Object(symbol);
  ST *base_symbol;
  INT64 base_offset;
  Base_Symbol_And_Offset_For_Addressing(symbol, offset, &base_symbol, &base_offset);
  if (base_symbol != SP_Sym && base_symbol != FP_Sym) {
    base = Build_TN_Of_Mtype(Pointer_Mtype);
    Expand_Static_Address(base, symbol, offset, ops);
    disp = Gen_Literal_TN(0, 4);
    return;
  }
  base = base_symbol == SP_Sym ? SP_TN : FP_TN;
  if (symbol != base_symbol) {
    disp = Gen_Symbol_TN(symbol, offset, TN_RELOC_NONE);
  } else if (ISA_LC_Value_In_Class(base_offset, LC_simm12)) {
    disp = Gen_Literal_TN(base_offset, 4);
  } else {
    TN *displacement = Build_TN_Of_Mtype(Pointer_Mtype);
    TN *address = Build_TN_Of_Mtype(Pointer_Mtype);
    Expand_Immediate(displacement, Gen_Literal_TN(base_offset, 8), TRUE, ops);
    Build_OP(TOP_add, address, base, displacement, ops);
    base = address;
    disp = Gen_Literal_TN(0, 4);
  }
}

// Select an aligned scalar load for a symbol in shared layout.
void Exp_Load(TYPE_ID result_type, TYPE_ID storage_type, TN *result, ST *symbol,
              INT64 offset, OPS *ops, VARIANT variant)
{
  FmtAssert(V_align_all(variant) == 0, ("RV64 scalar load requires an aligned access"));
  TN *base;
  TN *disp;
  Resolve_Symbol_Address(symbol, offset, base, disp, ops);
  Build_OP(Load_TOP(result_type, storage_type, result), result, base, disp, ops);
}

// Select an aligned scalar store for a symbol in shared layout.
void Exp_Store(TYPE_ID storage_type, TN *value, ST *symbol, INT64 offset,
               OPS *ops, VARIANT variant)
{
  FmtAssert(V_align_all(variant) == 0, ("RV64 scalar store requires an aligned access"));
  TN *base;
  TN *disp;
  Resolve_Symbol_Address(symbol, offset, base, disp, ops);
  Build_OP(Store_TOP(storage_type, value), value, base, disp, ops);
}

// Materialize the address selected by shared layout. Stack offsets remain
// symbolic until frame finalization and static symbols use relocation pairs.
void Exp_Lda(TYPE_ID, TN *result, ST *symbol, INT64 offset, OPERATOR, OPS *ops)
{
  TN *base;
  TN *disp;
  Resolve_Symbol_Address(symbol, offset, base, disp, ops);
  Build_OP(TOP_addi, result, base, disp, ops);
}

// Normalize an explicit displacement before register assignment.
static void Resolve_Displacement(TN *&base, TN *&disp, OPS *ops)
{
  if (TN_has_value(disp) && ISA_LC_Value_In_Class(TN_value(disp), LC_simm12)) return;
  TN *address = Build_TN_Of_Mtype(Pointer_Mtype);
  Expand_Add(address, base, disp, Pointer_Mtype, ops);
  base = address;
  disp = Gen_Literal_TN(0, 4);
}

void Expand_Load(OPCODE opcode, TN *result, TN *base, TN *disp, VARIANT, OPS *ops)
{
  Resolve_Displacement(base, disp, ops);
  Build_OP(Load_TOP(OPCODE_rtype(opcode), OPCODE_desc(opcode), result), result, base, disp, ops);
}

void Expand_Store(TYPE_ID type, TN *value, TN *base, TN *disp, VARIANT, OPS *ops)
{
  Resolve_Displacement(base, disp, ops);
  Build_OP(Store_TOP(type, value), value, base, disp, ops);
}

void Expand_Misaligned_Load(OPCODE, TN *, TN *, TN *, VARIANT, OPS *)
{
  ErrMsg(EC_Misc_User_Abort, "RV64 shared CG does not support unaligned loads");
}

void Expand_Misaligned_Store(TYPE_ID, TN *, TN *, TN *, VARIANT, OPS *)
{
  ErrMsg(EC_Misc_User_Abort, "RV64 shared CG does not support unaligned stores");
}

void Expand_Lda(TN *result, TN *symbol, OPS *ops)
{
  FmtAssert(TN_is_symbol(symbol), ("RV64 address expansion requires a symbol"));
  Exp_Lda(Pointer_Mtype, result, TN_var(symbol), TN_offset(symbol), OPR_LDA, ops);
}

// Determine whether an already based stack symbol needs late legalization.
BOOL Exp_Is_Large_Stack_Sym(ST *symbol, INT64 offset)
{
  ST *base;
  INT64 displacement;
  Base_Symbol_And_Offset_For_Addressing(symbol, offset, &base, &displacement);
  return (base == SP_Sym || base == FP_Sym) &&
         !ISA_LC_Value_In_Class(displacement, LC_simm12);
}

void Expand_Lda_Label(TN *, TN *, OPS *)
{
  ErrMsg(EC_Misc_User_Abort, "RV64 shared CG does not support addresses of local labels");
}

// The generic RV64 model offers no nonfaulting prefetch instruction.
void Exp_Prefetch(TOP, TN *, TN *, VARIANT, OPS *) {}

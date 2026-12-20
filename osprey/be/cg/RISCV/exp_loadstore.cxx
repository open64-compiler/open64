// Expand scalar RV64 addressing from shared symbol and frame layout.
// Frame displacements are legalized after shared frame layout. Assembler
// relocations resolve addresses of objects with static storage duration.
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
#include "targ_isa_subset.h"
#include "tn.h"
#include "tag.h"
#include "bb.h"
#include "tn_map.h"
#include "expand_riscv.h"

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
    case MTYPE_A4: return TOP_lw;
    case MTYPE_U4: return Is_Target_64bit() && MTYPE_byte_size(result_type) == 8
                              ? TOP_lwu : TOP_lw;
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
    case MTYPE_I4: case MTYPE_U4: case MTYPE_A4: return TOP_sw;
    case MTYPE_I8: case MTYPE_U8: case MTYPE_A8: return TOP_sd;
    case MTYPE_F4: return TN_is_float(value) ? TOP_fsw : TOP_sw;
    case MTYPE_F8: return TN_is_float(value) ? TOP_fsd : TOP_sd;
    default: FmtAssert(FALSE, ("unsupported RV64 scalar store type %d", storage_type));
  }
  return TOP_UNDEFINED;
}

// Use the existing OP tag service to pair the high relocation with its
// consumer. The high operand uses the shared assembler symbol spelling.
// The GOT path loads a pointer of the selected ABI width before adding offsets.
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
           Gen_Symbol_TN(symbol, got ? 0 : offset, TN_RELOC_RV64_NAMED_SYMBOL), ops);
  Set_OP_Tag(OPS_last(ops), tag);
  TN *address = got && offset != 0 ? Build_TN_Of_Mtype(Pointer_Mtype) : result;
  const TOP got_load = Is_Target_32bit() ? TOP_lw_pcrel : TOP_ld_pcrel;
  Build_OP(got ? got_load : TOP_addi_pcrel, address, high, Gen_Tag_TN(tag), ops);
  if (address != result) {
    Expand_Add(result, address, Gen_Literal_TN(offset, 8), Pointer_Mtype, ops);
  }
}

// A frame marker with this variant produces the private address of one
// memory operation. The late selector can then move the signed residue
// into that operation when it still directly follows the marker.
static const VARIANT Frame_Memory_Address = 1;

// Preserve frame symbols with a real allocated address result. Static
// symbols continue to use their relocation pairs. A supplied result is
// the destination of a standalone address expression.
static void Resolve_Symbol_Address(ST *symbol, INT64 offset, TN *&base, TN *&disp,
                                   OPS *ops, TN *result = NULL)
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
    TN *address = result ? result : Build_TN_Of_Mtype(Pointer_Mtype);
    Build_OP(TOP_frame_addr, address, base, Gen_Symbol_TN(symbol, offset, TN_RELOC_NONE), ops);
    if (result == NULL) OP_variant(OPS_last(ops)) = Frame_Memory_Address;
    base = address;
    disp = Gen_Literal_TN(0, 4);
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

// Use shared layout for both natural and split symbol-relative accesses.
void Exp_Load(TYPE_ID result_type, TYPE_ID storage_type, TN *result, ST *symbol,
              INT64 offset, OPS *ops, VARIANT variant)
{
  TN *base;
  TN *disp;
  Resolve_Symbol_Address(symbol, offset, base, disp, ops);
  const OPCODE opcode = OPCODE_make_op(OPR_ILOAD, result_type, storage_type);
  if (V_align_all(variant))
    Expand_Misaligned_Load(opcode, result, base, disp, variant, ops);
  else
    Expand_Load(opcode, result, base, disp, variant, ops);
}

// Use the same shared symbol layout for naturally aligned and split stores.
void Exp_Store(TYPE_ID storage_type, TN *value, ST *symbol, INT64 offset,
               OPS *ops, VARIANT variant)
{
  TN *base;
  TN *disp;
  Resolve_Symbol_Address(symbol, offset, base, disp, ops);
  if (V_align_all(variant))
    Expand_Misaligned_Store(storage_type, value, base, disp, variant, ops);
  else
    Expand_Store(storage_type, value, base, disp, variant, ops);
}

// Materialize the address selected by shared layout. Stack offsets remain
// symbolic until frame finalization and static symbols use relocation pairs.
void Exp_Lda(TYPE_ID, TN *result, ST *symbol, INT64 offset, OPERATOR, OPS *ops)
{
  TN *base;
  TN *disp;
  Resolve_Symbol_Address(symbol, offset, base, disp, ops, result);
  if (base != result || !TN_is_zero(disp)) {
    Build_OP(TOP_addi, result, base, disp, ops);
  }
}

// Replace a frame marker using only its assigned register. If its sole
// user is the adjacent memory operation, use that operation's immediate
// field for the signed residue. Otherwise compute the full address here.
static void Legalize_Frame_Address(BB *bb, OP *op, const hTN_MAP32 uses)
{
  TN *address = OP_result(op, 0);
  TN *base = OP_opnd(op, 0);
  TN *symbol = OP_opnd(op, 1);
  ST *frame_base;
  INT64 displacement;
  Base_Symbol_And_Offset_For_Addressing(TN_var(symbol), TN_offset(symbol),
                                       &frame_base, &displacement);
  FmtAssert((frame_base == SP_Sym && base == SP_TN) ||
            (frame_base == FP_Sym && base == FP_TN),
            ("RV64 frame address base changed after register allocation"));

  OPS expanded = OPS_EMPTY;
  OP *next = OP_next(op);
  bool folded = false;
  const INT64 low = RV64_Immediate_Low(displacement);
  if (OP_variant(op) == Frame_Memory_Address && !TN_is_dedicated(address) &&
      hTN_MAP32_Get(uses, address) == 2 && next && (OP_load(next) || OP_store(next))) {
    const INT base_index = OP_find_opnd_use(next, OU_base);
    const INT offset_index = OP_find_opnd_use(next, OU_offset);
    if (base_index >= 0 && offset_index >= 0 && OP_opnd(next, base_index) == address &&
        TN_is_zero(OP_opnd(next, offset_index))) {
      if (low == displacement) {
        Set_OP_opnd(next, base_index, base);
        Set_OP_opnd(next, offset_index, symbol);
      } else {
        const INT64 high = static_cast<INT64>(static_cast<UINT64>(displacement) -
                                             static_cast<UINT64>(low));
        RV64_Expand_Allocated_Immediate(address, high, &expanded);
        Build_OP(TOP_add, address, base, address, &expanded);
        Set_OP_opnd(next, offset_index, Gen_Literal_TN(low, 4));
      }
      folded = true;
    }
  }

  if (!folded) {
    if (low == displacement) {
      Build_OP(TOP_addi, address, base, Gen_Literal_TN(displacement, 4), &expanded);
    } else {
      RV64_Expand_Allocated_Immediate(address, displacement, &expanded);
      Build_OP(TOP_add, address, base, address, &expanded);
    }
  }

  OP *native_op;
  FOR_ALL_OPS_OPs_FWD(&expanded, native_op) OP_srcpos(native_op) = OP_srcpos(op);
  BB_Insert_Ops_Before(bb, op, &expanded);
  BB_Remove_Op(bb, op);
}

// Legalize before branch layout so PC accounting sees the native sequence.
// Count references to private addresses before rewriting their producers.
void RV64_Legalize_Frame_Addresses()
{
  hTN_MAP32 uses = hTN_MAP32_Create(&MEM_pu_pool);
  for (BB *bb = REGION_First_BB; bb; bb = BB_next(bb)) {
    for (OP *op = BB_first_op(bb); op; op = OP_next(op)) {
      if (OP_code(op) == TOP_frame_addr && OP_variant(op) == Frame_Memory_Address) {
        hTN_MAP32_Set(uses, OP_result(op, 0), 1);
      }
    }
  }
  for (BB *bb = REGION_First_BB; bb; bb = BB_next(bb)) {
    for (OP *op = BB_first_op(bb); op; op = OP_next(op)) {
      for (INT i = 0; i < OP_opnds(op); ++i) {
        TN *operand = OP_opnd(op, i);
        const INT count = hTN_MAP32_Get(uses, operand);
        if (count != 0) hTN_MAP32_Set(uses, operand, count + 1);
      }
    }
  }
  for (BB *bb = REGION_First_BB; bb; bb = BB_next(bb)) {
    for (OP *op = BB_first_op(bb); op; ) {
      OP *next = OP_next(op);
      if (OP_code(op) == TOP_frame_addr) Legalize_Frame_Address(bb, op, uses);
      op = next;
    }
  }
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

// Only scalar register values can be composed by these target hooks.
static bool Can_Split_Scalar(TYPE_ID type)
{
  return MTYPE_byte_size(type) > 0 && MTYPE_byte_size(type) <= 8 &&
         (MTYPE_is_integral(type) || type == MTYPE_A8 ||
          type == MTYPE_F4 || type == MTYPE_F8);
}

// Keep all byte displacements inside the native immediate field, computing
// a new base once when the last byte would cross the range boundary.
static INT Resolve_Byte_Sequence(TN *&base, TN *disp, INT bytes, OPS *ops)
{
  if (TN_has_value(disp) && ISA_LC_Value_In_Class(TN_value(disp), LC_simm12) &&
      ISA_LC_Value_In_Class(TN_value(disp) + bytes - 1, LC_simm12))
    return TN_value(disp);
  TN *address = Build_TN_Of_Mtype(Pointer_Mtype);
  Expand_Add(address, base, disp, Pointer_Mtype, ops);
  base = address;
  return 0;
}

// Assemble exactly the WHIRL object's bytes in target order. Convert to
// the signed or floating register representation only after the last load.
void Expand_Misaligned_Load(OPCODE opcode, TN *result, TN *base, TN *disp,
                            VARIANT variant, OPS *ops)
{
  const TYPE_ID type = OPCODE_desc(opcode);
  if (!Can_Split_Scalar(type)) {
    ErrMsg(EC_Misc_User_Abort, "RV64 unaligned load requires a scalar of at most eight bytes");
    return;
  }
  const INT bytes = MTYPE_byte_size(type);
  const INT start = Resolve_Byte_Sequence(base, disp, bytes, ops);
  TN *value = Zero_TN;
  for (INT i = 0; i < bytes; ++i) {
    TN *part = Build_TN_Of_Mtype(Pointer_Mtype);
    Build_OP(TOP_lbu, part, base, Gen_Literal_TN(start + i, 4), ops);
    if (V_volatile(variant)) Set_OP_volatile(OPS_last(ops));
    const INT significance = Target_Byte_Sex == BIG_ENDIAN ? bytes - 1 - i : i;
    if (significance != 0) {
      TN *shifted = Build_TN_Of_Mtype(Pointer_Mtype);
      Expand_Shift(shifted, part, Gen_Literal_TN(8 * significance, 4),
                   Pointer_Mtype, shift_left, ops);
      part = shifted;
    }
    if (i == 0) {
      value = part;
    } else {
      TN *joined = Build_TN_Of_Mtype(Pointer_Mtype);
      Expand_Binary_Or(joined, value, part, Pointer_Mtype, ops);
      value = joined;
    }
  }

  if (TN_is_float(result)) {
    Build_OP(type == MTYPE_F4 ? TOP_fmv_w_x : TOP_fmv_d_x, result, value, ops);
  } else {
    // LW sign-extends word carriers, including U4 held in a 32-bit TN.
    const TYPE_ID result_type = OPCODE_rtype(opcode);
    const bool sign = MTYPE_is_signed(type) ||
                      (bytes == 4 && MTYPE_byte_size(result_type) == 4);
    Expand_Convert_Length(result, value, Gen_Literal_TN(bytes * 8, 4),
                          result_type, sign, ops);
  }
}

// Split the scalar bit pattern into byte stores. This never touches padding
// outside the object and does not use a read-modify-write on neighboring bytes.
void Expand_Misaligned_Store(TYPE_ID type, TN *value, TN *base, TN *disp,
                             VARIANT variant, OPS *ops)
{
  if (!Can_Split_Scalar(type)) {
    ErrMsg(EC_Misc_User_Abort, "RV64 unaligned store requires a scalar of at most eight bytes");
    return;
  }
  if (TN_is_float(value)) {
    TN *bits = Build_TN_Of_Mtype(Pointer_Mtype);
    Build_OP(type == MTYPE_F4 ? TOP_fmv_x_w : TOP_fmv_x_d, bits, value, ops);
    value = bits;
  } else {
    value = RV64_Integral_Operand(value, Pointer_Mtype, ops);
  }
  const INT bytes = MTYPE_byte_size(type);
  const INT start = Resolve_Byte_Sequence(base, disp, bytes, ops);
  for (INT i = 0; i < bytes; ++i) {
    TN *part = value;
    const INT significance = Target_Byte_Sex == BIG_ENDIAN ? bytes - 1 - i : i;
    if (significance != 0) {
      part = Build_TN_Of_Mtype(Pointer_Mtype);
      Expand_Shift(part, value, Gen_Literal_TN(8 * significance, 4),
                   Pointer_Mtype, shift_lright, ops);
    }
    Build_OP(TOP_sb, part, base, Gen_Literal_TN(start + i, 4), ops);
    if (V_volatile(variant)) Set_OP_volatile(OPS_last(ops));
  }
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

// Only an ISA with Zicbop can emit native prefetch instructions.
// Select the access direction from the shared WHIRL prefetch flags. Use
// the encoded displacement only if the low five bits are zero. Otherwise
// form the address in a register and use a zero displacement.
void Exp_Prefetch(TOP, TN *base, TN *offset, VARIANT variant, OPS *ops)
{
  const TOP top = PF_GET_READ(V_pf_flags(variant)) ? TOP_prefetch_r : TOP_prefetch_w;
  if (!ISA_SUBSET_Member(ISA_SUBSET_Value, top))
    return;
  if (!TN_has_value(offset) || !ISA_LC_Value_In_Class(TN_value(offset), LC_simm12) ||
      (TN_value(offset) & 31) != 0) {
    TN *address = Build_TN_Of_Mtype(Pointer_Mtype);
    Expand_Add(address, base, offset, Pointer_Mtype, ops);
    base = address;
    offset = Gen_Literal_TN(0, 4);
  }
  Build_OP(top, RV64_Integral_Operand(base, Pointer_Mtype, ops), offset, ops);
}

// Translate the typed address consumed by a shared intrinsic call. Cache
// block effects remain on the machine operation through scheduling.
BOOL RV64_Expand_Cache_Intrinsic(INTRINSIC id, TN *address, OPS *ops)
{
  TOP top;
  switch (id) {
    case INTRN_RISCV_CBO_CLEAN: top = TOP_cbo_clean; break;
    case INTRN_RISCV_CBO_FLUSH: top = TOP_cbo_flush; break;
    case INTRN_RISCV_CBO_INVAL: top = TOP_cbo_inval; break;
    case INTRN_RISCV_CBO_ZERO: top = TOP_cbo_zero; break;
    case INTRN_RISCV_PREFETCH_I: top = TOP_prefetch_i; break;
    default: return FALSE;
  }
  if (!ISA_SUBSET_Member(ISA_SUBSET_Value, top)) {
    ErrMsg(EC_Misc_User_Abort, "RV64 cache management intrinsic requires its ISA extension");
    return TRUE;
  }
  if (address == NULL) {
    ErrMsg(EC_Misc_User_Abort, "RV64 cache management intrinsic requires an address");
    return TRUE;
  }
  TN *base = RV64_Integral_Operand(address, Pointer_Mtype, ops);
  if (top == TOP_prefetch_i)
    Build_OP(top, base, Gen_Literal_TN(0, 4), ops);
  else
    Build_OP(top, base, ops);
  return TRUE;
}

// The caller owns the evaluated address. Issue one observable word read
// and return its TN for shared result handling, including discarded calls.
TN *RISCV_Expand_Event_Load(TN *address, OPS *ops)
{
  if (!ISA_SUBSET_Member(ISA_SUBSET_Value, TOP_cv_elw)) {
    ErrMsg(EC_Misc_User_Abort, "event load requires the RV32 XCVelw extension");
    return NULL;
  }
  TN *base = RV64_Integral_Operand(address, Pointer_Mtype, ops);
  TN *result = Build_TN_Of_Mtype(MTYPE_U4);
  Build_OP(TOP_cv_elw, result, base, Gen_Literal_TN(0, 4), ops);
  Set_OP_volatile(OPS_last(ops));
  return result;
}

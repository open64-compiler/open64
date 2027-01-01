// Expand admitted RV64 WHIRL operations through shared CG.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include "defs.h"
#include "errors.h"
#include "config.h"
#include "erglob.h"
#include "cgexp.h"
#include "cgexp_internals.h"
#include "op.h"
#include "targ_isa_lits.h"
#include "targ_isa_subset.h"
#include "tn.h"
#include "tracing.h"
#include "fp_opcode.h"
#include "expand_riscv.h"
#include "targ_const.h"
#include "targ_const_private.h"
#include "wn.h"

extern BOOL Trace_Exp;
BOOL Reuse_Temp_TNs = FALSE;

// Use the existing literal materializer when the selected OP requires a
// register input. Return existing register operands directly.
TN *RV64_Integral_Operand(TN *operand, TYPE_ID type, OPS *ops)
{
  if (TN_is_register(operand)) return operand;
  TN *result = Build_TN_Of_Mtype(type);
  Expand_Immediate(result, operand, TRUE, ops);
  return result;
}

// Follow the shared expansion trace setting at the start of each region.
void Init_CG_Expand()
{
  Trace_Exp = Get_Trace(TP_CGEXP, 1);
}

// Append a word or XLEN add. RV32 uses base ADD for all native words.
// Address-typed stack adjustments use XLEN.
// A legal 12-bit literal uses ADDI. Other operands are materialized as
// needed before allocation.
// The result TN may be unallocated so shared CG can assign its register.
void Expand_Add(TN *result, TN *first, TN *second, TYPE_ID mtype, OPS *ops)
{
  const BOOL word = mtype == MTYPE_I4 || mtype == MTYPE_U4;
  const bool word_instruction = word && Is_Target_64bit();
  FmtAssert(word || mtype == Pointer_Mtype || mtype == MTYPE_I8 ||
            mtype == MTYPE_U8 || mtype == MTYPE_A8,
            ("RISC-V CG integer add requires an integer or address result"));
  if (TN_is_constant(first)) {
    TN *literal = first;
    first = second;
    second = literal;
  }
  first = RV64_Integral_Operand(first, mtype, ops);
  if (TN_has_value(second) && ISA_LC_Value_In_Class(TN_value(second), LC_simm12))
    Build_OP(word_instruction ? TOP_addiw : TOP_addi, result, first, second, ops);
  else
    Build_OP(word_instruction ? TOP_addw : TOP_add, result, first,
             RV64_Integral_Operand(second, mtype, ops), ops);
}

// Append a word or XLEN subtract. Shared frame finalization supplies a
// register or a small literal, so stack adjustment needs no new TNs
// after allocation. Other literals are materialized before allocation.
void Expand_Sub(TN *result, TN *first, TN *second, TYPE_ID mtype, OPS *ops)
{
  const BOOL word = mtype == MTYPE_I4 || mtype == MTYPE_U4;
  const bool word_instruction = word && Is_Target_64bit();
  FmtAssert(word || mtype == Pointer_Mtype || mtype == MTYPE_I8 ||
            mtype == MTYPE_U8 || mtype == MTYPE_A8,
            ("RISC-V CG integer subtract requires an integer or address result"));

  if (TN_has_value(first)) {
    TN *source = first;
    first = Build_TN_Of_Mtype(mtype);
    Expand_Immediate(first, source, TRUE, ops);
  }
  FmtAssert(TN_is_register(first), ("RV64 subtraction requires a register or integer literal"));

  if (TN_has_value(second)) {
    const INT64 value = TN_value(second);
    if (value >= -2047 && value <= 2048) {
      Build_OP(word_instruction ? TOP_addiw : TOP_addi, result, first,
               Gen_Literal_TN(-value, 4), ops);
      return;
    }
    TN *source = second;
    second = Build_TN_Of_Mtype(mtype);
    Expand_Immediate(second, source, TRUE, ops);
  }
  FmtAssert(TN_is_register(second), ("RV64 subtraction requires a register or integer literal"));
  Build_OP(word_instruction ? TOP_subw : TOP_sub, result, first, second, ops);
}

// Transfer raw LP64 or constant bits to the caller's FPR. The single
// precision move also boxes the payload in the wider register.
static void Move_To_Floating(TN *result, TN *input, TYPE_ID type, OPS *ops)
{
  Build_OP(type == MTYPE_F4 ? TOP_fmv_w_x : TOP_fmv_d_x, result, input, ops);
}

// LP64 transports FP values as bits in GPRs. Use a new allocatable TN
// only for a bank crossing, preserving the input and the FP payload.
TN *RV64_Floating_Operand(TN *input, TYPE_ID type, OPS *ops)
{
  if (TN_is_float(input))
    return input;
  TN *value = Build_TN_Of_Mtype(type);
  Move_To_Floating(value, input, type, ops);
  return value;
}

// Publish a temporary FP result into the supplied integer ABI destination.
// An operation that defined its destination directly needs no transfer.
void RV64_Finish_Floating_Result(TN *result, TN *value, TYPE_ID type, OPS *ops)
{
  if (value != result)
    Build_OP(type == MTYPE_F4 ? TOP_fmv_x_w : TOP_fmv_x_d, result, value, ops);
}

// Append a scalar F/D operation. Float values assigned to integer ABI
// registers cross register banks as bits. Comparisons still produce an
// integer Boolean, with the architectural NaN behavior.
void Expand_Flop(OPCODE opcode, TN *result, TN *first, TN *second, TN *, OPS *ops)
{
  const TOP top = RV64_Floating_Binary_TOP(opcode);
  FmtAssert(top != TOP_UNDEFINED, ("unsupported RV64 floating-point operation"));
  const TYPE_ID result_type = OPCODE_rtype(opcode);
  const bool floating_result = MTYPE_is_float(result_type);
  const TYPE_ID operand_type = floating_result ? result_type : OPCODE_desc(opcode);
  first = RV64_Floating_Operand(first, operand_type, ops);
  second = RV64_Floating_Operand(second, operand_type, ops);
  TN *op_result = floating_result && !TN_is_float(result)
      ? Build_TN_Of_Mtype(result_type) : result;
  const OPERATOR op = OPCODE_operator(opcode);
  if (op == OPR_NE) {
    // IEEE inequality is true for unordered operands as well as unequal ones.
    TN *equal = Build_TN_Of_Mtype(OPCODE_rtype(opcode));
    Build_OP(top, equal, first, second, ops);
    Build_OP(TOP_xori, result, equal, Gen_Literal_TN(1, 4), ops);
  } else if (op == OPR_GT || op == OPR_GE) {
    Build_OP(top, op_result, second, first, ops);
  } else {
    Build_OP(top, op_result, first, second, ops);
  }
  RV64_Finish_Floating_Result(result, op_result, result_type, ops);
}

// Materialize an integer through signed 12-bit chunks. Post-allocation
// frame expansion owns one GPR for the entire sequence. RV32 LUI/ADDI
// reconstructs one word modulo XLEN.
static void Expand_Integer_Immediate(TN *result, INT64 value, bool allocated, OPS *ops)
{
  if (Is_Target_32bit()) value = static_cast<INT32>(value);
  if (ISA_LC_Value_In_Class(value, LC_simm12)) {
    Build_OP(TOP_addi, result, Zero_TN, Gen_Literal_TN(value, 4), ops);
    return;
  }
  const INT64 low = RV64_Immediate_Low(value);
  const INT64 upper = value / 4096 + (value % 4096 - low) / 4096;
  const bool word = INT32(value) == value;
  TN *high = !allocated && (low != 0 || !word) ? Build_TN_Like(result) : result;
  if (word) {
    Build_OP(TOP_lui, high, Gen_Literal_TN(upper & 0xfffff, 4), ops);
  } else {
    TN *chunk = allocated ? result : Build_TN_Like(result);
    Expand_Integer_Immediate(chunk, upper, allocated, ops);
    TN *shifted = low != 0 ? high : result;
    Build_OP(TOP_slli, shifted, chunk, Gen_Literal_TN(12, 4), ops);
  }
  if (low != 0) {
    Build_OP(word && Is_Target_64bit() ? TOP_addiw : TOP_addi,
             result, high, Gen_Literal_TN(low, 4), ops);
  }
}

// Expand a literal while ordinary CG can still allocate intermediate TNs.
void Expand_Immediate(TN *result, TN *source, BOOL, OPS *ops)
{
  FmtAssert(TN_has_value(source), ("RV64 immediate expansion requires an integer literal"));
  Expand_Integer_Immediate(result, TN_value(source), false, ops);
}

// Build a literal in one assigned register during late frame legalization.
void RV64_Expand_Allocated_Immediate(TN *result, INT64 value, OPS *ops)
{
  FmtAssert(TN_register(result) != REGISTER_UNDEFINED,
            ("RV64 late immediate expansion needs an assigned register"));
  Expand_Integer_Immediate(result, value, true, ops);
}

// Preserve register bits, including scalar FP values crossing the LP64
// call boundary. Only copies within one register class can be coalesced.
void Expand_Copy(TN *result, TN *source, TYPE_ID type, OPS *ops)
{
  if (TN_has_value(source)) {
    Expand_Immediate(result, source, TRUE, ops);
    return;
  }
  FmtAssert(TN_is_register(source), ("RV64 copy requires a register or literal"));
  if (TN_register_class(result) != TN_register_class(source)) {
    FmtAssert((type == MTYPE_F4 || type == MTYPE_F8) &&
              ((TN_is_float(result) && TN_register_class(source) == ISA_REGISTER_CLASS_integer) ||
               (TN_is_float(source) && TN_register_class(result) == ISA_REGISTER_CLASS_integer)),
              ("RV64 cross-class copy requires an integer and a scalar FP register"));
    if (TN_is_float(result))
      Move_To_Floating(result, source, type, ops);
    else
      RV64_Finish_Floating_Result(result, source, type, ops);
    return;
  }
  if (TN_register_class(source) == ISA_REGISTER_CLASS_integer) {
    Build_OP(TOP_addi, result, source, Gen_Literal_TN(0, 4), ops);
  } else {
    FmtAssert(type == MTYPE_F4 || type == MTYPE_F8, ("RV64 copy requires integer or scalar FP registers"));
    Build_OP(type == MTYPE_F4 ? TOP_fsgnj_s : TOP_fsgnj_d, result, source, source, ops);
  }
  Set_OP_copy(OPS_last(ops));
}

// Infer transfer width from the floating endpoint. LP64 GPRs hold both
// single and double payloads in a full-width integer register.
void Exp_COPY(TN *result, TN *source, OPS *ops)
{
  TN *fp = TN_is_float(result) ? result : source;
  const TYPE_ID type = TN_is_register(fp) && TN_is_float(fp)
    ? (TN_size(fp) == 4 ? MTYPE_F4 : MTYPE_F8) : MTYPE_U8;
  Expand_Copy(result, source, type, ops);
}

// Preserve the shared frame-size placeholder until frame finalization.
void Exp_Spadjust(TN *result, TN *size, VARIANT variant, OPS *ops)
{
  Build_OP(TOP_spadjust, result, SP_TN, size, ops);
  OP_variant(OPS_last(ops)) = variant;
}

// Append one native nop for clients that request an architectural nop.
void Exp_Noop(OPS *ops)
{
  Build_OP(TOP_nop, ops);
}

void Exp_Immediate(TN *result, TN *source, BOOL is_signed, OPS *ops)
{
  Expand_Immediate(result, source, is_signed, ops);
}

// Sign injection negates without quieting NaNs. Keep both operands and
// the instruction result in FPRs even when the ABI uses a GPR.
void Expand_Neg(TN *result, TN *source, TYPE_ID type, OPS *ops)
{
  if (type == MTYPE_F4 || type == MTYPE_F8) {
    source = RV64_Floating_Operand(source, type, ops);
    TN *value = TN_is_float(result) ? result : Build_TN_Of_Mtype(type);
    Build_OP(type == MTYPE_F4 ? TOP_fsgnjn_s : TOP_fsgnjn_d, value, source, source, ops);
    RV64_Finish_Floating_Result(result, value, type, ops);
  } else {
    Expand_Sub(result, Zero_TN, source, type, ops);
  }
}

// RV64 word shifts sign-extend; RV32 shifts operate at native word width.
void Expand_Shift(TN *result, TN *value, TN *count, TYPE_ID type,
                  SHIFT_DIRECTION direction, OPS *ops)
{
  static const TOP reg[2][3] = {
    { TOP_sllw, TOP_sraw, TOP_srlw }, { TOP_sll, TOP_sra, TOP_srl }
  };
  static const TOP imm[2][3] = {
    { TOP_slliw, TOP_sraiw, TOP_srliw }, { TOP_slli, TOP_srai, TOP_srli }
  };
  const BOOL full = MTYPE_byte_size(type) == 8;
  const BOOL native = full || Is_Target_32bit();
  TN *input = RV64_Integral_Operand(value, type, ops);
  if (TN_has_value(count)) {
    const INT64 shift = TN_value(count) & (full && Is_Target_64bit() ? 63 : 31);
    Build_OP(imm[native][direction], result, input, Gen_Literal_TN(shift, 4), ops);
  } else {
    Build_OP(reg[native][direction], result, input, count, ops);
  }
}

// The no-M constant multiply path covers native RV32 integers and addresses.
static BOOL RV32_Is_Word_Product(TYPE_ID type)
{
  return Is_Target_32bit() && (type == MTYPE_I4 || type == MTYPE_U4 || type == MTYPE_A4);
}

// Shared CG already retains the right literal. Keep a left literal when
// the right operand is not a literal, so CG never receives two immediates.
// Scalar CORE-V intrinsics keep their own operand rules.
BOOL Target_Has_Immediate_Operand(WN *parent, WN *expression)
{
  if (WN_operator(parent) == OPR_MPY && RV32_Is_Word_Product(WN_rtype(parent)) &&
      !ISA_SUBSET_Member(ISA_SUBSET_Value, TOP_mul) && WN_kid0(parent) == expression &&
      WN_operator(WN_kid1(parent)) != OPR_INTCONST)
    return TRUE;
  return RISCV_CORE_V_Has_Immediate_Operand(parent, expression);
}

// Use the native multiply when legal, or shared word expansion for an
// RV32 constant. Diagnose other products before emitting an illegal OP.
void Expand_Multiply(TN *result, TN *lhs, TN *rhs, TYPE_ID type, OPS *ops)
{
  const TOP multiply = Is_Target_32bit() || MTYPE_byte_size(type) == 8 ? TOP_mul : TOP_mulw;
  if (!ISA_SUBSET_Member(ISA_SUBSET_Value, multiply)) {
    if (RV32_Is_Word_Product(type)) {
      const BOOL right_is_constant = TN_has_value(rhs);
      TN *coefficient = right_is_constant ? rhs : lhs;
      TN *source = right_is_constant ? lhs : rhs;
      // WHIRL/TN can present the unsigned top bit as a negative host value.
      if (TN_has_value(coefficient) &&
          CG_Expand_Word_Constant_Multiply(result, RV64_Integral_Operand(source, type, ops),
              static_cast<UINT32>(TN_value(coefficient)), type, ops))
        return;
    }
    ErrMsg(EC_Misc_User_Abort, Is_Target_32bit()
        ? "RV32I CG does not yet lower multiply, divide or remainder to runtime calls"
        : "RV64I CG requires M or a runtime call for this multiply");
    return;
  }
  Build_OP(multiply, result,
           RV64_Integral_Operand(lhs, type, ops), RV64_Integral_Operand(rhs, type, ops), ops);
}

void Expand_High_Multiply(TN *result, TN *lhs, TN *rhs, TYPE_ID type, OPS *ops)
{
  lhs = RV64_Integral_Operand(lhs, type, ops);
  rhs = RV64_Integral_Operand(rhs, type, ops);
  if (MTYPE_byte_size(type) == 8) {
    Build_OP(MTYPE_is_signed(type) ? TOP_mulh : TOP_mulhu, result, lhs, rhs, ops);
  } else {
    if (!MTYPE_is_signed(type)) {
      TN *first = Build_TN_Of_Mtype(MTYPE_U8);
      TN *second = Build_TN_Of_Mtype(MTYPE_U8);
      TN *width = Gen_Literal_TN(32, 4);
      Expand_Convert_Length(first, lhs, width, MTYPE_U8, FALSE, ops);
      Expand_Convert_Length(second, rhs, width, MTYPE_U8, FALSE, ops);
      lhs = first;
      rhs = second;
    }
    TN *product = Build_TN_Of_Mtype(MTYPE_U8);
    Build_OP(TOP_mul, product, lhs, rhs, ops);
    Build_OP(TOP_srai, result, product, Gen_Literal_TN(32, 4), ops);
  }
}

// The base ISA has register forms for all ordinary bitwise operators.
static void Binary_Register(TOP top, TN *result, TN *lhs, TN *rhs, TYPE_ID type, OPS *ops)
{
  lhs = RV64_Integral_Operand(lhs, type, ops);
  rhs = RV64_Integral_Operand(rhs, type, ops);
  Build_OP(top, result, lhs, rhs, ops);
}

void Expand_Binary_And(TN *r, TN *a, TN *b, TYPE_ID t, OPS *ops)
{ Binary_Register(TOP_and, r, a, b, t, ops); }
void Expand_Binary_Or(TN *r, TN *a, TN *b, TYPE_ID t, OPS *ops)
{ Binary_Register(TOP_or, r, a, b, t, ops); }
void Expand_Binary_Xor(TN *r, TN *a, TN *b, TYPE_ID t, OPS *ops)
{ Binary_Register(TOP_xor, r, a, b, t, ops); }

void Expand_Binary_Complement(TN *result, TN *source, TYPE_ID type, OPS *ops)
{
  Build_OP(TOP_xori, result, RV64_Integral_Operand(source, type, ops),
           Gen_Literal_TN(-1, 4), ops);
}

void Expand_Binary_Nor(TN *result, TN *lhs, TN *rhs, TYPE_ID type, OPS *ops)
{
  TN *uncomplemented = Build_TN_Of_Mtype(type);
  Expand_Binary_Or(uncomplemented, lhs, rhs, type, ops);
  Expand_Binary_Complement(result, uncomplemented, type, ops);
}

void Expand_Logical_Not(TN *result, TN *input, VARIANT, OPS *ops)
{
  Build_OP(TOP_sltiu, result, RV64_Integral_Operand(input, Pointer_Mtype, ops),
           Gen_Literal_TN(1, 4), ops);
}

static void Boolize(TN *result, TN *input, OPS *ops)
{
  Build_OP(TOP_sltu, result, Zero_TN, RV64_Integral_Operand(input, Pointer_Mtype, ops), ops);
}

void Expand_Logical_And(TN *result, TN *lhs, TN *rhs, VARIANT, OPS *ops)
{
  TN *first = Build_TN_Of_Mtype(Pointer_Mtype);
  TN *second = Build_TN_Of_Mtype(Pointer_Mtype);
  Boolize(first, lhs, ops);
  Boolize(second, rhs, ops);
  Build_OP(TOP_and, result, first, second, ops);
}

void Expand_Logical_Or(TN *result, TN *lhs, TN *rhs, VARIANT, OPS *ops)
{
  TN *combined = Build_TN_Of_Mtype(Pointer_Mtype);
  Expand_Binary_Or(combined, lhs, rhs, Pointer_Mtype, ops);
  Boolize(result, combined, ops);
}

void Expand_Int_Less(TN *r, TN *a, TN *b, TYPE_ID t, OPS *ops)
{ Binary_Register(MTYPE_is_signed(t) ? TOP_slt : TOP_sltu, r, a, b, t, ops); }
void Expand_Int_Greater(TN *r, TN *a, TN *b, TYPE_ID t, OPS *ops)
{ Expand_Int_Less(r, b, a, t, ops); }

// Invert normalized compare results to implement the complementary relation.
static void Compare_Not_Less(TN *r, TN *a, TN *b, TYPE_ID t, OPS *ops)
{
  TN *less = Build_TN_Of_Mtype(Pointer_Mtype);
  Expand_Int_Less(less, a, b, t, ops);
  Build_OP(TOP_xori, r, less, Gen_Literal_TN(1, 4), ops);
}

void Expand_Int_Less_Equal(TN *r, TN *a, TN *b, TYPE_ID t, OPS *ops)
{ Compare_Not_Less(r, b, a, t, ops); }
void Expand_Int_Greater_Equal(TN *r, TN *a, TN *b, TYPE_ID t, OPS *ops)
{ Compare_Not_Less(r, a, b, t, ops); }

void Expand_Int_Equal(TN *r, TN *a, TN *b, TYPE_ID t, OPS *ops)
{
  TN *difference = Build_TN_Of_Mtype(Pointer_Mtype);
  Expand_Binary_Xor(difference, a, b, t, ops);
  Expand_Logical_Not(r, difference, V_NONE, ops);
}

void Expand_Int_Not_Equal(TN *r, TN *a, TN *b, TYPE_ID t, OPS *ops)
{
  TN *difference = Build_TN_Of_Mtype(Pointer_Mtype);
  Expand_Binary_Xor(difference, a, b, t, ops);
  Boolize(r, difference, ops);
}

void Expand_Bool_Equal(TN *r, TN *a, TN *b, OPS *ops)
{ Expand_Int_Equal(r, a, b, Pointer_Mtype, ops); }
void Expand_Bool_Not_Equal(TN *r, TN *a, TN *b, OPS *ops)
{ Expand_Int_Not_Equal(r, a, b, Pointer_Mtype, ops); }
void Expand_Bool_To_Int(TN *r, TN *input, TYPE_ID, OPS *ops)
{ Boolize(r, input, ops); }

// Retain the low requested bits and extend them to XLEN.
void Expand_Convert_Length(TN *r, TN *input, TN *length, TYPE_ID type, BOOL sign, OPS *ops)
{
  FmtAssert(TN_has_value(length), ("RV64 conversion requires a fixed length"));
  const INT64 bits = TN_value(length);
  const INT xlen = Pointer_Size * 8;
  FmtAssert(bits > 0 && bits <= xlen, ("RISC-V conversion width is out of range"));
  if (bits == xlen) {
    Expand_Copy(r, input, type, ops);
    return;
  }
  TN *shifted = Build_TN_Of_Mtype(Pointer_Mtype);
  TN *count = Gen_Literal_TN(xlen - bits, 4);
  Build_OP(TOP_slli, shifted, RV64_Integral_Operand(input, Pointer_Mtype, ops), count, ops);
  Build_OP(sign ? TOP_srai : TOP_srli, r, shifted, count, ops);
}

// Move an FP arm to an integer temporary without arithmetic conversion.
// Integer ABI carriers already contain the payload and need no bank transfer.
static TN *Select_Operand_Bits(TN *value, TYPE_ID type, OPS *ops)
{
  if (!TN_is_register(value) || !TN_is_float(value))
    return RV64_Integral_Operand(value, type, ops);
  TN *bits = Build_TN_Of_Mtype(Pointer_Mtype);
  RV64_Finish_Floating_Result(bits, value, type, ops);
  return bits;
}

// Select raw operand bits using the existing GPR Boolean mask. An FP
// comparison also produces a GPR predicate. Preserve the chosen operand's
// signed zero and NaN payload, including when the result aliases an arm.
void Expand_Select(TN *r, TN *condition, TN *yes, TN *no, TYPE_ID type, BOOL float_condition, OPS *ops)
{
  if (float_condition || (MTYPE_is_float(type) &&
      (type != MTYPE_F4 && (type != MTYPE_F8 || !Is_Target_64bit())))) {
    ErrMsg(EC_Misc_User_Abort, "RISC-V select requires a GPR predicate and an XLEN-sized scalar payload");
    return;
  }
  yes = Select_Operand_Bits(yes, type, ops);
  no = Select_Operand_Bits(no, type, ops);
  TN *bits = TN_is_float(r) ? Build_TN_Of_Mtype(Pointer_Mtype) : r;
  TN *predicate = Build_TN_Of_Mtype(Pointer_Mtype);
  TN *mask = Build_TN_Of_Mtype(Pointer_Mtype);
  TN *difference = Build_TN_Of_Mtype(Pointer_Mtype);
  TN *selected = Build_TN_Of_Mtype(Pointer_Mtype);
  Boolize(predicate, condition, ops);
  Build_OP(TOP_sub, mask, Zero_TN, predicate, ops);
  Build_OP(TOP_xor, difference, yes, no, ops);
  Build_OP(TOP_and, selected, difference, mask, ops);
  Build_OP(TOP_xor, bits, no, selected, ops);
  if (bits != r)
    Move_To_Floating(r, bits, type, ops);
}

BOOL Check_Select_Expansion(OPCODE) { return FALSE; }

void Exp_Select_And_Condition(OPCODE select, TN *r, TN *yes, TN *no,
                             OPCODE cmp, TN *a, TN *b, VARIANT variant, OPS *ops)
{
  TN *condition = Build_TN_Of_Mtype(OPCODE_rtype(cmp));
  Exp_OP3v(cmp, condition, a, b, NULL, variant, ops);
  Expand_Select(r, condition, yes, no, OPCODE_rtype(select), FALSE, ops);
}

// Expand an admitted floating MIN using the F/D operation's NaN/zero
// semantics. Integer minima use the existing compare and select sequence.
void Expand_Min(TN *r, TN *a, TN *b, TYPE_ID t, OPS *ops)
{
  if (t == MTYPE_F4 || t == MTYPE_F8) {
    Expand_Flop(OPCODE_make_op(OPR_MIN, t, MTYPE_V), r, a, b, NULL, ops);
    return;
  }
  TN *condition = Build_TN_Of_Mtype(Pointer_Mtype);
  Expand_Int_Less(condition, a, b, t, ops);
  Expand_Select(r, condition, a, b, t, FALSE, ops);
}

// Use the same FP register-bank handling as other scalar arithmetic.
void Expand_Max(TN *r, TN *a, TN *b, TYPE_ID t, OPS *ops)
{
  if (t == MTYPE_F4 || t == MTYPE_F8) {
    Expand_Flop(OPCODE_make_op(OPR_MAX, t, MTYPE_V), r, a, b, NULL, ops);
    return;
  }
  TN *condition = Build_TN_Of_Mtype(Pointer_Mtype);
  Expand_Int_Less(condition, a, b, t, ops);
  Expand_Select(r, condition, b, a, t, FALSE, ops);
}
void Expand_MinMax(TN *minimum, TN *maximum, TN *a, TN *b, TYPE_ID t, OPS *ops)
{
  Expand_Min(minimum, a, b, t, ops);
  Expand_Max(maximum, a, b, t, ops);
}
void Expand_Abs(TN *r, TN *input, TYPE_ID t, OPS *ops)
{
  if (MTYPE_is_float(t)) {
    ErrMsg(EC_Misc_User_Abort, "RV64 shared CG does not support floating-point absolute value");
    return;
  }
  TN *negative = Build_TN_Of_Mtype(t);
  Expand_Neg(negative, input, t, ops);
  Expand_Max(r, input, negative, t, ops);
}

// Materialize the TCON bits in the supplied register class. LP64 can
// return an F4 or F8 in an integer TN. Move the bits only for an FP TN.
void Expand_Const(TN *result, TN *source, TYPE_ID type, OPS *ops)
{
  FmtAssert(TN_is_symbol(source), ("RV64 constant expansion requires a TCON symbol"));
  const TCON value = STC_val(TN_var(source));
  if (MTYPE_is_integral(type)) {
    Expand_Immediate(result, Gen_Literal_TN(Targ_To_Host(value), 8),
                     MTYPE_is_signed(type), ops);
  } else if (type == MTYPE_F4 || type == MTYPE_F8) {
    INT64 bits;
    if (type == MTYPE_F4) {
      bits = static_cast<INT32>(TCON_word0(value));
    } else {
      memcpy(&bits, &TCON_R8(value), sizeof(bits));
    }
    TN *integer = TN_is_float(result) ? Build_TN_Of_Mtype(MTYPE_I8) : result;
    Expand_Immediate(integer, Gen_Literal_TN(bits, 8), TRUE, ops);
    if (integer != result)
      Move_To_Floating(result, integer, type, ops);
  } else {
    ErrMsg(EC_Misc_User_Abort, "RV64 shared CG does not support this constant type");
  }
}

// WHIRL bit offsets use least-significant-bit numbering on RV64.
void Exp_Extract_Bits(TYPE_ID rtype, TYPE_ID, UINT offset, UINT size,
                      TN *result, TN *source, OPS *ops)
{
  const UINT xlen = Pointer_Size * 8;
  FmtAssert(size > 0 && offset < xlen && size <= xlen - offset,
            ("RISC-V extraction field outside XLEN"));
  TN *shifted = Build_TN_Of_Mtype(Pointer_Mtype);
  Expand_Shift(shifted, source, Gen_Literal_TN(offset, 4), Pointer_Mtype, shift_lright, ops);
  Expand_Convert_Length(result, shifted, Gen_Literal_TN(size, 4), rtype,
                        MTYPE_is_signed(rtype), ops);
}

void Exp_Deposit_Bits(TYPE_ID rtype, TYPE_ID, UINT offset, UINT size,
                      TN *result, TN *base, TN *field, OPS *ops)
{
  const UINT xlen = Pointer_Size * 8;
  FmtAssert(size > 0 && offset < xlen && size <= xlen - offset,
            ("RISC-V deposit field outside XLEN"));
  TN *incoming = Build_TN_Of_Mtype(Pointer_Mtype);
  TN *unmasked = Build_TN_Of_Mtype(Pointer_Mtype);
  TN *cleared = Build_TN_Of_Mtype(Pointer_Mtype);
  TN *merged = Build_TN_Of_Mtype(Pointer_Mtype);
  const UINT64 keep = (~UINT64(0) >> (64 - size)) << offset;
  Expand_Convert_Length(incoming, field, Gen_Literal_TN(size, 4), Pointer_Mtype, FALSE, ops);
  Expand_Shift(unmasked, incoming, Gen_Literal_TN(offset, 4), Pointer_Mtype, shift_left, ops);
  Expand_Binary_And(cleared, base, Gen_Literal_TN(static_cast<INT64>(~keep), 8), Pointer_Mtype, ops);
  Expand_Binary_Or(merged, cleared, unmasked, Pointer_Mtype, ops);
  Expand_Convert_Length(result, merged, Gen_Literal_TN(MTYPE_bit_size(rtype), 4), rtype, TRUE, ops);
}

// Account for late reservations and frame markers while laying out the
// procedure. Empty compiler barriers have no machine words.
INT Simulated_Op_Real_Ops(const OP *op)
{
  const TOP top = OP_code(op);
  if (TOP_is_atomic_reservation(top))
    return RV64_Reservation_Instruction_Count(op);
  return top == TOP_spadjust || top == TOP_frame_addr ? 1 : 0;
}
INT Simulated_Op_Real_Inst_Words(const OP *op)
{
  return Simulated_Op_Real_Ops(op);
}
void Exp_Simulated_Op(const OP *op, OPS *ops, INT pc)
{
  if (TOP_is_atomic_reservation(OP_code(op))) {
    RV64_Expand_Reservation(op, ops, pc);
    return;
  }
  FmtAssert(FALSE, ("unexpected RV64 simulated OP at emission: %s", TOP_Name(OP_code(op))));
}

// Keep WHIRL literals explicit until an instruction selects its encoding.

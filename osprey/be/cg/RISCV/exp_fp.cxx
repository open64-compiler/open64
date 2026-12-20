// Connect shared F/D expansion queries to the RV64 scalar instructions.
// Scalar comparisons and arithmetic share the width-aware opcode selector.
// See doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.
#include "defs.h"
#include "errors.h"
#include "erglob.h"
#include "cgexp.h"
#include "cgexp_internals.h"
#include "op.h"
#include "targ_isa_subset.h"
#include "expand_riscv.h"

// Expand a Boolean comparison through the same F/D selector used by
// conditional branches. The relation controls operand reversal and NaNs.
static void Compare_Floating(OPERATOR relation, TN *r, TN *a, TN *b,
                             TYPE_ID type, OPS *ops)
{
  Expand_Flop(OPCODE_make_op(relation, MTYPE_I4, type), r, a, b, NULL, ops);
}

void Expand_Float_Less(TN *r, TN *a, TN *b, VARIANT, TYPE_ID t, OPS *ops)
{ Compare_Floating(OPR_LT, r, a, b, t, ops); }
void Expand_Float_Less_Equal(TN *r, TN *a, TN *b, VARIANT, TYPE_ID t, OPS *ops)
{ Compare_Floating(OPR_LE, r, a, b, t, ops); }
void Expand_Float_Greater(TN *r, TN *a, TN *b, VARIANT, TYPE_ID t, OPS *ops)
{ Compare_Floating(OPR_GT, r, a, b, t, ops); }
void Expand_Float_Greater_Equal(TN *r, TN *a, TN *b, VARIANT, TYPE_ID t, OPS *ops)
{ Compare_Floating(OPR_GE, r, a, b, t, ops); }
void Expand_Float_Equal(TN *r, TN *a, TN *b, VARIANT, TYPE_ID t, OPS *ops)
{ Compare_Floating(OPR_EQ, r, a, b, t, ops); }
void Expand_Float_Not_Equal(TN *r, TN *a, TN *b, VARIANT, TYPE_ID t, OPS *ops)
{ Compare_Floating(OPR_NE, r, a, b, t, ops); }

// Convert using the WHIRL source precision. A dedicated FPR such as fa0
// has room for F8 even when it holds a NaN-boxed F4 return value.
// Transfer the result bits to a GPR only at an integer ABI boundary.
void Expand_Float_To_Float(TN *r, TN *input, TYPE_ID type, TYPE_ID source_type, OPS *ops)
{
  FmtAssert((type == MTYPE_F4 || type == MTYPE_F8) &&
            (source_type == MTYPE_F4 || source_type == MTYPE_F8),
            ("RV64 FP conversion width"));
  input = RV64_Floating_Operand(input, source_type, ops);
  TN *value = TN_is_float(r) ? r : Build_TN_Of_Mtype(type);
  if (source_type == type)
    Expand_Copy(value, input, type, ops);
  else
    Build_OP(type == MTYPE_F4 ? TOP_fcvt_s_d : TOP_fcvt_d_s, value, input, ops);
  RV64_Finish_Floating_Result(r, value, type, ops);
}

// Choose the direct destination precision from WHIRL. D conversions from
// words are exact; XLEN conversions use the active rounding mode. If shared
// return lowering supplies an LP64 integer ABI register, transfer the result
// bits from a temporary FP register after the conversion.
void Expand_Int_To_Float(TN *r, TN *input, TYPE_ID integer, TYPE_ID real, OPS *ops)
{
  if (real != MTYPE_F4 && real != MTYPE_F8) {
    ErrMsg(EC_Misc_User_Abort, "RV64 integer conversion requires a single or double result");
    return;
  }
  const BOOL full = MTYPE_byte_size(integer) == 8;
  const BOOL sign = MTYPE_is_signed(integer);
  TOP top;
  if (real == MTYPE_F8) {
    top = full ? (sign ? TOP_fcvt_d_l : TOP_fcvt_d_lu)
               : (sign ? TOP_fcvt_d_w : TOP_fcvt_d_wu);
  } else {
    top = full ? (sign ? TOP_fcvt_s_l : TOP_fcvt_s_lu)
               : (sign ? TOP_fcvt_s_w : TOP_fcvt_s_wu);
  }
  TN *fp_result = TN_is_float(r) ? r : Build_TN_Of_Mtype(real);
  Build_OP(top, fp_result, input, ops);
  RV64_Finish_Floating_Result(r, fp_result, real, ops);
}

namespace {

enum FP_INT_ROUNDING {
  FP_INT_TRUNCATE, FP_INT_NEAREST, FP_INT_FLOOR, FP_INT_CEIL, FP_INT_DYNAMIC,
  FP_INT_NEAREST_AWAY
};

// Select the word or XLEN conversion with the mode encoded in the TOP.
// Dynamic mode reads frm. All modes accrue the instruction's exception flags.
void Expand_Float_To_Int(TN *result, TN *input, TYPE_ID integer, TYPE_ID real,
                         FP_INT_ROUNDING rounding, OPS *ops)
{
  if (real != MTYPE_F4 && real != MTYPE_F8) {
    ErrMsg(EC_Misc_User_Abort, "RV64 floating conversion requires single or double precision");
    return;
  }
#define RV64_FP_INT_OPS(op) TOP_fcvt_##op, TOP_fcvt_##op##_rne, TOP_fcvt_##op##_rdn, \
                            TOP_fcvt_##op##_rup, TOP_fcvt_##op##_dyn, TOP_fcvt_##op##_rmm
  static const TOP tops[2][4][6] = {
    {{RV64_FP_INT_OPS(w_s)}, {RV64_FP_INT_OPS(wu_s)}, {RV64_FP_INT_OPS(l_s)}, {RV64_FP_INT_OPS(lu_s)}},
    {{RV64_FP_INT_OPS(w_d)}, {RV64_FP_INT_OPS(wu_d)}, {RV64_FP_INT_OPS(l_d)}, {RV64_FP_INT_OPS(lu_d)}}
  };
#undef RV64_FP_INT_OPS
  const INT slot = (MTYPE_byte_size(integer) == 8 ? 2 : 0) + !MTYPE_is_signed(integer);
  const TOP top = tops[real == MTYPE_F8][slot][rounding];
  if (rounding == FP_INT_NEAREST_AWAY && !ISA_SUBSET_Member(ISA_SUBSET_Value, top)) {
    ErrMsg(EC_Misc_User_Abort, "RISC-V ties-away conversion requires the matching F or D extension");
    return;
  }
  Build_OP(top, result, input, ops);
}

} // namespace

void Expand_Float_To_Int_Trunc(TN *result, TN *input, TYPE_ID integer, TYPE_ID real, OPS *ops)
{ Expand_Float_To_Int(result, input, integer, real, FP_INT_TRUNCATE, ops); }

void Expand_Float_To_Int_Cvt(TN *result, TN *input, TYPE_ID integer, TYPE_ID real, OPS *ops)
{ Expand_Float_To_Int(result, input, integer, real, FP_INT_DYNAMIC, ops); }

void Expand_Float_To_Int_Round(TN *result, TN *input, TYPE_ID integer, TYPE_ID real, OPS *ops)
{ Expand_Float_To_Int(result, input, integer, real, FP_INT_NEAREST, ops); }

void Expand_Float_To_Int_Ceil(TN *result, TN *input, TYPE_ID integer, TYPE_ID real, OPS *ops)
{ Expand_Float_To_Int(result, input, integer, real, FP_INT_CEIL, ops); }

void Expand_Float_To_Int_Floor(TN *result, TN *input, TYPE_ID integer, TYPE_ID real, OPS *ops)
{ Expand_Float_To_Int(result, input, integer, real, FP_INT_FLOOR, ops); }

// Expand the signed int-result NINT selected by the common intrinsic
// lowering capability hook. RMM is independent of the current rounding mode.
BOOL RV64_Expand_Nint(INTRINSIC id, TN *result, TN *input, TYPE_ID real, OPS *ops)
{
  if (id != INTRN_I4F4NINT && id != INTRN_I4F8IDNINT)
    return FALSE;
  Expand_Float_To_Int(result, input, MTYPE_I4, real, FP_INT_NEAREST_AWAY, ops);
  return TRUE;
}

// Mask an unordered comparison's input to +0 before using a signaling
// relation. FP register bit moves preserve all numeric inputs exactly.
static TN *Quiet_Comparison_Operand(TN *value, TN *mask, TYPE_ID real, OPS *ops)
{
  TN *bits = Build_TN_Of_Mtype(MTYPE_U8);
  TN *filtered = Build_TN_Of_Mtype(MTYPE_U8);
  TN *input = Build_TN_Of_Mtype(real);
  Build_OP(real == MTYPE_F4 ? TOP_fmv_x_w : TOP_fmv_x_d, bits, value, ops);
  Expand_Binary_And(filtered, bits, mask, MTYPE_U8, ops);
  Build_OP(real == MTYPE_F4 ? TOP_fmv_w_x : TOP_fmv_d_x, input, filtered, ops);
  return input;
}

// FEQ on each operand recognizes NaNs without raising invalid for quiet
// NaNs. Only numeric values reach FLT and FLE, and unordered results are
// masked off. A signaling NaN still accrues the invalid flag through FEQ.
BOOL RV64_Expand_Quiet_Comparison(INTRINSIC id, TN *result, TN *left,
                                  TN *right, TYPE_ID real, OPS *ops)
{
  OPERATOR relation;
  switch (id) {
    case INTRN_ISLESS: relation = OPR_LT; break;
    case INTRN_ISLESSEQUAL: relation = OPR_LE; break;
    case INTRN_ISGREATER: relation = OPR_GT; break;
    case INTRN_ISGREATEREQUAL: relation = OPR_GE; break;
    case INTRN_ISLESSGREATER: relation = OPR_NE; break;
    case INTRN_ISUNORDERED: relation = OPERATOR_UNKNOWN; break;
    default: return FALSE;
  }
  if (real != MTYPE_F4 && real != MTYPE_F8)
    return FALSE;

  TN *left_number = Build_TN_Of_Mtype(MTYPE_U8);
  TN *right_number = Build_TN_Of_Mtype(MTYPE_U8);
  TN *ordered = Build_TN_Of_Mtype(MTYPE_U8);
  Compare_Floating(OPR_EQ, left_number, left, left, real, ops);
  Compare_Floating(OPR_EQ, right_number, right, right, real, ops);
  Expand_Binary_And(ordered, left_number, right_number, MTYPE_U8, ops);
  if (id == INTRN_ISUNORDERED) {
    Expand_Binary_Xor(result, ordered, Gen_Literal_TN(1, 4), MTYPE_U4, ops);
    return TRUE;
  }

  TN *mask = Build_TN_Of_Mtype(MTYPE_U8);
  Expand_Sub(mask, Zero_TN, ordered, MTYPE_U8, ops);
  TN *safe_left = Quiet_Comparison_Operand(left, mask, real, ops);
  TN *safe_right = Quiet_Comparison_Operand(right, mask, real, ops);
  TN *ordered_result = Build_TN_Of_Mtype(MTYPE_U4);
  Compare_Floating(relation, ordered_result, safe_left, safe_right, real, ops);
  Expand_Binary_And(result, ordered_result, ordered, MTYPE_U4, ops);
  return TRUE;
}

void Expand_Sqrt(TN *, TN *, TYPE_ID, OPS *)
{ ErrMsg(EC_Misc_User_Abort, "RV64 shared CG does not support square root"); }

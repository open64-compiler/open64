// Connect shared F/D expansion queries to the RV64 scalar instructions.
// Scalar comparisons and arithmetic share the width-aware opcode selector.
// See doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.
#include "defs.h"
#include "errors.h"
#include "erglob.h"
#include "cgexp.h"
#include "cgexp_internals.h"
#include "op.h"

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

void Expand_Float_To_Float(TN *r, TN *input, TYPE_ID type, OPS *ops)
{
  FmtAssert(type == MTYPE_F4 || type == MTYPE_F8, ("RV64 FP conversion width"));
  if (TN_size(input) == MTYPE_byte_size(type))
    Expand_Copy(r, input, type, ops);
  else
    Build_OP(type == MTYPE_F4 ? TOP_fcvt_s_d : TOP_fcvt_d_s, r, input, ops);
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
  if (fp_result != r) {
    Build_OP(real == MTYPE_F4 ? TOP_fmv_x_w : TOP_fmv_x_d, r, fp_result, ops);
  }
}

void Expand_Float_To_Int_Trunc(TN *r, TN *input, TYPE_ID integer, TYPE_ID real, OPS *ops)
{
  if (real != MTYPE_F4) {
    ErrMsg(EC_Misc_User_Abort, "RV64 shared CG supports truncation from single precision");
    return;
  }
  const BOOL full = MTYPE_byte_size(integer) == 8;
  const BOOL sign = MTYPE_is_signed(integer);
  const TOP top = full ? (sign ? TOP_fcvt_l_s : TOP_fcvt_lu_s)
                       : (sign ? TOP_fcvt_w_s : TOP_fcvt_wu_s);
  Build_OP(top, r, input, ops);
}

// The generated conversion TOPs encode truncation. Other rounding
// modes need separate opcode records to preserve their effects.
void Expand_Float_To_Int_Cvt(TN *, TN *, TYPE_ID, TYPE_ID, OPS *)
{ ErrMsg(EC_Misc_User_Abort, "RV64 shared CG does not support dynamic FP to integer rounding"); }
void Expand_Float_To_Int_Round(TN *, TN *, TYPE_ID, TYPE_ID, OPS *)
{ ErrMsg(EC_Misc_User_Abort, "RV64 shared CG does not support rounding FP to nearest integer"); }
void Expand_Float_To_Int_Ceil(TN *, TN *, TYPE_ID, TYPE_ID, OPS *)
{ ErrMsg(EC_Misc_User_Abort, "RV64 shared CG does not support FP to integer ceiling"); }
void Expand_Float_To_Int_Floor(TN *, TN *, TYPE_ID, TYPE_ID, OPS *)
{ ErrMsg(EC_Misc_User_Abort, "RV64 shared CG does not support FP to integer floor"); }
void Expand_Sqrt(TN *, TN *, TYPE_ID, OPS *)
{ ErrMsg(EC_Misc_User_Abort, "RV64 shared CG does not support square root"); }

// Connect shared F/D expansion queries to the RV64 scalar instructions.
// The baseline table has direct compare and integer conversion forms for F.
// See doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.
#include "defs.h"
#include "errors.h"
#include "erglob.h"
#include "cgexp.h"
#include "cgexp_internals.h"
#include "op.h"

static void Compare_Single(TOP top, TN *r, TN *a, TN *b, TYPE_ID type, OPS *ops)
{
  if (type != MTYPE_F4) {
    ErrMsg(EC_Misc_User_Abort, "RV64 shared CG supports only single-precision FP comparisons");
    return;
  }
  Build_OP(top, r, a, b, ops);
}

void Expand_Float_Less(TN *r, TN *a, TN *b, VARIANT, TYPE_ID t, OPS *ops)
{ Compare_Single(TOP_flt_s, r, a, b, t, ops); }
void Expand_Float_Less_Equal(TN *r, TN *a, TN *b, VARIANT, TYPE_ID t, OPS *ops)
{ Compare_Single(TOP_fle_s, r, a, b, t, ops); }
void Expand_Float_Greater(TN *r, TN *a, TN *b, VARIANT, TYPE_ID t, OPS *ops)
{ Compare_Single(TOP_flt_s, r, b, a, t, ops); }
void Expand_Float_Greater_Equal(TN *r, TN *a, TN *b, VARIANT, TYPE_ID t, OPS *ops)
{ Compare_Single(TOP_fle_s, r, b, a, t, ops); }
void Expand_Float_Equal(TN *r, TN *a, TN *b, VARIANT, TYPE_ID t, OPS *ops)
{ Compare_Single(TOP_feq_s, r, a, b, t, ops); }
void Expand_Float_Not_Equal(TN *r, TN *a, TN *b, VARIANT, TYPE_ID t, OPS *ops)
{
  TN *equal = Build_TN_Of_Mtype(MTYPE_U8);
  Compare_Single(TOP_feq_s, equal, a, b, t, ops);
  Expand_Logical_Not(r, equal, V_NONE, ops);
}

void Expand_Float_To_Float(TN *r, TN *input, TYPE_ID type, OPS *ops)
{
  FmtAssert(type == MTYPE_F4 || type == MTYPE_F8, ("RV64 FP conversion width"));
  if (TN_size(input) == MTYPE_byte_size(type))
    Expand_Copy(r, input, type, ops);
  else
    Build_OP(type == MTYPE_F4 ? TOP_fcvt_s_d : TOP_fcvt_d_s, r, input, ops);
}

void Expand_Int_To_Float(TN *r, TN *input, TYPE_ID integer, TYPE_ID real, OPS *ops)
{
  if (real != MTYPE_F4) {
    ErrMsg(EC_Misc_User_Abort, "RV64 shared CG supports integer conversion to single precision");
    return;
  }
  const BOOL full = MTYPE_byte_size(integer) == 8;
  const BOOL sign = MTYPE_is_signed(integer);
  const TOP top = full ? (sign ? TOP_fcvt_s_l : TOP_fcvt_s_lu)
                       : (sign ? TOP_fcvt_s_w : TOP_fcvt_s_wu);
  Build_OP(top, r, input, ops);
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

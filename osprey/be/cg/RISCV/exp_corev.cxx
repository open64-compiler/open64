// Expand scalar CORE-V intrinsics selected by the frontend's RV32 ISA.
// Shared CG evaluates operands, allocates registers, and emits each OP.
// See doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include "defs.h"
#include "cgexp.h"
#include "cgexp_internals.h"
#include "erglob.h"
#include "errors.h"
#include "expand_riscv.h"
#include "op.h"
#include "targ_isa_subset.h"
#include "tn.h"

namespace {

enum CORE_V_FORM {
  Unary, Binary, Clip, Normalize, Accumulate, MultiplyShift, AccumulateShift
};

struct CORE_V_OPERATION {
  INTRINSIC intrinsic;
  TYPE_ID type;
  CORE_V_FORM form;
  TOP top;
  TOP alternate;
};

#define CORE_V_BUILTIN(isa, id, suffix, result, params, kind, form, top, alternate) \
  {INTRN_RISCV_CV_##id, MTYPE_##kind, form, TOP_cv_##top, TOP_cv_##alternate},
#define TOP_cv_none TOP_UNDEFINED
static const CORE_V_OPERATION operations[] = {
#include "RISCV64/corev_builtins.def"
};
#undef TOP_cv_none
#undef CORE_V_BUILTIN

// Find the descriptor of an append-only CORE-V intrinsic.
const CORE_V_OPERATION *Find_CORE_V_Operation(INTRINSIC id)
{
  const unsigned index = id - INTRN_RISCV_CV_ALU_EXTBS;
  if (index >= sizeof(operations) / sizeof(operations[0])) return NULL;
  Is_True(operations[index].intrinsic == id, ("CORE-V intrinsic table order changed"));
  return &operations[index];
}

// Encode a saturation limit of 2^(n-1)-1 as an unsigned five-bit n.
// Other constants and runtime values use the exact register bound.
INT Clip_Immediate(TN *bound)
{
  if (!TN_has_value(bound)) return 0;
  const UINT64 width = UINT64(static_cast<UINT32>(TN_value(bound))) + 1;
  if ((width & (width - 1)) != 0 || width > (UINT64(1) << 30)) return 0;
  INT encoded = 1;
  for (UINT64 bits = width; bits > 1; bits >>= 1) ++encoded;
  return encoded;
}

// True when a literal can fill the actual five-bit instruction field.
BOOL Fits_CoreV_Shift(TN *shift)
{
  return TN_has_value(shift) && TN_value(shift) >= 0 && TN_value(shift) <= 31;
}

// Keep the register read and write as one TN. The pre-copy prevents a
// live source from being overwritten when the instruction consumes rd.
TN *Build_Tied_Destination(TN *initial, TYPE_ID type, OPS *ops)
{
  TN *destination = Build_TN_Of_Mtype(type);
  Expand_Copy(destination, initial, type, ops);
  return destination;
}

} // namespace

// Retain shift and clip literals through shared Expand_Expr. All other
// operands use normal constant materialization.
BOOL Target_Has_Immediate_Operand(WN *parent, WN *expression)
{
  if (WN_operator(parent) != OPR_INTRINSIC_CALL) return FALSE;
  const CORE_V_OPERATION *operation = Find_CORE_V_Operation(WN_intrinsic(parent));
  if (!operation) return FALSE;
  const CORE_V_FORM form = operation->form;
  if (form != Clip && form != Normalize && form != MultiplyShift && form != AccumulateShift)
    return FALSE;

  const INT count = WN_kid_count(parent);
  if (count == 0) return FALSE;
  WN *argument = WN_kid(parent, count - 1);
  return argument == expression ||
         (WN_operator(argument) == OPR_PARM && WN_kid0(argument) == expression);
}

// Return the target result through shared intrinsic-call expansion.
// An ISA or immediate mismatch is diagnosed before an invalid OP is appended.
BOOL RISCV_Expand_CORE_V(INTRINSIC id, TN *const *args, INT count,
                        TN *&result, OPS *ops)
{
  const CORE_V_OPERATION *descriptor = Find_CORE_V_Operation(id);
  if (!descriptor) return FALSE;
  const CORE_V_OPERATION &operation = *descriptor;
  const CORE_V_FORM form = operation.form;
  const TYPE_ID type = operation.type;
  TOP top = operation.top;
  if (!ISA_SUBSET_Member(ISA_SUBSET_Value, top)) {
    ErrMsg(EC_Misc_User_Abort, "CORE-V intrinsic requires its RV32 ISA extension");
    return TRUE;
  }
  const INT required = form == Unary ? 1 : form == Binary || form == Clip ? 2 :
                       form == AccumulateShift ? 4 : 3;
  if (count != required) {
    ErrMsg(EC_Misc_User_Abort, "invalid number of CORE-V intrinsic operands");
    return TRUE;
  }
  if ((form == MultiplyShift || form == AccumulateShift) &&
      !Fits_CoreV_Shift(args[count - 1])) {
    ErrMsg(EC_Misc_User_Abort, "CORE-V multiply shift must be a constant from 0 to 31");
    return TRUE;
  }

  TN *first = RV64_Integral_Operand(args[0], type, ops);
  if (form == Normalize && !Fits_CoreV_Shift(args[2])) {
    // Variable normalized add/sub reads the first source from rd.
    TN *value = RV64_Integral_Operand(args[1], type, ops);
    TN *shift = RV64_Integral_Operand(args[2], MTYPE_U4, ops);
    result = Build_Tied_Destination(first, type, ops);
    Build_OP(operation.alternate, result, value, shift, result, ops);
    return TRUE;
  }

  if (form == Accumulate || form == AccumulateShift) {
    TN *second = RV64_Integral_Operand(args[1], type, ops);
    result = Build_Tied_Destination(args[2], type, ops);
    if (form == AccumulateShift) {
      Build_OP(top, result, first, second, args[3], result, ops);
    } else {
      Build_OP(top, result, first, second, result, ops);
    }
    return TRUE;
  }

  result = Build_TN_Of_Mtype(type);
  if (form == Unary) {
    Build_OP(top, result, first, ops);
  } else if (form == Clip) {
    const INT immediate = Clip_Immediate(args[1]);
    if (immediate != 0) {
      Build_OP(top, result, first, Gen_Literal_TN(immediate, 4), ops);
    } else {
      Build_OP(operation.alternate, result, first,
               RV64_Integral_Operand(args[1], MTYPE_U4, ops), ops);
    }
  } else if (form == Binary) {
    Build_OP(top, result, first, RV64_Integral_Operand(args[1], type, ops), ops);
  } else {
    Build_OP(top, result, first, RV64_Integral_Operand(args[1], type, ops), args[2], ops);
  }
  return TRUE;
}

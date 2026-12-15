// Select native RV64 M-extension division and remainder after the shared
// expander has established the operand type and evaluation order.
// See doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.
#include "defs.h"
#include "cgexp.h"
#include "cgexp_internals.h"
#include "op.h"
#include "expand_riscv.h"

TN *Expand_Divide(TN *r, TN *a, TN *b, TYPE_ID type, OPS *ops)
{
  const BOOL full = MTYPE_byte_size(type) == 8;
  const BOOL sign = MTYPE_is_signed(type);
  const TOP opcode = full ? (sign ? TOP_div : TOP_divu) : (sign ? TOP_divw : TOP_divuw);
  a = RV64_Integral_Operand(a, type, ops);
  b = RV64_Integral_Operand(b, type, ops);
  Build_OP(opcode, r, a, b, ops);
  return r;
}

void Expand_Rem(TN *r, TN *a, TN *b, TYPE_ID type, OPS *ops)
{
  const BOOL full = MTYPE_byte_size(type) == 8;
  const BOOL sign = MTYPE_is_signed(type);
  const TOP opcode = full ? (sign ? TOP_rem : TOP_remu) : (sign ? TOP_remw : TOP_remuw);
  a = RV64_Integral_Operand(a, type, ops);
  b = RV64_Integral_Operand(b, type, ops);
  Build_OP(opcode, r, a, b, ops);
}

void Expand_DivRem(TN *quotient, TN *remainder, TN *a, TN *b, TYPE_ID type, OPS *ops)
{
  a = RV64_Integral_Operand(a, type, ops);
  b = RV64_Integral_Operand(b, type, ops);
  Expand_Divide(quotient, a, b, type, ops);
  Expand_Rem(remainder, a, b, type, ops);
}

// WHIRL MOD has the divisor's sign. REM already has that sign for an
// unsigned operation. For signed MOD, correct a nonzero opposite-sign REM.
void Expand_Mod(TN *r, TN *a, TN *b, TYPE_ID type, OPS *ops)
{
  if (!MTYPE_is_signed(type)) {
    Expand_Rem(r, a, b, type, ops);
    return;
  }
  TN *remainder = Build_TN_Of_Mtype(type);
  TN *adjusted = Build_TN_Of_Mtype(type);
  TN *different_sign = Build_TN_Of_Mtype(MTYPE_I8);
  TN *nonzero = Build_TN_Of_Mtype(MTYPE_I8);
  TN *negative = Build_TN_Of_Mtype(MTYPE_I8);
  TN *adjust = Build_TN_Of_Mtype(MTYPE_I8);
  Expand_Rem(remainder, a, b, type, ops);
  Expand_Add(adjusted, remainder, b, type, ops);
  Expand_Binary_Xor(different_sign, remainder, b, type, ops);
  Expand_Int_Less(negative, different_sign, Zero_TN, MTYPE_I8, ops);
  Expand_Int_Not_Equal(nonzero, remainder, Zero_TN, type, ops);
  Expand_Binary_And(adjust, nonzero, negative, MTYPE_I8, ops);
  Expand_Select(r, adjust, adjusted, remainder, type, FALSE, ops);
}

// Expand admitted RV64 WHIRL operations through shared CG.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

// Build real RV64 OPs for shared scalar expansion and leaf returns.
#include "defs.h"
#include "errors.h"
#include "cgexp.h"
#include "op.h"
#include "targ_isa_lits.h"
#include "tn.h"
#include "tracing.h"
#include "fp_opcode.h"

extern BOOL Trace_Exp;

// Follow the shared expansion trace setting at the start of each region.
void Init_CG_Expand()
{
  Trace_Exp = Get_Trace(TP_CGEXP, 1);
}

// Append an XLEN or word add to the caller's OP list. The admitted inputs
// are two registers or a register and a signed 12-bit literal. The result TN
// may be unallocated so the shared allocator can assign its register.
void Expand_Add(TN *result, TN *first, TN *second, TYPE_ID mtype, OPS *ops)
{
  const BOOL word = mtype == MTYPE_I4 || mtype == MTYPE_U4;
  FmtAssert(word || mtype == MTYPE_I8 || mtype == MTYPE_U8,
            ("RV64 CG integer add requires a 32-bit or 64-bit result"));
  if (TN_is_constant(first)) {
    TN *literal = first;
    first = second;
    second = literal;
  }
  FmtAssert(TN_is_register(first),
            ("RV64 CG add requires at least one register operand"));
  if (TN_is_register(second)) {
    Build_OP(word ? TOP_addw : TOP_add, result, first, second, ops);
  } else {
    FmtAssert(TN_has_value(second) && ISA_LC_Value_In_Class(TN_value(second), LC_simm12),
              ("RV64 CG add requires a signed 12-bit literal operand"));
    Build_OP(word ? TOP_addiw : TOP_addi, result, first, second, ops);
  }
}

// Append a scalar F/D operation with caller-supplied operand TNs.
// Arithmetic produces an FP value with dynamic rounding. F4 comparisons write
// a Boolean to an integer TN and retain the architectural NaN behavior.
void Expand_Flop(OPCODE opcode, TN *result, TN *first, TN *second, TN *, OPS *ops)
{
  const TOP top = RV64_Floating_Binary_TOP(opcode);
  FmtAssert(top != TOP_UNDEFINED, ("unsupported RV64 floating-point operation"));
  const OPERATOR op = OPCODE_operator(opcode);
  if (op == OPR_NE) {
    // IEEE inequality is true for unordered operands as well as unequal ones.
    TN *equal = Build_TN_Of_Mtype(OPCODE_rtype(opcode));
    Build_OP(top, equal, first, second, ops);
    Build_OP(TOP_xori, result, equal, Gen_Literal_TN(1, 4), ops);
  } else if (op == OPR_GT || op == OPR_GE) {
    Build_OP(top, result, second, first, ops);
  } else {
    Build_OP(top, result, first, second, ops);
  }
}

// Append the indirect return. Writing x0 preserves the link register.
void Exp_Return(TN *return_address, OPS *ops)
{
  FmtAssert(Zero_TN != NULL && return_address != NULL,
            ("RV64 return requires dedicated zero and return address TNs"));
  Build_OP(TOP_jalr, Zero_TN, return_address, Gen_Literal_TN(0, 4), ops);
}

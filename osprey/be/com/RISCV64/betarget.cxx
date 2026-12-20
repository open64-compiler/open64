// Provide RV64 target hooks for shared backend layout and lowering.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include "defs.h"
#include "wn.h"
#include "config_targ.h"
#include "betarget.h"
#include "w2op.h"
#include "targ_isa_subset.h"

// Keep by-value NINT for RMM and CTZ when its instruction is available.
// Delegate CLZ and word/doubleword swaps to shared runtime lowering.
// Leave unrelated forms and the ILP32 profile at their table defaults.
BOOL Targ_CG_Intrinsic_Op(const WN *tree, BOOL cg_default)
{
  if (Is_Target_32bit() || WN_operator(tree) != OPR_INTRINSIC_OP ||
      WN_kid_count(tree) != 1)
    return cg_default;
  const WN *arg = WN_kid0(tree);
  if (WN_operator(arg) != OPR_PARM || !WN_Parm_By_Value(arg))
    return cg_default;
  if (WN_intrinsic(tree) == INTRN_BSWAP32 || WN_intrinsic(tree) == INTRN_BSWAP64)
    return FALSE;
  if (WN_rtype(tree) != MTYPE_I4)
    return cg_default;
  if (WN_intrinsic(tree) == INTRN_CLZ32)
    return FALSE;
  if (WN_intrinsic(tree) == INTRN_CTZ) {
    const TOP top = MTYPE_byte_size(WN_rtype(arg)) == 8 ? TOP_ctz : TOP_ctzw;
    return ISA_SUBSET_Member(ISA_SUBSET_Value, top);
  }
  return cg_default ||
         (WN_intrinsic(tree) == INTRN_I4F4NINT && WN_rtype(arg) == MTYPE_F4) ||
         (WN_intrinsic(tree) == INTRN_I4F8IDNINT && WN_rtype(arg) == MTYPE_F8);
}

BOOL Targ_Lower_Float_To_Unsigned = FALSE;
BOOL Targ_Lower_Unsigned_To_Float = FALSE;

// The no-M RV32 profiles need the low-word software multiply. The
// standard ILP32 call gives both signed and unsigned operands the same bits.
const char *Targ_Runtime_Multiply(TYPE_ID mtype)
{
    if (Is_Target_32bit() && (mtype == MTYPE_I4 || mtype == MTYPE_U4 || mtype == MTYPE_A4) &&
        !ISA_SUBSET_Member(ISA_SUBSET_Value, TOP_mul))
        return "__mulsi3";
    return NULL;
}

// The load/store displacement is a signed 12-bit immediate.
INT Max_Small_Frame_Offset = 2047;

// Identify the shared pseudo-ops with an exact RV64 TOP. Instruction
// selection owns expansions and operand-dependent instruction choices.
TOP OPCODE_To_TOP(OPCODE opcode)
{
  switch (OPCODE_operator(opcode)) {
    case OPR_FORWARD_BARRIER: return TOP_fwd_bar;
    case OPR_BACKWARD_BARRIER: return TOP_bwd_bar;
    case OPR_INTRINSIC_CALL: return TOP_intrncall;
    case OPR_PARM: return TOP_noop;
    default: return TOP_UNDEFINED;
  }
}

// Select the bit copy for an integer and FP type assertion. Shared call
// lowering can place an F4 payload in an XLEN-wide argument register.
// Type assertions within the integer register file preserve the input TN.
TOP TAS_To_TOP(WN *tas)
{
  const TYPE_ID source = WN_rtype(WN_kid0(tas));
  const TYPE_ID result = WN_rtype(tas);
  const bool word_in_xlen = source == MTYPE_F4 && MTYPE_is_integral(result) &&
                           MTYPE_byte_size(result) == 8;
  if (!word_in_xlen && MTYPE_byte_size(source) != MTYPE_byte_size(result)) {
    return TOP_UNDEFINED;
  }
  if (MTYPE_is_integral(source)) {
    if (MTYPE_is_integral(result)) {
      return TOP_noop;
    }
    if (result == MTYPE_F4) return TOP_fmv_w_x;
    if (result == MTYPE_F8) return TOP_fmv_d_x;
  } else if (MTYPE_is_integral(result)) {
    if (source == MTYPE_F4) return TOP_fmv_x_w;
    if (source == MTYPE_F8) return TOP_fmv_x_d;
  }
  return TOP_UNDEFINED;
}

// Keep copy widths within the known alignment even for byte-aligned data.
INT Copy_Quantum_Ratio(void)
{
  return 8;
}

// The generic processor does not specify a shift/add profitability model.
INT Multiply_Limit(BOOL, INT64)
{
  return 0;
}

// The generic processor uses the M extension for integer division.
INT Divide_Limit(BOOL)
{
  return 0;
}

// No multiply-by-constant expansion is promised by this target hook.
BOOL Can_Do_Fast_Multiply(TYPE_ID, INT64)
{
  return FALSE;
}

// No divide-by-constant expansion is promised by this target hook.
BOOL Can_Do_Fast_Divide(TYPE_ID, INT64)
{
  return FALSE;
}

// No remainder-by-constant expansion is promised by this target hook.
BOOL Can_Do_Fast_Remainder(TYPE_ID, INT64)
{
  return FALSE;
}

// Leave immediate selection to the instruction expander until it can
// guarantee that the literal fits the selected instruction and operand.
BOOL Can_Be_Immediate(OPERATOR, INT64, TYPE_ID, INT, ST *)
{
  return FALSE;
}

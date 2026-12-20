// Map scalar F/D WHIRL expressions to the target opcodes used by RV64 CG.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#ifndef RV64_FP_OPCODE_INCLUDED
#define RV64_FP_OPCODE_INCLUDED

// Select the scalar F/D TOP from the operand type for comparisons and
// the result type for arithmetic. Expansion handles operand order and NE.
static inline TOP RV64_Floating_Binary_TOP(OPCODE opcode)
{
  const bool compare = OPCODE_is_compare(opcode);
  const TYPE_ID result = OPCODE_rtype(opcode);
  if (compare && result != MTYPE_I4 && result != MTYPE_U4) {
    return TOP_UNDEFINED;
  }
  const TYPE_ID type = compare ? OPCODE_desc(opcode) : result;
  if (type != MTYPE_F4 && type != MTYPE_F8) {
    return TOP_UNDEFINED;
  }
  const bool single = type == MTYPE_F4;
  switch (OPCODE_operator(opcode)) {
    case OPR_ADD: return single ? TOP_fadd_s : TOP_fadd_d;
    case OPR_SUB: return single ? TOP_fsub_s : TOP_fsub_d;
    case OPR_MPY: return single ? TOP_fmul_s : TOP_fmul_d;
    case OPR_DIV: return single ? TOP_fdiv_s : TOP_fdiv_d;
    case OPR_MIN: return single ? TOP_fmin_s : TOP_UNDEFINED;
    case OPR_MAX: return single ? TOP_fmax_s : TOP_UNDEFINED;
    case OPR_EQ:
    case OPR_NE: return single ? TOP_feq_s : TOP_feq_d;
    case OPR_LT:
    case OPR_GT: return single ? TOP_flt_s : TOP_flt_d;
    case OPR_LE:
    case OPR_GE: return single ? TOP_fle_s : TOP_fle_d;
    default: return TOP_UNDEFINED;
  }
}

#endif

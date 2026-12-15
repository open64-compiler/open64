// Lower RV64 calls and returns for the shared CG control-flow machinery.
// The generated tables provide the transfer and link-register contracts.
// See doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include "defs.h"
#include "errors.h"
#include "cgexp.h"
#include "cgexp_internals.h"
#include "op.h"
#include "tn.h"
#include "bb.h"

// Lower the unconditional case shared by the CFG and coverage passes.
// Conditional variants require separate operand normalization and selection.
void Expand_Branch(TN *target, TN *, TN *, VARIANT variant, OPS *ops)
{
  const VARIANT condition = V_br_condition(variant);
  FmtAssert(condition == V_BR_ALWAYS || condition == V_BR_NEVER,
            ("RV64 conditional branch expansion is unavailable"));
  if ((condition == V_BR_ALWAYS) != (V_false_br(variant) != 0)) {
    Build_OP(TOP_jal, Zero_TN, target, ops);
  }
}

// Preserve the return-address dependency until common CG emits the block.
void Exp_Return(TN *return_address, OPS *ops)
{
  FmtAssert(return_address != NULL, ("RV64 return requires the return address TN"));
  Build_OP(TOP_ret, return_address, ops);
}

// Mark both call forms with the generated call property so shared CG can
// apply ABI clobbers. Direct JAL uses the small, statically linked code model.
void Exp_Call(OPERATOR opr, TN *return_address, TN *target, OPS *ops)
{
  if (opr == OPR_CALL) {
    Build_OP(TOP_jal_call, return_address, target, ops);
  } else {
    FmtAssert((opr == OPR_ICALL || opr == OPR_PICCALL) && TN_is_register(target),
              ("RV64 register call requires a register target"));
    Build_OP(TOP_jalr_call, return_address, target, Gen_Literal_TN(0, 4), ops);
  }
}

// A register jump leaves the current return address intact.
void Exp_Indirect_Branch(TN *target, OPS *ops)
{
  Build_OP(TOP_jalr, Zero_TN, target, Gen_Literal_TN(0, 4), ops);
}

// Emit a local transfer using the shared BB label and native JAL encoding.
void Exp_Local_Jump(BB *target, INT64 offset, OPS *ops)
{
  Build_OP(TOP_jal, Zero_TN, Gen_Label_TN(Gen_Label_For_BB(target), offset), ops);
}

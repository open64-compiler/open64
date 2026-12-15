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

// Append the branch for shared CFG expansion. Word equality compares the
// low 32 bits. F4 comparisons write an integer predicate, and reversing the
// branch sense preserves unordered cases.
void Expand_Branch(TN *target, TN *first, TN *second, VARIANT variant, OPS *ops)
{
  const VARIANT condition = V_br_condition(variant);
  const bool false_branch = V_false_br(variant) != 0;
  OPCODE comparison;
  switch (condition) {
    case V_BR_ALWAYS:
    case V_BR_NEVER:
      if ((condition == V_BR_ALWAYS) != false_branch) {
        Build_OP(TOP_jal, Zero_TN, target, ops);
      }
      return;
    case V_BR_I4EQ:
    case V_BR_I4NE:
    case V_BR_U4EQ:
    case V_BR_U4NE: {
      // A word difference makes equality independent of the high XLEN bits.
      TN *difference = Build_TN_Of_Mtype(MTYPE_I4);
      Expand_Sub(difference, first, second, MTYPE_I4, ops);
      const bool equal = condition == V_BR_I4EQ || condition == V_BR_U4EQ;
      Build_OP(equal != false_branch ? TOP_beq : TOP_bne, difference, Zero_TN, target, ops);
      return;
    }
    case V_BR_FEQ:
    case V_BR_FNE: comparison = OPC_I4F4EQ; break;
    case V_BR_FLT: comparison = OPC_I4F4LT; break;
    case V_BR_FLE: comparison = OPC_I4F4LE; break;
    case V_BR_FGT: comparison = OPC_I4F4GT; break;
    case V_BR_FGE: comparison = OPC_I4F4GE; break;
    default:
      FmtAssert(FALSE, ("unsupported RV64 branch variant %s", BR_Variant_Name(condition)));
      return;
  }

  // Inequality branches on a false FEQ result, including unordered operands.
  const bool branch_on_zero = false_branch != (condition == V_BR_FNE);
  TN *predicate = Build_TN_Of_Mtype(MTYPE_I4);
  Expand_Flop(comparison, predicate, first, second, NULL, ops);
  Build_OP(branch_on_zero ? TOP_beq : TOP_bne, predicate, Zero_TN, target, ops);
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

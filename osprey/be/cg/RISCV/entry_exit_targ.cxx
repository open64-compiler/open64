// Supply the RV64 entry and exit hooks used by shared calls.cxx.
// Shared CG owns frame layout, return-address saves, and callee-save lists.
// See doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include "defs.h"
#include "errors.h"
#include "op.h"
#include "tn.h"
#include "wn.h"
#include "entry_exit_targ.h"

// RV64 has no previous-function-state register to save.
void EETARG_Save_Pfs(TN *, OPS *)
{
}

// RV64 has no previous-function-state register to restore.
void EETARG_Restore_Pfs(TN *, OPS *)
{
}

// The RV64 ABI callee-save set comes entirely from the generated tables.
void EETARG_Save_Extra_Callee_Tns(OPS *)
{
}

// The shared epilogue restores every RV64 callee-save TN it owns.
void EETARG_Restore_Extra_Callee_Tns(OPS *)
{
}

// No private entry or exit state needs initializing for an RV64 PU.
void EETARG_Init_Entry_Exit_Code(WN *, BOOL)
{
}

// The shared frame adjustment resolves the RV64 entry placeholders.
void EETARG_Fixup_Entry_Code(BB *)
{
}

// Return an unlinked jump with the call's operands and source position.
// The shared caller owns CFG and operation-list edits.
OP *EETARG_Build_Jump_Instead_Of_Call(OP *call)
{
  OP *jump;
  switch (OP_code(call)) {
    case TOP_jal_call:
      jump = Mk_OP(TOP_jal, Zero_TN, OP_opnd(call, 0));
      break;
    case TOP_jalr_call:
      jump = Mk_OP(TOP_jalr, Zero_TN, OP_opnd(call, 0), OP_opnd(call, 1));
      break;
    default:
      FmtAssert(FALSE, ("RV64 tail transfer requires a direct or indirect call"));
      return NULL;
  }
  OP_srcpos(jump) = OP_srcpos(call);
  return jump;
}

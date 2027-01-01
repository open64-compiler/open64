// Supply the RV64 entry and exit hooks used by shared calls.cxx.
// Shared CG owns frame layout, return-address saves, and callee-save lists.
// See doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include "defs.h"
#include "errors.h"
#include "op.h"
#include "tn.h"
#include "wn.h"
#include "entry_exit_targ.h"
#include "symtab.h"
#include "bb.h"
#include "targ_abi_properties.h"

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

// Preserve the interrupted integer caller set outside the shared ABI frame.
// Use the active ABI's register bank, including the reduced E profile. Save
// before the frame-pointer copy can clobber a scratch register. Restore after
// normal frame teardown, immediately before the privileged transfer.
static void RISCV_Interrupt_Context(OPS *ops, BOOL restore)
{
  const ISA_REGISTER_CLASS bank = ISA_REGISTER_CLASS_integer;
  // The allocator's caller set excludes fixed registers, including ra and
  // the late expansion scratch. The interrupted context owns those too.
  REGISTER_SET regs = REGISTER_SET_EMPTY_SET;
  for (REGISTER reg = REGISTER_MIN; reg <= REGISTER_CLASS_last_register(bank); ++reg) {
    if (ABI_PROPERTY_Is_caller(bank, REGISTER_machine_id(bank, reg)))
      regs = REGISTER_SET_Union1(regs, reg);
  }
  const INT width = Is_Target_64bit() ? 8 : 4;
  const INT bytes = (REGISTER_SET_Size(regs) * width + 15) & ~15;
  if (!restore)
    Build_OP(TOP_addi, SP_TN, SP_TN, Gen_Literal_TN(-bytes, 4), ops);
  INT slot = 0;
  for (REGISTER reg = REGISTER_SET_Choose(regs); reg != REGISTER_UNDEFINED;
       reg = REGISTER_SET_Choose_Next(regs, reg)) {
    TN *tn = Build_Dedicated_TN(bank, reg, width);
    TN *offset = Gen_Literal_TN(slot, 4);
    if (restore)
      Build_OP(width == 8 ? TOP_ld : TOP_lw, tn, SP_TN, offset, ops);
    else
      Build_OP(width == 8 ? TOP_sd : TOP_sw, tn, SP_TN, offset, ops);
    Set_OP_volatile(OPS_last(ops));
    slot += width;
  }
  if (restore)
    Build_OP(TOP_addi, SP_TN, SP_TN, Gen_Literal_TN(bytes, 4), ops);
}

// Keep the common frame intact inside the asynchronous caller-save area.
void EETARG_Fixup_Entry_Code(BB *bb)
{
  if (Get_Current_PU().flags & RISCV_INTERRUPT_MASK) {
    OPS saved = OPS_EMPTY;
    RISCV_Interrupt_Context(&saved, FALSE);
    BB_Prepend_Ops(bb, &saved);
  }
}

// Physical argument registers are live in the interrupted program. Insert
// their restores only after allocation, beyond the resolved SP adjustment.
void EETARG_Fixup_Exit_Code(BB *bb)
{
  if (Get_Current_PU().flags & RISCV_INTERRUPT_MASK) {
    OP *transfer = BB_last_op(bb);
    FmtAssert(transfer && (OP_code(transfer) == TOP_mret ||
              OP_code(transfer) == TOP_sret || OP_code(transfer) == TOP_uret),
              ("RISC-V interrupt exit must terminate in a trap return"));
    OPS restored = OPS_EMPTY;
    RISCV_Interrupt_Context(&restored, TRUE);
    BB_Insert_Ops_Before(bb, transfer, &restored);
  }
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

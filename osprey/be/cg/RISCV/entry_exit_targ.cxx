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
#include "calls.h"
#include "cg.h"
#include "config.h"
#include "data_layout.h"
#include "stblock.h"
#include "cgtarget.h"

BOOL RISCV_Save_Restore = FALSE;
// Reset per PU before shared CG generates any entry or exit. A negative
// count leaves all register ownership with the normal inline path.
static INT helper_count = -1;

// Map the ABI sequence s0, s1, s2 ... s11 to prefix lengths 1 ... 12.
static INT Helper_Index(TN *reg)
{
  if (TN_register_class(reg) != ISA_REGISTER_CLASS_integer)
    return 0;
  INT id = REGISTER_machine_id(ISA_REGISTER_CLASS_integer, TN_register(reg));
  if (id == 8 || id == 9) return id - 7;
  if (id >= 18 && id <= 27) return id - 15;
  return 0;
}

// Use the shared clobber list before spills are emitted. An extra helper
// frame changes the incoming SP, so retain inline frames for incoming stack
// objects, dynamic allocation, multiple entries and unwinder-visible state.
// The helper links through caller-saved t0 before local allocation. GRA can add
// further saves and shrink wrapping after this decision, so decline there.
BOOL EETARG_Select_Frame_Helpers(BOOL gra_run, BOOL is_region)
{
  helper_count = -1;
  const PU &pu = Get_Current_PU();
  if (!RISCV_Save_Restore || gra_run || is_region ||
      (Target_ABI != ABI_lp64 && Target_ABI != ABI_lp64f && Target_ABI != ABI_lp64d) ||
      (pu.flags & RISCV_INTERRUPT_MASK) || PU_has_alloca(pu) || PU_has_altentry(pu) ||
      PU_has_return_address(pu) || PU_has_region(pu) || PU_has_exc_scopes(pu) ||
      PU_is_nested_func(pu) || PU_has_nonlocal_goto_label(pu) ||
      TY_is_varargs(Ty_Table[PU_prototype(pu)]) ||
      Current_PU_Stack_Model == SMODEL_DYNAMIC ||
      STB_size(FP_Sym) != 0)
    return FALSE;

  // A sibling jump must retain its own target. The restore helper returns
  // to ra, so it cannot substitute for such a transfer.
  for (BB_LIST *e = Exit_BB_Head; e; e = BB_LIST_rest(e))
    if (BB_tail_call(BB_LIST_first(e))) return FALSE;

  // The ABI helpers cover only contiguous prefixes. Preserve sparse and
  // floating-point saves through the normal spill service.
  UINT mask = 0;
  INT count = 0;
  for (INT i = 0; i < Cgdwarf_Num_Callee_Saved_Regs(); ++i) {
    INT index = Helper_Index(Cgdwarf_Nth_Callee_Saved_Reg(i));
    if (index) {
      mask |= 1U << (index - 1);
      if (index > count) count = index;
    }
  }
  if (mask != (1U << count) - 1)
    return FALSE;

  // The shared temporary estimate alone can imply a large frame. All fixed
  // locals are SP-relative here, and s0 must be available to the user.
  Gen_Frame_Pointer = FALSE;
  if (!count && !PU_Has_Calls)
    return FALSE;  // A leaf with no clobbers only needs its ordinary local frame.
  helper_count = count;
  return TRUE;
}

// Suppress only the shared saves whose ABI slots belong to the helper.
BOOL EETARG_Helper_Saves(TN *reg)
{
  INT index = Helper_Index(reg);
  return index && index <= helper_count;
}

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

// Wrap the common frame with the selected helper or interrupt context.
void EETARG_Fixup_Entry_Code(BB *bb)
{
  if (helper_count >= 0) {
    // Save before the shared local allocation. The link goes to t0, not ra.
    BB_Prepend_Op(bb, Mk_OP(TOP_save_gprs, Gen_Literal_TN(helper_count, 4)));
  } else if (Get_Current_PU().flags & RISCV_INTERRUPT_MASK) {
    OPS saved = OPS_EMPTY;
    RISCV_Interrupt_Context(&saved, FALSE);
    BB_Prepend_Ops(bb, &saved);
  }
}

// Tail to the restore helper after local teardown. Interrupts instead reload
// their caller context immediately before the privileged transfer.
void EETARG_Fixup_Exit_Code(BB *bb)
{
  if (helper_count >= 0) {
    // Shared CG has released the local frame. The helper consumes the
    // outer save area and returns to the caller with the original ra.
    OP *ret = BB_last_op(bb);
    FmtAssert(ret && OP_code(ret) == TOP_ret, ("RV64 restore needs an ordinary return"));
    OP *tail = Mk_OP(TOP_restore_gprs, Gen_Literal_TN(helper_count, 4));
    OP_srcpos(tail) = OP_srcpos(ret);
    BB_Insert_Op_Before(bb, ret, tail);
    BB_Remove_Op(bb, ret);
  } else if (Get_Current_PU().flags & RISCV_INTERRUPT_MASK) {
    OP *transfer = BB_last_op(bb);
    FmtAssert(transfer && (OP_code(transfer) == TOP_mret ||
              OP_code(transfer) == TOP_sret || OP_code(transfer) == TOP_uret),
              ("RISC-V interrupt exit must terminate in a trap return"));
    OPS restored = OPS_EMPTY;
    RISCV_Interrupt_Context(&restored, TRUE);
    BB_Insert_Ops_Before(bb, transfer, &restored);
  }
}

// An interrupt handler must regain control to restore the interrupted
// context and execute mret, sret or uret, even when its last action is a call.
BOOL EETARG_Can_Do_Tail_Calls()
{
  return (Get_Current_PU().flags & RISCV_INTERRUPT_MASK) == 0;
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

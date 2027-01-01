// Define RV64 architecture queries for the shared scheduler and CG passes.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#ifndef RISCV64_CGTARGET_ARCH_INCLUDED
#define RISCV64_CGTARGET_ARCH_INCLUDED

#include "config_targ.h"

// Use the shared CG parser for ISA metadata, alignment and frame policy.
// Normal frames use inline saves and naturally aligned scalar accesses.
extern char *RISCV_Arch_Extensions;
extern BOOL RISCV_Strict_Align;
extern BOOL RISCV_Save_Restore;
#define CGTARG_OPTIONS \
  { OVK_NAME, OV_INTERNAL, TRUE, "arch_extensions", "", \
    0, 0, 0, &RISCV_Arch_Extensions, NULL }, \
  { OVK_BOOL, OV_INTERNAL, TRUE, "save_restore", "", \
    0, 0, 0, &RISCV_Save_Restore, NULL }, \
  { OVK_BOOL, OV_INTERNAL, TRUE, "strict_align", "", \
    0, 0, 0, &RISCV_Strict_Align, NULL },

// Shared EMT_Begin_File owns the single assembly file preamble.
extern void CGEMIT_File_Attributes(FILE *file);
#define ASM_DIR_FILE_ATTRIBUTES() CGEMIT_File_Attributes(Asm_File)

// Interrupts restore physical registers after the shared frame is removed.
#define EETARG_HAS_EXIT_FIXUP 1

// Select the frame strategy once after shared CG discovers asm clobbers.
// An accepted helper owns the return address and the complete integer prefix.
#define EETARG_HAS_FRAME_HELPERS 1
extern BOOL EETARG_Select_Frame_Helpers(BOOL gra_run, BOOL is_region);
extern BOOL EETARG_Helper_Saves(TN *reg);

// Report the helper-owned stack prefix to shared assembly unwind emission.
#define CGEMIT_HAS_FRAME_HELPER_CFI 1
extern INT CGEMIT_Frame_Helper_CFI(FILE *file, OP *op);

#define INST_BYTES 4
#define DEFAULT_LONG_BRANCH_LIMIT 4092
#define DEFAULT_BRP_BRANCH_LIMIT DEFAULT_LONG_BRANCH_LIMIT
#define MIN_BRANCH_DISP 4096

// Local branch encodings are legalized by the target assembly emitter
// after allocation and BB layout.
#define CGTARG_HAS_ASM_BRANCH_RELAXATION 1

// RISC-V uses PC-relative GOT references. The psABI reserves gp across calls.
#define CGTARG_NEEDS_GP_PROLOG 0

// The generic processor model has a single issue slot.
inline INT32 CGTARG_Issue_Width() { return 1; }

// Use the generic branch cost unless the user overrides it.
inline INT32 CGTARG_Branch_Taken_Penalty()
{
  return CGTARG_branch_taken_penalty_overridden ? CGTARG_branch_taken_penalty : 1;
}

// RV64IM has neither branch-likely instructions nor predicated transfers.
inline BOOL CGTARG_Use_Brlikely(float) { return FALSE; }
inline BOOL CGTARG_Can_Predicate_Calls() { return FALSE; }
inline BOOL CGTARG_Can_Predicate_Returns() { return FALSE; }
inline BOOL CGTARG_Can_Predicate_Branches() { return FALSE; }
inline BOOL CGTARG_Can_Predicate() { return FALSE; }

// Shared hyperblock conversion calls this only on a predicated target.
extern void Make_Branch_Conditional(BB *bb);

// Without the C extension the PC is four-byte aligned.
inline INT CGTARG_Text_Alignment() { return INST_BYTES; }
inline TOP CGTARG_Noop_Top() { return TOP_nop; }
inline TOP CGTARG_Noop_Top(ISA_EXEC_UNIT_PROPERTY) { return TOP_nop; }

// The scheduler sees the TOP chosen by instruction selection.
inline TOP CGTARG_Simulated_Top(OP *op, ISA_EXEC_UNIT_PROPERTY)
{
  return OP_code(op);
}

// Preserve ordering at barriers, including the admitted empty volatile asm,
// cache block management, and vector-state configuration operations.
inline BOOL CGTARG_Is_OP_Barrier(OP *op)
{
  const TOP top = OP_code(op);
  return top == TOP_asm || top == TOP_fwd_bar || top == TOP_bwd_bar ||
         top == TOP_fence_rw_rw ||
         top == TOP_fence_r_rw || top == TOP_fence_rw_w || top == TOP_fence_tso ||
         top == TOP_vsetvli_e32m1 || top == TOP_vsetvli_e64m1 ||
         TOP_is_cache_block(top) || TOP_is_atomic_rmw(top) || TOP_is_atomic_reservation(top) || top == TOP_ecall || top == TOP_ebreak;
}

// The intrinsic-call pseudo remains distinguishable from real instructions.
inline BOOL CGTARG_Is_OP_Intrinsic(OP *op) { return OP_code(op) == TOP_intrncall; }

// RV64IM has no target-specific shift hazards or indexed load/store forms.
inline BOOL CGTARG_Is_Bad_Shift_Op(OP *) { return FALSE; }
inline BOOL CGTARG_Is_Shift_Redundant(OP *) { return FALSE; }
inline BOOL CGTARG_Have_Indexed_Mem_Insts() { return FALSE; }
inline BOOL Has_Single_FP_Condition_Code() { return FALSE; }

// A constant add into the same register can advance a memory address.
inline BOOL CGTARG_Is_OP_Addr_Incr(OP *op)
{
  return OP_code(op) == TOP_addi && TN_has_value(OP_opnd(op, 1)) &&
         OP_result(op, 0) == OP_opnd(op, 0);
}

// ADD copies XLEN; RV64 ADDW also canonicalizes a 32-bit value.
inline TOP CGTARG_Copy_Op(UINT8 size, BOOL is_float)
{
  return is_float ? TOP_UNDEFINED : (size == 4 && Is_Target_64bit() ? TOP_addw : TOP_add);
}

// A conditional branch has no ISA-level prediction hint.
inline BOOL CGTARG_Has_Branch_Predict() { return FALSE; }

#endif

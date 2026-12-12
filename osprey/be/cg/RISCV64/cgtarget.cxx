// Implement the RV64 operation and dependence hooks used by shared CG.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include "defs.h"
#include "cgtarget.h"
#include "cg_dep_graph.h"
#include "targ_isa_lits.h"
#include "targ_sim.h"

UINT32 CGTARG_branch_taken_penalty;
BOOL CGTARG_branch_taken_penalty_overridden = FALSE;
TOP CGTARG_Invert_Table[TOP_count + 1];

// Set up the shared inversion query once CG has selected RV64IM.
// Leave operations without an exact inverse at TOP_UNDEFINED.
void CGTARG_Initialize()
{
  for (INT index = 0; index <= TOP_count; ++index) {
    CGTARG_Invert_Table[index] = TOP_UNDEFINED;
  }
  CGTARG_Invert_Table[TOP_beq] = TOP_bne;
  CGTARG_Invert_Table[TOP_bne] = TOP_beq;
  CGTARG_Invert_Table[TOP_blt] = TOP_bge;
  CGTARG_Invert_Table[TOP_bge] = TOP_blt;
  CGTARG_Invert_Table[TOP_bltu] = TOP_bgeu;
  CGTARG_Invert_Table[TOP_bgeu] = TOP_bltu;
}

// Resolve a dedicated integer or floating-point pseudo through the register table.
// The caller's outputs are untouched if the pseudo has no physical binding.
BOOL CGTARG_Preg_Register_And_Class(WN_OFFSET preg, ISA_REGISTER_CLASS *rclass,
                                    REGISTER *physical_reg)
{
  const bool fp = Preg_Offset_Is_Float(preg);
  if (!fp && !Preg_Offset_Is_Int(preg)) {
    return FALSE;
  }
  const ISA_REGISTER_CLASS bank = fp ? ISA_REGISTER_CLASS_float : ISA_REGISTER_CLASS_integer;
  const INT machine_reg = preg - (fp ? Float_Preg_Min_Offset : Int_Preg_Min_Offset);
  for (REGISTER reg = REGISTER_MIN; reg <= REGISTER_CLASS_last_register(bank); ++reg) {
    if (REGISTER_machine_id(bank, reg) == machine_reg) {
      *rclass = bank;
      *physical_reg = reg;
      return TRUE;
    }
  }
  return FALSE;
}

// RV64IM register results are written whenever their operation executes.
void CGTARG_Init_OP_cond_def_kind(OP *op)
{
  Set_OP_cond_def_kind(op, OP_ALWAYS_UNC_DEF);
}

// Return the operand that contributes all XLEN result bits, or -1.
// Word adds sign-extend and therefore require an explicit typed copy flag.
INT CGTARG_Copy_Operand(OP *op)
{
  if (OP_copy(op)) {
    return OP_COPY_OPND;
  }
  const TOP top = OP_code(op);
  if ((top == TOP_addi || top == TOP_add) && TN_is_zero(OP_opnd(op, 1))) {
    return 0;
  }
  if (top == TOP_add && TN_is_zero(OP_opnd(op, 0))) {
    return 1;
  }
  return -1;
}

// ADDI takes a signed 12-bit immediate.
BOOL CGTARG_Can_Fit_Immediate_In_Add_Instruction(INT64 value)
{
  return ISA_LC_Value_In_Class(value, LC_simm12);
}

// ADDI from x0 or a sign-extending LUI can materialize a full register.
BOOL CGTARG_Can_Load_Immediate_In_Single_Instruction(INT64 value)
{
  return ISA_LC_Value_In_Class(value, LC_simm12) ||
         (value >= -2147483648LL && value <= 2147483647LL && value % 4096 == 0);
}


// Use the generated latency directly. The generic machine models no bypass.
void CGTARG_Adjust_Latency(OP *, OP *, CG_DEP_KIND, UINT8, INT *)
{
}

// A transfer stays after the register-only instructions in its block.
BOOL CGTARG_Dependence_Required(OP *pred, OP *succ)
{
  return OP_xfer(pred) || OP_xfer(succ);
}

// RV64 local scheduling operates within the basic block. It never speculates.
BOOL CGTARG_Can_Be_Speculative(OP *)
{
  return FALSE;
}

// RV64IM does not encode speculative-load or check-load operations.
BOOL CGTARG_Is_OP_Advanced_Load(OP *)
{
  return FALSE;
}

BOOL CGTARG_Is_OP_Check_Load(OP *)
{
  return FALSE;
}

// Return the scalar memory width for dependence analysis. The initial RVV
// block keeps its VL-sized accesses outside fixed-width dependence queries.
UINT32 CGTARG_Mem_Ref_Bytes(const OP *op)
{
  const TOP top = OP_code(op);
  if (TOP_is_atomic_rmw(top)) {
    return TOP_is_atomic_word(top) ? 4 : 8;
  }
  switch (top) {
    case TOP_lb:
    case TOP_lbu:
    case TOP_sb: return 1;
    case TOP_lh:
    case TOP_lhu:
    case TOP_sh: return 2;
    case TOP_lw:
    case TOP_lwu:
    case TOP_sw: return 4;
    case TOP_ld:
    case TOP_sd: return 8;
    case TOP_vle32_v:
    case TOP_vle32_v_masked:
    case TOP_vse32_v_masked:
    case TOP_vle64_v:
    case TOP_vle64_v_masked:
    case TOP_vse64_v:
    case TOP_vse64_v_masked:
    case TOP_vse32_v: FmtAssert(FALSE, ("RVV memory width depends on VL")); break;
    default: FmtAssert(FALSE, ("RV64 dependence query requires a memory instruction"));
  }
  return 0;
}

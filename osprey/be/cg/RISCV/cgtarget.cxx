// Implement the RV64 operation and dependence hooks used by shared CG.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include "defs.h"
#include "annotations.h"
#include "cgtarget.h"
#include "cg_dep_graph.h"
#include "targ_isa_lits.h"
#include "targ_sim.h"
#include "cgexp.h"
#include "config_targ.h"
#include "erglob.h"
#include "expand_riscv.h"
#include "wn.h"
#include <ctype.h>

UINT32 CGTARG_branch_taken_penalty;
BOOL CGTARG_branch_taken_penalty_overridden = FALSE;
TOP CGTARG_Invert_Table[TOP_count + 1];

// Hyperblock conversion must respect CGTARG_Can_Predicate on RV64.
void Make_Branch_Conditional(BB *)
{
  FmtAssert(FALSE, ("RV64 does not provide predicated branches"));
}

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

// Return the fixed scalar memory width, including floating-point accesses
// and event loads, for dependence analysis. RVV widths depend on VL.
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
    case TOP_lw_pcrel:
    case TOP_lwu:
    case TOP_cv_elw:
    case TOP_flw:
    case TOP_fsw:
    case TOP_sw: return 4;
    case TOP_ld:
    case TOP_ld_pcrel:
    case TOP_fld:
    case TOP_fsd:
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

// A branch has at most one local label. An indirect transfer has none.
void CGTARG_Branch_Info(const OP *op, INT *first, INT *count)
{
  const INT target = OP_find_opnd_use(op, OU_target);
  const BOOL local = target >= 0 && TN_is_label(OP_opnd(op, target));
  *first = local ? target : -1;
  *count = local ? 1 : 0;
}

VARIANT CGTARG_Analyze_Branch(OP *op, TN **first, TN **second)
{
  VARIANT variant;
  switch (OP_code(op)) {
    case TOP_beq: variant = V_BR_I8EQ; break;
    case TOP_bne: variant = V_BR_I8NE; break;
    case TOP_blt: variant = V_BR_I8LT; break;
    case TOP_bge: variant = V_BR_I8GE; break;
    case TOP_bltu: variant = V_BR_U8LT; break;
    case TOP_bgeu: variant = V_BR_U8GE; break;
    default:
      *first = *second = NULL;
      return OP_code(op) == TOP_jal ? V_BR_ALWAYS : V_BR_NONE;
  }
  *first = OP_opnd(op, 0);
  *second = OP_opnd(op, 1);
  return variant;
}

// RV64 conditional branches compare their own operands.
VARIANT CGTARG_Analyze_Compare(OP *op, TN **first, TN **second, OP **compare)
{
  *compare = NULL;
  return CGTARG_Analyze_Branch(op, first, second);
}

// The ABI supplies the spill type and shared frame layout supplies its slot.
void CGTARG_Load_From_Memory(TN *tn, ST *slot, OPS *ops)
{
  const TYPE_ID type = TY_mtype(ST_type(slot));
  Exp_Load(type, type, tn, slot, 0, ops, V_NONE);
}

void CGTARG_Store_To_Memory(TN *tn, ST *slot, OPS *ops)
{
  Exp_Store(TY_mtype(ST_type(slot)), tn, slot, 0, ops, V_NONE);
}

// The generic RV64 model uses normal arcs without target-specific bypass.
INT CGTARG_ARC_Sched_Latency(ARC *arc) { return ARC_latency(arc); }
INT32 CGTARG_Special_Min_II(BB *, BOOL) { return 0; }
void CGTARG_Compute_Branch_Parameters(INT32 *miss, INT32 *fixed, INT32 *taken, double *factor)
{
  *miss = *fixed = 0;
  *taken = CGTARG_branch_taken_penalty;
  *factor = 0.0;
}

void CGTARG_Compute_PRC_INFO(BB *bb, PRC_INFO *info)
{
  memset(info, 0, sizeof(*info));
  OP *op;
  FOR_ALL_BB_OPs_FWD(bb, op) {
    if (OP_dummy(op)) continue;
    ++info->refs[PRC_INST];
    if (OP_memory(op)) ++info->refs[PRC_MEMREF];
    if (OP_flop(op)) ++info->refs[PRC_FLOP];
  }
}

void CGTARG_Print_PRC_INFO(FILE *file, PRC_INFO *info, INT, const char *prefix, const char *suffix)
{
  fprintf(file, "%s%d instructions, %d memory operations%s", prefix,
          info->refs[PRC_INST], info->refs[PRC_MEMREF], suffix);
}

// The baseline has no implicit TNs, conditional register-bank conflicts,
// hardware loop, likely branch, or speculative load forms.
BOOL CGTARG_OP_Defs_TN(OP *, TN *) { return FALSE; }
BOOL CGTARG_OP_Refs_TN(OP *, TN *) { return FALSE; }
BOOL CGTARG_Interference_Required() { return FALSE; }
void CGTARG_Interference_Initialize(INT32, BOOL, void (*)(void *, void *)) {}
void CGTARG_Interference_Finalize() {}
void CGTARG_Result_Live_Range(void *, OP *, INT32) {}
void CGTARG_Operand_Live_Range(void *, INT, OP *, INT32) {}
BOOL CGTARG_Is_OP_Speculative(OP *) { return FALSE; }
BOOL CGTARG_OP_is_counted_loop(OP *) { return FALSE; }
BOOL CGTARG_Can_Change_To_Brlikely(OP *, TOP *) { return FALSE; }
BOOL CGTARG_Check_OP_For_HB_Suitability(OP *) { return FALSE; }
TOP CGTARG_Which_OP_Select(UINT16, BOOL, BOOL) { return TOP_UNDEFINED; }
TOP CGTARG_Equiv_Nonindex_Memory_Op(OP *) { return TOP_UNDEFINED; }

void CGTARG_Perform_THR_Code_Generation(OP *, OP *, THR_TYPE)
{
  FmtAssert(FALSE, ("RV64 has no speculative recovery instruction"));
}

void CGTARG_Handle_Errata_Hazard(OP *, INT, INT)
{
  FmtAssert(FALSE, ("generic RV64 model has no target errata hazard"));
}

static TN *asm_operand_tns[2 * ASM_OP_size];
static INT asm_operand_count;

// Reset matching-constraint state for the next shared ASM statement.
void CGTARG_Init_Asm_Constraints()
{
  asm_operand_count = 0;
}

// After shared operand substitution, diagnose unresolved references before
// unescaping literal percent signs. The caller supplies the source line.
void CGTARG_Postprocess_Asm_String(char *text)
{
  char *out = text;
  for (const char *scan = text; *scan; ++scan) {
    if (*scan == '%') {
      const unsigned char next = scan[1];
      if (next == '%') {
        ++scan;
      } else if (isdigit(next) ||
                 (isalpha(next) && isdigit(static_cast<unsigned char>(scan[2])))) {
        ErrMsg(EC_Misc_User_Abort, "invalid 'asm': invalid operand reference");
        return;
      }
    }
    *out++ = *scan;
  }
  *out = '\0';
}

// Shared emission calls this target fixup after allocation and frame layout,
// before determining label and branch distances.
void Hardware_Workarounds()
{
  RV64_Legalize_Frame_Addresses();
}

// Select an integer or floating-point register TN or an immediate for shared
// ASM expansion. Matching inputs reuse an output TN, and unsupported forms
// report an error before returning a placeholder for the caller.
TN *CGTARG_TN_For_Asm_Operand(const char *constraint, const WN *value, TN *preferred,
                             ISA_REGISTER_SUBCLASS *subclass, const WN *, TY_IDX type)
{
  while (*constraint == '=' || *constraint == '&' || *constraint == '%')
    ++constraint;

  *subclass = ISA_REGISTER_SUBCLASS_UNDEFINED;
  TN *operand = NULL;
  if (*constraint == 'r' && constraint[1] == '\0') {
    const TYPE_ID mtype = value ? WN_rtype(value) : type;
    if (MTYPE_is_integral(mtype) || mtype == MTYPE_A8)
      operand = preferred ? preferred : Build_TN_Of_Mtype(mtype);
  } else if (*constraint == 'f' && constraint[1] == '\0') {
    const TYPE_ID mtype = value ? WN_rtype(value) : type;
    if (RV64_Has_FD(Target_ISA) && (mtype == MTYPE_F4 || mtype == MTYPE_F8))
      operand = preferred ? preferred : Build_TN_Of_Mtype(mtype);
  } else if ((*constraint == 'i' || *constraint == 'n') && constraint[1] == '\0') {
    if (value && WN_operator(value) == OPR_INTCONST)
      operand = Gen_Literal_TN(WN_const_val(value), MTYPE_byte_size(WN_rtype(value)));
  } else if (isdigit(static_cast<unsigned char>(*constraint))) {
    char *end = NULL;
    const long index = strtol(constraint, &end, 10);
    if (*end == '\0' && index >= 0 && index < asm_operand_count)
      operand = asm_operand_tns[index];
  }

  if (!operand) {
    ErrMsg(EC_Misc_User_Abort, "unsupported RV64 inline assembly operand constraint or value");
    operand = Build_TN_Of_Mtype(MTYPE_I8);
  }
  FmtAssert(asm_operand_count < 2 * ASM_OP_size, ("too many RV64 ASM operands"));
  asm_operand_tns[asm_operand_count++] = operand;
  return operand;
}

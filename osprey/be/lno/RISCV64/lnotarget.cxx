// Provide integer RV64 target estimates for the shared LNO cost model.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include "defs.h"
#include "errors.h"
#include "lnotarget.h"

static double Add_Resource(TI_RES_COUNT *count, TOP top)
{
  TI_RES_COUNT_Add_Op_Resources(count, top);
  return 1.0;
}

// Select a single integer TOP when the latency model can represent the WHIRL
// operation directly. The resource model handles multi-instruction cases.
TOP LNOTARGET_Whirl_To_Top(WN *wn)
{
  const TYPE_ID type = WN_rtype(wn);
  if (!MTYPE_is_integral(type)) {
    return TOP_UNDEFINED;
  }
  const BOOL xlen = MTYPE_byte_size(type) == 8;
  const BOOL sign = MTYPE_is_signed(type);
  switch (WN_operator(wn)) {
    case OPR_ADD: return xlen ? TOP_add : TOP_addw;
    case OPR_SUB: return xlen ? TOP_sub : TOP_subw;
    case OPR_MPY: return xlen ? TOP_mul : TOP_mulw;
    case OPR_DIV: return xlen ? (sign ? TOP_div : TOP_divu) : (sign ? TOP_divw : TOP_divuw);
    case OPR_REM: return xlen ? (sign ? TOP_rem : TOP_remu) : (sign ? TOP_remw : TOP_remuw);
    case OPR_BAND: return TOP_and;
    case OPR_BIOR: return TOP_or;
    case OPR_BXOR: return TOP_xor;
    case OPR_SHL: return xlen ? TOP_sll : TOP_sllw;
    case OPR_ASHR: return xlen ? TOP_sra : TOP_sraw;
    case OPR_LSHR: return xlen ? TOP_srl : TOP_srlw;
    default: return TOP_UNDEFINED;
  }
}

// Charge the usual scalar increment and conditional backedge.
void LNOTARGET_Loop_Inc_Test_Res(TI_RES_COUNT *count)
{
  Add_Resource(count, TOP_addi);
  Add_Resource(count, TOP_bne);
}

// Charge two shifts for a zero extension. The signed word path requires
// one sign-extending instruction. A negative estimate asks LNO to bail out.
double LNOTARGET_Cvt_Res(TI_RES_COUNT *count, OPCODE opcode)
{
  const TYPE_ID from = OPCODE_desc(opcode);
  const TYPE_ID to = OPCODE_rtype(opcode);
  if (!MTYPE_is_integral(from) || !MTYPE_is_integral(to)) {
    return -1.0;
  }
  if (from == MTYPE_U4 && MTYPE_byte_size(to) == 8) {
    Add_Resource(count, TOP_slli);
    return 1.0 + Add_Resource(count, TOP_srli);
  }
  return Add_Resource(count, TOP_addiw);
}

INT LNOTARGET_Cvt_Lat(OPCODE opcode)
{
  if (OPCODE_desc(opcode) == MTYPE_U4 && MTYPE_byte_size(OPCODE_rtype(opcode)) == 8) {
    return LNOTARGET_Top_Latency(TOP_slli) + LNOTARGET_Top_Latency(TOP_srli);
  }
  return LNOTARGET_Top_Latency(TOP_addiw);
}

#define RV64_LNO_WORD_RESOURCE(name, xlen, word) \
  double LNOTARGET_Int_##name##_Res(TI_RES_COUNT *count, BOOL eight_bytes) \
  { return Add_Resource(count, eight_bytes ? TOP_##xlen : TOP_##word); }

RV64_LNO_WORD_RESOURCE(Add, add, addw)
RV64_LNO_WORD_RESOURCE(Sub, sub, subw)
RV64_LNO_WORD_RESOURCE(Neg, sub, subw)
RV64_LNO_WORD_RESOURCE(Mult, mul, mulw)
RV64_LNO_WORD_RESOURCE(Div, div, divw)
RV64_LNO_WORD_RESOURCE(Rem, rem, remw)
RV64_LNO_WORD_RESOURCE(Shl, sll, sllw)
RV64_LNO_WORD_RESOURCE(Ashr, sra, sraw)
RV64_LNO_WORD_RESOURCE(Lshr, srl, srlw)
#undef RV64_LNO_WORD_RESOURCE

#define RV64_LNO_RESOURCE(name, opcode) \
  double LNOTARGET_Int_##name##_Res(TI_RES_COUNT *count) \
  { return Add_Resource(count, TOP_##opcode); }

RV64_LNO_RESOURCE(Band, and)
RV64_LNO_RESOURCE(Bior, or)
RV64_LNO_RESOURCE(Bxor, xor)
RV64_LNO_RESOURCE(Bnot, xori)
RV64_LNO_RESOURCE(Lnot, sltiu)
RV64_LNO_RESOURCE(Cvtl, slli)
RV64_LNO_RESOURCE(Eq, beq)
RV64_LNO_RESOURCE(Ne, bne)
RV64_LNO_RESOURCE(Gt, blt)
RV64_LNO_RESOURCE(Ge, bge)
RV64_LNO_RESOURCE(Lt, blt)
RV64_LNO_RESOURCE(Le, bge)
#undef RV64_LNO_RESOURCE

double LNOTARGET_Int_Mod_Res(TI_RES_COUNT *count, BOOL eight_bytes)
{
  // Signed MOD can require a correction when REM has a different sign.
  LNOTARGET_Int_Rem_Res(count, eight_bytes);
  Add_Resource(count, TOP_bge);
  return 2.0 + LNOTARGET_Int_Add_Res(count, eight_bytes);
}

double LNOTARGET_Int_DivRem_Res(TI_RES_COUNT *count, BOOL eight_bytes)
{
  return LNOTARGET_Int_Div_Res(count, eight_bytes) +
         LNOTARGET_Int_Rem_Res(count, eight_bytes);
}

double LNOTARGET_Int_Abs_Res(TI_RES_COUNT *count, BOOL eight_bytes)
{
  Add_Resource(count, TOP_bge);
  return 1.0 + LNOTARGET_Int_Neg_Res(count, eight_bytes);
}

double LNOTARGET_Int_Select_Res(TI_RES_COUNT *count)
{
  Add_Resource(count, TOP_beq);
  Add_Resource(count, TOP_addi);
  return 2.0 + Add_Resource(count, TOP_addi);
}

double LNOTARGET_Int_Min_Max_Res(TI_RES_COUNT *count, BOOL)
{
  return LNOTARGET_Int_Select_Res(count);
}

double LNOTARGET_Int_Bnor_Res(TI_RES_COUNT *count)
{
  Add_Resource(count, TOP_or);
  return 1.0 + Add_Resource(count, TOP_xori);
}

double LNOTARGET_Int_Land_Res(TI_RES_COUNT *count)
{
  Add_Resource(count, TOP_sltu);
  Add_Resource(count, TOP_sltu);
  return 2.0 + Add_Resource(count, TOP_and);
}

double LNOTARGET_Int_Lior_Res(TI_RES_COUNT *count)
{
  Add_Resource(count, TOP_or);
  return 1.0 + Add_Resource(count, TOP_sltu);
}

double LNOTARGET_Int_Cand_Res(TI_RES_COUNT *count)
{
  Add_Resource(count, TOP_beq);
  return 1.0 + Add_Resource(count, TOP_sltu);
}

double LNOTARGET_Int_Cior_Res(TI_RES_COUNT *count)
{
  Add_Resource(count, TOP_bne);
  return 1.0 + Add_Resource(count, TOP_sltu);
}

double LNOTARGET_Int_Lda_Res(TI_RES_COUNT *count)
{
  Add_Resource(count, TOP_auipc);
  return 1.0 + Add_Resource(count, TOP_addi);
}

// The RV64 backend rejects floating-point and complex WHIRL before LNO.
// Keep a diagnostic here if a caller violates that phase boundary.
static INT Unsupported_FP_Model()
{
  FmtAssert(FALSE, ("RV64IM LNO cannot model floating-point or complex operations"));
  return 0;
}

#define RV64_LNO_UNSUPPORTED_RESOURCE(name) \
  double LNOTARGET_##name##_Res(TI_RES_COUNT *, TYPE_ID) { return Unsupported_FP_Model(); }
#define RV64_LNO_UNSUPPORTED_LATENCY(name) \
  INT LNOTARGET_##name##_Lat(TYPE_ID) { return Unsupported_FP_Model(); }

RV64_LNO_UNSUPPORTED_RESOURCE(FP_Madd)
RV64_LNO_UNSUPPORTED_RESOURCE(FP_Min_Max)
RV64_LNO_UNSUPPORTED_RESOURCE(FP_Div)
RV64_LNO_UNSUPPORTED_RESOURCE(FP_Recip)
RV64_LNO_UNSUPPORTED_RESOURCE(FP_Rsqrt)
RV64_LNO_UNSUPPORTED_RESOURCE(FP_Sqrt)
RV64_LNO_UNSUPPORTED_RESOURCE(Complex_Add)
RV64_LNO_UNSUPPORTED_RESOURCE(Complex_Mult)
RV64_LNO_UNSUPPORTED_RESOURCE(Complex_Neg)
RV64_LNO_UNSUPPORTED_LATENCY(FP_Madd_Add)
RV64_LNO_UNSUPPORTED_LATENCY(FP_Madd_Mult)
RV64_LNO_UNSUPPORTED_LATENCY(FP_Min_Max)
RV64_LNO_UNSUPPORTED_LATENCY(FP_Div)
RV64_LNO_UNSUPPORTED_LATENCY(FP_Recip)
RV64_LNO_UNSUPPORTED_LATENCY(FP_Rsqrt)
RV64_LNO_UNSUPPORTED_LATENCY(FP_Sqrt)
RV64_LNO_UNSUPPORTED_LATENCY(Complex_Add)
RV64_LNO_UNSUPPORTED_LATENCY(Complex_Mult)
RV64_LNO_UNSUPPORTED_LATENCY(Complex_Neg)
#undef RV64_LNO_UNSUPPORTED_RESOURCE
#undef RV64_LNO_UNSUPPORTED_LATENCY

double LNOTARGET_FP_Exp_Res(TI_RES_COUNT *, INTRINSIC, INT)
{
  return Unsupported_FP_Model();
}

INT LNOTARGET_FP_Exp_Lat(INTRINSIC, INT)
{
  return Unsupported_FP_Model();
}

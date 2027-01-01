// Select RV64 integer atomic instructions for shared WHIRL-to-OP expansion.
// The common CG owns return PREGs, scheduling, register allocation and emission.
// See doc/OPEN64-ATOMIC-INTRINSICS-O0-PLAN.md for the existing WHIRL forms.

#include "defs.h"
#include "errors.h"
#include "erglob.h"
#include "cgir.h"
#include "cgexp.h"
#include "config_targ_opt.h"
#include "cgexp_internals.h"
#include "expand_riscv.h"
#include "tag.h"
#include "label_util.h"
#include "targ_isa_subset.h"
#include "cg_atomic.h"
#include "wn.h"

namespace {

// Read the source storage type, before the register-width promotion of a PARM.
TYPE_ID Memory_Type(const WN *node, INT index)
{
  const WN *parm = WN_kid(node, index);
  if (WN_operator(parm) != OPR_PARM)
    return MTYPE_UNKNOWN;
  const TY_IDX pointer = WN_ty(parm);
  if (TY_kind(pointer) != KIND_POINTER)
    return MTYPE_UNKNOWN;
  const TY_IDX memory = TY_pointed(pointer);
  const TYPE_ID type = TY_mtype(memory);
  if (!MTYPE_is_integral(type) || MTYPE_byte_size(type) > 8 ||
      TY_align(memory) < MTYPE_byte_size(type))
    return MTYPE_UNKNOWN;
  return type;
}

// Use the ordinary indirect memory expanders. The atomic access itself has
// observable effects even when the scalar result is dead at -O0.
void Load(TN *result, TYPE_ID type, TN *base, OPS *ops, bool atomic)
{
  const OPCODE opcode = OPCODE_make_op(OPR_ILOAD, Mtype_comparison(type), type);
  Expand_Load(opcode, result, base, Gen_Literal_TN(0, 4), V_NONE, ops);
  if (atomic)
    Set_OP_volatile(OPS_last(ops));
}

void Store(TYPE_ID type, TN *value, TN *base, OPS *ops, bool atomic)
{
  Expand_Store(type, RV64_Integral_Operand(value, Mtype_comparison(type), ops),
               base, Gen_Literal_TN(0, 4), V_NONE, ops);
  if (atomic)
    Set_OP_volatile(OPS_last(ops));
}

// Use the same A6S access mappings for both the value and by-address forms.
void Ordered_Load(TN *result, TYPE_ID type, TN *base, CG_ATOMIC_ORDER order, OPS *ops)
{
  if (order == CG_ATOMIC_SEQ_CST)
    Build_OP(TOP_fence_rw_rw, ops);
  Load(result, type, base, ops, true);
  if (CG_Atomic_Has_Acquire(order))
    Build_OP(TOP_fence_r_rw, ops);
}

void Ordered_Store(TYPE_ID type, TN *value, TN *base, CG_ATOMIC_ORDER order, OPS *ops)
{
  if (CG_Atomic_Has_Release(order))
    Build_OP(TOP_fence_rw_w, ops);
  Store(type, value, base, ops, true);
  if (order == CG_ATOMIC_SEQ_CST)
    Build_OP(TOP_fence_rw_rw, ops);
}

void Thread_Fence(CG_ATOMIC_ORDER order, OPS *ops)
{
  switch (order) {
    case CG_ATOMIC_RELAXED: return;
    case CG_ATOMIC_CONSUME:
    case CG_ATOMIC_ACQUIRE: Build_OP(TOP_fence_r_rw, ops); return;
    case CG_ATOMIC_RELEASE: Build_OP(TOP_fence_rw_w, ops); return;
    case CG_ATOMIC_ACQ_REL: Build_OP(TOP_fence_tso, ops); return;
    case CG_ATOMIC_SEQ_CST: Build_OP(TOP_fence_rw_rw, ops); return;
  }
}

TOP Reservation_Load(bool word, CG_ATOMIC_ORDER order)
{
  if (order == CG_ATOMIC_SEQ_CST)
    return word ? TOP_lr_w_aqrl : TOP_lr_d_aqrl;
  if (CG_Atomic_Has_Acquire(order))
    return word ? TOP_lr_w_aq : TOP_lr_d_aq;
  return word ? TOP_lr_w : TOP_lr_d;
}

TOP Reservation_Store(bool word, CG_ATOMIC_ORDER order)
{
  if (CG_Atomic_Has_Release(order))
    return word ? TOP_sc_w_rl : TOP_sc_d_rl;
  return word ? TOP_sc_w : TOP_sc_d;
}

// A narrow reservation reads the naturally aligned containing word. Compute
// the lane offset and mask before the reservation begins.
struct LANE {
  TN *base;
  TN *shift;
  TN *mask;
};

LANE Select_Lane(TN *address, INT width, OPS *ops)
{
  LANE lane = {Build_TN_Of_Mtype(MTYPE_U8), Build_TN_Of_Mtype(MTYPE_U8),
               Build_TN_Of_Mtype(MTYPE_U8)};
  TN *offset = Build_TN_Of_Mtype(MTYPE_U8);
  Expand_Binary_And(lane.base, address, Gen_Literal_TN(-4, 4), MTYPE_U8, ops);
  Expand_Binary_And(offset, address, Gen_Literal_TN(3, 4), MTYPE_U8, ops);
  Expand_Shift(lane.shift, offset, Gen_Literal_TN(3, 4), MTYPE_U8, shift_left, ops);
  TN *mask = RV64_Integral_Operand(Gen_Literal_TN((1 << (width * 8)) - 1, 4), MTYPE_U8, ops);
  Expand_Shift(lane.mask, mask, lane.shift, MTYPE_U8, shift_left, ops);
  return lane;
}

TN *Place_In_Lane(TN *value, const LANE &lane, OPS *ops)
{
  TN *shifted = Build_TN_Of_Mtype(MTYPE_U8);
  TN *masked = Build_TN_Of_Mtype(MTYPE_U8);
  Expand_Shift(shifted, RV64_Integral_Operand(value, MTYPE_U8, ops),
               lane.shift, MTYPE_U8, shift_left, ops);
  Expand_Binary_And(masked, shifted, lane.mask, MTYPE_U8, ops);
  return masked;
}

void Read_Lane(TN *result, TN *word, const LANE &lane, TYPE_ID type, OPS *ops)
{
  TN *shifted = Build_TN_Of_Mtype(MTYPE_U8);
  Expand_Shift(shifted, word, lane.shift, MTYPE_U8, shift_lright, ops);
  Expand_Convert_Length(result, shifted, Gen_Literal_TN(MTYPE_bit_size(type), 4),
                        Mtype_comparison(type), MTYPE_is_signed(type), ops);
}

// Normalize to the stored width. LR.W defines a sign-extended word,
// regardless of the C signedness.
TN *Normalize_Value(TN *value, TYPE_ID type, OPS *ops)
{
  const TYPE_ID promoted = Mtype_comparison(type);
  const INT width = MTYPE_byte_size(type);
  value = RV64_Integral_Operand(value, promoted, ops);
  if (width == 8)
    return value;
  TN *result = Build_TN_Of_Mtype(promoted);
  if (width == 4)
    Expand_Add(result, value, Gen_Literal_TN(0, 4), MTYPE_I4, ops);
  else
    Expand_Convert_Length(result, value, Gen_Literal_TN(MTYPE_bit_size(type), 4),
                          promoted, MTYPE_is_signed(type), ops);
  return result;
}

// Keep the observed value available to the modern WHIRL writeback.
// Legacy Boolean CAS compares the same normalized value without writeback.
TN *Compare_Exchange(const WN *call, TN *const *operands, TYPE_ID type,
                     bool ordered, bool boolean, OPS *ops)
{
  CG_ATOMIC_ORDER success = CG_ATOMIC_SEQ_CST;
  CG_ATOMIC_ORDER failure = CG_ATOMIC_SEQ_CST;
  if (ordered && (!CG_Read_Atomic_Order(call, 3, success) ||
                  !CG_Read_Atomic_Order(call, 4, failure, CG_ATOMIC_ORDER_FAILURE)))
    return NULL;
  const CG_ATOMIC_ORDER combined = CG_Atomic_CAS_Order(success, failure);
  const INT width = MTYPE_byte_size(type);
  const TYPE_ID promoted = Mtype_comparison(type);
  TN *old = Build_TN_Of_Mtype(width == 8 ? MTYPE_I8 : MTYPE_I4);
  TN *status = Build_TN_Of_Mtype(MTYPE_I4);
  TN *base = operands[0];
  TN *expected = Normalize_Value(operands[1], type, ops);
  TN *desired = RV64_Integral_Operand(operands[2], promoted, ops);
  TN *observed = old;
  if (width < 4) {
    const LANE lane = Select_Lane(base, width, ops);
    TN *masked_expected = Place_In_Lane(expected, lane, ops);
    TN *masked_desired = Place_In_Lane(desired, lane, ops);
    Build_OP(TOP_cmpxchg_masked_w, old, status, lane.base, masked_expected,
             masked_desired, lane.mask, Gen_Literal_TN(combined, 4), ops);
    observed = Build_TN_Of_Mtype(promoted);
    Read_Lane(observed, old, lane, type, ops);
  } else {
    Build_OP(width == 8 ? TOP_cmpxchg_rmw_d : TOP_cmpxchg_rmw_w, old, status,
             base, expected, desired, Gen_Literal_TN(combined, 4), ops);
  }
  if (!boolean || WN_rtype(call) == MTYPE_V)
    return observed;
  TN *result = Build_TN_Of_Mtype(MTYPE_I4);
  Expand_Int_Equal(result, observed, expected, promoted, ops);
  return result;
}

// Native AMOs use the acquire and release bits selected by A6S. Subtract
// reuses add with an already negated operand. NAND is selected separately.
TOP Select_AMO(ATOMIC_RMW_OPERATOR operation, bool word, CG_ATOMIC_ORDER order)
{
  const unsigned index = (CG_Atomic_Has_Acquire(order) ? 1 : 0) | (CG_Atomic_Has_Release(order) ? 2 : 0);
#define RV64_SELECT_AMO(mnemonic) do { \
    static const TOP variants[2][4] = { \
      {TOP_##mnemonic##_d, TOP_##mnemonic##_d_aq, TOP_##mnemonic##_d_rl, TOP_##mnemonic##_d_aqrl}, \
      {TOP_##mnemonic##_w, TOP_##mnemonic##_w_aq, TOP_##mnemonic##_w_rl, TOP_##mnemonic##_w_aqrl} \
    }; \
    return variants[word][index]; \
  } while (false)
  switch (operation) {
    case ATOMIC_RMW_EXCHANGE: RV64_SELECT_AMO(amoswap);
    case ATOMIC_RMW_ADD:
    case ATOMIC_RMW_SUBTRACT: RV64_SELECT_AMO(amoadd);
    case ATOMIC_RMW_AND: RV64_SELECT_AMO(amoand);
    case ATOMIC_RMW_OR: RV64_SELECT_AMO(amoor);
    case ATOMIC_RMW_XOR: RV64_SELECT_AMO(amoxor);
    case ATOMIC_RMW_NAND: return TOP_UNDEFINED;
  }
#undef RV64_SELECT_AMO
  return TOP_UNDEFINED;
}

// Select a masked word AMO for lane-independent bitwise operations and one
// allocated reservation pseudo for the other narrow updates. Return the
// old or new value without a second access to the atomic object.
TN *Read_Modify_Write(const ATOMIC_RMW_FORM &form, TYPE_ID type, TN *base,
                      TN *value, CG_ATOMIC_ORDER order, OPS *ops)
{
  const TYPE_ID promoted = Mtype_comparison(type);
  value = RV64_Integral_Operand(value, promoted, ops);
  TN *old = Build_TN_Of_Mtype(promoted);
  TN *observed = old;
  if (form.width < 4) {
    const LANE lane = Select_Lane(base, form.width, ops);
    TN *shifted = Place_In_Lane(value, lane, ops);
    if (form.operation == ATOMIC_RMW_AND ||
        form.operation == ATOMIC_RMW_OR || form.operation == ATOMIC_RMW_XOR) {
      if (form.operation == ATOMIC_RMW_AND) {
        TN *outside = Build_TN_Of_Mtype(MTYPE_U8);
        Build_OP(TOP_xori, outside, lane.mask, Gen_Literal_TN(-1, 4), ops);
        TN *with_identity = Build_TN_Of_Mtype(MTYPE_U8);
        Expand_Binary_Or(with_identity, shifted, outside, MTYPE_U8, ops);
        shifted = with_identity;
      }
      Build_OP(Select_AMO(form.operation, true, order), old, shifted, lane.base, ops);
    } else {
      TN *scratch = Build_TN_Of_Mtype(MTYPE_I4);
      Build_OP(TOP_atomic_masked_rmw_w, old, scratch, lane.base, shifted,
               lane.mask, Gen_Literal_TN(order, 4), Gen_Literal_TN(form.operation, 4), ops);
    }
    observed = Build_TN_Of_Mtype(promoted);
    Read_Lane(observed, old, lane, type, ops);
  } else if (form.operation == ATOMIC_RMW_NAND) {
    TN *scratch = Build_TN_Of_Mtype(MTYPE_I4);
    Build_OP(form.width == 4 ? TOP_atomic_nand_w : TOP_atomic_nand_d,
             old, scratch, base, value, Gen_Literal_TN(order, 4), ops);
  } else {
    TN *input = value;
    if (form.operation == ATOMIC_RMW_SUBTRACT) {
      input = Build_TN_Of_Mtype(promoted);
      Expand_Sub(input, Zero_TN, value, promoted, ops);
    }
    Build_OP(Select_AMO(form.operation, form.width == 4, order), old, input, base, ops);
  }
  if (!form.return_new)
    return observed;
  TN *result = Build_TN_Of_Mtype(promoted);
  CG_Expand_Atomic_New_Value(form.operation, promoted, result, observed, value, ops);
  return form.width < 4 ? Normalize_Value(result, type, ops) : result;
}

} // namespace

// Select RV64 intrinsic operations after shared expansion evaluates their operands.
// Diagnose instructions that the active ISA subset cannot encode.
void Exp_Intrinsic_Op(INTRINSIC id, TN *result, TN *base, TN *second, TYPE_ID type,
                      OPS *ops, const WN *expr)
{
  if (RV64_Expand_Nint(id, result, base, type, ops))
    return;
  if (RV64_Expand_Quiet_Comparison(id, result, base, second, type, ops))
    return;
  if (id == INTRN_RISCV_PACK || id == INTRN_RISCV_PACKH || id == INTRN_RISCV_PACKW) {
    const TOP top = id == INTRN_RISCV_PACK ? TOP_pack :
                    id == INTRN_RISCV_PACKH ? TOP_packh : TOP_packw;
    if (ISA_SUBSET_Member(ISA_SUBSET_Value, top))
      Build_OP(top, result, base, second, ops);
    else
      ErrMsg(EC_Misc_User_Abort, "RV64 packing requires Zbkb");
    return;
  }
  if (id == INTRN_CTZ) {
    const TOP top = MTYPE_byte_size(type) == 8 ? TOP_ctz : TOP_ctzw;
    if (ISA_SUBSET_Member(ISA_SUBSET_Value, top))
      Build_OP(top, result, base, ops);
    else
      ErrMsg(EC_Misc_User_Abort, "RV64 count-trailing-zeros requires Zbb");
    return;
  }
  // RV32 has no doubleword runtime carrier. Accumulate bytes from a
  // stable input using the same integer expansion as the halfword swap.
  if (id == INTRN_BSWAP32 && Is_Target_32bit()) {
    TN *value = base;
    TN *accumulator = Build_TN_Of_Mtype(MTYPE_U4);
    TN *mask = Gen_Literal_TN(255, 4);
    TN *eight = Gen_Literal_TN(8, 4);
    Expand_Binary_And(accumulator, value, mask, MTYPE_U4, ops);
    for (unsigned byte = 1; byte < 4; ++byte) {
      TN *next = Build_TN_Of_Mtype(MTYPE_U4);
      TN *low = Build_TN_Of_Mtype(MTYPE_U4);
      TN *upper = Build_TN_Of_Mtype(MTYPE_U4);
      Expand_Shift(next, value, eight, MTYPE_U4, shift_lright, ops);
      Expand_Binary_And(low, next, mask, MTYPE_U4, ops);
      Expand_Shift(upper, accumulator, eight, MTYPE_U4, shift_left, ops);
      accumulator = byte == 3 ? result : Build_TN_Of_Mtype(MTYPE_U4);
      Expand_Binary_Or(accumulator, upper, low, MTYPE_U4, ops);
      value = next;
    }
    return;
  }
  if (id == INTRN_BSWAP16) {
    TN *low = Build_TN_Of_Mtype(MTYPE_U4);
    TN *high = Build_TN_Of_Mtype(MTYPE_U4);
    TN *upper = Build_TN_Of_Mtype(MTYPE_U4);
    TN *byte_mask = Gen_Literal_TN(255, 4);
    TN *eight = Gen_Literal_TN(8, 4);
    Expand_Binary_And(low, base, byte_mask, MTYPE_U4, ops);
    Expand_Shift(upper, low, eight, MTYPE_U4, shift_left, ops);
    Expand_Shift(high, base, eight, MTYPE_U4, shift_lright, ops);
    Expand_Binary_And(high, high, byte_mask, MTYPE_U4, ops);
    Expand_Binary_Or(result, upper, high, MTYPE_U4, ops);
    return;
  }
  if (id == INTRN_ATOM_LOAD_N) {
    const TYPE_ID type = Memory_Type(expr, 0);
    CG_ATOMIC_ORDER order;
    if (!ISA_SUBSET_Member(ISA_SUBSET_Value, TOP_lr_w))
      ErrMsg(EC_Misc_User_Abort, "RV64 atomic accesses require the A extension");
    else if (type == MTYPE_UNKNOWN)
      ErrMsg(EC_Misc_User_Abort, "RV64 atomic load requires an aligned integer object");
    else if (CG_Read_Atomic_Order(expr, 1, order, CG_ATOMIC_ORDER_LOAD))
      Ordered_Load(result, type, base, order, ops);
    return;
  }
  ErrMsg(EC_Misc_User_Abort, "RV64 shared CG does not support this intrinsic operation");
}

// Dispatch target intrinsic calls after shared WHIRL-to-OP evaluation.
// The shared caller owns the operands and consumes the returned TN.
TN *Exp_Intrinsic_Call(INTRINSIC id, TN *base, TN *value, TN *, OPS *ops,
                      LABEL_IDX *, OPS *, const WN *call, TN *const *operands)
{
  // The shared call expander already dispatched the void intrinsic. A
  // pause hint has no operands, return TN, fence ordering or A requirement.
  if (id == INTRN_RISCV_PAUSE) {
    FmtAssert(WN_kid_count(call) == 0, ("RISC-V PAUSE requires no operands"));
    Build_OP(RISCV_Zihintpause ? TOP_pause : TOP_pause_raw, ops);
    return NULL;
  }
  if (id == INTRN_RISCV_CV_ELW) {
    if (WN_kid_count(call) != 1 || base == NULL) {
      ErrMsg(EC_Misc_User_Abort, "event load requires one address operand");
      return NULL;
    }
    return RISCV_Expand_Event_Load(base, ops);
  }
  TN *corev_result = NULL;
  if (RISCV_Expand_CORE_V(id, operands, WN_kid_count(call), corev_result, ops))
    return corev_result;
  if (RV64_Expand_Cache_Intrinsic(id, base, ops))
    return NULL;
  if (!ISA_SUBSET_Member(ISA_SUBSET_Value, TOP_lr_w)) {
    ErrMsg(EC_Misc_User_Abort, "RV64 atomic accesses require the A extension");
    return NULL;
  }
  if (id == INTRN_SYNCHRONIZE) {
    Thread_Fence(CG_ATOMIC_SEQ_CST, ops);
    return NULL;
  }
  CG_ATOMIC_ORDER order;
  if (id == INTRN_ATOM_THREAD_FENCE || id == INTRN_ATOM_SIGNAL_FENCE) {
    if (CG_Read_Atomic_Order(call, 0, order)) {
      if (id == INTRN_ATOM_THREAD_FENCE)
        Thread_Fence(order, ops);
      else if (order != CG_ATOMIC_RELAXED)
        Build_OP(TOP_fwd_bar, ops);
    }
    return NULL;
  }

  const TYPE_ID type = WN_kid_count(call) ? Memory_Type(call, 0) : MTYPE_UNKNOWN;
  if (type == MTYPE_UNKNOWN) {
    ErrMsg(EC_Misc_User_Abort, "RV64 atomic access requires an aligned integer object");
    return NULL;
  }

  const INT count = WN_kid_count(call);
  const INT ordered_width = ATOMIC_Ordered_CAS_Width(id, count);
  bool boolean = false;
  const INT legacy_width = ATOMIC_Legacy_CAS_Width(id, count, boolean);
  const INT storage_width = MTYPE_byte_size(type);
  if (ordered_width == storage_width || legacy_width == storage_width)
    return Compare_Exchange(call, operands, type, ordered_width != 0, boolean, ops);

  ATOMIC_RMW_FORM form;
  if ((count == 2 || count == 3) && ATOMIC_Decode_RMW(id, form) &&
      form.width == storage_width) {
    order = form.operation == ATOMIC_RMW_EXCHANGE ? CG_ATOMIC_ACQUIRE : CG_ATOMIC_SEQ_CST;
    if (count == 3 && !CG_Read_Atomic_Order(call, 2, order))
      return NULL;
    return Read_Modify_Write(form, type, base, value, order, ops);
  }
  if (count == 4 && ATOMIC_Address_Exchange_Width(id) == storage_width) {
    if (CG_Read_Atomic_Order(call, 3, order)) {
      const ATOMIC_RMW_FORM exchange = {ATOMIC_RMW_EXCHANGE, storage_width, false};
      TN *input = Build_TN_Of_Mtype(Mtype_comparison(type));
      Load(input, type, value, ops, false);
      TN *old = Read_Modify_Write(exchange, type, base, input, order, ops);
      Store(type, old, operands[2], ops, false);
    }
    return NULL;
  }

  switch (id) {
    case INTRN_ATOM_LOAD_N:
    case INTRN_ATOM_LOAD: {
      const bool by_address = id == INTRN_ATOM_LOAD;
      if (!CG_Read_Atomic_Order(call, by_address ? 2 : 1, order, CG_ATOMIC_ORDER_LOAD))
        return NULL;
      TN *result = Build_TN_Of_Mtype(Mtype_comparison(type));
      Ordered_Load(result, type, base, order, ops);
      if (!by_address)
        return result;
      Store(type, result, value, ops, false);
      return NULL;
    }
    case INTRN_ATOM_STORE_1:
    case INTRN_ATOM_STORE_2:
    case INTRN_ATOM_STORE_4:
    case INTRN_ATOM_STORE_8:
      if (CG_Read_Atomic_Order(call, 2, order, CG_ATOMIC_ORDER_STORE)) {
        TN *input = Build_TN_Of_Mtype(Mtype_comparison(type));
        Load(input, type, value, ops, false);
        Ordered_Store(type, input, base, order, ops);
      }
      return NULL;
    case INTRN_ATOM_STORE_N_1:
    case INTRN_ATOM_STORE_N_2:
    case INTRN_ATOM_STORE_N_4:
    case INTRN_ATOM_STORE_N_8:
      if (CG_Read_Atomic_Order(call, 2, order, CG_ATOMIC_ORDER_STORE))
        Ordered_Store(type, value, base, order, ops);
      return NULL;
    default:
      ErrMsg(EC_Misc_User_Abort, "RV64 shared CG does not support this intrinsic call");
      return NULL;
  }
}

// The exact byte count is used by shared branch layout. The masked update
// emits a three-OP merge after zero, one, or two update instructions.
INT RV64_Reservation_Instruction_Count(const OP *op)
{
  switch (OP_code(op)) {
    case TOP_cmpxchg_masked_w: return 9;
    case TOP_atomic_masked_rmw_w: {
      const INT operation = TN_value(OP_opnd(op, 4));
      return operation == ATOMIC_RMW_EXCHANGE ? 6 :
             operation == ATOMIC_RMW_NAND ? 8 : 7;
    }
    default: return 5;
  }
}

// Expand only after allocation. Every retry stays inside the pseudo and
// uses its allocated scratch. The mismatch branch skips SC for CAS.
void RV64_Expand_Reservation(const OP *op, OPS *ops, INT pc)
{
  const TOP top = OP_code(op);
  const bool cas = top == TOP_cmpxchg_rmw_w || top == TOP_cmpxchg_rmw_d ||
                   top == TOP_cmpxchg_masked_w;
  const bool masked = top == TOP_atomic_masked_rmw_w || top == TOP_cmpxchg_masked_w;
  const bool word = top != TOP_cmpxchg_rmw_d && top != TOP_atomic_nand_d;
  TN *old = OP_result(op, 0);
  TN *scratch = OP_result(op, 1);
  TN *base = OP_opnd(op, 0);
  TN *desired = OP_opnd(op, cas ? 2 : 1);
  const INT num_inputs = 2 + (cas ? 1 : 0) + (masked ? 1 : 0);
  TN *mask = masked ? OP_opnd(op, num_inputs - 1) : NULL;
  const CG_ATOMIC_ORDER order = static_cast<CG_ATOMIC_ORDER>(TN_value(OP_opnd(op, num_inputs)));

  FmtAssert(TN_register(old) != TN_register(scratch), ("RV64 reservation results overlap"));
  for (INT i = 0; i < num_inputs; ++i) {
    FmtAssert(TN_register(old) != TN_register(OP_opnd(op, i)) &&
              TN_register(scratch) != TN_register(OP_opnd(op, i)),
              ("RV64 reservation result overlaps an input"));
  }

  const LABEL_IDX retry = Gen_Tag();
  Set_Label_Offset(retry, pc);
  Build_OP(Reservation_Load(word, order), old, base, ops);
  Set_OP_Tag(OPS_last(ops), retry);

  LABEL_IDX done = LABEL_IDX_ZERO;
  if (cas) {
    done = Gen_Tag();
    Set_Label_Offset(done, pc + (RV64_Reservation_Instruction_Count(op) - 1) * INST_BYTES);
    if (masked)
      Build_OP(TOP_and, scratch, old, mask, ops);
    Build_OP(TOP_bne, masked ? scratch : old, OP_opnd(op, 1), Gen_Tag_TN(done), ops);
  } else {
    const INT operation = masked ? TN_value(OP_opnd(op, num_inputs + 1)) : ATOMIC_RMW_NAND;
    switch (operation) {
      case ATOMIC_RMW_EXCHANGE: break;
      case ATOMIC_RMW_ADD:
        Build_OP(TOP_addw, scratch, old, desired, ops);
        desired = scratch;
        break;
      case ATOMIC_RMW_SUBTRACT:
        Build_OP(TOP_subw, scratch, old, desired, ops);
        desired = scratch;
        break;
      case ATOMIC_RMW_NAND:
        Build_OP(TOP_and, scratch, old, desired, ops);
        Build_OP(TOP_xori, scratch, scratch, Gen_Literal_TN(-1, 4), ops);
        desired = scratch;
        break;
      default:
        FmtAssert(FALSE, ("invalid RV64 reservation update"));
    }
  }
  if (masked) {
    Build_OP(TOP_xor, scratch, old, desired, ops);
    Build_OP(TOP_and, scratch, scratch, mask, ops);
    Build_OP(TOP_xor, scratch, scratch, old, ops);
    desired = scratch;
  }
  Build_OP(Reservation_Store(word, order), scratch, desired, base, ops);
  Build_OP(TOP_bne, scratch, Zero_TN, Gen_Tag_TN(retry), ops);
  if (cas) {
    Build_OP(TOP_nop, ops);
    Set_OP_Tag(OPS_last(ops), done);
  }
}

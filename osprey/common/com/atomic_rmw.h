// Classify existing WHIRL IDs for native integer read-modify-write expansion.
// See doc/OPEN64-ATOMIC-INTRINSICS-O0-PLAN.md for operands and target ownership.

#ifndef OPEN64_ATOMIC_RMW_H
#define OPEN64_ATOMIC_RMW_H

#include "wintrinsic.h"

enum ATOMIC_RMW_OPERATOR {
  ATOMIC_RMW_EXCHANGE,
  ATOMIC_RMW_ADD,
  ATOMIC_RMW_SUBTRACT,
  ATOMIC_RMW_AND,
  ATOMIC_RMW_OR,
  ATOMIC_RMW_XOR,
  ATOMIC_RMW_NAND
};

struct ATOMIC_RMW_FORM {
  ATOMIC_RMW_OPERATOR operation;
  int width;
  bool return_new;
};

// Fill the operation, width and result contract for an integer ID.
// The caller validates the operand count, address, value, and memory order.
inline bool ATOMIC_Decode_RMW(INTRINSIC intrinsic, ATOMIC_RMW_FORM &form)
{
#define ATOMIC_RMW_WIDTHS(id, action, new_result) \
    case id##_I1: form.operation = action; form.width = 1; form.return_new = new_result; return true; \
    case id##_I2: form.operation = action; form.width = 2; form.return_new = new_result; return true; \
    case id##_I4: form.operation = action; form.width = 4; form.return_new = new_result; return true; \
    case id##_I8: form.operation = action; form.width = 8; form.return_new = new_result; return true

  switch (intrinsic) {
    ATOMIC_RMW_WIDTHS(INTRN_LOCK_TEST_AND_SET, ATOMIC_RMW_EXCHANGE, false);
    ATOMIC_RMW_WIDTHS(INTRN_FETCH_AND_ADD, ATOMIC_RMW_ADD, false);
    ATOMIC_RMW_WIDTHS(INTRN_ADD_AND_FETCH, ATOMIC_RMW_ADD, true);
    ATOMIC_RMW_WIDTHS(INTRN_FETCH_AND_SUB, ATOMIC_RMW_SUBTRACT, false);
    ATOMIC_RMW_WIDTHS(INTRN_SUB_AND_FETCH, ATOMIC_RMW_SUBTRACT, true);
    ATOMIC_RMW_WIDTHS(INTRN_FETCH_AND_AND, ATOMIC_RMW_AND, false);
    ATOMIC_RMW_WIDTHS(INTRN_AND_AND_FETCH, ATOMIC_RMW_AND, true);
    ATOMIC_RMW_WIDTHS(INTRN_FETCH_AND_OR, ATOMIC_RMW_OR, false);
    ATOMIC_RMW_WIDTHS(INTRN_OR_AND_FETCH, ATOMIC_RMW_OR, true);
    ATOMIC_RMW_WIDTHS(INTRN_FETCH_AND_XOR, ATOMIC_RMW_XOR, false);
    ATOMIC_RMW_WIDTHS(INTRN_XOR_AND_FETCH, ATOMIC_RMW_XOR, true);
    ATOMIC_RMW_WIDTHS(INTRN_FETCH_AND_NAND, ATOMIC_RMW_NAND, false);
    ATOMIC_RMW_WIDTHS(INTRN_NAND_AND_FETCH, ATOMIC_RMW_NAND, true);
    default: return false;
  }
#undef ATOMIC_RMW_WIDTHS
}
// Return the byte width only for existing five-operand ordered CAS forms.
inline int ATOMIC_Ordered_CAS_Width(INTRINSIC intrinsic, int count)
{
  if (count != 5)
    return 0;
  switch (intrinsic) {
    case INTRN_COMPARE_AND_SWAP_I1: return 1;
    case INTRN_COMPARE_AND_SWAP_I2: return 2;
    case INTRN_COMPARE_AND_SWAP_I4: return 4;
    case INTRN_COMPARE_AND_SWAP_I8: return 8;
    default: return 0;
  }
}

// Recognize the three-operand legacy value or Boolean CAS. The modern
// ordered CAS has five operands and writes back through expected in WHIRL.
inline int ATOMIC_Legacy_CAS_Width(INTRINSIC intrinsic, int count, bool &boolean)
{
  if (count != 3)
    return 0;
  switch (intrinsic) {
    case INTRN_COMPARE_AND_SWAP_I1: boolean = false; return 1;
    case INTRN_COMPARE_AND_SWAP_I2: boolean = false; return 2;
    case INTRN_COMPARE_AND_SWAP_I4: boolean = false; return 4;
    case INTRN_COMPARE_AND_SWAP_I8: boolean = false; return 8;
    case INTRN_BOOL_COMPARE_AND_SWAP_I1: boolean = true; return 1;
    case INTRN_BOOL_COMPARE_AND_SWAP_I2: boolean = true; return 2;
    case INTRN_BOOL_COMPARE_AND_SWAP_I4: boolean = true; return 4;
    case INTRN_BOOL_COMPARE_AND_SWAP_I8: boolean = true; return 8;
    default: return 0;
  }
}

// Return the width encoded in an existing GNU exchange-to-address intrinsic.
inline int ATOMIC_Address_Exchange_Width(INTRINSIC intrinsic)
{
  switch (intrinsic) {
    case INTRN_ATOM_XCHG_1: return 1;
    case INTRN_ATOM_XCHG_2: return 2;
    case INTRN_ATOM_XCHG_4: return 4;
    case INTRN_ATOM_XCHG_8: return 8;
    default: return 0;
  }
}

#endif

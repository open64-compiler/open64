// Shared code-generation contracts for typed atomic operations. The target
// selects its instructions and fences for the decoded source orders.
// See doc/OPEN64-ATOMIC-INTRINSICS-O0-PLAN.md.

#ifndef OPEN64_CG_ATOMIC_H
#define OPEN64_CG_ATOMIC_H

#include "atomic_rmw.h"
#include "cgexp.h"

// Values match the existing mapped-WHIRL order operands.
enum CG_ATOMIC_ORDER {
  CG_ATOMIC_RELAXED, CG_ATOMIC_CONSUME, CG_ATOMIC_ACQUIRE,
  CG_ATOMIC_RELEASE, CG_ATOMIC_ACQ_REL, CG_ATOMIC_SEQ_CST
};

enum CG_ATOMIC_ORDER_USE {
  CG_ATOMIC_ORDER_GENERAL, CG_ATOMIC_ORDER_LOAD, CG_ATOMIC_ORDER_STORE,
  CG_ATOMIC_ORDER_FAILURE
};

// Decode a constant order operand of typed atomic WHIRL. Return false and
// diagnose an unsupported or invalid order before any atomic OP is emitted.
extern bool CG_Read_Atomic_Order(const WN *node, INT index, CG_ATOMIC_ORDER &order,
                                 CG_ATOMIC_ORDER_USE use = CG_ATOMIC_ORDER_GENERAL);

// Test ordering requirements for targets that implement consume as acquire.
inline bool CG_Atomic_Has_Acquire(CG_ATOMIC_ORDER order)
{
  return order == CG_ATOMIC_CONSUME || order == CG_ATOMIC_ACQUIRE ||
         order == CG_ATOMIC_ACQ_REL || order == CG_ATOMIC_SEQ_CST;
}

// Test whether the source order requires release semantics.
inline bool CG_Atomic_Has_Release(CG_ATOMIC_ORDER order)
{
  return order == CG_ATOMIC_RELEASE || order == CG_ATOMIC_ACQ_REL ||
         order == CG_ATOMIC_SEQ_CST;
}

// Combine success and failure for targets that use a single ordering on CAS.
extern CG_ATOMIC_ORDER CG_Atomic_CAS_Order(CG_ATOMIC_ORDER success, CG_ATOMIC_ORDER failure);

// Compute an update's new value from its observed old value and operand.
// The target supplies the register type and normalizes narrow results.
extern void CG_Expand_Atomic_New_Value(ATOMIC_RMW_OPERATOR operation, TYPE_ID type,
                                       TN *result, TN *old, TN *operand, OPS *ops);

#endif

// Share RV64 scalar operand normalization across expansion entry points.
// See doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.
#ifndef OPEN64_RISCV_EXPAND_INCLUDED
#define OPEN64_RISCV_EXPAND_INCLUDED

// The ISA print template supplies the relocation syntax. The emitter hook
// supplies the shared assembler name for the symbol operand.
enum { TN_RELOC_RV64_NAMED_SYMBOL = 0x60 };

// Return an existing GPR TN or append its literal materialization to ops.
extern TN *RV64_Integral_Operand(TN *operand, TYPE_ID type, OPS *ops);

// Return the FP input TN, appending a bit transfer for an integer ABI input.
extern TN *RV64_Floating_Operand(TN *input, TYPE_ID type, OPS *ops);

// Append the result bit transfer only when a temporary FP TN was needed.
extern void RV64_Finish_Floating_Result(TN *result, TN *value, TYPE_ID type, OPS *ops);

// Return the signed 12-bit residue of an XLEN immediate.
inline INT64 RV64_Immediate_Low(INT64 value)
{
  const INT64 low = static_cast<UINT64>(value) & 0xfff;
  return low >= 2048 ? low - 4096 : low;
}

// Define an already allocated GPR with an immediate without creating
// more register TNs. The caller must own the register across the sequence.
extern void RV64_Expand_Allocated_Immediate(TN *result, INT64 value, OPS *ops);

// Replace allocated symbolic frame-address OPs in the current region
// before the emitter assigns branch and label addresses.
extern void RV64_Legalize_Frame_Addresses();

// Expand a cache intrinsic from its shared, already-evaluated address.
// Return false for another intrinsic. A recognized operation checks the ISA.
extern BOOL RV64_Expand_Cache_Intrinsic(INTRINSIC id, TN *address, OPS *ops);

// Append one volatile XCVelw load using a non-null evaluated address.
// Return the result TN, or null after an ISA diagnostic with no emitted OP.
extern TN *RISCV_Expand_Event_Load(TN *address, OPS *ops);

// Tell the RISC-V immediate hook which CORE-V call operands need literals.
extern BOOL RISCV_CORE_V_Has_Immediate_Operand(WN *parent, WN *expression);

// Expand a scalar CORE-V intrinsic from the shared call's evaluated
// operands. Leave result untouched for an intrinsic owned by another hook.
extern BOOL RISCV_Expand_CORE_V(INTRINSIC id, TN *const *args, INT count,
                                TN *&result, OPS *ops);

// Expand a quiet comparison intrinsic with already-evaluated FP operands.
// Return false for another intrinsic or an unsupported precision.
// Select native RMM for the admitted signed int-result NINT expressions.
extern BOOL RV64_Expand_Nint(INTRINSIC id, TN *result, TN *input,
                             TYPE_ID real, OPS *ops);
extern BOOL RV64_Expand_Quiet_Comparison(INTRINSIC id, TN *result, TN *left,
                                         TN *right, TYPE_ID real, OPS *ops);

// Count the real instructions in a late atomic pseudo.
extern INT RV64_Reservation_Instruction_Count(const OP *op);

// Expand a fully allocated, indivisible reservation at emission.
extern void RV64_Expand_Reservation(const OP *op, OPS *ops, INT pc);

#endif

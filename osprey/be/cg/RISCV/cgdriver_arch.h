// Expose the RV64 capability queries used by the shared CG phase driver.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#ifndef RISCV64_CGDRIVER_ARCH_INCLUDED
#define RISCV64_CGDRIVER_ARCH_INCLUDED

// The baseline ISA has no software-prefetch instruction.
inline BOOL Target_Has_Prefetch() { return FALSE; }
inline BOOL Enable_Prefetch_For_Target() { return FALSE; }
inline BOOL Enable_Prefetch_Ahead_For_Target() { return FALSE; }

// The M extension provides integer division in the integer register file.
inline BOOL Enable_Idiv_In_FPU_For_Target() { return FALSE; }
inline BOOL Enable_Spec_Idiv_For_Target() { return FALSE; }

// The baseline assembly target has neither LOH hints nor branch delay slots.
inline BOOL Enable_LOH_For_Target() { return FALSE; }
inline BOOL Enable_Fill_Delay_Slots_For_Target() { return FALSE; }

#endif

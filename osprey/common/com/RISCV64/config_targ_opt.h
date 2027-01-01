// Expose the RV64 target options consumed by shared configuration.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#ifndef config_TARG_INCLUDED
#define config_TARG_INCLUDED

extern char *ABI_Name;
extern char *ISA_Name;
// The assembler may use the named hint only for an enabled extension.
extern BOOL RISCV_Zihintpause;
extern char *Processor_Name;
// The parser writes INT32. Profile selection publishes the effective INT16 count.
extern INT32 Requested_FPRs;
extern INT16 Target_FPRs;
extern BOOL Pure_ABI;
extern BOOL Force_Memory_Dismiss;
extern BOOL Force_Page_Zero;
extern BOOL Force_SMM;
extern BOOL Force_FP_Precise_Mode;
extern BOOL Flush_To_Zero;
extern BOOL Madd_Allowed;
extern BOOL Force_Jalr;
extern BOOL SYNC_Allowed;

#endif

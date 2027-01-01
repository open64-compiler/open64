// Expose RISC-V target and ABI configuration to the compiler phases.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#ifndef config_targ_INCLUDED
#define config_targ_INCLUDED

#include "mtypes.h"

// Two unused PU flag bits carry the interrupt calling convention across
// the existing mapped PU table. Zero preserves the ordinary return ABI.
#define RISCV_INTERRUPT_MACHINE     0x0040000000000000ULL
#define RISCV_INTERRUPT_SUPERVISOR  0x0080000000000000ULL
#define RISCV_INTERRUPT_USER        (RISCV_INTERRUPT_MACHINE | RISCV_INTERRUPT_SUPERVISOR)
#define RISCV_INTERRUPT_MASK        RISCV_INTERRUPT_USER

#ifdef __cplusplus
extern "C" {
#endif

typedef enum { ABI_UNDEF, ABI_lp64, ABI_lp64d, ABI_ilp32, ABI_ilp32d,
               ABI_ilp32e, ABI_lp64e, ABI_ilp32f, ABI_lp64f } TARGET_ABI;
typedef enum {
  TARGET_ISA_UNDEF, TARGET_ISA_rv64im, TARGET_ISA_rv64ima, TARGET_ISA_rv64gc, TARGET_ISA_rv64gcv,
  TARGET_ISA_rv64imafdc, TARGET_ISA_rv64gzk,
  TARGET_ISA_rv64gc_zicbom, TARGET_ISA_rv64gc_zicbop, TARGET_ISA_rv64gc_zicboz,
  TARGET_ISA_rv64gc_zbb, TARGET_ISA_rv32i, TARGET_ISA_rv32i_xcvalu,
  TARGET_ISA_rv32i_xcvmac, TARGET_ISA_rv32i_xcvelw,
  TARGET_ISA_rv64imac, TARGET_ISA_rv64gc_zbkb, TARGET_ISA_rv64gc_ztso,
  TARGET_ISA_rv32imac, TARGET_ISA_rv32gc, TARGET_ISA_rv32gc_zicbom,
  TARGET_ISA_rv32gc_zicbop, TARGET_ISA_rv32gc_zicboz, TARGET_ISA_rv32gc_zbkb,
  TARGET_ISA_rv32gc_zknd, TARGET_ISA_rv32gc_zkne, TARGET_ISA_rv32gc_zksed,
  TARGET_ISA_rv64gc_zknd, TARGET_ISA_rv64gc_zkne, TARGET_ISA_rv64gc_zksed,
  TARGET_ISA_rv64i, TARGET_ISA_rv64ia,
  TARGET_ISA_rv32e, TARGET_ISA_rv32em, TARGET_ISA_rv64em, TARGET_ISA_rv32if, TARGET_ISA_rv32imaf, TARGET_ISA_rv64imf
} TARGET_ISA;
typedef enum { TARGET_UNDEF, TARGET_generic } TARGET_PROCESSOR;

extern TARGET_ABI Target_ABI;
extern TARGET_ISA Target_ISA;
extern TARGET_PROCESSOR Target;

// Check the instruction set independently of the selected ABI.
#ifdef __cplusplus
static inline BOOL RISCV_Is_RV32_ISA(INT isa)
{
  return isa == TARGET_ISA_rv32e || isa == TARGET_ISA_rv32em ||
         isa == TARGET_ISA_rv32if || isa == TARGET_ISA_rv32imaf ||
         isa == TARGET_ISA_rv32i || isa == TARGET_ISA_rv32i_xcvalu ||
         isa == TARGET_ISA_rv32i_xcvmac || isa == TARGET_ISA_rv32i_xcvelw ||
         (isa >= TARGET_ISA_rv32imac && isa <= TARGET_ISA_rv32gc_zksed);
}

// F/D register availability follows the selected ISA, independently of the ABI.
static inline BOOL RV64_Has_FD(INT isa)
{
  return isa == TARGET_ISA_rv64imafdc || isa == TARGET_ISA_rv64gc ||
         isa == TARGET_ISA_rv64gcv || isa == TARGET_ISA_rv64gzk ||
         isa == TARGET_ISA_rv64gc_zicbom || isa == TARGET_ISA_rv64gc_zicbop ||
         isa == TARGET_ISA_rv64gc_zicboz || isa == TARGET_ISA_rv64gc_zbb ||
         isa == TARGET_ISA_rv64gc_zbkb || isa == TARGET_ISA_rv64gc_ztso ||
         (isa >= TARGET_ISA_rv32gc && isa <= TARGET_ISA_rv32gc_zksed) ||
         (isa >= TARGET_ISA_rv64gc_zknd && isa <= TARGET_ISA_rv64gc_zksed);
}

// Single precision is independent of D. Keep the legacy F/D predicate
// strict for users that require double-width spill or argument carriers.
static inline BOOL RISCV_Has_Single(INT isa)
{
  return isa == TARGET_ISA_rv32if || isa == TARGET_ISA_rv32imaf ||
         isa == TARGET_ISA_rv64imf;
}

#endif

// Floating argument registers are selected by the ABI on either XLEN.
#define RISCV_Single_ABI() (Target_ABI == ABI_lp64f || Target_ABI == ABI_ilp32f)
#define RISCV_Embedded_ABI() (Target_ABI == ABI_lp64e || Target_ABI == ABI_ilp32e)
#define RISCV_Hard_Float_ABI() (RISCV_Single_ABI() || Target_ABI == ABI_lp64d || Target_ABI == ABI_ilp32d)
#define Is_Target_32bit() (Target_ABI == ABI_ilp32 || Target_ABI == ABI_ilp32d || Target_ABI == ABI_ilp32e || Target_ABI == ABI_ilp32f)
#define Is_Target_64bit() (Target_ABI == ABI_lp64 || Target_ABI == ABI_lp64d || Target_ABI == ABI_lp64e || Target_ABI == ABI_lp64f)
#define Is_Target_Anyx86() (FALSE)

// Shared emulation can use the full-width integer intermediate.
#define Slow_CVTDL FALSE
#define IEEE_FP_FORMAT TRUE
#define IBM_FP_FORMAT FALSE
#define ARCH_recip_is_exact FALSE
#define ARCH_has_bit_tests FALSE
#define DEFAULT_KEEP_CVT TRUE
#define FORCE_NOOPS FALSE

#define FPX_I 0x01
#define FPX_U 0x02
#define FPX_O 0x04
#define FPX_Z 0x08
#define FPX_V 0x10
#define FPX_ALL 0x1f
#define EXC_ALL 0x1f

#define MAX_64BITS_OBJECT_SIZE 0x000000ffffffffffULL
#define MAX_32BITS_OBJECT_SIZE 0x000000007fffffffULL
#define MAX_LABEL_SYMVAL 0x03fffff0
#define MAX_FUNC_SYMVAL 0x03fffff0
#define DEFAULT_GSPACE 0

extern CLASS_INDEX Spill_Int_Mtype, Spill_Float_Mtype;
extern CLASS_INDEX Spill_Int32_Mtype, Spill_Float32_Mtype;
extern CLASS_INDEX Max_Int_Mtype, Max_Uint_Mtype;
extern CLASS_INDEX Def_Int_Mtype, Def_Uint_Mtype;
extern BOOL Use_32_Bit_Pointers;
extern INT Pointer_Size;
extern CLASS_INDEX Pointer_Mtype, Pointer_Mtype2;
extern TYPE_ID Pointer_type, Pointer_type2;
extern TYPE_ID Boolean_type, Boolean_type2, Integer_type;
extern INT Comparison_Result_Size;
extern CLASS_INDEX Comparison_Result_Mtype;
extern BOOL Char_Type_Is_Signed;
extern INT16 FP_Exception_Enable_Max, FP_Exception_Enable_Min;
extern INT16 Symbolic_Debug_Mode, Max_Symbolic_Debug_Mode;
extern INT32 Align_Instructions;
extern BOOL Allow_Word_Aligned_Doubles, Generate_Position_Independent_Code;
extern BOOL Split_64_Bit_Int_Ops, Split_Quad_Ops, Simulate_32_Bit_Interface;
extern BOOL No_Quad_Aligned_Branch, Only_Unsigned_64_Bit_Ops, Has_GP_Groups;
extern BOOL Use_Load_Store_Offset;
extern BOOL Eager_Bottom_Load, Eager_Ptr_Deref, Eager_Null_Ptr_Deref;
extern BOOL ARCH_mask_shift_counts, ARCH_generate_nor;

#define SDM_NONE 0
#define SDM_LINE 0x01
#define SDM_SYMBOL 0x02
#define SDM_SEQLINE 0x04
#define SDM_GEN_FP 0x08
#define SDM_USE_FP 0x10
#define Want_Line_Debugging (Symbolic_Debug_Mode & SDM_LINE)
#define Want_Sequential_Line_Debugging (Symbolic_Debug_Mode & SDM_SEQLINE)
#define Want_Symbol_Debugging (Symbolic_Debug_Mode & SDM_SYMBOL)
#define Want_Any_Debugging (Symbolic_Debug_Mode & (SDM_LINE | SDM_SEQLINE | SDM_SYMBOL))
#define Gen_Frame_Ptr (Symbolic_Debug_Mode & SDM_GEN_FP)
#define Use_Frame_Ptr_For_Sdb (Symbolic_Debug_Mode & SDM_USE_FP)
#define Set_Gen_Frame_Ptr (Max_Symbolic_Debug_Mode |= SDM_GEN_FP, Symbolic_Debug_Mode |= SDM_GEN_FP)
#define Set_Use_Frame_Ptr_For_Sdb (Max_Symbolic_Debug_Mode |= SDM_USE_FP, Symbolic_Debug_Mode |= SDM_USE_FP)

extern const char *Abi_Name(TARGET_ABI abi);
extern const char *Isa_Name(TARGET_ISA isa);
extern const char *Targ_Name(TARGET_PROCESSOR processor);
extern void Preconfigure_Target(void);
extern void Configure_Target(void);
extern void IPA_Configure_Target(void);
extern void Configure_Source_Target(char *filename);
extern BOOL Set_Target_ABI(BOOL is_64bit, INT isa);

#ifdef __cplusplus
}
#endif
#endif

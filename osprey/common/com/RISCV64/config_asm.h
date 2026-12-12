// Define the RV64 assembly conventions consumed by shared compiler code.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#ifndef RISCV64_CONFIG_ASM_INCLUDED
#define RISCV64_CONFIG_ASM_INCLUDED

// Shared symbol-table and backend code use the same prefix to identify
// compiler-created temporaries in a WHIRL image.
#define Label_Name_Separator "_"
#define Temp_Symbol_Prefix Label_Name_Separator "temp" Label_Name_Separator

// Shared lowering labels use ELF assembler-local names.
#define LABEL_PREFIX ".L"
#define User_Label_Number_Format ".L_%d_%d_%s"
#define BB_Label_Format ".LBB%d_%s"
#define ASM_CMNT_LINE " #"

#endif

// Define the RISC-V assembly conventions consumed by shared compiler code.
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
#define ASM_CMNT "#"

// Shared CG emits ELF assembly. The integrated object and DWARF producers
// remain disabled. The assembler builds runtime call frames separately.
#define CGEMIT_ASSEMBLY_ONLY 1

// GAS and LLVM MC can build runtime FDEs without the ELF/debug producer.
// The frame hook further limits this capability to RV64.
#define CGEMIT_ASM_CFI 1

// Use shared label-relative placement for variable-width exception data.
#define CGEMIT_SYMBOLIC_EH_TABLE 1

#define Symbol_Name_Suffix ""
#define User_Label_Format ".L_%s_%s"
#define Ret_Block_Label_Format ".RET_%s"
#define AS_STOP_BIT NULL
#define AS_BYTE ".byte"
#define AS_HALF ".2byte"
#define AS_WORD ".4byte"
#define AS_DWORD ".8byte"
#define AS_HALF_UNALIGNED AS_HALF
#define AS_WORD_UNALIGNED AS_WORD
#define AS_DWORD_UNALIGNED AS_DWORD
// Shared symbol and label initializer emitters use the selected pointer width.
#define AS_ADDRESS (Is_Target_32bit() ? AS_WORD : AS_DWORD)
#define AS_ADDRESS_UNALIGNED AS_ADDRESS
#define AS_ALIGN ".p2align"
#define AS_COM ".comm"
#define AS_ORIGIN ".org"
#define AS_SECTION ".section"
#define AS_FILE ".file"
#define AS_SIZE ".size"
#define AS_GLOBAL ".globl"
#define AS_TYPE ".type"
#define AS_TYPE_FUNC "@function"
#define AS_TYPE_OBJECT "@object"
#define AS_WEAK ".weak"
#define AS_HIDDEN ".hidden"
#define AS_INTERNAL ".internal"
#define AS_PROTECTED ".protected"
#define AS_ENT AS_TYPE
#define AS_AENT "# .aproc"
#define AS_DYNSYM NULL
#define AS_FPTR NULL
#define AS_IPLT NULL
#define AS_STRING ".asciz"
#define AS_SPACE ".skip"

// The RISC-V assembler has no equivalents for these legacy directives.
#define ASM_DIR_NOREORDER() ((void)0)
#define ASM_DIR_NOAT() ((void)0)
#define ASM_DIR_NOTRANSFORM() ((void)0)
#define ASM_DIR_TRANSFORM() ((void)0)
#define ASM_DIR_STOINTERNAL(name) ((void)0)
#define ASM_DIR_GPVALUE() ((void)0)
#define ASM_DIR_ALIGN(power, symbol) fprintf(Asm_File, "\t.p2align %d\n", (int)(power))
#define ASM_DIR_SKIP(file, length) fprintf(file, "\t.skip %lld\n", (long long)(length))
#define ASM_DIR_ZERO(file, length) fprintf(file, "\t.zero %lld\n", (long long)(length))

#endif

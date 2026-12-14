// Emit native RV64 assembly for admitted LP64 and LP64D procedures.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

// RV64 assembly-only phase for admitted LP64 and LP64D procedure shapes.
// The shared backend reads mapped WHIRL and lowers calls and returns to ABI locations.
#include <stdio.h>
#include <string.h>
#include <unistd.h>
#include <algorithm>
#include <map>
#include <set>
#include <string>
#include <vector>

#include "defs.h"
#include "atomic_rmw.h"
#include "cgir.h"
#include "cgexp.h"
#include "cg_flags.h"
#include "cgdriver.h"
#include "config.h"
#include "data_layout.h"
#include "dwarf_DST.h"
#include "errors.h"
#include "erglob.h"
#include "file_util.h"
#include "flags.h"
#include "glob.h"
#include "irbdata.h"
#include "hb_sched.h"
#include "lra.h"
#include "op_map.h"
#include "printsrc.h"
#include "srcpos.h"
#include "stab.h"
#include "stblock.h"
#include "targ_const.h"
#include "targ_sim.h"
#include "ti_asm.h"
#include "tn_map.h"
#include "tracing.h"
#include "whirl2ops.h"
#include "targ_abi_properties.h"
#include "targ_isa_lits.h"
#include "targ_isa_subset.h"
#include "targ_proc.h"
#include "wn.h"
#include "wn_util.h"
#include "wutil.h"

#include "fp_opcode.h"

struct ALIAS_MANAGER;
extern void (*CG_Process_Command_Line_p)(INT, char **, INT, char **);
extern void (*CG_Init_p)();
extern void (*CG_Fini_p)();
extern void (*CG_PU_Initialize_p)(WN *);
extern void (*CG_PU_Finalize_p)();
extern WN *(*CG_Generate_Code_p)(WN *, ALIAS_MANAGER *, DST_IDX, BOOL);
extern void (*EH_Generate_Range_List_p)(WN *);

static char *assembly_path;
static FILE *assembly_stream;
static unsigned next_local_label;
static std::vector<ST_IDX> emitted_data_symbols;
static std::map<std::string, unsigned> emitted_source_files;
static BOOL rv64_compressed = FALSE;
static BOOL rv64_link_relax = FALSE;
static BOOL rv64_strict_scalar_alignment = TRUE;

// Reject unsupported inputs or output requests through the compiler diagnostics.
static void Reject_Leaf(const char *reason)
{
  ErrMsg(EC_Misc_User_Abort, reason);
}

// Expose RV64 output, scalar alignment and postallocation scheduler options.
static OPTION_DESC rv64_cg_options[] = {
  { OVK_BOOL, OV_INTERNAL, TRUE, "local_scheduler", "local_sched",
    0, 0, 0, &LOCS_Enable_Scheduling, NULL },
  { OVK_BOOL, OV_INTERNAL, TRUE, "post_local_scheduler", "post_local_sched",
    0, 0, 0, &LOCS_POST_Enable_Scheduling, NULL },
  { OVK_BOOL, OV_VISIBLE, FALSE, "compressed", "compressed",
    0, 0, 0, &rv64_compressed, NULL, "Allow C encoding in LP64D floating procedures" },
  { OVK_BOOL, OV_VISIBLE, FALSE, "link_relax", "link_relax",
    0, 0, 0, &rv64_link_relax, NULL, "Allow linker relaxation of LP64D calls" },
  { OVK_BOOL, OV_VISIBLE, TRUE, "strict_align", "strict_align",
    0, 0, 0, &rv64_strict_scalar_alignment, NULL, "Avoid unaligned scalar memory instructions" },
  { OVK_COUNT }
};

static OPTION_GROUP rv64_cg_groups[] = {
  { "CG", ':', '=', rv64_cg_options },
  { NULL }
};

// Select CG-owned output options after the backend initializes the tuple.
// Accept standard optimization levels and reject unsupported output modes or
// encodings. The assembly path is borrowed from the backend during compilation.
void CG_Process_Command_Line(INT argc, char **argv, INT, char **)
{
  FmtAssert(PROCESSOR_Value == PROCESSOR_generic &&
            ((ABI_PROPERTIES_ABI_Value == ABI_PROPERTIES_ABI_lp64 &&
              (ISA_SUBSET_Value == ISA_SUBSET_rv64im || ISA_SUBSET_Value == ISA_SUBSET_rv64ima ||
               ISA_SUBSET_Value == ISA_SUBSET_rv64gc)) ||
             (ABI_PROPERTIES_ABI_Value == ABI_PROPERTIES_ABI_lp64d &&
              (ISA_SUBSET_Value == ISA_SUBSET_rv64gc || ISA_SUBSET_Value == ISA_SUBSET_rv64gcv))),
            ("RV64 CG received an uninitialized target tuple"));
  BOOL assembly = FALSE;
  for (INT index = 0; index < argc; ++index) {
    char *option = argv[index];
    if (option[0] == '-' && Process_Command_Line_Group(option + 1, rv64_cg_groups)) {
      continue;
    }
    if (strcmp(option, "-S") == 0 || strcmp(option, "-s") == 0) {
      assembly = TRUE;
    } else if (strncmp(option, "-fa,", 4) == 0 || strncmp(option, "-fs,", 4) == 0) {
      assembly_path = option + 4;
      assembly = TRUE;
    } else if (strncmp(option, "-fo,", 4) == 0) {
      Reject_Leaf("RV64 CG does not emit object files");
    }
  }
  if (Debug_Level != 0 && ABI_PROPERTIES_ABI_Value != ABI_PROPERTIES_ABI_lp64d) {
    Reject_Leaf("RV64 CG does not emit debug information");
  }
  if (!assembly) {
    Reject_Leaf("RV64 CG requires assembly output (-S)");
  }
  if (Opt_Level > 3) {
    Reject_Leaf("RV64 CG supports optimization levels -O0 through -O3");
  }
  if ((rv64_compressed || rv64_link_relax) && ABI_PROPERTIES_ABI_Value != ABI_PROPERTIES_ABI_lp64d) {
    Reject_Leaf("RV64 CG compressed instructions and linker relaxation require LP64D");
  }
  if (rv64_compressed && Target_ISA == TARGET_ISA_rv64gzk) {
    Reject_Leaf("RV64 CG compressed instructions require an ISA with the C extension");
  }
}

// Check that a symbol can be written verbatim as an assembler identifier.
static bool Plain_Assembler_Name(const char *name)
{
  return name[0] != '\0' && strcmp(name, ".") != 0 && !(name[0] >= '0' && name[0] <= '9') &&
         name[strspn(name, "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz_0123456789.")] == '\0';
}

// Recognize standalone global data. Allow TLS only for the caller's
// explicit TLS relocation path. Named sections require separate validation.
static bool Plain_Global_Data(const ST *symbol, bool allow_tls = false, bool allow_named = false)
{
  return ST_class(symbol) == CLASS_VAR && ST_level(symbol) == GLOBAL_SYMTAB &&
         ST_base_idx(symbol) == ST_st_idx(symbol) && ST_ofst(symbol) == 0 &&
         !ST_is_weak_symbol(symbol) && (allow_tls || !ST_is_thread_local(symbol)) &&
         !ST_is_thread_private(symbol) && (allow_named || !ST_has_named_section(symbol)) &&
         Plain_Assembler_Name(ST_name(symbol));
}

// Identify variables that own allocated storage in the current image.
struct RV64_Allocated_Data {
  BOOL operator()(UINT32, const ST *symbol) const
  {
    if (ST_class(symbol) != CLASS_VAR) {
      return FALSE;
    }
    switch (ST_sclass(symbol)) {
      case SCLASS_PSTATIC:
      case SCLASS_FSTATIC:
      case SCLASS_COMMON:
      case SCLASS_UGLOBAL:
      case SCLASS_DGLOBAL:
      case SCLASS_CPLINIT:
      case SCLASS_EH_REGION:
      case SCLASS_EH_REGION_SUPP:
      case SCLASS_DISTR_ARRAY:
      case SCLASS_THREAD_PRIVATE_FUNCS:
        return TRUE;
      default:
        return FALSE;
    }
  }
};

// Read one supported nonrelocatable INITV. A complex TCON contributes two
// lanes in real/imaginary order.
static bool Read_Global_Value(const INITV &initializer, TYPE_ID mtype, UINT64 *values)
{
  const INITVKIND kind = INITV_kind(initializer);
  if ((kind != INITVKIND_ZERO && kind != INITVKIND_ONE && kind != INITVKIND_VAL) ||
      INITV_repeat2(initializer) != 1) {
    return false;
  }
  const bool complex = mtype == MTYPE_C4 || mtype == MTYPE_C8;
  if (kind == INITVKIND_VAL) {
    const TCON &constant = INITV_tc_val(initializer);
    if (TCON_ty(constant) != mtype) {
      return false;
    }
    if (complex) {
      const TCON real = Extract_Complex_Real(constant);
      const TCON imag = Extract_Complex_Imag(constant);
      values[0] = mtype == MTYPE_C4 ? TCON_uval(real) : TCON_k0(real);
      values[1] = mtype == MTYPE_C4 ? TCON_uval(imag) : TCON_k0(imag);
    } else {
      values[0] = static_cast<UINT64>(Targ_To_Host(constant));
    }
  } else {
    if (initializer.Mtype() != mtype) {
      return false;
    }
    if (kind == INITVKIND_ONE) {
      if (complex) {
        const TCON one = Host_To_Targ_Float(Mtype_complex_to_real(mtype), 1.0);
        values[0] = mtype == MTYPE_C4 ? TCON_uval(one) : TCON_k0(one);
      } else {
        values[0] = 1;
      }
    }
  }
  return true;
}

// Recognize the exact aggregate storage supported by the data emitter. Field
// names are irrelevant. The same layout can represent an ordinary C struct.
static bool Is_Global_Halfword_Pair(TY_IDX type)
{
  if (TY_kind(type) != KIND_STRUCT || TY_is_union(type) || TY_size(type) != 4) {
    return false;
  }
  const FLD_HANDLE first = TY_fld(type);
  if (first.Is_Null() || FLD_last_field(first) ||
      FLD_ofst(first) != 0 || TY_mtype(FLD_type(first)) != MTYPE_U2 || FLD_is_bit_field(first)) {
    return false;
  }
  const FLD_HANDLE second = FLD_next(first);
  return !second.Is_Null() && FLD_last_field(second) &&
         FLD_ofst(second) == 2 && TY_mtype(FLD_type(second)) == MTYPE_U2 &&
         !FLD_is_bit_field(second);
}

// Read a scalar or an exact pair of U2 fields from its existing initializer
// image. Reject initializer chains beyond the pair and relocation entries.
static bool Read_Global_Initializer(const ST *symbol, TYPE_ID mtype, bool halfword_pair,
                                    UINT64 (&values)[2])
{
  const INITO_IDX object = Find_INITO_For_Symbol(symbol);
  if (object == 0 || INITO_val(object) == 0) {
    return false;
  }
  const INITV &initializer = Initv_Table[INITO_val(object)];
  if (INITV_next(initializer) != 0) {
    return false;
  }
  if (!halfword_pair) {
    return Read_Global_Value(initializer, mtype, values);
  }
  if (INITV_kind(initializer) != INITVKIND_BLOCK || INITV_repeat1(initializer) != 1 ||
      INITV_blk(initializer) == 0) {
    return false;
  }
  const INITV &first = Initv_Table[INITV_blk(initializer)];
  if (INITV_next(first) == 0) {
    return false;
  }
  const INITV &second = Initv_Table[INITV_next(first)];
  return INITV_next(second) == 0 && Read_Global_Value(first, MTYPE_U2, &values[0]) &&
         Read_Global_Value(second, MTYPE_U2, &values[1]);
}

// The frontend records C++ initialization through a local .ctors slot.
// Recognize a default-priority slot and emit the corresponding RV64 ELF
// init-array entry. Leave user-named sections and explicit priorities to
// their own layout policies.
static const ST *Default_Constructor_Target(const ST *symbol, const char *section)
{
  const TY_IDX type = ST_type(symbol);
  const INITO_IDX object = Find_INITO_For_Symbol(symbol);
  const INITV_IDX init = object != 0 ? INITO_val(object) : 0;
  if (!ST_is_export_local(symbol) || ST_sclass(symbol) != SCLASS_FSTATIC ||
      TY_kind(type) != KIND_POINTER || TY_kind(TY_pointed(type)) != KIND_FUNCTION ||
      TY_size(type) != Pointer_Size || TY_align(type) < Pointer_Size || init == 0 ||
      INITV_kind(init) != INITVKIND_SYMOFF || INITV_next(init) != 0 ||
      Get_INITO_Size(object) != Pointer_Size || INITV_ofst(Initv_Table[init]) != 0 ||
      strcmp(section, ".ctors") != 0) {
    return NULL;
  }
  const ST *function = &St_Table[INITV_st(Initv_Table[init])];
  return ST_class(function) == CLASS_FUNC && ST_is_glb_init_func(function) &&
         strncmp(ST_name(function), "_GLOBAL__sub_I_", sizeof("_GLOBAL__sub_I_") - 1) == 0 &&
         Plain_Assembler_Name(ST_name(function)) ? function : NULL;
}


// Emit one static object from the mapped storage class and layout. Zero-fill
// follows the full object size, and the existing scalar initializer path
// retains its type and lane checks for initialized data.
static bool Emit_Global_Object(const ST *symbol)
{
  const TY_IDX type = ST_type(symbol);
  const UINT64 width = TY_size(type);
  // Shared layout reads the symbol through its historical mutable API.
  const INT adjusted = Adjusted_Alignment(const_cast<ST *>(symbol));
  const UINT align = adjusted > 0 ? std::max(TY_align(type), UINT(adjusted)) : TY_align(type);
  const bool local = ST_is_export_local(symbol);
  if (!Plain_Global_Data(symbol, false, true) || width == 0 || align == 0 ||
      (!local && ST_export(symbol) != EXPORT_PREEMPTIBLE)) {
    return false;
  }
  const ST_SCLASS storage = ST_sclass(symbol);
  const bool initialized = ST_is_initialized(symbol);
  // Mapped clang2whirl constructor records carry the section ST_ATTR
  // even when the summary flag on the storage symbol was never set.
  const ST_ATTR_IDX section_attr =
      For_all_until(St_Attr_Table, GLOBAL_SYMTAB, find_st_attr_secname(symbol));
  const bool named_section = section_attr != 0 || ST_has_named_section(symbol);
  const char *name = ST_name(symbol);
  if (storage == SCLASS_COMMON) {
    if (local || initialized || named_section) {
      return false;
    }
    fprintf(assembly_stream, ".comm %s,%llu,%u\n", name,
            static_cast<unsigned long long>(width), align);
    return true;
  }
  if (storage != SCLASS_UGLOBAL && storage != SCLASS_DGLOBAL &&
      storage != SCLASS_FSTATIC && storage != SCLASS_PSTATIC) {
    return false;
  }
  if (storage == SCLASS_DGLOBAL && !initialized) {
    return false;
  }

  const bool read_only = ST_is_const_var(symbol) || TY_is_const(type);
  const char *section = read_only ? ".rodata" : (initialized ? ".data" : ".bss");
  const ST *constructor = NULL;
  UINT64 values[2] = {};
  const char *directive = NULL;
  UINT lanes = 0;
  UINT lane_width = 0;
  if (named_section) {
    const char *name = section_attr != 0 ? Index_To_Str(
        ST_ATTR_section_name(St_Attr_Table(GLOBAL_SYMTAB, section_attr))) : "";
    constructor = Default_Constructor_Target(symbol, name);
    if (!constructor) {
      return false;
    }
    section = ".init_array,\"aw\",@init_array";
  } else if (initialized) {
    const bool halfword_pair = Is_Global_Halfword_Pair(type);
    const TYPE_ID mtype = halfword_pair ? MTYPE_U2 : TY_mtype(type);
    lanes = halfword_pair || mtype == MTYPE_C4 || mtype == MTYPE_C8 ? 2 : 1;
    lane_width = MTYPE_byte_size(mtype) / (halfword_pair ? 1 : lanes);
    switch (mtype) {
    case MTYPE_I1: case MTYPE_U1: directive = ".byte"; break;
    case MTYPE_I2: case MTYPE_U2: directive = ".2byte"; break;
    case MTYPE_I4: case MTYPE_U4: case MTYPE_C4: directive = ".4byte"; break;
    case MTYPE_I8: case MTYPE_U8: case MTYPE_C8: directive = ".dword"; break;
    default: return false;
    }
    if ((!halfword_pair && TY_kind(type) != KIND_SCALAR) ||
        width != lanes * lane_width || align < lane_width ||
        !Read_Global_Initializer(symbol, mtype, halfword_pair, values)) {
      return false;
    }
  }

  fprintf(assembly_stream, ".pushsection %s\n.balign %u\n", section, align);
  if (!local) {
    fprintf(assembly_stream, ".globl %s\n", name);
  }
  fprintf(assembly_stream, ".type %s,@object\n%s:\n", name, name);
  if (constructor) {
    fprintf(assembly_stream, " .dword %s\n", ST_name(constructor));
  } else if (!initialized) {
    fprintf(assembly_stream, " .zero %llu\n", static_cast<unsigned long long>(width));
  } else {
    // Targ_To_Host can sign-extend a narrow initializer.
    for (UINT lane = 0; lane < lanes; ++lane) {
      UINT64 value = values[lane];
      if (lane_width < 8) {
        value &= (UINT64(1) << (lane_width * 8)) - 1;
      }
      fprintf(assembly_stream, " %s 0x%0*llx\n", directive, INT(lane_width * 2),
              static_cast<unsigned long long>(value));
    }
  }
  fprintf(assembly_stream, ".size %s,%llu\n.popsection\n", name,
          static_cast<unsigned long long>(width));
  return true;
}

// Emit supported data into the private stream and stop on unsupported storage.
struct RV64_Emit_Global_Data {
  BOOL operator()(UINT32 index, const ST *symbol) const
  {
    if (!RV64_Allocated_Data()(index, symbol)) {
      return FALSE;
    }
    if (!Emit_Global_Object(symbol)) {
      return TRUE;
    }
    emitted_data_symbols.push_back(ST_st_idx(symbol));
    return FALSE;
  }
};

// Stage the architectural ISA and data. The ISA can share another profile's
// instruction tables. Publish assembly once all PUs pass.
static void Begin_Assembly()
{
  emitted_data_symbols.clear();
  emitted_source_files.clear();
  if (assembly_path == NULL) {
    assembly_path = New_Extension(Last_Pathname_Component(Src_File_Name), ".s");
  }
  assembly_stream = tmpfile();
  if (assembly_stream == NULL) {
    Reject_Leaf("RV64 CG could not stage assembly output");
  }
  fprintf(assembly_stream, ".attribute arch, \"%s\"\n.attribute unaligned_access, %d\n"
          ".option norvc\n.option norelax\n.text\n",
          Isa_Name(Target_ISA), rv64_strict_scalar_alignment ? 0 : 1);
  if (For_all_until(St_Table, GLOBAL_SYMTAB, RV64_Emit_Global_Data()) != 0) {
    Reject_Leaf("RV64 CG cannot emit the mapped global object or initializer");
  }
}

// Publish assembly for the completed translation unit. A unit with only
// declarations still has the target attributes written by Begin_Assembly.
static void Finish_Assembly()
{
  if (fflush(assembly_stream) != 0 || fseek(assembly_stream, 0, SEEK_SET) != 0) {
    Reject_Leaf("RV64 CG could not flush staged assembly");
  }
  FILE *output = fopen(assembly_path, "w");
  if (output == NULL) {
    Reject_Leaf("RV64 CG could not open the assembly output");
  }
  char buffer[4096];
  size_t count;
  bool failed = false;
  while ((count = fread(buffer, 1, sizeof(buffer), assembly_stream)) != 0) {
    if (fwrite(buffer, 1, count, output) != count) {
      failed = true;
      break;
    }
  }
  failed = failed || ferror(assembly_stream);
  fclose(assembly_stream);
  if (fclose(output) != 0 || failed) {
    unlink(assembly_path);
    Reject_Leaf("RV64 CG could not write the assembly output");
  }
}

// A register-only leaf may have no persistent storage in its local scope.
static void Begin_PU(WN *)
{
  if (For_all_until(St_Table, CURRENT_SYMTAB, RV64_Allocated_Data()) != 0) {
    Reject_Leaf("RV64 scalar leaf CG does not emit static local data");
  }
}

// The leaf uses the ABI result register and owns no per-PU resources.
static void Finish_PU() {}

// This phase has no exception range format. Reject EH before code generation.
static void Check_EH(WN *pu)
{
  if (PU_has_exc_scopes(Pu_Table[ST_pu(WN_st(pu))])) {
    Reject_Leaf("RV64 scalar leaf CG does not support exception scopes");
  }
}

// Emit a selected TOP through the generated printer. Operands and results
// follow the TOP's declared order and already have assembly syntax.
static void Emit_Selected(TOP top, const char **results, const char **operands)
{
  if (fputc(' ', assembly_stream) == EOF ||
      TI_ASM_Print_Inst(top, results, operands, assembly_stream) < 0 ||
      fputc('\n', assembly_stream) == EOF) {
    Reject_Leaf("RV64 CG could not write a selected instruction");
  }
}

// Emit a one-result, two-operand instruction through the generated format.
static void Emit_Instruction(TOP top, const char *destination, const char *first,
                             const char *second)
{
  const char *results[] = {destination};
  const char *operands[] = {first, second};
  Emit_Selected(top, results, operands);
}

// Use the same printer for instructions with a decimal immediate operand.
static void Emit_Immediate(TOP top, const char *destination, const char *source, INT immediate)
{
  char literal[16];
  snprintf(literal, sizeof(literal), "%d", immediate);
  Emit_Instruction(top, destination, source, literal);
}

// Split out the signed immediate without overflowing at the signed extrema.
static INT64 Split_RV64_Constant(INT64 value, INT &low)
{
  low = static_cast<UINT64>(value) & 0xfff;
  if (low >= 2048)
    low -= 4096;
  return value / 4096 + (value % 4096 - low) / 4096;
}

// Count the instructions for a constant and optionally emit them. Signed
// 32-bit values use LUI/ADDIW. Wider bit patterns build on signed 12-bit chunks.
// Split with quotient and remainder so the signed extrema never overflow.
static INT Emit_Constant(const char *result, const char *zero, INT64 value, bool emit = true)
{
  if (ISA_LC_Value_In_Class(value, LC_simm12)) {
    if (emit) {
      Emit_Immediate(TOP_addi, result, zero, static_cast<INT>(value));
    }
    return 1;
  }

  INT low;
  const INT64 upper = Split_RV64_Constant(value, low);
  const bool fits_word = value >= INT32_MIN && value <= INT32_MAX;
  INT count = 1;
  if (fits_word) {
    if (emit) {
      char immediate[16];
      snprintf(immediate, sizeof(immediate), "%u", static_cast<unsigned>(upper) & 0xfffff);
      const char *results[] = {result};
      const char *operands[] = {immediate};
      Emit_Selected(TOP_lui, results, operands);
    }
  } else {
    count += Emit_Constant(result, zero, upper, emit);
    if (emit) {
      Emit_Immediate(TOP_slli, result, result, 12);
    }
  }
  if (low != 0) {
    // ADDIW recovers the correct XLEN sign when the LUI rounded into bit 31.
    if (emit) {
      Emit_Immediate(fits_word ? TOP_addiw : TOP_addi, result, result, low);
    }
    ++count;
  }
  return count;
}

// Identify C integer types promoted to a word in the LP64 register ABI.
static bool Is_Narrow_Integer(TYPE_ID type)
{
  return type == MTYPE_I1 || type == MTYPE_U1 || type == MTYPE_I2 || type == MTYPE_U2;
}

// A validated incoming formal. The first slot describes the scalar or the
// first aggregate word. A hard-float complex value also has a second PREG.
struct RV64_Formal {
  ST_IDX symbol;
  TY_IDX type;
  const char *reg;
  PREG_NUM preg;
  PREG_NUM second_preg;
  PREG_NUM promoted_preg;
  INT64 stack_offset;
  PLOC location;
  const WN *half_copy;
};

struct RV64_Formals {
  INT count;
  bool has_aggregate;
  bool has_narrow_integer;
  std::vector<RV64_Formal> bindings;
};

// Match a validated LDID to its original formal or its verified entry PREG.
static bool Matches_Entry_Formal(const WN *value, const RV64_Formal &formal)
{
  const WN_OFFSET offset = WN_load_offset(value);
  if (ST_class(WN_st(value)) == CLASS_PREG) {
    return formal.promoted_preg != 0 && offset == formal.promoted_preg;
  }
  return offset == 0 && WN_st_idx(value) == formal.symbol;
}

// Identify a scalar or typed pointer formal read, including a verified
// WOPT-promoted PREG. Match the descriptor before consulting the binding.
static INT Formal_Index(const WN *value, const RV64_Formals &formals,
                         TYPE_ID result, TYPE_ID desc)
{
  if (WN_operator(value) != OPR_LDID || WN_rtype(value) != result ||
      WN_desc(value) != desc || WN_field_id(value) != 0) {
    Reject_Leaf("RV64 CG requires a direct scalar formal read");
  }
  for (INT index = 0; index < formals.count; ++index) {
    const RV64_Formal &formal = formals.bindings[index];
    const bool pointer = TY_kind(formal.type) == KIND_POINTER && TY_kind(WN_ty(value)) == KIND_POINTER;
    if (desc == TY_mtype(formal.type) && (TY_kind(formal.type) == KIND_SCALAR || pointer) &&
        Matches_Entry_Formal(value, formal)) {
      return index;
    }
  }
  Reject_Leaf("RV64 CG operand does not match an entry formal");
  return -1;
}

// Resolve a register formal consumed by a register-only emission path.
static const char *Formal_Register(const WN *value, const RV64_Formals &formals,
                                   TYPE_ID result, TYPE_ID desc)
{
  const char *reg = formals.bindings[Formal_Index(value, formals, result, desc)].reg;
  if (reg == NULL) {
    Reject_Leaf("RV64 CG operation requires a register argument");
  }
  return reg;
}

// Consume the shared lowering copies for each register chunk of a struct
// formal. Stack chunks remain at their original incoming SP offsets.
static WN *Bind_Aggregate_Formal(WN *copy, const RV64_Formal &binding, PLOC location)
{
  Setup_Struct_Input_Parameter_Locations(binding.type);
  INT64 offset = 0;
  for (PLOC piece = Get_Struct_Input_Parameter_Location(location);
       PLOC_is_nonempty(piece); piece = Get_Struct_Input_Parameter_Location(piece)) {
    if (PLOC_on_stack(piece)) {
      break;
    }
    if (copy == NULL || WN_operator(copy) != OPR_STID || WN_desc(copy) != MTYPE_I8 ||
        WN_st_idx(copy) != binding.symbol || WN_store_offset(copy) != offset ||
        WN_field_id(copy) != 0) {
      Reject_Leaf("RV64 CG expected an LP64 aggregate entry copy");
    }
    const WN *input = WN_kid0(copy);
    if (WN_operator(input) != OPR_LDID || WN_rtype(input) != MTYPE_I8 ||
        WN_desc(input) != MTYPE_I8 || ST_class(WN_st(input)) != CLASS_PREG ||
        WN_load_offset(input) != PLOC_reg(piece) || WN_field_id(input) != 0) {
      Reject_Leaf("RV64 CG expected an LP64 aggregate input PREG");
    }
    copy = WN_next(copy);
    offset += 8;
  }
  return copy;
}

// Verify each shared register or partial-stack entry copy. A completely
// stack-resident formal already has its ABI representation in memory.
static WN *Bind_Complex_Formal(WN *copy, RV64_Formal &binding, PLOC location)
{
  if (PLOC_on_stack(location)) {
    return copy;
  }
  const TYPE_ID complex = TY_mtype(binding.type);
  const TYPE_ID component = RV64_Complex_Parm_Type(complex, location);
  const INT size = MTYPE_byte_size(component);
  for (INT index = 0; index * size < PLOC_size(location); ++index) {
    const WN *input = copy != NULL && WN_operator(copy) == OPR_STID ? WN_kid0(copy) : NULL;
    const PLOC piece = RV64_Complex_Parm_Piece(location, complex, index);
    if (input == NULL || WN_desc(copy) != component || WN_st_idx(copy) != binding.symbol ||
        WN_store_offset(copy) != index * size || WN_field_id(copy) != 0 ||
        WN_operator(input) != OPR_LDID || WN_rtype(input) != component ||
        WN_desc(input) != component || WN_field_id(input) != 0) {
      Reject_Leaf("RV64 CG expected a scalar entry copy for each complex component");
    }
    if (PLOC_on_stack(piece) ?
        WN_st(input) != FP_Sym || WN_load_offset(input) != PLOC_offset(piece) - Formal_Save_Area_Size :
        ST_class(WN_st(input)) != CLASS_PREG || WN_load_offset(input) != PLOC_reg(piece)) {
      Reject_Leaf("RV64 CG complex entry copy disagrees with its ABI location");
    }
    copy = WN_next(copy);
  }
  if (Is_Fp_Output_Preg(PLOC_reg(location))) {
    binding.second_preg = PLOC_reg(location) + 1;
  }
  return copy;
}

// Ignore diagnostic WOPT basic-block comments between real statements.
static WN *Skip_Optimizer_Comments(WN *stmt)
{
  while (stmt != NULL && WN_operator(stmt) == OPR_COMMENT) {
    stmt = WN_next(stmt);
  }
  return stmt;
}

// Bind ordered inputs through shared LP64 or LP64D classification, including
// an implicit result address when shared lowering creates one. Admit pointer
// arguments for supported pointer-result, FP-result, scalar store and RVV leaves.
// Record narrow integer formals for atomics and classify complex ABI pieces.
// Consume and verify register copies. Stack inputs already occupy their ABI slots.
static WN *Bind_Formals(WN *pu, WN *copy, RV64_Formals &formals, bool vector_array,
                        bool allow_pointer_formals)
{
  const TY_IDX type = ST_pu_type(WN_st(pu));
  const TYLIST_IDX signature = TY_tylist(type);
  if (!TY_has_prototype(type) || signature == 0) {
    Reject_Leaf("RV64 CG requires a prototype for the scalar leaf");
  }
  TYLIST_IDX parameter = signature + 1;
  const TY_IDX result = TY_ret_type(type);
  const bool has_hidden_result = RV64_LP64_Integer_Struct_Words(result) == 3;
  Setup_Input_Parameter_Locations(type);
  formals.bindings.resize(formals.count);
  std::set<ST_IDX> seen;

  for (INT index = 0; index < formals.count; ++index) {
    const WN *formal = WN_formal(pu, index);
    if (formal == NULL || WN_operator(formal) != OPR_IDNAME) {
      Reject_Leaf("RV64 CG requires a symbol for each entry formal");
    }
    const ST *symbol = WN_st(formal);
    const TY_IDX arg_type = ST_type(symbol);
    const TYPE_ID mtype = TY_mtype(arg_type);
    const bool narrow_integer = TY_kind(arg_type) == KIND_SCALAR && Is_Narrow_Integer(mtype);
    const bool integer = TY_kind(arg_type) == KIND_SCALAR &&
                         (mtype == MTYPE_I4 || mtype == MTYPE_U4 || mtype == MTYPE_U8 ||
                          mtype == MTYPE_I8 || narrow_integer);
    formals.has_narrow_integer |= narrow_integer;
    const bool real = TY_kind(arg_type) == KIND_SCALAR && RV64_Real_Registers_Enabled(mtype);
    const bool complex = TY_kind(arg_type) == KIND_SCALAR && RV64_Complex_Enabled(mtype);
    const bool hidden = has_hidden_result && index == 0;
    const bool address = (allow_pointer_formals || index <= INT(has_hidden_result) ||
                          (vector_array && index < formals.count - 1)) &&
                         TY_kind(arg_type) == KIND_POINTER && mtype == Pointer_type;
    TY_IDX declared = hidden ? 0 : Tylist_Table[parameter];
    TY_IDX comparable = arg_type;
    if (vector_array && index == 0) {
      // C drops top-level restrict from the function type. Keep it on
      // the original formal for the later memory-dependence check.
      Clear_TY_is_restrict(declared);
      Clear_TY_is_restrict(comparable);
    }
    const bool matches = hidden ? address && TY_pointed(arg_type) == result
                                : declared == comparable;
    const INT words = RV64_LP64_Integer_Struct_Words(arg_type);
    const bool aggregate = words == 1 || words == 2;
    if (ST_class(symbol) != CLASS_VAR || ST_sclass(symbol) != SCLASS_FORMAL ||
        (!integer && !real && !complex && !address && !aggregate) || TY_is_volatile(arg_type) ||
        (!aggregate && TY_size(arg_type) != MTYPE_byte_size(mtype)) ||
        !matches) {
      Reject_Leaf("RV64 CG requires supported LP64 value parameters");
    }
    if (!hidden) {
      ++parameter;
    }
    const PLOC location = Get_Input_Parameter_Location(arg_type);
    const bool float_preg = Is_Fp_Output_Preg(PLOC_reg(location));
    RV64_Formal &binding = formals.bindings[index];
    binding.symbol = WN_st_idx(formal);
    binding.type = arg_type;
    binding.location = location;
    binding.preg = PLOC_reg(location);
    if (!seen.insert(binding.symbol).second) {
      Reject_Leaf("RV64 CG requires distinct formals matching the prototype");
    }
    binding.stack_offset = PLOC_offset(location) - Formal_Save_Area_Size;
    if (RV64_Complex_Half_Value(arg_type) && float_preg) {
      if (copy == NULL || WN_operator(copy) != OPR_STID || WN_desc(copy) != MTYPE_U4 ||
          WN_st_idx(copy) != binding.symbol || WN_store_offset(copy) != 0 || WN_field_id(copy) != 0) {
        Reject_Leaf("RV64 complex binary16 formal requires a packed entry copy");
      }
      binding.half_copy = copy;
      copy = WN_next(copy);
      continue;
    }
    if (complex) {
      copy = Bind_Complex_Formal(copy, binding, location);
      continue;
    }
    if (aggregate) {
      formals.has_aggregate = true;
      copy = Bind_Aggregate_Formal(copy, binding, location);
      continue;
    }
    if (PLOC_on_stack(location)) {
      FmtAssert(binding.stack_offset >= 0 && binding.stack_offset % 8 == 0,
                ("invalid RV64 LP64 incoming stack argument"));
      continue;
    }
    const ISA_REGISTER_CLASS bank = float_preg ? ISA_REGISTER_CLASS_float : ISA_REGISTER_CLASS_integer;
    const INT reg = PLOC_reg(location) - (float_preg ? Float_Preg_Min_Offset : Int_Preg_Min_Offset);
    FmtAssert(reg >= 0 && reg < 32 && ABI_PROPERTY_Is_func_arg(bank, reg),
              ("invalid RV64 LP64 argument register"));
    const ST_IDX formal_idx = WN_st_idx(formal);
    if (Opt_Level >= 2) {
      copy = Skip_Optimizer_Comments(copy);
    }
    if (copy == NULL || WN_operator(copy) != OPR_STID || WN_desc(copy) != mtype ||
        WN_field_id(copy) != 0) {
      Reject_Leaf("RV64 CG expected an entry copy into the formal");
    }
    const WN_OFFSET dest = WN_store_offset(copy);
    if (Opt_Level >= 2 && ST_class(WN_st(copy)) == CLASS_PREG && !Preg_Is_Dedicated(dest)) {
      binding.promoted_preg = dest;
    } else if (WN_st_idx(copy) != formal_idx || dest != 0) {
      Reject_Leaf("RV64 CG expected an entry copy into the formal");
    }
    const WN *input = WN_kid0(copy);
    const TYPE_ID register_type = Mtype_comparison(mtype);
    if (narrow_integer && WN_operator(input) == OPR_CVTL &&
        WN_rtype(input) == register_type && WN_cvtl_bits(input) == MTYPE_bit_size(mtype)) {
      // The incoming ABI value already has the required sign or zero extension.
      input = WN_kid0(input);
    }
    if (WN_operator(input) != OPR_LDID || WN_rtype(input) != register_type ||
        WN_desc(input) != register_type || ST_class(WN_st(input)) != CLASS_PREG ||
        WN_load_offset(input) != PLOC_reg(location) || WN_field_id(input) != 0) {
      Reject_Leaf("RV64 CG expected the LP64 input PREG in the entry copy");
    }
    binding.reg = ABI_PROPERTY_Reg_Name(bank, reg);
    copy = WN_next(copy);
  }
  if (TYLIST_type(Tylist_Table[parameter]) != 0) {
    Reject_Leaf("RV64 CG formal count does not match the prototype");
  }
  return copy;
}

// Read a lowered scalar return from its ABI register and expose its successor.
// Mainopt may change a literal's width or signedness. Atomic loads may use a
// promoted word of either signedness when the caller validates the load type.
static const WN *Return_Value(const WN *assignment, TYPE_ID mtype, const WN *&next,
                               bool permit_word_signedness = false)
{
  const WN *ret = assignment == NULL ? NULL : WN_next(assignment);
  const PREG_NUM preg = RV64_LP64D_Real(mtype)
      ? First_Float_Preg_Return_Offset : First_Int_Preg_Return_Offset;
  if (assignment == NULL || WN_operator(assignment) != OPR_STID ||
      WN_desc(assignment) != mtype || ST_class(WN_st(assignment)) != CLASS_PREG ||
      WN_store_offset(assignment) != preg ||
      ret == NULL || WN_operator(ret) != OPR_RETURN) {
    Reject_Leaf("RV64 CG requires a lowered scalar return in its ABI register");
  }
  next = WN_next(ret);
  const WN *value = WN_kid0(assignment);
  const TYPE_ID type = WN_rtype(value);
  const bool optimized_integer_literal = Opt_Level >= 2 && WN_operator(value) == OPR_INTCONST &&
      (type == MTYPE_I4 || type == MTYPE_U4 || type == MTYPE_I8 || type == MTYPE_U8);
  const bool word_signedness = permit_word_signedness &&
                               (type == MTYPE_I4 || type == MTYPE_U4) &&
                               (mtype == MTYPE_I4 || mtype == MTYPE_U4);
  if (type != mtype && !optimized_integer_literal && !word_signedness) {
    Reject_Leaf("RV64 CG return expression does not match the declared type");
  }
  return value;
}

// Read a terminal ABI result. For an atomic word result, the intrinsic's
// promoted signedness may differ from the C result's word signedness.
static const WN *Terminal_Return_Value(const WN *body, TYPE_ID mtype,
                                       bool permit_word_signedness = false)
{
  const WN *next;
  const WN *value = Return_Value(body, mtype, next, permit_word_signedness);
  if (next != NULL) {
    Reject_Leaf("RV64 CG requires the return to end the leaf");
  }
  return value;
}

// Map admitted binary WHIRL operators to XLEN instructions. Division
// and remainder require a valid source-language divisor and quotient.
static TOP Select_Binary_TOP(OPERATOR op, TYPE_ID mtype)
{
  if (mtype != MTYPE_U8 && mtype != MTYPE_I8) {
    return TOP_UNDEFINED;
  }
  switch (op) {
    case OPR_ADD: return TOP_add;
    case OPR_SUB: return TOP_sub;
    case OPR_MPY: return TOP_mul;
    case OPR_DIV: return mtype == MTYPE_I8 ? TOP_div : TOP_divu;
    case OPR_REM: return mtype == MTYPE_I8 ? TOP_rem : TOP_remu;
    case OPR_BAND: return TOP_and;
    case OPR_BIOR: return TOP_or;
    case OPR_BXOR: return TOP_xor;
    default: return TOP_UNDEFINED;
  }
}

// Resolve a scalar argument or result PREG to a dedicated CG register TN.
static TN *Bound_Preg_TN(PREG_NUM preg, INT size = 8)
{
  ISA_REGISTER_CLASS rclass;
  REGISTER reg;
  FmtAssert(CGTARG_Preg_Register_And_Class(preg, &rclass, &reg),
            ("missing LP64 preg binding"));
  return Build_Dedicated_TN(rclass, reg, size);
}

// Translate an allocated TN to its assembly spelling. Vector registers
// use architectural names, while scalar registers use the ABI aliases.
static const char *Allocated_Register(TN *tn)
{
  FmtAssert(TN_is_register(tn) && TN_register(tn) != REGISTER_UNDEFINED,
            ("RV64 assembly operand requires a physical register"));
  const ISA_REGISTER_CLASS bank = TN_register_class(tn);
  const REGISTER reg = TN_register(tn);
  return bank == ISA_REGISTER_CLASS_vector ? REGISTER_name(bank, reg) :
         ABI_PROPERTY_Reg_Name(bank, REGISTER_machine_id(bank, reg));
}

static void Emit_Store(TOP opcode, const char *source, const char *base, INT offset);

enum RV64_ATOMIC_ORDER {
  RV64_ATOMIC_RELAXED = 0,
  RV64_ATOMIC_CONSUME = 1,
  RV64_ATOMIC_ACQUIRE = 2,
  RV64_ATOMIC_RELEASE = 3,
  RV64_ATOMIC_ACQ_REL = 4,
  RV64_ATOMIC_SEQ_CST = 5
};

static bool Atomic_Has_Acquire(RV64_ATOMIC_ORDER order)
{
  return order == RV64_ATOMIC_CONSUME || order == RV64_ATOMIC_ACQUIRE ||
         order == RV64_ATOMIC_ACQ_REL || order == RV64_ATOMIC_SEQ_CST;
}

static bool Atomic_Has_Release(RV64_ATOMIC_ORDER order)
{
  return order == RV64_ATOMIC_RELEASE || order == RV64_ATOMIC_ACQ_REL ||
         order == RV64_ATOMIC_SEQ_CST;
}

// Select LLVM A6S ordering for a load reserved. Sequential consistency
// carries both bits on LR. Other acquiring operations use only aq.
static TOP Reservation_Load_TOP(bool word, RV64_ATOMIC_ORDER order)
{
  if (order == RV64_ATOMIC_SEQ_CST)
    return word ? TOP_lr_w_aqrl : TOP_lr_d_aqrl;
  if (Atomic_Has_Acquire(order))
    return word ? TOP_lr_w_aq : TOP_lr_d_aq;
  return word ? TOP_lr_w : TOP_lr_d;
}

// Select the SC release bit independently of the acquiring LR.
static TOP Reservation_Store_TOP(bool word, RV64_ATOMIC_ORDER order)
{
  if (Atomic_Has_Release(order))
    return word ? TOP_sc_w_rl : TOP_sc_d_rl;
  return word ? TOP_sc_w : TOP_sc_d;
}

// Emit a fully allocated constrained NAND retry loop. Between LR and SC
// there are only integer ALU instructions, and the final branch retries
// only a failed SC. The two early-clobber results have no input aliases.
static void Emit_Allocated_Nand_Reservation(const OP *op)
{
  FmtAssert(OP_results(op) == 2 && OP_opnds(op) == 3 && TN_has_value(OP_opnd(op, 2)),
            ("invalid RV64 allocated NAND reservation operands"));
  TN *old_tn = OP_result(op, 0);
  TN *scratch_tn = OP_result(op, 1);
  TN *value_tn = OP_opnd(op, 0);
  TN *base_tn = OP_opnd(op, 1);
  const REGISTER old_register = TN_register(old_tn);
  const REGISTER scratch_register = TN_register(scratch_tn);
  FmtAssert(old_register != scratch_register &&
            old_register != TN_register(value_tn) && old_register != TN_register(base_tn) &&
            scratch_register != TN_register(value_tn) && scratch_register != TN_register(base_tn) &&
            old_register != TN_register(Zero_TN) && scratch_register != TN_register(Zero_TN),
            ("RV64 NAND reservation results overlap inputs or discard registers"));

  const char *old_value = Allocated_Register(old_tn);
  const char *scratch = Allocated_Register(scratch_tn);
  const char *value = Allocated_Register(value_tn);
  const char *base = Allocated_Register(base_tn);
  const char *zero = Allocated_Register(Zero_TN);
  const bool word = OP_code(op) == TOP_nand_rmw_w;
  const RV64_ATOMIC_ORDER order = static_cast<RV64_ATOMIC_ORDER>(TN_value(OP_opnd(op, 2)));
  const TOP load = Reservation_Load_TOP(word, order);
  const TOP store = Reservation_Store_TOP(word, order);
  char retry[48];
  snprintf(retry, sizeof(retry), ".Lrv64_atomic_retry_%u", next_local_label++);
  fprintf(assembly_stream, "%s:\n", retry);
  const char *load_results[] = {old_value};
  const char *load_operands[] = {base};
  Emit_Selected(load, load_results, load_operands);
  Emit_Instruction(TOP_and, scratch, old_value, value);
  Emit_Immediate(TOP_xori, scratch, scratch, -1);
  Emit_Instruction(store, scratch, scratch, base);
  const char *branch[] = {scratch, zero, retry};
  Emit_Selected(TOP_bne, NULL, branch);
}

// Select the integer update directly from its decoded RMW action.
static TOP RMW_Update_TOP(ATOMIC_RMW_OPERATOR operation, bool word)
{
  switch (operation) {
    case ATOMIC_RMW_ADD: return word ? TOP_addw : TOP_add;
    case ATOMIC_RMW_SUBTRACT: return word ? TOP_subw : TOP_sub;
    case ATOMIC_RMW_AND:
    case ATOMIC_RMW_NAND: return TOP_and;
    case ATOMIC_RMW_OR: return TOP_or;
    case ATOMIC_RMW_XOR: return TOP_xor;
    case ATOMIC_RMW_EXCHANGE: return TOP_UNDEFINED;
  }
  return TOP_UNDEFINED;
}

// Expand one allocated masked RMW as a constrained reservation attempt.
// The XOR difference from the old word limits the update to the lane
// even when an addition carries out of it. Retry on a failed SC.
static void Emit_Allocated_Masked_RMW(const OP *op)
{
  FmtAssert(OP_results(op) == 2 && OP_opnds(op) == 5 &&
            TN_has_value(OP_opnd(op, 3)) && TN_has_value(OP_opnd(op, 4)),
            ("invalid RV64 allocated masked reservation operands"));
  TN *old_tn = OP_result(op, 0);
  TN *scratch_tn = OP_result(op, 1);
  const REGISTER old_register = TN_register(old_tn);
  const REGISTER scratch_register = TN_register(scratch_tn);
  FmtAssert(old_register != scratch_register && old_register != TN_register(Zero_TN) &&
            scratch_register != TN_register(Zero_TN),
            ("invalid RV64 masked reservation result registers"));
  for (INT input = 0; input < 3; ++input) {
    const REGISTER reg = TN_register(OP_opnd(op, input));
    FmtAssert(reg != old_register && reg != scratch_register,
              ("RV64 masked reservation results overlap a live input"));
  }
  const char *old = Allocated_Register(old_tn);
  const char *scratch = Allocated_Register(scratch_tn);
  const char *update = Allocated_Register(OP_opnd(op, 0));
  const char *base = Allocated_Register(OP_opnd(op, 1));
  const char *mask = Allocated_Register(OP_opnd(op, 2));
  const RV64_ATOMIC_ORDER order = static_cast<RV64_ATOMIC_ORDER>(TN_value(OP_opnd(op, 3)));
  const ATOMIC_RMW_OPERATOR operation = static_cast<ATOMIC_RMW_OPERATOR>(TN_value(OP_opnd(op, 4)));
  char retry[48];
  snprintf(retry, sizeof(retry), ".Lrv64_masked_retry_%u", next_local_label++);
  fprintf(assembly_stream, "%s:\n", retry);
  const char *load_results[] = {old};
  const char *load_operands[] = {base};
  Emit_Selected(Reservation_Load_TOP(true, order), load_results, load_operands);
  const char *candidate = update;
  if (operation != ATOMIC_RMW_EXCHANGE) {
    const TOP update_top = RMW_Update_TOP(operation, false);
    FmtAssert(update_top != TOP_UNDEFINED, ("invalid RV64 masked RMW action"));
    Emit_Instruction(update_top, scratch, old, update);
    if (operation == ATOMIC_RMW_NAND)
      Emit_Immediate(TOP_xori, scratch, scratch, -1);
    candidate = scratch;
  }
  Emit_Instruction(TOP_xor, scratch, candidate, old);
  Emit_Instruction(TOP_and, scratch, scratch, mask);
  Emit_Instruction(TOP_xor, scratch, scratch, old);
  Emit_Instruction(Reservation_Store_TOP(true, order), scratch, scratch, base);
  const char *repeat[] = {scratch, Allocated_Register(Zero_TN), retry};
  Emit_Selected(TOP_bne, NULL, repeat);
}

// Match LLVM's RISC-V lowering by combining the order requirements on both
// outcomes before choosing the ordering suffixes of the reservation.
static RV64_ATOMIC_ORDER Merge_CAS_Orders(RV64_ATOMIC_ORDER success, RV64_ATOMIC_ORDER failure)
{
  if (success == RV64_ATOMIC_SEQ_CST || failure == RV64_ATOMIC_SEQ_CST)
    return RV64_ATOMIC_SEQ_CST;
  if (Atomic_Has_Acquire(success) || Atomic_Has_Acquire(failure))
    return Atomic_Has_Release(success) ? RV64_ATOMIC_ACQ_REL : RV64_ATOMIC_ACQUIRE;
  return success;
}

// Expand the compare-exchange pseudo after allocation. The mismatch branch
// skips the SC, while a failed SC retries before returning the observed word.
// A masked pseudo compares and replaces only the selected subword lane.
static void Emit_Allocated_Compare_Exchange(const OP *op)
{
  const bool masked = OP_code(op) == TOP_cmpxchg_masked_w;
  const INT order_operand = masked ? 4 : 3;
  FmtAssert(OP_results(op) == 2 && OP_opnds(op) == order_operand + 2 &&
            TN_has_value(OP_opnd(op, order_operand)) && TN_has_value(OP_opnd(op, order_operand + 1)),
            ("invalid RV64 allocated compare-exchange operands"));
  TN *old_tn = OP_result(op, 0);
  TN *status_tn = OP_result(op, 1);
  const REGISTER old_register = TN_register(old_tn);
  const REGISTER status_register = TN_register(status_tn);
  FmtAssert(old_register != status_register && old_register != TN_register(Zero_TN) &&
            status_register != TN_register(Zero_TN),
            ("invalid RV64 compare-exchange result registers"));
  for (INT input = 0; input < order_operand; ++input) {
    const REGISTER reg = TN_register(OP_opnd(op, input));
    FmtAssert(reg != old_register && reg != status_register,
              ("RV64 compare-exchange results overlap a live input"));
  }

  const char *old = Allocated_Register(old_tn);
  const char *status = Allocated_Register(status_tn);
  const char *expected = Allocated_Register(OP_opnd(op, 0));
  const char *desired = Allocated_Register(OP_opnd(op, 1));
  const char *address = Allocated_Register(OP_opnd(op, 2));
  const char *mask = masked ? Allocated_Register(OP_opnd(op, 3)) : NULL;
  const bool word = OP_code(op) != TOP_cmpxchg_rmw_d;
  const RV64_ATOMIC_ORDER success = static_cast<RV64_ATOMIC_ORDER>(TN_value(OP_opnd(op, order_operand)));
  const RV64_ATOMIC_ORDER failure = static_cast<RV64_ATOMIC_ORDER>(TN_value(OP_opnd(op, order_operand + 1)));
  const RV64_ATOMIC_ORDER order = Merge_CAS_Orders(success, failure);

  char retry[48], done[48];
  const unsigned label = next_local_label++;
  snprintf(retry, sizeof(retry), ".Lrv64_cas_retry_%u", label);
  snprintf(done, sizeof(done), ".Lrv64_cas_done_%u", label);
  fprintf(assembly_stream, "%s:\n", retry);
  const char *load_results[] = {old};
  const char *load_operands[] = {address};
  Emit_Selected(Reservation_Load_TOP(word, order), load_results, load_operands);
  const char *observed = old;
  if (masked) {
    Emit_Instruction(TOP_and, status, old, mask);
    observed = status;
  }
  const char *mismatch[] = {observed, expected, done};
  Emit_Selected(TOP_bne, NULL, mismatch);
  if (masked) {
    Emit_Instruction(TOP_xor, status, old, desired);
    Emit_Instruction(TOP_and, status, status, mask);
    Emit_Instruction(TOP_xor, status, status, old);
    desired = status;
  }
  Emit_Instruction(Reservation_Store_TOP(word, order), status, desired, address);
  const char *repeat[] = {status, Allocated_Register(Zero_TN), retry};
  Emit_Selected(TOP_bne, NULL, repeat);
  fprintf(assembly_stream, "%s:\n", done);
}

// Emit a global address after shared allocation. A local label anchors
// the low relocation to this pseudo's own AUIPC.
static void Emit_Allocated_Global_Address(OP *op)
{
  const TN *reference = OP_opnd(op, 0);
  Is_True(TN_is_symbol(reference) && TN_offset(reference) == 0, ("invalid RV64 data address"));
  const ST *symbol = TN_var(reference);
  const char *destination = Allocated_Register(OP_result(op, 0));
  const char *name = ST_name(symbol);
  if ((Gen_PIC_Shared || Gen_PIC_Call_Shared) && ST_is_preemptible(symbol)) {
    fprintf(assembly_stream, " .option push\n .option pic\n la %s,%s\n .option pop\n",
            destination, name);
    return;
  }
  char label[48];
  snprintf(label, sizeof(label), ".Lrv64_data_%u", next_local_label++);
  const std::string high = std::string("%pcrel_hi(") + name + ")";
  const std::string low = std::string("%pcrel_lo(") + label + ")";
  const char *result[] = {destination};
  const char *operand[] = {high.c_str()};
  fprintf(assembly_stream, "%s:\n", label);
  Emit_Selected(TOP_auipc, result, operand);
  Emit_Instruction(TOP_addi, destination, destination, low.c_str());
}

// Print allocated scalar and vector operands through generated formats.
// Compiler-only barriers have no encoding. Reservation loops expand here
// so allocation and scheduling cannot change their internal instructions.
// Use generated operand metadata for scalar loads and stores. Global
// address pseudos keep the two relocation instructions together.
// Emit FP conversions through their generated register formats.
// Emit compressed eligible returns and suppress redundant register copies.
static void Emit_Allocated_OP(OP *op, bool compressed)
{
  const TOP top = OP_code(op);
  if (top == TOP_pcrel_addr) {
    Emit_Allocated_Global_Address(op);
    return;
  }
  if (top == TOP_nand_rmw_w || top == TOP_nand_rmw_d) {
    Emit_Allocated_Nand_Reservation(op);
    return;
  }
  if (top == TOP_cmpxchg_rmw_w || top == TOP_cmpxchg_rmw_d || top == TOP_cmpxchg_masked_w) {
    Emit_Allocated_Compare_Exchange(op);
    return;
  }
  if (top == TOP_masked_rmw_w) {
    Emit_Allocated_Masked_RMW(op);
    return;
  }
  if (top == TOP_fwd_bar) {
    return;
  }
  if (top == TOP_fence_rw_rw || top == TOP_fence_r_rw ||
      top == TOP_fence_rw_w || top == TOP_fence_tso) {
    Emit_Selected(top, NULL, NULL);
    return;
  }
  if (top == TOP_sb || top == TOP_sh || top == TOP_sw || top == TOP_sd ||
      top == TOP_fsw || top == TOP_fsd) {
    FmtAssert(OP_results(op) == 0 && OP_opnds(op) == 3 && TN_has_value(OP_opnd(op, 2)),
              ("unexpected RV64 allocated scalar store"));
    Emit_Store(top, Allocated_Register(OP_opnd(op, 0)), Allocated_Register(OP_opnd(op, 1)),
               static_cast<INT>(TN_value(OP_opnd(op, 2))));
    return;
  }
  if (top == TOP_lb || top == TOP_lbu || top == TOP_lh || top == TOP_lhu ||
      top == TOP_lw || top == TOP_lwu || top == TOP_ld || top == TOP_flw || top == TOP_fld) {
    FmtAssert(OP_results(op) == 1 && OP_opnds(op) == 2 && TN_has_value(OP_opnd(op, 1)),
              ("unexpected RV64 allocated scalar load"));
    Emit_Immediate(top, Allocated_Register(OP_result(op, 0)), Allocated_Register(OP_opnd(op, 0)),
                   static_cast<INT>(TN_value(OP_opnd(op, 1))));
    return;
  }
  switch (top) {
    case TOP_vsetvli_e32m1:
    case TOP_vsetvli_e64m1:
    case TOP_vmsne_vi_zero:
    case TOP_vle32_v:
    case TOP_vle32_v_masked:
    case TOP_vse32_v:
    case TOP_vse32_v_masked:
    case TOP_vle64_v:
    case TOP_vle64_v_masked:
    case TOP_vse64_v:
    case TOP_vse64_v_masked:
    case TOP_vadd_vv:
    case TOP_vadd_vv_masked: {
      const char *result = OP_results(op) == 1 ? Allocated_Register(OP_result(op, 0)) : NULL;
      const char *operands[3];
      FmtAssert(OP_results(op) <= 1 && OP_opnds(op) <= 3,
                ("unexpected RV64 vector operand count"));
      for (INT index = 0; index < OP_opnds(op); ++index) {
        operands[index] = Allocated_Register(OP_opnd(op, index));
      }
      Emit_Selected(top, result != NULL ? &result : NULL, operands);
      return;
    }
    default: break;
  }
  if (OP_results(op) == 1 && OP_opnds(op) == 1 && OP_opnd_is_literal(op, 0)) {
    TN *literal = OP_opnd(op, 0);
    FmtAssert(TN_has_value(literal), ("RV64 leaf immediate was lost"));
    char immediate[16];
    snprintf(immediate, sizeof(immediate), "%u", static_cast<unsigned>(TN_value(literal)));
    const char *results[] = {Allocated_Register(OP_result(op, 0))};
    const char *operands[] = {immediate};
    Emit_Selected(top, results, operands);
    return;
  }
  if (OP_results(op) == 1 && OP_opnds(op) == 1 && TN_is_register(OP_opnd(op, 0))) {
    const char *result = Allocated_Register(OP_result(op, 0));
    const char *operand = Allocated_Register(OP_opnd(op, 0));
    Emit_Selected(top, &result, &operand);
    return;
  }
  FmtAssert(OP_results(op) == 1 && OP_opnds(op) == 2,
            ("unexpected RV64 leaf operation"));
  TN *result = OP_result(op, 0);
  TN *first = OP_opnd(op, 0);
  TN *second = OP_opnd(op, 1);
  if (compressed && top == TOP_jalr && result == Zero_TN && first == RA_TN &&
      TN_has_value(second) && TN_value(second) == 0) {
    fputs(" c.jr ra\n", assembly_stream);
    return;
  }
  if (OP_opnd_is_literal(op, 1)) {
    FmtAssert(TN_has_value(second), ("RV64 leaf immediate was lost"));
    if (top != TOP_addi || TN_register(result) != TN_register(first) || TN_value(second) != 0) {
      Emit_Immediate(top, Allocated_Register(result), Allocated_Register(first), TN_value(second));
    }
  } else {
    if (OP_copy(op) && TN_register_class(result) == TN_register_class(first) &&
        TN_register(result) == TN_register(first)) {
      return;
    }
    Emit_Instruction(top, Allocated_Register(result), Allocated_Register(first),
                     Allocated_Register(second));
  }
}

static const ST *PC_Relative_Data_Symbol(const ST *base, WN_OFFSET offset, TY_IDX type);

// Allocate a global address after resolving its shared section layout.
static TN *Expand_Framed_Data_Address(const WN *lda, WN_OFFSET offset, TY_IDX object, OPS *ops)
{
  const ST *symbol = PC_Relative_Data_Symbol(WN_st(lda), WN_lda_offset(lda) + offset, object);
  if (ST_is_thread_local(symbol)) {
    Reject_Leaf("RV64 framed address requires non-TLS global data");
  }
  TN *address = Build_TN_Of_Mtype(Pointer_Mtype);
  Build_OP(TOP_pcrel_addr, address, Gen_Symbol_TN(const_cast<ST *>(symbol), 0, 0), ops);
  return address;
}

// A section-relative LDA is still a global address after shared lowering.
static bool Is_Global_Data_Address(const WN *address)
{
  return WN_operator(address) == OPR_LDA && WN_field_id(address) == 0 &&
         ST_level(WN_st(address)) == GLOBAL_SYMTAB;
}

// Check_Aligned_Scalar_Access validates the pointed object and displacement.
static void Check_Aligned_Scalar_Access(TY_IDX address_type, TYPE_ID desc, WN_OFFSET offset,
                                        UINT field_id = 0, bool allow_volatile = false);

// Recognize one ordinary U2 field or one lane of an explicitly laid-out pair.
static bool Is_Aligned_Halfword_Field(TY_IDX object, WN_OFFSET offset, UINT field_id)
{
  if (TY_kind(object) != KIND_STRUCT || TY_is_volatile(object) || TY_align(object) < 2 ||
      TY_size(object) < 2 || offset < 0 || offset % 2 != 0 ||
      static_cast<UINT64>(offset) > TY_size(object) - 2) {
    return false;
  }
  if (field_id == 0)
    return RV64_Complex_Half_Object(object) && (offset == 0 || offset == 2);
  UINT current = 0;
  const FLD_HANDLE field = FLD_get_to_field(object, field_id, current);
  return !field.Is_Null() && !FLD_is_bit_field(field) &&
         TY_mtype(FLD_type(field)) == MTYPE_U2 && !TY_is_volatile(FLD_type(field));
}

typedef std::map<PREG_NUM, TN *> RV64_Leaf_Values;

typedef std::map<PREG_NUM, ST *> RV64_Preg_Homes;
typedef std::map<ST_IDX, INT64> RV64_Fixed_Homes;

struct RV64_Call_Frame {
  RV64_Preg_Homes pregs;
  RV64_Fixed_Homes objects;
  RV64_Fixed_Homes incoming;
  std::map<ST_IDX, ST *> formal_homes;
  INT64 transfer;
  INT64 size;
};

static bool CFG_Integer_Type(TYPE_ID type);
static TOP Atomic_Load_TOP(TYPE_ID type);

static TN *Expand_Framed_Read(const WN *value, const RV64_Call_Frame &frame, OPS *ops);
static TN *Expand_Framed_Bit_Transfer(TN *source, TYPE_ID type, const RV64_Call_Frame &frame, OPS *ops);
static TN *Expand_Framed_Integer_Bits(const WN *value, const RV64_Formals &formals,
                                      unsigned depth, OPS *ops, const RV64_Call_Frame &frame);

// Build the exact integer bit pattern as allocated CGIR, using the same
// signed immediate split as the fixed-register scalar constant emitter.
static void Expand_Framed_Constant(TN *result, INT64 value, OPS *ops)
{
  if (ISA_LC_Value_In_Class(value, LC_simm12)) {
    Build_OP(TOP_addi, result, Zero_TN, Gen_Literal_TN(value, 4), ops);
    return;
  }
  INT low;
  const INT64 upper = Split_RV64_Constant(value, low);
  const bool word = INT32(value) == value;
  if (word) {
    Build_OP(TOP_lui, result, Gen_Literal_TN(upper & 0xfffff, 4), ops);
  } else {
    Expand_Framed_Constant(result, upper, ops);
    Build_OP(TOP_slli, result, result, Gen_Literal_TN(12, 4), ops);
  }
  if (low != 0) {
    Build_OP(word ? TOP_addiw : TOP_addi, result, result, Gen_Literal_TN(low, 4), ops);
  }
}

// Select the conversion from the result and operand widths. Truncate is
// the C float-to-integer boundary and uses the RTZ instruction form.
static TOP Scalar_FP_Conversion(OPCODE opcode)
{
  const TYPE_ID result = OPCODE_rtype(opcode);
  const TYPE_ID input = OPCODE_desc(opcode);
  if (OPCODE_operator(opcode) == OPR_CVT) {
    if (result == MTYPE_F8 && input == MTYPE_F4)
      return TOP_fcvt_d_s;
    if (result == MTYPE_F4) {
      switch (input) {
        case MTYPE_I4: return TOP_fcvt_s_w;
        case MTYPE_U4: return TOP_fcvt_s_wu;
        case MTYPE_I8: return TOP_fcvt_s_l;
        case MTYPE_U8: return TOP_fcvt_s_lu;
        case MTYPE_F8: return TOP_fcvt_s_d;
        default: break;
      }
    }
  }
  if (OPCODE_operator(opcode) == OPR_TRUNC && input == MTYPE_F4) {
    switch (result) {
      case MTYPE_I4: return TOP_fcvt_w_s;
      case MTYPE_U4: return TOP_fcvt_wu_s;
      case MTYPE_I8: return TOP_fcvt_l_s;
      case MTYPE_U8: return TOP_fcvt_lu_s;
      default: break;
    }
  }
  return TOP_UNDEFINED;
}

// Recursively expand admitted scalar operations into region-owned TNs.
// An FP comparison checks its operands against the WHIRL descriptor and
// returns an integer Boolean through shared expansion.
// Loads may read a register-bound formal, the fixed thread pointer, or a
// naturally aligned halfword or FP value through a scalar address expression.
// The emitter supplies leaf TNs or fixed homes. Framed constants retain
// exact bits, and global addresses use assembler-resolved relocation pairs.
// Preserve volatile halfword reads, integer load extension, numeric cast
// widths and floating sign payloads on the allocated instructions.
static TN *Expand_Leaf_Expression(const WN *value, const RV64_Formals &formals,
                                  unsigned depth, OPS *ops,
                                  const RV64_Leaf_Values *values = NULL,
                                  const RV64_Call_Frame *frame = NULL)
{
  const TYPE_ID type = WN_rtype(value);
  const bool real = frame != NULL ? RV64_Real_Registers_Enabled(type) : RV64_LP64D_Real(type);
  const bool word = type == MTYPE_I4 || (frame != NULL && type == MTYPE_U4);
  if (depth > 6) {
    Reject_Leaf("RV64 CG cannot allocate this scalar expression in a leaf block");
  }
  const TYPE_ID desc = WN_desc(value);
  const TOP conversion = Scalar_FP_Conversion(WN_opcode(value));
  if (conversion != TOP_UNDEFINED) {
    TN *input = Expand_Leaf_Expression(WN_kid0(value), formals, depth + 1, ops, values, frame);
    TN *result = Build_TN_Of_Mtype(type);
    Build_OP(conversion, result, input, ops);
    return result;
  }
  if (real && WN_operator(value) == OPR_NEG) {
    TN *input = Expand_Leaf_Expression(WN_kid0(value), formals, depth + 1, ops, values, frame);
    TN *result = Build_TN_Of_Mtype(type);
    Build_OP(type == MTYPE_F4 ? TOP_fsgnjn_s : TOP_fsgnjn_d, result, input, input, ops);
    return result;
  }
  if (frame != NULL && WN_operator(value) == OPR_TAS) {
    TN *source = Expand_Leaf_Expression(WN_kid0(value), formals, depth + 1, ops, values, frame);
    return Expand_Framed_Bit_Transfer(source, type, *frame, ops);
  }
  if (frame != NULL && Is_Global_Data_Address(value) && type == Pointer_type &&
      TY_kind(WN_ty(value)) == KIND_POINTER) {
    return Expand_Framed_Data_Address(value, 0, TY_pointed(WN_ty(value)), ops);
  }
  if (frame != NULL && WN_operator(value) == OPR_LDA && WN_field_id(value) == 0) {
    const bool incoming = WN_st(value) == FP_Sym;
    const RV64_Fixed_Homes::const_iterator home = frame->objects.find(WN_st_idx(value));
    if (incoming || home != frame->objects.end()) {
      const INT64 offset = (incoming ? frame->size : home->second) + WN_lda_offset(value);
      if (offset < 0 || !ISA_LC_Value_In_Class(offset, LC_simm12)) {
        Reject_Leaf("RV64 fixed frame address exceeds the immediate range");
      }
      TN *address = Build_TN_Of_Mtype(Pointer_Mtype);
      Build_OP(TOP_addi, address, SP_TN, Gen_Literal_TN(offset, 4), ops);
      return address;
    }
  }
  if (frame != NULL && real && WN_operator(value) == OPR_CONST) {
    const TCON &constant = ST_tcon_val(WN_st(value));
    const bool single = type == MTYPE_F4;
    TN *bits = Build_TN_Of_Mtype(single ? MTYPE_U4 : MTYPE_U8);
    Expand_Framed_Constant(bits, single ? INT64(INT32(TCON_uval(constant))) : TCON_i0(constant), ops);
    return Expand_Framed_Bit_Transfer(bits, type, *frame, ops);
  }
  if (frame != NULL && !real) {
    if (TN *bits = Expand_Framed_Integer_Bits(value, formals, depth, ops, *frame)) {
      return bits;
    }
  }
  const bool halfword = (type == MTYPE_U4 || type == MTYPE_U8) && desc == MTYPE_U2;
  // Shared lowering can express argument extension directly in the load's
  // result type. Choose the signed or unsigned load from the descriptor.
  const bool extends_to_xlen = (type == MTYPE_I8 || type == MTYPE_U8) &&
                               MTYPE_byte_size(desc) < MTYPE_byte_size(type);
  const bool integer_load = frame != NULL && CFG_Integer_Type(desc) &&
                            (type == Mtype_comparison(desc) || extends_to_xlen);
  if (WN_operator(value) == OPR_ILOAD &&
      (halfword || integer_load || (real && desc == type))) {
    const TY_IDX address_type = WN_load_addr_ty(value);
    const WN_OFFSET offset = WN_load_offset(value);
    const WN *address = WN_kid0(value);
    const bool global = frame != NULL && WN_field_id(value) == 0 && Is_Global_Data_Address(address);
    const WN_OFFSET displacement = global ? 0 : offset;
    const bool volatile_load = WN_Is_Volatile_Mem(value);
    const bool volatile_global_halfword = global && halfword &&
        TY_kind(address_type) == KIND_POINTER && TY_kind(TY_pointed(address_type)) == KIND_SCALAR;
    if (TY_kind(address_type) != KIND_POINTER || WN_rtype(address) != Pointer_type ||
        (WN_field_id(value) != 0 && desc != MTYPE_U2) ||
        (volatile_load && !volatile_global_halfword) ||
        !ISA_LC_Value_In_Class(displacement, LC_simm12)) {
      Reject_Leaf("RV64 CG requires a supported scalar load with an encodable offset");
    }
    Check_Aligned_Scalar_Access(address_type, desc, displacement, WN_field_id(value), volatile_load);
    TN *base = global ? Expand_Framed_Data_Address(address, offset, TY_pointed(address_type), ops)
                      : Expand_Leaf_Expression(address, formals, depth + 1, ops, values, frame);
    TN *slot = Gen_Literal_TN(displacement, 4);
    if (integer_load && !halfword) {
      TN *result = Build_TN_Of_Mtype(type);
      Build_OP(Atomic_Load_TOP(desc), result, base, slot, ops);
      return result;
    }
    TN *result = Convert_WHIRL_Binary_To_OPs(value, base, slot, NULL, ops);
    if (volatile_load)
      Set_OP_volatile(OPS_last(ops));
    return result;
  }
  if (!real && !word && type != MTYPE_I8 && type != MTYPE_U8) {
    Reject_Leaf("RV64 CG cannot allocate this scalar expression in a leaf block");
  }
  if (WN_operator(value) == OPR_LDID) {
    if (frame != NULL) {
      return Expand_Framed_Read(value, *frame, ops);
    }
    const ST *symbol = WN_st(value);
    if (real && ST_class(symbol) == CLASS_VAR &&
        RV64_Complex_Enabled(TY_mtype(ST_type(symbol)))) {
      const WN_OFFSET offset = WN_load_offset(value);
      const INT size = MTYPE_byte_size(type);
      if (WN_desc(value) == type && WN_field_id(value) == 0 &&
          type == Mtype_complex_to_real(TY_mtype(ST_type(symbol)))) {
        for (std::vector<RV64_Formal>::const_iterator it = formals.bindings.begin();
             it != formals.bindings.end(); ++it) {
          const RV64_Formal &formal = *it;
          if (formal.symbol == WN_st_idx(value) && formal.second_preg != 0 &&
              (offset == 0 || offset == size)) {
            return Bound_Preg_TN(offset == 0 ? formal.preg : formal.second_preg, size);
          }
        }
      }
      Reject_Leaf("RV64 CG requires a bound complex formal component");
    }
    if (values != NULL && ST_class(WN_st(value)) == CLASS_PREG &&
        !Preg_Is_Dedicated(WN_load_offset(value))) {
      const RV64_Leaf_Values::const_iterator found = values->find(WN_load_offset(value));
      if (found == values->end() || WN_desc(value) != type || WN_field_id(value) != 0 ||
          TN_size(found->second) != MTYPE_byte_size(type) ||
          (TN_register_class(found->second) == ISA_REGISTER_CLASS_float) != real) {
        Reject_Leaf("RV64 CG requires a defined scalar temporary of the lowered type");
      }
      return found->second;
    }
    if (type == Pointer_type && WN_desc(value) == type && WN_field_id(value) == 0 &&
        ST_class(WN_st(value)) == CLASS_PREG &&
        WN_load_offset(value) == Thread_Pointer_Preg_Offset) {
      return Bound_Preg_TN(Thread_Pointer_Preg_Offset);
    }
    const RV64_Formal &formal = formals.bindings[Formal_Index(value, formals, type, type)];
    if (formal.reg == NULL) {
      Reject_Leaf("RV64 CG scalar expression requires a register formal");
    }
    return Bound_Preg_TN(formal.preg, MTYPE_byte_size(type));
  }
  if (!real && WN_operator(value) == OPR_INTCONST &&
      ISA_LC_Value_In_Class(WN_const_val(value), LC_simm12)) {
    TN *result = Build_TN_Of_Mtype(type);
    Build_OP(TOP_addi, result, Zero_TN, Gen_Literal_TN(WN_const_val(value), 4), ops);
    return result;
  }
  const OPCODE opcode = WN_opcode(value);
  const OPERATOR op = OPCODE_operator(opcode);
  const bool fp_compare = OPCODE_is_compare(opcode) && desc == MTYPE_F4 &&
      (frame != NULL ? RV64_Real_Registers_Enabled(desc) : RV64_LP64D_Real(desc));
  const bool supported = real || fp_compare ? RV64_Floating_Binary_TOP(opcode) != TOP_UNDEFINED
      : word ? op == OPR_DIV || op == OPR_REM : Select_Binary_TOP(op, type) != TOP_UNDEFINED;
  if (!supported) {
    Reject_Leaf("RV64 CG requires an admitted scalar arithmetic or comparison expression");
  }
  const TYPE_ID operand_type = fp_compare ? desc : type;
  if ((real || word || fp_compare) &&
      (WN_rtype(WN_kid0(value)) != operand_type || WN_rtype(WN_kid1(value)) != operand_type)) {
    Reject_Leaf("RV64 CG requires the declared scalar operand types");
  }
  TN *first = Expand_Leaf_Expression(WN_kid0(value), formals, depth + 1, ops, values, frame);
  TN *second = Expand_Leaf_Expression(WN_kid1(value), formals, depth + 1, ops, values, frame);
  return Convert_WHIRL_Binary_To_OPs(value, first, second, NULL, ops);
}

// Expand integer arithmetic and bit operations in the scalar frame.
// Index arithmetic and packed binary16 values use the tree's declared widths.
static TN *Expand_Framed_Integer_Bits(const WN *value, const RV64_Formals &formals,
                                      unsigned depth, OPS *ops, const RV64_Call_Frame &frame)
{
  const TYPE_ID type = WN_rtype(value);
  const OPERATOR op = WN_operator(value);
  const bool word = type == MTYPE_U4 || type == MTYPE_I4;
  if (!word && type != MTYPE_U8 && type != MTYPE_I8) {
    return NULL;
  }
  if (op == OPR_INTCONST) {
    const INT64 literal = word ? INT64(INT32(WN_const_val(value))) : WN_const_val(value);
    TN *result = Build_TN_Of_Mtype(type);
    Expand_Framed_Constant(result, literal, ops);
    return result;
  }
  if (op == OPR_CVT || op == OPR_CVTL) {
    const TYPE_ID from = WN_rtype(WN_kid0(value));
    if (!MTYPE_is_integral(from)) {
      return NULL;
    }
    const INT bits = op == OPR_CVTL ? WN_cvtl_bits(value) : MTYPE_bit_size(from);
    TN *input = Expand_Leaf_Expression(WN_kid0(value), formals, depth + 1, ops, NULL, &frame);
    TN *result = Build_TN_Of_Mtype(type);
    if (op == OPR_CVT && (word || MTYPE_signed(from))) {
      Build_OP(word || bits == 32 ? TOP_addiw : TOP_addi,
               result, input, Gen_Literal_TN(0, 4), ops);
    } else if (bits > 0 && bits < 64) {
      TN *shift = Gen_Literal_TN(64 - bits, 4);
      Build_OP(TOP_slli, result, input, shift, ops);
      Build_OP(MTYPE_signed(type) ? TOP_srai : TOP_srli, result, result, shift, ops);
    } else {
      Build_OP(TOP_addi, result, input, Gen_Literal_TN(0, 4), ops);
    }
    return result;
  }
  TOP top;
  switch (op) {
    case OPR_ADD:
    case OPR_SUB:
      if (!word)
        return NULL;
      top = op == OPR_ADD ? TOP_addw : TOP_subw;
      break;
    case OPR_MPY: top = word ? TOP_mulw : TOP_mul; break;
    case OPR_BIOR: top = TOP_or; break;
    case OPR_BXOR: top = TOP_xor; break;
    case OPR_BAND: top = TOP_and; break;
    case OPR_SHL: top = word ? TOP_sllw : TOP_sll; break;
    case OPR_LSHR: top = word ? TOP_srlw : TOP_srl; break;
    default: return NULL;
  }
  TN *left = Expand_Leaf_Expression(WN_kid0(value), formals, depth + 1, ops, NULL, &frame);
  TN *right = Expand_Leaf_Expression(WN_kid1(value), formals, depth + 1, ops, NULL, &frame);
  TN *result = Build_TN_Of_Mtype(type);
  Build_OP(top, result, left, right, ops);
  return result;
}

// Initialize shared CG state and allocate a block owned by the current PU.
static BB *Begin_Leaf_Block()
{
  static bool registers_initialized;
  if (!registers_initialized) {
    REGISTER_Begin();
    Init_Dedicated_TNs();
    CGTARG_Initialize();
    registers_initialized = true;
  }
  CG_opt_level = 0;
  CG_localize_tns = TRUE;
  BB_PU_Initialize();
  Init_TNs_For_PU();
  Init_TNs_For_REGION();
  TN_MAP_Init();
  OP_MAP_Init();
  Init_CG_Expand();

  return Gen_BB();
}

// Emit a local JAL after the caller has checked the procedure's size.
static void Emit_Local_Jump(const char *target, const char *zero)
{
  const char *results[] = {zero};
  const char *destination[] = {target};
  Emit_Selected(TOP_jal, results, destination);
}

// Invert the relation to skip a single JAL. The branch itself stays in range,
// while the caller ensures that the forward or backward JAL also fits.
static void Emit_Local_Conditional_Jump(TOP inverse, const char *first, const char *second,
                                        const char *target, const char *zero)
{
  char fallthrough[48];
  snprintf(fallthrough, sizeof(fallthrough), ".Lrv64_opt_skip_%u", next_local_label++);
  const char *compare[] = {first, second, fallthrough};
  Emit_Selected(inverse, NULL, compare);
  Emit_Local_Jump(target, zero);
  fprintf(assembly_stream, "%s:\n", fallthrough);
}

// Transfer operations to the block, allocate registers, optionally schedule,
// print using the requested encoding mode, and release the block storage.
// Preserve externally live ABI registers when emitting part of a non-leaf PU.
// A local target consumes the final allocated inverse branch and its sources.
static void Emit_Leaf_Block(BB *bb, OPS *ops, bool schedule, bool compressed = false,
                            bool preserve_abi_registers = false, const char *local_target = NULL)
{
  BB_Append_Ops(bb, ops);
  LRA_Allocate_Leaf_BB(bb, preserve_abi_registers);
  if (schedule && Opt_Level >= 2 && LOCS_Enable_Scheduling && LOCS_POST_Enable_Scheduling) {
    HB_Schedule scheduler;
    scheduler.Init(bb, HBS_CRITICAL_PATH, INT32_MAX, NULL, NULL);
    scheduler.Schedule_BB(bb, NULL, 1);
    FmtAssert(OP_code(BB_last_op(bb)) == TOP_jalr, ("RV64 scheduler moved the terminal return"));
    if (Get_Trace(TP_SCHED, 1)) {
      fprintf(TFile, "RV64 allocated leaf schedule for BB:%d\n", BB_id(bb));
      OP *scheduled;
      FOR_ALL_BB_OPs_FWD(bb, scheduled) {
        fprintf(TFile, "  cycle %d %s\n", OP_scycle(scheduled), TOP_Name(OP_code(scheduled)));
      }
    }
  }
  OP *op;
  FOR_ALL_BB_OPs_FWD(bb, op) {
    if (local_target != NULL && op == BB_last_op(bb)) {
      Is_True(OP_cond(op) && OP_opnds(op) == 3, ("invalid RV64 framed branch"));
      Emit_Local_Conditional_Jump(OP_code(op), Allocated_Register(OP_opnd(op, 0)),
                                 Allocated_Register(OP_opnd(op, 1)), local_target,
                                 Allocated_Register(Zero_TN));
    } else {
      Emit_Allocated_OP(op, compressed);
    }
  }
  OP_MAP_Finish();
  Free_BB_Memory();
}

// Expand an integer expression into shared CG operations and return its value.
static void Emit_Shared_Integer_Return(const WN *value, const RV64_Formals &formals)
{
  BB *bb = Begin_Leaf_Block();
  OPS ops = OPS_EMPTY;
  TN *expression = Expand_Leaf_Expression(value, formals, 0, &ops);
  TN *result = Bound_Preg_TN(First_Int_Preg_Return_Offset);
  Build_OP(TOP_addi, result, expression, Gen_Literal_TN(0, 4), &ops);
  Set_OP_copy(OPS_last(&ops));
  Exp_Return(RA_TN, &ops);
  Emit_Leaf_Block(bb, &ops, true);
}

// Emit the return for a leaf whose caller verified a sole terminal RETURN.
// Leave the result register alone and allocate the return through shared CG.
static void Emit_Shared_Leaf_Return(const char *kind)
{
  BB *bb = Begin_Leaf_Block();
  OPS ops = OPS_EMPTY;
  Exp_Return(RA_TN, &ops);
  if (Get_Trace(TP_CGEXP, 2)) {
    fprintf(TFile, "RV64 shared %s: RETURN -> %s\n", kind, TOP_Name(OP_code(OPS_last(&ops))));
  }
  Emit_Leaf_Block(bb, &ops, false);
}

// The shared address scratch is free across an LP64D literal return.
static const char *Leaf_Scratch_Register();

// Materialize an exact FPR literal through a caller-saved GPR. The final
// assembler move copies the bits, including the upper bits of a NaN box.
static void Emit_Floating_Bit_Literal(INT64 bits, const char *zero, const char *return_address)
{
  const char *scratch = Leaf_Scratch_Register();
  const char *result = ABI_PROPERTY_Reg_Name(ISA_REGISTER_CLASS_float,
                                            First_Float_Preg_Return_Offset - Float_Preg_Min_Offset);
  Emit_Constant(scratch, zero, bits);
  // This terminal bitcast has no generated TOP in the RV64 scalar table.
  fprintf(assembly_stream, " fmv.d.x %s,%s\n", result, scratch);
  Emit_Immediate(TOP_jalr, zero, return_address, 0);
}

// Return exact F8 literal bits, including a bitcast folded by shared
// lowering, or use shared allocation for the register expression.
static void Emit_Shared_Floating_Return(const WN *body, TYPE_ID type,
                                        const RV64_Formals &formals,
                                        const char *zero, const char *return_address)
{
  const WN *next;
  const WN *value = Return_Value(body, type, next);
  if (next != NULL) {
    Reject_Leaf("RV64 LP64D CG requires the return to end the leaf");
  }
  if (type == MTYPE_F8 && WN_operator(value) == OPR_CONST) {
    Emit_Floating_Bit_Literal(TCON_i0(ST_tcon_val(WN_st(value))), zero, return_address);
    return;
  }
  if (type == MTYPE_F8 && WN_operator(value) == OPR_TAS) {
    const WN *bits = WN_kid0(value);
    if (WN_operator(bits) == OPR_INTCONST && WN_rtype(bits) == MTYPE_U8) {
      Emit_Floating_Bit_Literal(WN_const_val(bits), zero, return_address);
      return;
    }
  }
  BB *bb = Begin_Leaf_Block();
  OPS ops = OPS_EMPTY;
  TN *expression = Expand_Leaf_Expression(value, formals, 0, &ops);
  TN *result = Bound_Preg_TN(First_Float_Preg_Return_Offset, MTYPE_byte_size(type));
  Build_OP(type == MTYPE_F4 ? TOP_fsgnj_s : TOP_fsgnj_d, result, expression, expression, &ops);
  Set_OP_copy(OPS_last(&ops));
  Exp_Return(RA_TN, &ops);
  Emit_Leaf_Block(bb, &ops, false, rv64_compressed);
}

// Evaluate an argument-only F/D tree in caller-saved temporaries. LP64
// carries each input in its GPR as raw bits. The right subtree owns only the
// registers after its left sibling's result.
static const char *Emit_LP64_Real_Expression(const WN *value, const RV64_Formals &formals,
                                            unsigned slot)
{
  static const char *const scratch[] = {"ft0", "ft1", "ft2", "ft3", "ft4", "ft5", "ft6", "ft7"};
  const TYPE_ID type = WN_rtype(value);
  if (slot >= sizeof(scratch) / sizeof(scratch[0]) || !RV64_Real_Registers_Enabled(type)) {
    Reject_Leaf("RV64 LP64 CG cannot evaluate this scalar real expression");
  }
  const char *dest = scratch[slot];
  if (WN_operator(value) == OPR_LDID) {
    const INT index = Formal_Index(value, formals, type, type);
    const char *source = formals.bindings[index].reg;
    if (source == NULL) {
      Reject_Leaf("RV64 LP64 real leaf requires an argument in a GPR");
    }
    // The W form boxes F4 when building an internal FPR operand.
    fprintf(assembly_stream, " %s %s,%s\n", type == MTYPE_F4 ? "fmv.w.x" : "fmv.d.x", dest, source);
    return dest;
  }
  const TOP top = RV64_Floating_Binary_TOP(WN_opcode(value));
  if (top == TOP_UNDEFINED || WN_rtype(WN_kid0(value)) != type ||
      WN_rtype(WN_kid1(value)) != type) {
    Reject_Leaf("RV64 LP64 CG requires a same-width floating-point operation");
  }
  const char *left = Emit_LP64_Real_Expression(WN_kid0(value), formals, slot);
  const char *right = Emit_LP64_Real_Expression(WN_kid1(value), formals, slot + 1);
  Emit_Instruction(top, dest, left, right);
  return dest;
}

// Perform hardware arithmetic locally and return the bit payload in a0.
static void Emit_LP64_Real_Return(const WN *body, TYPE_ID type, const RV64_Formals &formals,
                                  const char *result, const char *zero, const char *return_address)
{
  const WN *next;
  const WN *value = Return_Value(body, type, next);
  if (next != NULL) {
    Reject_Leaf("RV64 LP64 CG requires the real return to end the leaf");
  }
  const char *fp_value = Emit_LP64_Real_Expression(value, formals, 0);
  fprintf(assembly_stream, " %s %s,%s\n", type == MTYPE_F4 ? "fmv.x.w" : "fmv.x.d", result, fp_value);
  Emit_Immediate(TOP_jalr, zero, return_address, 0);
}

// Clear the ABI sign extension after reading or computing a U32 value.
static void Emit_U32_Zero_Extension(const char *result, const char *input)
{
  Emit_Immediate(TOP_slli, result, input, 32);
  Emit_Immediate(TOP_srli, result, result, 32);
}

// Emit an admitted expression in the ABI result register. The integer ABI
// sign-extends a 32-bit result to XLEN for both signed and unsigned types.
// An explicit U4-to-U8 conversion after a shift instead clears the upper bits.
static void Emit_Scalar_Return(const WN *value, const RV64_Formals &formals,
                               const char *result, const char *zero, const char *return_address)
{
  const OPERATOR op = WN_operator(value);
  const TYPE_ID mtype = WN_rtype(value);
  const TOP binary = formals.count == 2 ? Select_Binary_TOP(op, mtype) : TOP_UNDEFINED;
  if (binary != TOP_UNDEFINED) {
    if (Opt_Level >= 1 || WN_opcode(value) == OPC_U8ADD ||
        WN_operator(WN_kid0(value)) != OPR_LDID || WN_operator(WN_kid1(value)) != OPR_LDID) {
      Emit_Shared_Integer_Return(value, formals);
      return;
    }
    const char *left = Formal_Register(WN_kid0(value), formals, mtype, mtype);
    const char *right = Formal_Register(WN_kid1(value), formals, mtype, mtype);
    Emit_Instruction(binary, result, left, right);
  } else if (formals.count == 1 && mtype == MTYPE_U8 && op == OPR_ADD &&
             WN_operator(WN_kid1(value)) == OPR_INTCONST &&
             WN_rtype(WN_kid1(value)) == MTYPE_U8) {
    const INT64 immediate = WN_const_val(WN_kid1(value));
    if (!ISA_LC_Value_In_Class(immediate, LC_simm12)) {
      Reject_Leaf("RV64 CG requires a signed 12-bit immediate for this scalar add");
    }
    const char *input = Formal_Register(WN_kid0(value), formals, MTYPE_U8, MTYPE_U8);
    Emit_Immediate(TOP_addi, result, input, immediate);
  } else if (formals.count == 1 && op == OPR_LDID && mtype == MTYPE_U8 &&
             WN_desc(value) == MTYPE_U4) {
    // LP64 passes U32 with a sign-extended upper half. Recover its U64 value.
    const char *input = Formal_Register(value, formals, MTYPE_U8, MTYPE_U4);
    Emit_U32_Zero_Extension(result, input);
  } else if (formals.count == 1 && op == OPR_CVT && mtype == MTYPE_U8 &&
             WN_desc(value) == MTYPE_U4 && WN_operator(WN_kid0(value)) == OPR_LSHR) {
    const WN *shift = WN_kid0(value);
    const WN *count = WN_kid1(shift);
    if (WN_rtype(shift) != MTYPE_U4 || WN_operator(count) != OPR_INTCONST ||
        !ISA_LC_Value_In_Class(WN_const_val(count), LC_uimm5)) {
      Reject_Leaf("RV64 CG requires a 32-bit logical right shift with a 5-bit count");
    }
    const char *input = Formal_Register(WN_kid0(shift), formals, MTYPE_U4, MTYPE_U4);
    // Shift only the low word, then implement the WHIRL conversion to U8.
    Emit_Immediate(TOP_srliw, result, input, WN_const_val(count));
    Emit_U32_Zero_Extension(result, result);
  } else if ((mtype == MTYPE_I8 || mtype == MTYPE_U8) &&
             op == OPR_LDID && WN_desc(value) == mtype) {
    Emit_Shared_Integer_Return(value, formals);
    return;
  } else if (formals.count == 0 && op == OPR_INTCONST) {
    INT64 literal = WN_const_val(value);
    if (mtype == MTYPE_I4 || mtype == MTYPE_U4) {
      literal = INT32(literal);
    }
    Emit_Constant(result, zero, literal);
  } else {
    Reject_Leaf("RV64 CG requires a supported scalar return expression");
  }
  Emit_Immediate(TOP_jalr, zero, return_address, 0);
}

static const INT RV64_INSTRUCTION_BYTES = 4;

// Validate and size the straight-line fallthrough, optionally emitting it.
// An admitted update is a nonvolatile U8 add into the first formal's register.
// The block ends in a return of a U8 constant or an incoming U8 formal.
static INT64 Conditional_Fallthrough(const WN *stmt, const RV64_Formals &formals,
                                     const char *result, const char *zero,
                                     const char *return_address, const WN *&label, bool emit)
{
  INT64 instructions = 0;
  while (stmt != NULL && WN_operator(stmt) == OPR_STID &&
         WN_st_idx(stmt) == formals.bindings[0].symbol) {
    const WN *add = WN_kid0(stmt);
    if (WN_desc(stmt) != MTYPE_U8 || WN_store_offset(stmt) != 0 || WN_field_id(stmt) != 0 ||
        TY_is_volatile(WN_ty(stmt)) || WN_operator(add) != OPR_ADD || WN_rtype(add) != MTYPE_U8 ||
        WN_operator(WN_kid1(add)) != OPR_INTCONST || WN_rtype(WN_kid1(add)) != MTYPE_U8) {
      Reject_Leaf("RV64 CG branch fallthrough requires U8 formal constant updates");
    }
    const WN *input = WN_kid0(add);
    const char *reg = Formal_Register(input, formals, MTYPE_U8, MTYPE_U8);
    if (WN_st_idx(input) != formals.bindings[0].symbol) {
      Reject_Leaf("RV64 CG branch update must read the formal it writes");
    }
    const INT64 immediate = WN_const_val(WN_kid1(add));
    if (ISA_LC_Value_In_Class(immediate, LC_simm12)) {
      if (emit) {
        Emit_Immediate(TOP_addi, reg, reg, immediate);
      }
    } else {
      const char *scratch = Leaf_Scratch_Register();
      instructions += Emit_Constant(scratch, zero, immediate, emit);
      if (emit) {
        Emit_Instruction(TOP_add, reg, reg, scratch);
      }
    }
    ++instructions;
    stmt = WN_next(stmt);
  }
  const WN *value = Return_Value(stmt, MTYPE_U8, label);
  if (WN_operator(value) == OPR_INTCONST) {
    instructions += Emit_Constant(result, zero, WN_const_val(value), emit);
  } else {
    const char *reg = Formal_Register(value, formals, MTYPE_U8, MTYPE_U8);
    if (strcmp(reg, result) != 0) {
      if (emit) {
        Emit_Immediate(TOP_addi, result, reg, 0);
      }
      ++instructions;
    }
  }
  if (emit) {
    Emit_Immediate(TOP_jalr, zero, return_address, 0);
  }
  return (instructions + 1) * RV64_INSTRUCTION_BYTES;
}

// Emit a conditional transfer over the fallthrough and a terminal constant
// return at its target. Invert the comparison and use JAL when B-type reach
// is insufficient. Reject targets beyond JAL reach before emitting the body.
static void Emit_Conditional_Return(const WN *branch, const RV64_Formals &formals,
                                    const char *result, const char *zero,
                                    const char *return_address)
{
  const WN *test = WN_kid0(branch);
  const TYPE_ID desc = WN_desc(test);
  if (formals.count != 2 || WN_operator(test) != OPR_LT || WN_rtype(test) != MTYPE_I4 ||
      (desc != MTYPE_I8 && desc != MTYPE_U8)) {
    Reject_Leaf("RV64 CG requires a signed or unsigned 64-bit less-than branch");
  }
  const WN *label;
  const INT64 fallthrough_bytes = Conditional_Fallthrough(WN_next(branch), formals,
                                                          result, zero, return_address,
                                                          label, false);
  if (label == NULL || WN_operator(label) != OPR_LABEL ||
      WN_label_number(label) != WN_label_number(branch)) {
    Reject_Leaf("RV64 CG requires a branch to the second terminal return");
  }
  const WN *next;
  const WN *taken = Return_Value(WN_next(label), MTYPE_U8, next);
  if (next != NULL || WN_operator(taken) != OPR_INTCONST) {
    Reject_Leaf("RV64 CG requires a terminal U8 constant return at the branch target");
  }
  // The entry's alignment precedes both PCs. The span has no padding or
  // compressed instructions. With the long form, JAL is one instruction
  // later than the branch and the target also moves by one instruction.
  const INT64 displacement = RV64_INSTRUCTION_BYTES + fallthrough_bytes;
  const bool near = ISA_LC_Value_In_Class(displacement, LC_pcrel13);
  if (!near && !ISA_LC_Value_In_Class(displacement, LC_pcrel21)) {
    char diagnostic[128];
    snprintf(diagnostic, sizeof(diagnostic),
             "RV64 CG conditional target is %lld bytes from JAL and outside its range",
             static_cast<long long>(displacement));
    Reject_Leaf(diagnostic);
  }
  const bool branch_when_true = WN_operator(branch) == OPR_TRUEBR;
  const bool when_true = near ? branch_when_true : !branch_when_true;
  const TOP opcode = desc == MTYPE_I8 ? (when_true ? TOP_blt : TOP_bge)
                                     : (when_true ? TOP_bltu : TOP_bgeu);
  char target[32];
  snprintf(target, sizeof(target), ".Lrv64_leaf_%u", next_local_label++);
  char skip[32];
  if (!near) {
    snprintf(skip, sizeof(skip), ".Lrv64_leaf_%u", next_local_label++);
  }
  const char *operands[] = {
    Formal_Register(WN_kid0(test), formals, desc, desc),
    Formal_Register(WN_kid1(test), formals, desc, desc),
    near ? target : skip
  };
  Emit_Selected(opcode, NULL, operands);
  if (!near) {
    const char *results[] = {zero};
    const char *jump[] = {target};
    Emit_Selected(TOP_jal, results, jump);
    fprintf(assembly_stream, "%s:\n", skip);
  }
  Conditional_Fallthrough(WN_next(branch), formals, result, zero, return_address, label, true);
  fprintf(assembly_stream, "%s:\n", target);
  Emit_Constant(result, zero, WN_const_val(taken));
  Emit_Immediate(TOP_jalr, zero, return_address, 0);
}

// Confirm the selected temporary GPR is disjoint from LP64 inputs and results.
static const char *Leaf_Temporary_Register(INT scratch_reg)
{
  const ISA_REGISTER_CLASS gpr = ISA_REGISTER_CLASS_integer;
  FmtAssert(ABI_PROPERTY_Is_allocatable(gpr, scratch_reg) &&
            ABI_PROPERTY_Is_caller(gpr, scratch_reg) &&
            !ABI_PROPERTY_Is_func_arg(gpr, scratch_reg) &&
            !ABI_PROPERTY_Is_func_val(gpr, scratch_reg),
            ("invalid RV64 leaf scratch register"));
  return ABI_PROPERTY_Reg_Name(gpr, scratch_reg);
}

// Address legalization owns t0, independently of expression temporaries.
static const char *Leaf_Scratch_Register()
{
  return Leaf_Temporary_Register(5);
}

// Match a typed address read to the original formal or a verified WOPT copy.
static bool Matches_Address_Formal(const WN *base, TY_IDX address_type, const RV64_Formal &formal)
{
  return address_type == formal.type && TY_kind(address_type) == KIND_POINTER &&
         WN_operator(base) == OPR_LDID && WN_rtype(base) == Pointer_type &&
         WN_desc(base) == Pointer_type && WN_field_id(base) == 0 &&
         WN_ty(base) == address_type && Matches_Entry_Formal(base, formal);
}

// Verify the first formal for the existing single-address leaf paths.
static const char *Memory_Address_Formal(const WN *base, TY_IDX address_type,
                                         const RV64_Formals &formals)
{
  if (!Matches_Address_Formal(base, address_type, formals.bindings[0])) {
    Reject_Leaf("RV64 CG requires a direct typed address formal");
  }
  return formals.bindings[0].reg;
}

// Verify the declared scalar or pointer object, or aligned halfword field.
static void Check_Aligned_Scalar_Access(TY_IDX address_type, TYPE_ID desc, WN_OFFSET offset,
                                        UINT field_id, bool allow_volatile)
{
  const TY_IDX object = TY_pointed(address_type);
  if (desc == MTYPE_U2 && Is_Aligned_Halfword_Field(object, offset, field_id))
    return;
  const INT width = MTYPE_byte_size(desc);
  if ((TY_kind(object) != KIND_SCALAR && TY_kind(object) != KIND_POINTER) ||
      TY_mtype(object) != desc || (TY_is_volatile(object) && !allow_volatile) ||
      TY_size(object) != width || TY_align(object) < width || offset % width != 0) {
    Reject_Leaf("RV64 CG requires a naturally aligned scalar memory access");
  }
}

// Resolve naturally aligned accesses in the existing single-address paths.
static const char *Memory_Base(const WN *base, TY_IDX address_type, TYPE_ID desc,
                                WN_OFFSET offset, const RV64_Formals &formals)
{
  const char *reg = Memory_Address_Formal(base, address_type, formals);
  Check_Aligned_Scalar_Access(address_type, desc, offset);
  return reg;
}

// Locate a store's typed destination among the entry register formals.
static const RV64_Formal *Find_Store_Address_Formal(const WN *store, const RV64_Formals &formals)
{
  for (INT index = 0; index < formals.count; ++index) {
    const RV64_Formal &formal = formals.bindings[index];
    if (formal.reg != NULL && Matches_Address_Formal(WN_kid1(store), WN_ty(store), formal)) {
      return &formal;
    }
  }
  return NULL;
}

// Shared complex lowering materializes both components in virtual PREGs
// before storing either. Accept scalar temporary definitions in the leaf.
static bool Is_Leaf_Temporary(const WN *stmt)
{
  return WN_operator(stmt) == OPR_STID && WN_field_id(stmt) == 0 &&
         ST_class(WN_st(stmt)) == CLASS_PREG && WN_store_offset(stmt) > 0 &&
         !Preg_Is_Dedicated(WN_store_offset(stmt)) &&
         (WN_desc(stmt) == Pointer_type || RV64_LP64D_Real(WN_desc(stmt))) &&
         WN_desc(stmt) == WN_rtype(WN_kid0(stmt));
}

// Preserve scalar bits when a lowered value moves between its TN and a PREG.
static void Append_Leaf_Copy(TYPE_ID type, TN *target, TN *source, OPS *ops)
{
  if (RV64_Real_Registers_Enabled(type)) {
    Build_OP(type == MTYPE_F4 ? TOP_fsgnj_s : TOP_fsgnj_d, target, source, source, ops);
  } else {
    Build_OP(TOP_addi, target, source, Gen_Literal_TN(0, 4), ops);
  }
  Set_OP_copy(OPS_last(ops));
}

// Snapshot an ABI register read before subsequent explicit PREG writes.
static void Bind_Leaf_Temporary(const WN *stmt, const RV64_Formals &formals,
                                RV64_Leaf_Values &values, OPS *ops)
{
  const TYPE_ID type = WN_desc(stmt);
  TN *value = Expand_Leaf_Expression(WN_kid0(stmt), formals, 0, ops, &values);
  if (TN_is_dedicated(value)) {
    TN *saved = Build_TN_Of_Mtype(type);
    Append_Leaf_Copy(type, saved, value, ops);
    value = saved;
  }
  values[WN_store_offset(stmt)] = value;
}

// Read both physical result pieces after the shared complex store splitter.
// Allocate the scalar expression and the native ABI moves in the same block.
static void Emit_Complex_Register_Return(const WN *body, TY_IDX type, const RV64_Formals &formals)
{
  BB *bb = Begin_Leaf_Block();
  OPS ops = OPS_EMPTY;
  RV64_Leaf_Values values;
  while (body != NULL && Is_Leaf_Temporary(body)) {
    Bind_Leaf_Temporary(body, formals, values, &ops);
    body = WN_next(body);
  }
  const RETURN_INFO info = Get_Return_Info(type, No_Simulated);
  FmtAssert(RETURN_INFO_count(info) == 2, ("RV64 complex return requires two ABI locations"));
  for (INT index = 0; index < RETURN_INFO_count(info); ++index) {
    const TYPE_ID component = RETURN_INFO_mtype(info, index);
    const PREG_NUM preg = RETURN_INFO_preg(info, index);
    if (body == NULL || WN_operator(body) != OPR_STID || WN_desc(body) != component ||
        ST_class(WN_st(body)) != CLASS_PREG || WN_store_offset(body) != preg ||
        WN_field_id(body) != 0 || WN_rtype(WN_kid0(body)) != component) {
      Reject_Leaf("RV64 CG expected both lowered complex result components");
    }
    TN *value = Expand_Leaf_Expression(WN_kid0(body), formals, 0, &ops, &values);
    Append_Leaf_Copy(component, Bound_Preg_TN(preg, MTYPE_byte_size(component)), value, &ops);
    body = WN_next(body);
  }
  if (body == NULL || WN_operator(body) != OPR_RETURN || WN_next(body) != NULL) {
    Reject_Leaf("RV64 CG requires a terminal complex return");
  }
  Exp_Return(RA_TN, &ops);
  Emit_Leaf_Block(bb, &ops, false);
}

// Find the first store after mandatory temporary setup.
static const WN *First_Scalar_Store(const WN *stmt)
{
  while (stmt != NULL && Is_Leaf_Temporary(stmt)) {
    stmt = WN_next(stmt);
  }
  return stmt != NULL && WN_operator(stmt) == OPR_ISTORE ? stmt : NULL;
}

// Expand word stores through register formals and halfword/FP stores through
// scalar addresses. Bind each lowered temporary to its TN and preserve
// the WHIRL order for potentially aliased accesses.
static void Emit_Scalar_Store_Leaf(const WN *stmt, const RV64_Formals &formals)
{
  BB *bb = Begin_Leaf_Block();
  OPS ops = OPS_EMPTY;
  RV64_Leaf_Values values;
  for (; stmt != NULL; stmt = WN_next(stmt)) {
    if (Is_Leaf_Temporary(stmt)) {
      Bind_Leaf_Temporary(stmt, formals, values, &ops);
      continue;
    }
    if (WN_operator(stmt) != OPR_ISTORE) {
      break;
    }
    const WN *value = WN_kid0(stmt);
    const TY_IDX address_type = WN_ty(stmt);
    const WN_OFFSET offset = WN_store_offset(stmt);
    const TYPE_ID desc = WN_desc(stmt);
    const bool word = desc == MTYPE_I4;
    const bool real = RV64_LP64D_Real(desc);
    if ((!word && !real && desc != MTYPE_U2) || WN_rtype(value) != Mtype_comparison(desc) ||
        WN_field_id(stmt) != 0 || !ISA_LC_Value_In_Class(offset, LC_simm12)) {
      Reject_Leaf("RV64 CG requires a supported scalar store with an encodable offset");
    }
    const WN *base = WN_kid1(stmt);
    const RV64_Formal *address_formal = word ? Find_Store_Address_Formal(stmt, formals) : NULL;
    if ((word && address_formal == NULL) || TY_kind(address_type) != KIND_POINTER ||
        WN_rtype(base) != Pointer_type) {
      Reject_Leaf("RV64 CG requires a direct typed address in a register formal");
    }
    if (TY_is_const(TY_pointed(address_type)) || WN_Is_Volatile_Mem(stmt)) {
      Reject_Leaf("RV64 CG requires a writable nonvolatile scalar store destination");
    }
    Check_Aligned_Scalar_Access(address_type, desc, offset);
    TN *source = Expand_Leaf_Expression(value, formals, 0, &ops, &values);
    TN *address = word ? Bound_Preg_TN(address_formal->preg)
                       : Expand_Leaf_Expression(base, formals, 0, &ops, &values);
    Exp_OP3(WN_opcode(stmt), NULL, source, address, Gen_Literal_TN(offset, 4), &ops);
    if (Get_Trace(TP_CGEXP, 2)) {
      fprintf(TFile, "RV64 shared %s store: ISTORE -> %s\n",
              word ? "word" : (real ? "FP" : "halfword"), TOP_Name(OP_code(OPS_last(&ops))));
    }
  }
  if (stmt == NULL || WN_operator(stmt) != OPR_RETURN || WN_next(stmt) != NULL) {
    Reject_Leaf("RV64 CG scalar stores require a terminal void return");
  }
  Exp_Return(RA_TN, &ops);
  Emit_Leaf_Block(bb, &ops, false);
}

// Expand a full-barrier 64-bit fetch-and-update of an aligned U8 through two
// direct LP64 formals. Reject any other shape before constructing CGIR.
static void Emit_Atomic_Update(const WN *call, TYPE_ID result_type,
                               const RV64_Formals &formals)
{
  const bool add = WN_intrinsic(call) == INTRN_FETCH_AND_ADD_I8;
  const TOP top = add ? TOP_amoadd_d_aqrl : TOP_amoxor_d_aqrl;
  if ((!add && WN_intrinsic(call) != INTRN_FETCH_AND_XOR_I8) ||
      !ISA_SUBSET_Member(ISA_SUBSET_Value, top) ||
      result_type != MTYPE_U8 || formals.count != 2 ||
      WN_rtype(call) != MTYPE_U8 ||
      WN_kid_count(call) != 2) {
    Reject_Leaf("RV64 CG requires a U8 atomic fetch-and-update leaf with two formals");
  }
  const WN *address = WN_kid0(call);
  const WN *delta = WN_kid1(call);
  if (WN_operator(address) != OPR_PARM || WN_rtype(address) != Pointer_type ||
      !WN_Parm_By_Value(address) || WN_operator(delta) != OPR_PARM ||
      WN_rtype(delta) != MTYPE_U8 || !WN_Parm_By_Value(delta) ||
      WN_ty(delta) != formals.bindings[1].type) {
    Reject_Leaf("RV64IMA CG requires by-value address and delta parameters");
  }
  Memory_Base(WN_kid0(address), WN_ty(address), MTYPE_U8, 0, formals);
  if (Formal_Index(WN_kid0(delta), formals, MTYPE_U8, MTYPE_U8) != 1) {
    Reject_Leaf("RV64IMA CG requires the delta from the second formal");
  }

  const WN *next;
  const WN *value = Return_Value(WN_next(call), MTYPE_U8, next);
  const PREG_NUM result_preg = First_Int_Preg_Return_Offset;
  if (next != NULL || WN_operator(value) != OPR_LDID || WN_desc(value) != MTYPE_U8 ||
      ST_class(WN_st(value)) != CLASS_PREG || WN_load_offset(value) != result_preg ||
      WN_field_id(value) != 0) {
    Reject_Leaf("RV64IMA CG requires the original memory value as the leaf result");
  }

  BB *bb = Begin_Leaf_Block();
  OPS ops = OPS_EMPTY;
  // The AMO reads the address in a0 before assigning the old memory value to a0.
  Build_OP(top, Bound_Preg_TN(result_preg),
           Bound_Preg_TN(formals.bindings[1].preg), Bound_Preg_TN(formals.bindings[0].preg), &ops);
  Set_OP_volatile(OPS_last(&ops));
  if (Get_Trace(TP_CGEXP, 2)) {
    fprintf(TFile, "RV64 intrinsic expansion: %s\n",
            add ? "FETCH_AND_ADD_I8 -> amoadd.d.aqrl" : "FETCH_AND_XOR_I8 -> amoxor.d.aqrl");
  }
  Exp_Return(RA_TN, &ops);
  Emit_Leaf_Block(bb, &ops, false);
}

// Lower the legacy full memory barrier in a leaf whose result is a small
// integer constant. The volatile OP passes through shared allocation.
static void Emit_Atomic_Fence(const WN *call, TYPE_ID result_type, const RV64_Formals &formals)
{
  if (!ISA_SUBSET_Member(ISA_SUBSET_Value, TOP_fence_rw_rw) || result_type != MTYPE_U8 ||
      formals.count != 0 || WN_rtype(call) != MTYPE_V || WN_kid_count(call) != 0) {
    Reject_Leaf("RV64 CG requires a full-barrier intrinsic with no arguments");
  }
  const WN *next;
  const WN *value = Return_Value(WN_next(call), MTYPE_U8, next);
  if (next != NULL || WN_operator(value) != OPR_INTCONST ||
      !ISA_LC_Value_In_Class(WN_const_val(value), LC_simm12)) {
    Reject_Leaf("RV64 CG requires an immediate return value after this fence");
  }
  BB *bb = Begin_Leaf_Block();
  OPS ops = OPS_EMPTY;
  Build_OP(TOP_fence_rw_rw, &ops);
  Set_OP_volatile(OPS_last(&ops));
  Build_OP(TOP_addi, Bound_Preg_TN(First_Int_Preg_Return_Offset), Zero_TN,
           Gen_Literal_TN(WN_const_val(value), 4), &ops);
  Exp_Return(RA_TN, &ops);
  Emit_Leaf_Block(bb, &ops, false);
}

// Preserve an encodable displacement. For a nearby out-of-range displacement
// split it at an aligned signed-12-bit value. Otherwise materialize the full
// signed offset. Only the temporary register changes in either case.
static INT Legalize_Displacement(const char *&base, INT64 offset, INT width, const char *zero)
{
  if (ISA_LC_Value_In_Class(offset, LC_simm12)) {
    return offset;
  }
  const char *scratch = Leaf_Scratch_Register();
  const INT64 limit = ISA_LC_Max(LC_simm12);
  const INT64 step = offset < 0 ? ISA_LC_Min(LC_simm12) : limit - limit % width;
  const INT64 rest = offset - step;
  if (ISA_LC_Value_In_Class(rest, LC_simm12)) {
    Emit_Immediate(TOP_addi, scratch, base, step);
    base = scratch;
    return rest;
  }
  Emit_Constant(scratch, zero, offset);
  Emit_Instruction(TOP_add, scratch, base, scratch);
  base = scratch;
  return 0;
}

// Map the unsigned WHIRL access descriptor to an RV64 load or store TOP.
static TOP Memory_TOP(TYPE_ID desc, bool store)
{
  switch (desc) {
    case MTYPE_U1: return store ? TOP_sb : TOP_lbu;
    case MTYPE_U2: return store ? TOP_sh : TOP_lhu;
    case MTYPE_U4: return store ? TOP_sw : TOP_lwu;
    case MTYPE_U8: return store ? TOP_sd : TOP_ld;
    default: return TOP_UNDEFINED;
  }
}

// The generated store printer orders operands as value, base and displacement.
static void Emit_Store(TOP opcode, const char *source, const char *base, INT offset)
{
  char literal[16];
  snprintf(literal, sizeof(literal), "%d", offset);
  const char *operands[] = {source, base, literal};
  Emit_Selected(opcode, NULL, operands);
}

// Check that the WHIRL displacement and field ID name the same nonvolatile
// scalar member of the direct record formal. Return whether it is aligned.
static bool Scalar_Field_Is_Aligned(const WN *access, TY_IDX address_type,
                                      WN_OFFSET offset, bool store)
{
  const TY_IDX record = TY_pointed(address_type);
  const TYPE_ID desc = WN_desc(access);
  const INT width = MTYPE_byte_size(desc);
  if (TY_kind(record) != KIND_STRUCT || TY_is_volatile(record) ||
      (store && TY_is_const(record)) ||
      (!store && WN_ty(access) != record) ||
      offset < 0 || static_cast<UINT64>(offset) > UINT32_MAX ||
      TY_size(record) < width || static_cast<UINT64>(offset) > TY_size(record) - width) {
    Reject_Leaf("RV64 CG requires a direct scalar member of the address formal");
  }
  UINT field_id = 0;
  const FLD_HANDLE field = FLD_get_from_offset(record, static_cast<UINT>(offset), field_id);
  if (field.Is_Null() || field_id != WN_field_id(access) ||
      FLD_ofst(field) != static_cast<UINT64>(offset) || FLD_is_bit_field(field)) {
    Reject_Leaf("RV64 CG requires the exact offset of a non-bitfield member");
  }
  const TY_IDX type = FLD_type(field);
  if (TY_kind(type) != KIND_SCALAR || TY_mtype(type) != desc ||
      TY_size(type) != width || TY_is_volatile(type) || (store && TY_is_const(type))) {
    Reject_Leaf("RV64 CG requires a nonvolatile unsigned scalar member");
  }
  return TY_align(record) >= width && offset % width == 0;
}

// Expand a nonvolatile, potentially misaligned field in address order.
// Generic RV64 splits the access into bytes even when unaligned is allowed.
static void Emit_Unaligned_Scalar(const char *base, INT64 offset, INT width,
                                   const char *dest, const char *source, const char *zero)
{
  if (!ISA_LC_Value_In_Class(offset, LC_simm12) ||
      !ISA_LC_Value_In_Class(offset + width - 1, LC_simm12)) {
    const char *address = Leaf_Scratch_Register();
    Emit_Constant(address, zero, offset);
    Emit_Instruction(TOP_add, address, base, address);
    base = address;
    offset = 0;
  }
  const INT first = offset;
  const char *byte = Leaf_Temporary_Register(6);
  if (source != NULL) {
    Emit_Store(TOP_sb, source, base, first);
    for (INT index = 1; index < width; ++index) {
      Emit_Immediate(TOP_srli, byte, source, index * 8);
      Emit_Store(TOP_sb, byte, base, first + index);
    }
    return;
  }
  // The result and incoming address can both be a0.
  const char *assembled = Leaf_Temporary_Register(7);
  Emit_Immediate(TOP_lbu, assembled, base, first);
  for (INT index = 1; index < width; ++index) {
    Emit_Immediate(TOP_lbu, byte, base, first + index);
    Emit_Immediate(TOP_slli, byte, byte, index * 8);
    Emit_Instruction(TOP_or, assembled, assembled, byte);
  }
  Emit_Immediate(TOP_addi, dest, assembled, 0);
}

// Emit a zero-extending scalar load or a store followed by its original
// value. Accesses with insufficient record alignment use byte expansion.
static void Emit_Memory_Leaf(const WN *body, const RV64_Formals &formals,
                              const char *result, const char *zero, const char *return_address)
{
  const bool store = formals.count == 2;
  const WN *next;
  const WN *value = Return_Value(store ? WN_next(body) : body, MTYPE_U8, next);
  const WN *access = store ? body : value;
  const TYPE_ID desc = WN_desc(access);
  const TOP opcode = Memory_TOP(desc, store);
  if (next != NULL || opcode == TOP_UNDEFINED ||
      WN_operator(access) != (store ? OPR_ISTORE : OPR_ILOAD)) {
    Reject_Leaf("RV64 CG requires a single scalar load or store");
  }
  const TY_IDX address_type = store ? WN_ty(access) : WN_load_addr_ty(access);
  const WN_OFFSET offset = store ? WN_store_offset(access) : WN_load_offset(access);
  const WN *address = store ? WN_kid1(access) : WN_kid0(access);
  bool aligned = true;
  const char *base;
  if (WN_field_id(access) != 0) {
    base = Memory_Address_Formal(address, address_type, formals);
    aligned = Scalar_Field_Is_Aligned(access, address_type, offset, store);
  } else {
    if (!store && (TY_mtype(WN_ty(access)) != desc ||
                   TY_align(WN_ty(access)) < MTYPE_byte_size(desc) || TY_is_volatile(WN_ty(access)))) {
      Reject_Leaf("RV64 CG requires natural alignment on the load type");
    }
    base = Memory_Base(address, address_type, desc, offset, formals);
  }
  const char *source = NULL;
  if (store) {
    source = Formal_Register(WN_kid0(access), formals, MTYPE_U8, MTYPE_U8);
    Formal_Register(value, formals, MTYPE_U8, MTYPE_U8);
  }
  const INT width = MTYPE_byte_size(desc);
  if (!aligned) {
    Emit_Unaligned_Scalar(base, offset, width, result, source, zero);
  } else {
    const INT encoded = Legalize_Displacement(base, offset, width, zero);
    if (store) {
      Emit_Store(opcode, source, base, encoded);
    } else {
      Emit_Immediate(opcode, result, base, encoded);
    }
  }
  if (store) {
    Emit_Immediate(TOP_addi, result, source, 0);
  }
  Emit_Immediate(TOP_jalr, zero, return_address, 0);
}

// Match only a direct, nonvolatile U8 read of the given symbol.
static bool Is_U8_Symbol_Read(const WN *value, ST_IDX symbol)
{
  return WN_operator(value) == OPR_LDID && WN_rtype(value) == MTYPE_U8 &&
         WN_desc(value) == MTYPE_U8 && WN_st_idx(value) == symbol &&
         WN_load_offset(value) == 0 && WN_field_id(value) == 0 &&
         !TY_is_volatile(WN_ty(value));
}

// Match a U8 literal without evaluating an arbitrary WHIRL subtree.
static bool Is_Loop_Constant(const WN *value, INT64 expected)
{
  return WN_operator(value) == OPR_INTCONST && WN_rtype(value) == MTYPE_U8 &&
         WN_const_val(value) == expected;
}

// Match an update of a register-bound U8 symbol at offset zero.
static bool Is_Loop_Store(const WN *stmt, ST_IDX symbol)
{
  return WN_operator(stmt) == OPR_STID && WN_desc(stmt) == MTYPE_U8 &&
         WN_st_idx(stmt) == symbol && WN_store_offset(stmt) == 0 &&
         WN_field_id(stmt) == 0 && !TY_is_volatile(WN_ty(stmt));
}

// Recognize three array pointers, an optional mask pointer, and a U8 count
// before binding registers. Qualification and accesses are checked separately.
static bool Is_RVV_Array_Signature(TY_IDX prototype, TYPE_ID result, INT formals)
{
  if ((formals != 4 && formals != 5) || result != MTYPE_U8 ||
      !TY_has_prototype(prototype) || TY_is_varargs(prototype)) {
    return false;
  }
  TYLIST_IDX param = TY_parms(prototype);
  for (INT index = 0; index < formals - 1; ++index, ++param) {
    const TY_IDX type = Tylist_Table[param];
    if (type == 0 || TY_kind(type) != KIND_POINTER) {
      return false;
    }
  }
  return Tylist_Table[param] == MTYPE_To_TY(MTYPE_U8) && Tylist_Table[param + 1] == 0;
}

// Match exactly base + element size * index, after shared array-address lowering.
static bool Is_RVV_Array_Address(const WN *addr, const RV64_Formal &base,
                                 ST_IDX index, TYPE_ID lane_type)
{
  if (WN_operator(addr) != OPR_ADD || WN_rtype(addr) != Pointer_type) {
    return false;
  }
  const WN *ptr = WN_kid0(addr);
  const WN *offset = WN_kid1(addr);
  return Is_U8_Symbol_Read(ptr, base.symbol) && WN_ty(ptr) == base.type &&
         WN_operator(offset) == OPR_MPY && WN_rtype(offset) == MTYPE_U8 &&
         Is_U8_Symbol_Read(WN_kid0(offset), index) &&
         Is_Loop_Constant(WN_kid1(offset), MTYPE_byte_size(lane_type));
}

// Match a lane-width load of the indexed element from its declared base at offset zero.
static bool Is_RVV_Array_Load(const WN *load, const RV64_Formal &base,
                              ST_IDX index, TYPE_ID lane_type)
{
  return WN_operator(load) == OPR_ILOAD && WN_rtype(load) == lane_type &&
         WN_desc(load) == lane_type && WN_load_offset(load) == 0 && WN_field_id(load) == 0 &&
         WN_load_addr_ty(load) == base.type && WN_ty(load) == TY_pointed(base.type) &&
         Is_RVV_Array_Address(WN_kid0(load), base, index, lane_type);
}

// Match the lowered unsigned count > index comparison used by both loop edges.
static bool Is_RVV_Array_Test(const WN *branch, ST_IDX count, ST_IDX index)
{
  const WN *test = WN_kid0(branch);
  return WN_operator(test) == OPR_GT && WN_rtype(test) == MTYPE_I4 && WN_desc(test) == MTYPE_U8 &&
         Is_U8_Symbol_Read(WN_kid0(test), count) && Is_U8_Symbol_Read(WN_kid1(test), index);
}

// Verify the entire scalar loop and return its common unsigned lane type.
// A masked loop must skip the sole store and both data loads when the
// same-width mask element is zero.
// Restrict on the destination allows grouping the reads before the stores.
static TYPE_ID Validate_RVV_Array_Add(const WN *body, const RV64_Formals &formals)
{
  const INT count_slot = formals.count - 1;
  const bool masked = formals.count == 5;
  const RV64_Formal &out = formals.bindings[0];
  const TYPE_ID lane_type = TY_mtype(TY_pointed(out.type));
  if (lane_type != MTYPE_U4 && lane_type != MTYPE_U8) {
    Reject_Leaf("RV64GCV array add requires U32 or U64 elements");
  }
  const UINT lane_bytes = MTYPE_byte_size(lane_type);
  for (INT input = 0; input < count_slot; ++input) {
    const TY_IDX element = TY_pointed(formals.bindings[input].type);
    if (TY_kind(element) != KIND_SCALAR || TY_mtype(element) != lane_type ||
        TY_size(element) != lane_bytes || TY_align(element) < lane_bytes || TY_is_volatile(element)) {
      Reject_Leaf("RV64GCV array add requires matching naturally aligned, nonvolatile lane types");
    }
  }
  if (!TY_is_restrict(out.type) || TY_is_const(TY_pointed(out.type))) {
    Reject_Leaf("RV64GCV array add requires a writable restrict-qualified destination");
  }
  const WN *statements[10];
  const INT statement_count = masked ? 10 : 8;
  for (INT index = 0; index < statement_count; ++index) {
    if (body == NULL) {
      Reject_Leaf("RV64GCV array add requires one lowered counted loop");
    }
    statements[index] = body;
    body = WN_next(body);
  }
  const WN *init = statements[0];
  const WN *entry_test = statements[1];
  const WN *loop = statements[2];
  const WN *store = statements[masked ? 4 : 3];
  const WN *increment = statements[statement_count - 4];
  const WN *backedge = statements[statement_count - 3];
  const WN *done = statements[statement_count - 2];
  const WN *return_store = statements[statement_count - 1];
  if (WN_operator(init) != OPR_STID || WN_operator(entry_test) != OPR_FALSEBR ||
      WN_operator(loop) != OPR_LABEL || WN_operator(store) != OPR_ISTORE ||
      WN_operator(backedge) != OPR_TRUEBR || WN_operator(done) != OPR_LABEL ||
      WN_label_number(entry_test) != WN_label_number(done) ||
      WN_label_number(backedge) != WN_label_number(loop) ||
      WN_label_number(loop) == WN_label_number(done)) {
    Reject_Leaf("RV64GCV array add requires one lowered counted loop with two local edges");
  }
  const ST *counter = WN_st(init);
  const ST_IDX index = ST_st_idx(counter);
  const ST_IDX count = formals.bindings[count_slot].symbol;
  if (ST_class(counter) != CLASS_VAR || ST_sclass(counter) != SCLASS_AUTO ||
      ST_level(counter) != CURRENT_SYMTAB || !Is_Loop_Store(init, index) ||
      !Is_Loop_Constant(WN_kid0(init), 0) || !Is_Loop_Store(increment, index) ||
      !Is_RVV_Array_Test(entry_test, count, index) || !Is_RVV_Array_Test(backedge, count, index)) {
    Reject_Leaf("RV64GCV array add requires a U64 induction variable from zero to count");
  }
  const WN *step = WN_kid0(increment);
  if (WN_operator(step) != OPR_ADD || WN_rtype(step) != MTYPE_U8 ||
      !Is_U8_Symbol_Read(WN_kid0(step), index) || !Is_Loop_Constant(WN_kid1(step), 1)) {
    Reject_Leaf("RV64GCV array add requires a unit induction step");
  }
  if (masked) {
    const WN *branch = statements[3];
    const WN *skip = statements[5];
    if (WN_operator(branch) != OPR_FALSEBR || WN_operator(skip) != OPR_LABEL ||
        WN_label_number(branch) != WN_label_number(skip) ||
        WN_label_number(skip) == WN_label_number(loop) ||
        WN_label_number(skip) == WN_label_number(done)) {
      Reject_Leaf("RV64GCV masked array add requires a local branch around the sole store");
    }
    const WN *test = WN_kid0(branch);
    if (WN_operator(test) != OPR_NE || WN_rtype(test) != MTYPE_I4 || WN_desc(test) != lane_type ||
        !Is_RVV_Array_Load(WN_kid0(test), formals.bindings[3], index, lane_type) ||
        WN_operator(WN_kid1(test)) != OPR_INTCONST || WN_rtype(WN_kid1(test)) != lane_type ||
        WN_const_val(WN_kid1(test)) != 0) {
      Reject_Leaf(lane_type == MTYPE_U8
          ? "RV64GCV masked array add requires a nonzero test on a unit-stride U64 mask"
          : "RV64GCV masked array add requires a nonzero test on a unit-stride U32 mask");
    }
  }
  const WN *sum = WN_kid0(store);
  // The source pointer retains restrict even when lowering drops the
  // qualifier from the indirect store's access descriptor.
  TY_IDX store_type = WN_ty(store);
  TY_IDX output_type = out.type;
  Clear_TY_is_restrict(store_type);
  Clear_TY_is_restrict(output_type);
  if (WN_desc(store) != lane_type || WN_store_offset(store) != 0 || WN_field_id(store) != 0 ||
      store_type != output_type || !Is_RVV_Array_Address(WN_kid1(store), out, index, lane_type) ||
      WN_operator(sum) != OPR_ADD || WN_rtype(sum) != lane_type ||
      !Is_RVV_Array_Load(WN_kid0(sum), formals.bindings[1], index, lane_type) ||
      !Is_RVV_Array_Load(WN_kid1(sum), formals.bindings[2], index, lane_type)) {
    Reject_Leaf("RV64GCV array add requires a same-width unsigned add, two unit-stride loads and one store");
  }
  const WN *next = NULL;
  const WN *value = Return_Value(return_store, MTYPE_U8, next);
  if (next != NULL || !Is_U8_Symbol_Read(value, count)) {
    Reject_Leaf("RV64GCV array add requires a terminal return of the original count");
  }
  return lane_type;
}

// Emit a frameless strip-mined loop around one allocated vector block.
// A mask is recomputed into dedicated v0 each iteration, guarding both data
// loads, the add and the store. All vector TNs die before the unscheduled
// block's backedge. Returned VL times the verified lane size advances each pointer.
static void Emit_RVV_Array_Add(const WN *body, const RV64_Formals &formals,
                               const char *zero, const char *return_address)
{
  const TYPE_ID lane_type = Validate_RVV_Array_Add(body, formals);
  const INT lane_bytes = MTYPE_byte_size(lane_type);
  const bool wide = lane_type == MTYPE_U8;
  const TOP configure = wide ? TOP_vsetvli_e64m1 : TOP_vsetvli_e32m1;
  const TOP load = wide ? TOP_vle64_v : TOP_vle32_v;
  const bool masked = formals.count == 5;
  const INT count_slot = formals.count - 1;
  const char *out = formals.bindings[0].reg;
  const char *remaining = formals.bindings[count_slot].reg;
  const ISA_REGISTER_CLASS gpr = ISA_REGISTER_CLASS_integer;
  const char *saved_count = ABI_PROPERTY_Reg_Name(gpr, masked ? 15 : 14);
  const char *vl_name = ABI_PROPERTY_Reg_Name(gpr, 5);
  char loop[40], done[40];
  const unsigned label = next_local_label++;
  snprintf(loop, sizeof(loop), ".Lrv64_vloop_%u", label);
  snprintf(done, sizeof(done), ".Lrv64_vdone_%u", label);

  Emit_Immediate(TOP_addi, saved_count, remaining, 0);
  const char *skip[] = {remaining, zero, done};
  Emit_Selected(TOP_beq, NULL, skip);
  fprintf(assembly_stream, "%s:\n", loop);

  BB *bb = Begin_Leaf_Block();
  OPS ops = OPS_EMPTY;
  TN *vl = Bound_Preg_TN(Int_Preg_Min_Offset + 5);
  const ISA_REGISTER_CLASS vr = ISA_REGISTER_CLASS_vector;
  // TN size is only the minimum register-size metadata. VL controls the accesses.
  const INT register_size = ISA_REGISTER_CLASS_INFO_Bit_Size(ISA_REGISTER_CLASS_Info(vr)) / 8;
  TN *left = Gen_Register_TN(vr, register_size);
  TN *right = Gen_Register_TN(vr, register_size);
  TN *sum = Gen_Register_TN(vr, register_size);
  Build_OP(configure, vl, Bound_Preg_TN(formals.bindings[count_slot].preg), &ops);
  Set_OP_volatile(OPS_last(&ops));
  TN *out_base = Bound_Preg_TN(formals.bindings[0].preg);
  TN *left_base = Bound_Preg_TN(formals.bindings[1].preg);
  TN *right_base = Bound_Preg_TN(formals.bindings[2].preg);
  if (masked) {
    const REGISTER mask_reg = REGISTER_SET_Choose(REGISTER_SUBCLASS_members(ISA_REGISTER_SUBCLASS_v0));
    TN *predicate = Build_Dedicated_TN(vr, mask_reg, register_size);
    TN *mask_lanes = Gen_Register_TN(vr, register_size);
    const TOP masked_load = wide ? TOP_vle64_v_masked : TOP_vle32_v_masked;
    const TOP masked_store = wide ? TOP_vse64_v_masked : TOP_vse32_v_masked;
    Build_OP(load, mask_lanes, Bound_Preg_TN(formals.bindings[3].preg), &ops);
    Build_OP(TOP_vmsne_vi_zero, predicate, mask_lanes, &ops);
    Build_OP(masked_load, left, left_base, predicate, &ops);
    Build_OP(masked_load, right, right_base, predicate, &ops);
    Build_OP(TOP_vadd_vv_masked, sum, left, right, predicate, &ops);
    Build_OP(masked_store, sum, out_base, predicate, &ops);
  } else {
    const TOP store = wide ? TOP_vse64_v : TOP_vse32_v;
    Build_OP(load, left, left_base, &ops);
    Build_OP(load, right, right_base, &ops);
    Build_OP(TOP_vadd_vv, sum, left, right, &ops);
    Build_OP(store, sum, out_base, &ops);
  }
  if (Get_Trace(TP_CGEXP, 2)) {
    fprintf(TFile, "RVV strip mining: %sU%dADD, e%d,m1,ta,ma, hardware VL\n",
            masked ? "masked " : "", lane_bytes, lane_bytes * 8);
  }
  Emit_Leaf_Block(bb, &ops, false);
  Emit_Instruction(TOP_sub, remaining, remaining, vl_name);
  Emit_Immediate(TOP_slli, vl_name, vl_name, wide ? 3 : 2);
  for (INT index = 0; index < count_slot; ++index) {
    const char *address = formals.bindings[index].reg;
    Emit_Instruction(TOP_add, address, address, vl_name);
  }
  const char *repeat[] = {remaining, zero, loop};
  Emit_Selected(TOP_bne, NULL, repeat);
  fprintf(assembly_stream, "%s:\n", done);
  Emit_Immediate(TOP_addi, out, saved_count, 0);
  Emit_Immediate(TOP_jalr, zero, return_address, 0);
}

// Match either loop branch's comparison of the countdown against zero.
static bool Is_Countdown_Test(const WN *branch, ST_IDX counter)
{
  const WN *test = WN_kid0(branch);
  return WN_operator(test) == OPR_NE && WN_rtype(test) == MTYPE_I4 &&
         WN_desc(test) == MTYPE_U8 && Is_U8_Symbol_Read(WN_kid0(test), counter) &&
         Is_Loop_Constant(WN_kid1(test), 0);
}

// Admit a pre-tested countdown with two live U8 values, no observable
// memory operations and no transfers outside its two verified local labels.
static void Emit_Counted_Loop(const WN *body, const RV64_Formals &formals,
                              const char *result, const char *zero,
                              const char *return_address)
{
  if (formals.count != 1 || TY_mtype(formals.bindings[0].type) != MTYPE_U8) {
    Reject_Leaf("RV64 CG requires one U8 counter parameter for a countdown loop");
  }

  const OPERATOR shape[] = {
    OPR_STID, OPR_FALSEBR, OPR_LABEL, OPR_STID,
    OPR_STID, OPR_TRUEBR, OPR_LABEL
  };
  const WN *parts[sizeof(shape) / sizeof(shape[0])];
  for (unsigned index = 0; index < sizeof(shape) / sizeof(shape[0]); ++index) {
    if (body == NULL || WN_operator(body) != shape[index]) {
      Reject_Leaf("RV64 CG requires a pre-tested countdown loop with one backedge");
    }
    parts[index] = body;
    body = WN_next(body);
  }
  const WN *init = parts[0];
  const WN *guard = parts[1];
  const WN *head = parts[2];
  const WN *accumulate = parts[3];
  const WN *decrement = parts[4];
  const WN *backedge = parts[5];
  const WN *exit = parts[6];

  const ST_IDX counter = formals.bindings[0].symbol;
  const ST_IDX sum = WN_st_idx(init);
  const ST *local = WN_st(init);
  const TY_IDX local_type = ST_type(local);
  if (sum == counter || ST_level(local) != CURRENT_SYMTAB ||
      ST_class(local) != CLASS_VAR || ST_sclass(local) != SCLASS_AUTO ||
      TY_kind(local_type) != KIND_SCALAR || TY_mtype(local_type) != MTYPE_U8 ||
      TY_size(local_type) != 8 || TY_is_volatile(local_type) ||
      !Is_Loop_Store(init, sum) || !Is_Loop_Constant(WN_kid0(init), 0) ||
      !Is_Loop_Store(accumulate, sum) || !Is_Loop_Store(decrement, counter)) {
    Reject_Leaf("RV64 CG requires a register-only U8 sum and countdown");
  }
  const WN *add = WN_kid0(accumulate);
  const WN *sub = WN_kid0(decrement);
  if (WN_operator(add) != OPR_ADD || WN_rtype(add) != MTYPE_U8 ||
      !((Is_U8_Symbol_Read(WN_kid0(add), sum) && Is_U8_Symbol_Read(WN_kid1(add), counter)) ||
        (Is_U8_Symbol_Read(WN_kid0(add), counter) && Is_U8_Symbol_Read(WN_kid1(add), sum))) ||
      WN_operator(sub) != OPR_SUB || WN_rtype(sub) != MTYPE_U8 ||
      !Is_U8_Symbol_Read(WN_kid0(sub), counter) || !Is_Loop_Constant(WN_kid1(sub), 1)) {
    Reject_Leaf("RV64 CG requires a sum update followed by decrement-by-one");
  }

  const WN *next;
  const WN *value = Return_Value(body, MTYPE_U8, next);
  if (next != NULL || !Is_U8_Symbol_Read(value, sum) ||
      !Is_Countdown_Test(guard, counter) || !Is_Countdown_Test(backedge, counter) ||
      WN_label_number(head) == WN_label_number(exit) ||
      WN_label_number(guard) != WN_label_number(exit) ||
      WN_label_number(backedge) != WN_label_number(head)) {
    Reject_Leaf("RV64 CG requires a zero-trip exit and a matching countdown backedge");
  }

  // The only other live value is the incoming counter register. A leaf
  // uses the caller-clobbered t0 for the sum and requires no stack frame.
  const char *sum_reg = Leaf_Scratch_Register();
  const char *counter_reg = formals.bindings[0].reg;
  char head_label[32];
  char exit_label[32];
  const unsigned label_id = next_local_label++;
  snprintf(head_label, sizeof(head_label), ".Lrv64_head_%u", label_id);
  snprintf(exit_label, sizeof(exit_label), ".Lrv64_exit_%u", label_id);
  const char *skip[] = {counter_reg, zero, exit_label};
  const char *repeat[] = {counter_reg, zero, head_label};

  Emit_Immediate(TOP_addi, sum_reg, zero, 0);
  Emit_Selected(TOP_beq, NULL, skip);
  fprintf(assembly_stream, "%s:\n", head_label);
  Emit_Instruction(TOP_add, sum_reg, sum_reg, counter_reg);
  Emit_Immediate(TOP_addi, counter_reg, counter_reg, -1);
  Emit_Selected(TOP_bne, NULL, repeat);
  fprintf(assembly_stream, "%s:\n", exit_label);
  Emit_Immediate(TOP_addi, result, sum_reg, 0);
  Emit_Immediate(TOP_jalr, zero, return_address, 0);
}

// The stack expression keeps two caller-clobbered values in registers.
// Spill locations belong to the shared frame allocator and are resolved
// after allocation; t0 is available at every stack access for legalization.
struct RV64_Stack_Expression {
  const RV64_Formals &formals;
  ST_IDX local;
  WN_OFFSET element;
  INT64 local_offset;
  const char *sp;
  const char *zero;
  std::vector<INT64> spills;

  RV64_Stack_Expression(const RV64_Formals &arguments, ST_IDX array, WN_OFFSET index,
                        const char *stack_pointer, const char *zero_reg)
    : formals(arguments), local(array), element(index), local_offset(0),
      sp(stack_pointer), zero(zero_reg)
  {}
};

// Select the simple unsigned register operators accepted in a stack leaf.
static TOP Stack_Operator(OPERATOR operation)
{
  switch (operation) {
    case OPR_ADD: return TOP_add;
    case OPR_MPY: return TOP_mul;
    case OPR_BXOR: return TOP_xor;
    default: return TOP_UNDEFINED;
  }
}

// Validate the tree and count simultaneously occupied spill slots. Leaves use
// one register. When the right subtree is binary it needs both registers,
// so its evaluation keeps the left result live on the stack.
static unsigned Count_Stack_Spills(const WN *value, const RV64_Stack_Expression &stack)
{
  if (WN_rtype(value) != MTYPE_U8) {
    Reject_Leaf("RV64 CG requires a U8 stack expression");
  }
  const OPERATOR op = WN_operator(value);
  if (op == OPR_INTCONST) {
    return 0;
  }
  if (op == OPR_LDID) {
    if (WN_st_idx(value) == stack.local) {
      if (WN_desc(value) != MTYPE_U8 || WN_load_offset(value) != stack.element ||
          WN_field_id(value) != 0 || TY_is_volatile(WN_ty(value))) {
        Reject_Leaf("RV64 CG requires a read of the initialized stack element");
      }
    } else {
      Formal_Register(value, stack.formals, MTYPE_U8, MTYPE_U8);
    }
    return 0;
  }
  if (Stack_Operator(op) == TOP_UNDEFINED) {
    Reject_Leaf("RV64 CG encountered an unsupported stack expression operator");
  }

  const WN *right = WN_kid1(value);
  const unsigned left_spills = Count_Stack_Spills(WN_kid0(value), stack);
  const unsigned right_spills = Count_Stack_Spills(right, stack) +
                                (Stack_Operator(WN_operator(right)) != TOP_UNDEFINED);
  return left_spills > right_spills ? left_spills : right_spills;
}

// Translate an allocated object location into a checked SP-relative access.
static INT64 Stack_Displacement(ST *object, WN_OFFSET element, INT64 frame_size)
{
  ST *base;
  INT64 offset;
  Base_Symbol_And_Offset(object, &base, &offset);
  offset += element;
  FmtAssert(base == SP_Sym && offset >= 0 && offset <= frame_size - 8 && offset % 8 == 0,
            ("invalid RV64 fixed-frame slot"));
  return offset;
}

// Return the operand width of a supported atomic store, or zero for other nodes.
static INT Atomic_Store_Width(const WN *stmt)
{
  if (stmt != NULL && WN_operator(stmt) == OPR_INTRINSIC_CALL) {
    switch (WN_intrinsic(stmt)) {
      case INTRN_ATOM_STORE_1:
      case INTRN_ATOM_STORE_N_1: return 1;
      case INTRN_ATOM_STORE_2:
      case INTRN_ATOM_STORE_N_2: return 2;
      case INTRN_ATOM_STORE_4:
      case INTRN_ATOM_STORE_N_4: return 4;
      case INTRN_ATOM_STORE_8:
      case INTRN_ATOM_STORE_N_8: return 8;
      default: break;
    }
  }
  return 0;
}

// Recognize existing atomic load and fence WHIRL nodes at the CG boundary.
static bool Is_Atomic_Load(const WN *value)
{
  return WN_operator(value) == OPR_INTRINSIC_OP && WN_intrinsic(value) == INTRN_ATOM_LOAD_N;
}

// Recognize the C11 size-only lock-free query in a lowered return statement.
static bool Is_Atomic_Lock_Free_Return(const WN *stmt)
{
  if (stmt == NULL || WN_operator(stmt) != OPR_STID)
    return false;
  const WN *value = WN_kid0(stmt);
  return WN_operator(value) == OPR_INTRINSIC_OP && WN_intrinsic(value) == INTRN_ATOM_LOCK_FREE;
}

// Recognize the GNU atomic load with a caller-provided result address.
static bool Is_Atomic_Load_To_Address(const WN *stmt)
{
  return WN_operator(stmt) == OPR_INTRINSIC_CALL && WN_intrinsic(stmt) == INTRN_ATOM_LOAD;
}

// Recognize the GNU exchange with separate desired and old-value addresses.
static bool Is_Atomic_Exchange_To_Address(const WN *stmt)
{
  return WN_operator(stmt) == OPR_INTRINSIC_CALL &&
         ATOMIC_Address_Exchange_Width(WN_intrinsic(stmt)) != 0;
}

// Recognize thread and signal fences that carry an explicit order.
static bool Is_Atomic_Fence(const WN *stmt)
{
  return WN_operator(stmt) == OPR_INTRINSIC_CALL &&
         (WN_intrinsic(stmt) == INTRN_ATOM_THREAD_FENCE ||
          WN_intrinsic(stmt) == INTRN_ATOM_SIGNAL_FENCE);
}

// Identify a supported atomic statement or a store to the ABI result PREG.
// The leaf binder still verifies its surrounding statement and operand contracts.
static bool Is_Atomic_Leaf_Entry(const WN *stmt)
{
  return stmt != NULL &&
         (Atomic_Store_Width(stmt) != 0 || Is_Atomic_Fence(stmt) || Is_Atomic_Load_To_Address(stmt) ||
          Is_Atomic_Exchange_To_Address(stmt) || ((WN_operator(stmt) == OPR_EVAL || WN_operator(stmt) == OPR_STID) &&
           Is_Atomic_Load(WN_kid0(stmt))));
}

struct RV64_ATOMIC_ADDRESS {
  const RV64_Formal *formal;
  INT64 displacement;
  bool stack_home;
};

struct RV64_ATOMIC_VALUE {
  const RV64_Formal *formal;
  INT64 literal;
};

struct RV64_ATOMIC_ACCESS {
  INTRINSIC intrinsic;
  RV64_ATOMIC_ADDRESS address;
  RV64_ATOMIC_ADDRESS value_address;
  RV64_ATOMIC_ADDRESS result_address;
  RV64_ATOMIC_VALUE value;
  RV64_ATOMIC_ORDER order;
  TYPE_ID memory_type;
  INT width;
};

// Check operand count and the existing by-value PARM protocol before unwrapping.
static void Check_Atomic_Parms(const WN *node, INT count)
{
  if (WN_kid_count(node) != count) {
    Reject_Leaf("RV64 CG atomic intrinsic has an unsupported operand count");
  }
  for (INT index = 0; index < count; ++index) {
    const WN *parm = WN_kid(node, index);
    if (WN_operator(parm) != OPR_PARM || !WN_Parm_By_Value(parm)) {
      Reject_Leaf("RV64 CG requires by-value atomic operands");
    }
  }
}

// Answer target-known C11 widths. Other sizes and runtime lock-free
// queries need a separate lowering with the LLVM runtime contract.
static void Emit_C11_Lock_Free_Return(const WN *stmt, TYPE_ID result_type,
                                     const char *result, const char *zero,
                                     const char *return_address)
{
  const WN *query = Terminal_Return_Value(stmt, Mtype_comparison(result_type), true);
  Check_Atomic_Parms(query, 1);
  const WN *size = WN_kid0(WN_kid0(query));
  if (WN_operator(size) != OPR_INTCONST || WN_rtype(size) != MTYPE_U8) {
    Reject_Leaf("RV64 CG C11 lock-free query requires a constant byte size");
  }
  const INT64 width = WN_const_val(size);
  if (width != 1 && width != 2 && width != 4 && width != 8) {
    Reject_Leaf("RV64 CG C11 lock-free query requires a native atomic width");
  }
  FmtAssert(ISA_SUBSET_Member(ISA_SUBSET_Value, TOP_amoadd_w),
            ("RV64 lock-free query reached an ISA without native atomics"));
  Emit_Immediate(TOP_addi, result, zero, 1);
  Emit_Immediate(TOP_jalr, zero, return_address, 0);
}

// Decode Clang's constant order from mapped WHIRL. Dynamic dispatch is a
// separate lowering because it must select the fences at runtime.
static RV64_ATOMIC_ORDER Bind_Atomic_Order(const WN *parm)
{
  const WN *order = WN_kid0(parm);
  if (WN_operator(order) != OPR_INTCONST || WN_rtype(order) != MTYPE_I4) {
    Reject_Leaf("RV64 CG atomic accesses currently require a constant memory order");
  }
  const INT64 value = WN_const_val(order);
  if (value < RV64_ATOMIC_RELAXED || value > RV64_ATOMIC_SEQ_CST) {
    Reject_Leaf("RV64 CG invalid atomic memory order");
  }
  return static_cast<RV64_ATOMIC_ORDER>(value);
}

// Require an integer pointee with a native access width.
static TYPE_ID Atomic_Pointee_Type(const WN *parm)
{
  const TY_IDX pointer_type = WN_ty(parm);
  const TY_IDX object = pointer_type != 0 && TY_kind(pointer_type) == KIND_POINTER
                         ? TY_pointed(pointer_type) : 0;
  if (!object || TY_kind(object) != KIND_SCALAR) {
    Reject_Leaf("RV64 CG requires a typed integer atomic address");
  }
  const TYPE_ID type = TY_mtype(object);
  if (!Is_Narrow_Integer(type) && type != MTYPE_I4 && type != MTYPE_U4 &&
      type != MTYPE_I8 && type != MTYPE_U8) {
    Reject_Leaf("RV64 CG requires a byte, halfword, word or doubleword integer atomic");
  }
  return type;
}

// Resolve an aligned atomic address to an incoming pointer or integer home.
// Shared lowering expresses a member as its enclosing pointer and a byte
// displacement. Both the base alignment and that displacement must fit the access.
static RV64_ATOMIC_ADDRESS Bind_Atomic_Address(const WN *parm, INT width, bool store,
                                                const RV64_Formals &formals)
{
  const WN *address = WN_kid0(parm);
  const TY_IDX address_type = WN_ty(parm);
  if (address_type == 0 || TY_kind(address_type) != KIND_POINTER ||
      WN_rtype(parm) != Pointer_type || WN_rtype(address) != Pointer_type) {
    Reject_Leaf("RV64 CG requires a typed atomic destination or source");
  }
  const TY_IDX object = TY_pointed(address_type);
  const TYPE_ID type = Atomic_Pointee_Type(parm);
  if ((store && TY_is_const(object)) || MTYPE_byte_size(type) != width ||
      TY_size(object) != width || TY_align(object) < width) {
    Reject_Leaf("RV64 CG requires a naturally aligned integer atomic address");
  }

  const WN *base = address;
  INT64 offset = 0;
  if (WN_operator(address) == OPR_ADD && WN_rtype(WN_kid0(address)) == Pointer_type &&
      WN_operator(WN_kid1(address)) == OPR_INTCONST) {
    base = WN_kid0(address);
    offset = WN_const_val(WN_kid1(address));
  }
  const TY_IDX base_type = WN_operator(base) == OPR_LDID ? WN_ty(base) : 0;
  const TY_IDX base_object = base_type != 0 && TY_kind(base_type) == KIND_POINTER
    ? TY_pointed(base_type) : 0;
  const bool aligned_base = base_object != 0 && TY_align(base_object) >= width &&
                            offset % width == 0 && ISA_LC_Value_In_Class(offset, LC_simm12);
  RV64_ATOMIC_ADDRESS result = {};
  for (INT index = 0; index < formals.count; ++index) {
    const RV64_Formal &formal = formals.bindings[index];
    if (formal.reg == NULL) {
      continue;
    }
    if (aligned_base && Matches_Address_Formal(base, base_type, formal)) {
      result.formal = &formal;
      result.displacement = offset;
      return result;
    }
    if (WN_operator(address) == OPR_LDA && WN_offset(address) == 0 &&
        WN_field_id(address) == 0 && WN_st_idx(address) == formal.symbol &&
        formal.type == object) {
      result.formal = &formal;
      result.stack_home = true;
      return result;
    }
  }
  Reject_Leaf("RV64 CG atomic access requires a direct pointer formal or the address of an integer formal");
  return result;
}

// Resolve a scalar value without reading the contents of any frame slot.
static RV64_ATOMIC_VALUE Bind_Atomic_Value(const WN *value, INT width, const RV64_Formals &formals)
{
  RV64_ATOMIC_VALUE result = {};
  const TYPE_ID type = WN_rtype(value);
  const TYPE_ID signed_type = width <= 4 ? MTYPE_I4 : MTYPE_I8;
  const TYPE_ID unsigned_type = width <= 4 ? MTYPE_U4 : MTYPE_U8;
  if (type != signed_type && type != unsigned_type) {
    Reject_Leaf("RV64 CG atomic value must match the requested width");
  }
  if (WN_operator(value) == OPR_INTCONST && ISA_LC_Value_In_Class(WN_const_val(value), LC_simm12)) {
    result.literal = WN_const_val(value);
  } else if (WN_operator(value) == OPR_LDID) {
    const TYPE_ID desc = WN_desc(value);
    if (MTYPE_byte_size(desc) != width || Mtype_comparison(desc) != type) {
      Reject_Leaf("RV64 CG atomic value formal must have the requested width");
    }
    const RV64_Formal &source = formals.bindings[Formal_Index(value, formals, type, desc)];
    if (source.reg == NULL || TY_kind(source.type) != KIND_SCALAR) {
      Reject_Leaf("RV64 CG atomic access requires an integer register value");
    }
    result.formal = &source;
  } else {
    Reject_Leaf("RV64 CG atomic access requires a direct integer formal or a signed 12-bit literal");
  }
  return result;
}

// Bind one access, including both GNU exchange addresses, and check
// operation-specific order legality before creating OPs.
static RV64_ATOMIC_ACCESS Bind_Atomic_Access(const WN *node, const RV64_Formals &formals)
{
  RV64_ATOMIC_ACCESS access = {};
  access.intrinsic = WN_intrinsic(node);
  if (Is_Atomic_Fence(node)) {
    Check_Atomic_Parms(node, 1);
    access.order = Bind_Atomic_Order(WN_kid0(node));
    return access;
  }

  const bool load_value = Is_Atomic_Load(node);
  const bool load_address = Is_Atomic_Load_To_Address(node);
  const bool load = load_value || load_address;
  const bool exchange_address = Is_Atomic_Exchange_To_Address(node);
  const INT order_index = exchange_address ? 3 : (load_value ? 1 : 2);
  Check_Atomic_Parms(node, order_index + 1);
  access.order = Bind_Atomic_Order(WN_kid(node, order_index));
  access.memory_type = Atomic_Pointee_Type(WN_kid0(node));
  access.width = MTYPE_byte_size(access.memory_type);
  if (exchange_address) {
    if (WN_rtype(node) != MTYPE_V || ATOMIC_Address_Exchange_Width(access.intrinsic) != access.width) {
      Reject_Leaf("RV64 CG atomic exchange width disagrees with its pointee type");
    }
    access.value_address = Bind_Atomic_Address(WN_kid1(node), access.width, false, formals);
    access.result_address = Bind_Atomic_Address(WN_kid2(node), access.width, true, formals);
  } else if (load) {
    if (access.order == RV64_ATOMIC_RELEASE || access.order == RV64_ATOMIC_ACQ_REL) {
      Reject_Leaf("RV64 CG release ordering is invalid for an atomic load");
    }
    if (load_address) {
      if (WN_rtype(node) != MTYPE_V) {
        Reject_Leaf("RV64 CG requires a void atomic load with typed addresses");
      }
      access.value_address = Bind_Atomic_Address(WN_kid1(node), access.width, true, formals);
    } else if (WN_rtype(node) != Mtype_comparison(access.memory_type)) {
      Reject_Leaf("RV64 CG atomic load result disagrees with the pointee type");
    }
  } else {
    if (WN_rtype(node) != MTYPE_V) {
      Reject_Leaf("RV64 CG requires a void atomic store");
    }
    if (access.order != RV64_ATOMIC_RELAXED && access.order != RV64_ATOMIC_RELEASE &&
        access.order != RV64_ATOMIC_SEQ_CST) {
      Reject_Leaf("RV64 CG acquire ordering is invalid for an atomic store");
    }
    if (Atomic_Store_Width(node) != access.width) {
      Reject_Leaf("RV64 CG atomic store width disagrees with the pointee type");
    }
    if (access.intrinsic >= INTRN_ATOM_STORE_1 && access.intrinsic <= INTRN_ATOM_STORE_8) {
      access.value_address = Bind_Atomic_Address(WN_kid1(node), access.width, false, formals);
    } else {
      const WN *value = WN_kid0(WN_kid1(node));
      if (WN_rtype(WN_kid1(node)) != WN_rtype(value)) {
        Reject_Leaf("RV64 CG atomic store value disagrees with its parameter type");
      }
      access.value = Bind_Atomic_Value(value, access.width, formals);
    }
  }
  access.address = Bind_Atomic_Address(WN_kid0(node), access.width, !load, formals);
  return access;
}

typedef RV64_Fixed_Homes RV64_ATOMIC_HOME_OFFSETS;

// Allocate scalar formals and automatic symbols in the shared fixed-frame
// layout and translate them to adjusted-SP offsets. Callers initialize each
// formal slot from its incoming register.
static INT64 Allocate_Atomic_Homes(RV64_ATOMIC_HOME_OFFSETS &homes)
{
  if (homes.empty()) {
    return 0;
  }
  if (Current_PU_Stack_Model != SMODEL_SMALL && Current_PU_Stack_Model != SMODEL_LARGE) {
    Reject_Leaf("RV64 CG atomic scalar homes require a fixed frame");
  }
  for (RV64_ATOMIC_HOME_OFFSETS::const_iterator home = homes.begin(); home != homes.end(); ++home) {
    Allocate_Object(&St_Table[home->first]);
  }
  const INT64 frame_size = Finalize_Stack_Frame();
  if (frame_size <= 0 || frame_size % 16 != 0 ||
      !ISA_LC_Value_In_Class(frame_size, LC_simm12)) {
    Reject_Leaf("RV64 CG atomic scalar homes require an encodable aligned frame");
  }
  for (RV64_ATOMIC_HOME_OFFSETS::iterator home = homes.begin(); home != homes.end(); ++home) {
    ST *symbol = &St_Table[home->first];
    ST *base;
    INT64 offset;
    Base_Symbol_And_Offset(symbol, &base, &offset);
    // The logical FP of a fixed frame denotes the entry SP.
    if (base == FP_Sym) {
      offset += frame_size;
    }
    const INT width = TY_size(ST_type(symbol));
    FmtAssert((base == SP_Sym || base == FP_Sym) && offset >= 0 &&
              offset <= frame_size - width && offset % width == 0,
              ("invalid RV64 atomic formal home"));
    home->second = offset;
  }
  return frame_size;
}

// Choose the encoding and XLEN extension from the scalar memory type.
static TOP Atomic_Load_TOP(TYPE_ID type)
{
  switch (type) {
    case MTYPE_I1: return TOP_lb;
    case MTYPE_U1: return TOP_lbu;
    case MTYPE_I2: return TOP_lh;
    case MTYPE_U2: return TOP_lhu;
    case MTYPE_I4:
    case MTYPE_U4: return TOP_lw;
    default: return TOP_ld;
  }
}

// Choose the store encoding independently of integer signedness.
static TOP Atomic_Store_TOP(INT width)
{
  switch (width) {
    case 1: return TOP_sb;
    case 2: return TOP_sh;
    case 4: return TOP_sw;
    default: return TOP_sd;
  }
}

// Materialize a constant or read the live value of a formal from its home
// when allocated. A home is authoritative after an atomic write to it.
static TN *Expand_Atomic_Value(const RV64_ATOMIC_VALUE &value, INT width,
                                const RV64_ATOMIC_HOME_OFFSETS &homes, OPS *ops)
{
  const TYPE_ID type = width <= 4 ? MTYPE_I4 : MTYPE_I8;
  if (value.formal == NULL) {
    TN *result = Build_TN_Of_Mtype(type);
    Build_OP(TOP_addi, result, Zero_TN, Gen_Literal_TN(value.literal, 4), ops);
    return result;
  }
  const RV64_ATOMIC_HOME_OFFSETS::const_iterator home = homes.find(value.formal->symbol);
  if (home == homes.end()) {
    return Bound_Preg_TN(value.formal->preg, MTYPE_byte_size(type));
  }
  TN *result = Build_TN_Of_Mtype(type);
  Build_OP(Atomic_Load_TOP(TY_mtype(value.formal->type)), result, SP_TN,
           Gen_Literal_TN(home->second, 4), ops);
  return result;
}

// Append a hardware fence or a compiler ordering barrier with no encoding.
static void Expand_Atomic_Fence(TOP top, OPS *ops)
{
  Build_OP(top, ops);
  Set_OP_volatile(OPS_last(ops));
}

// Form the allocated base and displacement operands for a validated address.
static TN *Atomic_Memory_Base(const RV64_ATOMIC_ADDRESS &address,
                              const RV64_ATOMIC_HOME_OFFSETS &homes, TN **displacement)
{
  const INT64 offset = address.stack_home ? homes.find(address.formal->symbol)->second
                                          : address.displacement;
  *displacement = Gen_Literal_TN(offset, 4);
  return address.stack_home ? SP_TN : Bound_Preg_TN(address.formal->preg);
}

// Load the desired value before exchanging and publish the old value after
// the atomic operation, using the same native and masked paths as scalar RMW.
static void Expand_Atomic_Exchange_To_Address(const RV64_ATOMIC_ACCESS &access,
                                             const RV64_ATOMIC_HOME_OFFSETS &homes, OPS *ops);

// Fold a previously validated displacement into the base needed by an AMO or LR/SC.
static TN *Expand_Atomic_Effective_Address(TN *base, TN *displacement, OPS *ops)
{
  if (TN_value(displacement) == 0)
    return base;
  TN *adjusted = Build_TN_Of_Mtype(Pointer_type);
  Build_OP(TOP_addi, adjusted, base, displacement, ops);
  return adjusted;
}

// Match LLVM's A6S ordering for naturally aligned accesses and exchange.
// The GNU by-address variants read the value before the store's leading
// fence or publish the result after the load's trailing fence.
// LW supplies the RV64 ABI sign extension even for unsigned word results.
static void Expand_Atomic_Access(const RV64_ATOMIC_ACCESS &access, TN *result,
                                  const RV64_ATOMIC_HOME_OFFSETS &homes, OPS *ops)
{
  const RV64_ATOMIC_ORDER order = access.order;
  if (access.intrinsic == INTRN_ATOM_SIGNAL_FENCE) {
    if (order != RV64_ATOMIC_RELAXED) {
      Expand_Atomic_Fence(TOP_fwd_bar, ops);
    }
    return;
  }
  if (access.intrinsic == INTRN_ATOM_THREAD_FENCE) {
    switch (order) {
      case RV64_ATOMIC_CONSUME:
      case RV64_ATOMIC_ACQUIRE: Expand_Atomic_Fence(TOP_fence_r_rw, ops); break;
      case RV64_ATOMIC_RELEASE: Expand_Atomic_Fence(TOP_fence_rw_w, ops); break;
      case RV64_ATOMIC_ACQ_REL: Expand_Atomic_Fence(TOP_fence_tso, ops); break;
      case RV64_ATOMIC_SEQ_CST: Expand_Atomic_Fence(TOP_fence_rw_rw, ops); break;
      case RV64_ATOMIC_RELAXED: break;
    }
    return;
  }

  if (access.result_address.formal != NULL) {
    Expand_Atomic_Exchange_To_Address(access, homes, ops);
    return;
  }

  TN *displacement;
  TN *base = Atomic_Memory_Base(access.address, homes, &displacement);
  const TYPE_ID type = Mtype_comparison(access.memory_type);
  const TOP load_opcode = Atomic_Load_TOP(access.memory_type);
  const TOP store_opcode = Atomic_Store_TOP(access.width);
  const bool by_address = access.value_address.formal != NULL;
  const char *name = get_intrinsic_name(access.intrinsic);
  if (access.intrinsic == INTRN_ATOM_LOAD_N || access.intrinsic == INTRN_ATOM_LOAD) {
    if (by_address) {
      result = Build_TN_Of_Mtype(type);
    }
    if (order == RV64_ATOMIC_SEQ_CST) {
      Expand_Atomic_Fence(TOP_fence_rw_rw, ops);
    }
    Build_OP(load_opcode, result, base, displacement, ops);
    Set_OP_volatile(OPS_last(ops));
    if (Get_Trace(TP_CGEXP, 2)) {
      fprintf(TFile, "RV64 atomic load: %s -> %s\n", name, TOP_Name(OP_code(OPS_last(ops))));
    }
    if (order != RV64_ATOMIC_RELAXED) {
      Expand_Atomic_Fence(TOP_fence_r_rw, ops);
    }
    if (by_address) {
      TN *value_displacement;
      TN *value_base = Atomic_Memory_Base(access.value_address, homes, &value_displacement);
      Build_OP(store_opcode, result, value_base, value_displacement, ops);
      Set_OP_volatile(OPS_last(ops));
    }
  } else {
    TN *value;
    if (by_address) {
      TN *value_displacement;
      TN *value_base = Atomic_Memory_Base(access.value_address, homes, &value_displacement);
      value = Build_TN_Of_Mtype(type);
      Build_OP(load_opcode, value, value_base, value_displacement, ops);
      Set_OP_volatile(OPS_last(ops));
    } else {
      value = Expand_Atomic_Value(access.value, access.width, homes, ops);
    }
    if (order != RV64_ATOMIC_RELAXED) {
      Expand_Atomic_Fence(TOP_fence_rw_w, ops);
    }
    Build_OP(store_opcode, value, base, displacement, ops);
    Set_OP_volatile(OPS_last(ops));
    if (Get_Trace(TP_CGEXP, 2)) {
      fprintf(TFile, "RV64 atomic store: %s -> %s\n", name, TOP_Name(OP_code(OPS_last(ops))));
    }
    if (order == RV64_ATOMIC_SEQ_CST) {
      Expand_Atomic_Fence(TOP_fence_rw_rw, ops);
    }
  }
}

// Mark each address-taken operand for a frame home before frame layout.
static void Record_Atomic_Homes(const RV64_ATOMIC_ACCESS &access, RV64_ATOMIC_HOME_OFFSETS &homes)
{
  if (access.address.stack_home) {
    homes[access.address.formal->symbol] = 0;
  }
  if (access.value_address.stack_home) {
    homes[access.value_address.formal->symbol] = 0;
  }
  if (access.result_address.stack_home) {
    homes[access.result_address.formal->symbol] = 0;
  }
}

// Reserve the fixed frame and copy each addressed incoming formal to its home.
static void Expand_Atomic_Frame_Entry(const RV64_Formals &formals,
                                      const RV64_ATOMIC_HOME_OFFSETS &homes, INT64 frame_size, OPS *ops)
{
  if (frame_size != 0) {
    Build_OP(TOP_addi, SP_TN, SP_TN, Gen_Literal_TN(-frame_size, 4), ops);
    for (INT index = 0; index < formals.count; ++index) {
      const RV64_Formal &formal = formals.bindings[index];
      const RV64_ATOMIC_HOME_OFFSETS::const_iterator home = homes.find(formal.symbol);
      if (home != homes.end()) {
        const INT width = TY_size(formal.type);
        Build_OP(Atomic_Store_TOP(width), Bound_Preg_TN(formal.preg, width < 4 ? 4 : width),
                 SP_TN, Gen_Literal_TN(home->second, 4), ops);
      }
    }
  }
}

// Restore the incoming SP after accessing a fixed atomic frame.
static void Expand_Atomic_Frame_Exit(INT64 frame_size, OPS *ops)
{
  if (frame_size != 0) {
    Build_OP(TOP_addi, SP_TN, SP_TN, Gen_Literal_TN(frame_size, 4), ops);
  }
}

// Validate the entire straight-line atomic body before allocating its frame.
// Expand a discarded load as an effectful OP with the zero destination.
static void Emit_Ordered_Atomic_Leaf(const WN *stmt, TYPE_ID result_type, const RV64_Formals &formals)
{
  if (Opt_Level != 0) {
    Reject_Leaf("RV64 CG ordered atomic lowering currently requires -O0");
  }
  std::vector<RV64_ATOMIC_ACCESS> accesses;
  RV64_ATOMIC_HOME_OFFSETS homes;
  for (; stmt != NULL; stmt = WN_next(stmt)) {
    const WN *node = WN_operator(stmt) == OPR_EVAL ? WN_kid0(stmt) : stmt;
    if (!Is_Atomic_Load(node) && !Is_Atomic_Load_To_Address(node) &&
        !Is_Atomic_Exchange_To_Address(node) && !Is_Atomic_Fence(node) && Atomic_Store_Width(node) == 0) {
      break;
    }
    accesses.push_back(Bind_Atomic_Access(node, formals));
    Record_Atomic_Homes(accesses.back(), homes);
  }

  bool return_load = false;
  RV64_ATOMIC_VALUE return_value = {};
  if (result_type == MTYPE_V) {
    if (stmt == NULL || WN_operator(stmt) != OPR_RETURN || WN_next(stmt) != NULL) {
      Reject_Leaf("RV64 CG atomic leaf requires a terminal void return");
    }
  } else {
    const TYPE_ID promoted = Mtype_comparison(result_type);
    // The ABI STID is word-sized for a narrow integer. A narrow atomic load
    // already supplies the language extension through its selected load TOP.
    const WN *value = Terminal_Return_Value(stmt, promoted, true);
    return_load = Is_Atomic_Load(value);
    if (return_load) {
      accesses.push_back(Bind_Atomic_Access(value, formals));
      const TYPE_ID loaded_type = accesses.back().memory_type;
      if ((Is_Narrow_Integer(result_type) && loaded_type != result_type) ||
          MTYPE_byte_size(loaded_type) > MTYPE_byte_size(result_type)) {
        Reject_Leaf("RV64 CG atomic return requires a compatible loaded value");
      }
      Record_Atomic_Homes(accesses.back(), homes);
    } else {
      if (Is_Narrow_Integer(result_type)) {
        Reject_Leaf("RV64 CG narrow atomic leaf requires a direct load result");
      }
      return_value = Bind_Atomic_Value(value, MTYPE_byte_size(result_type), formals);
    }
  }

  const INT64 frame_size = Allocate_Atomic_Homes(homes);
  BB *bb = Begin_Leaf_Block();
  OPS ops = OPS_EMPTY;
  Expand_Atomic_Frame_Entry(formals, homes, frame_size, &ops);
  for (size_t index = 0; index < accesses.size(); ++index) {
    TN *destination = return_load && index + 1 == accesses.size()
                      ? Bound_Preg_TN(First_Int_Preg_Return_Offset) : Zero_TN;
    Expand_Atomic_Access(accesses[index], destination, homes, &ops);
  }
  if (result_type != MTYPE_V && !return_load) {
    const INT width = MTYPE_byte_size(result_type);
    TN *value = Expand_Atomic_Value(return_value, width, homes, &ops);
    Build_OP(width == 4 ? TOP_addiw : TOP_addi, Bound_Preg_TN(First_Int_Preg_Return_Offset),
             value, Gen_Literal_TN(0, 4), &ops);
  }
  Expand_Atomic_Frame_Exit(frame_size, &ops);
  Exp_Return(RA_TN, &ops);
  Emit_Leaf_Block(bb, &ops, false);
}

// Verify the RMW result read using its memory descriptor and promoted carrier.
static bool Is_RMW_Result_Read(const WN *value, TYPE_ID type, PREG_NUM preg, const ST *symbol)
{
  return WN_operator(value) == OPR_LDID && WN_rtype(value) == Mtype_comparison(type) &&
         WN_desc(value) == type &&
         WN_field_id(value) == 0 && ST_class(WN_st(value)) == CLASS_PREG &&
         (symbol == NULL || WN_st(value) == symbol) && WN_load_offset(value) == preg;
}

// Select one generated AMO for each width and pair of architectural order bits.
// RISC-V has no AMOSUB. Use AMOADD with a negated value.
static TOP Native_RMW_Opcode(const ATOMIC_RMW_FORM &form, RV64_ATOMIC_ORDER order)
{
  FmtAssert(form.operation != ATOMIC_RMW_NAND, ("NAND requires an RV64 reservation loop"));
  const INT index = (Atomic_Has_Acquire(order) ? 1 : 0) +
                    (Atomic_Has_Release(order) ? 2 : 0);

#define RV64_RMW_ORDER_SET(op, width) \
  { TOP_##op##_##width, TOP_##op##_##width##_aq, TOP_##op##_##width##_rl, TOP_##op##_##width##_aqrl }
  const TOP opcodes[][2][4] = {
    { RV64_RMW_ORDER_SET(amoswap, w), RV64_RMW_ORDER_SET(amoswap, d) },
    { RV64_RMW_ORDER_SET(amoadd, w), RV64_RMW_ORDER_SET(amoadd, d) },
    { RV64_RMW_ORDER_SET(amoadd, w), RV64_RMW_ORDER_SET(amoadd, d) },
    { RV64_RMW_ORDER_SET(amoand, w), RV64_RMW_ORDER_SET(amoand, d) },
    { RV64_RMW_ORDER_SET(amoor, w), RV64_RMW_ORDER_SET(amoor, d) },
    { RV64_RMW_ORDER_SET(amoxor, w), RV64_RMW_ORDER_SET(amoxor, d) },
  };
#undef RV64_RMW_ORDER_SET
  return opcodes[form.operation][form.width == 8 ? 1 : 0][index];
}

struct RV64_ATOMIC_LANE {
  TN *base;
  TN *shift;
  TN *mask;
};

// Prepare the aligned containing word and bit positions of a natural lane.
static RV64_ATOMIC_LANE Expand_Atomic_Lane(TN *address, INT width, OPS *ops)
{
  TN *base = Build_TN_Of_Mtype(Pointer_type);
  Build_OP(TOP_andi, base, address, Gen_Literal_TN(-4, 4), ops);
  TN *lane = Build_TN_Of_Mtype(MTYPE_I4);
  TN *shift = Build_TN_Of_Mtype(MTYPE_I4);
  Build_OP(TOP_andi, lane, address, Gen_Literal_TN(3, 4), ops);
  Build_OP(TOP_slliw, shift, lane, Gen_Literal_TN(3, 4), ops);
  TN *lane_mask = Build_TN_Of_Mtype(MTYPE_I4);
  if (width == 1) {
    Build_OP(TOP_addi, lane_mask, Zero_TN, Gen_Literal_TN(255, 4), ops);
  } else {
    TN *limit = Build_TN_Of_Mtype(MTYPE_I4);
    Build_OP(TOP_lui, limit, Gen_Literal_TN(16, 4), ops);
    Build_OP(TOP_addiw, lane_mask, limit, Gen_Literal_TN(-1, 4), ops);
  }
  TN *mask = Build_TN_Of_Mtype(MTYPE_I4);
  Build_OP(TOP_sllw, mask, lane_mask, shift, ops);
  RV64_ATOMIC_LANE result = { base, shift, mask };
  return result;
}

// Reduce modulo the lane width and extend in the LP64 integer register.
static void Expand_Atomic_Lane_Result(TN *result, TN *value, TYPE_ID type, OPS *ops)
{
  const INT distance = 64 - MTYPE_bit_size(type);
  TN *high = Build_TN_Of_Mtype(MTYPE_I8);
  Build_OP(TOP_slli, high, value, Gen_Literal_TN(distance, 4), ops);
  Build_OP(MTYPE_signed(type) ? TOP_srai : TOP_srli,
           result, high, Gen_Literal_TN(distance, 4), ops);
}

// Carry a byte or halfword lane through one aligned word update. Masked
// bitwise updates use a native AMO. Other actions stay in a single late OP.
static void Expand_Masked_RMW(const ATOMIC_RMW_FORM &form, TYPE_ID memory_type,
                              RV64_ATOMIC_ORDER order, TOP opcode, TN *result,
                              TN *operand, TN *address, OPS *ops)
{
  const RV64_ATOMIC_LANE lane = Expand_Atomic_Lane(address, form.width, ops);
  TN *shifted = Build_TN_Of_Mtype(MTYPE_I4);
  Build_OP(TOP_sllw, shifted, operand, lane.shift, ops);

  TN *old = Build_TN_Of_Mtype(MTYPE_I4);
  if (opcode == TOP_masked_rmw_w) {
    TN *status = Build_TN_Of_Mtype(MTYPE_I4);
    Build_OP(opcode, old, status, shifted, lane.base, lane.mask, Gen_Literal_TN(order, 4),
             Gen_Literal_TN(form.operation, 4), ops);
  } else {
    TN *update = Build_TN_Of_Mtype(MTYPE_I4);
    Build_OP(TOP_and, update, shifted, lane.mask, ops);
    if (form.operation == ATOMIC_RMW_AND) {
      // Outside the lane, AND needs ones while OR and XOR need zeros.
      TN *other_lanes = Build_TN_Of_Mtype(MTYPE_I4);
      TN *mixed = Build_TN_Of_Mtype(MTYPE_I4);
      Build_OP(TOP_xori, other_lanes, lane.mask, Gen_Literal_TN(-1, 4), ops);
      Build_OP(TOP_or, mixed, update, other_lanes, ops);
      update = mixed;
    }
    Build_OP(opcode, old, update, lane.base, ops);
  }
  Set_OP_volatile(OPS_last(ops));

  if (result != Zero_TN) {
    TN *unshifted = Build_TN_Of_Mtype(MTYPE_I4);
    Build_OP(TOP_srlw, unshifted, old, lane.shift, ops);
    TN *value = unshifted;
    if (form.return_new) {
      TN *updated = Build_TN_Of_Mtype(MTYPE_I4);
      Build_OP(RMW_Update_TOP(form.operation, true), updated, unshifted, operand, ops);
      value = updated;
      if (form.operation == ATOMIC_RMW_NAND) {
        TN *complement = Build_TN_Of_Mtype(MTYPE_I4);
        Build_OP(TOP_xori, complement, value, Gen_Literal_TN(-1, 4), ops);
        value = complement;
      }
    }
    Expand_Atomic_Lane_Result(result, value, memory_type, ops);
  }
}

// Capture the desired value exactly once before the exchange. Write the
// observed bits to the result address even when it aliases the input.
static void Expand_Atomic_Exchange_To_Address(const RV64_ATOMIC_ACCESS &access,
                                             const RV64_ATOMIC_HOME_OFFSETS &homes, OPS *ops)
{
  const TYPE_ID type = Mtype_comparison(access.memory_type);
  TN *desired = Build_TN_Of_Mtype(type);
  TN *old = Build_TN_Of_Mtype(type);
  TN *value_offset;
  TN *value_base = Atomic_Memory_Base(access.value_address, homes, &value_offset);
  Build_OP(Atomic_Load_TOP(access.memory_type), desired, value_base, value_offset, ops);
  Set_OP_volatile(OPS_last(ops));

  TN *target_offset;
  TN *target_base = Atomic_Memory_Base(access.address, homes, &target_offset);
  TN *base = Expand_Atomic_Effective_Address(target_base, target_offset, ops);
  const ATOMIC_RMW_FORM form = { ATOMIC_RMW_EXCHANGE, access.width, false };
  const TOP opcode = access.width < 4 ? TOP_masked_rmw_w : Native_RMW_Opcode(form, access.order);
  if (!ISA_SUBSET_Member(ISA_SUBSET_Value, opcode)) {
    Reject_Leaf("RV64 CG requires an A-extension ISA for atomic exchange");
  }
  if (access.width < 4) {
    Expand_Masked_RMW(form, access.memory_type, access.order, opcode, old, desired, base, ops);
  } else {
    Build_OP(opcode, old, desired, base, ops);
    Set_OP_volatile(OPS_last(ops));
  }
  if (Get_Trace(TP_CGEXP, 2)) {
    fprintf(TFile, "RV64 atomic exchange: %s -> %s\n", get_intrinsic_name(access.intrinsic), TOP_Name(opcode));
  }
  TN *result_offset;
  TN *result_base = Atomic_Memory_Base(access.result_address, homes, &result_offset);
  Build_OP(Atomic_Store_TOP(access.width), old, result_base, result_offset, ops);
  Set_OP_volatile(OPS_last(ops));
}

// Lower one ordered intrinsic and its result transport through the ABI.
// An unused result still performs the operation, while a new-value result
// is computed from the old value and original operand without another read.
// NAND and subword updates carry their reservation through allocation as one OP.
static void Emit_Ordered_RMW(const WN *call, TYPE_ID result_type, const RV64_Formals &formals)
{
  if (Opt_Level != 0) {
    Reject_Leaf("RV64 CG ordered RMW lowering currently requires -O0");
  }
  ATOMIC_RMW_FORM form;
  FmtAssert(ATOMIC_Decode_RMW(WN_intrinsic(call), form), ("unexpected RV64 native RMW intrinsic"));
  Check_Atomic_Parms(call, 3);
  const RV64_ATOMIC_ORDER order = Bind_Atomic_Order(WN_kid2(call));
  const RV64_ATOMIC_ADDRESS address = Bind_Atomic_Address(WN_kid0(call), form.width, true, formals);
  const RV64_ATOMIC_VALUE value = Bind_Atomic_Value(WN_kid0(WN_kid1(call)), form.width, formals);
  const TYPE_ID type = WN_rtype(call);
  const TYPE_ID memory_type = Atomic_Pointee_Type(WN_kid0(call));
  const bool masked = form.width < 4;
  if (Mtype_comparison(memory_type) != type || MTYPE_byte_size(memory_type) != form.width) {
    Reject_Leaf("RV64 CG atomic RMW result does not match the access width");
  }

  const WN *next = WN_next(call);
  PREG_NUM preg = First_Int_Preg_Return_Offset;
  const ST *preg_symbol = NULL;
  if (next != NULL && WN_operator(next) == OPR_STID &&
      ST_class(WN_st(next)) == CLASS_PREG && !Preg_Is_Dedicated(WN_store_offset(next)) &&
      WN_desc(next) == memory_type && WN_field_id(next) == 0 &&
      Is_RMW_Result_Read(WN_kid0(next), memory_type, preg, NULL)) {
    preg = WN_store_offset(next);
    preg_symbol = WN_st(next);
    next = WN_next(next);
  }
  const bool discard = result_type == MTYPE_V;
  if (discard) {
    if (next != NULL && WN_operator(next) == OPR_EVAL &&
        Is_RMW_Result_Read(WN_kid0(next), memory_type, preg, preg_symbol)) {
      next = WN_next(next);
    }
    if (next == NULL || WN_operator(next) != OPR_RETURN || WN_next(next) != NULL) {
      Reject_Leaf("RV64 CG atomic RMW requires a terminal void return for a discarded result");
    }
  } else {
    const WN *returned = Terminal_Return_Value(next, Mtype_comparison(result_type), masked);
    if (result_type != memory_type || !Is_RMW_Result_Read(returned, memory_type, preg, preg_symbol)) {
      Reject_Leaf("RV64 CG atomic RMW requires a direct return of the lowered result");
    }
  }

  const bool word = form.width == 4;
  const bool reservation = form.operation == ATOMIC_RMW_NAND;
  const bool native_bitwise = form.operation == ATOMIC_RMW_AND ||
                              form.operation == ATOMIC_RMW_OR || form.operation == ATOMIC_RMW_XOR;
  TOP opcode;
  if (masked && !native_bitwise) {
    opcode = TOP_masked_rmw_w;
  } else if (reservation) {
    opcode = word ? TOP_nand_rmw_w : TOP_nand_rmw_d;
  } else {
    opcode = Native_RMW_Opcode(form, order);
  }
  if (!ISA_SUBSET_Member(ISA_SUBSET_Value, opcode)) {
    Reject_Leaf("RV64 CG requires an A-extension ISA for atomic RMW expansion");
  }
  RV64_ATOMIC_HOME_OFFSETS homes;
  if (address.stack_home) {
    homes[address.formal->symbol] = 0;
  }
  const INT64 frame_size = Allocate_Atomic_Homes(homes);
  BB *bb = Begin_Leaf_Block();
  OPS ops = OPS_EMPTY;
  Expand_Atomic_Frame_Entry(formals, homes, frame_size, &ops);
  TN *operand = Expand_Atomic_Value(value, form.width, homes, &ops);
  TN *offset;
  TN *base = Atomic_Memory_Base(address, homes, &offset);
  base = Expand_Atomic_Effective_Address(base, offset, &ops);
  if (Get_Trace(TP_CGEXP, 2)) {
    fprintf(TFile, "RV64 atomic RMW: %s -> %s\n", get_intrinsic_name(WN_intrinsic(call)), TOP_Name(opcode));
  }
  TN *result = discard ? Zero_TN : Bound_Preg_TN(First_Int_Preg_Return_Offset);
  if (masked) {
    Expand_Masked_RMW(form, memory_type, order, opcode, result, operand, base, &ops);
    Expand_Atomic_Frame_Exit(frame_size, &ops);
    Exp_Return(RA_TN, &ops);
    Emit_Leaf_Block(bb, &ops, false);
    return;
  }
  TN *update = operand;
  if (form.operation == ATOMIC_RMW_SUBTRACT) {
    update = Build_TN_Of_Mtype(type);
    Build_OP(word ? TOP_subw : TOP_sub, update, Zero_TN, operand, &ops);
  }
  TN *old_value = reservation || (!discard && form.return_new)
                    ? Build_TN_Of_Mtype(type) : result;
  if (reservation) {
    TN *scratch = Build_TN_Of_Mtype(type);
    Build_OP(opcode, old_value, scratch, update, base, Gen_Literal_TN(order, 4), &ops);
  } else {
    Build_OP(opcode, old_value, update, base, &ops);
  }
  Set_OP_volatile(OPS_last(&ops));
  if (!discard && form.return_new) {
    const TOP finish = RMW_Update_TOP(form.operation, word);
    FmtAssert(finish != TOP_UNDEFINED, ("missing arithmetic for RV64 new-value RMW"));
    Build_OP(finish, result, old_value, operand, &ops);
    if (reservation) {
      Build_OP(TOP_xori, result, result, Gen_Literal_TN(-1, 4), &ops);
    }
  } else if (reservation && !discard) {
    Build_OP(TOP_addi, result, old_value, Gen_Literal_TN(0, 4), &ops);
  }
  Expand_Atomic_Frame_Exit(frame_size, &ops);
  Exp_Return(RA_TN, &ops);
  Emit_Leaf_Block(bb, &ops, false);
}

// Adjust the ABI-aligned stack with a legal immediate or a reserved scratch.
static void Adjust_Stack(const char *sp, const char *zero, INT64 delta)
{
  if (ISA_LC_Value_In_Class(delta, LC_simm12)) {
    Emit_Immediate(TOP_addi, sp, sp, delta);
  } else {
    const char *scratch = Leaf_Scratch_Register();
    Emit_Constant(scratch, zero, delta);
    Emit_Instruction(TOP_add, sp, sp, scratch);
  }
}

// Legalize an XLEN access once its stack or pointer-relative offset is known.
static void Emit_Stack_Access(const char *address, const char *zero, TOP opcode,
                              const char *reg, INT64 offset)
{
  const char *base = address;
  const INT encoded = Legalize_Displacement(base, offset, 8, zero);
  if (opcode == TOP_sd) {
    Emit_Store(opcode, reg, base, encoded);
  } else {
    Emit_Immediate(opcode, reg, base, encoded);
  }
}

// Materialize an XLEN literal, incoming formal, or whole aggregate field.
// The frame delta recovers the entry stack pointer after adjustment.
static const char *Emit_XLEN_Value(const WN *value, const RV64_Formals &formals,
                                   TYPE_ID type, const char *scratch, INT64 frame,
                                   const char *sp, const char *zero)
{
  if (WN_operator(value) == OPR_INTCONST && WN_rtype(value) == type) {
    Emit_Constant(scratch, zero, WN_const_val(value));
    return scratch;
  }
  if (WN_operator(value) == OPR_LDID && WN_rtype(value) == type && WN_desc(value) == type) {
    for (INT index = 0; index < formals.count; ++index) {
      const RV64_Formal &formal = formals.bindings[index];
      if (formal.symbol != WN_st_idx(value) || TY_kind(formal.type) != KIND_STRUCT) {
        continue;
      }
      const INT64 offset = WN_load_offset(value);
      if (offset < 0 || offset % 8 != 0 || UINT64(offset) >= TY_size(formal.type) ||
          (WN_field_id(value) != 0 && WN_field_id(value) != UINT64(offset / 8 + 1))) {
        Reject_Leaf("RV64 CG requires a whole XLEN aggregate field read");
      }
      const INT64 stack_offset = formal.stack_offset + offset;
      if (stack_offset < 0) {
        const INT reg = First_Int_Preg_Param_Offset - 1 +
                        (stack_offset + Formal_Save_Area_Size) / 8;
        return ABI_PROPERTY_Reg_Name(ISA_REGISTER_CLASS_integer, reg);
      }
      Emit_Stack_Access(sp, zero, TOP_ld, scratch, frame + stack_offset);
      return scratch;
    }
  }
  const RV64_Formal &binding = formals.bindings[Formal_Index(value, formals, type, type)];
  if (binding.reg != NULL) {
    return binding.reg;
  }
  Emit_Stack_Access(sp, zero, TOP_ld, scratch, frame + binding.stack_offset);
  return scratch;
}

// Emit a terminal XLEN expression after binding register and stack inputs.
// Two scratch registers keep independent operands live until the ALU op.
static void Emit_Stack_Argument_Return(const WN *body, TYPE_ID type,
                                        const RV64_Formals &formals, const char *result,
                                        const char *zero, const char *return_address)
{
  const WN *next;
  const WN *value = Return_Value(body, type, next);
  if (next != NULL) {
    Reject_Leaf("RV64 CG requires a terminal scalar return for stack arguments");
  }
  const ISA_REGISTER_CLASS gpr = ISA_REGISTER_CLASS_integer;
  const char *sp = ABI_PROPERTY_Reg_Name(gpr, 2);
  const char *first_scratch = ABI_PROPERTY_Reg_Name(gpr, 6);
  const char *second_scratch = ABI_PROPERTY_Reg_Name(gpr, 7);
  const TOP binary = Select_Binary_TOP(WN_operator(value), type);
  if (binary != TOP_UNDEFINED) {
    const char *left = Emit_XLEN_Value(WN_kid0(value), formals, type, first_scratch, 0, sp, zero);
    const char *right = Emit_XLEN_Value(WN_kid1(value), formals, type, second_scratch, 0, sp, zero);
    Emit_Instruction(binary, result, left, right);
  } else {
    const char *reg = Emit_XLEN_Value(value, formals, type, first_scratch, 0, sp, zero);
    if (strcmp(result, reg) != 0) {
      Emit_Immediate(TOP_addi, result, reg, 0);
    }
  }
  Emit_Immediate(TOP_jalr, zero, return_address, 0);
}

// Read one lowered U8 access through the va_start address. The relative
// offset from the last named formal crosses into the incoming stack area.
static const char *Emit_Vararg_Value(const WN *value, const RV64_Formals &formals,
                                    const char *scratch, INT64 frame,
                                    const char *sp, const char *zero)
{
  const RV64_Formal &last = formals.bindings.back();
  if (WN_operator(value) == OPR_LDID && WN_st_idx(value) == last.symbol &&
      WN_rtype(value) == MTYPE_U8 && WN_desc(value) == MTYPE_U8 &&
      WN_field_id(value) == 0 && WN_load_offset(value) > 0 &&
      WN_load_offset(value) % 8 == 0) {
    const INT64 displacement = INT64(WN_load_offset(value)) + last.stack_offset + frame;
    Emit_Stack_Access(sp, zero, TOP_ld, scratch, displacement);
    return scratch;
  }
  return Emit_XLEN_Value(value, formals, MTYPE_U8, scratch, frame, sp, zero);
}

// Materialize the entry-lowered save area directly below the incoming SP.
// Validate each shared-lowering register copy before emitting the prologue.
static void Emit_Variadic_Return(const WN *body, const RV64_Formals &formals,
                                 const char *result, const char *zero,
                                 const char *return_address)
{
  if (formals.bindings.empty()) {
    Reject_Leaf("RV64 CG requires a named variadic formal");
  }
  const RV64_Formal &last = formals.bindings.back();
  const ISA_REGISTER_CLASS gpr = ISA_REGISTER_CLASS_integer;
  const char *sp = ABI_PROPERTY_Reg_Name(gpr, 2);
  const INT first_unused = First_Int_Preg_Param_Offset + formals.count;
  const INT past_last = Last_Int_Preg_Param_Offset + 1;
  const INT save_bytes = first_unused < past_last ? 8 * (past_last - first_unused) : 0;
  const INT frame = (save_bytes + 15) & -16;

  for (INT preg = first_unused; preg < past_last; ++preg) {
    if (body == NULL || WN_operator(body) != OPR_STID || WN_desc(body) != MTYPE_I8 ||
        WN_store_offset(body) != 0 || ST_base_idx(WN_st(body)) != last.symbol ||
        ST_ofst(WN_st(body)) != 8 * (preg - last.preg)) {
      Reject_Leaf("RV64 CG expected a variadic register save into its LP64 slot");
    }
    const WN *input = WN_kid0(body);
    if (WN_operator(input) != OPR_LDID || WN_rtype(input) != MTYPE_I8 ||
        WN_desc(input) != MTYPE_I8 || ST_class(WN_st(input)) != CLASS_PREG ||
        WN_load_offset(input) != preg) {
      Reject_Leaf("RV64 CG expected an LP64 variadic argument PREG");
    }
    body = WN_next(body);
  }
  const WN *next;
  const WN *value = Return_Value(body, MTYPE_U8, next);
  if (next != NULL) {
    Reject_Leaf("RV64 CG requires a terminal scalar variadic return");
  }

  if (frame != 0) {
    Adjust_Stack(sp, zero, -frame);
    for (INT preg = first_unused; preg < past_last; ++preg) {
      Emit_Stack_Access(sp, zero, TOP_sd, ABI_PROPERTY_Reg_Name(gpr, preg - 1),
                        frame + 8 * (preg - past_last));
    }
  }
  const char *first = ABI_PROPERTY_Reg_Name(gpr, 6);
  const char *second = ABI_PROPERTY_Reg_Name(gpr, 7);
  const TOP binary = Select_Binary_TOP(WN_operator(value), MTYPE_U8);
  if (binary != TOP_UNDEFINED) {
    const char *left = Emit_Vararg_Value(WN_kid0(value), formals, first, frame, sp, zero);
    const char *right = Emit_Vararg_Value(WN_kid1(value), formals, second, frame, sp, zero);
    Emit_Instruction(binary, result, left, right);
  } else {
    const char *reg = Emit_Vararg_Value(value, formals, first, frame, sp, zero);
    if (strcmp(result, reg) != 0) {
      Emit_Immediate(TOP_addi, result, reg, 0);
    }
  }
  if (frame != 0) {
    Adjust_Stack(sp, zero, frame);
  }
  Emit_Immediate(TOP_jalr, zero, return_address, 0);
}

// Emit the prevalidated expression left first. Spill and reload across a
// binary right subtree, which would otherwise overwrite the left result.
static void Emit_Stack_Expression(const WN *value, const RV64_Stack_Expression &stack,
                                  const char *dest, const char *other, unsigned depth)
{
  const OPERATOR op = WN_operator(value);
  if (op == OPR_INTCONST) {
    Emit_Constant(dest, stack.zero, WN_const_val(value));
  } else if (op == OPR_LDID) {
    if (WN_st_idx(value) == stack.local) {
      Emit_Stack_Access(stack.sp, stack.zero, TOP_ld, dest, stack.local_offset);
    } else {
      const char *reg = Formal_Register(value, stack.formals, MTYPE_U8, MTYPE_U8);
      Emit_Immediate(TOP_addi, dest, reg, 0);
    }
  } else {
    const WN *right = WN_kid1(value);
    Emit_Stack_Expression(WN_kid0(value), stack, dest, other, depth);
    if (Stack_Operator(WN_operator(right)) != TOP_UNDEFINED) {
      FmtAssert(depth < stack.spills.size(), ("RV64 expression spill exceeds its frame plan"));
      const INT64 spill = stack.spills[depth];
      Emit_Stack_Access(stack.sp, stack.zero, TOP_sd, dest, spill);
      Emit_Stack_Expression(right, stack, other, dest, depth + 1);
      Emit_Stack_Access(stack.sp, stack.zero, TOP_ld, dest, spill);
    } else {
      Emit_Stack_Expression(right, stack, other, dest, depth);
    }
    Emit_Instruction(Stack_Operator(op), dest, dest, other);
  }
}

// Admit a fixed local array with one initialized U8 element and a terminal
// expression. Allocate both the local and the compiler-created spill slots
// through shared data layout before selecting any stack displacement.
static void Emit_Stack_Leaf(const WN *store, const RV64_Formals &formals,
                             const char *result, const char *zero, const char *return_address)
{
  ST *local = WN_st(store);
  const TY_IDX array = ST_type(local);
  const WN_OFFSET element = WN_store_offset(store);
  if (TY_kind(array) != KIND_ARRAY || ST_sclass(local) != SCLASS_AUTO ||
      ST_level(local) != CURRENT_SYMTAB || TY_mtype(TY_AR_etype(array)) != MTYPE_U8 ||
      TY_is_volatile(TY_AR_etype(array)) || TY_align(array) < 8 ||
      TY_size(array) < 8 || element < 0 || element % 8 != 0 ||
      static_cast<UINT64>(element) > TY_size(array) - 8 ||
      WN_desc(store) != MTYPE_U8 || WN_field_id(store) != 0 || TY_is_volatile(WN_ty(store)) ||
      (Current_PU_Stack_Model != SMODEL_SMALL && Current_PU_Stack_Model != SMODEL_LARGE)) {
    Reject_Leaf("RV64 CG requires an aligned element in a fixed local array");
  }
  const char *initial = Formal_Register(WN_kid0(store), formals, MTYPE_U8, MTYPE_U8);
  const WN *next;
  const WN *value = Return_Value(WN_next(store), MTYPE_U8, next);
  if (next != NULL) {
    Reject_Leaf("RV64 CG requires the return to end the stack leaf");
  }

  const ISA_REGISTER_CLASS gpr = ISA_REGISTER_CLASS_integer;
  FmtAssert(ABI_PROPERTY_Is_stack_ptr(gpr, 2), ("invalid RV64 stack pointer register"));
  RV64_Stack_Expression stack(formals, ST_st_idx(local), element,
                              ABI_PROPERTY_Reg_Name(gpr, 2), zero);
  const unsigned spill_count = Count_Stack_Spills(value, stack);
  Allocate_Object(local);
  std::vector<ST *> slots;
  for (unsigned i = 0; i < spill_count; ++i) {
    ST *slot = Gen_Temp_Symbol(MTYPE_To_TY(MTYPE_U8), "rv64_spill");
    Allocate_Temp_To_Memory(slot);
    slots.push_back(slot);
  }
  const INT64 frame_size = Finalize_Stack_Frame();
  FmtAssert(frame_size >= 16 && frame_size % 16 == 0, ("invalid RV64 fixed frame size"));
  stack.local_offset = Stack_Displacement(local, element, frame_size);
  for (unsigned i = 0; i < spill_count; ++i) {
    stack.spills.push_back(Stack_Displacement(slots[i], 0, frame_size));
  }

  const char *left = Leaf_Temporary_Register(6);
  const char *right = Leaf_Temporary_Register(7);
  Adjust_Stack(stack.sp, stack.zero, -frame_size);
  Emit_Stack_Access(stack.sp, stack.zero, TOP_sd, initial, stack.local_offset);
  Emit_Stack_Expression(value, stack, left, right, 0);
  Emit_Immediate(TOP_addi, result, left, 0);
  Adjust_Stack(stack.sp, stack.zero, frame_size);
  Emit_Immediate(TOP_jalr, zero, return_address, 0);
}

// Resolve a lowered base and displacement to a word emitted by this phase,
// or to an external declaration at offset zero. Only exact words qualify.
static const ST *PC_Relative_Data_Symbol(const ST *base, WN_OFFSET offset, TY_IDX type)
{
  if (offset == 0 && ST_sclass(base) == SCLASS_EXTERN &&
      Plain_Global_Data(base, Target_ABI == ABI_lp64d) && ST_type(base) == type) {
    return base;
  }
  for (std::vector<ST_IDX>::const_iterator iter = emitted_data_symbols.begin();
       iter != emitted_data_symbols.end(); ++iter) {
    ST *symbol = &St_Table[*iter];
    if (ST_type(symbol) != type) {
      continue;
    }
    if (symbol == base && offset == 0) {
      return symbol;
    }
    if (ST_class(base) == CLASS_BLOCK) {
      ST *section;
      INT64 section_offset;
      Base_Symbol_And_Offset_For_Addressing(symbol, 0, &section, &section_offset);
      if (section == base && section_offset == offset) {
        return symbol;
      }
    }
  }
  Reject_Leaf("RV64 CG PC-relative load requires a plain global data symbol");
  return NULL;
}

// Read an aligned U8 global through a medany pair, the PIC GOT, or the
// initial-exec TLS GOT. Shared lowering supplies ILOAD(LDA). GAS and the
// linker resolve the targeted pair using the same AUIPC-site anchor.
static void Emit_PC_Relative_Return(const WN *load, const char *procedure, const char *result,
                                    const char *zero, const char *return_address)
{
  const WN *address = WN_kid0(load);
  const TY_IDX type = WN_ty(load);
  const TY_IDX pointer = WN_load_addr_ty(load);
  if (WN_desc(load) != MTYPE_U8 || WN_field_id(load) != 0 ||
      TY_kind(type) != KIND_SCALAR || TY_mtype(type) != MTYPE_U8 ||
      TY_align(type) < 8 || TY_is_volatile(type) ||
      TY_kind(pointer) != KIND_POINTER || TY_pointed(pointer) != type ||
      WN_operator(address) != OPR_LDA || WN_rtype(address) != Pointer_type ||
      WN_lda_offset(address) != 0 || WN_field_id(address) != 0 || WN_ty(address) != pointer) {
    Reject_Leaf("RV64 CG requires a naturally aligned U8 load at a symbol address");
  }
  // Generic lowering can rewrite a definition into a section-relative ILOAD.
  // Recover its symbol using the same layout query so GAS owns final offsets.
  const ST *symbol = PC_Relative_Data_Symbol(WN_st(address), WN_load_offset(load), type);
  const char *name = ST_name(symbol);
  const bool tls = ST_is_thread_local(symbol);
  const bool got = Target_ABI == ABI_lp64d && (Gen_PIC_Shared || Gen_PIC_Call_Shared) &&
                   ST_is_preemptible(symbol);
  if (tls && (Target_ABI != ABI_lp64d || ST_tls_model(symbol) != TLS_INITIAL_EXEC)) {
    Reject_Leaf("RV64 CG requires the LP64D initial-exec model for this TLS reference");
  }

  // LO12 names the AUIPC site. The linker uses that site's PC and HI20 result.
  const std::string label = std::string(".Lrv64_pcrel_") + procedure;
  if (got && !tls) {
    // The supported GNU assembler expands PIC LA into the GOT pair and
    // emits its private anchor even on versions without a GOT HI20 modifier.
    fprintf(assembly_stream, " .option push\n .option pic\n la %s,%s\n .option pop\n",
            result, name);
  } else {
    const char *modifier = tls ? "%tls_ie_pcrel_hi(" : "%pcrel_hi(";
    const std::string high = std::string(modifier) + name + ")";
    const std::string low = std::string("%pcrel_lo(") + label + ")";
    const char *results[] = {result};
    const char *operands[] = {high.c_str()};
    fprintf(assembly_stream, "%s:\n", label.c_str());
    Emit_Selected(TOP_auipc, results, operands);
    Emit_Instruction(TOP_ld, result, result, low.c_str());
  }
  if (tls) {
    const char *tp = ABI_PROPERTY_Reg_Name(ISA_REGISTER_CLASS_integer, 4);
    Emit_Instruction(TOP_add, result, result, tp);
  }
  if (tls || got) {
    Emit_Instruction(TOP_ld, result, result, "0");
  }
  Emit_Immediate(TOP_jalr, zero, return_address, 0);
}

// Recognize the lowered prefix for a one-argument indirect call or a
// two-argument direct call. The caller validates the copies and signature.
static const WN *Call_After_Copies(const WN *body)
{
  if (body == NULL || WN_operator(body) != OPR_STID) {
    return NULL;
  }
  const WN *second = WN_next(body);
  if (second != NULL && WN_operator(second) == OPR_ICALL) {
    return second;
  }
  if (second == NULL || WN_operator(second) != OPR_STID) {
    return NULL;
  }
  const WN *call = WN_next(second);
  return call != NULL && WN_operator(call) == OPR_CALL ? call : NULL;
}

// Bind scalar actuals to LP64 registers and validate the lowered copies
// against the call's formal reads. For ICALL the final kid is the target.
static void Bind_Call_Arguments(const WN *call, const WN *copy,
                                const RV64_Formals &formals, TY_IDX prototype, INT count,
                                const char *sources[2], const char *destinations[2])
{
  const TY_IDX u8 = MTYPE_To_TY(MTYPE_U8);
  const INT target_kids = WN_operator(call) == OPR_ICALL ? 1 : 0;
  if (prototype == 0 || TY_kind(prototype) != KIND_FUNCTION || TY_tylist(prototype) == 0 ||
      !TY_has_prototype(prototype) || TY_is_varargs(prototype) ||
      TY_ret_type(prototype) != u8 || WN_rtype(call) != MTYPE_U8 ||
      WN_kid_count(call) != count + target_kids) {
    Reject_Leaf("RV64 CG requires a fixed U8 call with the expected argument count");
  }
  Setup_Output_Parameter_Locations(prototype);
  const ISA_REGISTER_CLASS gpr = ISA_REGISTER_CLASS_integer;
  TYLIST_IDX param = TY_parms(prototype);
  for (INT index = 0; index < count; ++index, ++param) {
    const WN *parm = WN_kid(call, index);
    if (TYLIST_type(Tylist_Table[param]) != u8 || WN_operator(parm) != OPR_PARM ||
        WN_rtype(parm) != MTYPE_U8 || WN_ty(parm) != u8 || !WN_Parm_By_Value(parm)) {
      Reject_Leaf("RV64 CG requires U8 value arguments matching the callee prototype");
    }
    const PLOC location = Get_Output_Parameter_Location(u8);
    const INT reg = PLOC_reg(location) - 1;
    FmtAssert(reg >= 0 && reg < 32 && ABI_PROPERTY_Is_func_arg(gpr, reg),
              ("invalid RV64 outgoing LP64 register"));
    const char *source = Formal_Register(WN_kid0(parm), formals, MTYPE_U8, MTYPE_U8);
    if (ST_class(WN_st(copy)) != CLASS_PREG || WN_desc(copy) != MTYPE_I8 ||
        WN_field_id(copy) != 0 || WN_store_offset(copy) != PLOC_reg(location) ||
        strcmp(Formal_Register(WN_kid0(copy), formals, MTYPE_U8, MTYPE_U8), source) != 0) {
      Reject_Leaf("RV64 CG call arguments do not match the lowered output PREGs");
    }
    sources[index] = source;
    destinations[index] = ABI_PROPERTY_Reg_Name(gpr, reg);
    copy = WN_next(copy);
  }
  if (TYLIST_type(Tylist_Table[param]) != 0) {
    Reject_Leaf("RV64 CG call arguments do not match the declared arity");
  }
}

// Emit the validated argument copies in dependency order. A source
// displaced by the copies can already reside in the call-preserved register.
static void Emit_Call_Copies(INT count, const char *sources[2], const char *destinations[2])
{
  const INT first = count == 2 && strcmp(sources[1], destinations[0]) == 0 ? 1 : 0;
  for (INT order = 0; order < count; ++order) {
    const INT index = order == 0 ? first : 1 - first;
    if (strcmp(sources[index], destinations[index]) != 0) {
      Emit_Immediate(TOP_addi, destinations[index], sources[index], 0);
    }
  }
}

// Find the call result and the incoming formals actually used after the
// call. Addition is modulo XLEN, so its tree may be emitted as a flat sum.
static void Collect_Call_Sum(const WN *value, ST_IDX local, const RV64_Formals &formals,
                             bool &uses_result, bool live[2])
{
  if (WN_operator(value) == OPR_ADD && WN_rtype(value) == MTYPE_U8) {
    Collect_Call_Sum(WN_kid0(value), local, formals, uses_result, live);
    Collect_Call_Sum(WN_kid1(value), local, formals, uses_result, live);
    return;
  }
  if (!uses_result && Is_U8_Symbol_Read(value, local)) {
    uses_result = true;
    return;
  }
  for (INT index = 0; index < 2; ++index) {
    if (!live[index] && Is_U8_Symbol_Read(value, formals.bindings[index].symbol)) {
      Formal_Register(value, formals, MTYPE_U8, MTYPE_U8);
      live[index] = true;
      return;
    }
  }
  Reject_Leaf("RV64 CG requires a sum of the call result and distinct live formals");
}

// Return the local symbol that receives the lowered U8 call-result PREG.
static ST_IDX Scalar_Call_Result(const WN *save)
{
  if (save == NULL || WN_operator(save) != OPR_STID || WN_desc(save) != MTYPE_U8 ||
      WN_store_offset(save) != 0 || WN_field_id(save) != 0 || TY_is_volatile(WN_ty(save))) {
    Reject_Leaf("RV64 CG requires a local copy of the scalar call result");
  }
  const ST *local = WN_st(save);
  const WN *read = WN_kid0(save);
  if (ST_class(local) != CLASS_VAR || ST_sclass(local) != SCLASS_AUTO ||
      ST_level(local) != CURRENT_SYMTAB || TY_mtype(ST_type(local)) != MTYPE_U8 ||
      TY_is_volatile(ST_type(local)) || WN_operator(read) != OPR_LDID ||
      WN_rtype(read) != MTYPE_U8 || WN_desc(read) != MTYPE_U8 ||
      ST_class(WN_st(read)) != CLASS_PREG ||
      WN_load_offset(read) != First_Int_Preg_Return_Offset || WN_field_id(read) != 0) {
    Reject_Leaf("RV64 CG requires a direct read of the LP64 call result register");
  }
  return ST_st_idx(local);
}

// Resolve a direct call target admitted by the static assembly path.
static const ST *Direct_Call_Target(const WN *call)
{
  const ST *callee = WN_st(call);
  if (ST_class(callee) != CLASS_FUNC ||
      (ST_sclass(callee) != SCLASS_EXTERN && ST_sclass(callee) != SCLASS_TEXT) ||
      !Plain_Assembler_Name(ST_name(callee))) {
    Reject_Leaf("RV64 CG requires a plain direct-call symbol");
  }
  return callee;
}

// Recover a scalar argument from shared lowering's LP64 GPR bitcast.
static const WN *Forwarding_Actual(const WN *value, TYPE_ID type)
{
  if (Target_ABI == ABI_lp64 && RV64_Real_Registers_Enabled(type) &&
      WN_operator(value) == OPR_TAS && MTYPE_is_integral(WN_rtype(value))) {
    return WN_kid0(value);
  }
  return value;
}

// Verify that every outgoing named argument already occupies the same
// ABI register as its incoming formal. Return the direct call after
// consuming the shared lowering copies, or NULL when the body is a leaf.
static const WN *Scalar_Forwarding_Call(const WN *body, const RV64_Formals &formals, TYPE_ID type)
{
  const WN *call = body;
  for (INT index = 0; index < formals.count && call != NULL; ++index) {
    if (WN_operator(call) != OPR_STID) {
      return NULL;
    }
    call = WN_next(call);
  }
  if (call == NULL || WN_operator(call) != OPR_CALL) {
    return NULL;
  }
  const ST *callee = Direct_Call_Target(call);
  const TY_IDX prototype = ST_pu_type(callee);
  if (TY_mtype(TY_ret_type(prototype)) != type || WN_rtype(call) != type ||
      !TY_has_prototype(prototype) || TY_is_varargs(prototype) ||
      WN_kid_count(call) != formals.count) {
    Reject_Leaf("RV64 CG requires an identical direct forwarding signature");
  }
  TYLIST_IDX parameter = TY_parms(prototype);
  for (INT index = 0; index < formals.count; ++index, ++parameter, body = WN_next(body)) {
    const RV64_Formal &formal = formals.bindings[index];
    const TYPE_ID mtype = TY_mtype(formal.type);
    const WN *parm = WN_kid(call, index);
    const bool integer_carrier = Target_ABI == ABI_lp64 && RV64_Real_Registers_Enabled(mtype);
    const TYPE_ID move_type = mtype == MTYPE_U8 || integer_carrier ? MTYPE_I8 : mtype;
    if (Tylist_Table[parameter] != formal.type || formal.reg == NULL ||
        ST_class(WN_st(body)) != CLASS_PREG ||
        (WN_desc(body) != mtype && WN_desc(body) != move_type &&
         !(integer_carrier && WN_desc(body) == MTYPE_I4)) ||
        WN_store_offset(body) != formal.preg || WN_field_id(body) != 0 ||
        WN_operator(parm) != OPR_PARM || WN_ty(parm) != formal.type ||
        WN_rtype(parm) != mtype || !WN_Parm_By_Value(parm)) {
      Reject_Leaf("RV64 CG requires matching named forwarding registers");
    }
    const WN *input = Forwarding_Actual(WN_kid0(body), mtype);
    const WN *argument = Forwarding_Actual(WN_kid0(parm), mtype);
    // Lowering may fold the GPR bitcast into an integer-typed LDID.
    const TYPE_ID bits = mtype == MTYPE_F4 ? MTYPE_I4 : MTYPE_I8;
    const bool bit_load = integer_carrier && WN_operator(input) == OPR_LDID &&
        WN_rtype(input) == bits && WN_desc(input) == bits && WN_ty(input) == formal.type &&
        WN_field_id(input) == 0 && Matches_Entry_Formal(input, formal);
    if ((!bit_load && Formal_Index(input, formals, mtype, mtype) != index) ||
        (WN_operator(argument) != OPR_LDID || WN_rtype(argument) != mtype ||
         WN_desc(argument) != mtype || WN_field_id(argument) != 0 ||
         (!Matches_Entry_Formal(argument, formal) &&
          (ST_class(WN_st(argument)) != CLASS_PREG || WN_load_offset(argument) != formal.preg)))) {
      Reject_Leaf("RV64 CG requires the original arguments in forwarding order");
    }
  }
  const WN *next;
  const WN *value = Return_Value(WN_next(call), type, next);
  const PREG_NUM result_preg = RV64_LP64D_Real(type)
      ? First_Float_Preg_Return_Offset : First_Int_Preg_Return_Offset;
  if (Tylist_Table[parameter] != 0 || next != NULL ||
      WN_operator(value) != OPR_LDID || WN_desc(value) != type ||
      ST_class(WN_st(value)) != CLASS_PREG || WN_field_id(value) != 0 ||
      WN_load_offset(value) != result_preg) {
    Reject_Leaf("RV64 CG requires the forwarded value in the ABI result register");
  }
  return call;
}

// Emit one direct call with an aligned frame and matching CFI. Leave its
// result in the ABI return register.
static void Emit_Scalar_Forward(const WN *call, const char *zero, const char *ra)
{
  const char *sp = ABI_PROPERTY_Reg_Name(ISA_REGISTER_CLASS_integer, 2);
  Set_Frame_Has_Calls(TRUE);
  ST *ra_slot = Gen_Temp_Symbol(MTYPE_To_TY(MTYPE_U8), "rv64_saved_ra");
  Allocate_Temp_To_Memory(ra_slot);
  const INT64 frame = Finalize_Stack_Frame();
  const INT64 offset = Stack_Displacement(ra_slot, 0, frame);
  Adjust_Stack(sp, zero, -frame);
  fprintf(assembly_stream, " .cfi_def_cfa_offset %lld\n", static_cast<long long>(frame));
  Emit_Stack_Access(sp, zero, TOP_sd, ra, offset);
  fprintf(assembly_stream, " .cfi_offset 1,%lld\n", static_cast<long long>(offset - frame));
  const char *plt = Gen_PIC_Shared || Gen_PIC_Call_Shared ? "@plt" : "";
  fprintf(assembly_stream, " call %s%s\n", ST_name(WN_st(call)), plt);
  Emit_Stack_Access(sp, zero, TOP_ld, ra, offset);
  fputs(" .cfi_restore 1\n", assembly_stream);
  Adjust_Stack(sp, zero, frame);
  fputs(" .cfi_def_cfa_offset 0\n", assembly_stream);
  if (rv64_compressed) {
    fprintf(assembly_stream, " c.jr %s\n", ra);
  } else {
    Emit_Immediate(TOP_jalr, zero, ra, 0);
  }
}

// Emit a fixed frame for one direct or indirect call followed by a scalar
// return. Live formals use s1/s2. Their original contents and ra use frame slots.
static void Emit_Call_Return(const WN *call, const WN *copies, const RV64_Formals &formals,
                             const char *result, const char *zero, const char *return_address)
{
  if (formals.count != 2 || Current_PU_Stack_Model == SMODEL_DYNAMIC) {
    Reject_Leaf("RV64 CG requires two incoming formals and a fixed call frame");
  }
  const bool indirect = WN_operator(call) == OPR_ICALL;
  const INT count = indirect ? 1 : 2;
  const char *target = NULL;
  TY_IDX prototype;
  if (indirect) {
    prototype = WN_ty(call);
  } else {
    const ST *callee = Direct_Call_Target(call);
    target = ST_name(callee);
    prototype = ST_pu_type(callee);
  }
  const char *sources[2];
  const char *destinations[2];
  Bind_Call_Arguments(call, copies, formals, prototype, count, sources, destinations);
  if (indirect) {
    const WN *address = WN_kid(call, count);
    const TY_IDX pointer = formals.bindings[0].type;
    if (TY_kind(pointer) != KIND_POINTER || TY_pointed(pointer) != prototype ||
        WN_operator(address) != OPR_LDID || WN_st_idx(address) != formals.bindings[0].symbol ||
        WN_rtype(address) != Pointer_type || WN_desc(address) != Pointer_type ||
        WN_load_offset(address) != 0 || WN_field_id(address) != 0 || WN_ty(address) != pointer) {
      Reject_Leaf("RV64 CG indirect call requires a direct read of its typed function pointer");
    }
  }

  const WN *save = WN_next(call);
  const ST_IDX local = Scalar_Call_Result(save);
  const WN *next;
  const WN *value = Return_Value(WN_next(save), MTYPE_U8, next);
  bool uses_result = false;
  bool live[2] = {};
  Collect_Call_Sum(value, local, formals, uses_result, live);
  if (next != NULL || !uses_result || (!live[0] && !live[1])) {
    Reject_Leaf("RV64 CG requires a terminal sum with a value live across the call");
  }

  const ISA_REGISTER_CLASS gpr = ISA_REGISTER_CLASS_integer;
  FmtAssert(ABI_PROPERTY_Is_stack_ptr(gpr, 2), ("invalid RV64 stack pointer"));
  const char *sp = ABI_PROPERTY_Reg_Name(gpr, 2);
  const TY_IDX u8 = MTYPE_To_TY(MTYPE_U8);
  Set_Frame_Has_Calls(TRUE);
  ST *ra_slot = Gen_Temp_Symbol(u8, "rv64_saved_ra");
  Allocate_Temp_To_Memory(ra_slot);

  const INT saved_regs[] = {9, 18};  // s1 and s2
  const char *saved[2] = {};
  ST *saved_slots[2] = {};
  for (INT index = 0; index < 2; ++index) {
    if (live[index]) {
      const INT reg = saved_regs[index];
      FmtAssert(ABI_PROPERTY_Is_callee(gpr, reg) && ABI_PROPERTY_Is_allocatable(gpr, reg),
                ("invalid RV64 call-preserved register"));
      saved[index] = ABI_PROPERTY_Reg_Name(gpr, reg);
      saved_slots[index] = Gen_Temp_Symbol(u8, "rv64_saved_argument");
      Allocate_Temp_To_Memory(saved_slots[index]);
    }
  }
  const INT64 frame = Finalize_Stack_Frame();
  FmtAssert(frame >= 16 && frame % 16 == 0, ("invalid RV64 non-leaf frame alignment"));
  const INT64 ra_offset = Stack_Displacement(ra_slot, 0, frame);
  INT64 saved_offsets[2] = {};
  Adjust_Stack(sp, zero, -frame);
  Emit_Stack_Access(sp, zero, TOP_sd, return_address, ra_offset);
  for (INT index = 0; index < 2; ++index) {
    if (live[index]) {
      saved_offsets[index] = Stack_Displacement(saved_slots[index], 0, frame);
      Emit_Stack_Access(sp, zero, TOP_sd, saved[index], saved_offsets[index]);
      Emit_Immediate(TOP_addi, saved[index], formals.bindings[index].reg, 0);
      for (INT arg = 0; arg < count; ++arg) {
        if (strcmp(sources[arg], formals.bindings[index].reg) == 0) {
          sources[arg] = saved[index];
        }
      }
    }
  }
  const char *address_register = NULL;
  if (indirect) {
    // Stack accesses above may use t0. Capture the pointer now, before
    // the outgoing argument overwrites a0, and consume t0 in the call.
    address_register = Leaf_Scratch_Register();
    Emit_Immediate(TOP_addi, address_register, formals.bindings[0].reg, 0);
  }
  Emit_Call_Copies(count, sources, destinations);
  if (indirect) {
    Emit_Immediate(TOP_jalr, return_address, address_register, 0);
  } else {
    // GNU as emits a PC-relative call relocation for static linking.
    fprintf(assembly_stream, " call %s\n", target);
  }
  for (INT index = 0; index < 2; ++index) {
    if (live[index]) {
      Emit_Instruction(TOP_add, result, result, saved[index]);
      Emit_Stack_Access(sp, zero, TOP_ld, saved[index], saved_offsets[index]);
    }
  }
  Emit_Stack_Access(sp, zero, TOP_ld, return_address, ra_offset);
  Adjust_Stack(sp, zero, frame);
  Emit_Immediate(TOP_jalr, zero, return_address, 0);
}

// Find a direct call using wide scalar, variadic, or aggregate placement.
// Emission verifies the argument copies before publishing the procedure.
static const WN *Wide_Call_After_Copies(const WN *body)
{
  while (body != NULL && (WN_operator(body) == OPR_STID || WN_operator(body) == OPR_ISTORE)) {
    body = WN_next(body);
  }
  if (body == NULL || WN_operator(body) != OPR_CALL) {
    return NULL;
  }
  if (WN_kid_count(body) > 2 || TY_is_varargs(ST_pu_type(WN_st(body)))) {
    return body;
  }
  for (INT index = 0; index < WN_kid_count(body); ++index) {
    if (WN_operator(WN_kid(body, index)) == OPR_PARM && WN_rtype(WN_kid(body, index)) == MTYPE_M) {
      return body;
    }
  }
  return NULL;
}

struct RV64_Call_Argument {
  const WN *value;
  PLOC location;
  ST *register_home;
  const char *aggregate_base;
  INT64 aggregate_offset;
};

// Verify that shared lowering copied the same U8 literal or formal read.
static bool Same_XLEN_Call_Value(const WN *value, const WN *copy,
                                 const RV64_Formals &formals)
{
  if (WN_operator(value) == OPR_INTCONST && WN_rtype(value) == MTYPE_U8) {
    return WN_operator(copy) == OPR_INTCONST && WN_rtype(copy) == MTYPE_U8 &&
           WN_const_val(value) == WN_const_val(copy);
  }
  return Formal_Index(value, formals, MTYPE_U8, MTYPE_U8) ==
         Formal_Index(copy, formals, MTYPE_U8, MTYPE_U8);
}

// Match a lowered XLEN read of a previously computed address.
static bool Is_Preg_Read(const WN *value, PREG_NUM preg)
{
  return WN_operator(value) == OPR_LDID && WN_field_id(value) == 0 &&
         ST_class(WN_st(value)) == CLASS_PREG && WN_load_offset(value) == preg;
}

// Match the shared lowering for one aggregate sourced from a pointer formal.
// The aggregate copies precede the scalar copies in the lowered call block.
static const WN *Collect_Aggregate_Arguments(const WN *copies, const WN *call, const WN *parm,
                                             const RV64_Formals &formals, PLOC location,
                                             std::vector<RV64_Call_Argument> &arguments)
{
  const WN *load = WN_kid0(parm);
  if (formals.count != 1 || TY_kind(formals.bindings[0].type) != KIND_POINTER ||
      TY_pointed(formals.bindings[0].type) != WN_ty(parm) || WN_operator(load) != OPR_MLOAD ||
      WN_load_offset(load) != 0 || WN_field_id(load) != 0 ||
      WN_operator(WN_kid1(load)) != OPR_INTCONST ||
      UINT64(WN_const_val(WN_kid1(load))) != TY_size(WN_ty(parm))) {
    Reject_Leaf("RV64 CG requires an aligned aggregate loaded from the pointer formal");
  }
  const WN *source = WN_kid0(load);
  if (!Is_U8_Symbol_Read(source, formals.bindings[0].symbol) ||
      copies == call || WN_operator(copies) != OPR_STID || WN_desc(copies) != Pointer_type ||
      ST_class(WN_st(copies)) != CLASS_PREG || Preg_Is_Dedicated(WN_store_offset(copies)) ||
      !Is_U8_Symbol_Read(WN_kid0(copies), formals.bindings[0].symbol)) {
    Reject_Leaf("RV64 CG expected shared lowering to capture the aggregate source address");
  }
  const PREG_NUM source_preg = WN_store_offset(copies);
  copies = WN_next(copies);
  Setup_Struct_Output_Parameter_Locations(WN_ty(parm));
  INT64 offset = 0;
  for (PLOC piece = Get_Struct_Output_Parameter_Location(location);
       PLOC_is_nonempty(piece); piece = Get_Struct_Output_Parameter_Location(piece), offset += 8) {
    RV64_Call_Argument argument = {};
    argument.location = piece;
    argument.aggregate_base = formals.bindings[0].reg;
    argument.aggregate_offset = offset;
    if (PLOC_on_stack(piece)) {
      if (copies == call || WN_operator(copies) != OPR_STID ||
          ST_class(WN_st(copies)) != CLASS_PREG || WN_desc(copies) != Pointer_type) {
        Reject_Leaf("RV64 CG expected a destination address for the aggregate stack chunks");
      }
      const PREG_NUM destination = WN_store_offset(copies);
      const WN *address = WN_kid0(copies);
      const INT64 displacement = PLOC_offset(piece) - Formal_Save_Area_Size +
                                 Stack_Offset_Adjustment - offset;
      if ((displacement == 0 && !Is_Preg_Read(address, Stack_Pointer_Preg_Offset)) ||
          (displacement != 0 && (WN_operator(address) != OPR_ADD ||
           !Is_Preg_Read(WN_kid0(address), Stack_Pointer_Preg_Offset) ||
           WN_operator(WN_kid1(address)) != OPR_INTCONST ||
           WN_const_val(WN_kid1(address)) != displacement))) {
        Reject_Leaf("RV64 CG aggregate stack copy does not match its LP64 offset");
      }
      copies = WN_next(copies);
      do {
        if (copies == call || WN_operator(copies) != OPR_ISTORE || WN_desc(copies) != MTYPE_U8 ||
            WN_store_offset(copies) != offset || !Is_Preg_Read(WN_kid1(copies), destination)) {
          Reject_Leaf("RV64 CG expected a lowered XLEN aggregate stack store");
        }
        const WN *input = WN_kid0(copies);
        if (WN_operator(input) != OPR_ILOAD || WN_desc(input) != MTYPE_U8 ||
            WN_load_offset(input) != offset || !Is_Preg_Read(WN_kid0(input), source_preg)) {
          Reject_Leaf("RV64 CG expected the matching aggregate source chunk");
        }
        arguments.push_back(argument);
        copies = WN_next(copies);
        offset += 8;
        piece = Get_Struct_Output_Parameter_Location(piece);
        argument.location = piece;
        argument.aggregate_offset = offset;
      } while (PLOC_is_nonempty(piece));
      return copies;
    }
    if (copies == call || WN_operator(copies) != OPR_STID || WN_desc(copies) != MTYPE_I8 ||
        ST_class(WN_st(copies)) != CLASS_PREG || WN_store_offset(copies) != PLOC_reg(piece)) {
      Reject_Leaf("RV64 CG expected a lowered XLEN aggregate register copy");
    }
    const WN *input = WN_kid0(copies);
    if (WN_operator(input) != OPR_ILOAD || WN_desc(input) != MTYPE_I8 ||
        WN_load_offset(input) != offset || !Is_Preg_Read(WN_kid0(input), source_preg)) {
      Reject_Leaf("RV64 CG expected the matching aggregate source chunk");
    }
    arguments.push_back(argument);
    copies = WN_next(copies);
  }
  return copies;
}

// Emit a direct U8 call with scalar actuals and an optional aggregate actual.
// Register homes prevent any argument shuffle from destroying a live input.
// Shared data layout reserves outgoing arguments below the private homes.
static void Emit_Wide_Call_Return(const WN *call, const WN *copies, const RV64_Formals &formals,
                                  const char *zero, const char *return_address)
{
  const ST *callee = Direct_Call_Target(call);
  const TY_IDX prototype = ST_pu_type(callee);
  const TY_IDX u8 = MTYPE_To_TY(MTYPE_U8);
  if (Current_PU_Stack_Model == SMODEL_DYNAMIC || TY_ret_type(prototype) != u8 ||
      !TY_has_prototype(prototype) || WN_rtype(call) != MTYPE_U8) {
    Reject_Leaf("RV64 CG requires a prototyped U8 call and fixed stack frame");
  }
  Setup_Output_Parameter_Locations(prototype);
  std::vector<RV64_Call_Argument> arguments;
  std::vector<RV64_Call_Argument> aggregate;
  TYLIST_IDX parameter = TY_parms(prototype);
  for (INT index = 0; index < WN_kid_count(call); ++index) {
    const TY_IDX named_type = TYLIST_type(Tylist_Table[parameter]);
    const WN *parm = WN_kid(call, index);
    if (named_type != 0 && TY_kind(named_type) == KIND_STRUCT && aggregate.empty() &&
        WN_operator(parm) == OPR_PARM && WN_rtype(parm) == MTYPE_M &&
        WN_ty(parm) == named_type && WN_Parm_By_Value(parm)) {
      ++parameter;
      copies = Collect_Aggregate_Arguments(copies, call, parm, formals,
                                          Get_Output_Parameter_Location(named_type), aggregate);
      continue;
    }
    if ((named_type != u8 && (named_type != 0 || !TY_is_varargs(prototype))) ||
        WN_operator(parm) != OPR_PARM ||
        WN_rtype(parm) != MTYPE_U8 || WN_ty(parm) != u8 || !WN_Parm_By_Value(parm) ||
        WN_kid0(parm) == NULL) {
      Reject_Leaf("RV64 CG call arguments do not match their lowered U8 copies");
    }
    if (named_type != 0) {
      ++parameter;
    }
    RV64_Call_Argument argument = {};
    argument.value = WN_kid0(parm);
    argument.location = Get_Output_Parameter_Location(u8);
    arguments.push_back(argument);
  }
  INT64 stack_bytes = 0;
  for (unsigned index = 0; index < arguments.size(); ++index) {
    const RV64_Call_Argument &argument = arguments[index];
    const PLOC location = argument.location;
    if (copies == call || WN_operator(copies) != OPR_STID || WN_field_id(copies) != 0 ||
        !Same_XLEN_Call_Value(argument.value, WN_kid0(copies), formals)) {
      Reject_Leaf("RV64 CG call arguments do not match their lowered U8 copies");
    }
    if (PLOC_on_stack(location)) {
      const INT64 offset = PLOC_offset(location) - Formal_Save_Area_Size + Stack_Offset_Adjustment;
      if (WN_st(copies) != SP_Sym || WN_desc(copies) != MTYPE_U8 ||
          WN_store_offset(copies) != offset) {
        Reject_Leaf("RV64 CG outgoing argument does not match its LP64 stack slot");
      }
      stack_bytes = offset + 8;
    } else if (ST_class(WN_st(copies)) != CLASS_PREG || WN_desc(copies) != MTYPE_I8 ||
               WN_store_offset(copies) != PLOC_reg(location)) {
      Reject_Leaf("RV64 CG outgoing argument does not match its LP64 register");
    }
    copies = WN_next(copies);
  }
  if (copies != call || TYLIST_type(Tylist_Table[parameter]) != 0) {
    Reject_Leaf("RV64 CG call argument count does not match its prototype");
  }
  arguments.insert(arguments.end(), aggregate.begin(), aggregate.end());
  for (unsigned index = 0; index < aggregate.size(); ++index) {
    const PLOC location = aggregate[index].location;
    if (PLOC_on_stack(location)) {
      const INT64 end = PLOC_offset(location) - Formal_Save_Area_Size + Stack_Offset_Adjustment + 8;
      stack_bytes = std::max(stack_bytes, end);
    }
  }
  const WN *save = WN_next(call);
  const ST_IDX local = Scalar_Call_Result(save);
  const WN *next;
  const WN *value = Return_Value(WN_next(save), MTYPE_U8, next);
  if (next != NULL || !Is_U8_Symbol_Read(value, local)) {
    Reject_Leaf("RV64 CG requires a terminal return of the wide call result");
  }

  Set_Frame_Has_Calls(TRUE);
  ST *ra_slot = Gen_Temp_Symbol(u8, "rv64_saved_ra");
  Allocate_Temp_To_Memory(ra_slot);
  for (unsigned index = 0; index < arguments.size(); ++index) {
    RV64_Call_Argument &argument = arguments[index];
    if (!PLOC_on_stack(argument.location)) {
      argument.register_home = Gen_Temp_Symbol(u8, "rv64_outgoing_register");
      Allocate_Temp_To_Memory(argument.register_home);
    }
  }
  const INT64 frame = Finalize_Stack_Frame();
  const INT64 ra_offset = Stack_Displacement(ra_slot, 0, frame);
  FmtAssert(frame % 16 == 0 && ra_offset >= stack_bytes,
            ("invalid RV64 outgoing stack area or return-address slot"));
  const ISA_REGISTER_CLASS gpr = ISA_REGISTER_CLASS_integer;
  const char *sp = ABI_PROPERTY_Reg_Name(gpr, 2);
  const char *scratch = ABI_PROPERTY_Reg_Name(gpr, 6);
  Adjust_Stack(sp, zero, -frame);
  Emit_Stack_Access(sp, zero, TOP_sd, return_address, ra_offset);
  for (unsigned index = 0; index < arguments.size(); ++index) {
    const RV64_Call_Argument &argument = arguments[index];
    const char *reg = scratch;
    if (argument.aggregate_base != NULL) {
      Emit_Stack_Access(argument.aggregate_base, zero, TOP_ld, scratch, argument.aggregate_offset);
    } else {
      reg = Emit_XLEN_Value(argument.value, formals, MTYPE_U8, scratch, frame, sp, zero);
    }
    const INT64 offset = argument.register_home != NULL
        ? Stack_Displacement(argument.register_home, 0, frame)
        : PLOC_offset(argument.location) - Formal_Save_Area_Size + Stack_Offset_Adjustment;
    Emit_Stack_Access(sp, zero, TOP_sd, reg, offset);
  }
  for (unsigned index = 0; index < arguments.size(); ++index) {
    const RV64_Call_Argument &argument = arguments[index];
    if (argument.register_home != NULL) {
      const INT64 offset = Stack_Displacement(argument.register_home, 0, frame);
      const char *reg = ABI_PROPERTY_Reg_Name(gpr, PLOC_reg(argument.location) - 1);
      Emit_Stack_Access(sp, zero, TOP_ld, reg, offset);
    }
  }
  fprintf(assembly_stream, " call %s\n", ST_name(callee));
  Emit_Stack_Access(sp, zero, TOP_ld, return_address, ra_offset);
  Adjust_Stack(sp, zero, frame);
  Emit_Immediate(TOP_jalr, zero, return_address, 0);
}

// Validate a pointer temporary that shared aggregate lowering introduces.
static PREG_NUM Capture_Address(const WN *copy, ST_IDX symbol)
{
  if (copy == NULL || WN_operator(copy) != OPR_STID || WN_desc(copy) != Pointer_type ||
      ST_class(WN_st(copy)) != CLASS_PREG || Preg_Is_Dedicated(WN_store_offset(copy)) ||
      !Is_U8_Symbol_Read(WN_kid0(copy), symbol)) {
    Reject_Leaf("RV64 CG expected a lowered aggregate address capture");
  }
  return WN_store_offset(copy);
}

// Preserve the return address while forwarding a call whose arguments
// already occupy their final LP64 registers and whose result is returned as is.
static void Emit_Aggregate_Forward_Call(const ST *callee, const char *zero,
                                        const char *return_address)
{
  const ISA_REGISTER_CLASS gpr = ISA_REGISTER_CLASS_integer;
  const char *sp = ABI_PROPERTY_Reg_Name(gpr, 2);
  Set_Frame_Has_Calls(TRUE);
  ST *ra_slot = Gen_Temp_Symbol(MTYPE_To_TY(MTYPE_U8), "rv64_saved_ra");
  Allocate_Temp_To_Memory(ra_slot);
  const INT64 frame = Finalize_Stack_Frame();
  const INT64 offset = Stack_Displacement(ra_slot, 0, frame);
  Adjust_Stack(sp, zero, -frame);
  Emit_Stack_Access(sp, zero, TOP_sd, return_address, offset);
  fprintf(assembly_stream, " call %s\n", ST_name(callee));
  Emit_Stack_Access(sp, zero, TOP_ld, return_address, offset);
  Adjust_Stack(sp, zero, frame);
}

// Emit a three-word return into the address provided in a0. The shared
// lowering either copies an indirect value or forwards the hidden address.
static void Emit_Hidden_Return(const WN *body, TY_IDX result_type, const RV64_Formals &formals,
                               const char *zero, const char *return_address)
{
  if (formals.count != 2 || TY_kind(formals.bindings[1].type) != KIND_POINTER ||
      TY_pointed(formals.bindings[1].type) != result_type || body == NULL) {
    Reject_Leaf("RV64 CG requires a hidden result and one typed source pointer");
  }
  const RV64_Formal &destination = formals.bindings[0];
  const RV64_Formal &source = formals.bindings[1];
  const ISA_REGISTER_CLASS gpr = ISA_REGISTER_CLASS_integer;
  const WN *second = WN_next(body);
  const WN *third = second == NULL ? NULL : WN_next(second);
  if (third != NULL && WN_operator(third) == OPR_CALL) {
    const ST *callee = Direct_Call_Target(third);
    const TY_IDX prototype = ST_pu_type(callee);
    const WN *ret = WN_next(third);
    if (TY_ret_type(prototype) != result_type || WN_rtype(third) != MTYPE_V ||
        WN_kid_count(third) != 2 || ret == NULL || WN_operator(ret) != OPR_RETURN ||
        WN_next(ret) != NULL || Current_PU_Stack_Model == SMODEL_DYNAMIC) {
      Reject_Leaf("RV64 CG requires a terminal call forwarding an LP64 hidden result");
    }
    Setup_Output_Parameter_Locations(prototype);
    for (INT index = 0; index < 2; ++index) {
      const RV64_Formal &formal = formals.bindings[index];
      const WN *copy = index == 0 ? body : second;
      const WN *parm = WN_kid(third, index);
      const PLOC location = Get_Output_Parameter_Location(formal.type);
      if (WN_operator(parm) != OPR_PARM || WN_ty(parm) != formal.type ||
          WN_operator(copy) != OPR_STID || WN_desc(copy) != MTYPE_I8 ||
          ST_class(WN_st(copy)) != CLASS_PREG || WN_store_offset(copy) != PLOC_reg(location) ||
          PLOC_reg(location) != formal.preg ||
          !Is_U8_Symbol_Read(WN_kid0(copy), formal.symbol) ||
          !Is_U8_Symbol_Read(WN_kid0(parm), formal.symbol)) {
        Reject_Leaf("RV64 CG expected to forward the hidden result address and source pointer");
      }
    }
    Emit_Aggregate_Forward_Call(callee, zero, return_address);
  } else {
    const PREG_NUM input = Capture_Address(body, source.symbol);
    const PREG_NUM output = Capture_Address(second, destination.symbol);
    const WN *store = third;
    const char *words[] = {ABI_PROPERTY_Reg_Name(gpr, 6), ABI_PROPERTY_Reg_Name(gpr, 7),
                           ABI_PROPERTY_Reg_Name(gpr, 28)};
    for (INT index = 0; index < 3; ++index) {
      const INT64 offset = index * 8;
      if (store == NULL || WN_operator(store) != OPR_ISTORE || WN_desc(store) != MTYPE_U8 ||
          WN_store_offset(store) != offset || !Is_Preg_Read(WN_kid1(store), output)) {
        Reject_Leaf("RV64 CG expected a store to the LP64 hidden result address");
      }
      const WN *load = WN_kid0(store);
      if (WN_operator(load) != OPR_ILOAD || WN_desc(load) != MTYPE_U8 ||
          WN_load_offset(load) != offset || !Is_Preg_Read(WN_kid0(load), input)) {
        Reject_Leaf("RV64 CG expected a corresponding XLEN load from the returned value");
      }
      store = WN_next(store);
    }
    if (store == NULL || WN_operator(store) != OPR_RETURN || WN_next(store) != NULL) {
      Reject_Leaf("RV64 CG requires a terminal hidden aggregate return");
    }
    for (INT index = 0; index < 3; ++index) {
      Emit_Stack_Access(source.reg, zero, TOP_ld, words[index], index * 8);
    }
    for (INT index = 0; index < 3; ++index) {
      Emit_Stack_Access(destination.reg, zero, TOP_sd, words[index], index * 8);
    }
  }
  Emit_Immediate(TOP_jalr, zero, return_address, 0);
}

// Check the lowered assignment to a result register and expose its value.
static const WN *Aggregate_Result_Word(const WN *copy, PREG_NUM preg)
{
  if (copy == NULL || WN_operator(copy) != OPR_STID || WN_desc(copy) != MTYPE_U8 ||
      ST_class(WN_st(copy)) != CLASS_PREG || WN_store_offset(copy) != preg ||
      WN_field_id(copy) != 0) {
    Reject_Leaf("RV64 CG expected a lowered LP64 aggregate result PREG");
  }
  return WN_kid0(copy);
}

// Return one or two integer words in the result registers. Capture both
// loads before writing a0, which may still carry the aggregate source pointer.
static void Emit_Register_Aggregate_Return(const WN *body, TY_IDX result_type,
                                           const RV64_Formals &formals,
                                           const char *zero, const char *return_address)
{
  if (formals.count != 1 || TY_kind(formals.bindings[0].type) != KIND_POINTER ||
      TY_pointed(formals.bindings[0].type) != result_type || body == NULL) {
    Reject_Leaf("RV64 CG requires a typed source pointer for a register aggregate return");
  }
  const RV64_Formal &source = formals.bindings[0];
  const RETURN_INFO info = Get_Return_Info(result_type, No_Simulated);
  const INT words = RETURN_INFO_count(info);
  const WN *call = WN_next(body);
  const ST *callee = NULL;
  if (call != NULL && WN_operator(call) == OPR_CALL) {
    callee = Direct_Call_Target(call);
    const WN *parm = WN_kid_count(call) == 1 ? WN_kid0(call) : NULL;
    if (TY_ret_type(ST_pu_type(callee)) != result_type || WN_rtype(call) != MTYPE_M ||
        parm == NULL || WN_operator(parm) != OPR_PARM || WN_ty(parm) != source.type ||
        !Is_U8_Symbol_Read(WN_kid0(parm), source.symbol) ||
        WN_operator(body) != OPR_STID || WN_desc(body) != MTYPE_I8 ||
        ST_class(WN_st(body)) != CLASS_PREG || WN_store_offset(body) != source.preg ||
        !Is_U8_Symbol_Read(WN_kid0(body), source.symbol) ||
        Current_PU_Stack_Model == SMODEL_DYNAMIC) {
      Reject_Leaf("RV64 CG requires a typed call forwarding a register aggregate result");
    }
    body = WN_next(call);
    const ST *temporary = NULL;
    for (INT word = 0; word < words; ++word) {
      if (body == NULL || WN_operator(body) != OPR_STID || WN_desc(body) != MTYPE_U8 ||
          WN_store_offset(body) != word * 8 || WN_field_id(body) != 0 ||
          ST_sclass(WN_st(body)) != SCLASS_AUTO || ST_type(WN_st(body)) != result_type ||
          (temporary != NULL && WN_st(body) != temporary) ||
          !Is_Preg_Read(WN_kid0(body), RETURN_INFO_preg(info, word))) {
        Reject_Leaf("RV64 CG expected a contiguous local copy of the returned aggregate");
      }
      temporary = WN_st(body);
      body = WN_next(body);
    }
    for (INT word = 0; word < words; ++word) {
      const WN *value = Aggregate_Result_Word(body, RETURN_INFO_preg(info, word));
      if (WN_operator(value) != OPR_LDID || WN_st(value) != temporary ||
          WN_rtype(value) != MTYPE_U8 || WN_desc(value) != MTYPE_U8 ||
          WN_load_offset(value) != word * 8 || WN_field_id(value) != 0) {
        Reject_Leaf("RV64 CG expected to return each unchanged aggregate word");
      }
      body = WN_next(body);
    }
  } else {
    for (INT word = 0; word < words; ++word) {
      const WN *load = Aggregate_Result_Word(body, RETURN_INFO_preg(info, word));
      if (WN_operator(load) != OPR_ILOAD || WN_rtype(load) != MTYPE_U8 ||
          WN_desc(load) != MTYPE_U8 || WN_load_offset(load) != word * 8 ||
          WN_field_id(load) != 0 || !Is_U8_Symbol_Read(WN_kid0(load), source.symbol)) {
        Reject_Leaf("RV64 CG expected an XLEN load for each aggregate result word");
      }
      body = WN_next(body);
    }
  }
  if (body == NULL || WN_operator(body) != OPR_RETURN || WN_next(body) != NULL) {
    Reject_Leaf("RV64 CG requires a terminal register aggregate return");
  }
  if (callee != NULL) {
    Emit_Aggregate_Forward_Call(callee, zero, return_address);
  } else {
    const ISA_REGISTER_CLASS gpr = ISA_REGISTER_CLASS_integer;
    for (INT word = words - 1; word >= 0; --word) {
      const char *reg = ABI_PROPERTY_Reg_Name(gpr, RETURN_INFO_preg(info, word) - 1);
      Emit_Stack_Access(source.reg, zero, TOP_ld, reg, word * 8);
    }
  }
  Emit_Immediate(TOP_jalr, zero, return_address, 0);
}

// Detect branch or label statements after shared lowering.
static bool Has_Lowered_Control_Flow(const WN *body)
{
  for (const WN *stmt = body; stmt != NULL; stmt = WN_next(stmt)) {
    const OPERATOR op = WN_operator(stmt);
    if (op == OPR_LABEL || op == OPR_GOTO || op == OPR_TRUEBR || op == OPR_FALSEBR) {
      return true;
    }
  }
  return false;
}

// Assign one compiler-owned frame home per mutable virtual PREG. Homes
// provide values on every incoming edge without assuming the source WHIRL
// form of a loop or that a temporary survives in a caller-clobbered register.
static void Ensure_Preg_Home(RV64_Preg_Homes &homes, PREG_NUM preg)
{
  if (homes.count(preg) == 0) {
    ST *slot = Gen_Temp_Symbol(MTYPE_To_TY(MTYPE_U8), "rv64_cfg_preg");
    Allocate_Temp_To_Memory(slot);
    homes.insert(std::make_pair(preg, slot));
  }
}

// Identify integer CFG carriers, including promoted subword PREG descriptors.
static bool CFG_Integer_Type(TYPE_ID type)
{
  return Is_Narrow_Integer(type) || type == MTYPE_I4 || type == MTYPE_U4 ||
         type == MTYPE_I8 || type == MTYPE_U8;
}

// Select width and signedness for the existing integral CFG operations.
static TOP CFG_Binary_TOP(OPERATOR op, TYPE_ID type)
{
  if (!CFG_Integer_Type(type)) {
    return TOP_UNDEFINED;
  }
  const bool word = MTYPE_byte_size(type) <= 4;
  switch (op) {
    case OPR_ADD: return word ? TOP_addw : TOP_add;
    case OPR_SUB: return word ? TOP_subw : TOP_sub;
    case OPR_MPY: return word ? TOP_mulw : TOP_mul;
    case OPR_BAND: return TOP_and;
    case OPR_BIOR: return TOP_or;
    case OPR_BXOR: return TOP_xor;
    case OPR_SHL: return word ? TOP_sllw : TOP_sll;
    case OPR_ASHR: return word ? TOP_sraw : TOP_sra;
    case OPR_LSHR: return word ? TOP_srlw : TOP_srl;
    case OPR_DIV: return word ? (MTYPE_signed(type) ? TOP_divw : TOP_divuw)
                              : (MTYPE_signed(type) ? TOP_div : TOP_divu);
    case OPR_REM: return word ? (MTYPE_signed(type) ? TOP_remw : TOP_remuw)
                              : (MTYPE_signed(type) ? TOP_rem : TOP_remu);
    default: return TOP_UNDEFINED;
  }
}

// Emit an integer expression into caller-clobbered scratch registers.
// The narrow word path retains sign extension when WOPT promotes an I4 value.
struct RV64_CFG_Expression {
  const RV64_Preg_Homes &homes;
  const RV64_ATOMIC_HOME_OFFSETS &fixed_homes;
  INT64 frame;
  const char *sp;
  const char *zero;
  const char *scratch[6];
  INT machine_scratch[6];

  RV64_CFG_Expression(const RV64_Preg_Homes &slots, const RV64_ATOMIC_HOME_OFFSETS &inputs,
                      INT64 size, const char *zero_reg)
    : homes(slots), fixed_homes(inputs), frame(size),
      sp(ABI_PROPERTY_Reg_Name(ISA_REGISTER_CLASS_integer, 2)), zero(zero_reg)
  {
    const INT registers[] = {6, 7, 28, 29, 30, 31};
    for (unsigned index = 0; index < sizeof(registers) / sizeof(registers[0]); ++index) {
      machine_scratch[index] = registers[index];
      scratch[index] = ABI_PROPERTY_Reg_Name(ISA_REGISTER_CLASS_integer, registers[index]);
    }
  }
};

// Emit a lowered scalar expression with temporary registers local to the
// statement. Mutable PREGs, scalar locals and formals are read from their frame homes.
static const char *Emit_CFG_Value(const WN *value, const RV64_CFG_Expression &cfg, unsigned depth)
{
  if (depth >= sizeof(cfg.scratch) / sizeof(cfg.scratch[0]) || !CFG_Integer_Type(WN_rtype(value))) {
    Reject_Leaf("RV64 CG cannot materialize this optimized integer expression");
  }
  const char *dest = cfg.scratch[depth];
  const TYPE_ID type = WN_rtype(value);
  const OPERATOR op = WN_operator(value);
  if (op == OPR_INTCONST) {
    const INT64 literal = WN_const_val(value);
    const bool word = type == MTYPE_I4 || type == MTYPE_U4;
    Emit_Constant(dest, cfg.zero, word ? INT32(literal) : literal);
  } else if (op == OPR_LDA && type == Pointer_type && WN_field_id(value) == 0 &&
             WN_lda_offset(value) == 0) {
    const RV64_ATOMIC_HOME_OFFSETS::const_iterator home = cfg.fixed_homes.find(WN_st_idx(value));
    if (home == cfg.fixed_homes.end()) {
      Reject_Leaf("RV64 CG CFG address requires a fixed scalar home");
    }
    Emit_Immediate(TOP_addi, dest, cfg.sp, home->second);
  } else if (op == OPR_LDID && WN_field_id(value) == 0 &&
             CFG_Integer_Type(WN_desc(value)) &&
             Mtype_comparison(WN_desc(value)) == WN_rtype(value)) {
    if (ST_class(WN_st(value)) == CLASS_PREG) {
      const WN_OFFSET preg = WN_load_offset(value);
      if (preg == First_Int_Preg_Return_Offset) {
        const char *source = ABI_PROPERTY_Reg_Name(ISA_REGISTER_CLASS_integer, preg - Int_Preg_Min_Offset);
        Emit_Immediate(TOP_addi, dest, source, 0);
      } else {
        const RV64_Preg_Homes::const_iterator home = cfg.homes.find(preg);
        if (home == cfg.homes.end()) {
          Reject_Leaf("RV64 CG CFG expression reads a PREG without a frame home");
        }
        Emit_Stack_Access(cfg.sp, cfg.zero, Atomic_Load_TOP(WN_desc(value)), dest,
                          Stack_Displacement(home->second, 0, cfg.frame));
      }
    } else {
      const RV64_ATOMIC_HOME_OFFSETS::const_iterator home = cfg.fixed_homes.find(WN_st_idx(value));
      if (home == cfg.fixed_homes.end() || WN_load_offset(value) != 0) {
        Reject_Leaf("RV64 CG CFG expression requires a fixed scalar value");
      }
      Emit_Stack_Access(cfg.sp, cfg.zero, Atomic_Load_TOP(WN_desc(value)), dest, home->second);
    }
  } else if (op == OPR_ILOAD && CFG_Integer_Type(WN_desc(value)) &&
             WN_rtype(WN_kid0(value)) == Pointer_type && WN_field_id(value) == 0) {
    const TY_IDX address_type = WN_load_addr_ty(value);
    const TYPE_ID desc = WN_desc(value);
    Check_Aligned_Scalar_Access(address_type, desc, WN_load_offset(value));
    const char *base = Emit_CFG_Value(WN_kid0(value), cfg, depth);
    const INT displacement = Legalize_Displacement(base, WN_load_offset(value),
                                                  MTYPE_byte_size(desc), cfg.zero);
    Emit_Immediate(Atomic_Load_TOP(desc), dest, base, displacement);
  } else if (op == OPR_CSELECT) {
    const char *condition = Emit_CFG_Value(WN_kid0(value), cfg, depth);
    // Keep the conditional transfer short and evaluate only the chosen arm.
    char true_label[48], false_label[48], done[48];
    const unsigned label = next_local_label++;
    snprintf(true_label, sizeof(true_label), ".Lrv64_select_true_%u", label);
    snprintf(false_label, sizeof(false_label), ".Lrv64_select_false_%u", label);
    snprintf(done, sizeof(done), ".Lrv64_select_done_%u", label);
    const char *test[] = {condition, cfg.zero, true_label};
    Emit_Selected(TOP_bne, NULL, test);
    const char *no[] = {false_label};
    const char *jump_result[] = {cfg.zero};
    Emit_Selected(TOP_jal, jump_result, no);
    fprintf(assembly_stream, "%s:\n", true_label);
    Emit_CFG_Value(WN_kid1(value), cfg, depth);
    const char *exit[] = {done};
    Emit_Selected(TOP_jal, jump_result, exit);
    fprintf(assembly_stream, "%s:\n", false_label);
    Emit_CFG_Value(WN_kid2(value), cfg, depth);
    fprintf(assembly_stream, "%s:\n", done);
  } else if ((op == OPR_EQ || op == OPR_NE) && CFG_Integer_Type(WN_desc(value))) {
    const char *first = Emit_CFG_Value(WN_kid0(value), cfg, depth);
    const char *second = Emit_CFG_Value(WN_kid1(value), cfg, depth + 1);
    Emit_Instruction(TOP_xor, dest, first, second);
    if (op == OPR_EQ)
      Emit_Immediate(TOP_sltiu, dest, dest, 1);
    else
      Emit_Instruction(TOP_sltu, dest, cfg.zero, dest);
  } else {
    const TOP top = CFG_Binary_TOP(op, type);
    if (top == TOP_UNDEFINED) {
      Reject_Leaf("RV64 CG cannot lower this optimized control-flow operand");
    }
    const char *first = Emit_CFG_Value(WN_kid0(value), cfg, depth);
    const char *second = Emit_CFG_Value(WN_kid1(value), cfg, depth + 1);
    Emit_Instruction(top, dest, first, second);
  }
  return dest;
}

// Select the relation at the WHIRL comparison width and signedness.
static TOP CFG_Branch_TOP(const WN *test, bool branch_when_true, bool &swap)
{
  swap = false;
  const bool unsigned_compare = !MTYPE_signed(WN_desc(test));
  const TOP less = unsigned_compare ? TOP_bltu : TOP_blt;
  const TOP ge = unsigned_compare ? TOP_bgeu : TOP_bge;
  switch (WN_operator(test)) {
    case OPR_EQ: return branch_when_true ? TOP_beq : TOP_bne;
    case OPR_NE: return branch_when_true ? TOP_bne : TOP_beq;
    case OPR_GT:
      swap = true;
      return branch_when_true ? less : ge;
    case OPR_LT:
      return branch_when_true ? less : ge;
    case OPR_LE:
      swap = true;
      return branch_when_true ? ge : less;
    case OPR_GE:
      return branch_when_true ? ge : less;
    default: return TOP_UNDEFINED;
  }
}

// Keep the conditional transfer within B-type range by branching over a
// single JAL. The caller bounds the entire procedure to the JAL range.
static void Emit_CFG_Branch(const WN *stmt, const char *target, const RV64_CFG_Expression &cfg)
{
  const WN *test = WN_kid0(stmt);
  bool swap = false;
  const TOP top = CFG_Branch_TOP(test, WN_operator(stmt) == OPR_FALSEBR, swap);
  if (top == TOP_UNDEFINED || !CFG_Integer_Type(WN_desc(test))) {
    Reject_Leaf("RV64 CG requires an integer relation for an optimized branch");
  }
  const char *first = Emit_CFG_Value(WN_kid0(test), cfg, 0);
  const char *second = Emit_CFG_Value(WN_kid1(test), cfg, 1);
  Emit_Local_Conditional_Jump(top, swap ? second : first, swap ? first : second, target, cfg.zero);
}

// Decode value-returning CAS by width and its five-operand ordered contract.
static INT Ordered_CAS_Width(const WN *stmt)
{
  return stmt != NULL && WN_operator(stmt) == OPR_INTRINSIC_CALL
    ? ATOMIC_Ordered_CAS_Width(WN_intrinsic(stmt), WN_kid_count(stmt)) : 0;
}

// Detect the lowered intrinsic without depending on a source statement shape.
static bool Has_Ordered_CAS(const WN *body)
{
  for (const WN *stmt = body; stmt != NULL; stmt = WN_next(stmt)) {
    if (Ordered_CAS_Width(stmt) != 0)
      return true;
  }
  return false;
}

// A failed compare-exchange performs a load only. LLVM permits a failure
// load to impose an acquire or sequentially consistent requirement that
// does not occur on success.
static void Validate_CAS_Failure_Order(RV64_ATOMIC_ORDER failure)
{
  if (failure == RV64_ATOMIC_RELEASE || failure == RV64_ATOMIC_ACQ_REL) {
    Reject_Leaf("RV64 CG compare-exchange has an invalid failure memory order");
  }
}

// Check and emit one compare-exchange call into the existing ABI result
// register. The surrounding WHIRL computes the Boolean and failure store.
static void Emit_CFG_Compare_Exchange(const WN *stmt, const RV64_CFG_Expression &cfg)
{
  const INT width = Ordered_CAS_Width(stmt);
  Check_Atomic_Parms(stmt, 5);
  const RV64_ATOMIC_ORDER success = Bind_Atomic_Order(WN_kid(stmt, 3));
  const RV64_ATOMIC_ORDER failure = Bind_Atomic_Order(WN_kid(stmt, 4));
  Validate_CAS_Failure_Order(failure);

  const TYPE_ID memory_type = Atomic_Pointee_Type(WN_kid0(stmt));
  const TYPE_ID machine_type = Mtype_comparison(memory_type);
  const TY_IDX pointer = WN_ty(WN_kid0(stmt));
  const TY_IDX object = TY_pointed(pointer);
  if (WN_rtype(stmt) != machine_type || MTYPE_byte_size(memory_type) != width ||
      TY_size(object) != width || TY_align(object) < width || TY_is_const(object) ||
      WN_rtype(WN_kid0(stmt)) != Pointer_type ||
      WN_rtype(WN_kid1(stmt)) != machine_type || WN_rtype(WN_kid2(stmt)) != machine_type) {
    Reject_Leaf("RV64 CG requires naturally aligned compare-exchange operands of the same integer width");
  }
  const WN *address = WN_kid0(WN_kid0(stmt));
  const WN *expected = WN_kid0(WN_kid1(stmt));
  const WN *desired = WN_kid0(WN_kid2(stmt));
  if (WN_rtype(address) != Pointer_type || WN_rtype(expected) != machine_type ||
      WN_rtype(desired) != machine_type) {
    Reject_Leaf("RV64 CG compare-exchange operands disagree with their WHIRL parameters");
  }
  // At this statement boundary the fixed input registers are free. Use
  // separate scratch origins for the three operands, then allocate the
  // late pseudo with both defined early clobbers.
  Emit_CFG_Value(address, cfg, 0);
  Emit_CFG_Value(expected, cfg, 1);
  Emit_CFG_Value(desired, cfg, 2);
  BB *bb = Begin_Leaf_Block();
  OPS ops = OPS_EMPTY;
  TN *base_tn = Bound_Preg_TN(Int_Preg_Min_Offset + cfg.machine_scratch[0]);
  const INT register_width = MTYPE_byte_size(machine_type);
  TN *expected_tn = Bound_Preg_TN(Int_Preg_Min_Offset + cfg.machine_scratch[1], register_width);
  TN *desired_tn = Bound_Preg_TN(Int_Preg_Min_Offset + cfg.machine_scratch[2], register_width);
  TN *old = Build_TN_Of_Mtype(machine_type);
  TN *status = Build_TN_Of_Mtype(MTYPE_I4);
  TN *result = Bound_Preg_TN(First_Int_Preg_Return_Offset);
  TOP opcode;
  if (width < 4) {
    const RV64_ATOMIC_LANE lane = Expand_Atomic_Lane(base_tn, width, &ops);
    TN *shifted = Build_TN_Of_Mtype(MTYPE_I4);
    TN *wanted = Build_TN_Of_Mtype(MTYPE_I4);
    TN *update = Build_TN_Of_Mtype(MTYPE_I4);
    Build_OP(TOP_sllw, shifted, expected_tn, lane.shift, &ops);
    Build_OP(TOP_and, wanted, shifted, lane.mask, &ops);
    Build_OP(TOP_sllw, update, desired_tn, lane.shift, &ops);
    opcode = TOP_cmpxchg_masked_w;
    Build_OP(opcode, old, status, wanted, update, lane.base, lane.mask,
             Gen_Literal_TN(success, 4), Gen_Literal_TN(failure, 4), &ops);
    Set_OP_volatile(OPS_last(&ops));
    TN *unshifted = Build_TN_Of_Mtype(MTYPE_I4);
    Build_OP(TOP_srlw, unshifted, old, lane.shift, &ops);
    Expand_Atomic_Lane_Result(result, unshifted, memory_type, &ops);
  } else {
    opcode = width == 4 ? TOP_cmpxchg_rmw_w : TOP_cmpxchg_rmw_d;
    Build_OP(opcode, old, status, expected_tn, desired_tn, base_tn,
             Gen_Literal_TN(success, 4), Gen_Literal_TN(failure, 4), &ops);
    Set_OP_volatile(OPS_last(&ops));
    Build_OP(TOP_addi, result, old, Gen_Literal_TN(0, 4), &ops);
  }
  if (Get_Trace(TP_CGEXP, 2)) {
    fprintf(TFile, "RV64 atomic compare-exchange: %s -> %s\n",
            get_intrinsic_name(WN_intrinsic(stmt)), TOP_Name(opcode));
  }
  Emit_Leaf_Block(bb, &ops, false);
}

// Identify an automatic integer or pointer object whose scalar storage can
// be allocated by this CFG path. Ignore dedicated and virtual PREG symbols.
static bool Is_CFG_Scalar_Local(const ST *symbol)
{
  return ST_class(symbol) == CLASS_VAR && ST_sclass(symbol) == SCLASS_AUTO &&
         CFG_Integer_Type(TY_mtype(ST_type(symbol))) &&
         (TY_kind(ST_type(symbol)) == KIND_SCALAR || TY_kind(ST_type(symbol)) == KIND_POINTER);
}

// Emit the lowered scalar CFG. Reserve virtual-PREG and addressable
// scalar homes and verify branch targets before emission. At O0,
// the ordinary CFG preserves existing statements and failure writeback.
static void Emit_Lowered_Control_Flow(WN *body, const RV64_Formals &formals,
                                     const char *result, const char *zero,
                                     const char *return_address, bool compare_exchange)
{
  RV64_Preg_Homes homes;
  RV64_ATOMIC_HOME_OFFSETS fixed_homes;
  for (INT index = 0; index < formals.count; ++index) {
    const RV64_Formal &formal = formals.bindings[index];
    if (formal.reg == NULL || !CFG_Integer_Type(TY_mtype(formal.type))) {
      Reject_Leaf("RV64 CG control flow requires integer or pointer register inputs");
    }
    if (compare_exchange) {
      fixed_homes[formal.symbol] = 0;
    } else {
      if (formal.promoted_preg == 0)
        Reject_Leaf("RV64 CG optimized control flow requires promoted integer register inputs");
      Ensure_Preg_Home(homes, formal.promoted_preg);
    }
  }
  std::set<LABEL_IDX> labels;
  std::set<LABEL_IDX> targets;
  // Each lowered node can emit at most sixteen fixed-width instructions.
  // This upper bound keeps both forward and backward local jumps encodable.
  const INT64 bytes_per_node = 16 * RV64_INSTRUCTION_BYTES;
  INT64 size_bound = 4 * bytes_per_node;
  OPERATOR last = OPR_COMMENT;
  for (WN *stmt = body; stmt != NULL; stmt = WN_next(stmt)) {
    const OPERATOR op = WN_operator(stmt);
    if (op != OPR_COMMENT) {
      last = op;
    }
    switch (op) {
      case OPR_STID:
        if (compare_exchange && Is_CFG_Scalar_Local(WN_st(stmt)) &&
            WN_field_id(stmt) == 0 && WN_store_offset(stmt) == 0 &&
            WN_desc(stmt) == TY_mtype(ST_type(WN_st(stmt)))) {
          break;
        }
        if (ST_class(WN_st(stmt)) != CLASS_PREG || WN_field_id(stmt) != 0 ||
            !CFG_Integer_Type(WN_desc(stmt))) {
          Reject_Leaf("RV64 CG control flow supports only integer PREG assignments");
        }
        if (!Preg_Is_Dedicated(WN_store_offset(stmt))) {
          Ensure_Preg_Home(homes, WN_store_offset(stmt));
        } else if (WN_store_offset(stmt) != First_Int_Preg_Return_Offset) {
          Reject_Leaf("RV64 CG control flow writes a reserved PREG");
        }
        break;
      case OPR_LABEL:
        if (!labels.insert(WN_label_number(stmt)).second) {
          Reject_Leaf("RV64 CG control flow has a duplicate label");
        }
        break;
      case OPR_GOTO:
      case OPR_TRUEBR:
      case OPR_FALSEBR:
        targets.insert(WN_label_number(stmt));
        break;
      case OPR_COMMENT:
      case OPR_RETURN:
        break;
      case OPR_ISTORE:
      case OPR_EVAL:
      case OPR_INTRINSIC_CALL:
        if (!compare_exchange || (op == OPR_INTRINSIC_CALL && Ordered_CAS_Width(stmt) == 0))
          Reject_Leaf("RV64 CG cannot emit this control-flow statement");
        break;
      default:
        Reject_Leaf("RV64 CG cannot emit this control-flow statement");
    }
    for (WN_ITER *iter = WN_WALK_TreeIter(stmt); iter != NULL; iter = WN_WALK_TreeNext(iter)) {
      const WN *node = WN_ITER_wn(iter);
      const OPERATOR node_op = WN_operator(node);
      if (compare_exchange && (node_op == OPR_STID || node_op == OPR_LDID || node_op == OPR_LDA) &&
          Is_CFG_Scalar_Local(WN_st(node))) {
        fixed_homes[WN_st_idx(node)] = 0;
      }
      size_bound += bytes_per_node;
      if (!ISA_LC_Value_In_Class(size_bound, LC_pcrel21)) {
        WN_WALK_Abort(iter);
        Reject_Leaf("RV64 CG control flow exceeds the local JAL range");
      }
    }
  }
  if (last != OPR_RETURN && last != OPR_GOTO) {
    Reject_Leaf("RV64 CG control flow falls through the procedure boundary");
  }
  if (!std::includes(labels.begin(), labels.end(), targets.begin(), targets.end())) {
    Reject_Leaf("RV64 CG control flow branches outside the procedure");
  }
  const INT64 frame = fixed_homes.empty() ? Finalize_Stack_Frame() : Allocate_Atomic_Homes(fixed_homes);
  const RV64_CFG_Expression cfg(homes, fixed_homes, frame, zero);
  Adjust_Stack(cfg.sp, zero, -frame);
  for (INT index = 0; index < formals.count; ++index) {
    const RV64_Formal &formal = formals.bindings[index];
    if (compare_exchange) {
      const INT width = TY_size(formal.type);
      const char *base = cfg.sp;
      const INT offset = Legalize_Displacement(base, fixed_homes.find(formal.symbol)->second, width, zero);
      Emit_Store(Atomic_Store_TOP(width), formal.reg, base, offset);
    } else {
      Emit_Stack_Access(cfg.sp, zero, TOP_sd, formal.reg,
                        Stack_Displacement(homes.find(formal.promoted_preg)->second, 0, frame));
    }
  }

  const unsigned label_group = next_local_label++;
  for (const WN *stmt = body; stmt != NULL; stmt = WN_next(stmt)) {
    const OPERATOR op = WN_operator(stmt);
    if (op == OPR_STID) {
      const char *reg = Emit_CFG_Value(WN_kid0(stmt), cfg, 0);
      if (ST_class(WN_st(stmt)) != CLASS_PREG) {
        const INT width = MTYPE_byte_size(WN_desc(stmt));
        const char *base = cfg.sp;
        const INT displacement = Legalize_Displacement(base, fixed_homes.find(WN_st_idx(stmt))->second,
                                                     width, zero);
        Emit_Store(Atomic_Store_TOP(width), reg, base, displacement);
        continue;
      }
      if (WN_desc(stmt) == MTYPE_I4 && WN_rtype(WN_kid0(stmt)) != MTYPE_I4) {
        Emit_Immediate(TOP_addiw, reg, reg, 0);
      }
      const PREG_NUM preg = WN_store_offset(stmt);
      if (preg == First_Int_Preg_Return_Offset) {
        Emit_Immediate(TOP_addi, result, reg, 0);
      } else {
        Emit_Stack_Access(cfg.sp, zero, TOP_sd, reg,
                          Stack_Displacement(homes.find(preg)->second, 0, frame));
      }
    } else if (op == OPR_INTRINSIC_CALL) {
      Emit_CFG_Compare_Exchange(stmt, cfg);
    } else if (op == OPR_ISTORE) {
      const TYPE_ID type = WN_desc(stmt);
      if (!CFG_Integer_Type(type) || WN_rtype(WN_kid1(stmt)) != Pointer_type ||
          WN_field_id(stmt) != 0) {
        Reject_Leaf("RV64 CG control flow requires a typed integer store");
      }
      Check_Aligned_Scalar_Access(WN_ty(stmt), type, WN_store_offset(stmt));
      const char *value = Emit_CFG_Value(WN_kid0(stmt), cfg, 0);
      const char *base = Emit_CFG_Value(WN_kid1(stmt), cfg, 1);
      const INT width = MTYPE_byte_size(type);
      const INT offset = Legalize_Displacement(base, WN_store_offset(stmt), width, zero);
      Emit_Store(Atomic_Store_TOP(width), value, base, offset);
    } else if (op == OPR_EVAL) {
      Emit_CFG_Value(WN_kid0(stmt), cfg, 0);
    } else if (op == OPR_RETURN) {
      Adjust_Stack(cfg.sp, zero, frame);
      Emit_Immediate(TOP_jalr, zero, return_address, 0);
    } else if (op != OPR_COMMENT) {
      char label[48];
      snprintf(label, sizeof(label), ".Lrv64_opt_%u_%u", label_group, WN_label_number(stmt));
      if (op == OPR_LABEL) {
        fprintf(assembly_stream, "%s:\n", label);
      } else if (op == OPR_GOTO) {
        Emit_Local_Jump(label, zero);
      } else {
        Emit_CFG_Branch(stmt, label, cfg);
      }
    }
  }
}

// Return the bounded SP-relative home of a scalar or packed complex word.
// A volatile access must cover a complete, naturally aligned integer home.
static INT Call_Home_Offset(const RV64_Call_Frame &frame, const WN *wn,
                            WN_OFFSET offset, TYPE_ID type)
{
  const INT width = MTYPE_byte_size(type);
  const ST *symbol = WN_st(wn);
  if (symbol == SP_Sym || symbol == FP_Sym) {
    const INT64 displacement = offset + (symbol == FP_Sym ? frame.size : 0);
    if (offset < 0 || offset % width != 0 || !ISA_LC_Value_In_Class(displacement, LC_simm12) ||
        (symbol == SP_Sym && offset + width > Current_PU_Actual_Size)) {
      Reject_Leaf("RV64 call sequence has an invalid stack argument displacement");
    }
    return displacement;
  }
  if (ST_class(symbol) == CLASS_PREG) {
    const RV64_Preg_Homes::const_iterator slot = frame.pregs.find(offset);
    if (slot == frame.pregs.end()) {
      Reject_Leaf("RV64 call sequence uses a temporary without a frame home");
    }
    return Stack_Displacement(slot->second, 0, frame.size);
  }
  const RV64_Fixed_Homes::const_iterator slot = frame.objects.find(WN_st_idx(wn));
  const TY_IDX object = ST_type(symbol);
  const INT align = TY_align(object);
  const bool packed = (type == MTYPE_U8 && TY_mtype(object) == MTYPE_C4) ||
                      (type == MTYPE_U4 && RV64_Complex_Half_Object(object));
  const INT required_align = packed ? width / 2 : width;
  const bool whole_integer_local = CFG_Integer_Type(type) && TY_kind(object) == KIND_SCALAR &&
                                   TY_mtype(object) == type && TY_size(object) == width &&
                                   ST_class(symbol) == CLASS_VAR && ST_sclass(symbol) == SCLASS_AUTO &&
                                   WN_field_id(wn) == 0 && offset == 0;
  if (slot == frame.objects.end() || (WN_Is_Volatile_Mem(wn) && !whole_integer_local) ||
      offset < 0 || required_align > align || offset % required_align != 0 ||
      offset > static_cast<INT64>(TY_size(object)) - width) {
    Reject_Leaf("RV64 call sequence requires an aligned local scalar access");
  }
  const INT64 displacement = slot->second + offset;
  if (!ISA_LC_Value_In_Class(displacement + (packed ? required_align : 0), LC_simm12)) {
    Reject_Leaf("RV64 call sequence frame access exceeds the immediate range");
  }
  return displacement;
}

// Move bits across the FP/GPR banks through a compiler-owned aligned slot.
// A narrow real passed in an integer argument register leaves its upper bits
// unspecified. The load defines the native representation of that lane.
static TN *Expand_Framed_Bit_Transfer(TN *source, TYPE_ID type, const RV64_Call_Frame &frame, OPS *ops)
{
  const bool source_real = TN_register_class(source) == ISA_REGISTER_CLASS_float;
  const bool target_real = RV64_Real_Registers_Enabled(type);
  if (source_real == target_real) {
    return source;
  }
  const bool word = (source_real ? TN_size(source) : MTYPE_byte_size(type)) == 4;
  TN *address = Gen_Literal_TN(frame.transfer, 4);
  TN *result = Build_TN_Of_Mtype(type);
  Build_OP(source_real ? (word ? TOP_fsw : TOP_fsd) : (word ? TOP_sw : TOP_sd),
           source, SP_TN, address, ops);
  Build_OP(target_real ? (word ? TOP_flw : TOP_fld) : (word ? TOP_lw : TOP_ld),
           result, SP_TN, address, ops);
  return result;
}

// Store a scalar or packed word using its proven alignment. Packed complex
// homes with component alignment use a separate store for each component.
static void Expand_Framed_Store(TYPE_ID type, TN *value, INT offset, OPS *ops)
{
  const bool halves = type == MTYPE_U4 && offset % 4 == 2;
  if (halves || (type == MTYPE_U8 && offset % 8 == 4)) {
    const INT lane = halves ? 2 : 4;
    const TOP store = halves ? TOP_sh : TOP_sw;
    TN *high = Build_TN_Of_Mtype(type);
    Build_OP(TOP_srli, high, value, Gen_Literal_TN(lane * 8, 4), ops);
    Build_OP(store, value, SP_TN, Gen_Literal_TN(offset, 4), ops);
    Build_OP(store, high, SP_TN, Gen_Literal_TN(offset + lane, 4), ops);
    return;
  }
  const TOP top = type == MTYPE_F4 ? TOP_fsw : type == MTYPE_F8 ? TOP_fsd
                                  : Atomic_Store_TOP(MTYPE_byte_size(type));
  Build_OP(top, value, SP_TN, Gen_Literal_TN(offset, 4), ops);
}

// Obtain a dedicated ABI register or reload a memory value. A U2 load
// can be zero-extended to either word or XLEN by WHIRL simplification.
// Carry the WHIRL volatile qualifier onto a direct halfword load.
static TN *Expand_Framed_Read(const WN *value, const RV64_Call_Frame &frame, OPS *ops)
{
  const TYPE_ID type = WN_rtype(value);
  const TYPE_ID desc = WN_desc(value);
  const WN_OFFSET offset = WN_load_offset(value);
  const bool widened_halfword = desc == MTYPE_U2 && type == MTYPE_U8;
  if ((WN_field_id(value) != 0 && (desc != MTYPE_U2 ||
       !Is_Aligned_Halfword_Field(ST_type(WN_st(value)), offset, WN_field_id(value)))) ||
      (Mtype_comparison(desc) != type && !widened_halfword)) {
    Reject_Leaf("RV64 call sequence requires a typed scalar load");
  }
  if (ST_class(WN_st(value)) == CLASS_PREG && Preg_Is_Dedicated(offset)) {
    return Expand_Framed_Bit_Transfer(Bound_Preg_TN(offset, MTYPE_byte_size(type)), type, frame, ops);
  }
  const INT slot = Call_Home_Offset(frame, value, offset, desc);
  TN *result = Build_TN_Of_Mtype(type);
  const bool halves = desc == MTYPE_U4 && slot % 4 == 2;
  if (halves || (type == MTYPE_U8 && slot % 8 == 4)) {
    const INT lane = halves ? 2 : 4;
    const TOP load = halves ? TOP_lhu : TOP_lwu;
    TN *low = Build_TN_Of_Mtype(type);
    TN *high = Build_TN_Of_Mtype(type);
    Build_OP(load, low, SP_TN, Gen_Literal_TN(slot, 4), ops);
    Build_OP(load, high, SP_TN, Gen_Literal_TN(slot + lane, 4), ops);
    Build_OP(TOP_slli, high, high, Gen_Literal_TN(lane * 8, 4), ops);
    Build_OP(TOP_or, result, low, high, ops);
    return result;
  }
  TOP top = type == MTYPE_F4 ? TOP_flw : type == MTYPE_F8 ? TOP_fld : Atomic_Load_TOP(desc);
  Build_OP(top, result, SP_TN, Gen_Literal_TN(slot, 4), ops);
  if (WN_Is_Volatile_Mem(value)) {
    Set_OP_volatile(OPS_last(ops));
  }
  return result;
}

// Get a lowered call's prototype without changing the call or its arguments.
static TY_IDX RV64_Call_Prototype(const WN *call)
{
  return WN_operator(call) == OPR_ICALL ? WN_ty(call) : ST_pu_type(WN_st(call));
}

// Route complex and floating calls, and variadic calls needing typed
// arguments or an indirect target, through the scalar frame.
static bool Has_Framed_Floating_Call(const WN *body)
{
  for (const WN *stmt = body; stmt != NULL; stmt = WN_next(stmt)) {
    const OPERATOR op = WN_operator(stmt);
    if (op == OPR_CALL || op == OPR_PICCALL || op == OPR_ICALL) {
      const TY_IDX ty = RV64_Call_Prototype(stmt);
      const TYPE_ID result = TY_mtype(TY_ret_type(ty));
      if (TY_is_varargs(ty)) {
        if (op == OPR_ICALL || result != MTYPE_U8)
          return true;
        for (INT index = 0; index < WN_num_actuals(stmt); ++index) {
          const WN *parm = WN_actual(stmt, index);
          if (WN_operator(parm) == OPR_PARM &&
              (TY_kind(WN_ty(parm)) == KIND_POINTER || TY_mtype(WN_ty(parm)) != MTYPE_U8)) {
            return true;
          }
        }
      }
      if (RV64_LP64D_Real(result) || RV64_Complex_Enabled(result) ||
          RV64_Complex_Half_Value(TY_ret_type(ty)) || RV64_Scalar_Half_Value(TY_ret_type(ty))) {
        return true;
      }
      for (TYLIST_IDX parm = TY_parms(ty); Tylist_Table[parm] != 0; ++parm) {
        const TYPE_ID type = TY_mtype(Tylist_Table[parm]);
        if (RV64_LP64D_Real(type) || RV64_Complex_Enabled(type) ||
            RV64_Complex_Half_Value(Tylist_Table[parm]) || RV64_Scalar_Half_Value(Tylist_Table[parm])) {
          return true;
        }
      }
    }
  }
  return false;
}

// Typed global accesses in callers, global stores, halfword objects, boxed
// runtime payloads and the variadic cursor use the scalar frame's storage.
static bool Has_Framed_Storage(const WN *body)
{
  bool has_call = false;
  for (const WN *stmt = body; stmt != NULL; stmt = WN_next(stmt)) {
    const OPERATOR op = WN_operator(stmt);
    if (op == OPR_CALL || op == OPR_PICCALL || op == OPR_ICALL) {
      has_call = true;
      break;
    }
  }
  for (const WN *stmt = body; stmt != NULL; stmt = WN_next(stmt)) {
    if (WN_operator(stmt) == OPR_ISTORE && WN_desc(stmt) == MTYPE_U2 &&
        TY_kind(WN_ty(stmt)) == KIND_POINTER && TY_kind(TY_pointed(WN_ty(stmt))) == KIND_STRUCT) {
      return true;
    }
    if (WN_operator(stmt) == OPR_STID &&
        ST_class(WN_st(stmt)) == CLASS_VAR && ST_sclass(WN_st(stmt)) == SCLASS_AUTO &&
        (WN_desc(stmt) == MTYPE_U2 || RV64_Complex_Enabled(TY_mtype(ST_type(WN_st(stmt)))))) {
      return true;
    }
    for (WN_ITER *iter = WN_WALK_TreeIter(const_cast<WN *>(stmt)); iter != NULL;
         iter = WN_WALK_TreeNext(iter)) {
      const WN *node = WN_ITER_wn(iter);
      const OPERATOR op = WN_operator(node);
      if ((op == OPR_LDA && WN_st(node) == FP_Sym) ||
          (op == OPR_TAS && WN_rtype(node) == MTYPE_F8 && WN_operator(WN_kid0(node)) != OPR_INTCONST)) {
        WN_WALK_Abort(iter);
        return true;
      }
      if ((op == OPR_ILOAD && (WN_desc(node) == MTYPE_U2 ||
                              (has_call && CFG_Integer_Type(WN_desc(node)))) &&
           Is_Global_Data_Address(WN_kid0(node))) ||
          (op == OPR_ISTORE && (CFG_Integer_Type(WN_desc(node)) || WN_desc(node) == MTYPE_U2) &&
           Is_Global_Data_Address(WN_kid1(node)))) {
        WN_WALK_Abort(iter);
        return true;
      }
      if (Is_Global_Data_Address(node) && TY_kind(WN_ty(node)) == KIND_POINTER) {
        const TY_IDX type = TY_pointed(WN_ty(node));
        if (TY_mtype(type) == MTYPE_U2 || RV64_Complex_Half_Object(type)) {
          WN_WALK_Abort(iter);
          return true;
        }
      }
    }
  }
  return false;
}

// Save an integer-convention binary16 parameter in the canonical F8 box.
// The caller owns incoming stack slots, so write only the local formal home.
static void Save_Half_Fallback_Formal(const RV64_Formal &formal, const RV64_Call_Frame &frame,
                                      INT offset, OPS *ops)
{
  TN *payload = Build_TN_Of_Mtype(MTYPE_U8);
  if (formal.preg == 0) {
    const INT64 incoming = frame.size + formal.stack_offset;
    if (!ISA_LC_Value_In_Class(incoming, LC_simm12))
      Reject_Leaf("RV64 incoming binary16 stack slot exceeds the immediate range");
    Build_OP(TOP_lhu, payload, SP_TN, Gen_Literal_TN(incoming, 4), ops);
  } else {
    TN *shift = Gen_Literal_TN(48, 4);
    Build_OP(TOP_slli, payload, Bound_Preg_TN(formal.preg), shift, ops);
    Build_OP(TOP_srli, payload, payload, shift, ops);
  }
  TN *box = Build_TN_Of_Mtype(MTYPE_U8);
  Build_OP(TOP_lui, box, Gen_Literal_TN(0xffff0, 4), ops);
  Build_OP(TOP_or, box, box, payload, ops);
  Expand_Framed_Store(MTYPE_U8, box, offset, ops);
}

// Resolve local homes and incoming stack arguments after shared frame layout.
static void Allocate_Call_Homes(RV64_Call_Frame &frame)
{
  for (RV64_Fixed_Homes::iterator home = frame.objects.begin(); home != frame.objects.end(); ++home) {
    if (frame.formal_homes.count(home->first) == 0) {
      Allocate_Object(&St_Table[home->first]);
    }
  }
  frame.size = Finalize_Stack_Frame();
  if (frame.size <= 0 || frame.size % 16 != 0 || !ISA_LC_Value_In_Class(frame.size, LC_simm12)) {
    Reject_Leaf("RV64 call sequence requires an encodable aligned frame");
  }
  for (RV64_Fixed_Homes::iterator home = frame.objects.begin(); home != frame.objects.end(); ++home) {
    const std::map<ST_IDX, ST *>::const_iterator formal = frame.formal_homes.find(home->first);
    ST *symbol = formal == frame.formal_homes.end() ? &St_Table[home->first] : formal->second;
    ST *base;
    INT64 offset;
    Base_Symbol_And_Offset(symbol, &base, &offset);
    if (base == FP_Sym) {
      offset += frame.size;
    }
    if ((base != SP_Sym && base != FP_Sym) || offset < 0 ||
        offset > frame.size - static_cast<INT64>(TY_size(ST_type(symbol)))) {
      Reject_Leaf("RV64 call sequence requires a fixed frame home");
    }
    home->second = offset;
  }
  for (RV64_Fixed_Homes::const_iterator arg = frame.incoming.begin(); arg != frame.incoming.end(); ++arg) {
    frame.objects[arg->first] = frame.size + arg->second;
  }
}

// Select the native store for one existing lowered scalar memory descriptor.
static TOP Framed_Store_TOP(TYPE_ID type)
{
  return type == MTYPE_F4 ? TOP_fsw : type == MTYPE_F8 ? TOP_fsd
                         : Atomic_Store_TOP(MTYPE_byte_size(type));
}

// Expand the inverse of a lowered branch using the scalar frame operands.
// The label TN records the branch operands through allocation. The emitter
// prints the final local skip and JAL using the verified WHIRL label.
static void Expand_Framed_Branch(const WN *stmt, const RV64_Formals &formals,
                                 const RV64_Call_Frame &frame, OPS *ops)
{
  const WN *test = WN_kid0(stmt);
  const bool inverse_when_true = WN_operator(stmt) == OPR_FALSEBR;
  bool swap;
  const TOP relation = CFG_Branch_TOP(test, inverse_when_true, swap);
  TOP inverse;
  TN *first;
  TN *second;
  if (relation != TOP_UNDEFINED && CFG_Integer_Type(WN_desc(test))) {
    first = Expand_Leaf_Expression(WN_kid0(test), formals, 0, ops, NULL, &frame);
    second = Expand_Leaf_Expression(WN_kid1(test), formals, 0, ops, NULL, &frame);
    inverse = relation;
  } else {
    if (!CFG_Integer_Type(WN_rtype(test))) {
      Reject_Leaf("RV64 framed branch requires an integer condition");
    }
    first = Expand_Leaf_Expression(test, formals, 0, ops, NULL, &frame);
    second = Zero_TN;
    inverse = inverse_when_true ? TOP_bne : TOP_beq;
    swap = false;
  }
  Build_OP(inverse, swap ? second : first, swap ? first : second,
           Gen_Label_TN(WN_label_number(stmt), 0), ops);
}

// Verify and consume shared entry stores for the unused integer argument
// registers. Their offsets in the ABI window follow the incoming slot order.
static WN *Bind_Framed_Vararg_Saves(WN *body, INT save_bytes)
{
  const INT past_last = Last_Int_Preg_Param_Offset + 1;
  for (INT preg = past_last - save_bytes / 8; preg < past_last; ++preg) {
    PLOC location = {};
    PLOC_reg(location) = preg;
    if (body == NULL || WN_operator(body) != OPR_STID || WN_desc(body) != MTYPE_I8 ||
        WN_st(body) != Get_Vararg_Symbol(location) || WN_store_offset(body) != 0) {
      Reject_Leaf("RV64 CG requires an entry store for each variadic GPR");
    }
    const WN *source = WN_kid0(body);
    if (WN_operator(source) != OPR_LDID || WN_rtype(source) != MTYPE_I8 ||
        WN_desc(source) != MTYPE_I8 || ST_class(WN_st(source)) != CLASS_PREG ||
        WN_load_offset(source) != preg) {
      Reject_Leaf("RV64 CG expected the variadic input PREG in the entry copy");
    }
    body = WN_next(body);
  }
  if (body != NULL && WN_operator(body) == OPR_PRAGMA && WN_pragma(body) == WN_PRAGMA_PREAMBLE_END) {
    body = WN_next(body);
  }
  return body;
}

// Emit the scalar and complex statements materialized by shared lowering.
// Formal and virtual PREG homes survive calls and incoming control-flow edges.
// Branches use verified local labels and returns share the frame epilogue.
// Direct volatile halfword stores retain their WHIRL memory qualifier.
static void Emit_Framed_Floating(WN *body, const RV64_Formals &formals,
                                 const char *zero, const char *ra, bool variadic)
{
  const INT vararg_save_bytes = variadic ? MAX(-RV64_Vararg_Start_Offset(), 0) : 0;
  if (variadic) {
    if (Current_PU_Stack_Model != SMODEL_LARGE || STB_size(FP_Sym) < vararg_save_bytes) {
      Reject_Leaf("RV64 variadic entry requires a fixed incoming save area");
    }
    body = Bind_Framed_Vararg_Saves(body, vararg_save_bytes);
  }
  RV64_Call_Frame frame;
  Set_Frame_Has_Calls(TRUE);
  ST *saved_ra = Gen_Temp_Symbol(MTYPE_To_TY(MTYPE_U8), "rv64_saved_ra");
  Allocate_Temp_To_Memory(saved_ra);
  ST *transfer = Gen_Temp_Symbol(MTYPE_To_TY(MTYPE_U8), "rv64_fp_transfer");
  Allocate_Temp_To_Memory(transfer);
  for (INT index = 0; index < formals.count; ++index) {
    const RV64_Formal &formal = formals.bindings[index];
    const TYPE_ID type = TY_mtype(formal.type);
    if (formal.promoted_preg != 0 ||
        (!RV64_Real_Registers_Enabled(type) && !RV64_Complex_Enabled(type) && !CFG_Integer_Type(type))) {
      Reject_Leaf("RV64 floating call sequence requires scalar or complex formals");
    }
    if (formal.preg == 0 && !RV64_Scalar_Half_Value(formal.type)) {
      frame.incoming[formal.symbol] = formal.stack_offset;
    } else {
      ST *home = Gen_Temp_Symbol(formal.type, "rv64_call_formal");
      Set_ST_Srcpos(*home, ST_Srcpos(St_Table[formal.symbol]));
      Allocate_Temp_To_Memory(home);
      frame.formal_homes[formal.symbol] = home;
      frame.objects[formal.symbol] = 0;
    }
  }
  const bool control_flow = Has_Lowered_Control_Flow(body);
  std::set<LABEL_IDX> labels;
  std::set<LABEL_IDX> targets;
  OPERATOR last = OPR_COMMENT;
  const INT64 bytes_per_node = 16 * RV64_INSTRUCTION_BYTES;
  INT64 size_bound = (formals.count + 4) * bytes_per_node;
  for (WN *stmt = body; stmt != NULL; stmt = WN_next(stmt)) {
    const OPERATOR op = WN_operator(stmt);
    if (op == OPR_STID && (WN_field_id(stmt) == 0 ||
        (WN_desc(stmt) == MTYPE_U2 && Is_Aligned_Halfword_Field(ST_type(WN_st(stmt)),
                                                              WN_store_offset(stmt), WN_field_id(stmt))))) {
      const ST *symbol = WN_st(stmt);
      if (ST_class(symbol) == CLASS_PREG) {
        if (!Preg_Is_Dedicated(WN_store_offset(stmt))) {
          Ensure_Preg_Home(frame.pregs, WN_store_offset(stmt));
        }
      } else if (ST_class(symbol) == CLASS_VAR && ST_sclass(symbol) == SCLASS_AUTO &&
                 (TY_kind(ST_type(symbol)) == KIND_SCALAR || TY_kind(ST_type(symbol)) == KIND_POINTER ||
                  WN_desc(stmt) == MTYPE_U2 || RV64_Complex_Half_Object(ST_type(symbol)))) {
        frame.objects[WN_st_idx(stmt)] = 0;
      } else if (symbol != SP_Sym && frame.objects.count(WN_st_idx(stmt)) == 0 &&
                 frame.incoming.count(WN_st_idx(stmt)) == 0) {
        Reject_Leaf("RV64 hard-float calls cannot store to this symbol");
      }
    } else if (op == OPR_LABEL) {
      if (!labels.insert(WN_label_number(stmt)).second)
        Reject_Leaf("RV64 framed procedure has a duplicate label");
    } else if (op == OPR_GOTO || op == OPR_TRUEBR || op == OPR_FALSEBR) {
      targets.insert(WN_label_number(stmt));
    } else if (op != OPR_CALL && op != OPR_PICCALL && op != OPR_ICALL &&
               op != OPR_ISTORE && op != OPR_COMMENT && op != OPR_RETURN && op != OPR_EVAL) {
      Reject_Leaf("RV64 CG cannot emit this framed floating statement");
    }
    if (op != OPR_COMMENT)
      last = op;
    if (control_flow) {
      for (WN_ITER *iter = WN_WALK_TreeIter(stmt); iter != NULL; iter = WN_WALK_TreeNext(iter)) {
        size_bound += bytes_per_node;
        if (!ISA_LC_Value_In_Class(size_bound, LC_pcrel21)) {
          WN_WALK_Abort(iter);
          Reject_Leaf("RV64 framed control flow exceeds the local JAL range");
        }
      }
    }
  }
  if (last != OPR_RETURN && last != OPR_GOTO)
    Reject_Leaf("RV64 framed procedure falls through its boundary");
  if (!std::includes(labels.begin(), labels.end(), targets.begin(), targets.end()))
    Reject_Leaf("RV64 framed control flow branches outside the procedure");
  Allocate_Call_Homes(frame);
  frame.transfer = Stack_Displacement(transfer, 0, frame.size);
  const char *sp = ABI_PROPERTY_Reg_Name(ISA_REGISTER_CLASS_integer, 2);
  const INT64 ra_offset = Stack_Displacement(saved_ra, 0, frame.size);
  fputs(" .option push\n .cfi_startproc\n", assembly_stream);
  if (rv64_compressed) {
    fputs(" .option rvc\n", assembly_stream);
  }
  if (rv64_link_relax) {
    fputs(" .option relax\n", assembly_stream);
  }
  Adjust_Stack(sp, zero, -frame.size);
  fprintf(assembly_stream, " .cfi_def_cfa_offset %lld\n", static_cast<long long>(frame.size));
  Emit_Stack_Access(sp, zero, TOP_sd, ra, ra_offset);
  fprintf(assembly_stream, " .cfi_offset 1,%lld\n", static_cast<long long>(ra_offset - frame.size));

  BB *entry = Begin_Leaf_Block();
  OPS saves = OPS_EMPTY;
  const INT past_last = Last_Int_Preg_Param_Offset + 1;
  for (INT offset = -vararg_save_bytes; offset < 0; offset += 8) {
    const INT preg = past_last + offset / 8;
    Expand_Framed_Store(MTYPE_I8, Bound_Preg_TN(preg), frame.size + offset, &saves);
  }
  for (INT index = 0; index < formals.count; ++index) {
    const RV64_Formal &formal = formals.bindings[index];
    const bool half = RV64_Scalar_Half_Value(formal.type);
    if (formal.preg == 0 && !half) {
      continue;
    }
    const TYPE_ID type = TY_mtype(formal.type);
    const INT64 offset = frame.objects.find(formal.symbol)->second;
    if (half && !Is_Fp_Output_Preg(formal.preg)) {
      Save_Half_Fallback_Formal(formal, frame, offset, &saves);
    } else if (formal.half_copy != NULL) {
      TN *packed = Expand_Leaf_Expression(WN_kid0(formal.half_copy), formals, 0, &saves, NULL, &frame);
      Expand_Framed_Store(MTYPE_U4, packed, offset, &saves);
    } else if (RV64_Complex_Enabled(type)) {
      const TYPE_ID component = RV64_Complex_Parm_Type(type, formal.location);
      const INT width = MTYPE_byte_size(component);
      for (INT lane = 0; lane * width < TY_size(formal.type); ++lane) {
        const PLOC piece = RV64_Complex_Parm_Piece(formal.location, type, lane);
        TN *value;
        if (PLOC_on_stack(piece)) {
          const INT64 incoming = frame.size + PLOC_offset(piece) - Formal_Save_Area_Size;
          if (!ISA_LC_Value_In_Class(incoming, LC_simm12)) {
            Reject_Leaf("RV64 incoming complex stack word exceeds the immediate range");
          }
          value = Build_TN_Of_Mtype(MTYPE_U8);
          Build_OP(TOP_ld, value, SP_TN, Gen_Literal_TN(incoming, 4), &saves);
        } else {
          value = Bound_Preg_TN(PLOC_reg(piece), width);
        }
        Expand_Framed_Store(component, value, offset + lane * width, &saves);
      }
    } else {
      const INT width = MTYPE_byte_size(type);
      const TYPE_ID storage = RV64_Real_Registers_Enabled(type) && Is_Int_Output_Preg(formal.preg)
          ? (type == MTYPE_F4 ? MTYPE_U4 : MTYPE_U8) : type;
      Expand_Framed_Store(storage, Bound_Preg_TN(formal.preg, width), offset, &saves);
    }
  }
  Emit_Leaf_Block(entry, &saves, false, false, true);

  const unsigned label_group = next_local_label++;
  char epilogue[48];
  snprintf(epilogue, sizeof(epilogue), ".Lrv64_frame_exit_%u", label_group);
  for (const WN *stmt = body; stmt != NULL; stmt = WN_next(stmt)) {
    const OPERATOR op = WN_operator(stmt);
    if (op == OPR_CALL || op == OPR_PICCALL) {
      const ST *callee = Direct_Call_Target(stmt);
      const char *plt = Gen_PIC_Shared || Gen_PIC_Call_Shared ? "@plt" : "";
      fprintf(assembly_stream, " call %s%s\n", ST_name(callee), plt);
      continue;
    }
    if (op == OPR_RETURN) {
      if (WN_next(stmt) != NULL) {
        Emit_Local_Jump(epilogue, zero);
      }
      continue;
    }
    if (op == OPR_COMMENT)
      continue;
    if (op == OPR_LABEL || op == OPR_GOTO || op == OPR_TRUEBR || op == OPR_FALSEBR) {
      char target[48];
      snprintf(target, sizeof(target), ".Lrv64_frame_%u_%u", label_group, WN_label_number(stmt));
      if (op == OPR_LABEL) {
        fprintf(assembly_stream, "%s:\n", target);
      } else if (op == OPR_GOTO) {
        Emit_Local_Jump(target, zero);
      } else {
        BB *bb = Begin_Leaf_Block();
        OPS ops = OPS_EMPTY;
        Expand_Framed_Branch(stmt, formals, frame, &ops);
        Emit_Leaf_Block(bb, &ops, false, false, true, target);
      }
      continue;
    }
    BB *bb = Begin_Leaf_Block();
    OPS ops = OPS_EMPTY;
    if (op == OPR_ICALL) {
      const WN *target = WN_kid(stmt, WN_kid_count(stmt) - 1);
      TN *address = Expand_Leaf_Expression(target, formals, 0, &ops, NULL, &frame);
      Build_OP(TOP_jalr, RA_TN, address, Gen_Literal_TN(0, 4), &ops);
    } else if (op == OPR_EVAL) {
      Expand_Leaf_Expression(WN_kid0(stmt), formals, 0, &ops, NULL, &frame);
    } else {
      const TYPE_ID desc = WN_desc(stmt);
      const TYPE_ID source_type = WN_rtype(WN_kid0(stmt));
      const WN_OFFSET offset = WN_store_offset(stmt);
      const bool abi_register = op == OPR_STID && ST_class(WN_st(stmt)) == CLASS_PREG &&
                                Preg_Is_Dedicated(offset);
      const bool word_argument = abi_register && Is_Int_Output_Preg(offset) &&
                                 (desc == MTYPE_I8 || desc == MTYPE_U8) &&
                                 (source_type == MTYPE_I4 || source_type == MTYPE_U4);
      if ((!CFG_Integer_Type(desc) && desc != MTYPE_U2 && !RV64_Real_Registers_Enabled(desc)) ||
          RV64_Real_Registers_Enabled(desc) != RV64_Real_Registers_Enabled(source_type) ||
          (!word_argument && MTYPE_byte_size(Mtype_comparison(desc)) != MTYPE_byte_size(source_type))) {
        Reject_Leaf("RV64 call sequence requires a typed scalar store");
      }
      TN *value = Expand_Leaf_Expression(WN_kid0(stmt), formals, 0, &ops, NULL, &frame);
      if (op == OPR_ISTORE) {
        const TY_IDX address_type = WN_ty(stmt);
        const WN *base = WN_kid1(stmt);
        const bool global = WN_field_id(stmt) == 0 && Is_Global_Data_Address(base);
        const WN_OFFSET displacement = global ? 0 : offset;
        if (TY_kind(address_type) != KIND_POINTER || TY_is_const(TY_pointed(address_type)) ||
            WN_rtype(base) != Pointer_type || (WN_field_id(stmt) != 0 && desc != MTYPE_U2) ||
            WN_Is_Volatile_Mem(stmt) || !ISA_LC_Value_In_Class(displacement, LC_simm12)) {
          Reject_Leaf("RV64 hard-float calls require an aligned scalar indirect store");
        }
        Check_Aligned_Scalar_Access(address_type, desc, displacement, WN_field_id(stmt));
        TN *address = global ? Expand_Framed_Data_Address(base, offset, TY_pointed(address_type), &ops)
                             : Expand_Leaf_Expression(base, formals, 0, &ops, NULL, &frame);
        Build_OP(Framed_Store_TOP(desc), value, address, Gen_Literal_TN(displacement, 4), &ops);
      } else if (word_argument) {
        // The psABI sign-extends every 32-bit integer at the XLEN boundary.
        Build_OP(TOP_addiw, Bound_Preg_TN(offset), value, Gen_Literal_TN(0, 4), &ops);
      } else if (abi_register) {
        const TYPE_ID transport = RV64_Real_Registers_Enabled(desc) && Is_Int_Output_Preg(offset)
            ? (desc == MTYPE_F4 ? MTYPE_U4 : MTYPE_U8) : desc;
        value = Expand_Framed_Bit_Transfer(value, transport, frame, &ops);
        Append_Leaf_Copy(transport, Bound_Preg_TN(offset, MTYPE_byte_size(transport)), value, &ops);
      } else {
        const INT slot = Call_Home_Offset(frame, stmt, offset, desc);
        Expand_Framed_Store(desc, value, slot, &ops);
        if (WN_Is_Volatile_Mem(stmt)) {
          Set_OP_volatile(OPS_last(&ops));
        }
      }
    }
    Emit_Leaf_Block(bb, &ops, false, false, true);
  }
  fprintf(assembly_stream, "%s:\n", epilogue);
  Emit_Stack_Access(sp, zero, TOP_ld, ra, ra_offset);
  fputs(" .cfi_restore 1\n", assembly_stream);
  Adjust_Stack(sp, zero, frame.size);
  fputs(" .cfi_def_cfa_offset 0\n", assembly_stream);
  Emit_Immediate(TOP_jalr, zero, ra, 0);
  fputs(" .cfi_endproc\n .option pop\n", assembly_stream);
}

// Emit one DWARF line entry for the first real source position in the body.
// The assembler owns the encoding and file numbers are local to this stream.
static void Emit_Source_Line(const WN *body)
{
  if (Debug_Level == 0) {
    return;
  }
  SRCPOS position = 0;
  for (; body != NULL; body = WN_next(body)) {
    position = WN_linenum(body);
    if (SRCPOS_filenum(position) != 0 && Srcpos_To_Line(position) != 0) {
      break;
    }
  }
  if (body == NULL) {
    return;
  }
  const char *file = NULL;
  const char *directory = NULL;
  Get_Srcpos_Filename(position, &file, &directory);
  if (file == NULL || *file == '\0') {
    Reject_Leaf("RV64 CG requires a mapped source file for debug line output");
  }
  std::string path;
  if (*file != '/' && directory != NULL && *directory != '\0') {
    path = std::string(directory) + '/';
  }
  path += file;
  const unsigned number = emitted_source_files.size() + 1;
  const std::pair<std::map<std::string, unsigned>::iterator, bool> entry =
      emitted_source_files.insert(std::make_pair(path, number));
  if (entry.second) {
    fprintf(assembly_stream, " .file %u \"", number);
    for (std::string::const_iterator it = path.begin(); it != path.end(); ++it) {
      if (*it == '\n' || *it == '\r') {
        Reject_Leaf("RV64 CG source path contains a line break");
      }
      if (*it == '\\' || *it == '"') {
        fputc('\\', assembly_stream);
      }
      fputc(*it, assembly_stream);
    }
    fputs("\"\n", assembly_stream);
  }
  fprintf(assembly_stream, " .loc %u %d 0\n", entry.first->second, Srcpos_To_Line(position));
}

// Emit admitted scalar and RVV procedures with their original binding.
// At -O0, ordered atomics, including CAS with failure writeback, use typed ABI bindings.
// The C11 constant lock-free query uses the selected atomic ISA.
// An admitted C fallthrough leaf also emits a terminal return.
// Pointer leaf results and 32-bit literal results use the integer ABI.
// Naturally aligned FP memory and complex return pairs use the scalar TN path.
// Automatic halfword stores and scalar half fallback use fixed frame homes.
// The front-end preamble marker has no machine effect once the inputs are bound.
static WN *Generate_Procedure(WN *pu, ALIAS_MANAGER *, DST_IDX, BOOL region)
{
  if (region || WN_operator(pu) != OPR_FUNC_ENTRY) {
    Reject_Leaf("RV64 CG requires a whole scalar procedure");
  }
  const ST *symbol = WN_st(pu);
  const char *name = ST_name(symbol);
  const bool local = ST_is_export_local(symbol);
  if (ST_level(symbol) != GLOBAL_SYMTAB || ST_is_weak_symbol(symbol) ||
      (!local && ST_export(symbol) != EXPORT_PREEMPTIBLE) ||
      !Plain_Assembler_Name(name)) {
    Reject_Leaf("RV64 CG requires a global procedure with a plain assembler symbol");
  }

  const TY_IDX type = ST_pu_type(symbol);
  const TY_IDX result_type = TY_ret_type(type);
  const bool void_result = result_type != 0 && TY_kind(result_type) == KIND_VOID;
  const TYPE_ID mtype = TY_mtype(result_type);
  const bool pointer_result = result_type != 0 && TY_kind(result_type) == KIND_POINTER &&
                              mtype == Pointer_type && mtype == MTYPE_U8;
  const bool narrow_result = result_type != 0 && TY_kind(result_type) == KIND_SCALAR &&
                             Is_Narrow_Integer(mtype);
  const INT aggregate_words = RV64_LP64_Integer_Struct_Words(result_type);
  const bool complex_result = Opt_Level == 0 && RV64_Complex_Enabled(mtype);
  const bool half_complex_result = Opt_Level == 0 && RV64_Complex_Half_Value(result_type);
  const bool scalar_half = Opt_Level == 0 && RV64_Scalar_Half_Value(result_type);
  if (!void_result && !pointer_result && !narrow_result && !complex_result && aggregate_words == 0 &&
      (result_type == 0 || TY_kind(result_type) != KIND_SCALAR ||
       (mtype != MTYPE_I8 && mtype != MTYPE_U8 && mtype != MTYPE_I4 && mtype != MTYPE_U4 &&
        !RV64_Real_Registers_Enabled(mtype)))) {
    Reject_Leaf("RV64 CG requires a supported scalar result");
  }
  const INT formal_count = WN_num_formals(pu);
  const bool vector_array = Is_RVV_Array_Signature(type, mtype, formal_count);
  const bool scalar_stores = void_result && Opt_Level == 0;
  if (vector_array && ISA_SUBSET_Value != ISA_SUBSET_rv64gcv) {
    Reject_Leaf("RV64 CG requires -march=rv64gcv for the RVV array-add signature");
  }
  if (vector_array && Opt_Level != 0) {
    Reject_Leaf("RV64GCV array add currently requires -O0");
  }
  RV64_Formals formals = {};
  formals.count = formal_count;
  WN *body = WN_first(WN_func_body(pu));
  const bool floating_call = Opt_Level == 0 && Has_Framed_Floating_Call(body);
  const bool initializer_wrapper = Opt_Level == 0 && ST_is_glb_init_func(symbol);
  const bool framed_locals = Opt_Level == 0 && Has_Framed_Storage(body);
  const bool complex_flow = (complex_result || half_complex_result) && Has_Lowered_Control_Flow(body);
  const bool variadic = TY_is_varargs(type);
  bool framed_formals = Opt_Level == 0 && variadic && mtype != MTYPE_U8;
  const bool ordered_cas = Has_Ordered_CAS(body);
  if (ordered_cas && Opt_Level != 0) {
    Reject_Leaf("RV64 CG ordered compare-exchange lowering currently requires -O0");
  }
  if (formal_count != 0) {
    const bool fp_leaf = Opt_Level == 0 && RV64_LP64D_Real(mtype);
    body = Bind_Formals(pu, body, formals, vector_array,
                        scalar_stores || fp_leaf || complex_result || pointer_result ||
                        ordered_cas || floating_call || framed_locals || (variadic && Opt_Level == 0));
    for (INT index = 0; index < formals.count; ++index) {
      const RV64_Formal &formal = formals.bindings[index];
      const TYPE_ID arg = TY_mtype(formal.type);
      framed_formals |= Opt_Level == 0 && !Is_Fp_Output_Preg(formal.preg) &&
                        (RV64_Complex_Enabled(arg) || RV64_LP64D_Real(arg) ||
                         RV64_Scalar_Half_Value(formal.type));
      framed_formals |= Opt_Level == 0 && RV64_Complex_Half_Value(formal.type);
      framed_formals |= scalar_half && TY_kind(formal.type) == KIND_POINTER;
      framed_formals |= variadic && Opt_Level == 0 &&
                        (arg != MTYPE_U8 || TY_kind(formal.type) == KIND_POINTER);
    }
  }
  if (Opt_Level >= 2) {
    body = Skip_Optimizer_Comments(body);
  }
  if (body != NULL && WN_operator(body) == OPR_PRAGMA &&
      WN_pragma(body) == WN_PRAGMA_PREAMBLE_END) {
    body = Skip_Optimizer_Comments(WN_next(body));
  }
  const bool atomic_access = Is_Atomic_Leaf_Entry(body);
  const bool lock_free_query = Is_Atomic_Lock_Free_Return(body);
  ATOMIC_RMW_FORM atomic_form;
  const bool native_rmw = body != NULL && WN_operator(body) == OPR_INTRINSIC_CALL &&
                          WN_kid_count(body) == 3 && ATOMIC_Decode_RMW(WN_intrinsic(body), atomic_form);
  if (formals.has_narrow_integer && !atomic_access && !ordered_cas && !native_rmw && !framed_formals) {
    Reject_Leaf("RV64 CG requires supported LP64 value parameters");
  }
  if (narrow_result && !atomic_access && !ordered_cas && !native_rmw && !lock_free_query) {
    Reject_Leaf("RV64 CG requires a supported scalar result");
  }
  const ISA_REGISTER_CLASS gpr = ISA_REGISTER_CLASS_integer;
  const INT result_reg = First_Int_Preg_Return_Offset - 1;
  FmtAssert(ABI_PROPERTY_Is_func_val(gpr, result_reg) &&
            ABI_PROPERTY_Is_zero(gpr, 0) && ABI_PROPERTY_Is_ret_addr(gpr, 1),
            ("invalid RV64 leaf register assignments"));
  const char *result = ABI_PROPERTY_Reg_Name(gpr, result_reg);
  const char *zero = ABI_PROPERTY_Reg_Name(gpr, 0);
  const char *return_address = ABI_PROPERTY_Reg_Name(gpr, 1);

  fprintf(assembly_stream, ".p2align 2\n");
  if (!local) {
    fprintf(assembly_stream, ".globl %s\n", name);
  }
  fprintf(assembly_stream, ".type %s,@function\n%s:\n", name, name);
  Emit_Source_Line(body);
  const WN *wide_call = Wide_Call_After_Copies(body);
  const WN *call = Call_After_Copies(body);
  const WN *store = scalar_stores ? First_Scalar_Store(body) : NULL;
  const bool terminal_return = body != NULL && WN_operator(body) == OPR_RETURN &&
                               WN_next(body) == NULL;
  // C permits falling through when the caller discards the result. Main has
  // a defined implicit result, and a noreturn function cannot return.
  PU &procedure = Pu_Table[ST_pu(symbol)];
  const bool c_fallthrough = terminal_return && Opt_Level == 0 && mtype == MTYPE_I4 &&
                            formal_count == 0 && PU_c_lang(procedure) &&
                            !PU_is_mainpu(procedure) && !PU_has_attr_noreturn(procedure);
  if (lock_free_query && Opt_Level == 0 && !void_result && !pointer_result) {
    Emit_C11_Lock_Free_Return(body, mtype, result, zero, return_address);
  } else if (ordered_cas && !pointer_result &&
      (void_result || narrow_result || mtype == MTYPE_I4 || mtype == MTYPE_U4 ||
       mtype == MTYPE_I8 || mtype == MTYPE_U8)) {
    Emit_Lowered_Control_Flow(body, formals, result, zero, return_address, true);
  } else if (native_rmw && !pointer_result && (void_result || narrow_result || mtype == MTYPE_I4 || mtype == MTYPE_U4 ||
                                       mtype == MTYPE_I8 || mtype == MTYPE_U8)) {
    Emit_Ordered_RMW(body, mtype, formals);
  } else if (floating_call || initializer_wrapper || framed_formals || framed_locals ||
             half_complex_result || complex_flow ||
             ((complex_result || scalar_half) && Target_ABI == ABI_lp64)) {
    Emit_Framed_Floating(body, formals, zero, return_address, variadic);
  } else if (store != NULL && (WN_desc(store) == MTYPE_U2 ||
      RV64_LP64D_Real(WN_desc(store)) || Find_Store_Address_Formal(store, formals) != NULL)) {
    Emit_Scalar_Store_Leaf(body, formals);
  } else if ((void_result || narrow_result || mtype == MTYPE_I4 || mtype == MTYPE_U4 ||
              mtype == MTYPE_I8 || mtype == MTYPE_U8) && !pointer_result && atomic_access) {
    Emit_Ordered_Atomic_Leaf(body, mtype, formals);
  } else if (void_result || c_fallthrough) {
    if (!terminal_return) {
      Reject_Leaf("RV64 CG requires a terminal void return without other statements");
    }
    Emit_Shared_Leaf_Return(void_result ? "void return" : "C fallthrough");
  } else if (pointer_result) {
    Emit_Shared_Integer_Return(Terminal_Return_Value(body, mtype), formals);
  } else if (mtype == MTYPE_I4 || mtype == MTYPE_U4) {
    const WN *next;
    const WN *value = Return_Value(body, mtype, next);
    if (formal_count != 0 || next != NULL || WN_operator(value) != OPR_INTCONST) {
      Reject_Leaf("RV64 CG requires a literal return in a 32-bit scalar leaf");
    }
    Emit_Scalar_Return(value, formals, result, zero, return_address);
  } else if (vector_array) {
    Emit_RVV_Array_Add(body, formals, zero, return_address);
  } else if (aggregate_words == 3) {
    Emit_Hidden_Return(body, result_type, formals, zero, return_address);
  } else if (aggregate_words != 0) {
    Emit_Register_Aggregate_Return(body, result_type, formals, zero, return_address);
  } else if (complex_result) {
    Emit_Complex_Register_Return(body, result_type, formals);
  } else if (RV64_Real_Registers_Enabled(mtype)) {
    if (Target_ABI == ABI_lp64 && Opt_Level != 0) {
      Reject_Leaf("RV64 LP64 scalar real code generation requires -O0");
    }
    // These paths have no fixed-displacement local branches. GAS can use
    // C encodings and the linker can relax calls without changing CG layout.
    fputs(" .option push\n .cfi_startproc\n", assembly_stream);
    if (rv64_compressed) {
      fputs(" .option rvc\n", assembly_stream);
    }
    if (rv64_link_relax) {
      fputs(" .option relax\n", assembly_stream);
    }
    if (const WN *forward = Scalar_Forwarding_Call(body, formals, mtype)) {
      Emit_Scalar_Forward(forward, zero, return_address);
    } else if (Target_ABI == ABI_lp64) {
      Emit_LP64_Real_Return(body, mtype, formals, result, zero, return_address);
    } else {
      Emit_Shared_Floating_Return(body, mtype, formals, zero, return_address);
    }
    fputs(" .cfi_endproc\n .option pop\n", assembly_stream);
  } else if (wide_call != NULL) {
    if (mtype != MTYPE_U8) {
      Reject_Leaf("RV64 CG wide calls require a U8 caller result");
    }
    Emit_Wide_Call_Return(wide_call, body, formals, zero, return_address);
  } else if (call != NULL) {
    if (mtype != MTYPE_U8) {
      Reject_Leaf("RV64 CG scalar calls require a U8 caller result");
    }
    Emit_Call_Return(call, body, formals, result, zero, return_address);
  } else if (TY_is_varargs(type)) {
    Emit_Variadic_Return(body, formals, result, zero, return_address);
  } else if (body != NULL && WN_operator(body) == OPR_INTRINSIC_CALL) {
    if (WN_intrinsic(body) == INTRN_SYNCHRONIZE) {
      Emit_Atomic_Fence(body, mtype, formals);
    } else {
      Emit_Atomic_Update(body, mtype, formals);
    }
  } else if (Opt_Level >= 2 && Has_Lowered_Control_Flow(body)) {
    Emit_Lowered_Control_Flow(body, formals, result, zero, return_address, false);
  } else if (formal_count > 2 || formals.has_aggregate) {
    Emit_Stack_Argument_Return(body, mtype, formals, result, zero, return_address);
  } else if (formal_count != 0 && TY_kind(formals.bindings[0].type) == KIND_POINTER) {
    if (mtype != MTYPE_U8 || body == NULL ||
        (formal_count == 2 && WN_operator(body) != OPR_ISTORE)) {
      Reject_Leaf("RV64 CG requires a typed access leaf with a U8 result");
    }
    Emit_Memory_Leaf(body, formals, result, zero, return_address);
  } else if (body != NULL && (WN_operator(body) == OPR_TRUEBR || WN_operator(body) == OPR_FALSEBR)) {
    if (mtype != MTYPE_U8) {
      Reject_Leaf("RV64 CG conditional returns require a U8 result");
    }
    Emit_Conditional_Return(body, formals, result, zero, return_address);
  } else if (mtype == MTYPE_U8 && body != NULL && WN_operator(body) == OPR_STID &&
             ST_class(WN_st(body)) == CLASS_VAR) {
    if (TY_kind(ST_type(WN_st(body))) == KIND_ARRAY) {
      Emit_Stack_Leaf(body, formals, result, zero, return_address);
    } else {
      Emit_Counted_Loop(body, formals, result, zero, return_address);
    }
  } else {
    const WN *value = Terminal_Return_Value(body, mtype);
    if (formal_count == 0 && mtype == MTYPE_U8 && WN_operator(value) == OPR_ILOAD) {
      Emit_PC_Relative_Return(value, name, result, zero, return_address);
    } else {
      Emit_Scalar_Return(value, formals, result, zero, return_address);
    }
  }
  // Frame temporaries can grow the string table after the entry label.
  const char *end_name = ST_name(WN_st_idx(pu));
  fprintf(assembly_stream, ".size %s,.-%s\n", end_name, end_name);
  return pu;
}

// Register the callbacks that the normal backend invokes around each PU.
struct RV64_CG_PHASE {
  RV64_CG_PHASE()
  {
    CG_Process_Command_Line_p = CG_Process_Command_Line;
    CG_Init_p = Begin_Assembly;
    CG_Fini_p = Finish_Assembly;
    CG_PU_Initialize_p = Begin_PU;
    CG_PU_Finalize_p = Finish_PU;
    CG_Generate_Code_p = Generate_Procedure;
    EH_Generate_Range_List_p = Check_EH;
  }
};

static RV64_CG_PHASE rv64_cg_phase;

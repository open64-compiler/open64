// Build host-side mapped-WHIRL input fixtures for native RV64 acceptance.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include <errno.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <string>

#include "defs.h"
#include "mempool.h"
#include "config.h"
#include "err_host.tab"
#include "dwarf_DST_producer.h"
#include "dwarf_DST_mem.h"
#include "elf_stuff.h"
#include "srcpos.h"
#include "stab.h"
#include "wn.h"
#include "pu_info.h"
#include "ir_bwrite.h"
#include "irbdata.h"

// libcomutil's error implementation references this standalone-tool flag.
BOOL Run_vsaopt = FALSE;
INT8 Debug_Level = 0;

// The caller owns the pending output file and removes it after a tool failure.
void Signal_Cleanup(INT)
{
}

// Report host-specific diagnostic parameters without dereferencing them.
const char *Host_Format_Parm(INT, MEM_PTR)
{
  return "<host parameter>";
}

// Create a fixed prototype with a common repeating type and optional
// distinct types for the first and last formals.
static TY_IDX Scalar_Function_Type(TY_IDX result, TY_IDX first_param, TY_IDX second_param,
                                    INT count, TY_IDX last_param = 0)
{
  TY_IDX type;
  TY &function_type = New_TY(type);
  TY_Init(function_type, 0, KIND_FUNCTION, MTYPE_UNKNOWN, 0);
  Set_TY_align(type, 1);
  Set_TY_has_prototype(function_type);
  TYLIST_IDX first;
  Set_TYLIST_type(New_TYLIST(first), result);
  Set_TY_tylist(function_type, first);
  TYLIST_IDX next;
  for (INT index = 0; index < count; ++index) {
    TY_IDX type = index == 0 ? first_param : second_param;
    if (index == count - 1 && last_param != 0) {
      type = last_param;
    }
    Set_TYLIST_type(New_TYLIST(next), type);
  }
  Set_TYLIST_type(New_TYLIST(next), 0);
  return type;
}

// Bind a formal in the entry's ordered children and return the symbol.
static ST *Bind_Formal(WN *entry, INT index, const char *name, TY_IDX type)
{
  ST *formal = New_ST(CURRENT_SYMTAB);
  ST_Init(formal, Save_Str(name), CLASS_VAR, SCLASS_FORMAL, EXPORT_LOCAL, type);
  WN_kid(entry, index) = WN_CreateIdname(0, formal);
  return formal;
}

// Bind a scalar formal and create a separate WHIRL read of its symbol.
static WN *Read_Formal(WN *entry, INT index, const char *name, TYPE_ID mtype, TY_IDX type)
{
  return WN_Ldid(mtype, 0, Bind_Formal(entry, index, name, type), type);
}

// Attach a source position to a statement owned by this fixture's WHIRL.
static void Set_Fixture_Line(WN *stmt, INT line)
{
  USRCPOS position;
  USRCPOS_clear(position);
  USRCPOS_filenum(position) = 1;
  USRCPOS_linenum(position) = line;
  USRCPOS_stmt_begin(position) = 1;
  WN_Set_Linenum(stmt, USRCPOS_srcpos(position));
}

// Append a scalar return value and record its source line.
static void Append_Return(WN *block, WN *value, INT line)
{
  WN *ret = WN_CreateReturn_Val(OPR_RETURN_VAL, WN_rtype(value), MTYPE_V, value);
  Set_Fixture_Line(ret, line);
  WN_INSERT_BlockLast(block, ret);
}

// Fixture models share the same PU writer and source-position machinery.
struct RV64_Fixture {
  const char *option;
  const char *name;
  TYPE_ID parameter;
  TYPE_ID result;
  INT formals;
  OPERATOR operation;
};

static const RV64_Fixture fixtures[] = {
  {"", "rv64_leaf", MTYPE_U8, MTYPE_U8, 0, OPR_INTCONST},
  {"--add64", "add64", MTYPE_U8, MTYPE_U8, 2, OPR_ADD},
  {"--scheduled-integer", "scheduled_integer", MTYPE_U8, MTYPE_U8, 2, OPR_BXOR},
  {"--u32-to-u64", "u32_to_u64", MTYPE_U4, MTYPE_U8, 1, OPR_CVT},
  {"--signed-branch", "signed_branch", MTYPE_I8, MTYPE_U8, 2, OPR_IF},
  {"--unsigned-branch", "unsigned_branch", MTYPE_U8, MTYPE_U8, 2, OPR_IF},
  {"--branch-reach", "branch_reach", MTYPE_U8, MTYPE_U8, 2, OPR_IF},
  {"--counted-loop", "counted_loop", MTYPE_U8, MTYPE_U8, 1, OPR_WHILE_DO},
  {"--mul64", "mul64", MTYPE_U8, MTYPE_U8, 2, OPR_MPY},
  {"--div64", "div64", MTYPE_I8, MTYPE_I8, 2, OPR_DIV},
  {"--udiv64", "udiv64", MTYPE_U8, MTYPE_U8, 2, OPR_DIV},
  {"--rem64", "rem64", MTYPE_I8, MTYPE_I8, 2, OPR_REM},
  {"--urem64", "urem64", MTYPE_U8, MTYPE_U8, 2, OPR_REM},
  {"--offset-load", "offset_load", MTYPE_U8, MTYPE_U8, 1, OPR_ILOAD},
  {"--offset-store", "offset_store", MTYPE_U8, MTYPE_U8, 2, OPR_ISTORE},
  {"--large-constant", "large_constant", MTYPE_U8, MTYPE_U8, 0, OPR_INTCONST},
  {"--stack-spill", "stack_spill", MTYPE_U8, MTYPE_U8, 2, OPR_BLOCK},
  {"--scalar-caller", "scalar_caller", MTYPE_U8, MTYPE_U8, 2, OPR_CALL},
  {"--scalar-callee", "scalar_callee", MTYPE_U8, MTYPE_U8, 2, OPR_DIV},
  {"--lp64-stack-caller", "lp64_stack_caller", MTYPE_U8, MTYPE_U8, 2, OPR_CALL},
  {"--lp64-stack-callee", "lp64_stack_callee", MTYPE_U8, MTYPE_U8, 10, OPR_DIV},
  {"--lp64-vararg-caller", "lp64_vararg_caller", MTYPE_U8, MTYPE_U8, 2, OPR_CALL},
  {"--lp64-vararg-callee", "lp64_vararg_callee", MTYPE_U8, MTYPE_U8, 7, OPR_DIV},
  {"--lp64-pair-caller", "lp64_pair_caller", MTYPE_U8, MTYPE_U8, 1, OPR_CALL},
  {"--lp64-pair-callee", "lp64_pair_callee", MTYPE_U8, MTYPE_U8, 8, OPR_DIV},
  {"--lp64-hidden-caller", "lp64_hidden_caller", MTYPE_U8, MTYPE_M, 1, OPR_CALL},
  {"--lp64-hidden-callee", "lp64_hidden_callee", MTYPE_U8, MTYPE_M, 1, OPR_MLOAD},
  {"--lp64-return-pair-caller", "lp64_return_pair_caller", MTYPE_U8, MTYPE_M, 1, OPR_CALL},
  {"--lp64-return-pair-callee", "lp64_return_pair_callee", MTYPE_U8, MTYPE_M, 1, OPR_MLOAD},
  {"--indirect-caller", "indirect_caller", MTYPE_U8, MTYPE_U8, 2, OPR_ICALL},
  {"--indirect-three", "indirect_three", MTYPE_U8, MTYPE_U8, 1, OPR_ADD},
  {"--indirect-seven", "indirect_seven", MTYPE_U8, MTYPE_U8, 1, OPR_ADD},
  {"--pcrel-before", "pcrel_before", MTYPE_U8, MTYPE_U8, 0, OPR_LDID},
  {"--pcrel-after", "pcrel_after", MTYPE_U8, MTYPE_U8, 0, OPR_LDID},
  {"--reject-fp-return", "reject_fp_return", MTYPE_F8, MTYPE_F8, 2, OPR_ADD},
  {"--lp64d-add64", "lp64d_add64", MTYPE_F8, MTYPE_F8, 2, OPR_ADD},
  {"--lp64d-div32", "lp64d_div32", MTYPE_F4, MTYPE_F4, 2, OPR_DIV},
  {"--lp64d-forward", "lp64d_forward", MTYPE_F8, MTYPE_F8, 3, OPR_CALL},
  {"--lp64d-got", "lp64d_got", MTYPE_U8, MTYPE_U8, 0, OPR_LDID},
  {"--lp64d-tls", "lp64d_tls", MTYPE_U8, MTYPE_U8, 0, OPR_LDID},
  {"--lp64d-atomic-add", "lp64d_atomic_add", MTYPE_U8, MTYPE_U8, 2, OPR_INTRINSIC_CALL},
  {"--lp64d-atomic-xor", "lp64d_atomic_xor", MTYPE_U8, MTYPE_U8, 2, OPR_INTRINSIC_CALL},
  {"--lp64d-sync-fence", "lp64d_sync_fence", MTYPE_U8, MTYPE_U8, 0, OPR_INTRINSIC_CALL},
  {"--reject-fp-expression", "reject_fp_expression", MTYPE_U8, MTYPE_U8, 2, OPR_CVT},
  {"--atomic-fetch-add", "atomic_fetch_add64", MTYPE_U8, MTYPE_U8, 2, OPR_INTRINSIC_CALL},
  {"--reject-atomic-rmw", "reject_atomic_rmw", MTYPE_U8, MTYPE_U8, 1, OPR_INTRINSIC_CALL},
  {"--reject-atomic-fence", "reject_atomic_fence", MTYPE_U8, MTYPE_U8, 0, OPR_INTRINSIC_CALL},
  {"--reject-variadic", "reject_variadic", MTYPE_I8, MTYPE_U8, 2, OPR_ADD},
  {"--reject-variadic-call", "reject_variadic_call", MTYPE_U8, MTYPE_U8, 2, OPR_CALL},
  {"--reject-aggregate", "reject_aggregate", MTYPE_U8, MTYPE_U8, 1, OPR_INTCONST},
  {"--reject-inline-asm", "reject_inline_asm", MTYPE_U8, MTYPE_U8, 0, OPR_ASM_STMT}
};

// Resolve an explicit fixture option, with an empty option for the original leaf.
static const RV64_Fixture *Find_Fixture(const char *option)
{
  for (unsigned index = 0; index < sizeof(fixtures) / sizeof(fixtures[0]); ++index) {
    if (strcmp(fixtures[index].option, option) == 0) {
      return &fixtures[index];
    }
  }
  return NULL;
}

// Append a source-positioned U8 store without sharing expression nodes.
static void Store_U8(WN *block, ST *symbol, WN *value, INT line)
{
  WN *store = WN_Stid(MTYPE_U8, 0, symbol, ST_type(symbol), value);
  Set_Fixture_Line(store, line);
  WN_INSERT_BlockLast(block, store);
}

// Build a pre-tested countdown and return the accumulated value.
static void Build_Counted_Loop(WN *body, WN *entry, TY_IDX scalar)
{
  WN *counter_read = Read_Formal(entry, 0, "n", MTYPE_U8, scalar);
  ST *counter = WN_st(counter_read);
  ST *sum = New_ST(CURRENT_SYMTAB);
  ST_Init(sum, Save_Str("sum"), CLASS_VAR, SCLASS_AUTO, EXPORT_LOCAL, scalar);
  Store_U8(body, sum, WN_Intconst(MTYPE_U8, 0), 3);

  WN *step = WN_CreateBlock();
  Store_U8(step, sum, WN_Add(MTYPE_U8, WN_Ldid(MTYPE_U8, 0, sum, scalar),
                                        WN_Ldid(MTYPE_U8, 0, counter, scalar)), 5);
  Store_U8(step, counter, WN_Sub(MTYPE_U8, WN_Ldid(MTYPE_U8, 0, counter, scalar),
                                            WN_Intconst(MTYPE_U8, 1)), 6);
  WN *loop = WN_CreateWhileDo(WN_NE(MTYPE_U8, counter_read, WN_Intconst(MTYPE_U8, 0)), step);
  Set_Fixture_Line(loop, 4);
  WN_INSERT_BlockLast(body, loop);
  Append_Return(body, WN_Ldid(MTYPE_U8, 0, sum, scalar), 8);
}

// Translate a byte width to the corresponding unsigned scalar memory type.
static TYPE_ID Access_Type(const char *width)
{
  if (strcmp(width, "1") == 0) return MTYPE_U1;
  if (strcmp(width, "2") == 0) return MTYPE_U2;
  if (strcmp(width, "4") == 0) return MTYPE_U4;
  if (strcmp(width, "8") == 0) return MTYPE_U8;
  return MTYPE_UNKNOWN;
}

// Emit one typed indirect access at a signed byte offset. Stores return
// their original U8 argument so the fixture needs no second memory access.
static void Build_Memory_Access(WN *body, WN *entry, OPERATOR operation,
                                TYPE_ID access, TY_IDX address_type, WN_OFFSET offset)
{
  WN *base = Read_Formal(entry, 0, "base", Pointer_type, address_type);
  if (operation == OPR_ILOAD) {
    WN *load = WN_CreateIload(OPR_ILOAD, MTYPE_U8, access, offset,
                              TY_pointed(address_type), address_type, base);
    Append_Return(body, load, 3);
  } else {
    const TY_IDX value_type = MTYPE_To_TY(MTYPE_U8);
    WN *value = Read_Formal(entry, 1, "value", MTYPE_U8, value_type);
    WN *store = WN_CreateIstore(OPR_ISTORE, MTYPE_V, access, offset, address_type, value, base);
    Set_Fixture_Line(store, 3);
    WN_INSERT_BlockLast(body, store);
    Append_Return(body, WN_Ldid(MTYPE_U8, 0, WN_st(value), value_type), 4);
  }
}

// Build a large local object and a balanced expression with two live subtrees.
// WHIRL contains no spill operations. Register pressure in CG creates them.
static void Build_Stack_Spill(WN *body, WN *entry, TY_IDX scalar)
{
  const INT count = 512;
  const WN_OFFSET offset = (count - 1) * MTYPE_byte_size(MTYPE_U8);
  const TY_IDX array = Make_Array_Type(MTYPE_U8, 1, count);
  ST *slots = New_ST(CURRENT_SYMTAB);
  ST_Init(slots, Save_Str("slots"), CLASS_VAR, SCLASS_AUTO, EXPORT_LOCAL, array);

  WN *first = Read_Formal(entry, 0, "a", MTYPE_U8, scalar);
  WN *second = Read_Formal(entry, 1, "b", MTYPE_U8, scalar);
  ST *a = WN_st(first);
  ST *b = WN_st(second);
  WN *store = WN_Stid(MTYPE_U8, offset, slots, scalar, WN_Ldid(MTYPE_U8, 0, a, scalar));
  Set_Fixture_Line(store, 4);
  WN_INSERT_BlockLast(body, store);
  WN *left = WN_Add(MTYPE_U8, first, second);
  WN *right = WN_Binary(OPR_BXOR, MTYPE_U8, WN_Ldid(MTYPE_U8, offset, slots, scalar),
                                           WN_Ldid(MTYPE_U8, 0, b, scalar));
  Append_Return(body, WN_Mpy(MTYPE_U8, left, right), 5);
}

// Build a direct call to a separately defined scalar function. The swapped
// arguments and post-call use of both inputs force the caller to preserve live state.
static void Build_Scalar_Caller(WN *body, WN *entry, TY_IDX scalar, TY_IDX prototype)
{
  PU_IDX callee_pu;
  PU &external = New_PU(callee_pu);
  PU_Init(external, prototype, GLOBAL_SYMTAB + 1);
  Set_PU_c_lang(external);
  ST *callee = New_ST(GLOBAL_SYMTAB);
  ST_Init(callee, Save_Str("scalar_callee"), CLASS_FUNC, SCLASS_EXTERN,
          EXPORT_PREEMPTIBLE, prototype);
  Set_ST_pu(callee, callee_pu);

  WN *first = Read_Formal(entry, 0, "a", MTYPE_U8, scalar);
  WN *second = Read_Formal(entry, 1, "b", MTYPE_U8, scalar);
  ST *a = WN_st(first);
  ST *b = WN_st(second);
  WN *call = WN_Call(MTYPE_U8, MTYPE_V, 2, callee);
  WN_kid(call, 0) = WN_CreateParm(MTYPE_U8, second, scalar, WN_PARM_BY_VALUE);
  WN_kid(call, 1) = WN_CreateParm(MTYPE_U8, first, scalar, WN_PARM_BY_VALUE);
  Set_Fixture_Line(call, 4);
  WN_INSERT_BlockLast(body, call);

  ST *result = New_ST(CURRENT_SYMTAB);
  ST_Init(result, Save_Str("result"), CLASS_VAR, SCLASS_AUTO, EXPORT_LOCAL, scalar);
  Store_U8(body, result, WN_Ldid(MTYPE_U8, -1, Return_Val_Preg, scalar), 4);
  WN *sum = WN_Add(MTYPE_U8, WN_Ldid(MTYPE_U8, 0, result, scalar),
                             WN_Ldid(MTYPE_U8, 0, a, scalar));
  Append_Return(body, WN_Add(MTYPE_U8, sum, WN_Ldid(MTYPE_U8, 0, b, scalar)), 5);
}

// Call a separately compiled function with two values that use stack slots
// for a fixed prototype or straddle a7 and the stack for a variadic prototype.
static void Build_Stack_Argument_Caller(WN *body, WN *entry, TY_IDX scalar, bool variadic)
{
  const INT prefix = variadic ? 7 : 8;
  const INT count = prefix + 2;
  const TY_IDX prototype = Scalar_Function_Type(scalar, scalar, scalar, variadic ? prefix : count);
  if (variadic) {
    Set_TY_is_varargs(prototype);
  }
  PU_IDX callee_pu;
  PU &external = New_PU(callee_pu);
  PU_Init(external, prototype, GLOBAL_SYMTAB + 1);
  Set_PU_c_lang(external);
  ST *callee = New_ST(GLOBAL_SYMTAB);
  ST_Init(callee, Save_Str(variadic ? "lp64_vararg_callee" : "lp64_stack_callee"), CLASS_FUNC, SCLASS_EXTERN,
          EXPORT_PREEMPTIBLE, prototype);
  Set_ST_pu(callee, callee_pu);

  WN *a = Read_Formal(entry, 0, "a", MTYPE_U8, scalar);
  WN *b = Read_Formal(entry, 1, "b", MTYPE_U8, scalar);
  WN *call = WN_Call(MTYPE_U8, MTYPE_V, count, callee);
  for (INT index = 0; index < count - 2; ++index) {
    WN_kid(call, index) = WN_CreateParm(MTYPE_U8, WN_Intconst(MTYPE_U8, index + 1),
                                       scalar, WN_PARM_BY_VALUE);
  }
  WN_kid(call, count - 2) = WN_CreateParm(MTYPE_U8, b, scalar, WN_PARM_BY_VALUE);
  WN_kid(call, count - 1) = WN_CreateParm(MTYPE_U8, a, scalar, WN_PARM_BY_VALUE);
  Set_Fixture_Line(call, 5);
  WN_INSERT_BlockLast(body, call);
  ST *result = New_ST(CURRENT_SYMTAB);
  ST_Init(result, Save_Str("result"), CLASS_VAR, SCLASS_AUTO, EXPORT_LOCAL, scalar);
  Store_U8(body, result, WN_Ldid(MTYPE_U8, -1, Return_Val_Preg, scalar), 5);
  Append_Return(body, WN_Ldid(MTYPE_U8, 0, result, scalar), 6);
}

// Divide the two incoming stack arguments. Their order matters, and both
// must keep their full XLEN even when bit 63 is set.
static void Build_Stack_Argument_Callee(WN *body, WN *entry, TY_IDX scalar)
{
  const char *names[] = {"a0", "a1", "a2", "a3", "a4", "a5", "a6", "a7"};
  for (unsigned index = 0; index < sizeof(names) / sizeof(names[0]); ++index) {
    Bind_Formal(entry, index, names[index], scalar);
  }
  WN *a8 = Read_Formal(entry, 8, "a8", MTYPE_U8, scalar);
  WN *a9 = Read_Formal(entry, 9, "a9", MTYPE_U8, scalar);
  Append_Return(body, WN_Binary(OPR_DIV, MTYPE_U8, a8, a9), 5);
}

// Exercise the same last-named-formal address that WGEN uses for va_start.
// The first va_arg comes from a7 and the next comes from the incoming stack.
static void Build_Variadic_Callee(WN *body, WN *entry, TY_IDX scalar)
{
  const char *names[] = {"a0", "a1", "a2", "a3", "a4", "a5", "a6"};
  ST *last = NULL;
  for (unsigned index = 0; index < sizeof(names) / sizeof(names[0]); ++index) {
    last = Bind_Formal(entry, index, names[index], scalar);
  }
  Set_ST_addr_saved(last);
  const TY_IDX pointer = Make_Pointer_Type(scalar);
  WN *first = WN_CreateIload(OPR_ILOAD, MTYPE_U8, MTYPE_U8, 0, scalar, pointer,
                            WN_Lda(Pointer_type, 8, last, pointer));
  WN *second = WN_CreateIload(OPR_ILOAD, MTYPE_U8, MTYPE_U8, 8, scalar, pointer,
                             WN_Lda(Pointer_type, 8, last, pointer));
  Append_Return(body, WN_Binary(OPR_DIV, MTYPE_U8, first, second), 10);
}

// Append a typed indirect call. The first formal holds the target, and
// the second formal supplies the argument and is reused after return.
static void Build_Indirect_Caller(WN *body, WN *entry, TY_IDX scalar, TY_IDX pointer)
{
  WN *target = Read_Formal(entry, 0, "target", Pointer_type, pointer);
  WN *argument = Read_Formal(entry, 1, "value", MTYPE_U8, scalar);
  ST *value = WN_st(argument);
  WN *call = WN_Icall(MTYPE_U8, MTYPE_V, 2, TY_pointed(pointer));
  WN_kid0(call) = WN_CreateParm(MTYPE_U8, argument, scalar, WN_PARM_BY_VALUE);
  WN_kid1(call) = target;
  Set_Fixture_Line(call, 5);
  WN_INSERT_BlockLast(body, call);

  ST *result = New_ST(CURRENT_SYMTAB);
  ST_Init(result, Save_Str("result"), CLASS_VAR, SCLASS_AUTO, EXPORT_LOCAL, scalar);
  Store_U8(body, result, WN_Ldid(MTYPE_U8, -1, Return_Val_Preg, scalar), 5);
  Append_Return(body, WN_Add(MTYPE_U8, WN_Ldid(MTYPE_U8, 0, result, scalar),
                             WN_Ldid(MTYPE_U8, 0, value, scalar)), 6);
}

// Build the fixture's unsigned branch with explicitly unrolled additions.
// Each update reads and writes the first formal. Both paths return a U8 value.
static void Build_Branch_Reach(WN *body, WN *entry, TY_IDX scalar, INT large, INT small)
{
  WN *lhs = Read_Formal(entry, 0, "a", MTYPE_U8, scalar);
  WN *rhs = Read_Formal(entry, 1, "b", MTYPE_U8, scalar);
  ST *value = WN_st(lhs);
  WN *updates = WN_CreateBlock();
  for (INT index = 0; index < large + small; ++index) {
    const bool wide = index < large;
    const INT64 increment = wide ? 0x123456789abcdefLL : 1;
    WN *add = WN_Add(MTYPE_U8, WN_Ldid(MTYPE_U8, 0, value, scalar),
                     WN_Intconst(MTYPE_U8, increment));
    Store_U8(updates, value, add, wide ? 13 : 15);
  }
  Append_Return(updates, WN_Ldid(MTYPE_U8, 0, value, scalar), 16);
  WN *branch = WN_CreateIf(WN_LT(MTYPE_U8, lhs, rhs), updates, WN_CreateBlock());
  Set_Fixture_Line(branch, 11);
  WN_INSERT_BlockLast(body, branch);
  Append_Return(body, WN_Intconst(MTYPE_U8, 29), 18);
}

// Parse a bounded decimal repetition count before constructing the fixture.
static bool Parse_Branch_Repeat(const char *text, INT &count)
{
  char *end;
  errno = 0;
  const long value = strtol(text, &end, 10);
  if (*text < '0' || *text > '9' || *end != '\0' || errno == ERANGE || value > 30000) {
    return false;
  }
  count = static_cast<INT>(value);
  return true;
}

// Create a naturally aligned aggregate of consecutive XLEN fields.
static TY_IDX Make_Fixture_Payload(TY_IDX scalar, INT words)
{
  const char *names[] = {"x", "y", "z", "w"};
  FLD_HANDLE first;
  for (INT word = 0; word < words; ++word) {
    FLD_HANDLE field = New_FLD();
    FLD_Init(field, Save_Str(names[word]), scalar, word * TY_size(scalar));
    if (word == 0) {
      first = field;
    }
    if (word == words - 1) {
      Set_FLD_last_field(field);
    }
  }
  TY_IDX type;
  TY &payload = New_TY(type);
  TY_Init(payload, words * TY_size(scalar), KIND_STRUCT, MTYPE_M, Save_Str("Payload"));
  Set_TY_align(type, TY_align(scalar));
  Set_TY_fld(payload, first);
  return type;
}

// Pass a two-word value across the last argument register and the stack.
static void Build_Pair_Caller(WN *body, WN *entry, TY_IDX scalar, TY_IDX pointer)
{
  const TY_IDX payload = TY_pointed(pointer);
  const TY_IDX prototype = Scalar_Function_Type(scalar, scalar, scalar, 8, payload);
  PU_IDX callee_pu;
  PU &external = New_PU(callee_pu);
  PU_Init(external, prototype, GLOBAL_SYMTAB + 1);
  Set_PU_c_lang(external);
  ST *callee = New_ST(GLOBAL_SYMTAB);
  ST_Init(callee, Save_Str("lp64_pair_callee"), CLASS_FUNC, SCLASS_EXTERN,
          EXPORT_PREEMPTIBLE, prototype);
  Set_ST_pu(callee, callee_pu);
  WN *call = WN_Call(MTYPE_U8, MTYPE_V, 8, callee);
  for (INT index = 0; index < 7; ++index) {
    WN_kid(call, index) = WN_CreateParm(MTYPE_U8, WN_Intconst(MTYPE_U8, index + 1),
                                       scalar, WN_PARM_BY_VALUE);
  }
  WN *source = Read_Formal(entry, 0, "p", Pointer_type, pointer);
  WN *pair = WN_CreateMload(0, pointer, source, WN_Intconst(MTYPE_U8, TY_size(payload)));
  WN_kid(call, 7) = WN_CreateParm(MTYPE_M, pair, payload, WN_PARM_BY_VALUE);
  Set_Fixture_Line(call, 7);
  WN_INSERT_BlockLast(body, call);
  ST *result = New_ST(CURRENT_SYMTAB);
  ST_Init(result, Save_Str("result"), CLASS_VAR, SCLASS_AUTO, EXPORT_LOCAL, scalar);
  Store_U8(body, result, WN_Ldid(MTYPE_U8, -1, Return_Val_Preg, scalar), 7);
  Append_Return(body, WN_Ldid(MTYPE_U8, 0, result, scalar), 8);
}

// Read both fields of the by-value argument after seven scalar formals.
static void Build_Pair_Callee(WN *body, WN *entry, TY_IDX scalar, TY_IDX payload)
{
  const char *names[] = {"a0", "a1", "a2", "a3", "a4", "a5", "a6"};
  for (unsigned index = 0; index < sizeof(names) / sizeof(names[0]); ++index) {
    Bind_Formal(entry, index, names[index], scalar);
  }
  ST *pair = Bind_Formal(entry, 7, "pair", payload);
  WN *first = WN_CreateLdid(OPR_LDID, MTYPE_U8, MTYPE_U8, 0, pair, payload, 1);
  WN *second = WN_CreateLdid(OPR_LDID, MTYPE_U8, MTYPE_U8, 8, pair, payload, 2);
  Append_Return(body, WN_Binary(OPR_DIV, MTYPE_U8, first, second), 7);
}

// Return an aggregate copy or forward an external result of the same type.
// Shared lowering selects result registers or a hidden result address.
static void Build_Aggregate_Return(WN *body, WN *entry, TY_IDX type, TY_IDX pointer, bool caller)
{
  const TY_IDX payload = TY_pointed(pointer);
  WN *source = Read_Formal(entry, 0, "p", Pointer_type, pointer);
  WN *value;
  if (caller) {
    PU_IDX callee_pu;
    PU &external = New_PU(callee_pu);
    PU_Init(external, type, GLOBAL_SYMTAB + 1);
    Set_PU_c_lang(external);
    ST *callee = New_ST(GLOBAL_SYMTAB);
    const char *name = TY_size(payload) == 24 ? "lp64_hidden_callee" : "lp64_return_pair_callee";
    ST_Init(callee, Save_Str(name), CLASS_FUNC, SCLASS_EXTERN,
            EXPORT_PREEMPTIBLE, type);
    Set_ST_pu(callee, callee_pu);
    WN *call = WN_Call(MTYPE_M, MTYPE_V, 1, callee);
    WN_kid0(call) = WN_CreateParm(Pointer_type, source, pointer, WN_PARM_BY_VALUE);
    Set_Fixture_Line(call, 6);
    WN_INSERT_BlockLast(body, call);
    value = WN_Ldid(MTYPE_M, -1, Return_Val_Preg, payload);
    if (TY_size(payload) <= 16) {
      ST *result = New_ST(CURRENT_SYMTAB);
      ST_Init(result, Save_Str("result"), CLASS_VAR, SCLASS_AUTO, EXPORT_LOCAL, payload);
      WN *save = WN_Stid(MTYPE_M, 0, result, payload, value);
      Set_Fixture_Line(save, 6);
      WN_INSERT_BlockLast(body, save);
      value = WN_Ldid(MTYPE_M, 0, result, payload);
    }
  } else {
    value = WN_CreateIload(OPR_ILOAD, MTYPE_M, MTYPE_M, 0, payload, pointer, source);
  }
  Append_Return(body, value, 6);
}

// Build a fixed-signature caller with a variadic callee so call-side
// admission can be tested independently from the definition-side check.
static void Build_Variadic_Call(WN *body, WN *entry, TY_IDX scalar)
{
  const TY_IDX i8 = MTYPE_To_TY(MTYPE_I8);
  const TY_IDX type = Scalar_Function_Type(scalar, i8, i8, 2);
  Set_TY_is_varargs(type);
  PU_IDX callee_pu;
  PU &external = New_PU(callee_pu);
  PU_Init(external, type, GLOBAL_SYMTAB + 1);
  Set_PU_c_lang(external);
  ST *callee = New_ST(GLOBAL_SYMTAB);
  ST_Init(callee, Save_Str("variadic_external"), CLASS_FUNC, SCLASS_EXTERN, EXPORT_PREEMPTIBLE, type);
  Set_ST_pu(callee, callee_pu);
  WN *call = WN_Call(MTYPE_U8, MTYPE_V, 2, callee);
  WN_kid0(call) = WN_CreateParm(MTYPE_I8, WN_Cvt(MTYPE_U8, MTYPE_I8,
                                Read_Formal(entry, 0, "a", MTYPE_U8, scalar)),
                               i8, WN_PARM_BY_VALUE);
  WN_kid1(call) = WN_CreateParm(MTYPE_I8, WN_Cvt(MTYPE_U8, MTYPE_I8,
                                Read_Formal(entry, 1, "b", MTYPE_U8, scalar)),
                               i8, WN_PARM_BY_VALUE);
  Set_Fixture_Line(call, 32);
  WN_INSERT_BlockLast(body, call);
  Append_Return(body, WN_Intconst(MTYPE_U8, 42), 33);
}

// Return the old value from the selected full-barrier doubleword update.
static void Build_Atomic_Update(WN *body, WN *entry, TY_IDX pointer, TY_IDX scalar,
                                INTRINSIC intrinsic)
{
  WN *args[] = {
    WN_CreateParm(Pointer_type, Read_Formal(entry, 0, "p", Pointer_type, pointer),
                  pointer, WN_PARM_BY_VALUE),
    WN_CreateParm(MTYPE_U8, Read_Formal(entry, 1, "delta", MTYPE_U8, scalar),
                  scalar, WN_PARM_BY_VALUE)
  };
  WN *call = WN_Create_Intrinsic(OPR_INTRINSIC_CALL, MTYPE_U8, MTYPE_V,
                                intrinsic, 2, args);
  Set_Fixture_Line(call, 3);
  WN_INSERT_BlockLast(body, call);
  Append_Return(body, WN_Ldid(MTYPE_U8, -1, Return_Val_Preg, scalar), 3);
}

// Forward three named LP64D arguments in their original order and return
// the result of a separately compiled hard-float function.
static void Build_LP64D_Forward(WN *body, WN *entry, TY_IDX prototype, TY_IDX real, TY_IDX word)
{
  PU_IDX callee_pu;
  PU &external = New_PU(callee_pu);
  PU_Init(external, prototype, GLOBAL_SYMTAB + 1);
  Set_PU_c_lang(external);
  ST *callee = New_ST(GLOBAL_SYMTAB);
  ST_Init(callee, Save_Str("lp64d_external"), CLASS_FUNC, SCLASS_EXTERN,
          EXPORT_PREEMPTIBLE, prototype);
  Set_ST_pu(callee, callee_pu);
  WN *call = WN_Call(MTYPE_F8, MTYPE_V, 3, callee);
  WN_kid(call, 0) = WN_CreateParm(MTYPE_U8, Read_Formal(entry, 0, "tag", MTYPE_U8, word),
                                  word, WN_PARM_BY_VALUE);
  WN_kid(call, 1) = WN_CreateParm(MTYPE_F8, Read_Formal(entry, 1, "value", MTYPE_F8, real),
                                  real, WN_PARM_BY_VALUE);
  WN_kid(call, 2) = WN_CreateParm(MTYPE_U8, Read_Formal(entry, 2, "scale", MTYPE_U8, word),
                                  word, WN_PARM_BY_VALUE);
  Set_Fixture_Line(call, 5);
  WN_INSERT_BlockLast(body, call);
  Append_Return(body, WN_Ldid(MTYPE_F8, -1, Return_Val_Preg, real), 5);
}

// Append either a legacy sync read-modify-write or a C/C++ atomic fence,
// using the intrinsic IDs supplied by the corresponding source builtins.
static void Build_Atomic_Fixture(WN *body, WN *entry, TY_IDX first_param, bool rmw)
{
  WN *stmt;
  const INT line = rmw ? 13 : 19;
  if (rmw) {
    WN *kids[] = {
      WN_CreateParm(Pointer_type, Read_Formal(entry, 0, "p", Pointer_type, first_param),
                    first_param, WN_PARM_BY_VALUE),
      WN_CreateParm(MTYPE_U8, WN_Intconst(MTYPE_U8, 1), MTYPE_To_TY(MTYPE_U8), WN_PARM_BY_VALUE)
    };
    stmt = WN_Create_Intrinsic(OPR_INTRINSIC_CALL, MTYPE_U8, MTYPE_V,
                              INTRN_FETCH_AND_ADD_I8, 2, kids);
  } else {
    WN *kids[] = {
      WN_CreateParm(MTYPE_I4, WN_Intconst(MTYPE_I4, 5), MTYPE_To_TY(MTYPE_I4), WN_PARM_BY_VALUE)
    };
    stmt = WN_Create_Intrinsic(OPR_INTRINSIC_CALL, MTYPE_V, MTYPE_V, INTRN_ATOM_THREAD_FENCE, 1, kids);
  }
  Set_Fixture_Line(stmt, line);
  WN_INSERT_BlockLast(body, stmt);
  Append_Return(body, WN_Intconst(MTYPE_U8, 42), line + 1);
}

// Write a scalar or admission fixture with its ABI and source locations.
// The caller owns the output staging pathname and publishes it on success.
int main(int argc, char *argv[])
{
  const char *mode = argc > 1 && argv[1][0] == '-' ? argv[1] : "";
  const RV64_Fixture *fixture = Find_Fixture(mode);
  if (fixture == NULL) {
    fprintf(stderr, "unknown RV64 fixture option: %s\n", mode);
    return 1;
  }
  const OPERATOR operation = fixture->operation;
  const bool hard_float = strncmp(mode, "--lp64d-", sizeof("--lp64d-") - 1) == 0;
  const bool hard_forward = strcmp(mode, "--lp64d-forward") == 0;
  const bool memory = operation == OPR_ILOAD || operation == OPR_ISTORE;
  const bool atomic_add = strcmp(mode, "--atomic-fetch-add") == 0 ||
                          strcmp(mode, "--lp64d-atomic-add") == 0;
  const bool atomic_xor = strcmp(mode, "--lp64d-atomic-xor") == 0;
  const bool sync_fence = strcmp(mode, "--lp64d-sync-fence") == 0;
  const bool explicit_constant = strcmp(mode, "--large-constant") == 0;
  const bool branch_reach = strcmp(mode, "--branch-reach") == 0;
  const bool aggregate = strcmp(mode, "--reject-aggregate") == 0;
  const bool pair_caller = strcmp(mode, "--lp64-pair-caller") == 0;
  const bool pair_callee = strcmp(mode, "--lp64-pair-callee") == 0;
  const bool hidden_caller = strcmp(mode, "--lp64-hidden-caller") == 0;
  const bool hidden = hidden_caller || strcmp(mode, "--lp64-hidden-callee") == 0;
  const bool register_caller = strcmp(mode, "--lp64-return-pair-caller") == 0;
  const bool register_result = register_caller || strcmp(mode, "--lp64-return-pair-callee") == 0;
  const bool variadic = strcmp(mode, "--reject-variadic") == 0 ||
                        strcmp(mode, "--lp64-vararg-callee") == 0;
  const int source_arg = memory || branch_reach ? 4 :
                         (explicit_constant ? 3 : (*mode != '\0' ? 2 : 1));
  if (argc != source_arg + 2 || argv[source_arg][0] != '/') {
    fprintf(stderr, "usage: %s [fixture option [constant, width byte-offset, or large small counts]] /absolute/source.c output\n",
            argv[0]);
    return 1;
  }
  TYPE_ID access = MTYPE_UNKNOWN;
  long displacement = 0;
  INT64 constant = 42;
  INT large = 0;
  INT small = 0;
  if (branch_reach &&
      (!Parse_Branch_Repeat(argv[2], large) || !Parse_Branch_Repeat(argv[3], small))) {
    fprintf(stderr, "invalid RV64 branch fixture repetition count\n");
    return 1;
  }
  if (explicit_constant) {
    char *end;
    errno = 0;
    const UINT64 bits = strtoull(argv[2], &end, 0);
    if (errno == ERANGE || end == argv[2] || *end != '\0' ||
        argv[2][0] < '0' || argv[2][0] > '9') {
      fprintf(stderr, "invalid RV64 unsigned 64-bit constant\n");
      return 1;
    }
    memcpy(&constant, &bits, sizeof(constant));
  }
  if (memory) {
    access = Access_Type(argv[2]);
    char *end;
    errno = 0;
    displacement = strtol(argv[3], &end, 10);
    if (access == MTYPE_UNKNOWN || errno == ERANGE || end == argv[3] || *end != '\0' ||
        displacement < INT32_MIN || displacement > INT32_MAX) {
      fprintf(stderr, "invalid RV64 memory access width or displacement\n");
      return 1;
    }
  }

  MEM_Initialize();
  Set_Error_Tables(Phases, host_errlist);
  Init_Error_Handler(10);
  Set_Error_File(NULL);
  Preconfigure();
  if (hard_float) {
    if (!Set_Target_ABI(TRUE, TARGET_ISA_rv64gc)) {
      return 1;
    }
  } else {
    Configure_Target();
  }
  Initialize_Symbol_Tables(TRUE);
  DST_Init(NULL, 0);

  const std::string source(argv[source_arg]);
  const std::string::size_type separator = source.rfind('/');
  std::string directory = source.substr(0, separator == 0 ? 1 : separator);
  std::string filename = source.substr(separator + 1);
  const DST_INFO_IDX cu = DST_mk_compile_unit(&filename[0], &directory[0],
    (char *)"Open64 RV64 WHIRL fixture", DW_LANG_C89, DW_ID_case_sensitive);
  DST_mk_include_dir(&directory[0]);
  DST_mk_file_name(&filename[0], 1, 0, 0);

  const INT formals = fixture->formals;
  const TYPE_ID mtype = fixture->parameter;
  const TY_IDX parameter = MTYPE_To_TY(mtype);
  TY_IDX result = MTYPE_To_TY(fixture->result);
  TY_IDX first_param = parameter;
  if (memory) {
    first_param = Make_Pointer_Type(MTYPE_To_TY(access));
  } else if (operation == OPR_ICALL) {
    first_param = Make_Pointer_Type(Scalar_Function_Type(result, parameter, 0, 1));
  } else if (operation == OPR_INTRINSIC_CALL && (formals == 1 || atomic_add || atomic_xor)) {
    first_param = Make_Pointer_Type(parameter);
  } else if (aggregate) {
    first_param = Make_Fixture_Payload(parameter, 4);
  } else if (pair_caller) {
    first_param = Make_Pointer_Type(Make_Fixture_Payload(parameter, 2));
  } else if (hidden || register_result) {
    result = Make_Fixture_Payload(parameter, hidden ? 3 : 2);
    first_param = Make_Pointer_Type(result);
  } else if (hard_forward) {
    first_param = MTYPE_To_TY(MTYPE_U8);
  }
  const TY_IDX trailing = pair_callee ? Make_Fixture_Payload(parameter, 2) :
                          hard_forward ? first_param : 0;
  const TY_IDX type = formals == 0 ? Make_Function_Type(result)
                                  : Scalar_Function_Type(result, first_param, parameter, formals,
                                                         trailing);
  if (variadic) {
    Set_TY_is_varargs(type);
  }
  PU_IDX pu_idx;
  PU &pu = New_PU(pu_idx);
  PU_Init(pu, type, GLOBAL_SYMTAB + 1);
  Set_PU_c_lang(pu);
  ST *function = New_ST(GLOBAL_SYMTAB);
  ST_Init(function, Save_Str(fixture->name),
          CLASS_FUNC, SCLASS_TEXT, EXPORT_PREEMPTIBLE, type);
  Set_ST_pu(function, pu_idx);
  Current_pu = &pu;
  Current_scope = GLOBAL_SYMTAB + 1;
  New_Scope(Current_scope, Malloc_Mem_Pool, TRUE);
  Scope_tab[Current_scope].st = function;
  Current_Map_Tab = WN_MAP_TAB_Create(MEM_pu_pool_ptr);

  WN *body = WN_CreateBlock();
  WN *entry = WN_CreateEntry(formals, function, body, NULL, NULL);
  if (memory) {
    Build_Memory_Access(body, entry, operation, access, first_param, displacement);
  } else if (aggregate) {
    Bind_Formal(entry, 0, "payload", first_param);
    Append_Return(body, WN_Intconst(MTYPE_U8, 42), 42);
  } else if (operation == OPR_INTCONST) {
    Append_Return(body, WN_Intconst(MTYPE_U8, constant), 3);
  } else if (operation == OPR_LDID) {
    // The first reader defines the word in its mapped initializer table.
    // The other reader refers to the same name through an external declaration.
    const bool definition = strcmp(mode, "--pcrel-before") == 0;
    const bool tls = strcmp(mode, "--lp64d-tls") == 0;
    const char *name = tls ? "lp64d_tls_word" : hard_float ? "lp64d_got_word" : "pcrel_data";
    ST *data = New_ST(GLOBAL_SYMTAB);
    ST_Init(data, Save_Str(name), CLASS_VAR, definition ? SCLASS_DGLOBAL : SCLASS_EXTERN,
            EXPORT_PREEMPTIBLE, result);
    if (tls) {
      Set_ST_is_thread_local(data);
      Set_ST_tls_model(data, TLS_INITIAL_EXEC);
    }
    if (definition) {
      Set_ST_is_initialized(data);
      const UINT64 bits = 0x89abcdef01234567ULL;
      INT64 value;
      memcpy(&value, &bits, sizeof(value));
      const INITV_IDX initializer = New_INITV();
      INITV_Init_Integer(initializer, MTYPE_U8, value, 1);
      New_INITO(data, initializer);
    }
    Append_Return(body, WN_Ldid(MTYPE_U8, 0, data, result), 5);
  } else if (operation == OPR_BXOR) {
    WN *a = Read_Formal(entry, 0, "a", MTYPE_U8, parameter);
    WN *b = Read_Formal(entry, 1, "b", MTYPE_U8, parameter);
    WN *left = WN_Mpy(MTYPE_U8, a, b);
    WN *right = WN_Add(MTYPE_U8, WN_COPY_Tree(a), WN_COPY_Tree(b));
    Append_Return(body, WN_Binary(OPR_BXOR, MTYPE_U8, left, right), 3);
  } else if (operation == OPR_WHILE_DO) {
    Build_Counted_Loop(body, entry, parameter);
  } else if (operation == OPR_BLOCK) {
    Build_Stack_Spill(body, entry, parameter);
  } else if (strcmp(mode, "--lp64-stack-caller") == 0) {
    Build_Stack_Argument_Caller(body, entry, parameter, false);
  } else if (strcmp(mode, "--lp64-stack-callee") == 0) {
    Build_Stack_Argument_Callee(body, entry, parameter);
  } else if (strcmp(mode, "--lp64-vararg-caller") == 0) {
    Build_Stack_Argument_Caller(body, entry, parameter, true);
  } else if (strcmp(mode, "--lp64-vararg-callee") == 0) {
    Build_Variadic_Callee(body, entry, parameter);
  } else if (pair_caller) {
    Build_Pair_Caller(body, entry, parameter, first_param);
  } else if (pair_callee) {
    Build_Pair_Callee(body, entry, parameter, trailing);
  } else if (hidden || register_result) {
    Build_Aggregate_Return(body, entry, type, first_param, hidden_caller || register_caller);
  } else if (operation == OPR_CALL && strcmp(mode, "--reject-variadic-call") == 0) {
    Build_Variadic_Call(body, entry, parameter);
  } else if (hard_forward) {
    Build_LP64D_Forward(body, entry, type, result, first_param);
  } else if (operation == OPR_CALL) {
    Build_Scalar_Caller(body, entry, parameter, type);
  } else if (operation == OPR_ICALL) {
    Build_Indirect_Caller(body, entry, parameter, first_param);
  } else if (branch_reach) {
    Build_Branch_Reach(body, entry, parameter, large, small);
  } else if (operation == OPR_INTRINSIC_CALL) {
    if (atomic_add || atomic_xor) {
      Build_Atomic_Update(body, entry, first_param, parameter,
                          atomic_add ? INTRN_FETCH_AND_ADD_I8 : INTRN_FETCH_AND_XOR_I8);
    } else if (sync_fence) {
      WN *fence = WN_Create_Intrinsic(OPR_INTRINSIC_CALL, MTYPE_V, MTYPE_V,
                                     INTRN_SYNCHRONIZE, 0, NULL);
      Set_Fixture_Line(fence, 3);
      WN_INSERT_BlockLast(body, fence);
      Append_Return(body, WN_Intconst(MTYPE_U8, 73), 4);
    } else {
      Build_Atomic_Fixture(body, entry, first_param, formals == 1);
    }
  } else if (operation == OPR_ASM_STMT) {
    char text[] = "nop";
    WN *stmt = WN_CreateAsm_Stmt(2, text);
    WN_Set_Asm_Volatile(stmt);
    WN_kid0(stmt) = WN_CreateBlock();
    WN_kid1(stmt) = WN_CreateBlock();
    Set_Fixture_Line(stmt, 47);
    WN_INSERT_BlockLast(body, stmt);
    Append_Return(body, WN_Intconst(MTYPE_U8, 42), 48);
  } else {
    WN *first = Read_Formal(entry, 0, "a", mtype, parameter);
    if (operation == OPR_CVT && formals == 2) {
      WN *second = Read_Formal(entry, 1, "b", mtype, parameter);
      WN *sum = WN_Add(MTYPE_F8, WN_Cvt(MTYPE_U8, MTYPE_F8, first),
                               WN_Cvt(MTYPE_U8, MTYPE_F8, second));
      Append_Return(body, WN_Cvt(MTYPE_F8, MTYPE_U8, sum), 8);
    } else if (operation == OPR_CVT) {
      Append_Return(body, WN_Cvt(MTYPE_U4, MTYPE_U8, first), 3);
    } else if (operation == OPR_ADD && formals == 1) {
      const INT64 increment = strcmp(mode, "--indirect-three") == 0 ? 3 : 7;
      Append_Return(body, WN_Add(MTYPE_U8, first, WN_Intconst(MTYPE_U8, increment)), 3);
    } else {
      WN *second = Read_Formal(entry, 1, "b", mtype, parameter);
      if (operation == OPR_IF) {
        WN *then_block = WN_CreateBlock();
        Append_Return(then_block, WN_Intconst(MTYPE_U8, 17), 4);
        WN *condition = WN_CreateIf(WN_LT(mtype, first, second), then_block, WN_CreateBlock());
        Set_Fixture_Line(condition, 3);
        WN_INSERT_BlockLast(body, condition);
        Append_Return(body, WN_Intconst(MTYPE_U8, 29), 5);
      } else {
        Append_Return(body, WN_Binary(operation, mtype, first, second), variadic ? 25 : 3);
      }
    }
  }

  PU_Info info;
  PU_Info_init(&info);
  Set_PU_Info_tree_ptr(&info, entry);
  PU_Info_maptab(&info) = Current_Map_Tab;
  PU_Info_proc_sym(&info) = ST_st_idx(function);
  Set_PU_Info_pu_dst(&info, DST_INVALID_IDX);
  Set_PU_Info_cu_dst(&info, cu);
  Set_PU_Info_state(&info, WT_SYMTAB, Subsect_InMem);
  Set_PU_Info_state(&info, WT_TREE, Subsect_InMem);
  Set_PU_Info_state(&info, WT_PROC_SYM, Subsect_InMem);

  if (!Open_Output_Info(argv[source_arg + 1]))
    return 1;
  Write_PU_Info(&info);
  Write_Global_Info(&info);
  Close_Output_Info();
  return 0;
}

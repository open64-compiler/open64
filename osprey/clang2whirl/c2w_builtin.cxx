/*
  Copyright (C) 2019-2022 Xcalibyte (Shenzhen) Limited.

  This program is free software; you can redistribute it and/or modify it
  under the terms of version 2 of the GNU General Public License as
  published by the Free Software Foundation.

  This program is distributed in the hope that it would be useful, but
  WITHOUT ANY WARRANTY; without even the implied warranty of
  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  

  Further, this software is distributed without any warranty that it is
  free of the rightful claim of any third person regarding infringement 
  or the like.  Any license provided herein, whether implied or 
  otherwise, applies only to this software file.  Patent licenses, if 
  any, provided herein do not apply to combinations of this program with 
  other software, or any other product whatsoever.  

  You should have received a copy of the GNU General Public License along
  with this program; if not, write the Free Software Foundation, Inc., 59
  Temple Place - Suite 330, Boston MA 02111-1307, USA.

  http://www.xcalibyte.com

  For more information, see:
  http://github.com/open64-compiler/open64
  http://gitee.com/open64-compiler/open64

*/

#include "c2w_expr.h"
#include "c2w_builder.h"
#include "c2w_tracer.h"
#include "c2w_utils.h"

// clang header files
#include "clanginc.h"
#include "clang_compat.h"
#include "clang/Basic/Builtins.h"
#include "clang/Basic/TargetBuiltins.h"

// open64 header files
#include "open64inc.h"
#include "llvm/Support/ErrorHandling.h"

using namespace clang;

namespace wgen {

// builtin table
INTRINSIC BuiltinTable[Builtin::FirstTSBuiltin];

// __sync_xxx builtin table
static INTRINSIC SyncBuiltinTable[Builtin::FirstTSBuiltin];

// x86 builtin table
INTRINSIC TargX86BuiltinTable[X86::LastTSBuiltin - X86::LastTIBuiltin];

void
WhirlExprBuilder::InitializeBuiltinTable() {
  // initialize builtin table, in alphabeta order
  using namespace clang::Builtin;
  BuiltinTable[BI__builtin_clzs]  = INTRN_CLZ32;
  BuiltinTable[BI__builtin_clz]   = INTRN_CLZ32;
  BuiltinTable[BI__builtin_clzl]  = INTRN_CLZ32;
  BuiltinTable[BI__builtin_clzll] = INTRN_CLZ;
  BuiltinTable[BI__builtin_ctzs]  = INTRN_CTZ;
  BuiltinTable[BI__builtin_ctz]   = INTRN_CTZ;
  BuiltinTable[BI__builtin_ctzl]  = INTRN_CTZ;
  BuiltinTable[BI__builtin_ctzll] = INTRN_CTZ64;

  BuiltinTable[BI__builtin_bswap16] = INTRN_BSWAP16;
  BuiltinTable[BI__builtin_bswap32] = INTRN_BSWAP32;
  BuiltinTable[BI__builtin_bswap64] = INTRN_BSWAP64;

  BuiltinTable[BI__builtin_isgreater]      = INTRN_ISGREATER;
  BuiltinTable[BI__builtin_isgreaterequal] = INTRN_ISGREATEREQUAL;
  BuiltinTable[BI__builtin_isinf_sign]     = INTRN_ISINF_SIGN;
  BuiltinTable[BI__builtin_isless]         = INTRN_ISLESS;
  BuiltinTable[BI__builtin_islessequal]    = INTRN_ISLESSEQUAL;
  BuiltinTable[BI__builtin_islessgreater]  = INTRN_ISLESSGREATER;
  BuiltinTable[BI__builtin_isnormal]       = INTRN_ISNORMAL;
  BuiltinTable[BI__builtin_isunordered]    = INTRN_ISUNORDERED;

  BuiltinTable[BI__builtin_object_size] = INTRN_OBJECT_SIZE;

  BuiltinTable[BI__builtin_popcount]   = INTRN_I4POPCNT;
  BuiltinTable[BI__builtin_popcountl]  = INTRN_I8POPCNT;
  BuiltinTable[BI__builtin_popcountll] = INTRN_I8POPCNT;

  BuiltinTable[BI__builtin_powi]  = INTRN_POW;
  BuiltinTable[BI__builtin_pow]   = INTRN_POW;
  BuiltinTable[BI__builtin_powif] = INTRN_POWF;
  BuiltinTable[BI__builtin_powf]  = INTRN_POWF;
  BuiltinTable[BI__builtin_powil] = INTRN_POWL;
  BuiltinTable[BI__builtin_powl]  = INTRN_POWL;

  BuiltinTable[BI__builtin_return_address] = INTRN_RETURN_ADDRESS;
  BuiltinTable[BI__builtin_extract_return_addr] = INTRN_RETURN_ADDRESS;
  BuiltinTable[BI__builtin_frame_address] = INTRN_U8READFRAMEPOINTER;

  BuiltinTable[BImemcmp]  = INTRN_MEMCMP;
  BuiltinTable[BImemcpy]  = INTRN_MEMCPY;
  BuiltinTable[BImemset]  = INTRN_MEMSET;
  BuiltinTable[BIstrcmp]  = INTRN_STRCMP;
  BuiltinTable[BIstrcpy]  = INTRN_STRCPY;
  BuiltinTable[BIstrlen]  = INTRN_STRLEN;
  BuiltinTable[BIstrncpy] = INTRN_STRNCPY;

  // __sync_xxx builtin table
  // always use _I1 and adjust intrinsic op according to the pointee size
  SyncBuiltinTable[BI__sync_fetch_and_add] = INTRN_FETCH_AND_ADD_I1;
  SyncBuiltinTable[BI__sync_fetch_and_add_1] = INTRN_FETCH_AND_ADD_I1;
  SyncBuiltinTable[BI__sync_fetch_and_add_2] = INTRN_FETCH_AND_ADD_I1;
  SyncBuiltinTable[BI__sync_fetch_and_add_4] = INTRN_FETCH_AND_ADD_I1;
  SyncBuiltinTable[BI__sync_fetch_and_add_8] = INTRN_FETCH_AND_ADD_I1;
  SyncBuiltinTable[BI__sync_fetch_and_add_16] = INTRN_FETCH_AND_ADD_I1;

  SyncBuiltinTable[BI__sync_fetch_and_sub] = INTRN_FETCH_AND_SUB_I1;
  SyncBuiltinTable[BI__sync_fetch_and_sub_1] = INTRN_FETCH_AND_SUB_I1;
  SyncBuiltinTable[BI__sync_fetch_and_sub_2] = INTRN_FETCH_AND_SUB_I1;
  SyncBuiltinTable[BI__sync_fetch_and_sub_4] = INTRN_FETCH_AND_SUB_I1;
  SyncBuiltinTable[BI__sync_fetch_and_sub_8] = INTRN_FETCH_AND_SUB_I1;
  SyncBuiltinTable[BI__sync_fetch_and_sub_16] = INTRN_FETCH_AND_SUB_I1;

  SyncBuiltinTable[BI__sync_fetch_and_or] = INTRN_FETCH_AND_OR_I1;
  SyncBuiltinTable[BI__sync_fetch_and_or_1] = INTRN_FETCH_AND_OR_I1;
  SyncBuiltinTable[BI__sync_fetch_and_or_2] = INTRN_FETCH_AND_OR_I1;
  SyncBuiltinTable[BI__sync_fetch_and_or_4] = INTRN_FETCH_AND_OR_I1;
  SyncBuiltinTable[BI__sync_fetch_and_or_8] = INTRN_FETCH_AND_OR_I1;
  SyncBuiltinTable[BI__sync_fetch_and_or_16] = INTRN_FETCH_AND_OR_I1;

  SyncBuiltinTable[BI__sync_fetch_and_and] = INTRN_FETCH_AND_AND_I1;
  SyncBuiltinTable[BI__sync_fetch_and_and_1] = INTRN_FETCH_AND_AND_I1;
  SyncBuiltinTable[BI__sync_fetch_and_and_2] = INTRN_FETCH_AND_AND_I1;
  SyncBuiltinTable[BI__sync_fetch_and_and_4] = INTRN_FETCH_AND_AND_I1;
  SyncBuiltinTable[BI__sync_fetch_and_and_8] = INTRN_FETCH_AND_AND_I1;
  SyncBuiltinTable[BI__sync_fetch_and_and_16] = INTRN_FETCH_AND_AND_I1;

  SyncBuiltinTable[BI__sync_fetch_and_xor] = INTRN_FETCH_AND_XOR_I1;
  SyncBuiltinTable[BI__sync_fetch_and_xor_1] = INTRN_FETCH_AND_XOR_I1;
  SyncBuiltinTable[BI__sync_fetch_and_xor_2] = INTRN_FETCH_AND_XOR_I1;
  SyncBuiltinTable[BI__sync_fetch_and_xor_4] = INTRN_FETCH_AND_XOR_I1;
  SyncBuiltinTable[BI__sync_fetch_and_xor_8] = INTRN_FETCH_AND_XOR_I1;
  SyncBuiltinTable[BI__sync_fetch_and_xor_16] = INTRN_FETCH_AND_XOR_I1;

  SyncBuiltinTable[BI__sync_fetch_and_nand] = INTRN_FETCH_AND_NAND_I1;
  SyncBuiltinTable[BI__sync_fetch_and_nand_1] = INTRN_FETCH_AND_NAND_I1;
  SyncBuiltinTable[BI__sync_fetch_and_nand_2] = INTRN_FETCH_AND_NAND_I1;
  SyncBuiltinTable[BI__sync_fetch_and_nand_4] = INTRN_FETCH_AND_NAND_I1;
  SyncBuiltinTable[BI__sync_fetch_and_nand_8] = INTRN_FETCH_AND_NAND_I1;
  SyncBuiltinTable[BI__sync_fetch_and_nand_16] = INTRN_FETCH_AND_NAND_I1;

  SyncBuiltinTable[BI__sync_add_and_fetch] = INTRN_ADD_AND_FETCH_I1;
  SyncBuiltinTable[BI__sync_add_and_fetch_1] = INTRN_ADD_AND_FETCH_I1;
  SyncBuiltinTable[BI__sync_add_and_fetch_2] = INTRN_ADD_AND_FETCH_I1;
  SyncBuiltinTable[BI__sync_add_and_fetch_4] = INTRN_ADD_AND_FETCH_I1;
  SyncBuiltinTable[BI__sync_add_and_fetch_8] = INTRN_ADD_AND_FETCH_I1;
  SyncBuiltinTable[BI__sync_add_and_fetch_16] = INTRN_ADD_AND_FETCH_I1;

  SyncBuiltinTable[BI__sync_sub_and_fetch] = INTRN_SUB_AND_FETCH_I1;
  SyncBuiltinTable[BI__sync_sub_and_fetch_1] = INTRN_SUB_AND_FETCH_I1;
  SyncBuiltinTable[BI__sync_sub_and_fetch_2] = INTRN_SUB_AND_FETCH_I1;
  SyncBuiltinTable[BI__sync_sub_and_fetch_4] = INTRN_SUB_AND_FETCH_I1;
  SyncBuiltinTable[BI__sync_sub_and_fetch_8] = INTRN_SUB_AND_FETCH_I1;
  SyncBuiltinTable[BI__sync_sub_and_fetch_16] = INTRN_SUB_AND_FETCH_I1;

  SyncBuiltinTable[BI__sync_or_and_fetch] = INTRN_OR_AND_FETCH_I1;
  SyncBuiltinTable[BI__sync_or_and_fetch_1] = INTRN_OR_AND_FETCH_I1;
  SyncBuiltinTable[BI__sync_or_and_fetch_2] = INTRN_OR_AND_FETCH_I1;
  SyncBuiltinTable[BI__sync_or_and_fetch_4] = INTRN_OR_AND_FETCH_I1;
  SyncBuiltinTable[BI__sync_or_and_fetch_8] = INTRN_OR_AND_FETCH_I1;
  SyncBuiltinTable[BI__sync_or_and_fetch_16] = INTRN_OR_AND_FETCH_I1;

  SyncBuiltinTable[BI__sync_and_and_fetch] = INTRN_AND_AND_FETCH_I1;
  SyncBuiltinTable[BI__sync_and_and_fetch_1] = INTRN_AND_AND_FETCH_I1;
  SyncBuiltinTable[BI__sync_and_and_fetch_2] = INTRN_AND_AND_FETCH_I1;
  SyncBuiltinTable[BI__sync_and_and_fetch_4] = INTRN_AND_AND_FETCH_I1;
  SyncBuiltinTable[BI__sync_and_and_fetch_8] = INTRN_AND_AND_FETCH_I1;
  SyncBuiltinTable[BI__sync_and_and_fetch_16] = INTRN_AND_AND_FETCH_I1;

  SyncBuiltinTable[BI__sync_xor_and_fetch] = INTRN_XOR_AND_FETCH_I1;
  SyncBuiltinTable[BI__sync_xor_and_fetch_1] = INTRN_XOR_AND_FETCH_I1;
  SyncBuiltinTable[BI__sync_xor_and_fetch_2] = INTRN_XOR_AND_FETCH_I1;
  SyncBuiltinTable[BI__sync_xor_and_fetch_4] = INTRN_XOR_AND_FETCH_I1;
  SyncBuiltinTable[BI__sync_xor_and_fetch_8] = INTRN_XOR_AND_FETCH_I1;
  SyncBuiltinTable[BI__sync_xor_and_fetch_16] = INTRN_XOR_AND_FETCH_I1;

  SyncBuiltinTable[BI__sync_nand_and_fetch] = INTRN_NAND_AND_FETCH_I1;
  SyncBuiltinTable[BI__sync_nand_and_fetch_1] = INTRN_NAND_AND_FETCH_I1;
  SyncBuiltinTable[BI__sync_nand_and_fetch_2] = INTRN_NAND_AND_FETCH_I1;
  SyncBuiltinTable[BI__sync_nand_and_fetch_4] = INTRN_NAND_AND_FETCH_I1;
  SyncBuiltinTable[BI__sync_nand_and_fetch_8] = INTRN_NAND_AND_FETCH_I1;
  SyncBuiltinTable[BI__sync_nand_and_fetch_16] = INTRN_NAND_AND_FETCH_I1;

  SyncBuiltinTable[BI__sync_bool_compare_and_swap] = INTRN_BOOL_COMPARE_AND_SWAP_I1;
  SyncBuiltinTable[BI__sync_bool_compare_and_swap_1] = INTRN_BOOL_COMPARE_AND_SWAP_I1;
  SyncBuiltinTable[BI__sync_bool_compare_and_swap_2] = INTRN_BOOL_COMPARE_AND_SWAP_I1;
  SyncBuiltinTable[BI__sync_bool_compare_and_swap_4] = INTRN_BOOL_COMPARE_AND_SWAP_I1;
  SyncBuiltinTable[BI__sync_bool_compare_and_swap_8] = INTRN_BOOL_COMPARE_AND_SWAP_I1;
  SyncBuiltinTable[BI__sync_bool_compare_and_swap_16] = INTRN_BOOL_COMPARE_AND_SWAP_I1;

  SyncBuiltinTable[BI__sync_val_compare_and_swap] = INTRN_COMPARE_AND_SWAP_I1;
  SyncBuiltinTable[BI__sync_val_compare_and_swap_1] = INTRN_COMPARE_AND_SWAP_I1;
  SyncBuiltinTable[BI__sync_val_compare_and_swap_2] = INTRN_COMPARE_AND_SWAP_I1;
  SyncBuiltinTable[BI__sync_val_compare_and_swap_4] = INTRN_COMPARE_AND_SWAP_I1;
  SyncBuiltinTable[BI__sync_val_compare_and_swap_8] = INTRN_COMPARE_AND_SWAP_I1;
  SyncBuiltinTable[BI__sync_val_compare_and_swap_16] = INTRN_COMPARE_AND_SWAP_I1;

  SyncBuiltinTable[BI__sync_lock_test_and_set] = INTRN_LOCK_TEST_AND_SET_I1;
  SyncBuiltinTable[BI__sync_lock_test_and_set_1] = INTRN_LOCK_TEST_AND_SET_I1;
  SyncBuiltinTable[BI__sync_lock_test_and_set_2] = INTRN_LOCK_TEST_AND_SET_I1;
  SyncBuiltinTable[BI__sync_lock_test_and_set_4] = INTRN_LOCK_TEST_AND_SET_I1;
  SyncBuiltinTable[BI__sync_lock_test_and_set_8] = INTRN_LOCK_TEST_AND_SET_I1;
  SyncBuiltinTable[BI__sync_lock_test_and_set_16] = INTRN_LOCK_TEST_AND_SET_I1;

  SyncBuiltinTable[BI__sync_lock_release] = INTRN_LOCK_RELEASE_I1;
  SyncBuiltinTable[BI__sync_lock_release_1] = INTRN_LOCK_RELEASE_I1;
  SyncBuiltinTable[BI__sync_lock_release_2] = INTRN_LOCK_RELEASE_I1;
  SyncBuiltinTable[BI__sync_lock_release_4] = INTRN_LOCK_RELEASE_I1;
  SyncBuiltinTable[BI__sync_lock_release_8] = INTRN_LOCK_RELEASE_I1;
  SyncBuiltinTable[BI__sync_lock_release_16] = INTRN_LOCK_RELEASE_I1;

  SyncBuiltinTable[BI__sync_swap] = INTRN_LOCK_TEST_AND_SET_I1; // test_and_set?
  SyncBuiltinTable[BI__sync_swap_1] = INTRN_LOCK_TEST_AND_SET_I1;
  SyncBuiltinTable[BI__sync_swap_2] = INTRN_LOCK_TEST_AND_SET_I1;
  SyncBuiltinTable[BI__sync_swap_4] = INTRN_LOCK_TEST_AND_SET_I1;
  SyncBuiltinTable[BI__sync_swap_8] = INTRN_LOCK_TEST_AND_SET_I1;
  SyncBuiltinTable[BI__sync_swap_16] = INTRN_LOCK_TEST_AND_SET_I1;

  // initialize target specfic builtin table

}

Result
WhirlExprBuilder::GenerateCall(const char* fname, TY_IDX rtype, INT parm_cnt, const Expr* const* args, BOOL retv) {
  Is_True(parm_cnt < MAX_PARM_CNT, ("too much builtin argument"));
  TY_IDX parm_ty[MAX_PARM_CNT];
  WN *ret = WN_Create(OPR_CALL, TY_mtype(rtype), MTYPE_V, parm_cnt);
  WN_Set_Linenum(ret, GetSrcPos());
  for (INT i = 0; i < parm_cnt; ++i) {
    Is_True(args[i] != NULL, ("invald parm %d", i));
    TY_IDX kid_ty = _builder->TB().ConvertType(args[i]->getType());
    WN *kid_wn = ConvertToNode(args[i]);
    Is_True(OPERATOR_is_expression(WN_operator(kid_wn)), ("not expr"));
    WN_kid(ret, i) = WGEN_CreateParm(Mtype_comparison(TY_mtype(kid_ty)),
                                     kid_wn, kid_ty);
    parm_ty[i] = kid_ty;
  }
  parm_ty[parm_cnt] = TY_IDX_ZERO;
  ST *call_st = Create_function(fname, rtype, parm_cnt, parm_ty);
  WN_st_idx(ret) = ST_st_idx(call_st);
  if (TY_mtype(rtype) != MTYPE_V && retv) {
    WN *blk = WN_CreateBlock();
    WN_INSERT_BlockLast(blk, ret);
    WN_Set_Linenum(ret, GetSrcPos());

    WN *ldid = WN_Ldid(TY_mtype(rtype), -1, Return_Val_Preg, rtype);
    ret = WGEN_CreateComma(TY_mtype(rtype), blk, ldid);
  }

  return Result::nwNode(ret, rtype);
}

// Convert arguments once, then append a typed call or expression. A used
// call result is captured with the existing return-preg sequence.
Result
WhirlExprBuilder::GenerateIntrinsic(const CallExpr *expr, TY_IDX rtype, INTRINSIC iopc, BOOL is_op, BOOL retv) {
  WN* kids[MAX_PARM_CNT];
  Is_True(expr->getNumArgs() <= MAX_PARM_CNT, ("too much builtin argument"));
  INT args_num = expr->getNumArgs();
  for (INT i = 0; i < args_num; ++i) {
    const Expr* kid_expr = expr->getArg(i);
    TY_IDX kid_ty = _builder->TB().ConvertType(kid_expr->getType());
    WN* kid_wn = NULL;
    if (iopc == INTRN_VA_START && i == 1 && kid_expr->isGLValue())
      // get right parm wn for va_start
      kid_wn = ConvertExpr(kid_expr).GetRValue();
    else
      kid_wn = ConvertToNode(kid_expr);

    // make a pointer type for KIND_ARRAY
    if (TY_kind(kid_ty) == KIND_ARRAY)
      kid_ty = Make_Pointer_Type(TY_etype(kid_ty));

    kids[i] = WGEN_CreateParm(Mtype_comparison(TY_mtype(kid_ty)),
                              kid_wn, kid_ty);
    // Preserve the memory reference independently of the pointer's C type.
    if (iopc == INTRN_RISCV_CV_ELW)
      WN_Set_Parm_Dereference(kids[i]);
  }
  // fix param 1 for BI__atomic_test_and_set
  if (iopc == INTRN_LOCK_TEST_AND_SET_I1) {
    Is_True(args_num == 2, ("wrong arg num for atomc_test_and_set"));
    kids[1] = WGEN_CreateParm(MTYPE_I4, WN_Intconst(MTYPE_I4, 1),
                              MTYPE_To_TY(MTYPE_I4));
  }
  OPERATOR opr = is_op ? OPR_INTRINSIC_OP : OPR_INTRINSIC_CALL;
  WN* intrn = WN_Create_Intrinsic(opr,
                                  Mtype_comparison(TY_mtype(rtype)), MTYPE_V,
                                  iopc, args_num, kids);
  if (!is_op)
    WN_Set_Linenum(intrn, GetSrcPos());
  if (!is_op && TY_mtype(rtype) != MTYPE_V && retv) {
    WN *blk = WN_CreateBlock();
    WN_INSERT_BlockLast(blk, intrn);
    WN_Set_Linenum(intrn, GetSrcPos());

    WN *ldid = WN_Ldid(TY_mtype(rtype), -1, Return_Val_Preg, rtype);
    WN *stid = WGEN_StidTemp(rtype, ldid, "intrn.ret");
    WN_INSERT_BlockLast(blk, stid);
    WN_Set_Linenum(stid, GetSrcPos());

    ldid = WN_Ldid(TY_mtype(rtype), WN_offset(stid), WN_st(stid), rtype);
    intrn = WGEN_CreateComma(Mtype_comparison(TY_mtype(rtype)), blk, ldid);
  }
  return Result::nwNode(intrn, 0);
}

Result
WhirlExprBuilder::EvaluateBuiltinNaN(QualType type, const Expr *arg0, bool snan) {
  TY_IDX ty = _builder->TB().ConvertType(type);
  const StringLiteral *str = dyn_cast<StringLiteral>(arg0->IgnoreParenCasts());
  if (!str) return Result::nwNone();
  const llvm::fltSemantics &sem =
    _builder->Context()->getFloatTypeSemantics(type);

  llvm::APInt fill;
  if (str->getString().empty())
    fill = llvm::APInt(32, 0);
  else if (str->getString().getAsInteger(0, fill))
    return Result::nwNone();

  llvm::APFloat result(static_cast<float>(0.0));
  if (_builder->Context()->getTargetInfo().isNan2008()) {
    if (snan)
      result = llvm::APFloat::getSNaN(sem, false, &fill);
    else
      result = llvm::APFloat::getQNaN(sem, false, &fill);
  } else {
    if (snan)
      result = llvm::APFloat::getQNaN(sem, false, &fill);
    else
      result = llvm::APFloat::getSNaN(sem, false, &fill);
  }
  TCON_IDX tcon = Convert_float_to_tcon(ty, result);
  ST *st = New_Const_Sym(tcon, ty);
  return Result::nwNode(WN_CreateConst(OPR_CONST, TY_mtype(ty), MTYPE_V, st), ty);
}

// Share Clang's evaluation between admission and emission. Restrict it to
// binary16 constructors so no ordinary call or dynamic payload is folded.
// Reading the APFloat bits directly preserves the signaling bit and payload.
bool
C2W_Binary16_Builtin(const CallExpr *call, UINT64 &bits)
{
#if LLVM_VERSION_MAJOR >= 19
  const FunctionDecl *callee = call->getDirectCallee();
  if (!callee || !call->getType()->isFloat16Type())
    return false;
  switch (callee->getBuiltinID()) {
  case Builtin::BI__builtin_huge_valf16:
  case Builtin::BI__builtin_inff16:
  case Builtin::BI__builtin_nanf16:
  case Builtin::BI__builtin_nansf16:
    break;
  default:
    return false;
  }
  Expr::EvalResult result;
  if (!call->EvaluateAsRValue(result, callee->getASTContext()) ||
      result.HasSideEffects || !result.Val.isFloat())
    return false;
  bits = result.Val.getFloat().bitcastToAPInt().getZExtValue();
  return true;
#else
  // The Clang 11 builtin table has no binary16 constant constructors.
  return false;
#endif
}

#ifdef TARG_RISCV64
// Share the fallback signature check between admission and symbol creation.
// An ordinary declaration, definition or different prototype keeps its name.
bool
C2W_Is_Half_Rounding_Prototype(const FunctionDecl *decl)
{
#if LLVM_VERSION_MAJOR >= 19
  if (!decl || !decl->getIdentifier() || decl->getBuiltinID() ||
      decl->doesThisDeclarationHaveABody() || !decl->isExternC() ||
      !decl->hasPrototype() || decl->isVariadic() || decl->getNumParams() != 1 ||
      !decl->getParamDecl(0)->getType()->isFloat16Type())
    return false;
  llvm::StringRef spelling = decl->getName();
#define C2W_HALF_ROUNDING(name, result, kind) \
  if (spelling == "__builtin_" #name) \
    return decl->getReturnType()->isSpecificBuiltinType(BuiltinType::kind);
#include "c2w_half_rounding.def"
#undef C2W_HALF_ROUNDING
#endif
  return false;
}

// Admission and expression lowering must agree on the two half builtins.
// Use Clang's identity so an ordinary function never acquires builtin semantics.
OPERATOR
C2W_binary16_minmax(const CallExpr *call)
{
#if LLVM_VERSION_MAJOR >= 19
  if (call->getNumArgs() == 2 && call->getType()->isHalfType()) {
    switch (call->getBuiltinCallee()) {
    case Builtin::BI__builtin_fminf16: return OPR_MIN;
    case Builtin::BI__builtin_fmaxf16: return OPR_MAX;
    }
  }
#endif
  return OPERATOR_UNKNOWN;
}

// Match Clang library IDs and arity, leaving operand validation to the
// visitor. Like their float and double siblings these use ordinary calls.
bool
C2W_Is_Binary16_Library_Call(const CallExpr *call)
{
#if LLVM_VERSION_MAJOR >= 19
  if (!call || !call->getType()->isHalfType())
    return false;
  switch (call->getBuiltinCallee()) {
  case Builtin::BI__builtin_copysignf16:
    return call->getNumArgs() == 2;
  case Builtin::BI__builtin_fabsf16:
  case Builtin::BI__builtin_sqrtf16:
  case Builtin::BI__builtin_ceilf16:
  case Builtin::BI__builtin_floorf16:
  case Builtin::BI__builtin_rintf16:
  case Builtin::BI__builtin_roundf16:
  case Builtin::BI__builtin_roundevenf16:
  case Builtin::BI__builtin_truncf16:
    return call->getNumArgs() == 1;
  }
#endif
  return false;
}

// Obtain the exact binary16 payload of a floating literal argument, e.g.
// the magnitude in copysignf16(1.0, x). Never discard a dynamic conversion.
bool
C2W_Binary16_Exact_Argument(const Expr *arg, UINT64 &bits)
{
  const auto *cast = dyn_cast<ImplicitCastExpr>(arg);
  if (!cast || !cast->getType()->isHalfType() || cast->getCastKind() != CK_FloatingCast)
    return false;
  const auto *literal = dyn_cast<FloatingLiteral>(cast->getSubExpr()->IgnoreParens());
  if (!literal)
    return false;
  llvm::APFloat value = literal->getValue();
  bool loses_info = false;
  if (value.convert(llvm::APFloat::IEEEhalf(), llvm::APFloat::rmNearestTiesToEven,
                    &loses_info) != llvm::APFloat::opOK || loses_info)
    return false;
  bits = value.bitcastToAPInt().getZExtValue();
  return true;
}
#endif

// Translate Clang builtins to WHIRL. Half constants use the literal payload
// until ABI lowering. Leave named half library calls to ConvertCallExpr
// before generic expression promotion. Preserve RV64 legacy atomic widths.
// Represent unwind initialization as a side effect owned by shared CG.
// Preserve a validated allocation alignment with ordinary pointer arithmetic.
Result
WhirlExprBuilder::ConvertBuiltinExpr(const CallExpr *expr, const FunctionDecl *decl,
                                     unsigned builtin_id, BOOL retv) {
  Is_True(decl->getBuiltinID() == builtin_id, ("bad builtin expr"));

  if (builtin_id >= Builtin::FirstTSBuiltin)
    return ConvertTargetBuiltinExpr(expr, decl, builtin_id);

#ifdef TARG_RISCV64
  if (C2W_Is_Binary16_Library_Call(expr))
    return Result::nwNone();
#endif
  TY_IDX ty = _builder->TB().ConvertType(expr->getType());
  TYPE_ID ret_mtype = TY_mtype(ty);

#ifdef TARG_RISCV64
  UINT64 bits;
  if (C2W_Binary16_Builtin(expr, bits))
    return Result::nwNode(WN_Intconst(MTYPE_U4, bits), ty);

  if (builtin_id == Builtin::BI__builtin_lrint || builtin_id == Builtin::BI__builtin_lrintf) {
    WN *value = ConvertToNode(expr->getArg(0));
    // Unlike a source cast, lrint uses the current FP rounding direction.
    WN *rounded = WN_Create(OPR_CVT, ret_mtype, WN_rtype(value), 1);
    WN_kid0(rounded) = value;
    return Result::nwNode(rounded, ty);
  }
#endif

  // look up the table at first
  INTRINSIC iopc = BuiltinTable[builtin_id];
  if (iopc != INTRINSIC_NONE) {
    bool is_op = (INTRN_has_no_side_effects(iopc) &&
                  INTRN_return_kind(iopc) != IRETURN_V) ?
                 TRUE : FALSE;
    return GenerateIntrinsic(expr, ty, iopc, is_op, retv);
  }

  // Only the named sync builtin IDs are mapped. They need not be contiguous.
  iopc = SyncBuiltinTable[builtin_id];
  if (iopc != INTRINSIC_NONE) {
    unsigned arg_count = 2;
    if (iopc == INTRN_LOCK_RELEASE_I1)
      arg_count = 1;
    else if (iopc == INTRN_BOOL_COMPARE_AND_SWAP_I1 || iopc == INTRN_COMPARE_AND_SWAP_I1)
      arg_count = 3;
    Is_True(expr->getNumArgs() == arg_count, ("wrong arg num for sync function"));
    QualType ptr_type = expr->getArg(0)->getType();
#ifdef TARG_RISCV64
    if (_builder->Context()->getTypeSize(ptr_type->getPointeeType()) > 64) {
      llvm::report_fatal_error("RISC-V clang2whirl does not support atomic objects wider than 64 bits",
                              /*gen_crash_diag=*/false);
    }
#endif
    TY_IDX ptr_ty = _builder->TB().ConvertType(ptr_type);
    Is_True(TY_kind(ptr_ty) == KIND_POINTER, ("not pointer type"));
    switch (TY_size(TY_pointed(ptr_ty))) {
    case 1: break;
    case 2: iopc = (INTRINSIC)(iopc + 1); break;
    case 4: iopc = (INTRINSIC)(iopc + 2); break;
    case 8: iopc = (INTRINSIC)(iopc + 3); break;
    default:
      Is_True(FALSE, ("TODO: not supported mtype"));
    }
    TY_IDX call_ty = retv ? ty : MTYPE_To_TY(MTYPE_V);
    return GenerateIntrinsic(expr, call_ty, iopc, FALSE, retv);
  }

  BOOL intrinsic_op = FALSE;
  BOOL intrinsic_call = FALSE;
  BOOL whirl_generated = FALSE;

  // Lower known intrinsics first. Newer Clang releases reorder builtin IDs,
  // so Clang 19 uses named cases and library metadata for the generic cases.
  switch (builtin_id) {
#if LLVM_VERSION_MAJOR >= 19
  case Builtin::BI__builtin_huge_val:
  case Builtin::BI__builtin_huge_valf:
  case Builtin::BI__builtin_huge_vall:
  case Builtin::BI__builtin_huge_valf128:
  case Builtin::BI__builtin_inf:
  case Builtin::BI__builtin_inff:
  case Builtin::BI__builtin_infl:
  case Builtin::BI__builtin_inff128:
#else
  case Builtin::BI__builtin_huge_val ... Builtin::BI__builtin_inff128:
#endif
    {
      const llvm::fltSemantics &sem =
        _builder->Context()->getFloatTypeSemantics(expr->getType());
      llvm::APFloat val = llvm::APFloat::getInf(sem);
      TCON_IDX tcon = Convert_float_to_tcon(ty, val);
      ST *st = New_Const_Sym(tcon, ty);
      return Result::nwNode(WN_CreateConst(OPR_CONST, TY_mtype(ty), MTYPE_V, st), ty);
    }

#if LLVM_VERSION_MAJOR >= 19
  case Builtin::BI__builtin_labs:
  case Builtin::BI__builtin_llabs:
#else
  case Builtin::BI__builtin_labs ... Builtin::BI__builtin_llabs:
#endif
    {
      WN* arg0 = ConvertToNode(expr->getArg(0));
      return Result::nwNode(Handle_cond_wn(arg0), ty);
    }

#if LLVM_VERSION_MAJOR < 19
  case Builtin::BI__builtin_atan2 ... Builtin::BI__builtin_frexpl:  // libc/libm
  case Builtin::BI__builtin_ldexp ... Builtin::BI__builtin_modfl:
#endif

#if LLVM_VERSION_MAJOR >= 19
  case Builtin::BI__builtin_nan:
  case Builtin::BI__builtin_nanf:
  case Builtin::BI__builtin_nanl:
  case Builtin::BI__builtin_nanf128:
#else
  case Builtin::BI__builtin_nan ... Builtin::BI__builtin_nanf128:
#endif
    return EvaluateBuiltinNaN(expr->getType(), expr->getArg(0), false);

#if LLVM_VERSION_MAJOR >= 19
  case Builtin::BI__builtin_nans:
  case Builtin::BI__builtin_nansf:
  case Builtin::BI__builtin_nansl:
  case Builtin::BI__builtin_nansf128:
#else
  case Builtin::BI__builtin_nans ... Builtin::BI__builtin_nansf128:
#endif
    return EvaluateBuiltinNaN(expr->getType(), expr->getArg(0), true);

#if LLVM_VERSION_MAJOR < 19
  case Builtin::BI__builtin_acos ... Builtin::BI__builtin_truncl: // libc/libm float/double/long variants
  case Builtin::BI__builtin_cabs ... Builtin::BI__builtin_ctanhl: // complex
  case Builtin::BI__builtin_clzs ... Builtin::BI__builtin_popcountll: // arithmetic
    return Result::nwNone();
#endif


  // Unary FP classification
  case Builtin::BI__builtin_fpclassify:
    {
      // convert to call to __fpclassify
      Is_True(expr->getNumArgs() == 6, ("invalid arg num"));
      const Expr *arg = expr->getArg(5);
      TY_IDX arg_ty = _builder->TB().ConvertType(arg->getType());
      TY_IDX ret_ty = _builder->TB().ConvertType(expr->getType());
      const char *fname = NULL;
      switch (TY_mtype(arg_ty)) {
      case MTYPE_F4:  fname = "__fpclassifyf";  break;
      case MTYPE_F8:  fname = "__fpclassify";   break;
      case MTYPE_F10: fname = "__fpclassifyl";  break;
      default:
        Is_True(FALSE, ("unsupported mtype %d", TY_mtype(arg_ty)));
      }
      const Expr *parm[1] = { arg };
      return GenerateCall(fname, ret_ty, 1, parm, retv);
    }

  case Builtin::BI__builtin_isfinite:
    {
      Is_True(expr->getNumArgs() == 1, ("invalid arg num"));
      const Expr *arg = expr->getArg(0);
      TY_IDX arg_ty = _builder->TB().ConvertType(arg->getType());
      TY_IDX ret_ty = _builder->TB().ConvertType(expr->getType());
      const char *fname = NULL;
      switch (TY_mtype(arg_ty)) {
      case MTYPE_F4:  fname = "__finitef";  break;
      case MTYPE_F8:  fname = "__finite";   break;
      case MTYPE_F10: fname = "__finitel";  break;
      default:
        Is_True(FALSE, ("unsupported mtype %d", TY_mtype(arg_ty)));
      }
      const Expr *parm[1] = { arg };
      return GenerateCall(fname, ret_ty, 1, parm, retv);
    }

  case Builtin::BI__builtin_isinf:
    {
      Is_True(expr->getNumArgs() == 1, ("invalid arg num"));
      const Expr *arg = expr->getArg(0);
      TY_IDX arg_ty = _builder->TB().ConvertType(arg->getType());
      TY_IDX ret_ty = _builder->TB().ConvertType(expr->getType());
      const char *fname = NULL;
      switch (TY_mtype(arg_ty)) {
      case MTYPE_F4:  fname = "__isinff";  break;
      case MTYPE_F8:  fname = "__isinf";   break;
      case MTYPE_F10: fname = "__isinfl";  break;
      default:
        Is_True(FALSE, ("unsupported mtype %d", TY_mtype(arg_ty)));
      }
      const Expr *parm[1] = { arg };
      return GenerateCall(fname, ret_ty, 1, parm, retv);
    }

  case Builtin::BI__builtin_isinf_sign:
    Is_True(FALSE, ("__builtin_isinf_sign is handled already"));
    return Result::nwNone();

  case Builtin::BI__builtin_isnan:
    {
      Is_True(expr->getNumArgs() == 1, ("invalid arg num"));
      const Expr *arg = expr->getArg(0);
      TY_IDX arg_ty = _builder->TB().ConvertType(arg->getType());
      TY_IDX ret_ty = _builder->TB().ConvertType(expr->getType());
      const char *fname = NULL;
      switch (TY_mtype(arg_ty)) {
      case MTYPE_F4:  fname = "__isnanf";  break;
      case MTYPE_F8:  fname = "__isnan";   break;
      case MTYPE_F10: fname = "__isnanl";  break;
      default:
        Is_True(FALSE, ("unsupported mtype %d", TY_mtype(arg_ty)));
      }
      const Expr *parm[1] = { arg };
      return GenerateCall(fname, ret_ty, 1, parm, retv);
    }

  case Builtin::BI__builtin_isnormal:
    Is_True(FALSE, ("__builtin_isinf_sign is handled already"));
    return Result::nwNone();

  // FP signbit builtins
#if LLVM_VERSION_MAJOR >= 19
  case Builtin::BI__builtin_signbit:
  case Builtin::BI__builtin_signbitf:
  case Builtin::BI__builtin_signbitl:
#else
  case Builtin::BI__builtin_signbit ... Builtin::BI__builtin_signbitl:
#endif
    {
      Is_True(expr->getNumArgs() == 1, ("invalid arg num"));
      const Expr *arg = expr->getArg(0);
      TY_IDX ret_ty = _builder->TB().ConvertType(expr->getType());
      const char *fname = NULL;
      switch (builtin_id) {
      case Builtin::BI__builtin_signbit:  fname = "__signbit";  break;
      case Builtin::BI__builtin_signbitf: fname = "__signbitf"; break;
      case Builtin::BI__builtin_signbitl: fname = "__signbitl"; break;
      default:
        Is_True(FALSE, ("unsupported builtin %d", builtin_id));
      }
      const Expr *parm[1] = { arg };
      return GenerateCall(fname, ret_ty, 1, parm, retv);
    }

#if LLVM_VERSION_MAJOR < 19
  // Special FP builtins
  case Builtin::BI__builtin_canonicalize ... Builtin::BI__builtin_canonicalizel:
    return Result::nwNone();

  case Builtin::BI__builtin_bitreverse8 ... Builtin::BI__builtin_bitreverse64: // bitreverse
    return Result::nwNone();
#endif

  case Builtin::BI__builtin_constant_p:
    // TODO: generate INTCONST 1 if arg 0 is really constant
    iopc = INTRN_CONSTANT_P;
    intrinsic_op = TRUE;
    if (ret_mtype == MTYPE_V) ret_mtype = MTYPE_I4;
    break;

  case Builtin::BI__builtin_classify_type:
    {
      Expr::EvalResult Result;
      expr->EvaluateAsRValue(Result, *(_builder->Context()));
      WN *wn = WN_Intconst(Mtype_comparison(TY_mtype(ty)),
                           Result.Val.getInt().getZExtValue());
      whirl_generated = TRUE;
      return Result::nwNode(wn, ty);
    }

  case Builtin::BI__builtin_va_start:
#ifdef TARG_RISCV64
#if LLVM_VERSION_MAJOR >= 19
  case Builtin::BI__builtin_c23_va_start:
#endif
    {
      // Shared entry lowering supplies the address of the first unnamed slot.
      // The C anchor is checked by Sema and needs no runtime evaluation.
      Result list = ConvertExpr(expr->getArg(0));
      TY_IDX pointer = Make_Pointer_Type(_builder->TB().ConvertType(expr->getArg(0)->getType()));
      WN *start = WN_Create(OPR_INTRINSIC_CALL, MTYPE_V, MTYPE_V, 1);
      WN_intrinsic(start) = INTRN_VA_START;
      WN_kid0(start) = WGEN_CreateParm(Pointer_Mtype, list.GetLValue(), pointer);
      WN_Set_Linenum(start, GetSrcPos());
      return Result::nwNode(start, ty);
    }
#else
    Is_True(expr->getNumArgs() == 2, ("wrong arg num for va_start"));
    if (TARGET_64BIT) {
      iopc = INTRN_VA_START;
      intrinsic_call = TRUE;
    }
    else {
      WN *arg0 = ConvertToNode(expr->getArg(0));
      WN *arg1 = ConvertToNode(expr->getArg(1));
      TY_IDX arg0_ty = _builder->TB().ConvertType(expr->getArg(0)->getType());
      WN *wn = WN_Istore(Pointer_Mtype, 0, arg0_ty, arg1, arg0, 0);
      return Result::nwNode(wn, ty);
    }
    break;
#endif

  case Builtin::BI__builtin_va_end:
    {
      WN* arg0 = ConvertToNode(expr->getArg(0));
      WN* wn = WN_CreateEval(arg0);
      WN_Set_Linenum(wn, GetSrcPos());
      return Result::nwNode(wn, ty);
    }

  case Builtin::BI__builtin_va_copy:
    {
#ifdef TARG_RISCV64
      // Linear va_list has value semantics and copies as an ordinary pointer.
      const Expr *dest = expr->getArg(0);
      const Expr *source = expr->getArg(1);
      TY_IDX list_type = _builder->TB().ConvertType(dest->getType());
      WN *address = ConvertExpr(dest).GetLValue();
      WN *value = ConvertExpr(source).GetRValue();
      WN *store = WN_Istore(Pointer_Mtype, 0, Make_Pointer_Type(list_type), address, value);
      WN_Set_Linenum(store, GetSrcPos());
      return Result::nwNode(store, ty);
#else
      Is_True(expr->getNumArgs() == 2, ("wrong arg num for va_start"));
      WN *arg0 = ConvertToNode(expr->getArg(0));
      WN *arg1 = ConvertToNode(expr->getArg(1));
      TY_IDX ty_idx = _builder->TB().ConvertType(expr->getArg(0)->getType());
      if (TARGET_64BIT) {
        WN* dst = WGEN_CreateParm(Pointer_Mtype, arg0, ty_idx);
        WN* src = WGEN_CreateParm(Pointer_Mtype, arg1, ty_idx);
        WN* size = WGEN_CreateParm(MTYPE_I4,
                                   WN_Intconst(MTYPE_I4, TY_size(TY_pointed(ty_idx))),
                                   MTYPE_To_TY(MTYPE_I4));
        WN* wn = WN_Create(OPR_INTRINSIC_CALL, ret_mtype, MTYPE_V, 3);
        WN_Set_Linenum(wn, GetSrcPos());
        WN_intrinsic(wn) = INTRN_MEMCPY;
        WN_kid0(wn) = dst;
        WN_kid1(wn) = src;
        WN_kid2(wn) = size;
        return Result::nwNode(wn, ty);
      }
      else {
        WN *wn = WN_Istore(Pointer_Mtype, 0, ty_idx, arg1, arg0, 0);
        return Result::nwNode(wn, ty);
      }
#endif
    }

  case Builtin::BI__builtin_stdarg_start:
  case Builtin::BI__builtin_assume_aligned:
    Is_True(false, ("unsupported builtin: %d\n", builtin_id));
    return Result::nwNone();

#if LLVM_VERSION_MAJOR < 19
  case Builtin::BI__builtin_bcmp ... Builtin::BI__builtin_wmemcmp:
    return Result::nwNone();
#endif

  case Builtin::BI__builtin_return_address:
  case Builtin::BI__builtin_extract_return_addr:
  case Builtin::BI__builtin_frame_address:
  case Builtin::BI__builtin___clear_cache:
    Is_True(false, ("unsupported builtin %d\n", builtin_id));
    return Result::nwNone();

  case Builtin::BI__builtin_flt_rounds:
    return Result::nwNode(WN_Intconst(MTYPE_I4, 1), MTYPE_To_TY(MTYPE_I4));

  case Builtin::BI__builtin_setjmp:
  case Builtin::BI__builtin_longjmp:
    return Result::nwNone();

  case Builtin::BI__builtin_unwind_init:
#ifdef TARG_RISCV64
    return GenerateIntrinsic(expr, ty, INTRN_UNWIND_INIT, FALSE, retv);
#endif
  case Builtin::BI__builtin_eh_return_data_regno:
    Is_True(false, ("unsupported builtin %d\n", builtin_id));
    return Result::nwNone();

  case Builtin::BI__builtin_snprintf:
  case Builtin::BI__builtin_vsprintf:
  case Builtin::BI__builtin_vsnprintf:
    return Result::nwNone();

  case Builtin::BI__builtin_thread_pointer:
#ifdef TARG_RISCV64
    // Read the ABI's dedicated TLS pointer without calling an external symbol.
    return Result::nwNode(WN_Ldid(ret_mtype, Thread_Pointer_Preg_Offset,
                                 MTYPE_To_PREG(ret_mtype), ty), ty);
#else
    Is_True(false, ("unsupported builtin %d\n", builtin_id));
    return Result::nwNone();
#endif

  case Builtin::BI__builtin_eh_return:
  case Builtin::BI__builtin_frob_return_addr:
  case Builtin::BI__builtin_dwarf_cfa:
  case Builtin::BI__builtin_init_dwarf_reg_size_table:
  case Builtin::BI__builtin_dwarf_sp_column:
  case Builtin::BI__builtin_extend_pointer:
    Is_True(false, ("unsupported builtin %d\n", builtin_id));
    return Result::nwNone();

#if LLVM_VERSION_MAJOR < 19
  case Builtin::BI__builtin___memcpy_chk ... Builtin::BI__builtin___vprintf_chk: // object size checking
    return Result::nwNone();
#endif

  case Builtin::BI__builtin_unpredictable:
    Is_True(false, ("unsupported builtin %d\n", builtin_id));
    return Result::nwNone();

  case Builtin::BI__builtin_expect:
    Is_True(expr->getNumArgs() == 2, ("wrong arg num for expect"));
    iopc = INTRN_EXPECT;
    intrinsic_op = TRUE;
    if (ret_mtype == MTYPE_V) ret_mtype = MTYPE_I4;
    break;

  case Builtin::BIalloca:
  case Builtin::BI__builtin_alloca:
  case Builtin::BI__builtin_alloca_with_align:
    {
      WN *arg = ConvertToNode(expr->getArg(0));
      Is_True(arg != NULL && OPERATOR_is_expression(WN_operator(arg)),
              ("wrong alloca arg"));
      Is_True(MTYPE_is_integral(WN_rtype(arg)),
              ("alloca arg is not integer"));
      // Clang has checked a constant, power-of-two alignment in bits.
      // Round the object inside a single ordinary allocation. Shared CG
      // continues to own SP, the stable frame base and unwind metadata.
      UINT64 mask = 0;
      if (builtin_id == Builtin::BI__builtin_alloca_with_align) {
        UINT64 bits = expr->getArg(1)->EvaluateKnownConstInt(*_builder->Context()).getZExtValue();
        UINT64 bytes = bits / _builder->Context()->getCharWidth();
        Is_True(bytes && !(bytes & (bytes - 1)), ("invalid checked alloca alignment"));
        mask = bytes - 1;
        if (WN_rtype(arg) != Pointer_Mtype)
          arg = WN_Cvt(Pointer_Mtype, WN_rtype(arg), arg);
        arg = WN_Add(Pointer_Mtype, arg, WN_Intconst(Pointer_Mtype, mask));
      }
      WN *wn = WN_CreateAlloca(arg);
      Set_PU_has_alloca(Get_Current_PU());
      if (mask) {
        WN *top = WN_Add(Pointer_Mtype, wn, WN_Intconst(Pointer_Mtype, mask));
        wn = WN_Band(Pointer_Mtype, top, WN_Intconst(Pointer_Mtype, ~mask));
      }
      return Result::nwNode(wn, ty);
    }
    break;

  case Builtin::BI__builtin_trap:
  case Builtin::BI__builtin_debugtrap:
  case Builtin::BI__builtin_unreachable:
    iopc = (ret_mtype == MTYPE_V || !retv) ? INTRN_VEXIT : INTRN_I4EXIT;
    intrinsic_call = TRUE;
    break;

  case Builtin::BI__builtin_prefetch:
    {
      WN *addr = ConvertToNode(expr->getArg(0));
      Is_True(addr && OPERATOR_is_expression(WN_operator(addr)),
              ("wrong prefetch address"));
      UINT32 flags = 0;
#ifdef TARG_RISCV64
      if (_builder->Context()->getTargetInfo().hasFeature("zicbop")) {
        Expr::EvalResult intent;
        if (expr->getNumArgs() > 1 &&
            expr->getArg(1)->EvaluateAsInt(intent, *_builder->Context()) &&
            !intent.Val.getInt().isZero()) {
          PF_SET_WRITE(flags);
        }
        // The RV64 hint has no locality field. Use the shared L1 and
        // confidence flags to select the explicit address and access kind.
        PF_SET_STRIDE_1L(flags, 1);
        PF_SET_CONFIDENCE(flags, 3);
        PF_SET_KEEP_ANYWAY(flags);
      }
#endif
      WN *wn = WN_CreatePrefetch(0, flags, addr);
      WN_Set_Linenum(wn, GetSrcPos());
      return Result::nwNode(wn, 0);
    }
  case Builtin::BI__builtin_readcyclecounter:
  case Builtin::BI__builtin_shufflevector:
  case Builtin::BI__builtin_convertvector:
  case Builtin::BI__builtin_call_with_static_chain:
    Is_True(false, ("unsupported builtin %d\n", builtin_id));
    return Result::nwNone();

  case Builtin::BI__c11_atomic_init:
  case Builtin::BI__c11_atomic_load:
  case Builtin::BI__c11_atomic_store:
  case Builtin::BI__c11_atomic_exchange:
  case Builtin::BI__c11_atomic_compare_exchange_strong:
  case Builtin::BI__c11_atomic_compare_exchange_weak:
  case Builtin::BI__c11_atomic_fetch_add:
  case Builtin::BI__c11_atomic_fetch_sub:
  case Builtin::BI__c11_atomic_fetch_and:
  case Builtin::BI__c11_atomic_fetch_or:
  case Builtin::BI__c11_atomic_fetch_xor:
    Is_True(false, ("unsupported builtin %d\n", builtin_id));
    return Result::nwNone();

#if LLVM_VERSION_MAJOR < 19
  case Builtin::BI__atomic_load ... Builtin::BI__atomic_nand_fetch: // atomic builtin
    Is_True(false, ("unsupported builtin %d\n", builtin_id));
    return Result::nwNone();
#endif

  case Builtin::BI__atomic_test_and_set:
    // generate INTRN_LOCK_TEST_AND_SET_I1
    Is_True(expr->getNumArgs() == 2, ("wrong arg num for atomic_clear"));
    {
      TY_IDX ptr_ty = _builder->TB().ConvertType(expr->getArg(0)->getType());
      Is_True(TY_kind(ptr_ty) == KIND_POINTER, ("not pointer type"));
      iopc = INTRN_LOCK_TEST_AND_SET_I1;
      intrinsic_call = TRUE;
    }
    break;

  case Builtin::BI__atomic_clear:
    // generate INTRN_LOCK_RELEASE_I1
    Is_True(expr->getNumArgs() == 2, ("wrong arg num for atomic_clear"));
    {
      TY_IDX ptr_ty = _builder->TB().ConvertType(expr->getArg(0)->getType());
      Is_True(TY_kind(ptr_ty) == KIND_POINTER, ("not pointer type"));
      iopc = INTRN_LOCK_RELEASE_I1;
      intrinsic_call = TRUE;
    }
    break;

  case Builtin::BI__c11_atomic_thread_fence:
  case Builtin::BI__atomic_thread_fence:
    // INTRN_THREAD_FENCE
    Is_True(expr->getNumArgs() == 1, ("wrong arg num for thread_fence"));
    iopc = INTRN_ATOM_THREAD_FENCE;
    intrinsic_call = TRUE;
    break;

  case Builtin::BI__c11_atomic_signal_fence:
  case Builtin::BI__atomic_signal_fence:
    // INTRN_SIGNAL_FENCE
    Is_True(expr->getNumArgs() == 1, ("wrong arg num for thread_fence"));
    iopc = INTRN_ATOM_SIGNAL_FENCE;
    intrinsic_call = TRUE;
    break;

  case Builtin::BI__atomic_always_lock_free:
    // ALWAYS_LOCK_FREE
    Is_True(expr->getNumArgs() >= 1, ("wrong arg num for always_lock_free"));
    iopc = INTRN_ATOM_ALWAYS_LOCK_FREE;
    intrinsic_op = TRUE;
    break;

  case Builtin::BI__c11_atomic_is_lock_free:  // c11 atomic builtin
  case Builtin::BI__atomic_is_lock_free:
    // ALWAYS_LOCK_FREE
    Is_True(expr->getNumArgs() >= 1, ("wrong arg num for lock_free"));
    iopc = INTRN_ATOM_LOCK_FREE;
    intrinsic_op = TRUE;
    break;

#if LLVM_VERSION_MAJOR < 19
  case Builtin::BI__opencl_atomic_init ... Builtin::BI__opencl_atomic_fetch_max: // opencl builtin
    Is_True(false, ("unsupported builtin %d\n", builtin_id));
    return Result::nwNone();
#endif

  case Builtin::BI__atomic_fetch_min:
  case Builtin::BI__atomic_fetch_max:
    Is_True(false, ("unsupported builtin %d\n", builtin_id));
    return Result::nwNone();

  case Builtin::BI__sync_synchronize:
    {
      WN *wn = WN_CreateBarrier(TRUE, 0);
      WN_Set_Linenum(wn, GetSrcPos());
      WN_INSERT_BlockLast(WhirlBlockUtil::getCurrentBlock(), wn);
      Result ret = GenerateIntrinsic(expr, ty, INTRN_SYNCHRONIZE, FALSE, retv);
      WN_INSERT_BlockLast(WhirlBlockUtil::getCurrentBlock(), ret.Node());
      wn = WN_CreateBarrier(FALSE, 0);
      WN_Set_Linenum(wn, GetSrcPos());
      return Result::nwNode(wn, ty);
    }
    break;

  case Builtin::BI__sync_fetch_and_min:
  case Builtin::BI__sync_fetch_and_max:
  case Builtin::BI__sync_fetch_and_umin:
  case Builtin::BI__sync_fetch_and_umax:
    Is_True(false, ("unsupported builtin %d\n", builtin_id));
    return Result::nwNone();

  case Builtin::BI__builtin_abort:
  case Builtin::BI__builtin_index:
  case Builtin::BI__builtin_rindex:
    // return none to generate call to lib functions
    return Result::nwNone();

  // ignore MS builtins

  case Builtin::BIva_start:                         // C99 atdarg.h
  case Builtin::BIva_end:
  case Builtin::BIva_copy:
    Is_True(false, ("unsupported builtin %d\n", builtin_id));
    return Result::nwNone();

#if LLVM_VERSION_MAJOR < 19
  // generate nornal CALL for below intrinsics
  case Builtin::BIabort ... Builtin::BIstrtoull:    // C99 stdlib.h
  case Builtin::BImemcpy ... Builtin::BIstrlen:     // C99 string.h
  case Builtin::BIprintf ... Builtin::BIfwrite:     // C99 stdio.h
  case Builtin::BIisalnum ... Builtin::BItoupper:   // C99 ctype.h
  case Builtin::BIwcschr ... Builtin::BIwmemcmp:    // C99 wchar.h
  case Builtin::BIsetjmp ... Builtin::BIlongjmp:    // C99 sjlj
  case Builtin::BIstpcpy ... Builtin::BIstrndup:    // POSIX string.h
  case Builtin::BIindex ... Builtin::BIstrncasecmp: // POSIX strings.h
  case Builtin::BI_exit ...  Builtin::BIvfork:      // POSIX unistd.h
  case Builtin::BI_setjmp ... Builtin::BIsiglongjmp:// POSIX setjmp.h
#if LLVM_VERSION_MAJOR >= 14
  case Builtin::BIstrlcpy ... Builtin::BIstrlcat:   // non-std
#endif
    return Result::nwNone();
#endif

  // ignore ObjC builtins

  case Builtin::BIfabs:
  case Builtin::BIfabsf:
  case Builtin::BIfabsl:
    {
      WN *arg0 =  ConvertToNode(expr->getArg(0));
      return Result::nwNode(WN_Unary(OPR_ABS, ret_mtype, arg0), ty);
    }

#if LLVM_VERSION_MAJOR < 19
  case Builtin::BIatan2 ... Builtin::BIcopysignl:    // builtin math
  case Builtin::BIfinite ... Builtin::BI__exp10f:    // builtin math
    return Result::nwNone();
#endif

  case Builtin::BI_Block_object_assign:
  case Builtin::BI_Block_object_dispose:
    Is_True(false, ("unsupported builtin %d\n", builtin_id));
    return Result::nwNone();

  case Builtin::BI__builtin_annotation:
    Is_True(false, ("unsupported builtin %d\n", builtin_id));
    return Result::nwNone();

  case Builtin::BI__builtin_assume:
    {
      WN *arg0 =  ConvertToNode(expr->getArg(0));
      WN* wn = WN_CreateAffirm(arg0);
      WN_Set_Linenum(wn, GetSrcPos());
      return Result::nwNode(wn, ty);
    }

#if LLVM_VERSION_MAJOR < 19
  case Builtin::BI__builtin_addcb ... Builtin::BI__builtin_subcll: // multiprecision arithmetic
  case Builtin::BI__builtin_add_overflow ... Builtin::BI__builtin_smulll_overflow: // checked arithmetic
    //Is_True(false,
    //        ("unsupported builtin %d\n for checked arithmetic", builtin_id));
    return Result::nwNone();
#endif

  // clang builtin (not available in GCC)
  case Builtin::BI__builtin_addressof:
#if LLVM_VERSION_MAJOR >= 15
  // C++ standard library builtins in namespace 'std'
  case Builtin::BI__addressof:
#endif
    Is_True(expr->getNumArgs() == 1, ("invalid arg num"));
    {
      if (auto unary = clang::dyn_cast<clang::UnaryOperator>(expr->getArg(0))) {
        if (unary->getOpcode() == clang::UnaryOperatorKind::UO_Deref) {
          return ConvertExpr(unary->getSubExpr());
        }
      }
      Result ret = ConvertExpr(expr->getArg(0));
      Is_True(ret.isSym(), ("not symbol"));
      return Result::nwNode(ret.GetLValue(), ret.Ty());
    }

  case Builtin::BI__builtin_operator_new:
    return EmitCXXNewDeleteCall(expr, false);
  case Builtin::BI__builtin_operator_delete:
    return EmitCXXNewDeleteCall(expr, true);
  case Builtin::BI__builtin_char_memchr:
    // convert to memchr
    Is_True(expr->getNumArgs() == 3, ("invalid arg num"));
    return GenerateCall("memchr", ty, 3, expr->getArgs(), retv);

  case Builtin::BI__builtin_dump_struct:
    Is_True(false,
            ("unsupported builtin %d\n for clang builtin", builtin_id));

#if LLVM_VERSION_MAJOR >= 19
  case Builtin::BI__builtin___get_unsafe_stack_start:
  case Builtin::BI__builtin___get_unsafe_stack_bottom:
  case Builtin::BI__builtin___get_unsafe_stack_top:
  case Builtin::BI__builtin___get_unsafe_stack_ptr:
#else
  case Builtin::BI__builtin___get_unsafe_stack_start ... Builtin::BI__builtin___get_unsafe_stack_ptr:
#endif
    Is_True(false,
            ("unsupported builtin %d\n for safestack", builtin_id));

  case Builtin::BI__builtin_nontemporal_store:
  case Builtin::BI__builtin_nontemporal_load:
    // TODO: NT store & NT load
    return Result::nwNone();

#if LLVM_VERSION_MAJOR < 19
#if LLVM_VERSION_MAJOR >= 14
  case Builtin::BI__builtin_coro_resume ... Builtin::BI__builtin_coro_suspend: // coroutine
#else
  case Builtin::BI__builtin_coro_resume ... Builtin::BI__builtin_coro_param:  // coroutine
#endif
    Is_True(false, ("unsupported builtin %d\n", builtin_id));
    return Result::nwNone();

  case Builtin::BIread_pipe ... Builtin::BI__builtin_load_halff:  // opencl
    Is_True(false, ("unsupported builtin %d\n", builtin_id));
    return Result::nwNone();
#endif

  case Builtin::BI__builtin_os_log_format_buffer_size:
  case Builtin::BI__builtin_os_log_format:
#if LLVM_VERSION_MAJOR <= 11
  case Builtin::BIomp_is_initial_device:
#endif
    Is_True(false, ("unsupported builtin %d\n", builtin_id));
    return Result::nwNone();

  // ignore win64 va_start/va_end/va_copy

#if LLVM_VERSION_MAJOR >= 11
  case Builtin::BIwmemcpy:
  case Builtin::BIwmemmove:
  case Builtin::BImemccpy:
  case Builtin::BImempcpy:
  case Builtin::BIpthread_create:
  case Builtin::BI__builtin_launder:
    return Result::nwNone();
  case Builtin::BI__builtin_is_constant_evaluated: {
    TY_IDX ty_idx = _builder->TB().ConvertType(expr->getType());
    return Result::nwNode(WN_Intconst(Mtype_comparison(TY_mtype(ty_idx)), 0), ty_idx);
  }
#endif

#if LLVM_VERSION_MAJOR >= 15
  case Builtin::BIforward: {
    Is_True(expr->getNumArgs() == 1, ("std::forward should have only one function"));
    WN *node = ConvertToNode(expr->getArg(0));
    return Result::nwNode(node, WN_ty(node));
  }
  case Builtin::BIas_const:
  case Builtin::BImove:
  case Builtin::BImove_if_noexcept:
    return Result::nwNone();
#endif

  default:
#if LLVM_VERSION_MAJOR >= 19
    // Leave ordinary libc and libm functions to ConvertCallExpr.
    if (_builder->Context()->BuiltinInfo.isLibFunction(builtin_id) ||
        _builder->Context()->BuiltinInfo.isPredefinedLibFunction(builtin_id))
      return Result::nwNone();
#endif
    Is_True(false, ("unsupported builtin %d\n", builtin_id));
    return Result::nwNone();
  }

  if (!retv && intrinsic_call)
    ty = MTYPE_To_TY(MTYPE_V);  // result not used, set return type to void

  if (intrinsic_op || intrinsic_call) {
    return GenerateIntrinsic(expr, ty, iopc, intrinsic_op, retv);
  }

  return Result::nwNone();
}

Result
WhirlExprBuilder::ConvertTargetBuiltinExpr(const CallExpr *expr, const FunctionDecl *decl, unsigned builtin_id) {
  Is_True(decl->getBuiltinID() == builtin_id, ("bad builtin expr"));
  // check current target and invoke target specific convert function
  // TODO: target builtin expr
  return Result::nwNone();
}

#ifdef TARG_RISCV64
// Map scalar CORE-V calls to typed intrinsics after validating source
// immediates. A diagnosed call has a dummy expression only while the
// frontend collects further errors. The failed WHIRL image is discarded.
Result
WhirlExprBuilder::Convert_CORE_V_Builtin(const CallExpr *expr,
                                         const FunctionDecl *decl, BOOL retv)
{
  enum { Unary, Binary, Clip, Normalize, Accumulate, MultiplyShift, AccumulateShift };
  static const struct {
    const char *name;
    INTRINSIC intrinsic;
    const char *feature;
    int form;
  } builtins[] = {
#define CORE_V_BUILTIN(isa, id, suffix, result, params, kind, form, top, alternate) \
    {#suffix, INTRN_RISCV_CV_##id, #isa, form},
#include "RISCV64/corev_builtins.def"
#undef CORE_V_BUILTIN
    {"elw_elw", INTRN_RISCV_CV_ELW, "xcvelw", Unary},
  };
  llvm::StringRef suffix = decl->getName();
  if (!suffix.consume_front("__open64_corev_") &&
      !suffix.consume_front("__builtin_riscv_cv_")) {
    return Result::nwNone();
  }
  for (const auto &builtin : builtins) {
    if (suffix != builtin.name) continue;
    const std::string name = "__builtin_riscv_cv_" + suffix.str();
    DiagnosticsEngine &diagnostics = _builder->DiagEngine();
    const TY_IDX type = _builder->TB().ConvertType(expr->getType());
    const bool needs_shift = builtin.form == MultiplyShift || builtin.form == AccumulateShift;
    const unsigned shift_index = builtin.form == AccumulateShift ? 3 : 2;
    if (!Is_Target_32bit() || !_builder->Context()->getTargetInfo().hasFeature(builtin.feature)) {
      const unsigned error = diagnostics.getCustomDiagID(DiagnosticsEngine::Error,
          "builtin '%0' requires the RV32 %1 extension");
      diagnostics.Report(expr->getExprLoc(), error) << name << builtin.feature;
      return Result::nwNode(WN_Intconst(TY_mtype(type), 0), type);
    }
    if (builtin.intrinsic == INTRN_RISCV_CV_ELW &&
        (expr->getNumArgs() != 1 || !expr->getArg(0)->getType()->isPointerType() ||
         TY_mtype(type) != MTYPE_U4)) {
      const unsigned error = diagnostics.getCustomDiagID(DiagnosticsEngine::Error,
          "builtin '%0' requires one pointer argument and an unsigned int result");
      diagnostics.Report(expr->getExprLoc(), error) << name;
      return Result::nwNode(WN_Intconst(MTYPE_U4, 0), MTYPE_To_TY(MTYPE_U4));
    }
    if (needs_shift && expr->getNumArgs() > shift_index) {
      const Expr *shift_expr = expr->getArg(shift_index);
      llvm::APSInt shift;
      if (!evaluateAsInt(shift_expr, shift, _builder->Context()) || shift.getLimitedValue() > 31) {
        const unsigned error = diagnostics.getCustomDiagID(DiagnosticsEngine::Error,
            "invalid argument to built-in function '%0': shift must be a constant from 0 to 31");
        diagnostics.Report(shift_expr->getExprLoc(), error) << name;
        return Result::nwNode(WN_Intconst(TY_mtype(type), 0), type);
      }
    }
    return GenerateIntrinsic(expr, retv ? type : MTYPE_To_TY(MTYPE_V),
                             builtin.intrinsic, FALSE, retv);
  }
  return Result::nwNone();
}

// The RISC-V GNU argument record stores the original stack pointer, then
// a0-a7 in XLEN-sized slots. The double-float ABI aligns fa0-fa7 to eight
// bytes and uses eight-byte slots independently of XLEN.
// Construct ordinary WHIRL arguments and a temporary stack copy. The shared
// call lowerer assigns each bank, and the usual frame restores the stack.
// A used result is stored in the ABI-specific automatic capsule before
// restoring the stack. No source function signature is assumed.
Result
WhirlExprBuilder::Convert_RV64_Apply(const CallExpr *expr, BOOL retv)
{
  const SRCPOS position = SetSrcPos(getLocation(expr));
  const TY_IDX pointer_ty = _builder->TB().ConvertType(expr->getType());
  const INT word_size = Pointer_Size;
  const TYPE_ID word_mtype = Is_Target_32bit() ? MTYPE_U4 : MTYPE_U8;
  const TY_IDX word_ty = MTYPE_To_TY(word_mtype);
  const TY_IDX real_ty = MTYPE_To_TY(MTYPE_F8);
  const bool hard_float = RISCV_Hard_Float_ABI();
  const INT integer_count = MAX_NUMBER_OF_INT_REGISTER_PARAMETERS;
  const INT fp_count = hard_float ? MAX_NUMBER_OF_FLOAT_REGISTER_PARAMETERS : 0;
  const INT count = integer_count + fp_count;
  const INT fp_base = (word_size * (1 + integer_count) + 7) & ~7;

  WN *block = WhirlBlockUtil::nwBlock();
  auto append = [&](WN *wn) {
    WN_Set_Linenum(wn, position);
    WN_INSERT_BlockLast(block, wn);
  };
  auto capture = [&](WN *value, TY_IDX ty, const char *name) {
    WN *store = WGEN_StidTemp(ty, value, name);
    append(store);
    return WN_Ldid(TY_mtype(ty), WN_offset(store), WN_st(store), ty);
  };
  WN *callee = capture(ConvertToNode(expr->getArg(0)), pointer_ty, ".apply.callee");
  WN *args = capture(ConvertToNode(expr->getArg(1)), pointer_ty, ".apply.args");
  WN *size = capture(ConvertToNode(expr->getArg(2)), word_ty, ".apply.size");

  // Allocate the outgoing stack copy using the same ALLOCA/DEALLOCA
  // protocol used by variable-sized objects and the older APPLY lowering.
  Set_PU_has_alloca(Get_Current_PU());
  WN *saved_sp = capture(WN_CreateAlloca(WN_Intconst(MTYPE_I4, 0)),
                         pointer_ty, ".apply.sp");
  WN *allocation = capture(WN_CreateAlloca(WN_COPY_Tree(size)),
                           pointer_ty, ".apply.stack");
  WN *incoming = WN_Iload(Pointer_Mtype, 0, pointer_ty, WN_COPY_Tree(args));
  TY_IDX byte_ptr = Make_Pointer_Type(MTYPE_To_TY(MTYPE_U1));
  WN *bytes = WN_CreateMload(0, byte_ptr, incoming, WN_COPY_Tree(size));
  append(WN_CreateMstore(0, byte_ptr, bytes,
                         WN_LdidPreg(Pointer_Mtype, Stack_Pointer_Preg_Offset),
                         size));

  // A fixed prototype models the two independent physical argument banks.
  // The stack operands were copied above because their count is dynamic.
  TY_IDX signature;
  TY_Init(New_TY(signature), 0, KIND_FUNCTION, MTYPE_UNKNOWN, STR_IDX_ZERO);
  Set_TY_align(signature, 1);
  Set_TY_has_prototype(signature);
  TYLIST_IDX list;
  Set_TYLIST_type(New_TYLIST(list), MTYPE_To_TY(MTYPE_V));
  Set_TY_tylist(signature, list);
  for (INT i = 0; i < count; ++i)
    Set_TYLIST_type(New_TYLIST(list), i < integer_count ? word_ty : real_ty);
  Set_TYLIST_type(New_TYLIST(list), 0);
  WN *call = WN_Icall(MTYPE_V, MTYPE_V, count + 1, signature);
  WN_Set_Call_Default_Flags(call);
  for (INT i = 0; i < count; ++i) {
    const TY_IDX ty = i < integer_count ? word_ty : real_ty;
    const INT offset = i < integer_count ? word_size * (1 + i) :
                       fp_base + 8 * (i - integer_count);
    WN *value = WN_Iload(TY_mtype(ty), offset, ty, WN_COPY_Tree(args));
    WN_kid(call, i) = WGEN_CreateParm(TY_mtype(ty), value, ty);
  }
  WN_Delete(args);
  WN_kid(call, count) = callee;
  append(call);

  ST *result = NULL;
  if (retv) {
    TY_IDX record;
    // GCC RV32 stores a0 and, for ILP32D, fa0 at offset eight.
    // Preserve the established RV64 result capsule for existing callers.
    const INT integer_results = Is_Target_32bit() ? 1 : 2;
    const INT fp_results = hard_float ? integer_results : 0;
    const INT fp_result_base = (integer_results * word_size + 7) & ~7;
    const INT result_size = fp_results ? fp_result_base + 8 * fp_results :
                            integer_results * word_size;
    TY_Init(New_TY(record), result_size, KIND_STRUCT, MTYPE_M, Save_Str(".apply.result"));
    Set_TY_align(record, hard_float ? 8 : word_size);
    result = Create_tmp_sym(record, ".apply.result", position);
    Set_ST_addr_saved(result);
    // Read the dedicated return PREGs before any further call.
    for (INT i = 0; i < integer_results + fp_results; ++i) {
      const TY_IDX ty = i < integer_results ? word_ty : real_ty;
      const PREG_NUM preg = i < integer_results ? First_Int_Preg_Return_Offset + i :
                                   First_Float_Preg_Return_Offset + i - integer_results;
      const INT offset = i < integer_results ? word_size * i :
                         fp_result_base + 8 * (i - integer_results);
      append(WN_Stid(TY_mtype(ty), offset, result, ty,
                     WN_LdidPreg(TY_mtype(ty), preg)));
    }
  }
  WN *restore = WN_CreateDealloca(2);
  WN_kid0(restore) = saved_sp;
  WN_kid1(restore) = allocation;
  append(restore);
  WhirlBlockUtil::popCurrentBlock();
  if (!retv)
    return Result::nwNode(block, pointer_ty);
  return Result::nwNode(WGEN_CreateComma(Pointer_Mtype, block,
                        WN_Lda(Pointer_Mtype, 0, result)), pointer_ty);
}

// Map reserved GNU/RISC-V spellings to ordinary WHIRL calls, conversions
// or typed intrinsic OPs. The historical integer prefetch spelling returns
// zero because the native prefetch instruction has no value.
Result
WhirlExprBuilder::Convert_RV64_Compatibility_Builtin(const CallExpr *expr,
                                           const FunctionDecl *decl, BOOL retv)
{
  const llvm::StringRef name = decl->getName();
  // Like a cache operation, the spin hint must reach shared intrinsic
  // expansion even for a discarded void expression on the base ISA.
  if (name == "__builtin_riscv_pause" && expr->getNumArgs() == 0)
    return GenerateIntrinsic(expr, MTYPE_To_TY(MTYPE_V), INTRN_RISCV_PAUSE, FALSE, FALSE);
  if (name == "__builtin_apply")
    return Convert_RV64_Apply(expr, retv);
  Result corev = Convert_CORE_V_Builtin(expr, decl, retv);
  if (corev.isNode()) return corev;
  if (name == "__builtin_iround" || name == "__builtin_iroundf") {
    // NINT is the existing high-level ties-away operation. Its value
    // operand is the same form constructed by the Fortran frontend.
    const INTRINSIC intrinsic = name == "__builtin_iroundf" ?
                                INTRN_I4F4NINT : INTRN_I4F8IDNINT;
    const TY_IDX type = _builder->TB().ConvertType(expr->getType());
    return GenerateIntrinsic(expr, type, intrinsic, TRUE, retv);
  }
  OPERATOR rounding = OPERATOR_UNKNOWN;
  if (name == "__builtin_iceil" || name == "__builtin_iceilf" ||
      name == "__builtin_lceil" || name == "__builtin_lceilf" ||
      name == "__builtin_llceil" || name == "__builtin_llceilf") {
    rounding = OPR_CEIL;
  } else if (name == "__builtin_ifloor" || name == "__builtin_ifloorf" ||
             name == "__builtin_lfloor" || name == "__builtin_lfloorf" ||
             name == "__builtin_llfloor" || name == "__builtin_llfloorf") {
    rounding = OPR_FLOOR;
  } else if (name == "__builtin_irint" || name == "__builtin_irintf") {
    // The current FP rounding mode is part of rint semantics.
    rounding = OPR_CVT;
  }
  if (rounding != OPERATOR_UNKNOWN) {
    const TY_IDX type = _builder->TB().ConvertType(expr->getType());
    WN *value = ConvertToNode(expr->getArg(0));
    WN *rounded = WN_Create(rounding, TY_mtype(type), WN_rtype(value), 1);
    WN_kid0(rounded) = value;
    return Result::nwNode(rounded, type);
  }
  // Sema has already converted both operands to XLEN. The target OP
  // owns the element widths and the sign extension of packw.
  INTRINSIC pack = INTRINSIC_NONE;
  if (name == "__builtin_riscv_pack")
    pack = INTRN_RISCV_PACK;
  else if (name == "__builtin_riscv_packh")
    pack = INTRN_RISCV_PACKH;
  else if (name == "__builtin_riscv_packw")
    pack = INTRN_RISCV_PACKW;
  if (pack != INTRINSIC_NONE)
    return GenerateIntrinsic(expr, _builder->TB().ConvertType(expr->getType()), pack, TRUE, retv);

  INTRINSIC intrinsic = INTRINSIC_NONE;
  if (name == "__builtin_riscv_zicbom_cbo_clean")
    intrinsic = INTRN_RISCV_CBO_CLEAN;
  else if (name == "__builtin_riscv_zicbom_cbo_flush")
    intrinsic = INTRN_RISCV_CBO_FLUSH;
  else if (name == "__builtin_riscv_zicbom_cbo_inval")
    intrinsic = INTRN_RISCV_CBO_INVAL;
  else if (name == "__builtin_riscv_zicboz_cbo_zero")
    intrinsic = INTRN_RISCV_CBO_ZERO;
  else if (name == "__builtin_riscv_zicbop_cbo_prefetchi")
    intrinsic = INTRN_RISCV_PREFETCH_I;
  else
    return Result::nwNone();

  Result call = GenerateIntrinsic(expr, MTYPE_To_TY(MTYPE_V), intrinsic, FALSE, FALSE);
  if (intrinsic != INTRN_RISCV_PREFETCH_I || !retv)
    return call;

  WN *block = WN_CreateBlock();
  WN_INSERT_BlockLast(block, call.Node());
  return Result::nwNode(WGEN_CreateComma(MTYPE_I4, block, WN_Intconst(MTYPE_I4, 0)),
                        MTYPE_To_TY(MTYPE_I4));
}
#endif

// Share the five-operand strong CAS between explicit compare-exchange and
// implicit updates. The caller owns retry or writeback and must save the
// result before issuing another call. Each supplied tree is consumed once.
WN *
WhirlExprBuilder::Emit_Ordered_Cas(WN *block, INTRINSIC intrinsic, TY_IDX value_ty,
                                   WN *address, TY_IDX ptr_ty, WN *expected, WN *desired,
                                   WN *success_order, TY_IDX success_ty,
                                   WN *failure_order, TY_IDX failure_ty, SRCPOS position)
{
  const TYPE_ID mtype = TY_mtype(value_ty);
  const TYPE_ID reg = Mtype_comparison(mtype);
  WN *parms[] = {
    WGEN_CreateParm(WN_rtype(address), address, ptr_ty),
    WGEN_CreateParm(reg, expected, value_ty),
    WGEN_CreateParm(reg, desired, value_ty),
    WGEN_CreateParm(WN_rtype(success_order), success_order, success_ty),
    WGEN_CreateParm(WN_rtype(failure_order), failure_order, failure_ty)
  };
  WN *call = WN_Create_Intrinsic(OPR_INTRINSIC_CALL, reg, MTYPE_V,
                                 intrinsic, sizeof(parms) / sizeof(parms[0]), parms);
  WN_Set_Linenum(call, position);
  WN_INSERT_BlockLast(block, call);
  return WN_Ldid(mtype, -1, Return_Val_Preg, value_ty);
}

// Capture the arguments before dereferencing them. The value-returning CAS
// implements a strong comparison, so equality with the saved expected value
// determines success. The failure store uses the value from that same CAS.
Result
WhirlExprBuilder::Convert_Ordered_Compare_Exchange(const AtomicExpr *expr, TY_IDX ptr_ty,
                                                  INTRINSIC intrinsic, BOOL retv)
{
  const auto op = expr->getOp();
  const bool desired_by_address = op == AtomicExpr::AO__atomic_compare_exchange;
  const TY_IDX expected_ptr_ty = _builder->TB().ConvertType(expr->getVal1()->getType());
  const TY_IDX value_ty = TY_pointed(expected_ptr_ty);
  const TYPE_ID mtype = TY_mtype(value_ty);
  const TYPE_ID register_type = Mtype_comparison(mtype);
  const TY_IDX bool_ty = _builder->TB().ConvertType(expr->getType());
  const SRCPOS position = GetSrcPos();
  WN *block = WhirlBlockUtil::nwBlock();

  // Keep every reused operand in a PREG, including an LDID whose source
  // can change as a later argument is evaluated.
  auto save = [&](WN *value, TY_IDX type, const char *name) {
    WN *store = WGEN_StidTemp(type, value, name);
    WN_Set_Linenum(store, position);
    WN_INSERT_BlockLast(block, store);
    return WN_Ldid(TY_mtype(type), WN_offset(store), WN_st(store), type);
  };
  auto capture = [&](const Expr *operand, TY_IDX type, const char *name) {
    WN *value = ConvertToNode(operand);
    return WN_operator(value) == OPR_INTCONST ? value : save(value, type, name);
  };

  WN *address = capture(expr->getPtr(), ptr_ty, ".cas.address");
  WN *expected_address = capture(expr->getVal1(), expected_ptr_ty, ".cas.expected.address");
  const TY_IDX desired_ty = _builder->TB().ConvertType(expr->getVal2()->getType());
  WN *desired = capture(expr->getVal2(), desired_ty, ".cas.desired");
  if (desired_by_address || op == AtomicExpr::AO__atomic_compare_exchange_n) {
    WN *weak = ConvertToNode(expr->getWeak());
    if (WN_operator(weak) != OPR_INTCONST) {
      WN *effect = WN_CreateEval(weak);
      WN_Set_Linenum(effect, position);
      WN_INSERT_BlockLast(block, effect);
    }
  }
  const TY_IDX success_order_ty = _builder->TB().ConvertType(expr->getOrder()->getType());
  WN *success_order = capture(expr->getOrder(), success_order_ty, ".cas.success.order");
  const TY_IDX failure_order_ty = _builder->TB().ConvertType(expr->getOrderFail()->getType());
  WN *failure_order = capture(expr->getOrderFail(), failure_order_ty, ".cas.failure.order");

  WN *expected = save(WN_Iload(mtype, 0, value_ty, WN_COPY_Tree(expected_address)),
                      value_ty, ".cas.expected");
  if (desired_by_address) {
    const TY_IDX pointed_ty = TY_pointed(desired_ty);
    desired = WN_Iload(TY_mtype(pointed_ty), 0, pointed_ty, desired);
  }
  WN *result = Emit_Ordered_Cas(block, intrinsic, value_ty, address, ptr_ty,
                                WN_COPY_Tree(expected), desired, success_order,
                                success_order_ty, failure_order, failure_order_ty, position);
  WN *observed = save(result, value_ty, ".cas.observed");
  WN *success = WN_EQ(register_type, expected, WN_COPY_Tree(observed));
  if (retv)
    success = save(success, bool_ty, ".cas.success");
  WN *failure = WN_CreateBlock();
  WN *writeback = WN_Istore(mtype, 0, expected_ptr_ty, expected_address, observed);
  WN_Set_Linenum(writeback, position);
  WN_INSERT_BlockLast(failure, writeback);
  WN *condition = retv ? WN_COPY_Tree(success) : success;
  WN *branch = WN_CreateIf(Handle_cond_wn(condition), WN_CreateBlock(), failure);
  WN_Set_Linenum(branch, position);
  WN_INSERT_BlockLast(block, branch);
  WhirlBlockUtil::popCurrentBlock();
  if (!retv)
    return Result::nwNode(block, bool_ty);
  return Result::nwNode(WGEN_CreateComma(WN_rtype(success), block, success), bool_ty);
}

// Translate Clang atomic expressions into their WHIRL forms. The RV64 mapper
// stages ordered integer compare-exchange for mapped-WHIRL inspection.
// Scalar-value stores and GNU stores through a value address use separate IDs.
// RV64 diagnoses unsupported source widths before converting to a WHIRL type.
Result
WhirlExprBuilder::ConvertAtomicExpr(const AtomicExpr *expr, BOOL retv) {
  TRACE_FUNC();
  QualType AtomicTy = expr->getPtr()->getType()->getPointeeType();
  QualType MemTy = AtomicTy;
  if (const AtomicType *AT = AtomicTy->getAs<AtomicType>())
     MemTy = AT->getValueType();
  QualType atomic_ty = expr->getPtr()->getType()->getPointeeType();
  QualType mem_ty = atomic_ty;
  if (const AtomicType *type = atomic_ty->getAs<AtomicType>())
    mem_ty = type->getValueType();
#ifdef TARG_RISCV64
  if (_builder->Context()->getTypeSize(mem_ty) > 64) {
    llvm::report_fatal_error("RISC-V clang2whirl does not support atomic objects wider than 64 bits",
                            /*gen_crash_diag=*/false);
  }
#endif

  //WN *val1, *val2, *dest, *order_fail, *is_weak;
  //WN *ptr = ConvertExpr(expr->getPtr()).node();
  TY_IDX ptr_ty = _builder->TB().ConvertType(expr->getPtr()->getType());
  Is_True(TY_kind(ptr_ty) == KIND_POINTER, ("not ptr type"));
  TY_IDX elm_ty = TY_pointed(ptr_ty);

#ifdef TARG_RISCV64
  // RV64 can inspect the ordered form and diagnoses it at CG admission.
  // Enable it on another build target when its CG handles the ordered form.
  switch (expr->getOp()) {
  case AtomicExpr::AO__c11_atomic_compare_exchange_strong:
  case AtomicExpr::AO__c11_atomic_compare_exchange_weak:
  case AtomicExpr::AO__atomic_compare_exchange:
  case AtomicExpr::AO__atomic_compare_exchange_n:
    if (mem_ty->isIntegralOrEnumerationType()) {
      switch (TY_size(elm_ty)) {
      case 1: return Convert_Ordered_Compare_Exchange(expr, ptr_ty, INTRN_COMPARE_AND_SWAP_I1, retv);
      case 2: return Convert_Ordered_Compare_Exchange(expr, ptr_ty, INTRN_COMPARE_AND_SWAP_I2, retv);
      case 4: return Convert_Ordered_Compare_Exchange(expr, ptr_ty, INTRN_COMPARE_AND_SWAP_I4, retv);
      case 8: return Convert_Ordered_Compare_Exchange(expr, ptr_ty, INTRN_COMPARE_AND_SWAP_I8, retv);
      }
    }
    break;
  default:
    break;
  }
#endif

  if (expr->getOp() == AtomicExpr::AO__c11_atomic_init ||
      expr->getOp() == AtomicExpr::AO__opencl_atomic_init) {
    Result lhs = ConvertExpr(expr->getPtr());
    Result rhs = ConvertExpr(expr->getVal1());
    RV rv = GetRV(expr, retv);
    return EmitAssignNode(lhs, rhs, elm_ty, rv);
  }

  WN *order = ConvertToNode(expr->getOrder());
  TY_IDX order_ty = _builder->TB().ConvertType(expr->getOrder()->getType());
  WN *parm[8] = { NULL, NULL, NULL, NULL,
                  NULL, NULL, NULL, NULL };
  TY_IDX parm_ty[8] = { 0, 0, 0, 0, 0, 0, 0, 0 };
  parm[0] = ConvertToNode(expr->getPtr());
  parm_ty[0] = ptr_ty;

  std::string lib_call_name;
  INTRINSIC   iopc = INTRINSIC_NONE;
  BOOL        extra_iload = FALSE;   // if an extra iload is needed
  BOOL        intrinsic_op = FALSE;
  WN         *order_wn = NULL;
  UINT        parm_cnt = 0;
  switch (expr->getOp()) {
  case AtomicExpr::AO__c11_atomic_init:
  case AtomicExpr::AO__opencl_atomic_init:
    Is_True(false, ("Already handled above with EmitAtomicInit"));

  case AtomicExpr::AO__atomic_exchange:
  case AtomicExpr::AO__opencl_atomic_exchange:
    // atomic_exchange(*ptr, *val, *ret): *ret = xchg(ptr, *val)
    parm[1] = ConvertToNode(expr->getVal1());
    parm_ty[1] =  _builder->TB().ConvertType(expr->getVal1()->getType());
    parm[2] = ConvertToNode(expr->getVal2());
    parm_ty[2] =  _builder->TB().ConvertType(expr->getVal2()->getType());
    parm[3] = order;
    parm_ty[3] = order_ty;
    parm_cnt = 4;
    switch (TY_size(elm_ty)) {
    case 1:  iopc = INTRN_ATOM_XCHG_1;  break;
    case 2:  iopc = INTRN_ATOM_XCHG_2;  break;
    case 4:  iopc = INTRN_ATOM_XCHG_4;  break;
    case 8:  iopc = INTRN_ATOM_XCHG_8;  break;
    default:
      Is_True(FALSE, ("unsupported type %s", TY_name(elm_ty)));
    }
    break;

  case AtomicExpr::AO__c11_atomic_exchange:
  case AtomicExpr::AO__atomic_exchange_n:
    // ret = atomic_exchange_n(*ptr, val): ret = xchg(ptr, val)
    parm[1] = ConvertToNode(expr->getVal1());
    parm_ty[1] =  _builder->TB().ConvertType(expr->getVal1()->getType());
    parm[2] = order;
    parm_ty[2] = order_ty;
    parm_cnt = 3;
    // map to legacy LOCK_TEST_AND_SET_In
    switch (TY_size(elm_ty)) {
    case 1:  iopc = INTRN_LOCK_TEST_AND_SET_I1;  break;
    case 2:  iopc = INTRN_LOCK_TEST_AND_SET_I2;  break;
    case 4:  iopc = INTRN_LOCK_TEST_AND_SET_I4;  break;
    case 8:  iopc = INTRN_LOCK_TEST_AND_SET_I8;  break;
    default:
      Is_True(FALSE, ("unsupported mtype %d", TY_mtype(elm_ty)));
    }
    break;

  case AtomicExpr::AO__atomic_store:
  case AtomicExpr::AO__c11_atomic_store:
  case AtomicExpr::AO__opencl_atomic_store:
  case AtomicExpr::AO__atomic_store_n: {
    // GNU __atomic_store takes a value address. The C11 and OpenCL
    // builtins, like GNU __atomic_store_n, take the value itself.
    const bool by_value = expr->getOp() != AtomicExpr::AO__atomic_store;
    parm[1] = ConvertToNode(expr->getVal1());
    parm_ty[1] =  _builder->TB().ConvertType(expr->getVal1()->getType());
    parm[2] = order;
    parm_ty[2] = order_ty;
    parm_cnt = 3;
    switch (TY_size(elm_ty)) {
    case 1:
      iopc = by_value ? INTRN_ATOM_STORE_N_1 : INTRN_ATOM_STORE_1;
      break;
    case 2:
      iopc = by_value ? INTRN_ATOM_STORE_N_2 : INTRN_ATOM_STORE_2;
      break;
    case 4:
      iopc = by_value ? INTRN_ATOM_STORE_N_4 : INTRN_ATOM_STORE_4;
      break;
    case 8:
      iopc = by_value ? INTRN_ATOM_STORE_N_8 : INTRN_ATOM_STORE_8;
      break;
    default:
      Is_True(FALSE, ("unsupported type %s", TY_name(elm_ty)));
    }
    break;
  }

  case AtomicExpr::AO__atomic_load:
  case AtomicExpr::AO__opencl_atomic_load:
    // atomic_load(*ptr, *ret): *ret = *ptr
    parm[1] = ConvertToNode(expr->getVal1());
    parm_ty[1] =  _builder->TB().ConvertType(expr->getVal1()->getType());
    parm[2] = order;
    parm_ty[2] = order_ty;
    parm_cnt = 3;
    iopc = INTRN_ATOM_LOAD;
    break;

  case AtomicExpr::AO__c11_atomic_load:
  case AtomicExpr::AO__atomic_load_n:
    // ret = atomic_load(*ptr): ret = *ptr
    parm[1] = order;
    parm_ty[1] = order_ty;
    parm_cnt = 2;
    intrinsic_op = TRUE;
    iopc = INTRN_ATOM_LOAD_N;
    break;

  case AtomicExpr::AO__c11_atomic_fetch_add:
  case AtomicExpr::AO__opencl_atomic_fetch_add:
  case AtomicExpr::AO__atomic_fetch_add:
    switch (TY_mtype(elm_ty)) {
    case MTYPE_I1:
    case MTYPE_U1:  iopc = INTRN_FETCH_AND_ADD_I1;  break;
    case MTYPE_I2:
    case MTYPE_U2:  iopc = INTRN_FETCH_AND_ADD_I2;  break;
    case MTYPE_I4:
    case MTYPE_U4:  iopc = INTRN_FETCH_AND_ADD_I4;  break;
    case MTYPE_I8:
    case MTYPE_U8:  iopc = INTRN_FETCH_AND_ADD_I8;  break;
    case MTYPE_F4:  iopc = INTRN_FETCH_AND_ADD_F4;  break;
    case MTYPE_F8:  iopc = INTRN_FETCH_AND_ADD_F8;  break;
    default:
      Is_True(FALSE, ("TODO: not supported mtype"));
    }
    parm[1] = ConvertToNode(expr->getVal1());
    parm_ty[1] =  _builder->TB().ConvertType(expr->getVal1()->getType());
    parm[2] = order;
    parm_ty[2] = order_ty;
    parm_cnt = 3;
    break;

  case AtomicExpr::AO__atomic_add_fetch:
    switch (TY_mtype(elm_ty)) {
    case MTYPE_I1:
    case MTYPE_U1:  iopc = INTRN_ADD_AND_FETCH_I1;  break;
    case MTYPE_I2:
    case MTYPE_U2:  iopc = INTRN_ADD_AND_FETCH_I2;  break;
    case MTYPE_I4:
    case MTYPE_U4:  iopc = INTRN_ADD_AND_FETCH_I4;  break;
    case MTYPE_I8:
    case MTYPE_U8:  iopc = INTRN_ADD_AND_FETCH_I8;  break;
    case MTYPE_F4:  iopc = INTRN_ADD_AND_FETCH_F4;  break;
    case MTYPE_F8:  iopc = INTRN_ADD_AND_FETCH_F8;  break;
    default:
      Is_True(FALSE, ("TODO: not supported mtype"));
    }
    parm[1] = ConvertToNode(expr->getVal1());
    parm_ty[1] =  _builder->TB().ConvertType(expr->getVal1()->getType());
    parm[2] = order;
    parm_ty[2] = order_ty;
    parm_cnt = 3;
    break;

  case AtomicExpr::AO__c11_atomic_fetch_and:
  case AtomicExpr::AO__opencl_atomic_fetch_and:
  case AtomicExpr::AO__atomic_fetch_and:
    switch (TY_mtype(elm_ty)) {
    case MTYPE_I1:
    case MTYPE_U1:  iopc = INTRN_FETCH_AND_AND_I1;  break;
    case MTYPE_I2:
    case MTYPE_U2:  iopc = INTRN_FETCH_AND_AND_I2;  break;
    case MTYPE_I4:
    case MTYPE_U4:  iopc = INTRN_FETCH_AND_AND_I4;  break;
    case MTYPE_I8:
    case MTYPE_U8:  iopc = INTRN_FETCH_AND_AND_I8;  break;
    case MTYPE_F4:  iopc = INTRN_FETCH_AND_AND_F4;  break;
    case MTYPE_F8:  iopc = INTRN_FETCH_AND_AND_F8;  break;
    default:
      Is_True(FALSE, ("TODO: not supported mtype"));
    }
    parm[1] = ConvertToNode(expr->getVal1());
    parm_ty[1] =  _builder->TB().ConvertType(expr->getVal1()->getType());
    parm[2] = order;
    parm_ty[2] = order_ty;
    parm_cnt = 3;
    break;

  case AtomicExpr::AO__atomic_and_fetch:
    switch (TY_mtype(elm_ty)) {
    case MTYPE_I1:
    case MTYPE_U1:  iopc = INTRN_AND_AND_FETCH_I1;  break;
    case MTYPE_I2:
    case MTYPE_U2:  iopc = INTRN_AND_AND_FETCH_I2;  break;
    case MTYPE_I4:
    case MTYPE_U4:  iopc = INTRN_AND_AND_FETCH_I4;  break;
    case MTYPE_I8:
    case MTYPE_U8:  iopc = INTRN_AND_AND_FETCH_I8;  break;
    case MTYPE_F4:  iopc = INTRN_AND_AND_FETCH_F4;  break;
    case MTYPE_F8:  iopc = INTRN_AND_AND_FETCH_F8;  break;
    default:
      Is_True(FALSE, ("TODO: not supported mtype"));
    }
    parm[1] = ConvertToNode(expr->getVal1());
    parm_ty[1] =  _builder->TB().ConvertType(expr->getVal1()->getType());
    parm[2] = order;
    parm_ty[2] = order_ty;
    parm_cnt = 3;
    break;

  case AtomicExpr::AO__c11_atomic_fetch_or:
  case AtomicExpr::AO__opencl_atomic_fetch_or:
  case AtomicExpr::AO__atomic_fetch_or:
    switch (TY_mtype(elm_ty)) {
    case MTYPE_I1:
    case MTYPE_U1:  iopc = INTRN_FETCH_AND_OR_I1;  break;
    case MTYPE_I2:
    case MTYPE_U2:  iopc = INTRN_FETCH_AND_OR_I2;  break;
    case MTYPE_I4:
    case MTYPE_U4:  iopc = INTRN_FETCH_AND_OR_I4;  break;
    case MTYPE_I8:
    case MTYPE_U8:  iopc = INTRN_FETCH_AND_OR_I8;  break;
    case MTYPE_F4:  iopc = INTRN_FETCH_AND_OR_F4;  break;
    case MTYPE_F8:  iopc = INTRN_FETCH_AND_OR_F8;  break;
    default:
      Is_True(FALSE, ("TODO: not supported mtype"));
    }
    parm[1] = ConvertToNode(expr->getVal1());
    parm_ty[1] =  _builder->TB().ConvertType(expr->getVal1()->getType());
    parm[2] = order;
    parm_ty[2] = order_ty;
    parm_cnt = 3;
    break;

  case AtomicExpr::AO__atomic_or_fetch:
    switch (TY_mtype(elm_ty)) {
    case MTYPE_I1:
    case MTYPE_U1:  iopc = INTRN_OR_AND_FETCH_I1;  break;
    case MTYPE_I2:
    case MTYPE_U2:  iopc = INTRN_OR_AND_FETCH_I2;  break;
    case MTYPE_I4:
    case MTYPE_U4:  iopc = INTRN_OR_AND_FETCH_I4;  break;
    case MTYPE_I8:
    case MTYPE_U8:  iopc = INTRN_OR_AND_FETCH_I8;  break;
    case MTYPE_F4:  iopc = INTRN_OR_AND_FETCH_F4;  break;
    case MTYPE_F8:  iopc = INTRN_OR_AND_FETCH_F8;  break;
    default:
      Is_True(FALSE, ("TODO: not supported mtype"));
    }
    parm[1] = ConvertToNode(expr->getVal1());
    parm_ty[1] =  _builder->TB().ConvertType(expr->getVal1()->getType());
    parm[2] = order;
    parm_ty[2] = order_ty;
    parm_cnt = 3;
    break;

  case AtomicExpr::AO__c11_atomic_fetch_sub:
  case AtomicExpr::AO__opencl_atomic_fetch_sub:
  case AtomicExpr::AO__atomic_fetch_sub:
    switch (TY_mtype(elm_ty)) {
    case MTYPE_I1:
    case MTYPE_U1:  iopc = INTRN_FETCH_AND_SUB_I1;  break;
    case MTYPE_I2:
    case MTYPE_U2:  iopc = INTRN_FETCH_AND_SUB_I2;  break;
    case MTYPE_I4:
    case MTYPE_U4:  iopc = INTRN_FETCH_AND_SUB_I4;  break;
    case MTYPE_I8:
    case MTYPE_U8:  iopc = INTRN_FETCH_AND_SUB_I8;  break;
    case MTYPE_F4:  iopc = INTRN_FETCH_AND_SUB_F4;  break;
    case MTYPE_F8:  iopc = INTRN_FETCH_AND_SUB_F8;  break;
    default:
      Is_True(FALSE, ("TODO: not supported mtype"));
    }
    parm[1] = ConvertToNode(expr->getVal1());
    parm_ty[1] =  _builder->TB().ConvertType(expr->getVal1()->getType());
    parm[2] = order;
    parm_ty[2] = order_ty;
    parm_cnt = 3;
    break;

  case AtomicExpr::AO__atomic_sub_fetch:
    switch (TY_mtype(elm_ty)) {
    case MTYPE_I1:
    case MTYPE_U1:  iopc = INTRN_SUB_AND_FETCH_I1;  break;
    case MTYPE_I2:
    case MTYPE_U2:  iopc = INTRN_SUB_AND_FETCH_I2;  break;
    case MTYPE_I4:
    case MTYPE_U4:  iopc = INTRN_SUB_AND_FETCH_I4;  break;
    case MTYPE_I8:
    case MTYPE_U8:  iopc = INTRN_SUB_AND_FETCH_I8;  break;
    case MTYPE_F4:  iopc = INTRN_SUB_AND_FETCH_F4;  break;
    case MTYPE_F8:  iopc = INTRN_SUB_AND_FETCH_F8;  break;
    default:
      Is_True(FALSE, ("TODO: not supported mtype"));
    }
    parm[1] = ConvertToNode(expr->getVal1());
    parm_ty[1] =  _builder->TB().ConvertType(expr->getVal1()->getType());
    parm[2] = order;
    parm_ty[2] = order_ty;
    parm_cnt = 3;
    break;

  case AtomicExpr::AO__c11_atomic_fetch_xor:
  case AtomicExpr::AO__opencl_atomic_fetch_xor:
  case AtomicExpr::AO__atomic_fetch_xor:
    switch (TY_mtype(elm_ty)) {
    case MTYPE_I1:
    case MTYPE_U1:  iopc = INTRN_FETCH_AND_XOR_I1;  break;
    case MTYPE_I2:
    case MTYPE_U2:  iopc = INTRN_FETCH_AND_XOR_I2;  break;
    case MTYPE_I4:
    case MTYPE_U4:  iopc = INTRN_FETCH_AND_XOR_I4;  break;
    case MTYPE_I8:
    case MTYPE_U8:  iopc = INTRN_FETCH_AND_XOR_I8;  break;
    case MTYPE_F4:  iopc = INTRN_FETCH_AND_XOR_F4;  break;
    case MTYPE_F8:  iopc = INTRN_FETCH_AND_XOR_F8;  break;
    default:
      Is_True(FALSE, ("TODO: not supported mtype"));
    }
    parm[1] = ConvertToNode(expr->getVal1());
    parm_ty[1] =  _builder->TB().ConvertType(expr->getVal1()->getType());
    parm[2] = order;
    parm_ty[2] = order_ty;
    parm_cnt = 3;
    break;

  case AtomicExpr::AO__atomic_xor_fetch:
    switch (TY_mtype(elm_ty)) {
    case MTYPE_I1:
    case MTYPE_U1:  iopc = INTRN_XOR_AND_FETCH_I1;  break;
    case MTYPE_I2:
    case MTYPE_U2:  iopc = INTRN_XOR_AND_FETCH_I2;  break;
    case MTYPE_I4:
    case MTYPE_U4:  iopc = INTRN_XOR_AND_FETCH_I4;  break;
    case MTYPE_I8:
    case MTYPE_U8:  iopc = INTRN_XOR_AND_FETCH_I8;  break;
    case MTYPE_F4:  iopc = INTRN_XOR_AND_FETCH_F4;  break;
    case MTYPE_F8:  iopc = INTRN_XOR_AND_FETCH_F8;  break;
    default:
      Is_True(FALSE, ("TODO: not supported mtype"));
    }
    parm[1] = ConvertToNode(expr->getVal1());
    parm_ty[1] =  _builder->TB().ConvertType(expr->getVal1()->getType());
    parm[2] = order;
    parm_ty[2] = order_ty;
    parm_cnt = 3;
    break;

  case AtomicExpr::AO__c11_atomic_compare_exchange_strong:
  case AtomicExpr::AO__c11_atomic_compare_exchange_weak:
    // order is specified
    // TODO: check the constant value. 5 is _SEQ_CST
    order_wn = WN_Intconst(MTYPE_I4, 5);
    // fall throw
  case AtomicExpr::AO__opencl_atomic_compare_exchange_strong:
  case AtomicExpr::AO__opencl_atomic_compare_exchange_weak:
  case AtomicExpr::AO__atomic_compare_exchange:
    // bool atomic_compare_exchange(*ptr, *expected, *desired)
    // need an extra iload parm2
    extra_iload = TRUE;
    // fall through
  case AtomicExpr::AO__atomic_compare_exchange_n:
    // bool atomic_compare_exchange_n(*ptr, *expected, desired)
    // map to legacy INTRN_BOOL_COMPARE_AND_SWAP_In
    switch (TY_size(elm_ty)) {
    case 1:  iopc = INTRN_BOOL_COMPARE_AND_SWAP_I1;  break;
    case 2:  iopc = INTRN_BOOL_COMPARE_AND_SWAP_I2;  break;
    case 4:  iopc = INTRN_BOOL_COMPARE_AND_SWAP_I4;  break;
    case 8:  iopc = INTRN_BOOL_COMPARE_AND_SWAP_I8;  break;
    default:
      Is_True(FALSE, ("TODO: not supported mtype"));
    }
    // need an iload on parm1
    parm[1] = WN_Iload(Mtype_comparison(TY_mtype(elm_ty)), 0,
                       elm_ty, ConvertToNode(expr->getVal1()));
    parm_ty[1] = elm_ty;
    if (extra_iload)
      parm[2] = WN_Iload(Mtype_comparison(TY_mtype(elm_ty)), 0,
                         elm_ty, ConvertToNode(expr->getVal2()));
    else
      parm[2] = ConvertToNode(expr->getVal2());
    parm_ty[2] = elm_ty;
    parm[3] = order_wn ? order_wn : ConvertToNode(expr->getWeak());
    parm_ty[3] = order_wn ? order_ty : _builder->TB().ConvertType(expr->getWeak()->getType());
    parm[4] = order;
    parm_ty[4] = order_ty;
    parm[5] = ConvertToNode(expr->getOrderFail());
    parm_ty[5] = _builder->TB().ConvertType(expr->getOrderFail()->getType());
    parm_cnt = 6;
    break;

  case AtomicExpr::AO__opencl_atomic_fetch_min:
  case AtomicExpr::AO__atomic_fetch_min:
    switch (TY_mtype(elm_ty)) {
    case MTYPE_I4:
    case MTYPE_U4:  iopc = INTRN_FETCH_AND_MIN_I4;  break;
    case MTYPE_I8:
    case MTYPE_U8:  iopc = INTRN_FETCH_AND_MIN_I8;  break;
    case MTYPE_F4:  iopc = INTRN_FETCH_AND_MIN_F4;  break;
    case MTYPE_F8:  iopc = INTRN_FETCH_AND_MIN_F8;  break;
    case MTYPE_I1:
    case MTYPE_U1:
    case MTYPE_I2:
    case MTYPE_U2:
    default:
      Is_True(FALSE, ("TODO: not supported mtype"));
    }
    parm[1] = ConvertToNode(expr->getVal1());
    parm_ty[1] =  _builder->TB().ConvertType(expr->getVal1()->getType());
    parm[2] = order;
    parm_ty[2] =  order_ty;
    parm_cnt = 3;
    break;

  case AtomicExpr::AO__opencl_atomic_fetch_max:
  case AtomicExpr::AO__atomic_fetch_max:
    switch (TY_mtype(elm_ty)) {
    case MTYPE_I4:
    case MTYPE_U4:  iopc = INTRN_FETCH_AND_MAX_I4;  break;
    case MTYPE_I8:
    case MTYPE_U8:  iopc = INTRN_FETCH_AND_MAX_I8;  break;
    case MTYPE_F4:  iopc = INTRN_FETCH_AND_MAX_F4;  break;
    case MTYPE_F8:  iopc = INTRN_FETCH_AND_MAX_F8;  break;
    case MTYPE_I1:
    case MTYPE_U1:
    case MTYPE_I2:
    case MTYPE_U2:
    default:
      Is_True(FALSE, ("TODO: not supported mtype"));
    }
    parm[1] = ConvertToNode(expr->getVal1());
    parm_ty[1] =  _builder->TB().ConvertType(expr->getVal1()->getType());
    parm[2] = order;
    parm_ty[2] =  order_ty;
    parm_cnt = 3;
    break;

  case AtomicExpr::AO__atomic_fetch_nand:
    switch (TY_mtype(elm_ty)) {
    case MTYPE_I1:
    case MTYPE_U1:  iopc = INTRN_FETCH_AND_NAND_I1;  break;
    case MTYPE_I2:
    case MTYPE_U2:  iopc = INTRN_FETCH_AND_NAND_I2;  break;
    case MTYPE_I4:
    case MTYPE_U4:  iopc = INTRN_FETCH_AND_NAND_I4;  break;
    case MTYPE_I8:
    case MTYPE_U8:  iopc = INTRN_FETCH_AND_NAND_I8;  break;
    case MTYPE_F4:  iopc = INTRN_FETCH_AND_NAND_F4;  break;
    case MTYPE_F8:  iopc = INTRN_FETCH_AND_NAND_F8;  break;
    default:
      Is_True(FALSE, ("TODO: not supported mtype"));
    }
    parm[1] = ConvertToNode(expr->getVal1());
    parm_ty[1] =  _builder->TB().ConvertType(expr->getVal1()->getType());
    parm[2] = order;
    parm_ty[2] =  order_ty;
    parm_cnt = 3;
    break;

  case AtomicExpr::AO__atomic_nand_fetch:
    switch (TY_mtype(elm_ty)) {
    case MTYPE_I1:
    case MTYPE_U1:  iopc = INTRN_NAND_AND_FETCH_I1;  break;
    case MTYPE_I2:
    case MTYPE_U2:  iopc = INTRN_NAND_AND_FETCH_I2;  break;
    case MTYPE_I4:
    case MTYPE_U4:  iopc = INTRN_NAND_AND_FETCH_I4;  break;
    case MTYPE_I8:
    case MTYPE_U8:  iopc = INTRN_NAND_AND_FETCH_I8;  break;
    case MTYPE_F4:  iopc = INTRN_NAND_AND_FETCH_F4;  break;
    case MTYPE_F8:  iopc = INTRN_NAND_AND_FETCH_F8;  break;
    default:
      Is_True(FALSE, ("TODO: not supported mtype"));
    }
    parm[1] = ConvertToNode(expr->getVal1());
    parm_ty[1] =  _builder->TB().ConvertType(expr->getVal1()->getType());
    parm[2] = order;
    parm_ty[2] =  order_ty;
    parm_cnt = 3;
    break;
  }

  QualType val_ty = expr->getType().getUnqualifiedType();
  TY_IDX rtype_idx = _builder->TB().ConvertType(val_ty);

  // wrap parm with OPR_PARM
  for (UINT i = 0; i < parm_cnt; ++i) {
    Is_True(parm[i] != NULL, ("invalid parm"));
    parm[i] = WGEN_CreateParm(Mtype_comparison(WN_rtype(parm[i])),
                              parm[i], parm_ty[i]);
  }

  WN *call_wn = NULL;
  if (iopc != INTRINSIC_NONE) {
    if (intrinsic_op) {
      // generate op and return the OP directly
      call_wn = WN_Create_Intrinsic(OPR_INTRINSIC_OP,
                                    Mtype_comparison(TY_mtype(rtype_idx)),
                                    MTYPE_V,
                                    iopc, parm_cnt, parm);
      return Result::nwNode(call_wn, rtype_idx);
    }
    call_wn = WN_Create_Intrinsic(OPR_INTRINSIC_CALL,
                                  Mtype_comparison(TY_mtype(rtype_idx)),
                                  MTYPE_V,
                                  iopc, parm_cnt, parm);
  }
  else {
    Is_True(!lib_call_name.empty(), ("lib_call_name not set"));
    if (expr->isOpenCL()) {
      lib_call_name = "__opencl" +
                      StringRef(lib_call_name).drop_front(1).str();
    }

    // create pu type
    TY_IDX ty_idx;
    TY &func = New_TY(ty_idx);
    TY_Init(func, 0, KIND_FUNCTION, MTYPE_UNKNOWN, 0);
    Set_TY_align(ty_idx, 1);

    // set return type
    TYLIST tylist_idx;
    Set_TYLIST_type(New_TYLIST(tylist_idx), rtype_idx);
    Set_TY_tylist(ty_idx, tylist_idx);
    Set_TYLIST_type(New_TYLIST(tylist_idx), 0);

    // create pu info
    PU_IDX pu_idx;
    PU &pu = New_PU(pu_idx);
    TY_IDX pu_ty_idx = ty_idx;
    PU_Init(pu, pu_ty_idx, GLOBAL_SYMTAB + 1);
    ty_idx = (TY_IDX) pu_idx;
    ST *st = New_ST(GLOBAL_SYMTAB);
    ST_Init (st, Save_Str(lib_call_name.c_str()), CLASS_FUNC,
             SCLASS_TEXT, EXPORT_LOCAL, ty_idx);
    Set_ST_Srcpos(*st, GetSrcPos());

    call_wn = WN_Create(OPR_CALL, TY_mtype(rtype_idx), MTYPE_V, parm_cnt);
    WN_st_idx(call_wn) = ST_st_idx(st);

    for (UINT i = 0; i < parm_cnt; ++i) {
      Is_True(parm[i] != NULL && WN_operator(parm[i]) == OPR_PARM,
              ("invalid parm"));
      WN_kid(call_wn, i) = parm[i];
    }
  }
  return Atomic_Call_Result(call_wn, rtype_idx, retv && !val_ty->isVoidType(),
                            iopc != INTRINSIC_NONE);
}

// Keep call result transport uniform for the explicit and implicit forms.
Result
WhirlExprBuilder::Atomic_Call_Result(WN *call, TY_IDX value_ty, BOOL retv, BOOL save)
{
  Is_True(call != NULL, ("atomic call is missing"));
  WN_Set_Linenum(call, GetSrcPos());
  if (!retv)
    return Result::nwNode(call, value_ty);

  WN *block = WN_CreateBlock();
  WN_INSERT_BlockLast(block, call);
  const TYPE_ID type = TY_mtype(value_ty);
  WN *result = WN_Ldid(type, -1, Return_Val_Preg, value_ty);
  if (save) {
    WN *stid = WGEN_StidTemp(value_ty, result, "intrn.ret");
    WN_Set_Linenum(stid, GetSrcPos());
    WN_INSERT_BlockLast(block, stid);
    result = WN_Ldid(type, WN_offset(stid), WN_st(stid), value_ty);
  }
  return Result::nwNode(WGEN_CreateComma(WN_rtype(result), block, result), value_ty);
}

} // namespace wgen

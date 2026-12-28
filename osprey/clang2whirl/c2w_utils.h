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

#ifndef CLANG2WHIRL_UTILS_H
#define CLANG2WHIRL_UTILS_H

#include <assert.h>
#include <vector>

#include "open64decl.h"
#include "open64inc.h"

// forward clang declarations
#include "clangdecl.h"
#include "clanginc.h"
#include "c2w_result.h"

#define raw_assert(x) assert(x)

namespace wgen {

class NonCopyable {
protected:
  NonCopyable() {}

  ~NonCopyable() {}

private:
  NonCopyable(const NonCopyable &obj);

  NonCopyable &operator=(const NonCopyable &obj);
};

class WhirlBlockUtil {
private:
  static std::vector<WN *> blockVector;

public:
  static WN *nwBlock();
  
  static WN *getCurrentBlock();
  
  static void popCurrentBlock();
  
  static void pushBlock(WN *blk);
};

ST *Create_function(const char* name, TY_IDX ret_ty, ...);

ST *Create_function(const char* name, TY_IDX ret_ty, INT parm_cnt, TY_IDX *parm_ty);

// Create a fixed C++ runtime declaration in the current global scope.
// The caller owns the temporary argument list and supplies the first use site.
ST *Create_eh_function(const char *name, TY_IDX result, INT count,
                       TY_IDX *arguments, SRCPOS spos);

// Return an exact F4 value for a binary16 literal operand. Leave the output
// untouched when the AST requires a conversion with a rounding step.
bool C2W_Binary16_Literal_Operand(const clang::Expr *expr, float &value);

// Read a constant-producing half builtin without emitting a call. Return
// false without changing bits for other calls or nonconstant payloads.
bool C2W_Binary16_Builtin(const clang::CallExpr *call, UINT64 &bits);

// Recognize a binary16 literal or constant builtin with an optional sign.
bool C2W_Is_Binary16_Literal(const clang::Expr *expr);

#ifdef TARG_RISCV64
// Recognize only the reserved unary half prototypes provided for missing
// Clang builtins. The borrowed declaration is unchanged on either result.
bool C2W_Is_Half_Rounding_Prototype(const clang::FunctionDecl *decl);

// Classify Clang's scalar half min/max builtins without evaluating arguments.
// Other calls return OPERATOR_UNKNOWN and retain their ordinary ABI rules.
OPERATOR C2W_binary16_minmax(const clang::CallExpr *call);

// Identify library calls with a named half ABI. The visitor checks the
// arguments separately. Neither helper changes the borrowed AST.
bool C2W_Is_Binary16_Library_Call(const clang::CallExpr *call);

// Return the bits of an exact floating literal cast to __fp16.
// Leave bits untouched if this argument needs evaluation or rounding.
bool C2W_Binary16_Exact_Argument(const clang::Expr *arg, UINT64 &bits);

// Append a binary16 runtime conversion to the current block. The supplied
// half type describes the ABI carrier. Widening yields F4 and narrowing
// uses the original F4 or F8 input. The call owns the input expression.
WN *RV64_Emit_Binary16_Conversion(WN *argument, TY_IDX half_ty, bool widen, SRCPOS position);
#endif

ST *Create_tmp_sym(TY_IDX tyi, SRCPOS spos);

ST *Create_tmp_sym(TY_IDX tyi, const char *name, SRCPOS spos);

ST *Create_tmp_sym(TY_IDX tyi, STR_IDX strIdx, SRCPOS spos);

TY_IDX get_field_type(TY_IDX struct_type, UINT32 field_id);

FLD_HANDLE get_fld_and_offset(TY_IDX ty_idx, UINT32 field_id, UINT32& cur_field_id, UINT64& offset);

// Build exit registration. Only an existing TU thunk may omit its receiver.
WN *Emit_dtor_call(ST_IDX st_idx, ST *object = NULL);

// Create the guard before initializer calls snapshot the PU cleanup stack.
ST *Create_init_guard(STR_IDX guard_str_idx, SRCPOS spos);
// Return a detached abort call owned by the protected initializer.
WN *Guard_abort_action(ST *guard, SRCPOS spos);
// Consume the initializer and publish it on successful acquisition only.
WN *Emit_guarded_init(ST *guard, WN *ctor, ST_IDX dtor_st, ST *object, SRCPOS spos);

WN *Gen_null_const(TY_IDX ty_idx);

WN *Handle_cond_wn(WN *wn);

WN *Handle_expr_for_copy(WN *blk, WN *expr, TY_IDX ty, SRCPOS spos,
                         const char *name = NULL);

// create a temp (preg or real temp) and store val into it
WN *WGEN_StidTemp(TY_IDX ty, WN *val, const char *name = NULL);

// WGEN wrapper functions for WHIRL
WN *WGEN_CreateComma(TYPE_ID rtype, WN* blk, WN* ldid);
WN *WGEN_CreateCselect(TYPE_ID rtype, WN *cond, WN *twn, WN *fwn);
WN *WGEN_CreateParm(TYPE_ID rtype, WN *parm, TY_IDX ty);
WN *WGEN_CreateReturn(SRCPOS spos);

INTRINSIC FindCXXStdIntrinsic(const char *fname);
long double convertToLongDouble(const llvm::APFloat val);
TCON_IDX createTconFromValue(TY_IDX ty_idx, long double value);
TCON_IDX Convert_float_to_tcon(TY_IDX ty_idx, const llvm::APFloat init);
TCON_IDX Convert_complex_float_to_tcon(TY_IDX ty_idx, const llvm::APFloat real, const llvm::APFloat imag);
TCON_IDX Convert_string_to_tcon(const clang::StringLiteral *expr, TY_IDX ty_idx);
TCON_IDX Gen_complex_tcon(TY_IDX ty_idx, UINT64 real_val, long double imagin_val);
TCON_IDX Convert_imaginary_to_tcon(const clang::ImaginaryLiteral *expr, Result elem, TY_IDX ty_idx);
#define CALL_REGION_STACK_MARK ((WN*)1)
bool Check_call_region();
bool Check_wn_from_call_region(WN *wn);
void Mark_call_region(WN *wn);
void Unmark_call_region();
void Clear_call_region();
void GenMstoreForString(WN *addr, WN *value, TY_IDX ty, UINT len, UINT off, SRCPOS spos);
void AddBitfieldInitvForTree(INT64 val, FLD_HANDLE fld, INITV_IDX &last_initv, UINT64 &bytes);
void PushCurrentEntryWN(WN *wn);
void PopCurrentEntryWN();
WN *CurrentEntryWN(void);
} // namespace wgen


#endif /* CLANG2WHIRL_UTILS_H */

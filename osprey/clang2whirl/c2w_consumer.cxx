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

#include "c2w_consumer.h"
#include "c2w_tracer.h"
#include "c2w_utils.h"
#include "clang/Basic/Diagnostic.h"
#include "clang/Frontend/ASTConsumers.h"
#ifdef TARG_RISCV64
#include "clang/AST/ParentMap.h"
#include "clang/AST/RecursiveASTVisitor.h"
#include <memory>
#include "clang/Basic/TargetInfo.h"
#if LLVM_VERSION_MAJOR >= 19
#include "clang/Basic/TargetBuiltins.h"
#include "clang/Basic/DiagnosticSema.h"
#include "c2w_rvv_check.h"
#endif
#endif

namespace wgen {

#ifdef TARG_RISCV64
#if LLVM_VERSION_MAJOR >= 23
// Clang discards invalid interrupt signatures and the GCC user mode before
// AST consumers run. Observe its typed diagnostics while parsing this TU.
// Other targets and unrelated warnings retain the original diagnostic client.
class RISCV_INTERRUPT_DIAGNOSTICS : public clang::ForwardingDiagnosticConsumer {
  DiagnosticsEngine &_diags;
  std::unique_ptr<DiagnosticConsumer> _owner;
  DiagnosticConsumer *_client;
  SmallVector<SourceLocation, 4> _users;
  bool _quiet_attribute;
  SmallVector<std::pair<SourceLocation, bool>, 4> _invalid;

public:
  // Borrow the engine for this consumer's lifetime, retaining client ownership.
  explicit RISCV_INTERRUPT_DIAGNOSTICS(DiagnosticsEngine &diags)
    : ForwardingDiagnosticConsumer(*diags.getClient()), _diags(diags),
      _owner(diags.takeClient()), _client(diags.getClient()) {
    // These are ABI facts even under -w. Keep Clang's typed events visible
    // to this adapter when it would otherwise discard the diagnostic.
    _quiet_attribute = diags.isIgnored(diag::warn_attribute_type_not_supported, SourceLocation());
    for (unsigned id : {diag::warn_attribute_type_not_supported,
                        diag::warn_interrupt_signal_attribute_invalid}) {
      if (diags.isIgnored(id, SourceLocation()))
        diags.setSeverity(id, diag::Severity::Remark, SourceLocation());
    }
    _diags.setClient(this, false);
  }

  // Return the original client before Clang ends source processing.
  ~RISCV_INTERRUPT_DIAGNOSTICS() override {
    _diags.setClient(_client, _owner.release() != nullptr);
  }

  // Capture only RISC-V interrupt facts that have no corresponding AST node.
  void HandleDiagnostic(DiagnosticsEngine::Level level, const Diagnostic &info) override {
    if (info.getID() == diag::warn_interrupt_signal_attribute_invalid &&
        info.getRawArg(0) == 2 && info.getRawArg(1) == 0) {
      _invalid.emplace_back(info.getLocation(), info.getRawArg(2) != 0);
      return;
    }
    if (info.getID() == diag::warn_attribute_type_not_supported &&
        info.getArgKind(0) == DiagnosticsEngine::ak_attr_info &&
        info.getArgKind(1) == DiagnosticsEngine::ak_std_string) {
      const auto *attr = reinterpret_cast<const AttributeCommonInfo *>(info.getRawArg(0));
      if (attr->getAttrName()->getName() == "interrupt" &&
          info.getArgStdStr(1) == "\"user\"") {
        _users.push_back(info.getLocation());
        return;
      }
    }
    if (_quiet_attribute && info.getID() == diag::warn_attribute_type_not_supported &&
        level == DiagnosticsEngine::Remark)
      return;
    ForwardingDiagnosticConsumer::HandleDiagnostic(level, info);
  }

  // Validate redeclarations before lowering. An empty implicit mode list is
  // reserved for GCC user mode. Clang supplies machine for a bare interrupt.
  void Check(FunctionDecl *fn) {
    for (auto invalid : _invalid) {
      unsigned id = _diags.getCustomDiagID(DiagnosticsEngine::Error,
          "'interrupt' function %select{cannot have arguments|cannot return a value}0");
      _diags.Report(invalid.first, id) << unsigned(invalid.second);
    }
    _invalid.clear();
    SourceManager &sm = _diags.getSourceManager();
    for (auto loc : _users) {
      if (sm.isPointWithin(loc, fn->getBeginLoc(), fn->getEndLoc())) {
        fn->addAttr(RISCVInterruptAttr::CreateImplicit(fn->getASTContext(), nullptr, 0,
                                                       SourceRange(loc)));
      }
    }
    _users.clear();
    const RISCVInterruptAttr *mode = nullptr;
    for (const FunctionDecl *decl : fn->redecls()) {
      for (const auto *attr : decl->specific_attrs<RISCVInterruptAttr>()) {
        if (mode && !std::equal(attr->interrupt_begin(), attr->interrupt_end(),
                                mode->interrupt_begin(), mode->interrupt_end())) {
          _diags.Report(fn->getLocation(), _diags.getCustomDiagID(DiagnosticsEngine::Error,
              "'interrupt' function cannot have different interrupt type"));
          return;
        }
        mode = attr;
      }
    }
    if (!mode) return;
    if (!fn->getReturnType()->isVoidType() || fn->getNumParams() || fn->isVariadic()) {
      _diags.Report(fn->getLocation(), _diags.getCustomDiagID(DiagnosticsEngine::Error,
          "interrupt handler requires a void result and no arguments"));
    }
    if (fn->hasAttr<NakedAttr>()) {
      _diags.Report(fn->getLocation(), _diags.getCustomDiagID(DiagnosticsEngine::Error,
          "function attributes 'interrupt' and 'naked' are mutually exclusive"));
    }
    if (mode->interrupt_size() > 1 ||
        (mode->interrupt_size() && *mode->interrupt_begin() != RISCVInterruptAttr::machine &&
         *mode->interrupt_begin() != RISCVInterruptAttr::supervisor)) {
      _diags.Report(fn->getLocation(), _diags.getCustomDiagID(DiagnosticsEngine::Error,
          "unsupported RISC-V interrupt mode"));
    }
  }
};
#endif

// The frontend alias has a prototype for Sema but no linkable function.
// Diagnose function-value uses while keeping direct builtin calls legal.
class RV32_EVENT_LOAD_CHECKER : public RecursiveASTVisitor<RV32_EVENT_LOAD_CHECKER> {
  DiagnosticsEngine &_diags;

  static bool Is_event_load(const FunctionDecl *decl) {
    return decl && decl->getIdentifier() &&
           (decl->getName() == "__open64_corev_elw_elw" ||
            decl->getName() == "__builtin_riscv_cv_elw_elw");
  }

public:
  explicit RV32_EVENT_LOAD_CHECKER(DiagnosticsEngine &diags) : _diags(diags) {}

  bool shouldVisitTemplateInstantiations() const { return true; }

  bool TraverseCallExpr(CallExpr *expr) {
    if (!Is_event_load(expr->getDirectCallee()))
      return RecursiveASTVisitor<RV32_EVENT_LOAD_CHECKER>::TraverseCallExpr(expr);
    // The direct callee is legal. Its arguments can still take function addresses.
    for (Expr *arg : expr->arguments()) {
      if (!TraverseStmt(arg)) return false;
    }
    return true;
  }

  bool VisitDeclRefExpr(DeclRefExpr *expr) {
    if (!Is_event_load(dyn_cast<FunctionDecl>(expr->getDecl()))) return true;
    const unsigned id = _diags.getCustomDiagID(DiagnosticsEngine::Error,
        "builtin '__builtin_riscv_cv_elw_elw' must be directly called");
    _diags.Report(expr->getExprLoc(), id);
    return false;
  }
};

// Admit two-byte binary16 globals and the supported register-only signatures
// before WHIRL construction. LP64 and LP64D use different ABI carriers.
class RV64_FLOAT16_CHECKER : public RecursiveASTVisitor<RV64_FLOAT16_CHECKER> {
  DiagnosticsEngine &_diags;
  ASTContext &_context;
  bool _allow_abi;
  bool _allow_half_store = false;
  bool _variadic_scalar_body = false;
  const FunctionDecl *_half_result_function = nullptr;
  Stmt *_half_body = nullptr;
  std::unique_ptr<ParentMap> _half_parents;

  // Stop at the first binary16 use outside the supported storage and ABI paths.
  bool Reject(SourceLocation location) {
    const unsigned id = _diags.getCustomDiagID(
        DiagnosticsEngine::Error,
        "RISC-V clang2whirl supports _Float16 only for standalone globals and "
        "LP64 or LP64D register arguments and returns in scalar leaf or forwarding functions");
    _diags.Report(location, id);
    return false;
  }

  // Check the canonical element type without treating a pointer as a
  // by-value complex object.
  static bool
  Is_complex_binary16(QualType type)
  {
    const auto *complex = type->getAs<ComplexType>();
    return complex && complex->getElementType()->isFloat16Type();
  }

  // A record can use binary16 object storage without having a by-value ABI
  // representation. Find half fields before admitting an aggregate boundary.
  bool
  Has_half_fields(QualType type) const
  {
    type = _context.getBaseElementType(type);
    const auto *record = type->getAs<RecordType>();
    if (!record)
      return false;
    const RecordDecl *definition = record->getDecl()->getDefinition();
    if (!definition)
      return false;
    for (const FieldDecl *field : definition->fields()) {
      QualType member = _context.getBaseElementType(field->getType());
      if (member->isFloat16Type() || Is_complex_binary16(member) || Has_half_fields(member))
        return true;
    }
    if (const auto *cxx = dyn_cast<CXXRecordDecl>(definition)) {
      for (const CXXBaseSpecifier &base : cxx->bases())
        if (Has_half_fields(base.getType()))
          return true;
    }
    return false;
  }

  // Report the unsupported complex operation before constructing WHIRL.
  bool
  Reject_complex(SourceLocation location, bool call_boundary)
  {
    const unsigned id = _diags.getCustomDiagID(DiagnosticsEngine::Error,
        "RISC-V clang2whirl does not support %select{executable complex binary16 expressions|"
        "by-value complex binary16 arguments or results}0");
    _diags.Report(location, id) << call_boundary;
    return false;
  }

  // Validate the named scalar operands of a free function. A visible C
  // definition with a half result uses the same register, restrict and
  // noinline checks as a function that stores its result. C++ linkage
  // affects the symbol name. The scalar register ABI is the same. A C
  // zero-formal definition can use the return ABI without describing calls
  // made through a non-prototype function type.
  bool
  Is_abi_function(const FunctionDecl *decl, bool definition = false) const
  {
    if (_allow_abi && decl->getReturnType()->isFloat16Type() &&
        !decl->getASTContext().getLangOpts().CPlusPlus && Is_half_storage_function(decl))
      return true;
    const auto *function_type = decl->getType()->castAs<clang::FunctionType>();
    const auto *proto = dyn_cast<FunctionProtoType>(function_type);
    const bool no_formal_definition = definition &&
                                      !decl->getASTContext().getLangOpts().CPlusPlus &&
                                      decl->doesThisDeclarationHaveABody() && decl->getNumParams() == 0;
    if (!_allow_abi || (!proto && !no_formal_definition) || function_type->getCallConv() != CC_C ||
        decl->getStorageClass() == SC_Static || decl->hasAttrs() || isa<CXXMethodDecl>(decl) ||
        decl->getTemplatedKind() != FunctionDecl::TK_NonTemplate ||
        (!decl->getReturnType()->isFloat16Type() &&
         !(proto && proto->isVariadic() &&
           (decl->getReturnType()->isVoidType() || Is_linear_arg(decl->getReturnType())))))
      return false;

    return Has_register_formals(decl, false);
  }

  // Count the existing scalar ABI carriers. A restricted pointer in a
  // storage function occupies the same slot as an unqualified pointer.
  // Strip restrict only on the local copy used for validation.
  bool
  Has_register_formals(const FunctionDecl *decl, bool allow_restrict) const
  {
    unsigned fp_count = 0, int_count = 0;
    for (const ParmVarDecl *parm : decl->parameters()) {
      QualType type = parm->getType();
      if (allow_restrict && type->isPointerType())
        type.removeLocalRestrict();
      if (type.hasQualifiers() || parm->hasDefaultArg())
        return false;
      type = type.getCanonicalType().getUnqualifiedType();
      if (type->isFloat16Type() || type->isSpecificBuiltinType(BuiltinType::Float) ||
          type->isSpecificBuiltinType(BuiltinType::Double)) {
        ++fp_count;
      } else if ((type->isIntegerType() && _context.getTypeSize(type) <= 64) ||
                 type->isPointerType()) {
        ++int_count;
      } else {
        return false;
      }
    }
    if (decl->getASTContext().getTargetInfo().getABI() == "lp64")
      return fp_count + int_count <= 8;
    return fp_count <= 8 && int_count <= 8;
  }

  // Recover an unchanged incoming value after parentheses and lvalue conversion.
  const ParmVarDecl *
  Read_parameter(const Expr *expr) const
  {
    expr = expr->IgnoreParens();
    if (const auto *cast = dyn_cast<ImplicitCastExpr>(expr)) {
      if (cast->getCastKind() != CK_LValueToRValue)
        return nullptr;
      expr = cast->getSubExpr()->IgnoreParens();
    }
    const auto *ref = dyn_cast<DeclRefExpr>(expr);
    return ref ? dyn_cast<ParmVarDecl>(ref->getDecl()) : nullptr;
  }

  // Admit only scalar va_arg types that fit in one integer argument slot.
  bool
  Is_linear_arg(QualType type) const
  {
    return (type->isIntegerType() && _context.getTypeSize(type) <= 64) ||
           type->isPointerType() || type->isFloat16Type() ||
           type->isSpecificBuiltinType(BuiltinType::Double);
  }

  // The call mapper transports the exact bits of an admitted half operand.
  bool
  Check_half_argument(Expr *expr)
  {
    if (Check_half_storage_read(expr) || Read_parameter(expr))
      return true;
    if (auto *argument = dyn_cast<VAArgExpr>(expr->IgnoreParens()))
      return TraverseStmt(argument->getSubExpr());
    return C2W_Is_Binary16_Literal(expr);
  }

  // Validate the argument list of a prototyped scalar variadic half call.
  bool
  Check_variadic_call(CallExpr *expr)
  {
    const FunctionDecl *callee = expr->getDirectCallee();
    if (!callee || !callee->isVariadic() || !Is_abi_function(callee))
      return false;
    for (unsigned i = 0; i < expr->getNumArgs(); ++i) {
      Expr *value = expr->getArg(i);
      if (i >= callee->getNumParams() && !Is_linear_arg(value->getType()))
        return false;
      if (value->getType()->isFloat16Type()) {
        if (!Check_half_argument(value))
          return false;
      } else if (!TraverseStmt(value)) {
        return false;
      }
    }
    return true;
  }

  // A named half argument must fit the same register bank at both ends.
  // Require a visible definition except for the typed half libm fallbacks.
  // Check the same calling convention and register limits for both.
  bool
  Is_half_storage_function(const FunctionDecl *fn) const
  {
    if (!fn || (!fn->doesThisDeclarationHaveABody() && !C2W_Is_Half_Rounding_Prototype(fn)) ||
        !fn->hasPrototype() ||
        fn->isVariadic() || fn->getType()->castAs<clang::FunctionType>()->getCallConv() != CC_C ||
        !(fn->getReturnType()->isVoidType() || fn->getReturnType()->isScalarType()) ||
        !Has_register_formals(fn, true))
      return false;
    for (const auto *attr : fn->attrs())
      if (!isa<NoInlineAttr>(attr))
        return false;
    return true;
  }

  // Validate fixed calls against the direct callee's semantic type.
  // Clang can supply a parameter list from a visible K&R definition while
  // the call expression still has a non-prototype function type. Named
  // half arguments use the existing conversion and ABI carrier builders.
  bool
  Check_fixed_half_call(CallExpr *expr)
  {
    const FunctionDecl *callee = expr->getDirectCallee();
    if (!callee || callee->isVariadic() ||
        expr->getNumArgs() != callee->getNumParams())
      return false;
    if (callee->getReturnType()->isFloat16Type() ? !Is_abi_function(callee)
                                                : !Is_half_storage_function(callee))
      return false;
    const auto *prototype = callee->getType()->getAs<FunctionProtoType>();
    if (!prototype)
      return false;
    for (unsigned index = 0; index < expr->getNumArgs(); ++index) {
      Expr *arg = expr->getArg(index);
      // The argument node already includes Clang's default promotions for
      // a K&R call. The known ABI type must agree with that actual type.
      if (!_context.hasSameUnqualifiedType(arg->getType(), prototype->getParamType(index)))
        return false;
      if (arg->getType()->isFloat16Type()) {
        if (!Check_half_argument(arg) &&
            !Check_integer_to_half(dyn_cast<CastExpr>(arg->IgnoreParens())))
          return false;
      } else if (!TraverseStmt(arg)) {
        return false;
      }
    }
    return true;
  }

  // Validate the direct callee and its arguments before admitting a half
  // result at a return or store boundary. Constant builtins have no call ABI.
  bool
  Check_direct_half_call(CallExpr *expr)
  {
    if (expr->getBuiltinCallee())
      return C2W_Is_Binary16_Literal(expr);
    const FunctionDecl *callee = expr->getDirectCallee();
    return callee && callee->isVariadic() ? Check_variadic_call(expr)
                                         : Check_fixed_half_call(expr);
  }

  // Identify the leaves whose binary16 values the arithmetic builder can
  // widen directly from a formal, an object, or an exact literal conversion.
  bool
  Check_half_return_operand(const FunctionDecl *decl, Expr *expr)
  {
    if (!expr->getType()->isFloat16Type())
      return false;
    if (const ParmVarDecl *parm = Read_parameter(expr))
      return parm->getDeclContext() == decl && parm->getType()->isFloat16Type();
    float literal;
    return Check_half_storage_read(expr) || C2W_Binary16_Literal_Operand(expr, literal);
  }

  // Keep the __fp16 parameter cast for float and double computations.
  // A spelling change from _Float16 transfers the checked payload.
  bool
  Check_half_library_call(CallExpr *call)
  {
    for (Expr *arg : call->arguments()) {
      UINT64 bits;
      if (C2W_Binary16_Exact_Argument(arg, bits))
        continue;
      auto *cast = dyn_cast<ImplicitCastExpr>(arg);
      if (!cast || cast->getCastKind() != CK_FloatingCast || !cast->getType()->isHalfType())
        return false;
      Expr *input = cast->getSubExpr();
      if (input->getType()->isFloat16Type()) {
        if (!Check_half_store_value(input, true))
          return false;
      } else if (!(input->getType()->isSpecificBuiltinType(BuiltinType::Float) ||
                   input->getType()->isSpecificBuiltinType(BuiltinType::Double)) ||
                 !TraverseStmt(input)) {
        return false;
      }
    }
    return true;
  }

  // Validate real-to-half stores. Named __fp16 calls transport half bits.
  // Min/max still uses the promoted F4 expression.
  bool
  Check_half_narrowing_cast(Expr *expr)
  {
    auto *cast = dyn_cast<CastExpr>(expr->IgnoreParens());
    if (!cast || cast->getCastKind() != CK_FloatingCast ||
        !cast->getType()->isFloat16Type())
      return false;
    Expr *source = cast->getSubExpr();
    const QualType type = source->getType();
    if (type->isHalfType()) {
      auto *call = dyn_cast<CallExpr>(source->IgnoreParens());
      if (C2W_Is_Binary16_Library_Call(call))
        return Check_half_library_call(call);
      return call && C2W_binary16_minmax(call) != OPERATOR_UNKNOWN && TraverseStmt(call);
    }
    return (type->isSpecificBuiltinType(BuiltinType::Float) ||
            type->isSpecificBuiltinType(BuiltinType::Double)) && TraverseStmt(source);
  }

  // F8 is exact for every integer near a binary16 rounding boundary.
  // Even the first inexact XLEN inputs exceed binary16 overflow. Keep
  // wider types out of the scalar CVT path and validate the input once.
  bool
  Check_integer_to_half(CastExpr *cast)
  {
    if (!cast || cast->getCastKind() != CK_IntegralToFloating ||
        !cast->getType()->isFloat16Type())
      return false;
    Expr *input = cast->getSubExpr();
    return input->getType()->isIntegerType() && _context.getTypeSize(input->getType()) <= 64 &&
           TraverseStmt(input);
  }

  // Implicit and explicit casts share ConvertCastExpr. A half value can
  // widen exactly to F4 or F8 or truncate through F4 to an integer.
  bool
  Is_half_read_cast(const CastExpr *expr) const
  {
    if (!_allow_half_store || !expr->getSubExpr()->getType()->isFloat16Type())
      return false;
    const QualType target = expr->getType();
    if (expr->getCastKind() == CK_FloatingCast)
      return target->isSpecificBuiltinType(BuiltinType::Float) ||
             target->isSpecificBuiltinType(BuiltinType::Double);
    return expr->getCastKind() == CK_FloatingToIntegral &&
           target->isIntegerType() && target->isBuiltinType() &&
           _context.getTypeSize(target) <= 64;
  }

  // Only a named C atomic object supplies the naturally aligned two-byte
  // storage used by the existing subword load and compare-exchange path.
  static bool Is_atomic_half(QualType type)
  {
    const auto *atomic = type->getAs<AtomicType>();
    return atomic && atomic->getValueType()->isFloat16Type();
  }

  bool Is_atomic_half_update(Expr *value) const
  {
    const auto *op = dyn_cast<UnaryOperator>(value->IgnoreParens());
    return _allow_half_store && op && op->isIncrementDecrementOp() &&
           Is_atomic_half(op->getSubExpr()->getType()) &&
           isa<DeclRefExpr>(op->getSubExpr()->IgnoreParens());
  }

  // Validate half leaves, atomic updates, signed constants, arithmetic and direct calls.
  // The return builder selects the ABI carrier after expression lowering.
  bool
  Is_abi_return(const FunctionDecl *decl, Expr *value)
  {
    if (!value || !value->getType()->isFloat16Type())
      return false;
    if (const ParmVarDecl *parm = Read_parameter(value))
      return parm->getDeclContext() == decl && parm->getType()->isFloat16Type();
    if (Is_atomic_half_update(value) || Check_half_storage_read(value) ||
        C2W_Is_Binary16_Literal(value))
      return true;
    if (auto *binary = dyn_cast<BinaryOperator>(value->IgnoreParens())) {
      const auto op = binary->getOpcode();
      return (op == BO_Add || op == BO_Sub || op == BO_Mul || op == BO_Div) &&
             Check_half_return_operand(decl, binary->getLHS()) &&
             Check_half_return_operand(decl, binary->getRHS());
    }
    if (auto *call = dyn_cast<CallExpr>(value->IgnoreParens()))
      return Check_direct_half_call(call);
    const Expr *literal = value->IgnoreParenImpCasts();
    if (const auto *sign = dyn_cast<UnaryOperator>(literal)) {
      if (sign->getOpcode() != UO_Plus && sign->getOpcode() != UO_Minus)
        return false;
      literal = sign->getSubExpr()->IgnoreParenImpCasts();
    }
    Expr::EvalResult evaluated;
    return (isa<FloatingLiteral>(literal) || isa<IntegerLiteral>(literal)) &&
           value->EvaluateAsRValue(evaluated, decl->getASTContext()) &&
           !evaluated.HasSideEffects && evaluated.Val.isFloat();
  }

  // Admit one comparison on two incoming binary16 operands whose result
  // uses the ordinary integer return convention.
  bool
  Is_binary16_comparison(const FunctionDecl *decl) const
  {
    if (!_allow_abi || decl->getNumParams() != 2 || decl->hasAttrs() ||
        decl->getStorageClass() == SC_Static || isa<CXXMethodDecl>(decl) ||
        decl->getTemplatedKind() != FunctionDecl::TK_NonTemplate)
      return false;
    const auto *proto = decl->getType()->getAs<FunctionProtoType>();
    if (!proto || proto->isVariadic() || proto->getCallConv() != CC_C)
      return false;
    for (const ParmVarDecl *parm : decl->parameters()) {
      if (!parm->getType()->isFloat16Type() || parm->getType().hasQualifiers() || parm->hasDefaultArg())
        return false;
    }
    const auto *body = dyn_cast_or_null<CompoundStmt>(decl->getBody());
    if (!body || body->size() != 1)
      return false;
    const auto *ret = dyn_cast<ReturnStmt>(*body->body_begin());
    if (!ret || !ret->getRetValue())
      return false;
    const auto *binary = dyn_cast<BinaryOperator>(ret->getRetValue()->IgnoreParenImpCasts());
    if (!binary)
      return false;
    const ParmVarDecl *left = Read_parameter(binary->getLHS());
    const ParmVarDecl *right = Read_parameter(binary->getRHS());
    if (!left || !right || left->getDeclContext() != decl || right->getDeclContext() != decl)
      return false;
    return binary->isComparisonOp() && binary->getOpcode() != BO_Cmp &&
           decl->getReturnType()->isSpecificBuiltinType(BuiltinType::Int);
  }

public:
  // Report source diagnostics through the active Clang invocation.
  RV64_FLOAT16_CHECKER(DiagnosticsEngine &diags, ASTContext &context, bool allow_abi)
    : _diags(diags), _context(context), _allow_abi(allow_abi) {}

  // Check binary16 ABI boundaries separately from ordinary half storage.
  // A C definition with no formals can use the same locals as a prototyped
  // function. This does not change the rules for calls through its type.
  // Validate each return of a half-result function at the ABI boundary.
  // Reject complex-half signatures before generic aggregate ABI handling.
  // Scope the lazy parent map to this definition while the TU is being built.
  // Injected prototypes alone require no code generation. Check their uses
  // at the call site under the current ABI and supported source-use rules.
  bool TraverseFunctionDecl(FunctionDecl *decl) {
    if (C2W_Is_Half_Rounding_Prototype(decl))
      return true;
    if (decl->doesThisDeclarationHaveABody()) {
      _half_body = decl->getBody();
      _half_parents.reset();
    }
    if (Is_complex_binary16(decl->getReturnType()))
      return Reject_complex(decl->getLocation(), true);
    if (Has_half_fields(decl->getReturnType()))
      return Reject(decl->getLocation());
    for (const ParmVarDecl *parm : decl->parameters()) {
      if (Is_complex_binary16(parm->getType()))
        return Reject_complex(parm->getLocation(), true);
      if (Has_half_fields(parm->getType()))
        return Reject(parm->getLocation());
    }
    if (Is_binary16_comparison(decl))
      return true;
    if (decl->isVariadic() && Is_abi_function(decl)) {
      if (!decl->doesThisDeclarationHaveABody())
        return true;
      const bool previous_store = _allow_half_store;
      const bool previous_variadic = _variadic_scalar_body;
      _allow_half_store = _variadic_scalar_body = true;
      const bool valid = TraverseStmt(decl->getBody());
      _allow_half_store = previous_store;
      _variadic_scalar_body = previous_variadic;
      return valid;
    }
    if (!decl->getReturnType()->isFloat16Type()) {
      const bool previous = _allow_half_store;
      _allow_half_store = _allow_abi && !decl->getASTContext().getLangOpts().CPlusPlus &&
                          !decl->isVariadic() && (decl->hasPrototype() ||
                          (decl->doesThisDeclarationHaveABody() && decl->getNumParams() == 0));
      const bool valid = RecursiveASTVisitor<RV64_FLOAT16_CHECKER>::TraverseFunctionDecl(decl);
      _allow_half_store = previous;
      return valid;
    }
    if (!Is_abi_function(decl, true))
      return Reject(decl->getLocation());
    if (!decl->doesThisDeclarationHaveABody())
      return true;
    const bool previous_store = _allow_half_store;
    const FunctionDecl *previous_function = _half_result_function;
    _allow_half_store = !decl->getASTContext().getLangOpts().CPlusPlus;
    _half_result_function = decl;
    const bool valid = TraverseStmt(decl->getBody());
    _half_result_function = previous_function;
    _allow_half_store = previous_store;
    return valid;
  }

  // A pointer to a fixed row uses the same address ABI as a scalar
  // pointer. Keep variable bounds on the normal traversal path. Apply
  // the direct-call signature checks to named half values.
  bool
  TraverseParmVarDecl(ParmVarDecl *decl)
  {
    const auto *pointer = decl->getType()->getAs<clang::PointerType>();
    if (_allow_half_store && pointer && !pointer->getPointeeType()->isVariablyModifiedType() &&
        _context.getBaseElementType(pointer->getPointeeType())->isFloat16Type())
      return true;
    if (_allow_half_store && decl->getType()->isFloat16Type())
      return Is_half_storage_function(dyn_cast<FunctionDecl>(decl->getDeclContext())) ||
             Reject(decl->getLocation());
    return RecursiveASTVisitor<RV64_FLOAT16_CHECKER>::TraverseParmVarDecl(decl);
  }

  // A pointer carries an address even inside another pointer or a local
  // array. Stop at the scalar pointee without skipping the surrounding
  // declaration, its bounds or its initializer. Forward Clang's qualifier
  // traversal flag on SDKs that supply one.
  template <typename... Options>
  bool
  TraversePointerTypeLoc(PointerTypeLoc location, Options... options)
  {
    if (_allow_half_store && location.getType()->getPointeeType()->isFloat16Type())
      return true;
    return RecursiveASTVisitor<RV64_FLOAT16_CHECKER>::TraversePointerTypeLoc(location, options...);
  }

  // Validate the expression producing an address, including indices and
  // side effects. The ordinary mapper owns evaluation and pointer scaling.
  // Preserve the existing formal-only rule for other pointee types.
  bool
  Check_storage_pointer(Expr *base)
  {
    QualType type = base->getType();
    return (Read_parameter(base) ||
            (_allow_half_store && type->isPointerType() &&
             type->getPointeeType()->isFloat16Type())) && TraverseStmt(base);
  }

  // Validate direct and indirect storage, record fields, and named
  // complex-half components. A by-value parameter keeps its ABI carrier.
  bool
  Check_half_storage_ref(Expr *expr)
  {
    Expr *operand = expr->IgnoreParens();
    if (auto *ref = dyn_cast<DeclRefExpr>(operand)) {
      const auto *variable = dyn_cast<VarDecl>(ref->getDecl());
      return variable && !isa<ParmVarDecl>(variable) &&
             (variable->hasLocalStorage() || variable->isFileVarDecl() ||
              variable->isStaticLocal());
    }
    if (auto *unary = dyn_cast<UnaryOperator>(operand)) {
      Expr *base = unary->getSubExpr();
      if (unary->getOpcode() == UO_Deref)
        return Check_storage_pointer(base);
      if (unary->getOpcode() == UO_Real || unary->getOpcode() == UO_Imag) {
        const auto *complex = base->getType()->getAs<ComplexType>();
        return complex && complex->getElementType()->isFloat16Type() &&
               isa<DeclRefExpr>(base->IgnoreParens()) && Check_half_storage_ref(base);
      }
      return false;
    }
    if (auto *member = dyn_cast<MemberExpr>(operand)) {
      const auto *field = dyn_cast<FieldDecl>(member->getMemberDecl());
      if (!field || field->isBitField())
        return false;
      Expr *base = member->getBase();
      return member->isArrow() ? TraverseStmt(base) : Check_half_storage_ref(base);
    }
    auto *element = dyn_cast<ArraySubscriptExpr>(operand);
    if (!element) return false;
    Expr *base = element->getBase()->IgnoreParens();
    if (auto *cast = dyn_cast<ImplicitCastExpr>(base)) {
      if (cast->getCastKind() == CK_ArrayToPointerDecay) {
        return Check_half_storage_ref(cast->getSubExpr()) && TraverseStmt(element->getIdx());
      }
    }
    return Check_storage_pointer(base) && TraverseStmt(element->getIdx());
  }

  // A binary16 load from its two-byte object uses the existing scalar mapper.
  bool
  Check_half_storage_read(Expr *expr)
  {
    auto *load = dyn_cast<ImplicitCastExpr>(expr->IgnoreParens());
    return load && load->getCastKind() == CK_LValueToRValue &&
           load->getType()->isFloat16Type() && Check_half_storage_ref(load->getSubExpr());
  }

  // A read may come from a two-byte object or a validated argument.
  // Only objects are eligible for writeback.
  bool
  Check_half_read(Expr *expr)
  {
    return expr->getType()->isFloat16Type() &&
           (Read_parameter(expr) || Check_half_storage_read(expr));
  }

  // Validate half values recursively in stores, arithmetic, arms and
  // comparisons. A direct call at a storage boundary also needs ABI
  // validation. Leave rounding and conditional evaluation to the mapper.
  bool
  Check_half_store_value(Expr *expr, bool arithmetic_operand = false)
  {
    if (!arithmetic_operand) {
      if (auto *call = dyn_cast<CallExpr>(expr->IgnoreParens()))
        return Check_direct_half_call(call);
    }
    if (auto *cast = dyn_cast<CastExpr>(expr->IgnoreParens())) {
      if (Check_integer_to_half(cast) || Check_half_narrowing_cast(cast))
        return true;
      if (isa<CStyleCastExpr>(cast) && cast->getCastKind() == CK_NoOp &&
          cast->getType()->isFloat16Type() &&
          isa<BinaryOperator>(cast->getSubExpr()->IgnoreParens()))
        return Check_half_store_value(cast->getSubExpr(), true);
    }
    if (auto *choice = dyn_cast<ConditionalOperator>(expr->IgnoreParens())) {
      Expr *test = choice->getCond();
      return choice->getType()->isFloat16Type() && !choice->isGLValue() &&
             (test->getType()->isFloat16Type() ? Check_half_read(test) : TraverseStmt(test)) &&
             Check_half_store_value(choice->getTrueExpr(), true) &&
             Check_half_store_value(choice->getFalseExpr(), true);
    }
    if (auto *binary = dyn_cast<BinaryOperator>(expr->IgnoreParens())) {
      if (!binary->getType()->isFloat16Type() ||
          (binary->getOpcode() != BO_Add && binary->getOpcode() != BO_Sub &&
           binary->getOpcode() != BO_Mul && binary->getOpcode() != BO_Div))
        return false;
      return Check_half_store_value(binary->getLHS(), true) &&
             Check_half_store_value(binary->getRHS(), true);
    }
    if (auto *unary = dyn_cast<UnaryOperator>(expr->IgnoreParens())) {
      return unary->getType()->isFloat16Type() &&
             (unary->getOpcode() == UO_Plus || unary->getOpcode() == UO_Minus) &&
             Check_half_store_value(unary->getSubExpr(), true);
    }
    float literal;
    return (arithmetic_operand ? Check_half_read(expr) : Check_half_storage_read(expr)) ||
           C2W_Is_Binary16_Literal(expr) ||
           (arithmetic_operand && C2W_Binary16_Literal_Operand(expr, literal)) ||
           (_variadic_scalar_body && Check_half_argument(expr));
  }

  // Check direct calls with named half arguments even when no half result
  // leads the visitor here. Keep the variadic and builtin rules separate.
  // Min/max uses F4 promotion. Sema checks the va_start anchor.
  bool
  TraverseCallExpr(CallExpr *expr)
  {
    if (C2W_Is_Binary16_Library_Call(expr))
      return (_allow_half_store && Check_half_library_call(expr)) ||
             Reject(expr->getExprLoc());
    if (C2W_binary16_minmax(expr) != OPERATOR_UNKNOWN) {
      if (!_allow_half_store)
        return Reject(expr->getExprLoc());
      for (Expr *arg : expr->arguments()) {
        auto *cast = dyn_cast<ImplicitCastExpr>(arg);
        if (cast && cast->getCastKind() == CK_FloatingCast &&
            Check_half_read(cast->getSubExpr()))
          continue;
        float literal;
        if (!C2W_Binary16_Literal_Operand(arg, literal))
          return Reject(arg->getExprLoc());
      }
      return true;
    }
    if (Has_half_fields(expr->getType()))
      return Reject(expr->getExprLoc());
    for (const Expr *arg : expr->arguments())
      if (Has_half_fields(arg->getType()))
        return Reject(arg->getExprLoc());
    if (const FunctionDecl *callee = expr->getDirectCallee()) {
      if (_allow_abi && callee->isVariadic() && !callee->getBuiltinID()) {
        for (const Expr *arg : expr->arguments()) {
          if (arg->getType()->isFloat16Type())
            return Check_variadic_call(expr) || Reject(arg->getExprLoc());
        }
      }
      if (_allow_half_store && !callee->isVariadic() && !callee->getBuiltinID() &&
          !expr->getType()->isFloat16Type()) {
        for (const Expr *arg : expr->arguments())
          if (arg->getType()->isFloat16Type())
            return Check_fixed_half_call(expr) || Reject(arg->getExprLoc());
      }
      switch (callee->getBuiltinID()) {
      case Builtin::BI__builtin_va_start:
#if LLVM_VERSION_MAJOR >= 19
      case Builtin::BI__builtin_c23_va_start:
#endif
        return TraverseStmt(expr->getArg(0));
      default:
        break;
      }
    }
    return RecursiveASTVisitor<RV64_FLOAT16_CHECKER>::TraverseCallExpr(expr);
  }

  // A cast can consume the same half expression as an arithmetic operand.
  // Preserve explicit rounding and validate every arm before conversion.
  bool
  Check_half_cast_input(CastExpr *expr)
  {
    return Check_half_store_value(expr->getSubExpr(), true) || Reject(expr->getExprLoc());
  }

  // Clang can widen a __fp16 call directly to float or double. Validate
  // its arguments before generic traversal sees the storage spelling.
  // Other half conversions require a validated scalar operand.
  bool
  TraverseImplicitCastExpr(ImplicitCastExpr *expr)
  {
    if (_allow_half_store && expr->getCastKind() == CK_FloatingCast &&
        (expr->getType()->isSpecificBuiltinType(BuiltinType::Float) ||
         expr->getType()->isSpecificBuiltinType(BuiltinType::Double))) {
      auto *call = dyn_cast<CallExpr>(expr->getSubExpr()->IgnoreParens());
      if (C2W_Is_Binary16_Library_Call(call))
        return Check_half_library_call(call) || Reject(expr->getExprLoc());
    }
    if (Is_half_read_cast(expr))
      return Check_half_cast_input(expr);
    return RecursiveASTVisitor<RV64_FLOAT16_CHECKER>::TraverseImplicitCastExpr(expr);
  }

  // Apply the same source and destination checks to an explicit C cast.
  bool
  TraverseCStyleCastExpr(CStyleCastExpr *expr)
  {
    if (Is_half_read_cast(expr))
      return Check_half_cast_input(expr);
    return RecursiveASTVisitor<RV64_FLOAT16_CHECKER>::TraverseCStyleCastExpr(expr);
  }

  // In C an if predicate can be a half read without a cast to bool.
  // Visit the statement arms once and keep consumed updates excluded.
  bool
  TraverseIfStmt(IfStmt *stmt)
  {
    if (_allow_half_store && stmt->getCond() && stmt->getCond()->getType()->isFloat16Type()) {
      if (!Check_half_read(stmt->getCond()))
        return Reject(stmt->getCond()->getExprLoc());
      return TraverseStmt(stmt->getThen()) && TraverseStmt(stmt->getElse());
    }
    return RecursiveASTVisitor<RV64_FLOAT16_CHECKER>::TraverseIfStmt(stmt);
  }

  // ConvertConditionalOperator already widens a half predicate before its
  // truth test. Visit both arms normally for integer, F4 and F8 results.
  bool
  TraverseConditionalOperator(ConditionalOperator *expr)
  {
    Expr *test = expr->getCond();
    if (_allow_half_store && (expr->getType()->isIntegerType() ||
                              expr->getType()->isSpecificBuiltinType(BuiltinType::Float) ||
                              expr->getType()->isSpecificBuiltinType(BuiltinType::Double)) &&
        test->getType()->isFloat16Type()) {
      if (!Check_half_read(test))
        return Reject(test->getExprLoc());
      return TraverseStmt(expr->getTrueExpr()) && TraverseStmt(expr->getFalseExpr());
    }
    return RecursiveASTVisitor<RV64_FLOAT16_CHECKER>::TraverseConditionalOperator(expr);
  }

  // Preserve the va_arg source type and check that it fits the scalar slot.
  bool
  TraverseVAArgExpr(VAArgExpr *expr)
  {
    if (!Is_linear_arg(expr->getType()))
      return Reject(expr->getExprLoc());
    if (expr->getType()->isFloat16Type())
      return (_allow_abi && TraverseStmt(expr->getSubExpr())) || Reject(expr->getExprLoc());
    return RecursiveASTVisitor<RV64_FLOAT16_CHECKER>::TraverseVAArgExpr(expr);
  }

  // Check each half return expression before ordinary return lowering
  // reads the payload and selects the named return carrier.
  bool
  TraverseReturnStmt(ReturnStmt *stmt)
  {
    if (_variadic_scalar_body && stmt->getRetValue() &&
        stmt->getRetValue()->getType()->isFloat16Type())
      return Check_half_argument(stmt->getRetValue()) || Reject(stmt->getReturnLoc());
    if (_half_result_function)
      return Is_abi_return(_half_result_function, stmt->getRetValue()) ||
             Reject(stmt->getReturnLoc());
    return RecursiveASTVisitor<RV64_FLOAT16_CHECKER>::TraverseReturnStmt(stmt);
  }

  // Admit discarded C updates at Sema's scalar computation precision.
  // A consumed result needs a typed conversion at its use site,
  // e.g. a condition must treat both signs of floating zero as false.
  bool
  TraverseCompoundAssignOperator(CompoundAssignOperator *expr)
  {
    if (!_allow_half_store || !expr->getLHS()->getType()->isFloat16Type())
      return RecursiveASTVisitor<RV64_FLOAT16_CHECKER>::TraverseCompoundAssignOperator(expr);
    if (!_half_body || _context.getLangOpts().CPlusPlus)
      return Reject(expr->getOperatorLoc());
    if (!_half_parents)
      _half_parents.reset(new ParentMap(_half_body));
    if (!_half_parents->hasParent(expr) || _half_parents->isConsumedExpr(expr))
      return Reject(expr->getOperatorLoc());
    const auto op = expr->getOpcode();
    const QualType compute = expr->getComputationResultType();
    Expr *rhs = expr->getRHS();
    if ((op != BO_AddAssign && op != BO_SubAssign && op != BO_MulAssign && op != BO_DivAssign) ||
        !_context.hasSameUnqualifiedType(compute, expr->getComputationLHSType()) ||
        !_context.hasSameUnqualifiedType(compute, rhs->getType()) ||
        !Check_half_storage_ref(expr->getLHS()))
      return Reject(expr->getOperatorLoc());
    if (compute->isFloat16Type())
      return Check_half_store_value(rhs, true) || Reject(expr->getOperatorLoc());
    return ((compute->isSpecificBuiltinType(BuiltinType::Float) ||
             compute->isSpecificBuiltinType(BuiltinType::Double)) && TraverseStmt(rhs)) ||
           Reject(expr->getOperatorLoc());
  }

  // Check both half comparison inputs as arithmetic operands. Assignments
  // also require writable storage and share initializer validation.
  bool
  TraverseBinaryOperator(BinaryOperator *expr)
  {
    if (_allow_half_store && expr->isComparisonOp() && expr->getOpcode() != BO_Cmp &&
        expr->getLHS()->getType()->isFloat16Type() && expr->getRHS()->getType()->isFloat16Type()) {
      return (Check_half_store_value(expr->getLHS(), true) &&
              Check_half_store_value(expr->getRHS(), true)) || Reject(expr->getOperatorLoc());
    }
    if (_allow_half_store && expr->getOpcode() == BO_Assign && expr->getType()->isFloat16Type()) {
      if (Check_half_storage_ref(expr->getLHS()))
        return Check_half_store_value(expr->getRHS()) || Reject(expr->getRHS()->getExprLoc());
    }
    return RecursiveASTVisitor<RV64_FLOAT16_CHECKER>::TraverseBinaryOperator(expr);
  }

  // Validate a flat C initializer list before EmitArrayInitialization.
  // Explicit elements must produce half storage values. The ordinary
  // array mapper owns zero filling and evaluates each initializer once.
  bool
  Check_half_array_init(Expr *init)
  {
    auto *list = dyn_cast<InitListExpr>(init);
    if (!list || _context.getLangOpts().CPlusPlus ||
        (list->hasArrayFiller() && !isa<ImplicitValueInitExpr>(list->getArrayFiller())))
      return false;
    for (Expr *element : list->inits()) {
      if (!element || !element->getType()->isFloat16Type())
        return false;
      element = element->IgnoreParens();
      if (!isa<ImplicitValueInitExpr>(element) && !C2W_Is_Binary16_Literal(element) &&
          !Check_half_storage_read(element) && !Check_integer_to_half(dyn_cast<CastExpr>(element)))
        return false;
    }
    return true;
  }

  // The update owns its atomic lvalue. Do not visit it again as a plain load.
  bool TraverseUnaryOperator(UnaryOperator *expr) {
    return Is_atomic_half_update(expr) ||
           RecursiveASTVisitor<RV64_FLOAT16_CHECKER>::TraverseUnaryOperator(expr);
  }

  // Check a local scalar initializer as a store to the declared object.
  // Uninitialized atomic declarations require no plain half assignment.
  // The ordinary declaration mapper owns evaluation and storage. Array
  // lists and static initializers keep their separate checks.
  bool TraverseVarDecl(VarDecl *decl) {
    const QualType type = decl->getType();
    ASTContext &context = decl->getASTContext();
    if (Is_atomic_half(type))
      return (_allow_abi && !context.getLangOpts().CPlusPlus && !decl->hasInit() &&
              !isa<ParmVarDecl>(decl) && decl->getTLSKind() == VarDecl::TLS_None) ||
             Reject(decl->getLocation());
    const bool half_pair = Is_complex_binary16(type);
    const bool half_array = context.getAsConstantArrayType(type) &&
                            context.getBaseElementType(type)->isFloat16Type();
    const bool half_scalar = type->isFloat16Type();
    if (!half_scalar && !half_pair && !half_array)
      return RecursiveASTVisitor<RV64_FLOAT16_CHECKER>::TraverseVarDecl(decl);
    if (_allow_half_store && decl->hasLocalStorage()) {
      if (half_array)
        return !decl->hasInit() || Check_half_array_init(decl->getInit()) ||
               Reject(decl->getInit()->getExprLoc());
      if (half_pair && !decl->hasInit())
        return true;
      if (half_scalar) {
        return !decl->hasInit() || Check_half_store_value(decl->getInit()) ||
               Reject(decl->getInit()->getExprLoc());
      }
    }
    const bool supported_static = decl->isFileVarDecl() ||
                                  (_allow_half_store && decl->isStaticLocal());
    if (!supported_static || decl->isStaticDataMember() ||
        decl->getTLSKind() != VarDecl::TLS_None)
      return Reject(decl->getLocation());
    if (decl->hasInit()) {
      const APValue *value = decl->evaluateValue();
      if (!value || !decl->getInit()->isConstantInitializer(context, false))
        return Reject(decl->getLocation());
      if ((half_scalar && !value->isFloat()) || (half_pair && !value->isComplexFloat()) ||
          (half_array && !value->isArray())) {
        return Reject(decl->getLocation());
      }
    }
    return true;
  }

  // Plain half fields use the ordinary record layout with two-byte storage.
  // Leave C++ field initializer expressions on the regular admission path.
  bool TraverseFieldDecl(FieldDecl *decl) {
    if (_allow_abi && decl->getType()->isFloat16Type() &&
        !decl->isBitField() && !decl->hasInClassInitializer())
      return true;
    return RecursiveASTVisitor<RV64_FLOAT16_CHECKER>::TraverseFieldDecl(decl);
  }

  // Scalar aliases do not create storage or require binary16 code generation.
  bool TraverseTypedefDecl(TypedefDecl *decl) {
    return decl->getUnderlyingType()->isFloat16Type() ||
           RecursiveASTVisitor<RV64_FLOAT16_CHECKER>::TraverseTypedefDecl(decl);
  }

  // Defer a fixed-size query to the common AST constant evaluator. In
  // particular, an unevaluated binary16 operand needs no runtime lowering.
  bool TraverseUnaryExprOrTypeTraitExpr(UnaryExprOrTypeTraitExpr *expr) {
    if ((expr->getKind() == UETT_SizeOf || expr->getKind() == UETT_AlignOf ||
         expr->getKind() == UETT_PreferredAlignOf) && !expr->isValueDependent() &&
        !expr->getTypeOfArgument()->isVariablyModifiedType()) {
      return true;
    }
    return RecursiveASTVisitor<RV64_FLOAT16_CHECKER>::TraverseUnaryExprOrTypeTraitExpr(expr);
  }

  // Reject binary16 types outside the explicitly validated declarations above.
  bool VisitTypeLoc(TypeLoc location) {
    return !location.getType()->isFloat16Type() || Reject(location.getBeginLoc());
  }

  // Reject typed binary16 expressions outside the admitted paths. Clang's
  // dependent parenthesized initializer lists can be untyped; the visitor
  // still checks their child expressions.
  bool VisitExpr(Expr *expr) {
    const QualType type = expr->getType();
    if (type.isNull())
      return true;
    if (Is_complex_binary16(type))
      return Reject_complex(expr->getExprLoc(), false);
    if (type->isFloat16Type() || Is_atomic_half(type))
      return Reject(expr->getExprLoc());
    return true;
  }
};
#endif

#if defined(TARG_RISCV64) && LLVM_VERSION_MAJOR >= 19
// Recognize canonical RVV value types without rejecting imported typedefs.
static bool
Is_RVV_Value_Type(QualType type)
{
  if (type.isNull())
    return false;
  type = type.getCanonicalType();
  while (type->isPointerType() || type->isReferenceType())
    type = type->getPointeeType().getCanonicalType();
  return type->isRVVSizelessBuiltinType();
}

bool
RV64_RVV_CHECKER::Reject(SourceLocation location)
{
  const unsigned id = _diags.getCustomDiagID(
      DiagnosticsEngine::Error,
      "RISC-V clang2whirl cannot lower RVV intrinsics or scalable vector values to WHIRL");
  _diags.Report(location, id);
  return false;
}

bool
RV64_RVV_CHECKER::VisitValueDecl(ValueDecl *decl)
{
  if (Is_RVV_Value_Type(decl->getType()))
    return Reject(decl->getLocation());
  return true;
}

bool
RV64_RVV_CHECKER::VisitFunctionDecl(FunctionDecl *decl)
{
  if (Is_RVV_Value_Type(decl->getReturnType()))
    return Reject(decl->getLocation());
  return true;
}

bool
RV64_RVV_CHECKER::VisitExpr(Expr *expr)
{
  if (Is_RVV_Value_Type(expr->getType()))
    return Reject(expr->getExprLoc());
  if (const auto *call = dyn_cast<CallExpr>(expr)) {
    if (const FunctionDecl *callee = call->getDirectCallee()) {
      const unsigned id = callee->getBuiltinID();
      if (id >= RISCV::FirstRVVBuiltin && id <= RISCV::LastRVVBuiltin)
        return Reject(expr->getExprLoc());
    }
  }
  return true;
}

// Run the gate for V and for vector integer subsets admitted by Clang.
static bool
Has_RV64_RVV(const ASTContext &ctx)
{
  const TargetInfo &target = ctx.getTargetInfo();
  return target.hasFeature("v") || target.hasFeature("zve32x");
}
#endif

WhirlGenConsumer::WhirlGenConsumer(DiagnosticsEngine &_Diags,
                                   const CodeGenOptions &compopts,
                                   const clang::TargetOptions &targetopts,
                                   const LangOptions &langopts,
                                   bool TimePasses,
                                   const std::string &infile,
                                   const std::string &outfile,
                                   llvm::Module *LinkModule,
                                   LLVMContext *C)
  : CodeGenOpts(compopts), TargetOpts(targetopts),
    LangOpts(langopts),
    IRGenTimer("IRGT", "IR Generator Time"),
    InFile(infile), OutFile(outfile), LinkModule(LinkModule),
    Builder(langopts.CPlusPlus ? IL_CPP : IL_C, _Diags) {
  TRACE_FUNC();
  Dumper = createASTDumper();
}

// Release the Clang dumper and discard any unpublished WHIRL staging file.
WhirlGenConsumer::~WhirlGenConsumer() {
  TRACE_FUNC();
  if (_pending_output) {
    Builder.Abort();
    llvm::consumeError(_pending_output->discard());
  }
  delete Dumper;
}

// Open the WHIRL stream beside the destination so publication is atomic.
void
WhirlGenConsumer::Initialize(ASTContext &Context) {
  TRACE_FUNC();
  Builder.SetContext(&Context);
#if defined(TARG_RISCV64) && LLVM_VERSION_MAJOR >= 23
  if (Context.getTargetInfo().getTriple().isRISCV())
    _interrupt_diags.reset(new RISCV_INTERRUPT_DIAGNOSTICS(Builder.DiagEngine()));
#endif
  auto pending = llvm::sys::fs::TempFile::create(OutFile + ".%%%%%%");
  if (!pending) {
    DiagnosticsEngine &diags = Builder.DiagEngine();
    const unsigned id = diags.getCustomDiagID(DiagnosticsEngine::Error,
                                              "cannot stage WHIRL output '%0': %1");
    diags.Report(id) << OutFile << llvm::toString(pending.takeError());
    return;
  }
  _pending_output.reset(new llvm::sys::fs::TempFile(std::move(*pending)));
  Builder.Initialize(InFile.c_str(), _pending_output->TmpName.c_str());
}

// Skip emission after errors. Validate RV64 types and XCVelw callee uses
// before lowering declarations into WHIRL. Binary16 admission depends on
// the supported ABI and source uses, independent of the optimizer level.
bool
WhirlGenConsumer::HandleTopLevelDecl(DeclGroupRef D) {
  TRACE_FUNC();
#if defined(TARG_RISCV64) && LLVM_VERSION_MAJOR >= 23
  // Continue checking later declarations after a diagnostic, but never
  // translate a rejected declaration into the staged WHIRL image.
  if (_interrupt_diags) {
    for (Decl *decl : D)
      if (auto *fn = dyn_cast<FunctionDecl>(decl)) _interrupt_diags->Check(fn);
  }
#endif
  if (!_pending_output || Builder.DiagEngine().hasErrorOccurred())
    return true;
#ifdef TARG_RISCV64
  if (Builder.Context()->getTargetInfo().hasFeature("xcvelw")) {
    RV32_EVENT_LOAD_CHECKER checker(Builder.DiagEngine());
    for (Decl *decl : D) {
      if (!checker.TraverseDecl(decl)) return true;
    }
  }
#if LLVM_VERSION_MAJOR >= 19
  if (Has_RV64_RVV(*Builder.Context())) {
    RV64_RVV_CHECKER checker(Builder.DiagEngine());
    for (Decl *decl : D) {
      if (!checker.TraverseDecl(decl))
        return true;
    }
  }
#endif
  if (Builder.Context()->getTargetInfo().hasFloat16Type()) {
    const auto abi = Builder.Context()->getTargetInfo().getABI();
    RV64_FLOAT16_CHECKER checker(Builder.DiagEngine(), *Builder.Context(),
                               (abi == "lp64" || abi == "lp64d"));
    for (Decl *decl : D) {
      if (!checker.TraverseDecl(decl))
        return true;
    }
  }
#endif
  //Dumper->HandleTopLevelDecl(D);
  //D->print(llvm::outs())
  return Builder.HandleTopLevelDecl(D);
}

void
WhirlGenConsumer::HandleInlineMethodDefinition(CXXMethodDecl *D) {
  TRACE_FUNC();
}

void
WhirlGenConsumer::HandleInterestingDecl(DeclGroupRef D) {
  TRACE_FUNC();
}

// Validate late target-specific instantiations, then publish the successfully lowered
// WHIRL image. The consumer discards staging output on failure.
void
WhirlGenConsumer::HandleTranslationUnit(ASTContext &Ctx) {
  TRACE_FUNC();
  if (!_pending_output)
    return;
  DiagnosticsEngine &diags = Builder.DiagEngine();
  if (diags.hasErrorOccurred()) {
    Builder.Abort();
    return;
  }
#ifdef TARG_RISCV64
  if (Ctx.getTargetInfo().hasFeature("xcvelw") &&
      !RV32_EVENT_LOAD_CHECKER(diags).TraverseDecl(Ctx.getTranslationUnitDecl())) {
    Builder.Abort();
    return;
  }
#endif
#if defined(TARG_RISCV64) && LLVM_VERSION_MAJOR >= 19
  if (Has_RV64_RVV(Ctx) &&
      !RV64_RVV_CHECKER(diags).TraverseDecl(Ctx.getTranslationUnitDecl())) {
    Builder.Abort();
    return;
  }
#endif
  //Dumper->HandleTranslationUnit(Ctx);
  Builder.HandleTranslationUnit(Ctx);
  if (diags.hasErrorOccurred()) {
    Builder.Abort();
    return;
  }
  Builder.Finalize();
  if (llvm::Error error = _pending_output->keep(OutFile)) {
    const unsigned id = diags.getCustomDiagID(DiagnosticsEngine::Error,
                                              "cannot publish WHIRL output '%0': %1");
    diags.Report(id) << OutFile << llvm::toString(std::move(error));
  }
  _pending_output.reset();
}

void
WhirlGenConsumer::HandleTagDeclDefinition(TagDecl *D) {
  TRACE_FUNC();
}

void
WhirlGenConsumer::HandleTagDeclRequiredDefinition(const TagDecl *D) {
  TRACE_FUNC();
}

void
WhirlGenConsumer::HandleCXXImplicitFunctionInstantiation(FunctionDecl *D) {
  TRACE_FUNC();
}

void
WhirlGenConsumer::HandleTopLevelDeclInObjCContainer(DeclGroupRef D) {
  TRACE_FUNC();
}

void
WhirlGenConsumer::HandleImplicitImportDecl(ImportDecl *D) {
  TRACE_FUNC();
}

void
WhirlGenConsumer::HandleLinkerOptionPragma(llvm::StringRef Opts) {
  TRACE_FUNC();
}

void
WhirlGenConsumer::HandleDetectMismatch(llvm::StringRef Name, llvm::StringRef Value) {
  TRACE_FUNC();
}

void
WhirlGenConsumer::HandleDependentLibrary(llvm::StringRef Lib) {
  TRACE_FUNC();
}

// Finalize the storage of a C tentative definition once Clang knows that
// there is no initialized definition in the translation unit.
void
WhirlGenConsumer::CompleteTentativeDefinition(VarDecl *D) {
  TRACE_FUNC();
#ifdef TARG_RISCV64
  if (LangOpts.CPlusPlus || Builder.DiagEngine().hasErrorOccurred() ||
      !D->hasExternalFormalLinkage())
    return;

  Builder.DeclBuilder().ConvertVar(D);
  const ST_IDX st_idx = Builder.SB().GetST(D);
  Is_True(st_idx != ST_IDX_ZERO, ("missing RV64 tentative definition symbol"));
  ST *symbol = ST_ptr(st_idx);
  if (ST_sclass(symbol) != SCLASS_UGLOBAL || ST_is_initialized(symbol))
    return;

  // Sema can complete an incomplete array bound when it makes the definition.
  const TY_IDX type = ST_type(symbol);
  if (TY_is_incomplete(type) && !D->getType()->isIncompleteType())
    Set_ST_type(symbol, Builder.TB().ConvertType(D->getType()));

  const bool common = D->hasAttr<CommonAttr>() ||
                      (!CodeGenOpts.NoCommon && !D->hasAttr<NoCommonAttr>());
  if (common && D->getTLSKind() == VarDecl::TLS_None && !D->hasAttr<SectionAttr>() &&
      !D->hasAttr<WeakAttr>() && !ST_is_weak_symbol(symbol) && !ST_has_named_section(symbol))
    Set_ST_sclass(symbol, SCLASS_COMMON);
#endif
}

void
WhirlGenConsumer::AssignInheritanceModel(CXXRecordDecl *RD) {
  TRACE_FUNC();
}

// Emit an eligible static member while the writer is active. Check for
// unsupported RV64 types before emitting the instantiation.
void
WhirlGenConsumer::HandleCXXStaticMemberVarInstantiation(VarDecl *D) {
  TRACE_FUNC();
  auto DK = D->isThisDeclarationADefinition();
  if (DK == VarDecl::Definition && D->hasAttr<DLLImportAttr>())
    return;

  TemplateSpecializationKind TSK = D->getTemplateSpecializationKind();
  // If we have a definition, this might be a deferred decl. If the
  // instantiation is explicit, make sure we emit it at the end.
  if (D->getDefinition() && TSK == TSK_ExplicitInstantiationDefinition)
    //TODO: should return constant here;
    return;

  if (!_pending_output || Builder.DiagEngine().hasErrorOccurred())
    return;
#ifdef TARG_RISCV64
#if LLVM_VERSION_MAJOR >= 19
  if (Has_RV64_RVV(*Builder.Context()) &&
      !RV64_RVV_CHECKER(Builder.DiagEngine()).TraverseDecl(D))
    return;
#endif
  if (Builder.Context()->getTargetInfo().hasFloat16Type() &&
      !RV64_FLOAT16_CHECKER(Builder.DiagEngine(), *Builder.Context(), false).TraverseDecl(D))
    return;
#endif
  Builder.EmitTopLevelDecl(D);
}

void
WhirlGenConsumer::HandleVTable(CXXRecordDecl *RD, bool DefinitionRequired) {
  TRACE_FUNC();
}

ASTMutationListener *
WhirlGenConsumer::GetASTMutationListener() {
  TRACE_FUNC();
  return nullptr;
}

ASTDeserializationListener *
WhirlGenConsumer::GetASTDeserializationListener() {
  TRACE_FUNC();
  return nullptr;
}

void
WhirlGenConsumer::PrintStats() {
  TRACE_FUNC();
}

bool
WhirlGenConsumer::shouldSkipFunctionBody(Decl *D) {
  TRACE_FUNC();
  return true;
}

} // namespace wgen


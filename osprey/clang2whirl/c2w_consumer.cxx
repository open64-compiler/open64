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
#include "clang/Basic/Diagnostic.h"
#include "clang/Frontend/ASTConsumers.h"
#ifdef TARG_RISCV64
#include "c2w_utils.h"
#include "clang/AST/RecursiveASTVisitor.h"
#include "clang/Basic/TargetInfo.h"
#if LLVM_VERSION_MAJOR >= 19
#include "clang/Basic/TargetBuiltins.h"
#include "c2w_rvv_check.h"
#endif
#endif

namespace wgen {

#ifdef TARG_RISCV64
// Admit supported complex component types and the validated binary16 subset
// before constructing WHIRL. Scalar binary16 uses U2 storage and F8 ABI carriers.
class RV64_FLOAT16_CHECKER : public RecursiveASTVisitor<RV64_FLOAT16_CHECKER> {
  ASTContext &_context;
  DiagnosticsEngine &_diags;
  bool _allow_abi;
  bool _allow_complex_half;
  bool _allow_half_value = false;

  // Stop at the first binary16 use outside the supported storage and ABI paths.
  bool Reject(SourceLocation location) {
    const unsigned id = _diags.getCustomDiagID(
        DiagnosticsEngine::Error,
        "RISC-V clang2whirl does not support this _Float16 use "
        "in the -O0 prototyped scalar profile");
    _diags.Report(location, id);
    return false;
  }

  // Check component support, including packed binary16 values at -O0.
  // Wait until instantiation to check a dependent component type.
  bool
  Check_Complex_Component(QualType type, SourceLocation location)
  {
    if (type.isNull() || type->isDependentType())
      return true;
    const auto *complex = type->getAs<ComplexType>();
    if (!complex)
      return true;
    const QualType component = complex->getElementType();
    if (component->isSpecificBuiltinType(BuiltinType::Float) ||
        component->isSpecificBuiltinType(BuiltinType::Double) ||
        (_allow_complex_half && component->isFloat16Type()))
      return true;
    const unsigned id = _diags.getCustomDiagID(
        DiagnosticsEngine::Error,
        "RISC-V clang2whirl supports complex values with float or double components");
    _diags.Report(location, id);
    return false;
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

  // Recognize the existing leaf comparison on two incoming binary16
  // operands. Ordinary arithmetic is checked in expression traversal.
  bool
  Is_binary16_comparison(const FunctionDecl *decl) const
  {
    if (!_allow_abi || decl->getNumParams() != 2 || decl->hasAttrs() ||
        decl->getStorageClass() == SC_Static || isa<CXXMethodDecl>(decl) ||
        decl->getTemplatedKind() != FunctionDecl::TK_NonTemplate)
      return false;
    const auto *proto = decl->getType()->getAs<FunctionProtoType>();
    if (!proto || proto->getCallConv() != CC_C)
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

  // Recognize a directly named automatic object with its own stack home.
  static bool
  Is_automatic_local(const VarDecl *decl)
  {
    return decl && decl->isLocalVarDecl() && decl->hasLocalStorage() &&
           !isa<ParmVarDecl>(decl);
  }

public:
  // Use the active Clang context for type layout and source diagnostics.
  RV64_FLOAT16_CHECKER(ASTContext &context, bool allow_abi, bool allow_complex_half = false)
    : _context(context), _diags(context.getDiagnostics()), _allow_abi(allow_abi),
      _allow_complex_half(allow_complex_half) {}

  // Skip system declarations without definitions. Admit binary16 in C
  // prototypes and empty-parameter C definitions.
  bool TraverseFunctionDecl(FunctionDecl *decl) {
    if (!decl->doesThisDeclarationHaveABody() &&
        !decl->doesDeclarationForceExternallyVisibleDefinition() &&
        decl->getASTContext().getSourceManager().isInSystemHeader(decl->getLocation())) {
      return true;
    }
    if (Is_binary16_comparison(decl))
      return true;
    const bool previous_value = _allow_half_value;
    const auto *proto = decl->getType()->getAs<FunctionProtoType>();
    const bool empty_c_definition = !proto && decl->doesThisDeclarationHaveABody() &&
                                    decl->getNumParams() == 0 &&
                                    !decl->getASTContext().getLangOpts().CPlusPlus;
    _allow_half_value = _allow_abi && ((proto && proto->getCallConv() == CC_C) || empty_c_definition) &&
                        !isa<CXXMethodDecl>(decl) &&
                        decl->getTemplatedKind() == FunctionDecl::TK_NonTemplate;
    const bool valid = RecursiveASTVisitor<RV64_FLOAT16_CHECKER>::TraverseFunctionDecl(decl);
    _allow_half_value = previous_value;
    return valid;
  }

  // File-scope objects use constant initialization. Automatic scalar
  // binary16 objects keep their qualifiers on a two-byte storage type.
  // File-scope binary16 arrays use the existing aggregate initializer.
  // Complex binary16 locals use two nonvolatile halfwords.
  bool TraverseVarDecl(VarDecl *decl) {
    const QualType type = decl->getType();
    const bool complex_half = RV64_Is_Complex_Binary16(type);
    const bool array_half = decl->isFileVarDecl() && _context.getAsConstantArrayType(type) &&
                            type->getBaseElementTypeUnsafe()->isFloat16Type();
    if (!complex_half && !array_half && !type->isFloat16Type())
      return RecursiveASTVisitor<RV64_FLOAT16_CHECKER>::TraverseVarDecl(decl);
    if (Is_automatic_local(decl) &&
        (complex_half ? _allow_complex_half && !decl->getType().isVolatileQualified()
                      : _allow_half_value))
      return RecursiveASTVisitor<RV64_FLOAT16_CHECKER>::TraverseVarDecl(decl);
    if (!decl->isFileVarDecl() || decl->isStaticDataMember() ||
        decl->getTLSKind() != VarDecl::TLS_None)
      return Reject(decl->getLocation());
    if (decl->hasInit()) {
      const APValue *value = decl->evaluateValue();
      if (!value || (complex_half ? !value->isComplexFloat() :
                     array_half ? !value->isArray() : !value->isFloat()) ||
          !decl->getInit()->isConstantInitializer(decl->getASTContext(), false))
        return Reject(decl->getLocation());
    }
    return true;
  }

  // Check canonical complex types and the active scalar storage or ABI scope.
  // A typedef alone only names the type and has no storage or calling effect.
  bool TraverseTypedefDecl(TypedefDecl *decl) {
    if (_allow_abi && (decl->getUnderlyingType()->isFloat16Type() ||
        decl->getUnderlyingType()->isFunctionPointerType())) {
      const bool previous = _allow_half_value;
      _allow_half_value = true;
      const bool valid = RecursiveASTVisitor<RV64_FLOAT16_CHECKER>::TraverseTypedefDecl(decl);
      _allow_half_value = previous;
      return valid;
    }
    return RecursiveASTVisitor<RV64_FLOAT16_CHECKER>::TraverseTypedefDecl(decl);
  }

  // A record or union may contain an ordinary halfword storage field.
  // By-value record classification remains a separate ABI contract.
  bool TraverseFieldDecl(FieldDecl *decl) {
    if (decl->getType()->isFloat16Type() && _allow_abi && !decl->isBitField() && !decl->getType().isVolatileQualified()) {
      const bool previous = _allow_half_value;
      _allow_half_value = true;
      const bool valid = RecursiveASTVisitor<RV64_FLOAT16_CHECKER>::TraverseFieldDecl(decl);
      _allow_half_value = previous;
      return valid;
    }
    return RecursiveASTVisitor<RV64_FLOAT16_CHECKER>::TraverseFieldDecl(decl);
  }

  // Clang resolves type-only binary16 alignment as an integer. Visit the
  // query itself without applying runtime half admission to its type operand.
  bool TraverseUnaryExprOrTypeTraitExpr(UnaryExprOrTypeTraitExpr *expr,
                                        DataRecursionQueue *queue = nullptr) {
    if (expr->getKind() == UETT_AlignOf && expr->isArgumentType() &&
        expr->getArgumentType()->isFloat16Type())
      return WalkUpFromUnaryExprOrTypeTraitExpr(expr);
    return RecursiveASTVisitor<RV64_FLOAT16_CHECKER>::TraverseUnaryExprOrTypeTraitExpr(expr, queue);
  }

  // Admit scalar binary16 type locations in the validated source scope.
  bool VisitTypeLoc(TypeLoc location) {
    const QualType type = location.getType();
    return Check_Complex_Component(type, location.getBeginLoc()) &&
           (!type->isFloat16Type() || _allow_half_value || Reject(location.getBeginLoc()));
  }

  // The enclosing complex type owns its binary16 component location. A
  // standalone scalar half still passes through its own admission checks.
  template <typename... Options>
  bool TraverseComplexTypeLoc(ComplexTypeLoc location, Options... options) {
    if (_allow_complex_half && RV64_Is_Complex_Binary16(location.getType()))
      return true;
    return RecursiveASTVisitor<RV64_FLOAT16_CHECKER>::TraverseComplexTypeLoc(location, options...);
  }

  // A direct call can use the ABI signature Clang retained on a C definition
  // even when its callee expression has no prototype. Check the arguments
  // after Clang's default promotions, which leave binary16 unchanged.
  bool Matches_Known_C_Definition(const CallExpr *call, const FunctionDecl *callee) const {
    if (!callee || !callee->getDefinition())
      return false;
    const auto *signature = callee->getType()->getAs<FunctionProtoType>();
    if (!signature || signature->getCallConv() != CC_C || signature->isVariadic() ||
        call->getNumArgs() != signature->getNumParams()) {
      return false;
    }
    for (unsigned index = 0; index < call->getNumArgs(); ++index) {
      if (!_context.hasSameUnqualifiedType(call->getArg(index)->getType(),
                                           signature->getParamType(index)))
        return false;
    }
    return true;
  }

  // Validate half calls against a C prototype or a known C definition's
  // fixed ABI signature. Sign builtins consume the original half operands.
  // The complex constructor owns literal and extracted lanes.
  bool TraverseCallExpr(CallExpr *expr) {
    const FunctionDecl *callee = expr->getDirectCallee();
    if (_allow_half_value && RV64_Binary16_Sign_Builtin(expr) != RV64_BINARY16_SIGN_NONE) {
      for (unsigned index = 0; index < expr->getNumArgs(); ++index) {
        if (!TraverseStmt(const_cast<Expr *>(RV64_Binary16_Sign_Argument(expr, index))))
          return false;
      }
      return true;
    }
    if (_allow_complex_half && RV64_Is_Complex_Binary16(expr->getType()) &&
        callee && callee->getBuiltinID() == Builtin::BI__builtin_complex) {
      for (const Expr *arg : expr->arguments()) {
        const Expr *value = arg->IgnoreParenImpCasts();
        if (const auto *lane = dyn_cast<UnaryOperator>(value)) {
          if ((lane->getOpcode() == UO_Real || lane->getOpcode() == UO_Imag) &&
              RV64_Is_Complex_Binary16(lane->getSubExpr()->getType())) {
            if (!TraverseStmt(const_cast<Expr *>(lane->getSubExpr())))
              return false;
            continue;
          }
        }
        Expr::EvalResult result;
        if (!arg->EvaluateAsRValue(result, callee->getASTContext()) || !result.Val.isFloat())
          return Reject(arg->getExprLoc());
      }
      return true;
    }
    bool uses_half = expr->getType()->isFloat16Type();
    for (const Expr *arg : expr->arguments())
      uses_half |= arg->getType()->isFloat16Type();
    if (uses_half) {
      QualType type = expr->getCallee()->getType();
      if (type->isPointerType())
        type = type->getPointeeType();
      const auto *proto = type->getAs<FunctionProtoType>();
      const bool known_definition = type->getAs<FunctionNoProtoType>() &&
                                    Matches_Known_C_Definition(expr, callee);
      if (!_allow_half_value || !(known_definition || (proto && proto->getCallConv() == CC_C)))
        return Reject(expr->getExprLoc());
    }
    return RecursiveASTVisitor<RV64_FLOAT16_CHECKER>::TraverseCallExpr(expr);
  }

  // Validate complex types on a referenced function even when its system
  // prototype required no mapped declaration of its own.
  bool
  VisitDeclRefExpr(DeclRefExpr *expr)
  {
    const auto *function = dyn_cast<FunctionDecl>(expr->getDecl());
    if (!function)
      return true;
    if (!Check_Complex_Component(function->getReturnType(), expr->getExprLoc()))
      return false;
    for (const ParmVarDecl *param : function->parameters()) {
      if (!Check_Complex_Component(param->getType(), expr->getExprLoc()))
        return false;
    }
    return true;
  }

  // The RV64 pointer cursor supports scalar arguments occupying one XLEN slot.
  bool VisitVAArgExpr(VAArgExpr *expr) {
    const QualType type = expr->getType();
    if (type->isDependentType())
      return true;
    if (_allow_abi && !type.isVolatileQualified() &&
        (type->isIntegerType() || type->isPointerType() ||
         type->isFloat16Type() || type->isSpecificBuiltinType(BuiltinType::Double)) &&
        expr->getSubExpr()->isLValue() && _context.getTypeSize(type) <= 64 &&
        _context.getTypeAlign(type) <= 64)
      return true;
    const unsigned id = _diags.getCustomDiagID(
        DiagnosticsEngine::Error, "RISC-V clang2whirl supports only one-slot scalar va_arg at -O0");
    _diags.Report(expr->getExprLoc(), id);
    return false;
  }

  // Admit a read of a directly named non-TLS binary16 global. The
  // lvalue-to-rvalue conversion owns the qualified reference.
  bool TraverseImplicitCastExpr(ImplicitCastExpr *expr, DataRecursionQueue *queue = nullptr) {
    if (_allow_half_value && expr->getCastKind() == CK_LValueToRValue) {
      const Expr *operand = expr->getSubExpr();
      const QualType type = operand->getType();
      if (type->isFloat16Type() && type.isVolatileQualified()) {
        const auto *ref = dyn_cast<DeclRefExpr>(operand->IgnoreParens());
        const auto *var = ref ? dyn_cast<VarDecl>(ref->getDecl()) : nullptr;
        if (var && var->isFileVarDecl() && !var->isStaticDataMember() &&
            var->getTLSKind() == VarDecl::TLS_None)
          return WalkUpFromImplicitCastExpr(expr);
      }
    }
    return RecursiveASTVisitor<RV64_FLOAT16_CHECKER>::TraverseImplicitCastExpr(expr, queue);
  }

  // Check both floating representations on typed expressions. Volatile
  // scalar binary16 references here require a directly named automatic
  // local. Reads of named globals are checked at the lvalue-to-rvalue cast.
  // Unary signs operate on the binary16 payload, including a runtime value.
  // Compound arithmetic can update a binary16 storage object.
  // Clang's dependent parenthesized initializer lists can be untyped.
  bool VisitExpr(Expr *expr) {
    const QualType type = expr->getType();
    if (_allow_complex_half && RV64_Is_Complex_Binary16(type)) {
      if (const auto *cast = dyn_cast<ImplicitCastExpr>(expr)) {
        if (!RV64_Is_Complex_Binary16(cast->getSubExpr()->getType()))
          return Reject(expr->getExprLoc());
      }
      const Expr *value = expr->IgnoreParenImpCasts();
      if (const auto *reference = dyn_cast<DeclRefExpr>(value)) {
        const auto *variable = dyn_cast<VarDecl>(reference->getDecl());
        return (variable && !type.isVolatileQualified() &&
                (variable->hasLocalStorage() ||
                 (variable->isFileVarDecl() && variable->getTLSKind() == VarDecl::TLS_None))) ||
               Reject(expr->getExprLoc());
      }
      if (isa<CallExpr>(value))
        return true;
      if (const auto *binary = dyn_cast<BinaryOperator>(value)) {
        const auto op = binary->getOpcode();
        if (op == BO_Assign) {
          const Expr *lhs = binary->getLHS()->IgnoreParens();
          const auto *indirect = dyn_cast<UnaryOperator>(lhs);
          return isa<DeclRefExpr>(lhs) ||
                 (indirect && indirect->getOpcode() == UO_Deref && !lhs->getType().isVolatileQualified()) ||
                 Reject(expr->getExprLoc());
        }
        return ((op == BO_Add || op == BO_Sub || op == BO_Mul || op == BO_Div) &&
                RV64_Is_Complex_Binary16(binary->getLHS()->getType()) &&
                RV64_Is_Complex_Binary16(binary->getRHS()->getType())) ||
               Reject(expr->getExprLoc());
      }
      if (const auto *unary = dyn_cast<UnaryOperator>(value)) {
        const auto op = unary->getOpcode();
        return (op == UO_Plus || op == UO_Minus || op == UO_Not ||
                (op == UO_Deref && !unary->getType().isVolatileQualified())) ||
               Reject(expr->getExprLoc());
      }
      return Reject(expr->getExprLoc());
    }
    if (_allow_half_value && !type.isNull() && type->isFloat16Type()) {
      const Expr *value = expr->IgnoreParens();
      if (type.isVolatileQualified()) {
        const auto *reference = dyn_cast<DeclRefExpr>(value);
        return (reference && Is_automatic_local(dyn_cast<VarDecl>(reference->getDecl()))) ||
               Reject(expr->getExprLoc());
      }
      if (const auto *reference = dyn_cast<DeclRefExpr>(value)) {
        const auto *variable = dyn_cast<VarDecl>(reference->getDecl());
        return (variable && (variable->hasLocalStorage() ||
                 (variable->isFileVarDecl() && variable->getTLSKind() == VarDecl::TLS_None))) ||
               Reject(expr->getExprLoc());
      }
      if (const auto *conversion = dyn_cast<CastExpr>(value)) {
        const CastKind kind = conversion->getCastKind();
        if (kind == CK_LValueToRValue || (kind == CK_NoOp &&
                                        conversion->getSubExpr()->getType()->isFloat16Type()))
          return true;
        const QualType input = conversion->getSubExpr()->getType();
        return (kind == CK_FloatingCast &&
                (input->isSpecificBuiltinType(BuiltinType::Float) ||
                 input->isSpecificBuiltinType(BuiltinType::Double) ||
                 RV64_Binary16_Sign_Builtin(conversion->getSubExpr()) != RV64_BINARY16_SIGN_NONE)) ||
               (kind == CK_IntegralToFloating && input->isIntegralOrEnumerationType() &&
                _context.getTypeSize(input) <= 64) ||
               Reject(expr->getExprLoc());
      }
      if (const auto *binary = dyn_cast<BinaryOperator>(value)) {
        const BinaryOperatorKind op = binary->getOpcode();
        if (op == BO_Assign && !Read_parameter(binary->getLHS()))
          return true;
        if (const auto *compound = dyn_cast<CompoundAssignOperator>(binary)) {
          const auto arithmetic = BinaryOperator::getOpForCompoundAssignment(op);
          const QualType computation = compound->getComputationResultType();
          return (RV64_Binary16_Arithmetic(arithmetic) != OPERATOR_UNKNOWN &&
                  !Read_parameter(compound->getLHS()) &&
                  (computation->isFloat16Type() ||
                   computation->isSpecificBuiltinType(BuiltinType::Float) ||
                   computation->isSpecificBuiltinType(BuiltinType::Double))) ||
                 Reject(compound->getExprLoc());
        }
        // Children still have to pass the ordinary half-value admission checks.
        return (RV64_Binary16_Arithmetic(op) != OPERATOR_UNKNOWN &&
                binary->getLHS()->getType()->isFloat16Type() &&
                binary->getRHS()->getType()->isFloat16Type()) ||
               Reject(expr->getExprLoc());
      }
      if (const auto *sign = dyn_cast<UnaryOperator>(value)) {
        const auto op = sign->getOpcode();
        return op == UO_Deref || op == UO_Minus || op == UO_Plus ||
               Reject(expr->getExprLoc());
      }
      return isa<FloatingLiteral, CallExpr, ArraySubscriptExpr, MemberExpr, VAArgExpr,
                 ConditionalOperator>(value) ||
             Reject(expr->getExprLoc());
    }
    return Check_Complex_Component(type, expr->getExprLoc()) &&
           (type.isNull() || !type->isFloat16Type() || Reject(expr->getExprLoc()));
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

// Skip emission after errors. Validate RVV, complex and binary16 uses on
// RV64 before lowering declarations into WHIRL.
bool
WhirlGenConsumer::HandleTopLevelDecl(DeclGroupRef D) {
  TRACE_FUNC();
  if (!_pending_output || Builder.DiagEngine().hasErrorOccurred())
    return true;
#ifdef TARG_RISCV64
#if LLVM_VERSION_MAJOR >= 19
  if (Has_RV64_RVV(*Builder.Context())) {
    RV64_RVV_CHECKER checker(Builder.DiagEngine());
    for (Decl *decl : D) {
      if (!checker.TraverseDecl(decl))
        return true;
    }
  }
#endif
  const bool unoptimized = CodeGenOpts.OptimizationLevel == 0;
  const TargetInfo &target = Builder.Context()->getTargetInfo();
  const bool scalar_half_abi = target.getABI() == "lp64d" ||
      (target.getABI() == "lp64" && target.hasFeature("f") && target.hasFeature("d"));
  RV64_FLOAT16_CHECKER checker(*Builder.Context(), unoptimized && scalar_half_abi, unoptimized);
  for (Decl *decl : D) {
    if (!checker.TraverseDecl(decl))
      return true;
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

// Validate late RV64 instantiations, then publish the successfully lowered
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
  if (!RV64_FLOAT16_CHECKER(*Builder.Context(), false).TraverseDecl(D))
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


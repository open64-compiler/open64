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
  DiagnosticsEngine &_diags;
  bool _allow_abi;
  bool _allow_complex_half;
  bool _allow_half_store = false;

  // Stop at the first binary16 use outside the supported storage and ABI paths.
  bool Reject(SourceLocation location) {
    const unsigned id = _diags.getCustomDiagID(
        DiagnosticsEngine::Error,
        "RISC-V clang2whirl supports _Float16 only for standalone globals and "
        "-O0 LP64D register arguments and returns in scalar leaf or forwarding functions");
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

  // Check the register-only subset supported by RV64 CG. Limit each register
  // bank separately so an F8 carrier cannot fall back to an integer or stack slot.
  bool
  Is_abi_function(const FunctionDecl *decl) const
  {
    const auto *proto = decl->getType()->getAs<FunctionProtoType>();
    if (!_allow_abi || !proto || proto->isVariadic() || proto->getCallConv() != CC_C ||
        decl->getStorageClass() == SC_Static || decl->hasAttrs() ||
        decl->getTemplatedKind() != FunctionDecl::TK_NonTemplate ||
        (decl->getASTContext().getLangOpts().CPlusPlus && !decl->isExternC()) ||
        !decl->getReturnType()->isFloat16Type())
      return false;

    unsigned fp_count = 0, int_count = 0;
    for (const ParmVarDecl *parm : decl->parameters()) {
      QualType type = parm->getType();
      if (type.hasQualifiers() || parm->hasDefaultArg())
        return false;
      type = type.getCanonicalType().getUnqualifiedType();
      if (type->isFloat16Type() || type->isSpecificBuiltinType(BuiltinType::Float) ||
          type->isSpecificBuiltinType(BuiltinType::Double)) {
        ++fp_count;
      } else if (type->isSpecificBuiltinType(BuiltinType::UInt) ||
                 (type->isIntegerType() && decl->getASTContext().getTypeSize(type) == 64)) {
        ++int_count;
      } else {
        return false;
      }
    }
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

  // Admit one unchanged half value or one direct call with the same argument
  // registers. A literal needs a compile-time binary16 value for boxing.
  bool
  Is_abi_return(const FunctionDecl *decl, const Expr *value) const
  {
    if (!value || !value->getType()->isFloat16Type())
      return false;
    if (const ParmVarDecl *parm = Read_parameter(value))
      return parm->getDeclContext() == decl && parm->getType()->isFloat16Type();
    if (const auto *call = dyn_cast<CallExpr>(value->IgnoreParens())) {
      const FunctionDecl *callee = call->getDirectCallee();
      if (!callee || !Is_abi_function(callee) ||
          call->getNumArgs() != decl->getNumParams() ||
          decl->getType().getCanonicalType() != callee->getType().getCanonicalType())
        return false;
      for (unsigned i = 0; i < call->getNumArgs(); ++i) {
        if (Read_parameter(call->getArg(i)) != decl->getParamDecl(i))
          return false;
      }
      return true;
    }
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

  // Recognize one operation on two incoming binary16 operands. Arithmetic
  // results narrow back to binary16, and comparisons return an ordinary int.
  bool
  Is_binary16_operation(const FunctionDecl *decl) const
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
    if (binary->isComparisonOp() && binary->getOpcode() != BO_Cmp)
      return decl->getReturnType()->isSpecificBuiltinType(BuiltinType::Int);
    return decl->getReturnType()->isFloat16Type() &&
           (binary->getOpcode() == BO_Add || binary->getOpcode() == BO_Sub ||
            binary->getOpcode() == BO_Mul || binary->getOpcode() == BO_Div);
  }

public:
  // Report source diagnostics through the active Clang invocation.
  RV64_FLOAT16_CHECKER(DiagnosticsEngine &diags, bool allow_abi, bool allow_complex_half = false)
    : _diags(diags), _allow_abi(allow_abi), _allow_complex_half(allow_complex_half) {}

  // A system prototype that requires no definition can stay in Clang's
  // declaration table. Check its complex ABI types when an expression uses it.
  // Validate binary16 register definitions before bypassing generic checks.
  bool TraverseFunctionDecl(FunctionDecl *decl) {
    if (!decl->doesThisDeclarationHaveABody() &&
        !decl->doesDeclarationForceExternallyVisibleDefinition() &&
        decl->getASTContext().getSourceManager().isInSystemHeader(decl->getLocation())) {
      return true;
    }
    if (Is_binary16_operation(decl))
      return true;
    if (!decl->getReturnType()->isFloat16Type()) {
      const bool previous = _allow_half_store;
      _allow_half_store = _allow_abi && decl->getReturnType()->isVoidType() &&
          !decl->getASTContext().getLangOpts().CPlusPlus && decl->hasPrototype() && !decl->isVariadic();
      const bool valid = RecursiveASTVisitor<RV64_FLOAT16_CHECKER>::TraverseFunctionDecl(decl);
      _allow_half_store = previous;
      return valid;
    }
    if (!Is_abi_function(decl))
      return Reject(decl->getLocation());
    if (!decl->doesThisDeclarationHaveABody())
      return true;
    const auto *body = dyn_cast<CompoundStmt>(decl->getBody());
    if (!body || body->size() != 1)
      return Reject(decl->getLocation());
    const auto *ret = dyn_cast<ReturnStmt>(*body->body_begin());
    return (ret && Is_abi_return(decl, ret->getRetValue())) ||
           Reject((*body->body_begin())->getBeginLoc());
  }

  // Pass a pointer to binary16 storage as an ordinary address. Individual
  // uses of the pointee are still checked before the mapper sees them.
  bool
  TraverseParmVarDecl(ParmVarDecl *decl)
  {
    const auto *pointer = decl->getType()->getAs<clang::PointerType>();
    if (_allow_half_store && pointer && pointer->getPointeeType()->isFloat16Type())
      return true;
    return RecursiveASTVisitor<RV64_FLOAT16_CHECKER>::TraverseParmVarDecl(decl);
  }

  // Admit a GCC-style single-precision expression built only from indexed
  // binary16 parameter loads. Visit index expressions with the normal checks.
  bool
  Check_half_store_value(Expr *expr)
  {
    if (auto *binary = dyn_cast<BinaryOperator>(expr->IgnoreParens())) {
      if (!binary->getType()->isFloat16Type() ||
          (binary->getOpcode() != BO_Add && binary->getOpcode() != BO_Sub && binary->getOpcode() != BO_Mul))
        return false;
      return Check_half_store_value(binary->getLHS()) && Check_half_store_value(binary->getRHS());
    }
    if (auto *unary = dyn_cast<UnaryOperator>(expr->IgnoreParens())) {
      return unary->getType()->isFloat16Type() &&
             (unary->getOpcode() == UO_Plus || unary->getOpcode() == UO_Minus) &&
             Check_half_store_value(unary->getSubExpr());
    }
    auto *load = dyn_cast<ImplicitCastExpr>(expr->IgnoreParens());
    if (!load || load->getCastKind() != CK_LValueToRValue)
      return false;
    auto *element = dyn_cast<ArraySubscriptExpr>(load->getSubExpr()->IgnoreParens());
    return element && element->getType()->isFloat16Type() && Read_parameter(element->getBase()) &&
           TraverseStmt(element->getBase()) && TraverseStmt(element->getIdx());
  }

  // Admit a narrow integer conversion or simple half arithmetic stored
  // through a binary16 pointer parameter. Keep all other uses on the normal checks.
  bool
  TraverseBinaryOperator(BinaryOperator *expr)
  {
    if (_allow_half_store && expr->getOpcode() == BO_Assign && expr->getType()->isFloat16Type()) {
      auto *element = dyn_cast<ArraySubscriptExpr>(expr->getLHS()->IgnoreParens());
      auto *conversion = dyn_cast<CastExpr>(expr->getRHS()->IgnoreParens());
      const ParmVarDecl *parameter = element ? Read_parameter(element->getBase()) : nullptr;
      if (parameter) {
        if (!TraverseStmt(element->getBase()) || !TraverseStmt(element->getIdx()))
          return false;
        if (conversion && conversion->getCastKind() == CK_IntegralToFloating) {
          Expr *input = conversion->getSubExpr();
          if (input->getType()->isIntegerType() && parameter->getASTContext().getTypeSize(input->getType()) <= 16)
            return TraverseStmt(input);
        } else if (Check_half_store_value(expr->getRHS())) {
          return true;
        }
        return Reject(expr->getRHS()->getExprLoc());
      }
    }
    return RecursiveASTVisitor<RV64_FLOAT16_CHECKER>::TraverseBinaryOperator(expr);
  }

  // File-scope objects use constant initialization. An ordinary complex
  // binary16 local uses the same two-halfword layout for runtime expressions.
  bool TraverseVarDecl(VarDecl *decl) {
    const bool complex_half = RV64_Is_Complex_Binary16(decl->getType());
    if (!complex_half && !decl->getType()->isFloat16Type())
      return RecursiveASTVisitor<RV64_FLOAT16_CHECKER>::TraverseVarDecl(decl);
    if (complex_half && _allow_complex_half && decl->isLocalVarDecl() &&
        decl->hasLocalStorage() && !decl->getType().isVolatileQualified())
      return RecursiveASTVisitor<RV64_FLOAT16_CHECKER>::TraverseVarDecl(decl);
    if (!decl->isFileVarDecl() || decl->isStaticDataMember() ||
        decl->getTLSKind() != VarDecl::TLS_None)
      return Reject(decl->getLocation());
    if (decl->hasInit()) {
      const APValue *value = decl->evaluateValue();
      if (!value || (complex_half ? !value->isComplexFloat() : !value->isFloat()) ||
          !decl->getInit()->isConstantInitializer(decl->getASTContext(), false))
        return Reject(decl->getLocation());
    }
    return true;
  }

  // Check canonical complex component types even through a typedef.
  // Scalar binary16 declarations must enter through a validated path.
  bool VisitTypeLoc(TypeLoc location) {
    const QualType type = location.getType();
    return Check_Complex_Component(type, location.getBeginLoc()) &&
           (!type->isFloat16Type() || Reject(location.getBeginLoc()));
  }

  // The enclosing complex type owns its binary16 component location. A
  // standalone scalar half still passes through its own admission checks.
  template <typename... Options>
  bool TraverseComplexTypeLoc(ComplexTypeLoc location, Options... options) {
    if (_allow_complex_half && RV64_Is_Complex_Binary16(location.getType()))
      return true;
    return RecursiveASTVisitor<RV64_FLOAT16_CHECKER>::TraverseComplexTypeLoc(location, options...);
  }

  // In a half constructor, a lane can be a literal or extracted from an
  // admitted complex value. Validate that source before mapping the operand.
  bool TraverseCallExpr(CallExpr *expr) {
    const FunctionDecl *callee = expr->getDirectCallee();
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

  // Check both floating representations on typed expressions. Clang's
  // dependent parenthesized initializer lists can be untyped.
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
        return (variable && variable->hasLocalStorage() && !type.isVolatileQualified()) ||
               Reject(expr->getExprLoc());
      }
      if (isa<CallExpr>(value))
        return true;
      if (const auto *binary = dyn_cast<BinaryOperator>(value)) {
        const auto op = binary->getOpcode();
        if (op == BO_Assign)
          return isa<DeclRefExpr>(binary->getLHS()->IgnoreParens()) || Reject(expr->getExprLoc());
        return ((op == BO_Add || op == BO_Sub || op == BO_Mul || op == BO_Div) &&
                RV64_Is_Complex_Binary16(binary->getLHS()->getType()) &&
                RV64_Is_Complex_Binary16(binary->getRHS()->getType())) ||
               Reject(expr->getExprLoc());
      }
      if (const auto *unary = dyn_cast<UnaryOperator>(value)) {
        const auto op = unary->getOpcode();
        return (op == UO_Plus || op == UO_Minus || op == UO_Not) || Reject(expr->getExprLoc());
      }
      return Reject(expr->getExprLoc());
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
  RV64_FLOAT16_CHECKER checker(Builder.DiagEngine(), unoptimized &&
                             Builder.Context()->getTargetInfo().getABI() == "lp64d", unoptimized);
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
  if (!RV64_FLOAT16_CHECKER(Builder.DiagEngine(), false).TraverseDecl(D))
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


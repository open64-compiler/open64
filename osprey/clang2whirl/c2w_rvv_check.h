/*
 * The RV64 Clang frontend validates source RVV values and calls before
 * conversion into mapped WHIRL. Typedefs may be imported from Clang headers.
 * See osprey/clang2whirl/README.md for the RVV compile-screen contract.
 */

#ifndef CLANG2WHIRL_RVV_CHECK_H
#define CLANG2WHIRL_RVV_CHECK_H

#include "clang/AST/RecursiveASTVisitor.h"

namespace wgen {

class RV64_RVV_CHECKER : public clang::RecursiveASTVisitor<RV64_RVV_CHECKER> {
  clang::DiagnosticsEngine &_diags;

  // Report a source-located error and stop traversal without lowering the use.
  bool Reject(clang::SourceLocation location);

public:
  // Borrow the active compiler diagnostics for the duration of this traversal.
  explicit RV64_RVV_CHECKER(clang::DiagnosticsEngine &diags) : _diags(diags) {}

  // Inspect instantiated bodies because the mapper can emit them later.
  inline bool shouldVisitTemplateInstantiations() const { return true; }

  // Check concrete storage, parameters, and declarations of RVV values.
  bool VisitValueDecl(clang::ValueDecl *decl);

  // A function's own type differs from the type of the value it returns.
  bool VisitFunctionDecl(clang::FunctionDecl *decl);

  // Check expression types and builtins with only scalar operands and results.
  bool VisitExpr(clang::Expr *expr);
};

} // namespace wgen

#endif

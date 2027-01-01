//
// Copyright (C) 2019-2022 Xcalibyte (Shenzhen) Limited.
//

//===-- cc1_main.cpp - Clang CC1 Compiler Frontend ------------------------===//
//
//                     The LLVM Compiler Infrastructure
//
// This file is distributed under the University of Illinois Open Source
// License. See LICENSE.TXT for details.
//
//===----------------------------------------------------------------------===//
//
// This is the entry point to the clang -cc1 functionality, which implements the
// core compiler functionality along with a number of additional tools for
// demonstration and testing purposes.
//
//===----------------------------------------------------------------------===//

#include "clanginc.h"
#include "llvm/Option/Arg.h"

#ifndef CLANG_2_WHIRL
#include "clang/CodeGen/ObjectFilePCHContainerOperations.h"
#endif

#include "clang/Config/config.h"
#include "clang/Basic/Stack.h"
#include "clang/Driver/DriverDiagnostic.h"
#if LLVM_VERSION_MAJOR >= 23
#include "clang/Options/Options.h"
#include "clang/Options/OptionUtils.h"
#else
#include "clang/Driver/Options.h"
#endif
#include "clang/Frontend/CompilerInstance.h"
#include "clang/Frontend/CompilerInvocation.h"
#include "clang/Frontend/FrontendDiagnostic.h"
#include "clang/Frontend/TextDiagnosticBuffer.h"
#include "clang/Frontend/TextDiagnosticPrinter.h"
#include "clang/Frontend/Utils.h"
#include "clang/FrontendTool/Utils.h"
#include "llvm/ADT/Statistic.h"
#include "llvm/Config/llvm-config.h"
#include "llvm/Support/MemoryBuffer.h"

#ifndef CLANG_2_WHIRL
#include "llvm/LinkAllPasses.h"
#endif

#include "llvm/Option/ArgList.h"
#include "llvm/Option/OptTable.h"
#include "llvm/Support/Compiler.h"
#include "llvm/Support/ErrorHandling.h"
#include "llvm/Support/ManagedStatic.h"
#include "llvm/Support/Signals.h"

#ifndef CLANG_2_WHIRL
#include "llvm/Support/TargetSelect.h"
#endif

#include "llvm/Support/Timer.h"
#include "llvm/Support/raw_ostream.h"
#include <cstdio>

#include "defs.h"
#include "flags.h"

#ifdef TARG_RISCV64
#include "clang/Basic/TargetOptions.h"
#include "clang/Lex/PreprocessorOptions.h"
#include "../common/com/RISCV64/riscv_scalar_align.h"
#endif

#ifdef CLANG_HAVE_RLIMITS

#include <sys/resource.h>

#endif

#if LLVM_VERSION_MAJOR >= 11 && LLVM_VERSION_MAJOR < 19
// Older LLVM links may need a placeholder for the driver's LLVM option.
namespace llvm {
static cl::opt<bool> PGOWarnMisExpect(
    "pgo-warn-misexpect", cl::init(false), cl::Hidden,
    cl::desc("Use this option to turn on/off "
             "warnings about incorrect usage of llvm.expect intrinsics."));
}
#endif

using namespace clang;
using namespace llvm::opt;

//===----------------------------------------------------------------------===//
// Main driver
//===----------------------------------------------------------------------===//

#if LLVM_VERSION_MAJOR >= 14
static void LLVMErrorHandler(void *UserData, const char *Message,
#else
static void LLVMErrorHandler(void *UserData, const std::string &Message,
#endif
                             bool GenCrashDiag) {
  DiagnosticsEngine &Diags = *static_cast<DiagnosticsEngine *>(UserData);
  
  Diags.Report(diag::err_fe_error_backend) << Message;
  
  // Run the interrupt handlers to make sure any special cleanups get done, in
  // particular that we remove files registered with RemoveFileOnSignal.
  llvm::sys::RunInterruptHandlers();
  
  // We cannot recover from llvm errors.  When reporting a fatal error, exit
  // with status 70 to generate crash diagnostics.  For BSD systems this is
  // defined as an internal software error.  Otherwise, exit with status 1.
  exit(GenCrashDiag ? 70 : 1);
}

#ifdef LINK_POLLY_INTO_TOOLS
namespace polly {
void initializePollyPasses(llvm::PassRegistry &Registry);
}
#endif

#ifdef CLANG_HAVE_RLIMITS
#if defined(__linux__) && defined(__PIE__)
static size_t getCurrentStackAllocation() {
  // If we can't compute the current stack usage, allow for 512K of command
  // line arguments and environment.
  size_t Usage = 512 * 1024;
  if (FILE *StatFile = fopen("/proc/self/stat", "r")) {
    // We assume that the stack extends from its current address to the end of
    // the environment space. In reality, there is another string literal (the
    // program name) after the environment, but this is close enough (we only
    // need to be within 100K or so).
    unsigned long StackPtr, EnvEnd;
    // Disable silly GCC -Wformat warning that complains about length
    // modifiers on ignored format specifiers. We want to retain these
    // for documentation purposes even though they have no effect.
#if defined(__GNUC__) && !defined(__clang__)
#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Wformat"
#endif
    if (fscanf(StatFile,
               "%*d %*s %*c %*d %*d %*d %*d %*d %*u %*lu %*lu %*lu %*lu %*lu "
               "%*lu %*ld %*ld %*ld %*ld %*ld %*ld %*llu %*lu %*ld %*lu %*lu "
               "%*lu %*lu %lu %*lu %*lu %*lu %*lu %*lu %*llu %*lu %*lu %*d %*d "
               "%*u %*u %*llu %*lu %*ld %*lu %*lu %*lu %*lu %*lu %*lu %lu %*d",
               &StackPtr, &EnvEnd) == 2) {
#if defined(__GNUC__) && !defined(__clang__)
#pragma GCC diagnostic pop
#endif
      Usage = StackPtr < EnvEnd ? EnvEnd - StackPtr : StackPtr - EnvEnd;
    }
    fclose(StatFile);
  }
  return Usage;
}

#include <alloca.h>

LLVM_ATTRIBUTE_NOINLINE
static void ensureStackAddressSpace() {
  // Linux kernels prior to 4.1 will sometimes locate the heap of a PIE binary
  // relatively close to the stack (they are only guaranteed to be 128MiB
  // apart). This results in crashes if we happen to heap-allocate more than
  // 128MiB before we reach our stack high-water mark.
  //
  // To avoid these crashes, ensure that we have sufficient virtual memory
  // pages allocated before we start running.
  size_t Curr = getCurrentStackAllocation();
  const int kTargetStack = DesiredStackSize - 256 * 1024;
  if (Curr < kTargetStack) {
    volatile char *volatile Alloc =
        static_cast<volatile char *>(alloca(kTargetStack - Curr));
    Alloc[0] = 0;
    Alloc[kTargetStack - Curr - 1] = 0;
  }
}
#else

static void ensureStackAddressSpace() {}

#endif

/// Attempt to ensure that we have at least 8MiB of usable stack space.
static void ensureSufficientStack() {
  struct rlimit rlim;
  if (getrlimit(RLIMIT_STACK, &rlim) != 0)
    return;
  
  // Increase the soft stack limit to our desired level, if necessary and
  // possible.
  if (rlim.rlim_cur != RLIM_INFINITY &&
      rlim.rlim_cur < rlim_t(DesiredStackSize)) {
    // Try to allocate sufficient stack.
    if (rlim.rlim_max == RLIM_INFINITY ||
        rlim.rlim_max >= rlim_t(DesiredStackSize))
      rlim.rlim_cur = DesiredStackSize;
    else if (rlim.rlim_cur == rlim.rlim_max)
      return;
    else
      rlim.rlim_cur = rlim.rlim_max;
    
    if (setrlimit(RLIMIT_STACK, &rlim) != 0 ||
        rlim.rlim_cur != DesiredStackSize)
      return;
  }
  
  // We should now have a stack of size at least DesiredStackSize. Ensure
  // that we can actually use that much, if necessary.
  ensureStackAddressSpace();
}

#else
static void ensureSufficientStack() {}
#endif

#ifdef TARG_RISCV64
// Publish GCC-compatible extension versions before user macro overrides.
// The driver supplies the base hardware features separately from the ISA spec.
static void
Add_RISCV_Version_Macros(CompilerInstance &clang, llvm::StringRef spec, bool zihintntl)
{
  auto &macros = clang.getPreprocessorOpts().Macros;
  macros.insert(macros.begin(), std::make_pair("__riscv_arch_test=1", false));
  const bool old_spec = spec == "2.2";
  const auto &options = clang.getTargetOpts();
  if (old_spec && options.ABI != "ilp32e" && options.ABI != "lp64e") {
    // Clang already defines I 2.1. Replace it before command-line -D/-U.
    macros.insert(macros.begin(), {{"__riscv_i", true}, {"__riscv_i=2000000", false}});
  }
  const char *const names[] = {"m", "a", "f", "d", "c"};
  const char *const versions[] = {"2000000", "2001000", "2002000", "2002000", "2000000"};
  const auto &features = clang.getTargetOpts().FeaturesAsWritten;
  bool has_d = false;
  for (unsigned index = 0; index < sizeof(names) / sizeof(names[0]); ++index) {
    for (auto feature = features.rbegin(); feature != features.rend(); ++feature) {
      const llvm::StringRef flag(*feature);
      if (flag.size() > 1 && flag.drop_front() == names[index]) {
        if (flag.front() == '+') {
          has_d |= flag == "+d";
          const std::string macro = std::string("__riscv_") + names[index] + "=" +
              (old_spec ? "2000000" : versions[index]);
          macros.insert(macros.begin(), std::make_pair(macro, false));
        }
        break;
      }
    }
  }
  if (zihintntl || has_d) {
    macros.insert(macros.begin(), std::make_pair("__riscv_zicsr=2000000", false));
    macros.insert(macros.begin(), std::make_pair("__riscv_zifencei=2000000", false));
  }
  if (zihintntl) {
    macros.insert(macros.begin(), std::make_pair("__riscv_zihintntl=1000000", false));
  }
}

// Declare GCC-compatible scalar call and enabled RISC-V builtin spellings for Sema.
// Half rounding fallbacks use typed external calls. Native Clang declarations
// take precedence and the other compatibility names retain their own lowering.
static void
Add_RISCV_Compatibility_Builtins(CompilerInstance &clang, bool rv32)
{
  const auto &features = clang.getTargetOpts().FeaturesAsWritten;
  auto enabled = [&](llvm::StringRef name) {
    for (auto feature = features.rbegin(); feature != features.rend(); ++feature) {
      llvm::StringRef flag(*feature);
      if (flag.size() > 1 && flag.drop_front() == name)
        return flag.front() == '+';
    }
    return false;
  };
  std::string declarations =
      "#if !__has_builtin(__builtin_apply)\n"
      "void *__builtin_apply(void *, void *, unsigned long);\n"
      "#endif\n";
  if (!rv32) {
    declarations +=
        "#if !__has_builtin(__builtin_exit)\n"
        "void __builtin_exit(int) __attribute__((__noreturn__));\n"
        "#endif\n"
        "int __builtin_iceil(double);\n"
        "int __builtin_iceilf(float);\n"
        "long __builtin_lceil(double);\n"
        "long __builtin_lceilf(float);\n"
        "long long __builtin_llceil(double);\n"
        "long long __builtin_llceilf(float);\n"
        "int __builtin_ifloor(double);\n"
        "int __builtin_ifloorf(float);\n"
        "long __builtin_lfloor(double);\n"
        "long __builtin_lfloorf(float);\n"
        "long long __builtin_llfloor(double);\n"
        "long long __builtin_llfloorf(float);\n"
        "int __builtin_irint(double);\n"
        "int __builtin_irintf(float);\n"
        "int __builtin_iround(double);\n"
        "int __builtin_iroundf(float);\n";
#if LLVM_VERSION_MAJOR >= 19
    // Give Sema the real parameter and result types before it sees any use.
    // In particular, implicit int and default argument promotions lose the ABI.
#define C2W_HALF_ROUNDING(name, result, kind) \
    declarations += "#if defined(__FLT16_MANT_DIG__) && !__has_builtin(__builtin_" #name ")\n" \
                    #result " __builtin_" #name "(_Float16);\n#endif\n";
#include "c2w_half_rounding.def"
#undef C2W_HALF_ROUNDING
#endif
  }
  // The pack and CMO operand types are XLEN or pointers on either width.
  if (enabled("zbkb")) {
    declarations +=
        "unsigned long __builtin_riscv_pack(unsigned long, unsigned long);\n"
        "unsigned long __builtin_riscv_packh(unsigned long, unsigned long);\n";
    if (!rv32)
      declarations += "unsigned long __builtin_riscv_packw(unsigned long, unsigned long);\n";
  }
  if (enabled("zicbom"))
    declarations +=
        "void __builtin_riscv_zicbom_cbo_clean(const volatile void *);\n"
        "void __builtin_riscv_zicbom_cbo_flush(const volatile void *);\n"
        "void __builtin_riscv_zicbom_cbo_inval(const volatile void *);\n";
  if (enabled("zicboz"))
    declarations += "void __builtin_riscv_zicboz_cbo_zero(volatile void *);\n";
  if (enabled("zicbop"))
    declarations += "int __builtin_riscv_zicbop_cbo_prefetchi(unsigned long);\n";
  if (rv32) {
    // Clang provides part of XCValu with different prototypes. Use private
    // names so Sema type-checks both families using the same GCC-compatible
    // types. A missing ISA feature leaves the private name undeclared.
    const bool xcvalu = enabled("xcvalu");
    const bool xcvmac = enabled("xcvmac");
#define CORE_V_BUILTIN(isa, id, suffix, result, params, kind, form, top, alternate) \
    declarations += "#define __builtin_riscv_cv_" #suffix " __open64_corev_" #suffix "\n"; \
    if (isa) declarations += #result " __open64_corev_" #suffix #params ";\n";
#include "RISCV64/corev_builtins.def"
#undef CORE_V_BUILTIN
    // Sema applies normal object-pointer conversions to the GCC prototype.
    if (enabled("xcvelw"))
      declarations +=
          "#define __builtin_riscv_cv_elw_elw __open64_corev_elw_elw\n"
          "unsigned int __open64_corev_elw_elw(void *);\n";
  }
  if (declarations.empty()) return;
  const char *header = "/__open64_riscv_compat_builtins.h";
  auto &opts = clang.getPreprocessorOpts();
  if (clang.getLangOpts().CPlusPlus)
    declarations = "extern \"C\" {\n" + declarations + "}\n";
  opts.addRemappedFile(header, llvm::MemoryBuffer::getMemBufferCopy(declarations, header).release());
  opts.Includes.insert(opts.Includes.begin(), header);
}
#endif

// Apply only the construction-time switch. Keep the original value and
// occurrence order so the shared OPT parser owns Boolean and override rules.
static void
Process_whirl_options(llvm::StringRef members)
{
  while (!members.empty()) {
    auto part = members.split(':');
    members = part.second;
    std::string name = part.first.split('=').first.lower();
    if (name.size() >= sizeof("wn_simp") - 1 &&
        llvm::StringRef("wn_simplify").take_front(name.size()) == name) {
      std::string option = "OPT:" + part.first.str();
      Process_Command_Line_Group(&option[0], Common_Option_Groups);
    }
  }
}

// Clang sees -OPT: as a joined -O argument. Use its cc1 option boundaries
// to distinguish real groups from values such as an output path after -o.
// Borrow the original strings and leave all Clang diagnostics to cc1.
static ArrayRef<const char *>
Separate_whirl_options(ArrayRef<const char *> args,
                       llvm::SmallVectorImpl<const char *> &remaining)
{
  if (!llvm::any_of(args, [](const char *arg) {
        return llvm::StringRef(arg).take_front(5) == "-OPT:";
      }))
    return args;

  unsigned missing_index, missing_count;
#if LLVM_VERSION_MAJOR >= 23
  namespace opts = clang::options;
  const OptTable &table = clang::getDriverOptTable();
#else
  namespace opts = clang::driver::options;
#if LLVM_VERSION_MAJOR >= 11
  const OptTable &table = clang::driver::getDriverOptTable();
#else
  std::unique_ptr<OptTable> owner(clang::driver::createDriverOptTable());
  const OptTable &table = *owner;
#endif
#endif
#if LLVM_VERSION_MAJOR >= 18
  auto parsed = table.ParseArgs(args, missing_index, missing_count,
                                llvm::opt::Visibility(opts::CC1Option));
#else
  auto parsed = table.ParseArgs(args, missing_index, missing_count, opts::CC1Option);
#endif
  unsigned begin = 0;
  for (const auto *arg : parsed) {
    unsigned index = arg->getIndex();
    llvm::StringRef option(args[index]);
    if (option == "--")
      break;
    if (arg->getOption().matches(opts::OPT_O) && option.consume_front("-OPT:")) {
      remaining.append(args.begin() + begin, args.begin() + index);
      Process_whirl_options(option);
      begin = index + 1;
    }
  }
  remaining.append(args.begin() + begin, args.end());
  return remaining;
}

// Separate Open64 options before Clang validates cc1 arguments, then run
// the frontend with the selected WHIRL construction and warning policy on all targets.
int cc1_main(ArrayRef<const char *> Argv, const char *Argv0, void *MainAddr) {
  ensureSufficientStack();

  llvm::SmallVector<const char *, 32> remaining;
  Argv = Separate_whirl_options(Argv, remaining);

  // Open64's C compatibility default accepts implicit pointer/integer
  // conversions with a diagnostic. Place the default before user options
  // so an explicit -Werror=int-conversion restores strict checking.
  llvm::SmallVector<const char *, 32> compatibility_args;
  compatibility_args.push_back("-Wno-error=int-conversion");
  compatibility_args.append(Argv.begin(), Argv.end());
  Argv = compatibility_args;

  std::unique_ptr<CompilerInstance> Clang(new CompilerInstance());
  IntrusiveRefCntPtr<DiagnosticIDs> DiagID(new DiagnosticIDs());

#ifndef CLANG_2_WHIRL
  // Register the support for object-file-wrapped Clang modules.
  auto PCHOps = Clang->getPCHContainerOperations();
  PCHOps->registerWriter(llvm::make_unique<ObjectFilePCHContainerWriter>());
  PCHOps->registerReader(llvm::make_unique<ObjectFilePCHContainerReader>());
#endif
  
  // Initialize targets first, so that --version shows registered targets.
#ifndef CLANG_2_WHIRL
  llvm::InitializeAllTargets();
  llvm::InitializeAllTargetMCs();
  llvm::InitializeAllAsmPrinters();
  llvm::InitializeAllAsmParsers();
#endif

#ifdef LINK_POLLY_INTO_TOOLS
  llvm::PassRegistry &Registry = *llvm::PassRegistry::getPassRegistry();
  polly::initializePollyPasses(Registry);
#endif
  
  // Buffer diagnostics from argument parsing so that we can output them using a
  // well formed diagnostic object.
  TextDiagnosticBuffer *DiagsBuffer = new TextDiagnosticBuffer;
#if LLVM_VERSION_MAJOR >= 23
  DiagnosticOptions DiagOpts;
  DiagnosticsEngine Diags(DiagID, DiagOpts, DiagsBuffer);
#else
  IntrusiveRefCntPtr<DiagnosticOptions> DiagOpts = new DiagnosticOptions();
  DiagnosticsEngine Diags(DiagID, &*DiagOpts, DiagsBuffer);
#endif
#ifdef TARG_RISCV64
  llvm::SmallVector<const char *, 32> clang_args;
  // Reserve a slot for the final common flag before any "--" separator.
  clang_args.push_back("-fno-common");
  bool allow_common = false;
  RV64_SCALAR_ALIGNMENT alignment = RV64_SCALAR_ALIGN_DEFAULT;
  llvm::StringRef isa_spec;
  bool no_div = false;
  bool no_fdiv = false;
  bool fast_unaligned = false;
  bool medany = false;
  bool zihintntl = false;
  bool options = true;
  for (const char *arg : Argv) {
    llvm::StringRef option(arg);
    if (options && (option == "-fcommon" || option == "-fno-common")) {
      allow_common = option == "-fcommon";
    } else if (options && option == "-mno-div") {
      no_div = true;
    } else if (options && option == "-mno-fdiv") {
      no_fdiv = true;
    } else if (options && option == "-riscv-fast-unaligned") {
      fast_unaligned = true;
    } else if (options && (option == "-mcmodel=medany" || option == "-mcmodel=medlow")) {
      medany = option == "-mcmodel=medany";
    } else if (options && option == "-mstrict-align") {
      alignment = RV64_SCALAR_ALIGN_STRICT;
    } else if (options && option == "-mno-strict-align") {
      alignment = RV64_SCALAR_ALIGN_RELAXED;
    } else if (options && option == "-riscv-zihintntl") {
      zihintntl = true;
    } else if (options && option.find("-misa-spec=") == 0) {
      isa_spec = option.drop_front(sizeof("-misa-spec=") - 1);
      if (isa_spec != "2.2" && isa_spec != "20191213") {
        const unsigned id = Diags.getCustomDiagID(DiagnosticsEngine::Error,
            "unsupported RISC-V frontend ISA spec '%0'");
        Diags.Report(id) << isa_spec;
      }
    } else if (options && (option == "-fpic" || option == "-fPIC" ||
                            option == "-fno-pic" || option == "-fno-PIC")) {
      clang_args.push_back("-pic-level");
      clang_args.push_back(option == "-fpic" ? "1" : option == "-fPIC" ? "2" : "0");
    } else if (!options || option != "-mriscv-attribute") {
      clang_args.push_back(arg);
    }
    if (option == "--") {
      options = false;
    }
  }
  // Clang 11 tests for the presence of -fcommon regardless of option order.
  clang_args[0] = allow_common ? "-fcommon" : "-fno-common";
  Argv = clang_args;
#endif
#if LLVM_VERSION_MAJOR >= 11
  bool Success = CompilerInvocation::CreateFromArgs(Clang->getInvocation(),
                                                    Argv, Diags, Argv0);
#else
  bool Success = CompilerInvocation::CreateFromArgs(
    Clang->getInvocation(), Argv.begin(), Argv.end(), Diags);
#endif
  // Open64 passes -fcxx-exceptions directly to cc1. Clang also needs
  // the general EH language bit during Sema to resolve the matching
  // deallocator of a new-expression. Preserve exception-disabled inputs.
  if (Success && Clang->getLangOpts().CPlusPlus && Clang->getLangOpts().CXXExceptions)
    Clang->getLangOpts().Exceptions = true;
#ifdef TARG_RISCV64
  Success = Success && !Diags.hasErrorOccurred();
  const llvm::Triple triple(Clang->getTargetOpts().Triple);
  // Both XLENs share ISA versions and the position-independent code model.
  if (Success && triple.isRISCV()) {
    auto &macros = Clang->getPreprocessorOpts().Macros;
    // These options restrict operations without removing M or F registers.
    if (no_div) {
      macros.insert(macros.begin(), {{"__riscv_div", true}, {"__riscv_muldiv", true}});
    }
    if (no_fdiv) {
      macros.insert(macros.begin(), {{"__riscv_fdiv", true}, {"__riscv_fsqrt", true}});
    }
    if (zihintntl || !isa_spec.empty()) {
      Add_RISCV_Version_Macros(*Clang, isa_spec, zihintntl);
    }
    auto &model = Clang->getTargetOpts().CodeModel;
    if (medany || (Clang->getLangOpts().PICLevel != 0 &&
                   (model == "default" || model == "small"))) {
      model = "medium";
    }
  }
  if (Success && triple.getArch() == llvm::Triple::riscv64) {
    // Replace Clang's alignment predefines before applying user -D and -U.
    auto &macros = Clang->getPreprocessorOpts().Macros;
#if LLVM_VERSION_MAJOR >= 23
    macros.insert(macros.begin(), {
      {"__riscv_misaligned_avoid", true},
      {"__riscv_misaligned_fast", true},
      {"__riscv_misaligned_slow", true},
      {fast_unaligned && alignment != RV64_SCALAR_ALIGN_STRICT
        ? "__riscv_misaligned_fast=1" : RV64_Scalar_Alignment_Macro(alignment), false}
    });
#else
    macros.insert(macros.begin(), std::make_pair(RV64_Scalar_Alignment_Macro(alignment), false));
#endif
    // GCC's IEC 60559 spellings use the same RV64 formats as float and
    // double. Let Clang type-check the calls using its existing builtins.
    static const char *const aliases[] = {
      "__builtin_fminf32=__builtin_fminf", "__builtin_fminf64=__builtin_fmin",
      "__builtin_fmaxf32=__builtin_fmaxf", "__builtin_fmaxf64=__builtin_fmax"
    };
    for (const char *alias : aliases) {
      macros.insert(macros.begin(), std::make_pair(alias, false));
    }
    Add_RISCV_Compatibility_Builtins(*Clang, false);
  } else if (Success && triple.getArch() == llvm::Triple::riscv32) {
    Add_RISCV_Compatibility_Builtins(*Clang, true);
  }
#endif
  // Infer the builtin include path if unspecified.
  if (Clang->getHeaderSearchOpts().UseBuiltinIncludes &&
      Clang->getHeaderSearchOpts().ResourceDir.empty())
    Clang->getHeaderSearchOpts().ResourceDir =
#if LLVM_VERSION_MAJOR >= 23
      clang::GetResourcesPath(Argv0, MainAddr);
#else
      CompilerInvocation::GetResourcesPath(Argv0, MainAddr);
#endif
  
  // Create the actual diagnostics engine.
  Clang->createDiagnostics();
  if (!Clang->hasDiagnostics())
    return 1;
  
  // Set an error handler, so that any LLVM backend diagnostics go through our
  // error handler.
  llvm::install_fatal_error_handler(LLVMErrorHandler,
                                    static_cast<void *>(&Clang->getDiagnostics()));
  
  DiagsBuffer->FlushDiagnostics(Clang->getDiagnostics());
  if (!Success)
    return 1;
  
  // Execute the frontend actions.
  Success = ExecuteCompilerInvocation(Clang.get());
  
  // If any timers were active but haven't been destroyed yet, print their
  // results now.  This happens in -disable-free mode.
  llvm::TimerGroup::printAll(llvm::errs());
  
  // Our error handler depends on the Diagnostics object, which we're
  // potentially about to delete. Uninstall the handler now so that any
  // later errors use the default handling behavior instead.
  llvm::remove_fatal_error_handler();
  
  // When running with -disable-free, don't do any destruction or shutdown.
  if (Clang->getFrontendOpts().DisableFree) {
#if LLVM_VERSION_MAJOR >= 11
    llvm::BuryPointer(std::move(Clang));
#else
    BuryPointer(std::move(Clang));
#endif
    return !Success;
  }
  
  return !Success;
}

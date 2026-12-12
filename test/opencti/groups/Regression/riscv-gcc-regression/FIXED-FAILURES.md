# Open64 RISC-V regression fix log

Triage `-O0` frontend failures before `-O0` backend failures. Continue with
`-O1`, `-O2`, and `-O3` in that order.

Before selecting a failure for triage, check the symptom and affected
configuration below, then check the source and effective options against
[`fixed-cases.csv`](fixed-cases.csv). The index matches the GCC release,
source path, optimization level, architecture, and ABI used by the
verified replay. Check the current screen eligibility before replaying
selected cases with the current compiler. Keep cases excluded by explicit
target requirements in the exclusion inventory. Retain the
OpenCTI case ID, actual options, failing stage, and first actionable
diagnostic. Replace any draw that now passes or fails in a later stage.

After a fix, add the symptom, root cause, and fix below with a regression
check and its result. Add an index row only when the same original GCC
fixture has passed compilation or cleared its frontend failure under the
recorded profile. Record the later failure in the evidence when only the
frontend recovered. Keep an expected-rejection test's success separate
from acceptance of the original program.

## Verified fixes

| Symptom | Root cause | Fix and verification |
| --- | --- | --- |
| `clang2whirl` crashed while rejecting RV64 LP64 or LP64F, or RV32 ILP32D. | Target admission went through Open64 error-table lookup before the frontend had initialized the tables. | Validate the triple and ABI in the Clang action before creating the WHIRL consumer. OpenCTI verifies status 1, the received triple and ABI in the diagnostic, and absence of a partial image. This fixes the crash. [ABI diagnostic checks](../Open64/RISCV64/Src/frontend-abi-check.sh) |
| Clang 11 reported that `_Float16` was unsupported on RISC-V. | The RISC-V target omitted the language-type capability flag. | Backport `HasFloat16` to the pinned Clang 11 target. The original ten sources pass syntax-only under the screened profile. Each still needs its own Open64 lowering evidence. [Backport](../../../../../osprey/clang2whirl/clang-11-riscv-float16.patch) |
| A standalone `_Float16` global could not reach mapped WHIRL with its exact two-byte initializer. Rejected translations could leave an output artifact. | The Clang-to-WHIRL converter lacked a binary16 storage mapping and a preflight check for runtime uses. The consumer wrote to the requested output during translation. | Validate admitted declarations, map standalone objects to `U2`, and write exact APFloat payloads with the existing integer initializer records. Publish the staged image only after success. OpenCTI checks C and C++ storage, clean rejection, and preservation of existing output. [Storage and diagnostics](../RISCV64Float16/Src/check.sh) |
| The RV64 backend rejected mapped two-byte globals. | The assembly data path admitted only eight-byte integer objects. | Emit two-byte payloads and retain section, alignment, and linkage. OpenCTI checks ELF size and placement and reads the stored bytes under QEMU. [Global emission checks](../RISCV64Float16/Src/globals-check.sh) |
| A simple LP64D half identity, selection, or forwarder failed to compile. Literal returns needed a boxed ABI value. | The frontend classified the half type as object storage at call boundaries. Normal call-result lowering introduced a temporary that the forwarding path did not accept. | Carry admitted register values as opaque `F8`, read a forwarding call's result directly, and form literal boxes with all upper 48 bits set. OpenCTI checks the register layout and full payload under QEMU. The case index lists original GCC fixtures replayed under the screened profile. [ABI checks](../RISCV64Float16/Src/abi-check.sh) |
| `attribute-5.c` reported a missing `__riscv_misaligned_slow` macro. The frontend policy, assembly attribute, and 32-bit result were all needed to compile the original fixture. | The scalar alignment switch was dropped by the screen. Open64 lacked the generic RV64 alignment predefine, ELF attribute, and CG admission for a 32-bit integer literal result. | Pass the alignment option through the driver and screen. Match the GCC 14.3 Rocket policy, including byte expansion for packed accesses under the slow tune. Sign-extend 32-bit literal results in `a0`. The original GCC test passes in its effective RV64GC/LP64D profile with `-mno-strict-align`. [GCC and QEMU checks](../RISCV64ScalarAlignment/Src/check.sh) |
| `-march=rv64gc -mabi=lp64` was rejected. Floating calls under this ABI require their bit payloads in integer registers. | The driver, generated-table setup, and WHIRL ABI flag inferred the calling convention from the ISA. Shared lowering also read real call results from the FP register bank. | Select the ISA and ABI independently. Keep `F4` and `F8` in WHIRL, and use the ABI classifier for call result registers. Emit GPR-to-FPR moves for arithmetic and use `a0` for the result. GCC 14.3 mixed objects pass under QEMU in both directions at `-O0`. The mapped reader rejects a conflicting ABI. [LP64 checks](../RISCV64LP64/Src/check.sh) |
| `predef-28.c` was excluded because its `rv64gc_zihintntl`, LP64, and medlow configuration could not be replayed. | Clang 11 implements legacy capability predefines. The driver and screen lacked the Zihintntl profile and the versioned predefines expected by GCC. | Recognize Zihintntl 1.0 in both spellings and expose its predefines to the frontend. The original GCC 14.3 fixture passes the frontend and source-interleaved mapped WHIRL inspection at its original target options. [Profile checks](../RISCV64LP64/Src/check.sh) |
| `li.c`, `pr112478.c`, `save-restore-1.c`, and `pr95683.c` crashed while translating GNU inline asm. | The RV64 path used Open64 error-table lookup, and the shared register decoder has an x86 clobber table. | Validate the admitted operand forms in Clang and use the existing WHIRL asm nodes. Keep RV64 register names in clobber pragmas. The originals pass frontend and WHIRL inspection. The later CG gate still reports unsupported inline asm. [Diagnostic checks](../RISCV64FrontendAsm/Src/check.sh) |
| `asm-raw-symbol.c` reported an invalid `s` constraint. | Clang 11's RV64 target rejects the GCC symbolic input constraint before WHIRL translation. | Recognize `s` in Clang's target constraint parser and require a static symbol address in the mapper. The original retains all three `s` inputs, including the array element address, in WHIRL. [Clang backport](../../../../../osprey/clang2whirl/clang-11-riscv-asm-symbol.patch) |
| `predef-11.c` and `predef-12.c` reported missing ISA version predefines. | The driver and Clang-to-WHIRL phase had no explicit ISA-spec selection for RV64GC. | Pass `-misa-spec=2.2` and `-misa-spec=20191213` to the frontend and derive extension versions from the selected flags. Both originals pass the compile screen with LP64. |
| `predef-6.c` reported `__riscv_cmodel_medlow` under `-fpic`. | The screen dropped the PIC flag, and Clang 11 used the static code-model predefine for the default PIC invocation. | Retain the PIC option, translate it to cc1's PIC level, and select GCC's medany predefine for position-independent code. The original passes the compile screen. |
| The C++ `_Float16.C` arithmetic fixture was rejected at frontend admission. | Binary16 values had a boxed ABI carrier, while arithmetic on that carrier had no numeric lowering. | Follow GCC's widen, compute, and narrow sequence using the existing boxed ABI boundary, compiler runtime conversions and ordinary F4 WHIRL operators. The original reaches inspectable WHIRL. RV64 CG still rejects the helper-call sequence. |
| LP64 `pr114130.c` failed to find `gnu/stubs-lp64.h` through `stdint-gcc.h`. | The screen redirected the compiler-private header into a hosted glibc sysroot that supplies LP64D stubs. | Omit the mismatched C sysroot so the existing shim reaches Clang's standalone `stdint.h`. The original produces mapped WHIRL with `BOOL_COMPARE_AND_SWAP_I4`. The later atomic CG diagnostic remains recorded. |
| `cond_fmin_run-4.c` rejected GCC's `__builtin_fminf32` and `__builtin_fminf64` names. | Clang 11 provides the float and double builtins under its older spellings. | Map the IEC names to their equivalent RV64 builtin signatures. The original passes the frontend check with typed `fminf` and `fmin` calls. |
| `vfwcvt-itof-run.c` and the two sampled `ternop_nofm` fixtures rejected binary16 pointer stores. | Admission covered boxed ABI scalars but lacked a conversion and arithmetic path for indexed storage. | Match GCC's F4 conversion and arithmetic followed by one `__truncsfhf2`. Extract the low 16 bits for the U2 store. All three originals pass mapped-WHIRL inspection at `-O0`. |
| Loading libc++ for `bug-18.C` or `bug-19.C` crashed the RV64 `_Float16` checker. | A dependent C++ parenthesized initializer can have no expression type. The checker dereferenced its empty `QualType`. | Check the type before classifying it and leave child traversal to Clang. `dependent-initializer.case` passes with source-interleaved mapped WHIRL. The two original RVV inputs now report the missing RVV intrinsic header on Clang 11. [Initializer check](../RISCV64Float16/Src/dependent-initializer.case) |
| The RV64 mapper crashed in `Find_Error_Desc` while translating a GNU fixed-size vector in `pr103302.c` and `pr109508.c`. | `ConvertVectorType` used Open64's error table before that table was available to the standalone Clang frontend. | Report the unsupported type through Clang's fatal diagnostic handler. OpenCTI `reject-fixed-vector.case` verifies exit 1, removal of the pending image and preservation of an existing output. GCC 14.3 compiles the reduced vector declaration. The original vector programs still require their own lowering. [OpenCTI fixture](../RISCV64FrontendVector/Src/fixed-vector.c) |
| `zero-extend-1.c` reached mapped WHIRL, then RV64 CG rejected its `-O0` return expression. | The leaf emitter recognized an unsigned word loaded directly from a formal, but lacked the `U8U4CVT(U4LSHR(...))` shape produced when the shift precedes widening. | Emit the existing `srliw` and the shared U32 zero-extension sequence. The original LP64 input passes the compile screen. OpenCTI checks 1- and 31-bit shifts and direct widening with sign-extended inputs under QEMU for LP64 and LP64D. [Word-shift checks](../RISCV64WordShift/Src/check.sh) |
| Two `ternop_nofm` fixtures reopened as mapped WHIRL, but the indexed half arithmetic read eight bytes from each two-byte object. | Lvalue conversion applied the boxed `F8` call carrier to indexed memory. | Load indexed binary16 storage through its existing `U2` type and form the box only when passing the loaded payload to the conversion helper. OpenCTI checks the original WHIRL and the reduced copy and addition against GCC's halfword access widths. [Indexed storage fixture](../RISCV64Float16/Src/indexed-storage.c) |
| Ordinary `char`, `short`, and `int` globals stopped RV64 CG before it reached the functions that used them. | Global emission handled U2 storage and one initialized U8 shape, with no general standalone integer path. | Emit 1-, 2-, 4-, and 8-byte integer objects through the existing section and initializer logic. OpenCTI verifies the ELF metadata and values under QEMU and checks aggregate rejection. `inline-atomics-1.c`, `-2.c`, and `-5.c` through `-8.c` now reach the atomic intrinsic diagnostic. [Integer storage checks](../RISCV64IntegerGlobals/Src/check.sh) |
| Explicit `-fcommon` left ordinary globals, and one previously referenced `extern` lost its later initializer. | The mapper selected storage before Sema resolved tentatives. An early `COMMON` class also bypassed a subsequent definition, and Clang 11's raw cc1 options did not implement last-option precedence. | Resolve the last frontend option, select storage when Clang completes the tentative, and allow later definitions to provide their initializers. Four OpenCTI cases verify the mapped storage classes, two-object common merging, and strong-definition override under QEMU. [Common storage checks](../RISCV64CommonStorage/Src/check.sh) |
| `pr115554.c` reached mapped WHIRL and then failed assembly generation. | CG finalization required a procedure or a global definition. This input contains declarations only. | Publish the target attributes and empty text section for definition-free units. The original passes OpenCTI through LLVM assembly. The frontend still diagnoses the ignored per-function target attributes. |
| Modern integer compare-exchange reached mapped WHIRL without writing the observed value back through `expected` on failure. | Clang-to-WHIRL emitted a Boolean legacy CAS with only the loaded expected value. The value returned by the atomic read was unavailable for writeback. | Stage the value-returning CAS with separate success and failure orders. Save the expected address and write the observed value at object width only on failure, including for discarded results. Four OpenCTI checks pass through `ir_b2a -st -src`. The RV64 CG admission failure remains open. [Compare-exchange checks](../RISCV64AtomicCompareExchange/Src/check.sh) |
| `pr109092.c` at `-O0` failed at ISA selection. A replay with RV64GC then stopped on the void result. | The driver had no distinct RV64IMAFDC profile, and RV64 CG admitted only supported scalar or aggregate results. | Carry RV64IMAFDC through the driver and assembly, use the LP64D integer argument binding for `int`, and expand a terminal WHIRL `RETURN` through the existing OP return and allocator. The original passes the compile screen. Clang and Open64 produce matching ELF ISA and ABI metadata and return to the same caller under QEMU. [OpenCTI checks](../RISCV64IMAFDC/Src/check.sh) |
| `pr102957-2.c` at `-O0` failed at ISA selection. A replay with RV64GC then reported a missing lowered scalar return value. | The driver had no RV64GZK profile. The frontend emitted a bare `RETURN` for the empty C `int` function, and CG expected a store to the ABI result register. | Preserve RV64GZK/LP64 and use shared return expansion for the terminal C leaf. The original passes the compile screen. Clang and Open64 produce matching ELF attributes and return under QEMU with the result discarded. The focused unit checks clean diagnostics for an effectful fallthrough and for requested C encoding on RV64GZK. [OpenCTI checks](../RISCV64GZK/Src/check.sh) |
| `divmod-1.c` failed at RV64GC/LP64D `-O0`. The saved campaign rejected the void result, and the current replay failed at the two output pointer formals. | Void-return admission had been added, while the scalar ABI binder still limited pointer positions. Shared CG also lacked signed word division, remainder, and ordered stores for a void leaf. | Bind the output addresses through the existing LP64D classifier and lower `I4DIV`, `I4REM`, and `I4ISTORE` through shared expansion and allocation. The original emits `divw`, `sw`, `remw`, `sw` in order. Open64 and Clang pass the same QEMU checks for signed values, exact store width, and aliased outputs. [OpenCTI checks](../RISCV64Divmod/Src/check.sh) |
| `gcse-const.c` failed at RV64GC/LP64D `-O0` with `RV64 CG requires supported LP64 value parameters`. | The signed-result leaf rejected the pointer in the second argument position. Shared lowering already produced the two word stores and common return, while RV64 CG lacked a path for that shape. | Bind the address through the existing ABI classifier, preserve both store arms through shared word-store expansion and allocation, and emit the I4 literal return at the join. OpenCTI verifies offsets 0 and 4, guard words, and return value 3 under QEMU against Clang at `-O0`. The upstream `-Os` scan retains its own profile. [OpenCTI checks](../RISCV64ConditionalStore/Src/check.sh) |

## Verified diagnostic coverage

| Symptom | Root cause | Fix and verification |
| --- | --- | --- |
| The campaign counted the rejection of `target-attr-bad-04.c` among compile failures. | The fixture passes an integer to `target`, which requires a string. The compile-only preset did not verify the expected source diagnostic. | Enroll a frontend diagnostic check under RV64GC/LP64 at `-O2`. OpenCTI checks exit status 1, the error at line 6, and no pending or published mapped WHIRL image. [Diagnostic run](README.md#expected-frontend-diagnostics) |

## Compile-screen fixes

The exclusions below correct how the screen reports these cases. Their
original ISA, ABI, and alignment requirements remain open coverage.

| Symptom | Root cause | Fix and verification |
| --- | --- | --- |
| Six CORE-V SIMD cases reported unknown builtins. | Their required RV32 `xcvsimd` and ILP32 configuration was projected onto RV64GC/LP64D. | Check explicit ISA and ABI requirements before OpenCTI enrollment. All six appear with the requested flags in the exclusion inventory. |
| `zvkned.c` and `zvkng-2.c` failed preprocessor macro checks. | The screen discarded the applicable RV64 vector-crypto option alternatives. | Resolve simple RV64/RV32 option alternatives and record unsupported architectures and ABIs. Both retain the original requirements in the exclusion inventory. |
| `attribute-5.c` reported a missing `__riscv_misaligned_slow` macro during the historical projection. | The old screen dropped the fixture's explicit `-mno-strict-align` and compiled with the default settings. | The historical replay recorded the missing requirement as an exclusion. The current generic scalar policy supports this option and the screen enrolls the fixture again. |
| `cset-sext-rtl.c` and related inputs reported C syntax errors. `pr103302.c` was tested at `-O0`. | The screen enrolled GCC RTL text as C and ignored the simple all-target `-O0` skip form. | Record RTL inputs and unconditional `-O0` skips in the exclusion inventory. |
| CPU and alignment predefine checks reported unexpected ISA or alignment. | The screen dropped explicit `-mcpu` and `-mtune` selections and used its generic target defaults. | Record unsupported CPU and tuning requests as exclusions. Retain the requested flags and keep generic cases such as `attribute-5.c` enrolled. |
| `fsflags.c` and `pr116308.c` appeared in the `-O0` list. | The option parser dropped bare `-O` and did not handle unbraced `target rv64` selectors or `-Ofast`. | Map bare `-O` to `-O1`, resolve the simple XLEN selector, and record unsupported modes under their requested flags. |
| `perm_run-7.c` reported a missing vector shuffle builtin in the default RVV profile. | Its explicit `-mrvv-vector-bits=zvl` requirement was dropped. | Record the fixed vector length requirement in the exclusion inventory. That profile and the GNU shuffle semantics still require implementation. |

The replay is retained under
`artifacts/riscv-cg-m1-whirl/gcc-regression/o0-frontend-triage-round2`.
That replay records the ten historical diagnostics and the ten exclusions
before scalar alignment support landed. Current eligibility is determined
by the compiler profile and the verified index.

## Index status

The five `_Float16-*.c` entries cover the historical RV64GC/LP64D
projection. The strict screen excludes their requested LP64F or Zhinx
profiles. Use `--project-targets` to reproduce the recorded compile checks.

- `compile-pass` means the original fixture passed the OpenCTI compile
  screen under the indexed options, including any explicit scalar alignment
  mode. An empty alignment field means the profile default.
- `frontend-pass` means the original fixture produced a valid mapped WHIRL
  image. Evidence records whether the later stage was deferred or rejected.
- `o0-replay-pass` means the unchanged fixture passed a focused OpenCTI
  replay at the campaign's explicit `-O0`. The strict screen retains the
  upstream optimization directive.

## Open frontend feature boundaries

| Symptom | Root cause | Required support |
| --- | --- | --- |
| `pr111935.c`, `scalar_move-10.c`, and `vlmul_ext-2.c` fail before producing WHIRL. | The baseline Clang 11 resource directory lacks the RVV intrinsic header. The Clang 19 mapper can parse the intrinsics with LLVM headers, then rejects scalable vector lowering. | Define a compatible scalable-vector WHIRL representation for the existing RVV load, lane extraction, LMUL extension, vector signatures and gather requirements before connecting the newer frontend to CG. |

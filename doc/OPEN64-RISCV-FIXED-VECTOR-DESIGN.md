# Fixed-size vector WHIRL and shared RISC-V code generation

Status is design review. All new vector implementation is deferred, including
fixed-size vectors, scalable RVV, vector intrinsics and shuffle, vector ABI
variants, auto-vectorization, and CORE-V packed SIMD. CORE-V reference testing
continues on its own RV32 profile. This proposal defines the path to follow when
vector work resumes.

## Representation and phase boundary

Start with an explicit 128-bit vector of four 32-bit integer lanes and a
pointwise add. Reuse the existing WHIRL result and descriptor types, typed
load/store, symbol/type/initializer machinery, and normal expression trees.
Use the existing `V16I4` meaning as the reference for four 32-bit lanes in
16 bytes. The semantic type has an exact lane count, lane width, object size,
alignment, and element signedness where an operation depends on it. The IR
represents modular integer lane addition independently of register grouping,
VLEN, and the calling convention. A pointer form and a by-value form exercise
different contracts even when both use the same vector type.

WHIRL §§1.3 and 1.4 define continuous lowering, strict PU trees, typed
result and descriptor operands, and references into the existing symbol
and type tables. Use one child per source operand, exact type information on
memory operations, and distinct temporary symbols when an evaluated operand
must be reused. Named types, typedefs, and qualifier conversions preserve the
language's type identity. Determine byte size and alignment from Clang's AST
layout and validate the size against the selected machine type. Shared layout
owns local and global storage, address offsets, initializer order, alignment,
and spill allocation. Lane zero starts at the lowest addressed element on
the admitted little-endian profile. Volatile, atomic, alias and alignment
information must survive lowering. Reject volatile forms that the fallback
cannot preserve as a single source-level access.

Open64 already has a reference path for `V16I4ADD` and typed vector loads and
stores in x86-64. The corresponding machine types and many opcode cases are
currently target-guarded. Some of Clang's legacy vector mappings round to a
larger carrier, so every admitted shape needs an exact size and lane check.
SimpLight assigns part of the same numeric type range to its own buffer types.
Audit enum values, mapper and printer tables, predef types, opcode predicates,
and any `MTARG_LAST`-relative values before allocating RV64 encodings. Keep
every existing encoding stable. A type flag or shape manifest must have a
reviewed persisted contract before use.

A future change that writes RV64 vector IR must give older readers a clean
capability or revision rejection before they interpret the new type or opcode.
Use the existing mapped ELF `ET_IR` reader/writer and revision checks to design
that boundary. Existing scalar artifacts must reopen on the new compiler and
on existing readers. A wider representation for shapes outside the current
machine types needs its own reviewed extension and migration plan. The old
binary image, `TY` layout, and numbering are ground rules for this review.

## Mandatory lowering and target ownership

The shared backend driver loads `cg.so` and calls `CG_Init`, establishes the
per-PU context, and enters `CG_Generate_Code`. Shared lowering assigns formal,
actual, and return locations. Shared `Convert_WHIRL_To_OPs` then dispatches
typed operations to the selected target. The shared CFG, required register
allocation, frame finalization and `EMT_Emit_PU` complete the procedure.
`CG_PU_Finalize` releases per-PU state and `CG_Fini` closes assembly emission.

1. Gate the first implementation to a small, verified set of vector operations
   at `-O0`. A target without a suitable vector instruction can use shared
   lane-wise scalar legalization after type and access checks. Evaluate each
   source operand once, preserve partial overlap and alignment semantics, and
   use ordinary scalar WHIRL, loads, stores, and temporaries. Run legalization
   before any pass that cannot consume the vector form. A per-PU verifier
   distinguishes supported typed operations from unsupported input.
2. When RVV work resumes, select native operations under
   `osprey/be/cg/RISCV` using generated operand, register, encoding and
   printing tables. For the first 4 × 32 shape, use an `e32,m1` mapping only
   where the target guarantees VLEN of at least 128 bits. Establish AVL = 4
   before the operation and keep the dependency visible to shared CG. The
   instruction sequence must access exactly four lane elements and expose
   all register uses and definitions. Whole-register moves or spills require
   a separately proved storage contract because VLEN can exceed object size.
   LLVM's scalable-container legalization provides an independent reference
   for a fixed element count and explicit AVL.
3. Make vector configuration and any mask input explicit before allocation.
   Establish valid state at entry and re-establish it after any call or
   clobber that invalidates it. Target register-group constraints, preserved
   registers, partial overlap, and memory width must be verified before
   generalizing beyond one group and a fixed set of operations.
4. Keep `-O0` semantic. Add basic-block-local improvement only under `-O1`,
   PU-level data-flow work at `-O2`, and scalar loop vectorization in the
   owning loop phase at `-O3`. Before enabling optimized vector paths, define
   what PREOPT verifies or canonicalizes and which operators downstream WOPT,
   LNO and IPA may receive.

The standard LP64/LP64D ABI treats fixed-size vectors as aggregates. Reuse the
shared call and return plumbing with RV64 target classification for the
integer-register pieces and indirect arguments or results. Exercise the
1×XLEN and 2×XLEN boundaries, single-register-plus-stack cases, bigger objects,
and both Open64/GCC call directions. The fixed-length vector calling-convention
variant has separate `ABI_VLEN`, register-group rules and ELF marking. It
requires its own later design gate. The local GCC 14.3 scalar-ABI probe
passes an eight-byte vector in one integer slot, a 16-byte vector in two,
and a 32-byte vector indirectly with a hidden result pointer. It also
uses integer argument registers for a 16-byte float vector on LP64D. [RISC-V ELF psABI](https://riscv-non-isa.github.io/riscv-elf-psabi-doc/) · [LLVM RISC-V vector lowering](https://llvm.org/docs/RISCV/RISCVVectorExtension.html)

## File-level plan for a later implementation

| Boundary | Existing owners and proposed change |
| --- | --- |
| Clang admission and mapped WHIRL | `osprey/clang2whirl/c2w_type.cxx` and `c2w_expr.cxx` admit only exact supported shapes and emit ordinary typed operators. Map a scalarized fallback only after preserving whole-value, side-effect, and source-position semantics. |
| Type, opcode and compatibility audit | `osprey/common/com/mtypes.{h,cxx}`, `opcode_gen_core.{h,cxx}`, `osprey/include/sys/elf_whirl.h`, `ir_bread.cxx` and `ir_bwrite.cxx` govern the existing encoding and mapped-image boundary. Use the normal ASCII reader and printer to expose the same typed operations. |
| Shared legalization, layout, and ABI | Use `osprey/be/com/wn_lower.cxx` for the relevant semantic lowering actions and `data_layout.cxx` for object/stack layout. Keep RV64 ABI classification in the existing `osprey/common/com/RISCV64/targ_sim.cxx` entry points, with target-specific rules and shared call/return code. |
| Shared CG to RV64 instructions | `osprey/be/cg/whirl2ops.cxx` evaluates operands and dispatches through normal target expansion. Put RVV operation selection, copies, register-state handling, and vector load/store legality in `osprey/be/cg/RISCV`. If an existing shared dispatch lacks a suitable hook, propose a typed target boundary at that caller and verify existing targets' behavior before modifying it. |
| Target descriptions and finalization | Extend the existing `osprey/common/targ_info/{isa,abi,proc}/RISCV64` descriptions as needed, using shared generators and `TI_Initialize`. Verify ordinary allocation, frame layout, spills, and final emission through `osprey/be/cg/cg.cxx` and `cgemit.cxx`. |

**Existing targets.** x86-64 supplies typed vector expressions and native
load, store, and operation selection. SimpLight supplies a structural
counterpart through its C2 vector TOP descriptions and `Exp_Intrinsic_Call`
in `osprey/be/cg/SL/expand.cxx`. Its C2 register and mode handling is a
target-specific intrinsic contract. MIPS and SimpLight provide the shared
target initialization and CG dispatch pattern. RVV's VLEN/AVL/state rules
need a RISC-V implementation. [x86-64 expansion](../osprey/be/cg/x8664/expand.cxx) · [SimpLight operand descriptions](../osprey/be/cg/SL/exp_intrn_info.h) · [Shared CG design](OPEN64-RISCV-SHARED-CG-DESIGN.md)

## Shuffle follow-up

First qualify the fixed-size value, layout, and call path. GNU
`__builtin_shuffle` accepts a runtime integer vector of selectors, with
indices reduced modulo the input lane count for one input and twice that
count for two inputs. Clang's `__builtin_shufflevector` accepts constant
selectors and has its own undefined-lane rule. Open64's x86-64
`OPR_SHUFFLE` has one child and its CG hook handles reversal. The current
Clang mapper's `__shuffle_vector` call also leaves backend semantics
unresolved. Preserve both source contracts and propose an explicit
permutation representation with typed value inputs and selectors if the
existing unary operation cannot express the requested case. Its mapped
form, constant/range rules, verifier, and shared legalization need review
before coding. [GCC vector extensions](https://gcc.gnu.org/onlinedocs/gcc/Vector-Extensions.html) · [Clang language extensions](https://clang.llvm.org/docs/LanguageExtensions.html)

## Certification sequence

Use a C++ generic addition function and a driver that checks each result
independently. Start with globals, locals, and formals as inputs and returned,
local, and global destinations. Add aliases, guard bytes around exact
load/store widths, unsigned wraparound, parameter/register exhaustion,
and spills across a call. Preserve the same test sources when comparing
Open64 against GCC. Inspect `.B` and source-interleaved `ir_b2a -st -src`
output, retain before/after artifacts at any legalization boundary, and keep
assembly, ELF, and QEMU receipts in OpenCTI. For the later RVV path, run
at VLEN 128 and 256 and prove that identical fixed-size objects only
access their declared bytes. Validate old scalar artifacts, older-reader
diagnostics on the new vector profile, and x86-64 and SimpLight regressions
before opening further shapes, operations, or optimization levels.

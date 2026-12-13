# OpenCTI RISC-V GCC regression group

This compile screen uses GCC 14.3.0 sources from `gcc.target/riscv`,
`g++.target/riscv`, and `gcc.dg/vect/costmodel/riscv`. It also imports the
RISC-V Fortran group for reference. The Open64 RV64 C/C++ frontend path screens
`.c` and C++ translation units. The imported source, test directives,
supporting files, and licenses are available under `upstream/`.

## Compile coverage

The screen evaluates every C and C++ source in the three selected suites and
enrolls the compatible sources in OpenCTI. Each enrolled case invokes
Open64's Clang-to-WHIRL frontend. Full compile profiles independently attempt
native `opencc -c -x whirl` and `opencc -S -x whirl` after WHIRL generation.
The driver currently issues an explicit diagnostic
for native RV64 object output. The runner records that specific response as
`unsupported` and uses Clang's integrated RISC-V assembler to check each
successful `-S` output.
An unexpected native `-c` response can fail the case. A full compile pass
requires a readable mapped WHIRL image, assembly, and a nonempty object.

`-S` emits assembly. Lowercase `-s` is a link-time stripping option. The screen
ends before linking or execution.
Use `run --frontend-only` to enroll applicable fixtures through
`ir_b2a -st -src`. Each receipt records `coverage=frontend-whirl`.

The default profiles are RV64GC/LP64D for scalar cases and RV64GCV/LP64D
for vector cases. The screen accepts explicit RV64IMAFDC and RV64GZK with
LP64D or LP64 and defaults them to `-O0` even for sources under `rvv/`.
The screen also selects explicit LP64 for RV64GC and
accepts `rv64gc_zihintntl` or `rv64gc_zihintntl1p0` with either scalar
ABI through mapped WHIRL inspection. The report records this scope as
`coverage=frontend-whirl`. For full compile profiles, the screen forwards
explicit `-mcmodel=medlow` to the driver. A test with an
architecture or ABI outside these profiles appears in `excluded.json`
with its original directives and the reason. The screen passes the final
scalar alignment switch to both phases under the generic tuning profile.
The exclusion inventory records non-generic CPU and tuning requests, GCC
RTL input, and fixed RVV vector length requirements. It also records simple
all-target directives that skip the selected `-O0` run. These entries contribute
to neither pass nor failure totals. The screen resolves simple XLEN
selectors in their braced and unbraced forms. Use `--project-targets`
to reproduce the historical projected compilation and conditional-option
handling. The frontend maps to WHIRL at `-O0`. The driver
uses the applicable upstream `-O0` through `-O3` flag, with `-O0` for scalar
and `-O3` for vector cases as defaults. Bare `-O` maps to `-O1`. Explicit modes
such as `-Ofast` are recorded in the exclusion inventory. It uses the same
`-fno-inline` switch as the existing mapped-WHIRL test group. The frontend
uses the recorded C or C++ language, preprocessor defines and undefines,
dialect, char signedness, freestanding, builtin, and `-fcommon` or
`-fno-common` controls when present.
The frontend searches LLVM libc++ for C++ standard headers, then Clang's
resource directory for compiler-provided headers, and then the target C sysroot.
The local `stdint-gcc.h` shim forwards to Clang's standard `stdint.h` entry
point for imported fixtures that spell the private header name. When the
glibc sysroot lacks the selected ABI, Clang's standalone resource headers
remain available for fixtures that only need compiler-provided declarations.
Hosted fixtures require a matching C sysroot. The RVV profile passes `+v` to
Clang. If the frontend lacks the resource header for RVV intrinsics, the local
fallback gives a diagnostic before an imported `#include_next` wrapper can
include itself again.

The results measure whether each enrolled source passes its recorded coverage.
Each descriptor and CSV row retains the upstream directives and marks target changes,
GCC prerequisites, omitted options, and expected GCC diagnostics. The screen
does not evaluate general DejaGnu target predicates, expected diagnostics, optimization
variants, output scans, links, or executable behavior. In particular, raw
failures on RV32, GCC-specific intrinsics, or intentional diagnostic cases need
to be read alongside their upstream directives before attributing a compiler
regression.

## Frontend triage

Start with the `-O0` frontend failures. Check the [fix log](FIXED-FAILURES.md)
and [verified case index](fixed-cases.csv) before drawing cases from an older
run, then replay each draw on the current build. Record the symptom, root
cause, and fix with the OpenCTI evidence before closing a failure.

## Qualify a retained `-O0` campaign

Use the pinned GCC 14.3.0 source import with the saved OpenCTI triage CSV.
The qualifier evaluates each recorded `-O0` command against the source's
options and writes a separate qualification directory.

```sh
python3 qualify_campaign.py /path/to/triage/cases.csv /path/to/new/qualification
```

`qualification.csv` keeps the original case, diagnostic, and evidence links
alongside source hashes, missing options, and qualification reasons. `p0.csv`
contains the priority-zero subset. `summary.json` counts the outcomes.
The qualifier resolves simple RV32/RV64 constraints and simple skip rules with
include and exclude options. Target predicates outside that subset, omitted
compiler options, and projected preprocess, link, or runtime coverage go to
review. Expected errors are tracked as diagnostic coverage. A compile-screen
candidate still needs a replay to establish the compiler result.
[GCC testsuite directives](https://gcc.gnu.org/onlinedocs/gccint/Directives.html)

## Expected frontend diagnostics

Use the diagnostic run for the registered negative fixtures. It uses the
original target, ABI, and optimization level, and retains the frontend and
diagnostic logs. The OpenCTI result uses `coverage=frontend-diagnostic`.

```sh
python3 regression.py run /path/to/new/target-attribute-check --expected-errors \
    --pattern gcc.target/riscv/target-attr-bad-04.c
```

The check for `target-attr-bad-04.c` requires exit status 1, the
string-argument diagnostic at the original declaration, and no pending
or published mapped WHIRL image.

## RV64IMAFDC void leaf

Replay the unchanged GCC fixture with its explicit RV64IMAFDC/LP64D options.

```sh
python3 regression.py run /path/to/new/pr109092 --pattern gcc.target/riscv/rvv/base/pr109092.c
```

The [focused OpenCTI unit](../RISCV64IMAFDC/Src/check.sh) also checks both driver
ISA spellings, source-interleaved WHIRL, the shared return expansion, the exact
ELF ISA and ABI against Clang, and the call and return under QEMU. Set
`OPEN64_GCC_RISCV_TESTSUITE` to the imported GCC testsuite directory and
`OPEN64_RV64_LLVM_BIN` to the standalone Clang and LLVM tools directory.
The unit also checks that a void body with a store reports a diagnostic.

## RV64GZK scalar C fallthrough

Replay the unchanged GCC fixture using its explicit RV64GZK/LP64 options.

```sh
python3 regression.py run /path/to/new/pr102957-2 --pattern gcc.target/riscv/pr102957-2.c
```

The [focused OpenCTI unit](../RISCV64GZK/Src/check.sh) uses the same environment
as the RV64IMAFDC unit. It inspects mapped WHIRL and uses standalone Clang
as the reference for the warning, ELF attributes, and call behavior.
The QEMU caller discards the function result. The two rejection checks cover
an effectful fallthrough and a request for compressed encoding on this ISA.
Coverage includes target selection, ELF metadata, and ordinary scalar code.
Zk-specific intrinsics and instruction selection require separate coverage.

## Signed word division and remainder

Replay the unchanged `divmod-1.c` fixture at `-O0` under RV64GC/LP64D.

```sh
python3 regression.py run /path/to/new/divmod-1 --pattern gcc.target/riscv/divmod-1.c
```

The [focused OpenCTI unit](../RISCV64Divmod/Src/check.sh) uses the same
environment as the RV64IMAFDC unit. It checks mapped WHIRL, one `divw` and one
`remw`, and the order of the two word stores. It compares ELF metadata with
Clang and runs the same QEMU harness against both assemblies. The harness
covers signed results, guard words around both destinations, and matching
output pointers. A separate case verifies clean rejection when a void leaf
contains an additional unsupported store.

## RV64 thread pointer and pointer returns

Replay the unchanged `read-thread-pointer.c` at `-O0` under RV64GC/LP64D.

```sh
python3 regression.py run /path/to/new/read-thread-pointer --pattern gcc.target/riscv/read-thread-pointer.c
```

The [focused OpenCTI unit](../RISCV64ThreadPointer/Src/check.sh) checks the
dedicated register read in WHIRL and in the assembled object. It uses Clang
as the reference and tests the result for two values of `tp` under QEMU.
Independent functions exercise pointer arguments in different ABI registers
and reading `tp` as an integer. This covers the builtin register read and
pointer leaf ABI. Native TLS symbol access has its own coverage.

## RV64 relaxed atomic stores

Replay the unchanged `pr89835.c` at `-O0` under RV64GC/LP64D.

```sh
python3 regression.py run /path/to/new/pr89835 --pattern gcc.target/riscv/pr89835.c
```

The [focused OpenCTI unit](../RISCV64RelaxedAtomicStore/Src/check.sh) checks
mapped `ATOM_STORE_N_4` and `ATOM_STORE_N_8`, the selected `sw` and `sd`, and
the lack of an AMO or fence. QEMU compares both Open64 and standalone Clang
with guard words, an aligned constant offset, aliased destinations, and
later reads of address-taken formals. The rejection cases cover acquire
ordering on stores, dynamic ordering, runtime-computed addresses, and RV64IM.

The RV64 lowering admits a sequence of aligned by-value relaxed integer
stores in a void leaf at `-O0`. The supported destinations are register
pointer formals with an optional naturally aligned constant displacement
and the frame homes of integer formals. Sources are
register-bound integer formals or signed 12-bit constants. This group uses a
freestanding single-hart caller to verify access width and source order.

## RV64 ordered atomic accesses

The [ordered-access OpenCTI unit](../RISCV64OrderedAtomics/Src/check.sh) compares
word and doubleword loads and stores against Clang at `-O0` with RV64GC/LP64D.
It covers legal constant orders, C11 by-value operands, GNU address operands,
read results discarded by the source, and thread and signal fences. Each
procedure's memory instruction sequence must match the reference after
excluding frame traffic. The same Clang caller runs both linked objects
under QEMU.

The [subword-access unit](../RISCV64SubwordAtomics/Src/check.sh) covers byte
and halfword natural alignment, guard bytes, by-address copies, and signed
or unsigned values returned in the full LP64 register. It compares widths
and fence sequences with Clang and checks the returned register bits in
QEMU.

## RV64 native atomic read-modify-write

The [RMW OpenCTI unit](../RISCV64AtomicRMW/Src/check.sh) compares the native
word and doubleword AMOs with Clang at `-O0`. It tests old and new values,
integer wraparound, discarded returns, a formal home and shared-memory
contention under QEMU. A separate NAND case checks constrained LR/SC
expansion with LLVM order bits and runs the shared-memory caller. The
dynamic-order case verifies a diagnostic.

The [native compare-exchange unit](../RISCV64NativeCompareExchange/Src/check.sh)
verifies byte, halfword, word and doubleword compare-exchange, effective
addresses of formals, and failure writeback with the LLVM RISC-V A6S
order mapping. It checks the
assembled reservation window, executes a freestanding QEMU caller against
both compilers, and checks the diagnostics for dynamic orders and a
release failure order. The separate
[mapped-WHIRL unit](../RISCV64AtomicCompareExchange/Src/check.sh) checks
the frontend contract. A separate native case verifies preserving
addressable local scalars and evaluating only the chosen arm of a
conditional expression at `-O0`.

The [masked RMW unit](../RISCV64MaskedAtomicRMW/Src/check.sh) compares
aligned byte and halfword operands with LLVM's masked word AMOs and
LR/SC sequences. It checks neighboring lanes, promotion into the full
LP64 result register, and the old/new/discarded result forms.

The [by-address exchange unit](../RISCV64AddressExchange/Src/check.sh)
verifies byte, halfword, word and XLEN exchange with an output address,
including input/output aliasing and the LLVM order suffixes.

## Implicit C11 atomics

The [implicit atomic unit](../RISCV64ImplicitAtomics/Src/check.sh) verifies
that direct scalar reads, assignments, increment/decrement and supported
integer compound assignments generate sequentially consistent WHIRL on
RV64. It compares the admitted native leaves with Clang under QEMU. The
used assignment value is verified at the mapped-WHIRL boundary. Compound
operators requiring a compare-exchange loop receive a frontend diagnostic
in this increment.

## LLVM toolchain transition

Use Clang and LLVM headers and runtimes for the RV64 toolchain. Imported GCC
sources are regression inputs for local comparison. Keep their licenses with
the source archive and outside Open64 compiler and SDK packaging.

The compile screen uses libc++ headers and LLVM assembly verification. The
current Linux compiler build still has host dependencies on `libstdc++` and
`libgcc_s`. For the compiler and SDK migration, build the host compiler and
its Clang/LLVM libraries with Clang, LLD, libc++, libc++abi, compiler-rt, and
LLVM libunwind. Inspect the link maps and recursive ELF `DT_NEEDED` closure of
the driver, frontend, backend plugins, and WHIRL tools. For hosted RV64
checks, use an LLVM runtime SDK and verify the equivalent closure on the
target executable. The C library and its headers are a separate SDK choice.

## Reproduce

Download and import the pinned GNU release archive once. The import command
checks the pinned SHA-256 and retains the source layout and relevant support
headers.

```sh
curl -fLO https://ftp.gnu.org/gnu/gcc/gcc-14.3.0/gcc-14.3.0.tar.xz
python3 regression.py import gcc-14.3.0.tar.xz
```

Run the screen from the Linux compiler environment with Python 3.8 or later,
the OpenCTI Perl script driver, and its existing `collect-riscv.sh` hook under
`$CTI_HOME/Scripts/utils/`. Set these paths before starting the run.

| Variable | Value |
| --- | --- |
| `CTI_HOME` | OpenCTI installation |
| `OPEN64_RV64_CLANG_FRONTEND` | RV64 `mapclang` executable |
| `OPEN64_RV64_DRIVER` | RV64 `opencc` executable |
| `OPEN64_RV64_PHASE_DIR` | Directory with the Open64 phase binaries and shared libraries |
| `OPEN64_RV64_IR_TOOLS` | Directory containing the matching `ir_b2a` |
| `OPEN64_RV64_SYSROOT` | RISC-V C sysroot with headers in `usr/riscv64-linux-gnu/include` or `usr/include` |
| `OPEN64_RV64_LLVM_CLANG` | Clang executable with the RISC-V integrated assembler for full compile coverage |
| `OPEN64_RV64_LIBCXX_INCLUDE_DIR` | LLVM libc++ `include/c++/v1` directory compatible with `mapclang`, required for C++ cases |
| `OPEN64_CLANG_RESOURCE_DIR` | Clang resource directory matching `mapclang` |

```sh
python3 regression.py run /path/to/new/host-mounted/run --jobs 18
```

Choose a new output directory for each run. Use `--pattern 'adddib*.c'` to
screen a focused set. The runner partitions cases into OpenCTI units under
`Regression/riscv-gcc-regression` and reconciles discovery and execution
receipts against the per-case evidence. Open `results.csv` to filter by source,
stage, or RV64 profile. Use each row's `evidence` directory to inspect the
stage commands, diagnostics, mapped `.B`, matching `.T` dump from
`ir_b2a -st -src`, and any generated `.s` and `.o`.

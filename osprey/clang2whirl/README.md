Clang based Open64 Front End
================
Copyright (C) 2019-2022 Xcalibyte (Shenzhen) Limited.

Clang 23.1.7
------------

Use a matching Clang and LLVM 23.1.7 SDK and set `CLANG_HOME` to its
installation prefix. Configure Open64 in a separate build directory for
each target and run `make clangfe`. The frontend build uses C++17 for
this SDK and resolves the LLVM libraries through its `llvm-config`.
Keep separate build directories when switching between Clang versions.

For a staged Linux installation, put `mapclang` in the prefix's `bin`
directory and make the matching SDK's builtin headers available at
`lib/clang/23/include`. The Clang driver in `mapclang` discovers this
resource directory. Raw `-cc1` callers supply the builtin header search
path when their source requires it. Use `opencc -clang -Yf,<frontend-dir>`
to exercise a staged `mapclang` with an existing Open64 installation.

The frontend builds the mapped WHIRL image in a temporary file beside
the requested output. It publishes the image only after successful
translation and finalization. A frontend error leaves any existing
destination intact and discards the temporary file.

On Apple Silicon, `./build-open64-docker.sh` defaults to the pinned
Clang 23.1.7 SDK. Set `OPEN64_LLVM_ARCHIVE` to a local copy of the
official Linux X64 archive to build without downloading it again. The
script verifies its SHA-256. It creates the
`open64:x86_64-apple-silicon-clang23` image and places wrappers in
`bin-clang23` under `OPEN64_HOST_WORK_ROOT`, which defaults to
`~/work/open64`. Set `OPEN64_CLANG_VERSION=11` to build the Ubuntu Clang 11
lane with separate build, install, and wrapper paths.
The Clang 23 compiler and runner use Ubuntu 24.04. The build compiles
the GNU runtime libraries in Ubuntu 20.04 so the legacy huge-page
library can use the older glibc headers.

To roll back, use the existing Clang 11 runner with its original install
mount, or build and select the separate Clang 11 wrapper.

```sh
OPEN64_CLANG_VERSION=11 ./build-open64-docker.sh
"${OPEN64_HOST_WORK_ROOT:-$HOME/work/open64}/bin-clang11/opencc" -clang -O0 hello.c
```

On RV64, Clang 23 supports the source spellings for binary16 and the
GNU asm `s` constraint described below. The mapper diagnoses scalable
RVV values and intrinsics before WHIRL emission.

1. Prepare LLVM & Clang
----------------
1.1 Build from source
 $ tar xf llvm-x.y.z.src.tar.xz
 $ tar xf cfe-x.y.z.src.tar.xz
 $ ln -sf `pwd`/cfe-x.y.x.src llvm-x.y.z.src/tools/clang
 $ mkdir build && cd build
 $ cmake -DCMAKE_INSTALL_PREFIX=../x.y.z/debug \
         -DCMAKE_BUILD_TYPE=Debug  -DLLVM_TARGETS_TO_BUILD=host  \
         -DLLVM_USE_LINKER=gold  -DLLVM_ENABLE_LIBEDIT=OFF  \
         -DLLVM_ENABLE_ZLIB=OFF  -DLLVM_ENABLE_LIBPFM=OFF  \
         -DLLVM_ENABLE_LIBXML2=OFF  -DCLANG_ENABLE_STATIC_ANALYZER=OFF  \
         -DCLANG_ENABLE_ARCMT=OFF -DLLVM_ENABLE_TERMINFO=OFF  \
         -DLLVM_ENABLE_CRASH_OVERRIDES=OFF -DLLVM_ENABLE_PIC=OFF  \
         -DLLVM_ENABLE_BINDINGS=OFF -DLLVM_ENABLE_OCAMLDOC=OFF  \
         ../llvm-x.y.z.src
 $ make -j && make install

 For release build, change CMAKE_BUILD_TYPE from Debug to Release and CMAKE_INSTALL_PREFIX to ../x.y.z/release

 If debug version is used, set CLANG_HOME to path to debug version binaries
 $ export CLANG_HOME=`pwd`/../x.y.z/debug
 Or to use release version:
 $ export CLANG_HOME=`pwd`/../x.y.z/release

1.2 Copy prebuilt LLVM & Clang binaries
  $ mkdir clang-prebuilt && cd clang-prebuilt
  $ scp -r xman@10.10.3.12:/mnt/cephfs/clang-prebuilt/x.y.z x.y.z

  Set CLANG_HOME to build clangfe in Step 3
  $ export CLANG_HOME=`pwd`/x.y.z/debug
  Or:
  $ export CLANG_HOME=`pwd`/x.y.z/release

2. Clone and configure mastiff (Open64)
2.1 Clone the branch
  $ git clone -b clangfe http://git.xc5.io/git/xc5-sz/mastiff.git clangfe
  $ mkdir build && cd build
  $ ../clangfe/configure --prefix=/home/open64/clangfe --disable-fortran --build=x86_64-linux-gnu --target=x86_64-linux-gnu --with-build-optimize=DEBUG --with-build-product=OPEN64 --disable-multilib

  For release build, change --with-build-optimize from DEBUG to DEFAULT

3. Build clangfe
  $ make V=1 CLANG_HOME=<PATH_TO_CLANG_BINARIES>/x.y.z/release clangfe
  Or,
  $ export CLANG_HOME=<<PATH_TO_CLANG_BINARIES>/x.y.z/release
  $ make V=1 clangfe

  The final executable 'mapclang' is about 500MB+ if linked with debug Clang/LLVM libraries and about 50MB+ if linked with release Clang/LLVM.

4. Invoke clangfe directly
  $ ./mapclang -cc1 -emit-llvm a.c
  The command above will compile a.c and generate a.B. '-cc1' and '-emit-llvm' is necessary to generate the .B file.

  $ ./mapclang -cc1 -ast-dump a.c
  The command above will print the Clang AST on screen.

5. Invoke with open64 driver
  $ opencc -clang -show -keep hello.c
  This command will invoke clang front end, inline, backend, as and linker to generate the executable

6. Internal
  This front end does Clang AST to WHIRL, NOT LLVM IR to WHIRL. The implementation is we keep the interface for Clang CodeGen (which converts Clang AST to LLVM IR) unchanged but reimplement it to do Clang AST to WHIRL. Refer dummy_gen.cxx for the implementation. dummy_gen.cxx implements the Clang
CodeGen interface and invoke WhirlGenConsumer to do the real conversion.
  The driver.cxx and cc1_main.cxx is copied from Clang/tools/driver/driver.cpp and Clang/tools/driver/cc1_main.cpp respectively with a few modification to remove unused code and header files. The goal to include the two files is to keep the command line compatibility with clang at minimal efforts.

Appendix 1. Build in the original open64 source tree
  $ git clone -b clangfe http://git.xc5.io/git/xc5-sz/mastiff.git clangfe
  $ git clone https://github.com/open64-compiler/open64.git open64
  $ cd open64/osprey
  $ ln -sf ../../clangfe/osprey/clang2whirl .
  $ cd ../..
  $ mkdir build && cd build
  $ ../open64/configure --prefix=/home/open64/clangfe --disable-fortran --build=x86_64-linux-gnu --target=x86_64-linux-gnu --with-build-optimize=DEBUG --disable-multilib
  $ cd osprey/targdir
  $ mkdir clang2whirl && cd clang2whirl
  $ cat > Makefile
BUILD_BASE     = ../../../../open64/osprey/clang2whirl
BUILD_VARIANT  =
include ../../../osprey/Makefile.gsetup
  $ make


That's it :-)

RV64 scalar alignment
---------------------

For RV64GC/LP64D, use `opencc -clang -S -O0` with the generic target.
The default matches GCC 14.3's Rocket alignment behavior. It defines
`__riscv_misaligned_slow` and emits `.attribute unaligned_access, 0`.
`-mstrict-align` selects `__riscv_misaligned_avoid` and retains the zero
attribute. `-mno-strict-align` selects `__riscv_misaligned_slow` and sets
the attribute to one. When both switches occur, the last one applies.
`-mriscv-attribute` is accepted because the RV64 assembly already emits
these target attributes.

Clang 23's built-in alignment predefines are cleared before Open64
selects the policy above. User `-D` and `-U` options still apply in
command-line order after that selection.

Nonvolatile unsigned packed scalar members reached directly through a
formal pointer use ordered byte operations when natural alignment cannot
be proved. The generic slow policy uses this expansion even when the
non-strict mode permits unaligned machine accesses. An ordinary 32-bit
integer literal leaf returns the 32-bit value sign-extended to XLEN.

For a split `mapclang -cc1` and `opencc -x whirl` invocation, pass the
same alignment options to each command. The WHIRL object represents the
member's existing type, offset, and alignment. The backend assembly
policy comes from the backend invocation.

The OpenCTI unit `Regression/RISCV64ScalarAlignment` uses a GCC 14.3
cross compiler selected by `OPEN64_RV64_GCC14`. It compares predefines
and ELF attributes, and uses QEMU user mode to check the packed memory
and integer return values generated by both compilers.


RV64 GNU asm and frontend predefines
-----------------------------------

The RV64 frontend maps GNU asm with simple register outputs, register or
immediate inputs, and named clobbers using existing WHIRL asm nodes. For
Clang 11, apply `clang-11-riscv-asm-symbol.patch` to the Clang source root
to accept the `s` constraint. The mapper checks that its operand denotes
a static symbol address. Asm goto remains a diagnosed frontend capability
gap. These forms can be inspected with `ir_b2a -st -src`.

The frontend accepts `-misa-spec=2.2` and `-misa-spec=20191213` for the
corresponding versioned RISC-V predefines. PIC flags select Clang's PIC
level and the GCC-compatible `__riscv_cmodel_medany` predefine.
The GCC `fminf32`, `fminf64`, `fmaxf32`, and `fmaxf64` builtin spellings
select Clang's existing float and double builtins on RV64.


RV64GC with the LP64 calling convention
---------------------------------------

Use `opencc -clang -O0 -S -march=rv64gc -mabi=lp64`. Named `float`
and `double` values share the integer argument registers, and the result
uses `a0`. WHIRL retains `F4` and `F8`. Code generation uses hardware F/D
for same-width leaf arithmetic and preserves the integer register
representation through direct, same-signature forwarding calls. This
path covers register arguments at `-O0`.

`-march=rv64gc_zihintntl` also accepts the explicit version `zihintntl1p0`.
The driver selects the extension predefines for frontend translation to
mapped WHIRL. `-mcmodel=medlow` selects the default RV64 code model.
`Regression/RISCV64LP64` compares the profile predefines with GCC 14.3
and inspects the resulting WHIRL. Its separate LP64 checks compare ELF ABI
flags and run calls between Open64 and GCC in both directions.


RV64 binary16 storage and by-value LP64D calls
----------------------------------------------

The RV64 frontend can lower standalone `_Float16` globals with no initializer
or a constant initializer. The frontend evaluates the initializer using Clang
and writes its exact binary16 bits into a two-byte WHIRL storage slot of type
`U2`.

At `-O0`, the RV64 backend emits the mapped two-byte representation and
keeps the symbol's size, alignment, and linkage. Initialized data uses
`.data` or `.rodata`, and ordinary uninitialized definitions use `.bss`.
A translation unit can contain just these definitions.

At `-O0`, a fixed-prototype C or C-linkage function returning `_Float16` can
return an incoming half argument, return a scalar literal, or directly forward
the original arguments in order to a function with the same signature. The
parameters may include halves, floats, doubles, unsigned 32-bit integers,
and 64-bit integers, within the eight registers of each ABI bank. The mapped
WHIRL uses `F8` as an opaque register carrier for by-value halves and `U2` for
two-byte objects. Returning a literal sets the upper 48 bits to ones.
Register copies and forwarding preserve the full NaN-boxed value, including
its binary16 payload. See the [RISC-V LP64D calling convention](https://docs.riscv.org/reference/abi/v1.0/riscv-cc-procedure-calling-convention.html).

At `-O0` a single add, subtract, multiply, or divide of two incoming
LP64D binary16 values can reach assembly. The mapper widens with
`__extendhfsf2`, computes in F4, and narrows with `__truncsfhf2`.
Link these helpers from LLVM compiler-rt built for RV64 LP64D with
`COMPILER_RT_HAS_FLOAT16` so the half operand or result uses an FPR.
All six C comparison predicates on two incoming half operands return
an integer Boolean through the same widening path. RV64GC selects
`feq.s`, `flt.s`, or `fle.s` from the F4 WHIRL operand descriptor.
`Regression/RISCV64FloatingObjects` replays GCC's original `_Float16.C`
with `-fno-exceptions` and checks NaNs, signed zeros, infinities, and
subnormals under QEMU. Set `OPEN64_GCC_RISCV_TESTSUITE` to the imported
GCC testsuite directory for the original fixture.
Fixed-prototype C procedures at `-O0` can also store through an indexed
binary16 pointer parameter. Indexed inputs are loaded as two-byte payloads.
A direct copy stores those bits without a floating-point conversion. For
arithmetic on indexed half inputs, widen
the operands with `__extendhfsf2`, compute in F4, and narrow once before
the two-byte store. An indexed store can also narrow an integer of up to
16 bits after exact conversion to F4.
Nonvolatile scalar locals and naturally aligned record fields use two-byte
stores and loads. Reads and writes of ordinary globals use those same
halfword widths with medany or PIC GOT addresses. Fixed-prototype
direct and indirect calls pass the boxed value after loading it from storage.
Once LP64D exhausts its FPR arguments, the integer calling convention supplies
the 16-bit payload in a GPR or an eight-byte-aligned stack argument slot.
The callee builds the canonical NaN box when it copies the payload into a local formal home. RV64GC/LP64 uses
the integer convention for all half arguments and returns, with boxing at
function entry and when reading an integer-convention call result.

Use a Clang build that enables the RISC-V `_Float16` language type. For the
LLVM 11 build above, apply `clang-11-riscv-float16.patch` from this directory
to the Clang source root with `patch -p1` before building Clang. The patch
backports the target flag from [LLVM D105001](https://reviews.llvm.org/D105001).
It enables source parsing for `mapclang`. The RISC-V Open64 backend and the
test suite use their own instruction selection.

The optional OpenCTI unit `Regression/RISCV64Float16` requires this
Float16-capable `mapclang` and the matching `ir_b2a`. It checks mapped
storage in C and C++ and the diagnostics for uses outside this increment
at `-O0`. Its assembly and QEMU cases also require the RV64 driver and CG
phase, GNU RISC-V binutils, and QEMU user mode. They check ELF symbol
sizes and sections, exact binary16 bytes, and zero-filled writable storage.
The ABI cases inspect the generated code and use a separate RISC-V assembly
caller and callee under QEMU to verify the argument and return register bits.

RV64 binary16 variadic calls at `-O0`
-------------------------------------

The RV64GC LP64 and LP64D scalar variadic path preserves unnamed
`_Float16` values as binary16. Each unnamed argument in the supported
one-slot profile uses the integer calling convention. A named binary16
argument still uses the selected ABI's named argument rules, including
NaN-boxing in a floating register under LP64D.

The RISC-V `va_list` is a pointer. `va_start` points it at the first
unnamed integer register save or the first unnamed incoming stack slot.
`va_arg(ap, _Float16)` loads the two-byte payload and advances the cursor by
eight bytes. The existing WHIRL scalar representation handles storage, and
the existing boxed value representation handles fixed arguments and returns.
Variadic values that require multiple slots or aggregate classification are
outside this path.

`Regression/RISCV64FloatingObjects` assembles both ABIs and checks both call
directions against GCC-built code with QEMU. Fixtures cover direct and
indirect calls, registers, the save-area/stack boundary, and named arguments
already occupying the stack. They check exact signed-zero, subnormal, and
NaN payload bits alongside integer arguments.

RV64 complex values at `-O0`
----------------------------

`_Complex float` and `_Complex double` retain `C4` and `C8` in mapped
WHIRL. LP64D uses consecutive floating-point registers for a named complex
argument when both registers are available. Otherwise the whole argument
is classified by the integer convention, which can put the first word of
a `_Complex double` in `a7` and the second on the stack. The remaining
floating-point register stays available for a subsequent scalar argument.
LP64 uses the integer convention for all complex arguments and returns.
LP64D returns both components in `fa0` and `fa1`. Straight-line direct and
indirect callers use fixed frame homes for values live across calls and
lowered local control flow. Mixed real and complex operators keep the
real operand scalar. This preserves an untouched imaginary component
in addition, including a negative zero. Real divided by complex uses
the existing typed complex division path.

Complex multiplication uses LLVM compiler-rt. Finite complex division
uses binary64 intermediates for binary32 components and IEEE binary128
intermediates for binary64 components. The target runtime source is
`osprey/libopen64rt/RISCV64/complex_div.c`. Compile it for
`--target=riscv64-linux-gnu -march=rv64gc -mabi=<abi> -ffreestanding -ffp-contract=off`
and link it with LLVM compiler-rt built for the selected LP64 or LP64D ABI. This is the external link
step for Open64's assembly output. The runtime delegates nonfinite operands
and zero denominators to LLVM's complex division helpers.

`_Complex _Float16` objects use an existing WHIRL structure with two
`U2` fields at offsets 0 and 2. Global and indirect loads and stores preserve
both payloads using independent halfword accesses. Fixed-prototype arguments and
returns use a named `U4` value carrier with the real payload in the low
16 bits. LP64D uses two NaN-boxed FPRs when a pair is available. LP64 and
the LP64D fallback transfer the packed value through the integer
convention. The `-O0` path covers construction, copies, unary sign
changes, conjugation, and addition, subtraction, multiplication, and
division. Arithmetic widens through the existing complex binary32
lowering and narrows each result lane at the expression boundary.

`Regression/RISCV64FloatingObjects` compares its ABI and arithmetic probes
with the GCC executable selected by `OPEN64_RV64_GCC_ORACLE`. The
Open64 side links using LLVM. Set `OPEN64_RV64_COMPILER_RT` to the
directory containing the LP64D half conversion objects,
`OPEN64_RV64_COMPLEX_COMPILER_RT` to the directory containing the LLVM
`lp64d-mulsc3.o`, `lp64d-muldc3.o`, `lp64d-divsc3.o`, and
`lp64d-divdc3.o` objects, `OPEN64_RV64_DIVISION_RUNTIME` to the
compiled `complex_div.o`, and `OPEN64_RV64_QUAD_COMPILER_RT` to the
matching LLVM binary128 builtins archive. For the LP64 cases, provide
the corresponding half objects, division object and binary128 archive in
`OPEN64_RV64_LP64_COMPILER_RT`, `OPEN64_RV64_LP64_DIVISION_RUNTIME` and
`OPEN64_RV64_LP64_QUAD_COMPILER_RT`. The complex compiler-rt directory
contains the `lp64-*.o` objects as well.

RV64 C tentative definitions
----------------------------

RV64 C uses ordinary definitions by default. `-fcommon` selects common
storage for eligible external tentative definitions, and `-fno-common`
restores the default. The last option applies. Explicit `common` and
`nocommon` attributes select the declaration's policy where applicable.
Clang completes tentative definitions after parsing the translation unit.
The mapper then selects the WHIRL storage class and retains initialized
definitions, local bindings, thread-local storage and named sections.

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

### WHIRL construction options

Use `opencc -clang -O0 -keep -show -OPT:wn_simp=off hello.c` to inspect
WHIRL with the simplifier disabled. The driver sends each `-OPT:` group
in order to both `mapclang -cc1` and the backend. A direct invocation of
`mapclang -cc1` accepts the same groups. The mapper selects
`wn_simplify` (abbreviated `wn_simp`) and leaves other group members
to their owning phases. The last setting wins, including within a
colon-separated group. The default remains on.

This switch controls Open64's WN simplifier. Clang still evaluates
language-required constants. To inspect the difference, save each
`.B` separately and run `ir_b2a -st -src` with the original source
available. For example, with the RV64 iround builtin the disabled
form retains a floating operand and an NINT intrinsic for shared CG.
A later backend invocation cannot recover a tree already folded in
the frontend.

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


RV64 binary16 through shared CG
---------------------------------

On RV64GC, binary16 objects use two-byte `U2` storage with
two-byte natural alignment. Scalar LP64 and LP64D frontend admission is
independent of optimization level. Clang's ordinary constant evaluator folds size
and alignment queries. The shared layout and initializer emitter handle
scalar and fixed-size array globals. With Clang 23, they also handle static
complex binary16 as two consecutive two-byte fields.

Fixed-prototype, register-only scalar calls use a `U4` payload on LP64 and
an opaque `F8` carrier on LP64D. LP64D literals and register transfers
preserve the 48 high NaN-box bits. The shared parameter and return classifier
assigns the ABI registers. The RV64 target hooks emit the required register
moves and width-specific memory operations.

Constant procedure statics use the same evaluated initializer path as
file-scope data. Direct dereferences of scalar half pointer parameters
load and store halfwords. A named complex binary16 object supports
`__real__` and `__imag__` component lvalues through the existing record
fields. Executable complex binary16 arithmetic and by-value calls
receive separate diagnostics.

The admitted scalar casts widen a halfword read to `float`, or narrow
`float` and `double` expressions directly to halfword storage. They use
the corresponding LLVM compiler-rt conversion at the cast so a double
input is rounded directly to binary16.

Admitted scalar arithmetic widens binary16 operands to `F4`, uses the common
WHIRL arithmetic and comparisons, and narrows an arithmetic result once.
Baseline RV64GC uses LLVM compiler-rt conversion helpers. The OpenCTI
`Regression/RISCV64Float16` unit tests exact bits, by-value calls, indexed
arithmetic, and the shared volatile load/store flag on LP64 and LP64D.
Set `OPEN64_RV64_COMPILER_RT` and `OPEN64_RV64_LP64_COMPILER_RT` to the
matching compiler-rt object directories for the execution checks.

Prototyped scalar variadic calls use the integer bank and overflow stack
slots for unnamed binary16 values on both ABIs. The shared entry lowerer
saves the unused integer argument registers. Shared layout places those
saves next to the incoming stack arguments. The linear `va_list` cursor
advances by eight bytes and reads binary16 with a two-byte load.

The `qemu-variadic-*` checks use GCC 14.3 as the independent ABI oracle
through `OPEN64_RV64_GCC14`. The `gcc-float16-basic-*` checks replay the
unmodified upstream fixture with `OPEN64_GCC_RISCV_TESTSUITE` pointing to
the GCC testsuite and `OPEN64_RV64_CLANG_RESOURCE_INCLUDE` pointing to
Clang's builtin headers.

Binary16 arithmetic returns accept exact literal conversions
through the same F4 expression builder that handles assignments. The
mapper accepts direct K&R calls when Clang supplies the fixed parameter
types and the promoted actuals match. Such calls use the existing shared
argument and return assignment. A stored result uses the halfword
payload. The `qemu-kr-*` checks cover GCC interoperability on both ABIs.

Unknown parameter lists, named floating-point register-bank overflow,
and general complex-half expressions and calls still require qualification.
The complex globals checks use Clang 23 because Clang 19 rejects the source
type during parsing.

RV64 C tentative definitions
----------------------------

RV64 C uses ordinary definitions by default. `-fcommon` selects common
storage for eligible external tentative definitions, and `-fno-common`
restores the default. The last option applies. Explicit `common` and
`nocommon` attributes select the declaration's policy where applicable.
Clang completes tentative definitions after parsing the translation unit.
The mapper then selects the WHIRL storage class and retains initialized
definitions, local bindings, thread-local storage and named sections.

Clang C integer-conversion compatibility
---------------------------------------

Open64 implies `-Wno-error=int-conversion` in clang2whirl. An implicit
pointer-to-integer or integer-to-pointer conversion diagnosed by that
warning group is therefore accepted with a warning by default. The
driver still forwards user options. Use `-Wf,-Werror=int-conversion` to
restore the error or specify `-Werror=int-conversion` on a direct cc1
invocation. This policy applies across Clang frontend targets.

RV64 scalar legacy builtins
---------------------------

RV64IMAC/LP64 admits the integer profile without F/D. RV64GC_Zbkb selects
generated native pack, packh and packw entries. RV64GC_Ztso retains the
existing atomic A-extension lowering with its conservative ordering.

For GNU C `__builtin_apply`, an argument block supplied by a compatible
RV64 caller contains the incoming stack address, a0-a7 and, in LP64D,
fa0-fa7. The size operand counts stack argument bytes. The mapper
creates the usual WHIRL dynamic allocation, byte copy and an indirect
call using both register banks through shared parameter lowering. A
used result is an automatic temporary containing a0/a1 followed by
fa0/fa1 on LP64D. It is valid during the enclosing activation. This
path implements the application of an existing argument block.
`__builtin_apply_args` and `__builtin_return` remain separate features.

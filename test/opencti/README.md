# Open64 RISC-V tests in OpenCTI

Select `Regression/Open64` to discover `Regression/Open64/RISCV64`.
Milestone 1 has separate cases for configure, driver options, and target tables.

Use the [GCC RISC-V regression screen](groups/Regression/riscv-gcc-regression/README.md)
to import the pinned upstream fixtures, enroll them in OpenCTI, and retain
compiler-stage evidence. Its fix log links the focused binary16, LP64,
scalar-alignment, and frontend asm checks.

Select `Regression/RISCV64AtomicCompareExchange` to check ordered integer
compare-exchange at `-O0` through mapped WHIRL. Set `OPEN64_RV64_CLANG_FRONTEND`
to the RV64 mapper and `OPEN64_RV64_IR_TOOLS` to the matching tools directory.
The four cases use `ir_b2a -st -src` to check GNU scalar and indirect operands,
C11 weak and strong forms, and the legacy three-operand `__sync` control.
These checks certify the mapped WHIRL boundary. RV64 CAS assembly and
execution require the target lowering.

The LP64 and scalar-alignment reference checks use GCC 14.3 via
`OPEN64_RV64_GCC14`. For those units, set `OPEN64_RV64_CROSS_PREFIX` to
RISC-V binutils that accept the versioned ISA attributes emitted by that
compiler, including `zicsr` and `zifencei`.

The [Milestone 2 coverage inventory](rv64-m2-coverage.csv) maps each planned
scalar check to its stable case ID.

| Case | Expected result |
| --- | --- |
| `target-config-rv64.case` | The x86-64 Linux host configuration selects the RV64 output directory and `TARG_RISCV64`. Legacy recursive toolchain configuration and hosted runtime makefiles are absent. |
| `target-config-x86.case` | The x86-64 Linux output target still selects `x8664` and `TARG_X8664`. |
| `target-config-rv32-rejected.case` | Configure rejects the unsupported RV32 output target with the target diagnostic. |
| `target-config-non-x86-host-rejected.case` | Configure diagnoses the unsupported RISC-V host for an RV64 output build before generating makefiles. |
| `target-options-default.case` | The driver selects RV64IM/LP64 and the generic processor by default. The `-### -O0 -S` backend command shows the target tuple and assembly output path. |
| `target-options-explicit.case` | The same command accepts the explicit ISA, ABI, CPU, and tuning flags and also forwards an unrelated optimizer option. |
| `target-options-rv64ima.case` | `-march=rv64ima -mabi=lp64` forwards the RV64IMA/LP64 tuple and preserves an unrelated optimizer option. |
| `target-options-rv64ima-targ-group.case` | `-TARG:isa=rv64ima:abi=lp64` selects the same ISA and ABI through the standard target option group. |
| `target-options-rv64gc.case` | `-march=rv64gc -mabi=lp64d` selects the hosted profile and preserves an unrelated optimizer option. |
| `target-options-rv64gc-lp64.case` | The driver forwards RV64GC with the explicitly selected LP64 integer calling convention and preserves an unrelated optimizer option. |
| `target-options-rv64gcv.case` | The driver enables V in Clang, forwards the RV64GCV/LP64D tuple to the backend, and preserves an unrelated optimizer option. |
| `target-options-rv64gcv-lp64-rejected.case` | The driver diagnoses an incompatible soft-float ABI selection with RV64GCV. |
| `target-options-rv32-rejected.case` | The driver rejects `-march=rv32im`. |
| `target-options-extension-rejected.case` | The driver rejects `-march=rv64im_zba`. |
| `target-options-lp64d-rejected.case` | The driver diagnoses LP64D when selected with the default RV64IM ISA. |
| `target-options-targ-group-rejected.case` | A conflicting ABI in the standard `-TARG` group is rejected. |
| `target-tables-consistency.case` | A linked probe initializes RV64IM/LP64, RV64IMA/LP64, RV64GC/LP64D, and RV64GCV/LP64D separately and checks instruction membership, register roles, operands, scheduling, printing, and representative encodings. |
| `target-tables-reproducible.case` | Two clean builds produce byte-identical generated table sources, headers, and export lists. |
| `atomic-rv64ima-fetch-add.case` | The default RV64IM profile rejects the mapped image. RV64IMA allocates and emits `amoadd.d.aqrl` at `-O0` through `-O3`. The object encoding and phase traces are inspected. A static caller in QEMU checks the old return value, updated memory, guard words, and stack against the same assertions for an independent GCC copy of the C fixture. |
| `reject-rv64ima-atomic-fence.case` | The driver and direct backend diagnose the unsupported fence under RV64IMA before lowering and leave no assembly output. |
| `lp64d-scalar.case` | An independent GCC caller checks F8 addition and F4 division, including signed zero, dynamic rounding, and exception flags, under QEMU at all four Open64 optimization levels. It checks the mapped ABI flag and the LP64/LP64D mismatch diagnostic. |
| `lp64d-hosted.case` | A GCC Linux process loads the Open64 DSO and checks mixed calls, a preempted GOT symbol, two TLS instances, concurrent fetch-and-add, fetch-and-XOR, the full barrier, and unwind across Open64. The ELF evidence checks C encoding, call relaxation, PLT, GOT and TLS relocations, and DWARF line and frame records. |
| `lp64d-frontend.case` | Native RISC-V Clang produces an LP64D mapped WHIRL image from C. The test retains the source AST, inspection listing, and native code-generation trace, then uses GNU tools to assemble and link a hosted test that executes in QEMU. |
| `frontend-reject-lp64.case`, `frontend-reject-lp64f.case`, `frontend-reject-ilp32f.case` | At `-O0`, the RISC-V Clang-to-WHIRL frontend reports the requested target and ABI, exits with status 1, and creates no mapped output. |
| `frontend-accept-lp64d.case`, `frontend-accept-ilp32d.case` | At `-O0`, the same source produces a mapped image whose `ir_b2a -st -src` trace shows the original addition and `F8ADD`. |
| `asm-rvv-add-u32.case` | The source frontend feeds a scalar counted loop to native CG. The assembly and disassembly show hardware VL, unmasked vector loads/add/store, and VL-based address increments. RV64GC diagnoses the same vector leaf before publishing assembly. |
| `qemu-rvv-add-u32.case` | The GNU-linked RVV 1.0 executable runs at confirmed VLEN 128 and VLEN 256. A scalar GCC oracle checks zero length, uneven tails, unsigned lane wraparound, aliasing of the two inputs, and all guard elements. |
| `reject-rvv-unqualified-destination.case` | Native CG diagnoses a missing `restrict` destination before publishing assembly. |
| `asm-rvv-masked-add-u32.case` | Native CG produces `vmsne.vi` into v0 and four `v0.t` consumers. The assembled object confirms masked loads, add and store, and the assembly advances all four arrays by returned VL. |
| `qemu-rvv-masked-add-u32.case` | The GCC oracle verifies masked lane values, partial chunks, and untouched disabled destinations at confirmed VLEN 128 and 256. Protected pages check that disabled lanes suppress both data loads and the store. |
| `reject-rvv-masked-predicate.case` | The reversed predicate is rejected before assembly is published. |
| `asm-rvv-add-u64.case` | The object shows unmasked `vle64.v`, `vadd.vv`, and `vse64.v` under `e64,m1,ta,ma`. Pointers advance by eight bytes per lane processed. |
| `qemu-rvv-add-u64.case` | At confirmed VLEN 128 and 256 the scalar oracle checks carry across bit 31, unsigned 64-bit wrap, zero count, tails, and aliased read inputs. |
| `asm-rvv-masked-add-u64.case` | The object shows a U64 mask-word load, `vmsne.vi` into v0, and `v0.t` on both data loads, the add, and the store. All four pointers use the eight-byte step. |
| `qemu-rvv-masked-add-u64.case` | At confirmed VLEN 128 and 256 the oracle checks full-width arithmetic and high-half-only mask values. Guard pages verify disabled-lane memory suppression. |
| `reject-rvv-masked-mixed-width-u64.case` | Native CG diagnoses U64 data with U32 mask words before publishing assembly. |
| `whirl-header-identity.case` | The shared RV64 header predicate admits the two mapped ABIs and rejects incompatible machine, class, endian, single-float ABI, compression flag, and ordinary ELF object headers. |
| `whirl-inspection.case` | A native-target writer produces `leaf.B`, and a separate `ir_b2a -st -src` writes `leaf.T` with the procedure, return operation, and source line. |
| `backend-load.case` | The native backend resolves `be.so` from the selected phase directory, identifies the RISC-V target, and loads `cg.so` with immediate symbol resolution. A separate `be` invocation compiles the mapped leaf to assembly. |
| `asm-leaf.case` | The native driver compiles the mapped constant-return leaf with `-O0 -S`. The output contains the RV64IM instruction sequence for returning 42 in the LP64 result register. |
| `qemu-leaf.case` | GNU RISC-V tools assemble that output as RV64IM/LP64. A static test caller checks the full 64-bit result through QEMU's exit status. |
| `asm-add64.case` | The native driver emits the full-width `add a0,a0,a1` and a register return for the mapped two-formal leaf. |
| `qemu-add64-carry.case` | QEMU checks the full result of `0xffffffff + 1` against `0x100000000`. |
| `qemu-add64-wraparound.case` | QEMU checks the full result of `UINT64_MAX + 1` against zero. |
| `asm-shared-op-allocation.case` | The native `-O0` trace shows the shared binary-expression converter and an unassigned U8ADD input or result TN receiving a physical register from LRA. QEMU executes the same emitted assembly for carry and wraparound. |
| `asm-u32-to-u64.case` | Checks the driver's two-instruction zero extension and register return. |
| `qemu-u32-to-u64.case` | Checks unsigned values with bit 31 set and a control value with that bit clear. The caller supplies the LP64 sign-extended register inputs. |
| `asm-signed-branch.case` | Checks the signed `bge` and both terminal returns selected for a signed less-than condition. |
| `qemu-signed-branch.case` | Checks signed ordering for two opposite operand orders and equality. |
| `asm-unsigned-branch.case` | Checks the unsigned `bgeu` and both terminal returns selected for an unsigned less-than condition. |
| `qemu-unsigned-branch.case` | Checks unsigned ordering for the same register bit patterns, including equality. |
| `asm-counted-loop.case` and `qemu-counted-loop.case` | Check the zero-trip guard, countdown backedge and accumulated result for zero, one and multiple iterations. |
| `asm-mul64.case` and `qemu-mul64.case` | Check the RV64IM `mul` and the full U64 result, including wraparound. |
| `asm-div64.case` and `qemu-div64.case` | Check signed `div` and truncation toward zero for mixed-sign inputs. |
| `asm-udiv64.case` and `qemu-udiv64.case` | Check `divu` with high-bit operands and a quotient of zero. |
| `asm-rem64.case` and `qemu-rem64.case` | Check signed `rem` and the sign of a nonzero remainder. |
| `asm-urem64.case` and `qemu-urem64.case` | Check `remu` with high-bit operands and a numerator smaller than the divisor. |
| `asm-offset-load.case` and `qemu-offset-load.case` | Check aligned U8/U16/U32/U64 loads just inside and outside the signed 12-bit displacement range. QEMU checks the full returned value, including zero extension. |
| `asm-offset-store.case` and `qemu-offset-store.case` | Check the same range for stores. QEMU checks the written value, unchanged adjacent sentinel bytes and preservation of the original value argument. |
| `asm-large-constant.case` and `qemu-large-constant.case` | Check real RV64 constant materialization and full 64-bit results around immediate and sign boundaries. |
| `asm-stack-spill.case` and `qemu-stack-spill.case` | Recover the fixed frame and spill displacements from assembly and check QEMU results, stack restoration and caller canaries. |
| `asm-scalar-call.case` and `qemu-scalar-call.case` | Check reserved gp/tp, reversed LP64 call arguments, two live values in saved registers, matched saves and restores, and the external call relocation. The QEMU probe checks 16-byte alignment at the call boundary before transferring control to the compiled callee. |
| `lp64-interop-open64-calls-gcc.case` | Open64 compiles the caller from mapped WHIRL and GCC compiles the C callee. The mixed executable checks four full-width results, stack alignment and restoration, and register canaries in QEMU. |
| `lp64-interop-gcc-calls-open64.case` | GCC compiles the C caller and Open64 compiles the callee from mapped WHIRL. The same QEMU probe checks argument order, the full-width return, and ABI preservation. |
| `lp64-interop-stack-*.case` | The two GCC link directions verify eight integer register arguments and two incoming stack arguments. |
| `lp64-interop-vararg-*.case` | Each compiler direction exercises an unnamed XLEN value in a7 followed by an unnamed XLEN value on the stack. |
| `lp64-interop-pair-*.case` | Each direction passes a two-word aggregate split across a7 and the stack. |
| `lp64-interop-return-pair-*.case` | Each direction returns both aggregate words in a0 and a1. |
| `lp64-interop-hidden-*.case` | Each direction returns a three-word aggregate through a caller-provided address. The probe checks both adjacent guard words. |
| `asm-indirect-call.case` and `qemu-indirect-call.case` | Check reserved gp/tp, typed ICALL, the relocation-free register call and return, pointer preservation across argument setup, and matched frame saves and restores. QEMU selects two compiled callees, checks wraparound and stack alignment, and verifies that the caller returns with its stack and saved register restored. |
| `asm-pcrel-data.case` and `qemu-pcrel-data.case` | Check compiler emission of one initialized data word, HI20 references to its symbol, LO12_I references to their AUIPC labels, and the linked instruction pairs on both sides of the symbol. QEMU verifies that both compiled loads return the full 64-bit word before and after it changes. |
| `asm-branch-near.case`, `asm-branch-far.case`, and `asm-branch-jal-limit.case` | Check a direct conditional at 4,092 bytes and the inverted condition with `jal` at 4,096 and 1,048,568 bytes, measured from the transfer instruction. |
| `asm-branch-out-of-range.case` | At 1,048,584 bytes, verify the inverted condition over a PC-relative `auipc`/`jalr` pair and inspect the paired relocations. |
| `qemu-branch-near.case`, `qemu-branch-far.case`, `qemu-branch-jal-limit.case`, and `qemu-branch-out-of-range.case` | Execute both branch outcomes for each span, including equality and full-width unsigned results from the unrolled fallthrough. |
| `reject-fp-return.case`, `reject-fp-expression.case` | Require the floating-point diagnostic for a function signature and for an intermediate expression in an integer function. |
| `reject-atomic-rmw.case`, `reject-atomic-fence.case` | Reject the legacy sync read-modify-write and the C/C++ atomic fence before lowering. |
| `reject-variadic.case`, `reject-variadic-call.case`, `reject-aggregate.case` | Diagnose a variadic definition, a call to a variadic declaration, and a by-value aggregate argument. |
| `reject-object.case`, `reject-backend-object.case`, `reject-debug.case` | Require distinct errors from the driver object path, the direct backend object path, and CG debug output. Also check that `-g0` still emits assembly. |
| `asm-unaligned-load.case`, `asm-unaligned-store.case` | Require eight byte accesses for a 64-bit access one byte past an aligned base after shared lowering. |
| `asm-complex-globals.case`, `qemu-complex-globals.case` | Check C4/C8 global component bits and symbol sizes at `-O0`, including read-only C8 data and LP64D accessor returns. |
| `qemu-scalar-semantics.case` | Verify RV64 float-to-integer rounding modes, quiet FP comparisons and exception flags, a 16-bit byte swap, and scalar inline assembly through mapped WHIRL and QEMU. |
| `reject-pcrel-anchor.case`, `reject-pcrel-range.case` | Require GNU ld to reject a misplaced low-relocation anchor and a target beyond medany reach. |
| `reject-elf-abi.case` | Run the valid freestanding leaf, then require the ELF check to reject a copy that claims the floating-point ABI before running QEMU. |

The harness invokes the candidate checkout's checked-in `configure` in a
case-specific directory and checks its status, diagnostics, or generated
make configuration. OpenCTI checks both the harness exit status and the
expected output in `Masters/`. The driver tests use `-###` to observe the
backend command, so they can run before a native backend build is available.
The backend and WHIRL inspection scripts require built native tools. They
report a prerequisite failure if the tools are missing. Division and remainder
cases use nonzero divisors and exclude signed quotient overflow.

The `opt-rv64-*.case` entries certify native scalar assembly at `-O0`
through `-O3` against the same QEMU oracles. The named fixture cases cover
constant, arithmetic, conversion, branch, and structured-loop behavior.
The schedule-off case verifies both CG scheduling controls. The phase-images
case retains inspectable before and after mapped WHIRL for WOPT and LNO.

## Register with a native OpenCTI worker

Use a native Linux/amd64 Docker engine and a pinned OpenCTI-compatible
Linux/amd64 worker image. Include the exact candidate Open64 source tree in
the image at `/opt/open64-src`, including checked-in configure inputs. Record
the source revision with the image and identify any included working-tree
changes. Include the corresponding native-target driver as
`/opt/open64-rv64/bin/opencc`. Build it from the configured Open64 build
directory with `make driver`. Keep the worker's existing OpenCTI compiler
tools and include GNU Make and a host C and C++ toolchain for the table cases.
The table cases build the candidate target info in fresh directories.
The remaining worker inputs are `ir_b2a` and `riscv64_whirl_fixture` under
`/opt/open64-rv64/bin`, and `be`, `be.so`, and `cg.so` under
`/opt/open64-rv64/libexec`. Use `make riscv64_whirl_fixture` to build the
inspector and fixture together. The optimization cases also require
`wopt.so`, `lno.so`, and `ipl.so` in the same phase directory.
Use `make lno.so` to build the optimizer plugins and their dependencies.
Local runs can set `OPEN64_RV64_IR_TOOLS`
and `OPEN64_RV64_PHASE_DIR` to the directories containing those binaries.
Set `OPEN64_RV64_DRIVER` to the candidate driver for the scalar leaf cases.
The QEMU cases use GNU RISC-V assembler, linker, readelf, and objdump.
Set `OPEN64_RV64_CROSS_PREFIX` to their prefix and `OPEN64_QEMU_RISCV64`
to the pinned user-mode emulator when these tools are outside the default PATH.
The mixed-compiler cases also require a GCC executable targeting RV64,
with support for `-march=rv64im -mabi=lp64`. The atomic case uses
`-march=rv64ima -mabi=lp64` with GCC and GNU binutils. Set
`OPEN64_RV64_GCC` to the GCC executable path when it is installed
separately from the binutils prefix.
The LP64D checks require GCC and binutils with RV64GC support. For the hosted
and frontend checks, set `OPEN64_RV64_SYSROOT` to the Linux sysroot that
contains `usr/riscv64-linux-gnu` with the glibc runtime and development
files. Build the native frontend with `make clangfe CLANG_HOME=/path/to/llvm`
and set `OPEN64_RV64_CLANG_FRONTEND` to that build's `mapclang`.
For RVV cases, set `OPEN64_RVV_CROSS_PREFIX` and `OPEN64_RVV_QEMU` to
tools that support ratified V 1.0. The initial run uses GNU binutils
2.42 and QEMU 7.2, with a separate GCC compiler for the scalar oracle.
The RVV executable is freestanding and uses the scalar LP64D ABI.

From this suite directory, make an input packet with the registered groups,
collector, and options.

```sh
COPYFILE_DISABLE=1 tar -cf /tmp/open64-riscv-opencti.tar run.opt groups dependencies
```

Run the following from the OpenCTI checkout. Set `OPENCTI_STATE` to the
dashboard's state directory and `OPENCTI_WORKER_IMAGE` to the prepared image.

```sh
image_id=$(docker image inspect "$OPENCTI_WORKER_IMAGE" --format '{{.Id}}')
python3 -B -m cti.native_catalog --state-dir "$OPENCTI_STATE" resolve \
    --archive /tmp/open64-riscv-opencti.tar --image "$image_id" --native-only
```

The resolver registers the plan and lists the selected test IDs. Submit the
plan through **Submit tests** and review each verdict and its evidence in
**Run matrix**. For a local OpenCTI deployment, the checks also accept
`OPEN64_SOURCE_ROOT` and `OPEN64_RV64_DRIVER` as absolute paths. Local
table replay can use `OPEN64_RV64_TABLES_A` and `OPEN64_RV64_TABLES_B` for
two previously generated build directories. The optional
`OPEN64_RV64_TEST_CPPFLAGS` and `OPEN64_RV64_TEST_LIB` apply only to the
local probe compile and link.

### RV32 scalar profile and expected-diagnostic checks

The `Regression/Open64/RISCVScalarProfiles` unit uses the unmodified
GCC fixtures from `OPEN64_SCALAR_PROFILE_TESTSUITE` (a directory containing
the original source basenames). It uses the same RV32 driver, frontend,
LLVM tools and GCC oracle settings as `RISCV32CoreV`, plus
`OPEN64_GCC_RISCV_COMPAT_INCLUDE` and `OPEN64_QEMU_RISCV32`.
The unit compares expected diagnostic source locations and categories,
checks exact cache-management and pack mnemonics, assembles ELF32 objects,
reopens mapped WHIRL with `ir_b2a -st -src`, and exercises defined RV32
packing and GNU apply calls on ILP32 and ILP32D under QEMU.
The separate RV64 crypto negative cases use their original ISA/ABI profiles.

# Open64 RISC-V regression fix log

Triage `-O0` frontend failures before `-O0` backend failures. Continue with
`-O1`, `-O2`, and `-O3` in that order.

Before selecting a failure for triage, check the symptom and affected
configuration below, then check the source and effective options against
[`fixed-cases.csv`](fixed-cases.csv). The index matches the GCC release,
source path, optimization level, architecture, and ABI used by the
compile screen. Check the current screen eligibility before replaying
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

## Scalar CPU and macro replay after PR #339 on `9417e37970`

| Symptom | Root cause | Resolution and verification |
| --- | --- | --- |
| Seven CPU names and 25 scalar macro fixtures needed verification after merge. | The generic wrapper cannot apply each original CPU, ISA, ABI and tuning profile. | Rebuilt the merged driver and backend. At each of `-O0`, `-O1`, `-O2` and `-O3`, OpenCTI passed 7/7 named and 25/25 macro checks. All 128 Open64 QEMU runs exited zero. |
| Four medlow fixtures per level failed GCC 14 assertions. | GCC 14 defaults to PIC with these flags. | Kept the 16 rejections separate. All 16 supplemental GCC 14 `-fno-pic` controls matched. Frozen GCC 13.3 matched 68/68 runnable original commands. |
| GCC 14.3.0's `mcpu-thead-c906.c` trapped at `-O0` while Open64 exited zero. | QEMU 7.2 lacked XTheadMemPair. With the extension disabled, QEMU 10.0.13 reproduced SIGILL at `th.sdd`. | OpenCTI passed the paired replay with `rv64,v=false,xtheadmempair=true`. The original GCC executable ran `th.sdd` and `th.ldd`. Both original binaries exited zero with empty stdout and stderr. This closes 28/28 named CPU and 112/112 executable scalar GCC 14.3.0 comparisons under the original options. |
| The 24 alignment objects differed from the earlier replay. | The earlier assembler used LP64D for the six RV64IM profiles. | Matched the frontend's LP64 ABI. Only the ELF float-ABI tag changed in the relocatable objects. Assembly excluding comments matched across all 128 checks. |

Both vector-dependent fixtures remain deferred.
C906 scalar replay: `artifacts/review/riscv/pr339/c906-scalar-o0/sha256-dd5ce48c1ca448dc472d16fb243cfd712f014a91b306807cd98eb0f3ba0572e2/`.
Receipt: `artifacts/review/riscv/pr339/merged-scalar-profiles/sha256-3ddef69713989c665e0828485a1c10b4e00ce01bc552c4326e46ede3602c6d58/`.

## Named scalar RISC-V CPUs after `83d95942ef`

| Symptom | Root cause | Resolution and verification |
| --- | --- | --- |
| Seven named CPU tests failed at all four levels. | The driver accepted only generic and never derived the CPU's scalar ISA. | Resolve CPU defaults before shared target validation, then reuse the existing frontend features and assembler attributes. All 28 OpenCTI checks passed at `-O0` through `-O3`. The other 100 scalar profile assemblies matched the previous run excluding comments. |
| The U74 override requires RV32IC and the E34 requires ILP32 with F instructions. | An explicit ISA supersedes the CPU default. ISA support for F is independent of the floating-point calling convention. | Preserve explicit `-march` in either order. Allow ILP32 on RV32IMAF in the driver and phase validator. Eight precedence and diagnostic controls passed. |
| GCC comparison was incomplete for three CPU profiles. | GCC 13.3.0 rejects P450 and Nanhu. Generic QEMU rejects GCC 14.3.0's C906 `th.sdd` at `-O0`. | All 28 Open64 executables returned zero. All 20 runnable frozen GCC checks and 27 runnable GCC 14.3.0 checks agreed. GCC 14.3.0 compiled 28/28. The C906 vendor runtime comparison remains open. The merged PR #339 replay above closes the C906 comparison. |

Scalar CPU selection only. Both vector fixtures remain deferred.
Receipt: `artifacts/review/riscv/pr338/named-cpu-profiles/sha256-1f2ff74dda219a30e2bbf7b087f5b2609ff21e9d5ac9a97d4172cf0a96512be7/`.

## Original scalar CPU and macro profiles on `83d95942ef`

| Symptom | Root cause | Resolution and verification |
| --- | --- | --- |
| The generic screen blocked 34 CPU and macro fixtures. | The fixed RV64 profile and pinned wrapper omitted or rejected the required flags. | With original target options, all 25 scalar macro fixtures passed at every level, including PIC and alignment. OpenCTI verified 100/128 scalar checks across `-O0` through `-O3`. Two vector-dependent fixtures remain deferred. |
| Seven named CPU fixtures still fail at every level. | Open64 rejects named `-mcpu` profiles before frontend checks. | All seven compiled with GCC 14.3.0. Keep all 28 Open64 failures open. GCC 14 alone hit an illegal th.sdd instruction on generic QEMU for the T-Head C906 at -O0. No CPU substitutions. |
| The two GCC references gave different macro results. | CPU and extension support varies by release. The GCC builds also default to PIC for four medlow fixtures. | GCC 13.3.0 compiled 17/32 per level and GCC 14.3.0 compiled 28/32. All 84 original-profile Open64 and GCC 14 QEMU pairs agreed. The other 16 Open64 executions matched separate GCC 14 `-fno-pic` controls. |
| Embedded ABI probes timed out or trapped after returning from main. | The exit stub placed the syscall number in a7 while QEMU read t0. | Relinked the same E objects with the corrected exit stub and passed all 12 OpenCTI reruns. |

Receipt: `artifacts/review/riscv/pr338/scalar-original-targets/sha256-f46537116fd804a927f9a5335a32b4d3a59792130cb274b8fc39780404c746c2/`.

## PR #338 merged scalar verification on `83d95942ef`

| Symptom | Root cause | Resolution and verification |
| --- | --- | --- |
| `pr107786-2.c` and `pr107786.c` returned early at `-O2` and `-O3` when c was zero. | Aggressive DCE treated a possible exit as proof of termination and removed control of the backedge. | Shared WOPT keeps the backedge control live when termination is unproven. Both WHIRL dumps retain the branch. All 8 two-state OpenCTI checks passed at `-O0` through `-O3`. Zero reached the QEMU time bound and one returned zero. All 16 additional controls matched, including deletion of the finite dead loop. |
| Both wrong returns passed the object check. | Compiling a valid object does not test whether the loop exits. | All 212 OpenCTI jobs completed with 935 scalar cases and 818 objects per level. No verdict changed versus `ffc9103696`. All 88 paired QEMU checks matched GCC, including 64 run checks and 24 supplemental checks. The `-O0` GCC reference for `save-restore-1.c` used `-fomit-frame-pointer` for execution. |

The 55 GCC-only compile passes per level retain the earlier classification
of 32 RV32 CORE-V cases, 13 target or language profile differences and 10
expected diagnostics. Vectors remain deferred.
Receipt: `artifacts/review/riscv/pr338/merged-scalar-loops/sha256-91312afc35b1ac9790de7d827d1e405fc8c1e91c48efc2513a45e0beead7e4df/`.

## Shared WOPT aggressive DCE and possible nontermination

Revision `ffc9103696` replays `pr107786-2.c`, `pr107786.c` with the same
WHIRL previously used to isolate the first `-O2` control-flow change.

| Symptom | Root cause | Resolution and verification |
| --- | --- | --- |
| Both compile-only loop probes returned zero at `-O2` and `-O3` with zero-initialized c. GCC kept looping. | The CFG had an exit path, but the test never took it. The fake-exit guard missed this cycle. Aggressive DCE removed BB5 to BB6 and replaced the loop with a return. | Mark the control of a potentially diverging backedge live in shared WOPT. The matched IVR trip count exemption keeps counted-loop deletion available. Both loops retain the test and backedge. All 16 LP64 QEMU observations matched GCC across four levels. Seeding c to one still returns zero in all eight LP64D controls. |
| Compile-only verdicts missed the wrong return. | Both assemblies produced legal RV64 objects. | All 212 OpenCTI jobs completed. Each level verified 935 cases and 818 objects with zero compile-verdict changes. All 88 paired QEMU checks passed, including 64 run tests and 24 supplemental comparisons. Eight additional loop checks each verified a bounded wait and a returning path. |

The bounded waits are corroborated by the emitted WHIRL and assembly. The 16
additional control checks include a counted dead loop, self-loop, nested loops,
two-entry cycle and volatile read. No deferred vector inputs were enrolled.
Receipt: `artifacts/review/riscv/pr336/wopt-loop-termination/sha256-8bacae45fa38bc8e9416592522f90b59cf4cf8a68e71324e58607e3c32628430/`.

## Interrupt handler exit recovery at `-O2`

Scalar OpenCTI replay of `89a85e18f9` against merged `c7c84b6ae6` with the
same frozen GCC 13.3.0 baseline, source packets, RV64GC/LP64D and `-O2` commands.
The affected fixtures are `interrupt-fcsr-1.c`, `xtheadint-push-pop.c`, `xtheadmempair-interrupt-fcsr.c`.

| Symptom | Root cause | Resolution and verification |
| --- | --- | --- |
| Three handlers passed at `-O0` and `-O1` but lost their trap returns at `-O2`. | Shared CG replaced the final linked call with a sibling jump, bypassing mandatory interrupt context restoration. | Veto tail calls for interrupt procedures before changing the CFG. Identical WHIRL replays now keep the call. An ordinary function retains its sibling jump at `-O2` and `-O3`. |
| The first fix compiled but placed trap returns before the restore sequence at optimized levels. | The RISC-V ISA table classified trap returns as indirect jumps but omitted the transfer property required by shared scheduling. | Add all three returns to the transfer group and relink the property table in `be.so`. All 20 focused compiles passed across `-O0` through `-O3`. All 28 inspected trap returns followed link register restoration and stack release, including the two-path control. |

All 53 jobs completed. Of 935 scalar cases, 810 passed both compilers,
55 passed only GCC, eight passed only Open64 and 62 failed both. Exactly
three cases recovered. No new failures appeared relative to the merged
`-O2` run or the paired `-O1` run. The inherited 55 consist of 32 RV32 CORE-V
profiles, 13 scalar option differences and ten required diagnostics.
Compile-only evidence covers generated code. Privileged execution remains
unverified. Vectors remain deferred.

Receipt: `artifacts/review/riscv/interrupt-tail/scalar-o2/sha256-c9eadb2bf95585dfbc6c60a008344326da335a27142da4d1387d28c02547bf10/`.

## Scalar OpenCTI replay after PR #335 at `-O0`

The merged [develop revision 8b46388e1e](https://github.com/open64-compiler/open64/commit/8b46388e1ebbfb288def1ac19db1384856bba076)
completed 53/53 jobs with 935 scalar cases. All 3,124 deferred entries stayed
out. The frozen GCC 13.3.0 compile-only comparison used RV64GC/LP64D. Open64
produced 818 distinct RV64 objects and rejected 117 cases. GCC passed 865.
All 935 input hashes and Open64 verdicts matched the merged PR #332 replay.

| Frozen GCC verdict | Open64 passed | Open64 failed |
| --- | ---: | ---: |
| Passed | 810 | 55 |
| Failed | 8 | 62 |

The **separate profile checks passed 92/98**, down from 98/98 on PR #332.
Six checks failed across four sources. All six Open64 compiles and original
assembly steps succeeded. The profile checks use GCC 14.3.0 and the upstream
directives. They preserve the original scores.

| Symptom | Root cause | Resolution and verification |
| --- | --- | --- |
| 32 GCC-only CORE-V cases | The frozen RV64 recipe omits the required RV32 extensions and ILP32. | 13 positive and 17 negative controls passed. Two more compiled, then failed the arithmetic model checks below. |
| 13 GCC-only scalar profiles | The generic recipe omits required ISA, ABI, dialect or PIC options. | All 13 passed with their declared settings. |
| 10 GCC-only negative tests | The compile-only screen counts required target attribute or immediate errors as failures. | All ten expected diagnostic checks passed. That accounts for 53/55 GCC-only cases, with two pending model checks. |
| Both rejected 62 | 49 target macro assertions, six intrinsic or header gaps, five assembly or CSR diagnostics and two invalid interrupt handlers. | Both interrupt rejections matched the expected errors. The two T-Head sources are among the 49 profile assertions. Preserve the other joint rejections for separate profile, header and diagnostic review. |
| Eight Open64-only passes | Frozen GCC lacked a required alignment macro in four cases, reserved s0 in one and rejected PAUSE in three. | Keep the frozen outcomes. The PAUSE controls passed. The save/restore execution and alignment scans below used their own options. |
| Four T-Head ELF failures on `xtheadint.c` and `xtheadfmv.c` | The driver separates the vendor feature from the base ISA. The new architecture directive names only `rv32gc` or `rv64gc`, overriding the assembler profile and dropping the requested vendor tag. | Resolved in the scalar replay below. Preserve the selected scalar extension when emitting the ISA. Removing just the directive in diagnostic copies recovered all four tags and checks. Verify both XLENs and the base-instruction check after the fix. |
| Two failed controls on `cv-mac-fail-compile-{mac,msu}.c` | The auxiliary model replaces CORE-V operations with multiply and add or subtract. Its copied `rv32i_xcvmac` directive overrides the model's `rv32im_xcvmac`, leaving MUL unavailable. | Resolved in the scalar replay below. Adjust only the model ISA. Removing just that directive from both model copies yielded QEMU exit zero. The compiler-produced objects stayed byte-identical. Native CORE-V execution remains unverified. |

The six diagnostic replays cover four sources already counted in the
matrix. The original 92/98 score stands. The fix and the subsequent
98/98 result appear below.
There is no new scalar compile rejection versus PR #332. The results cover
compile-only behavior and the named controls. Vector work remains deferred.

The retained bundle includes `campaign-O0/comparison.csv` (935 pairs),
`triage.csv` (125 cases), `qualification-comparison.csv` (98 controls),
`diagnostics.csv` (six isolated reproductions), source hashes, phase logs,
ELF dumps, assembly, WHIRL and checksums.

`artifacts/review/riscv/pr335/scalar-o0/sha256-66c49b6236368678aeb85cb68984b66e19f35a09c9783df93c9951f6da683b29/`

## Verified fixes

### Scalar T-Head attributes and CORE-V arithmetic after PR #335 at `-O0`

OpenCTI reran the same 98 scalar profiles on [2f0d7ad246](https://github.com/open64-compiler/open64/commit/2f0d7ad2466e96f854369954d9a7b1e878ae42b1).
**98/98 passed** across 23 group runs in eight parallel shards. The prior
92/98 result above and the frozen compile-only matrix remain historical.
The Open64 commands and source inputs matched the previous replay. GCC 14.3.0
provided the profile reference. Scalar scope only. Vectors remain deferred.

| Symptom | Root cause | Resolution and verification |
| --- | --- | --- |
| Four T-Head objects lacked the selected extension at both XLENs. | The driver retained the validated feature for preprocessing but forwarded only the base ISA to CG. An in-file arch directive takes precedence over the assembler's `-march`. | Pass the validated scalar suffix through the shared CG option table to the existing RISC-V file hook. Keep instruction selection on the base profile. All four unchanged assembly files produced the GCC-matched `xtheadint1p0` or `xtheadfmv1p0` ELF tag. GC-only probes use separate copies with identical instruction text. |
| A later base ISA must clear an earlier extension. | The extension and the base must change together when the driver selects a profile. | Clear extension state on base selection. Four additional RV32/RV64 checks verified both orders of base and vendor `-march`. Only the final setting appeared in the ISA string and object. |
| `cv-mac-fail-compile-mac.c` and `cv-mac-fail-compile-msu.c` could not assemble the arithmetic model. | The substitute uses MUL. Its copied `rv32i_xcvmac` directive overrode the model command's M extension. | Only the model copy with a multiply now uses `rv32im_xcvmac` in both the directive and assembler options. Both originals stayed byte-identical to the PR #335 assembly and objects. MAC and MSU each matched 6/6 reference words. The nine ALU models retained their original ISA. |

Shared CG still owns option processing, the once-per-file assembly preamble
and register allocation. As with SimpLight and MIPS file directives, only
the target hook spells the ISA. The driver reuses the existing scalar ISA
tables. The T-Head base probe cannot change the object under test.

QEMU returned zero for 13 Open64 binaries, 13 GCC binaries and six mixed
binaries in each direction (**38/38**). For the 11 scalar CORE-V arithmetic
fixtures, QEMU trapped on the original instructions with SIGILL. All eleven
substitution models exited zero and matched **432/432** expected 32-bit words.
Native CORE-V arithmetic remains unverified. Expected errors are checked as
diagnostics. The 98-case profile run does not rescore the 935-case campaign.

Evidence includes `98-checks.csv`, `thead.csv`, `corev.csv`, `qemu.csv`,
`compiler-and-cti.diff`, profile input files, original and model assembly,
annotated WHIRL, CG traces, object attributes, runtime logs and checksums.

`artifacts/review/riscv/shared-cg/scalar-isa-profiles-o0/sha256-3cabbcb32a70eba88a15df3571e3effdb2687a6a7a1e7c0cf7f2604a3cbf89fe/`

### RV64 integer save/restore helpers at `-O0`

The upstream `save-restore-1.c` run fixture is enrolled in
`Regression/Open64/RISCVScalarProfiles` with its original source hash and
`-msave-restore -fomit-frame-pointer` on RV64GC/LP64D. GCC 14.3.0 is the
reference. These focused results supplement the frozen compile-only campaign.

| Symptom | Root cause | Resolution and verification |
| --- | --- | --- |
| The driver warned about `-msave-restore`. The original runtime pass used an inline frame. | The driver lacked both option spellings. The generic temporary estimate selected a frame pointer in `s0` even for a fixed SP-relative frame. | The driver honors the final enable/disable choice and explicit frame-pointer omission. Shared CG delegates eligible saves through the target entry/exit hooks. Like GCC, `f` links through `t0` to `__riscv_save_1` and tails to `__riscv_restore_1`. The helper relocations are present. QEMU verified that the caller recovered its original `s0` across the nested call. |
| Larger clobber sets initially saved registers twice. | Shared entry/exit expansion recognized helper ownership, but the local allocator also generated inline spills. | Both paths now query the same ownership decision. Prefixes 0, 1, 2 and 12 matched GCC. The two-register and full-prefix controls verified that helper-owned saves and reloads disappeared from `f`. Sparse saves and the ninth stack argument retained inline protection in the affected caller. GCC chose a helper for the stack-argument caller. Both preserved the result. |
| Initial unwind rows lost the outer save area when the local frame was released. | Shared CG counted only its own SP adjustment. | Keep the helper area in the shared CFA until the restore tail. In `f` the CFA offset goes from 16 to 32 and back to 16, with `ra` at CFA−8 and `s0` at CFA−16. The tests checked assembly, relocations and execution. Throwing across a helper was outside this run. |

Shared `calls.cxx` owns the save list, local allocation and all ordinary spills.
The SimpLight and MIPS counterparts are `EETARG_Fixup_Entry_Code`,
`EETARG_Save_Extra_Callee_Tns` and `EETARG_Restore_Extra_Callee_Tns` in
their respective `entry_exit_targ.cxx` files. Both retain the default inline
strategy. RISC-V supplies the ABI register order, helper count, link through
`t0`, restore tail and unwind offsets. Frames with incoming FP-relative slots,
dynamic allocation, exception scopes, interrupts, or global register allocation
retain inline saves. The two helper symbols are provided by the target runtime.

OpenCTI passed **21/21** on the final build. One checked-in fixture enrollment,
a 16-case matrix including the fixture again and 15 controls, and four alignment
regressions ran through the script driver. QEMU exited zero on **21/21 Open64**
and **21/21 GCC** programs using the same static reference runtime. Four of the
runs per compiler were supplemental alignment probes. Vectors stayed deferred.

Evidence includes `summary.csv`, `enrolled/results.txt`, `implementation.diff`,
`enrolled/save-restore-1/save-restore-1.T`, the matching CG trace, GCC and
Open64 objects, disassembly and individual QEMU command receipts at
`artifacts/review/riscv/shared-cg/save-restore-o0/sha256-c23659443e7bacda186766ca4bae993add7c5414e3ffbaf4f0d90122c5faf215/`.

### RISC-V scalar assembly attributes at `-O0`

On RV64GC/LP64D, all five original profiles and three strict-alignment
controls passed OpenCTI. QEMU exited zero for 8/8 Open64 and 8/8 GCC 14.3.0
executables. Only `save-restore-1.c` requires execution. Its original
`-msave-restore` warning was resolved in the helper replay above. The original frozen comparison is unchanged.

| Symptom | Root cause | Resolution and verification |
| --- | --- | --- |
| `attribute-1.c` missed `.attribute arch` | Shared CG began the assembly file without asking the target for file attributes. The assembler could infer the ISA from its own options and conceal the omission. | The shared file preamble now invokes an optional target hook. RISC-V uses `Isa_Name(Target_ISA)` once per file. Open64 emits `"rv64gc"` and the assembler expands it to the same ELF ISA string as GCC. |
| `attribute-5.c` missed `.attribute unaligned_access, 1` and both relaxed alignment fixtures warned | The driver passed `-CG:strict_align=off` but the CG option table lacked the descriptor. Default and relaxed modes share the same frontend macro. | The shared parser accepts the target descriptor. The emitter writes 0 by default or under strict alignment and 1 for relaxed alignment. GCC and Open64 agree on both assembly and ELF tags. The alignment warnings are gone. |
| Strict mode and conflicting flags require independent coverage | The original four sources require the slow macro, which excludes a final strict setting. | Separate controls checked strict alone, strict then relaxed, and relaxed then strict. Both compilers emitted 0, 1 and 0 respectively. The OpenCTI scalar alignment check now counts both directives and rejects the option warning. |

MIPS and SimpLight use `ASM_DIR_NOREORDER` and `ASM_DIR_NOAT` at the same
shared file boundary. Their existing options and assembly stay unchanged.
The RISC-V hook describes the access policy and leaves instruction selection
to the existing expansion paths.

Evidence including `summary.csv`, `attribute-5/attribute-5.cg.t`,
`attribute-5/attribute-5.T`, ELF dumps and QEMU commands is retained at
`artifacts/review/riscv/shared-cg/scalar-attributes-o0/sha256-6853ca1821809a8ae18a088366272c6591115d7c7a07a5fa4136081f09f1f7d9/`.

### Historical qualification before the scalar attribute fix at `-O0`

The five source hashes match the frozen comparison. The separate OpenCTI
run used RV64GC/LP64D with each source's original options. GCC 14.3.0 passed
5/5. Open64 met 3/5 source checks, two with warnings. The frozen scores stand.
GCC 13.3.0 still rejected all four alignment inputs under their own options
because it did not define `__riscv_misaligned_slow`. Its save/restore source
compiled with the requested options.

| Symptom | Root cause | Resolution and verification |
| --- | --- | --- |
| `predef-align-4.c` and `predef-align-6.c` pass | Both check the slow misalignment macro and exclude fast and avoid. | Both compilers passed with `-mtune=rocket`, including the second case with `-mno-strict-align`. Open64 CG warned that it did not recognize `strict_align=off` on the second case. The macro check covers the frontend. |
| `attribute-1.c` fails its assembly scan | With `-mriscv-attribute`, the shared CG assembly output omits `.attribute arch`. | GCC emits the directive. Open64 passes the macro checks but failed the scan before the fix above. Inspect the compiler assembly before the assembler can infer an ISA from `-march`. |
| `attribute-5.c` fails its assembly scan | With `-mriscv-attribute -mno-strict-align`, CG warns about `strict_align=off` and emits no `.attribute unaligned_access, 1`. | GCC emits the directive and the object carries the tag. Open64 lacks both. The subsequent file attribute fix above closes this gap. |
| `save-restore-1.c` preserves `s0` under QEMU | With `-msave-restore -fomit-frame-pointer`, GCC calls save/restore helpers. Open64 warns that `-msave-restore` is unknown and uses an inline frame with `x8` as frame pointer. | Both executables exited zero after the callee clobbered `s0` and the caller checked `0x12345678`. The run verifies register preservation. See the later helper qualification above. |

QEMU 7.2.22 exited zero for all five Open64 and five GCC executables.
Only `save-restore-1.c` requests execution. The four supplemental runs include
separate callers for the two `foo` functions. The assembly scans remain binding.
The receipt retains the commands, warnings, WHIRL, CG traces, assembly,
ELF objects and exit codes alongside `summary.csv` and `SHA256SUMS`.

`artifacts/review/riscv/shared-cg/rocket-save-o0/sha256-3121c96e086dc47279d41751019b4ec4f44e7e7d38f437b2e467453bea026413/`

### Scalar Zihintpause at `-O0`

The three original GCC sources cover four compile profiles. OpenCTI passed
98/98 including 94 scalar controls. GCC 14.3.0 supplied the reference assembly
and objects. These are separate, source-qualified checks. Frozen campaign
verdicts retain their original options.

| Symptom | Root cause | Resolution and verification |
| --- | --- | --- |
| `zihintpause-1.c` and `zihintpause-2.c` stopped at `-march`. | The scalar driver did not admit Zihintpause on RV64I/LP64 or RV32I/ILP32. | Use the existing feature-group parser and Clang feature forwarding. Tell CG when it can print `pause`. Both profiles match GCC's single mnemonic and encoding. Both versioned 2p0 spellings pass and both misspelled suffix controls are rejected. |
| `zihintpause-noarch.c` compiled with an external call to `riscv_pause` on both widths. | The mapper treated the discarded void builtin as a normal function. Object creation allowed an unresolved reference. | Use the shared side-effecting WHIRL intrinsic call path. RISC-V selects a fixed hint, using `.insn 4, 0x0100000f` on base I. Both widths assemble with the base ISA. All four cases have one hint, no external calls, no call relocations and no undefined symbols. |

Shared CG dispatches the same zero-operand `RISCV_PAUSE` on every profile
through `Exp_Intrinsic_Call`, the hook also used by SimpLight and MIPS.
Target instruction properties preserve the hint without adding memory ordering.
The Fortran runtime PAUSE operation keeps its existing meaning. GCC and
Open64 each emitted the word `0x0100000f` (bytes `0f 00 00 01`) once at
offset `0x10` in all four objects. Separate double-hint probes retained two
instructions in each profile. All eight GCC and Open64 QEMU runs returned
zero. These runs test execution and return. Hardware spin-loop timing is
outside the check. Vector work remains deferred.

The per-case summary, before/after WHIRL, CG traces, objects, command logs and
checksums are retained under `artifacts/review/riscv/shared-cg/pause-o0/sha256-69a8d0f0baafe5fd46cb0970edd314f13ed37eacc7da4416a04ac59b8d868c13/summary.csv`.

### RISC-V scalar interrupt diagnostics and returns at `-O0`

OpenCTI passed 94/94 on RV64GC/LP64D and the existing scalar control profiles.
The six interrupt cases use GCC 14.3.0 as reference. A raw compile-only pass
on either invalid fixture previously hid a missed diagnostic. Both are now
expected rejections. The frozen baseline and the previous campaign remain historical.

| Symptom | Root cause | Resolution and verification |
| --- | --- | --- |
| `interrupt-5.c` compiled functions with a result, parameters, or both `interrupt` and `naked`. | Clang dropped invalid attributes after issuing warnings. WHIRL admission missed the invalid signatures and incompatible combination. | Check Clang's typed diagnostics and function attributes before lowering. Both compilers emit three errors and one warning for the unsupported mode. Open64 publishes neither WHIRL nor assembly. |
| `interrupt-conflict-mode.c` accepted a machine definition after a user prototype. | Clang 23 discarded the user attribute, losing the previous mode. | Recover GCC user mode and compare modes along the function's redeclaration chain. Both compilers emit the required error. Both negative cases also reject with warnings disabled. |
| Valid handlers returned through the normal link register. The frame setup uses a scratch register that can be live at interruption. | Handler privilege did not reach shared CG. Ordinary calls permit the caller to lose temporary registers. | Carry the mode in two existing PU flag bits. Reuse shared frame handling and the target entry and exit hooks to preserve integer caller state. Compare assembled words with GCC for `interrupt-1.c` and `interrupt-{m,s,u}mode.c`. Default and machine use `30200073`, supervisor uses `10200073`, and legacy user uses `00200073`. |

LLVM no longer accepts the legacy URET mnemonic. Open64 emits its instruction
encoding through `.insn` and the reference uses GNU as. Object inspection
qualifies code generation for these handlers. Privileged execution, nested
interrupts and floating-point context preservation need separate validation.
The 88 existing controls passed. The fixtures use the shared exit path and the
RISC-V target tables. Vector coverage stays deferred.

### Scalar T-Head profiles at `-O0`

All 27 original driver fixtures now compile and assemble with their requested profiles. The two RV64 cases below also have RV32 controls. The earlier tables record the original results.

| Symptom | Root cause | Fix and verification |
| --- | --- | --- |
| `xtheadint.c` and `xtheadfmv.c` stopped at `-march` before the frontend. | The driver only forwarded LLVM feature names for these optional GC extensions. The bundled LLVM lacks both names. GCC 14.3.0 defines each selected extension at version 1.0. | Add exact extension groups and pass the selected predefine with value 1000000. Both widths use existing GC WHIRL lowering, shared CG and the standard integer ABI. All four fixtures pass. Twelve checks cover selection, reset to GC and unknown suffixes. |
| LLVM rejected both full ISA spellings at assembly. | Its ISA parser cannot express these two vendor attributes. The fixtures use only ordinary scalar instructions. | Verify both assembly files with the GCC reference assembler under the original profile and inspect the versioned ELF attributes. Independently assemble Open64 output with LLVM under plain GC for QEMU. All 16 runs pass, including eight mixed-compiler calls. |

OpenCTI passed 88/88 including 84 controls. QEMU exercised the integer identity function with negative, zero and maximum signed inputs. Vendor instructions and interrupt entry sequences require separate qualification. Commands, object files, WHIRL, CG traces and run logs are indexed in `artifacts/review/riscv/shared-cg/scalar-thead-gc-o0/sha256-308eec2682b8e6b1dec29be632dcdee2b5cd3e6ee05c64c1ad195a9dc463a2b5/summary.csv`.

### Scalar E and F calling conventions at `-O0`

GCC 14.3.0 and Open64 compiled and assembled all six original sources under their requested options. The scalar driver batch now produces 25 of 27 objects. The subsequent T-Head batch above closes the last two gaps. The earlier batch below records the original failures.

| Symptom | Root cause | Fix and verification |
| --- | --- | --- |
| `predef-7.c`, `predef-9.c` and `predef-13.c` passed preprocessing but stopped before WHIRL. | The ordinary integer ABI assigns eight argument registers. E has only x0–x15 and moves arguments seven and eight to the stack. The driver blocked code generation because those register roles and stack slots were missing. | Select ILP32E or LP64E in the existing target tables, limit allocation to legal registers and describe six argument registers to shared CG. Both compiler pairings passed the eight-argument call under QEMU for each profile. The objects carry the RVE flag. |
| `predef-2.c`, `predef-5.c` and `predef-8.c` passed preprocessing but could not select a single-float ABI. | The target classified floating arguments using soft-float or double-float rules. F has 32-bit floating registers and a separate argument bank for named floats. | Carry ILP32F or LP64F through the existing driver and WHIRL target configuration. Use the shared parameter and return classifiers with F4 registers. Both compiler pairings passed mixed integer and float calls returning 3.75 for each profile. The objects carry the single-float flag. |
| The standalone WHIRL reader rejected the new ABI flags. | The installed reader still recognized only the earlier ABI encodings. | Rebuild the reader with the same target configuration as the producer. All six binary WHIRL files reopen with symbol and source dumps. |

OpenCTI passed 84/84 including 78 controls. The parallel QEMU run passed 24/24 including 12 original program runs and 12 mixed-compiler calls. The driver passed six default selections and rejected ten invalid combinations. The E checks inspect generated registers separately because QEMU user mode can execute the full integer register set. These checks cover scalar calls. Variadic and aggregate interoperability need separate qualification.

Evidence with the original failures, effective flags, WHIRL, CG traces and execution receipts is in `artifacts/review/riscv/shared-cg/scalar-ef-abi-o0/sha256-f2d6ff554a6f5493d27ca318abcfccb47c26d7c02ec5c94705ea5c5331a8508b/summary.csv`.

### Earlier scalar driver batch

Scalar driver batch at `-O0` on top of `2fa0943664`. The 27-case comparison in `artifacts/review/riscv/shared-cg/scalar-driver-27-o0/sha256-5ac3f5737e5b8e7ab9eefacc59ccd6992b77c054d8a955f8e548dc632c2c02e9/summary.csv` uses each source’s target options. GCC accepted all 27. Open64 emitted 19 assembled objects. The 84 passing OpenCTI checks include 59 controls, 19 positive compiles and six preprocessing checks with ABI guards. Separate OpenCTI compile attempts reproduce the eight remaining failures. The 15 executable sources passed with both compilers under QEMU. The frozen baseline is unchanged.

| Symptom | Root cause | Fix and verification |
| --- | --- | --- |
| The driver rejected integer ISA spellings and base extensions. RV64IA and RV64I profiles inherited M operations from IM. | The generated subset tree put XLEN=64 and multiplication on the same edge. The driver inferred M for every RV64 profile and inferred A from M. | Separate RV64I, IA, IM and IMA in the target tables, share I operations and reuse A instructions through additional membership. Carry LP64 through the existing target tuple. Five original LP64 fixtures pass object checks and paired QEMU. A negative control rejects an unavailable multiply. |
| The RV32 I 2.0, explicit IMAFDC, Svnapot, Svinval, reservation-set and memory-property profiles failed before the frontend. | Exact spellings and multi-extension groups were missing. ISA-version and position-independent predefines applied to RV64 only. | Canonicalize compatible base spellings and forward the validated Clang feature list. Share version and code-model processing across both widths. Six original fixtures pass through ELF and paired QEMU. The LLVM assembler uses unversioned RV32I for I 2.0. GCC assembles its own explicit 2.0 attributes. |
| Four alignment tests stopped at processor tuning options. | The generic-only tune validator discarded the difference between a CPU default and an explicit strictness override. | Use the existing scalar alignment policy. The C906 default is fast and explicit strict alignment takes precedence in either order. All four pass object checks and paired QEMU. |
| Four scalar bit-manipulation and crypto sources stopped at the grouped ISA. RV32 then stopped at a word byte swap. | The driver forwarded at most one optional Clang feature. Shared expansion reached the target intrinsic hook without a 32-bit register expansion for BSWAP32. | Forward scalar feature groups through the same feature path. Reuse target shifts, masks and ORs in the existing intrinsic hook. All four pass compile and object checks. Their objects contain external intrinsic references. An isolated RV32 byte swap passes QEMU with three inputs, including the high bit. |
| Six original compile fixtures request ILP32E, LP64E, ILP32F or LP64F. | The reduced register set and the single-float calling convention require backend support beyond Clang target queries. | Clang handles the six preprocessing profiles with the requested ABIs. OpenCTI checks the original assertions and rejects code generation before WHIRL. All six originally failed compilation. The E and F batch above closes them. |
| The scalar XTheadInt and XTheadFmv profiles are still rejected. | GCC accepts the ISA spellings. The bundled Clang target and LLVM assembler lack these extension names. | Kept both failures open. The LLVM assembler rejected both spellings on both widths. Preserve the native feature checks and require target support before admitting them. |
| Eleven scalar GCC fixtures stopped at the driver with unsupported `-march` under their requested RV64GC profiles. | The driver accepted only its named phase profiles. The bundled Clang already recognized ten scalar T-Head features and Zawrs. | Forward one validated feature to Clang and retain the GC phase ISA and selected ABI. All 11 sources compiled on RV64GC/LP64D and RV32GC/ILP32D at `-O0`. OpenCTI passed 22 new and 59 existing checks. QEMU passed all 22 Open64 identity calls and 20 GCC controls. Both GCC XTheadMemPair controls trapped on paired memory instructions. See `RISCVScalarProfiles` in the index for receipt paths. |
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
| Modern integer compare-exchange reached mapped WHIRL without writing the observed value back through `expected` on failure. | Clang-to-WHIRL emitted a Boolean legacy CAS with only the loaded expected value. The value returned by the atomic read was unavailable for writeback. | Stage the value-returning CAS with separate success and failure orders. Save the expected address and write the observed value at object width only on failure, including for discarded results. Four OpenCTI checks pass through `ir_b2a -st -src`. The native RV64 lowering is recorded below. [Compare-exchange checks](../RISCV64AtomicCompareExchange/Src/check.sh) |
| `pr109092.c` at `-O0` failed at ISA selection. A replay with RV64GC then stopped on the void result. | The driver had no distinct RV64IMAFDC profile, and RV64 CG admitted only supported scalar or aggregate results. | Carry RV64IMAFDC through the driver and assembly, use the LP64D integer argument binding for `int`, and expand a terminal WHIRL `RETURN` through the existing OP return and allocator. The original passes the compile screen. Clang and Open64 produce matching ELF ISA and ABI metadata and return to the same caller under QEMU. [OpenCTI checks](../RISCV64IMAFDC/Src/check.sh) |
| `pr102957-2.c` at `-O0` failed at ISA selection. A replay with RV64GC then reported a missing lowered scalar return value. | The driver had no RV64GZK profile. The frontend emitted a bare `RETURN` for the empty C `int` function, and CG expected a store to the ABI result register. | Preserve RV64GZK/LP64 and use shared return expansion for the terminal C leaf. The original passes the compile screen. Clang and Open64 produce matching ELF attributes and return under QEMU with the result discarded. The focused unit checks clean diagnostics for an effectful fallthrough and for requested C encoding on RV64GZK. [OpenCTI checks](../RISCV64GZK/Src/check.sh) |
| `divmod-1.c` failed at RV64GC/LP64D `-O0`. The saved campaign rejected the void result, and the current replay failed at the two output pointer formals. | Void-return admission had been added, while the scalar ABI binder still limited pointer positions. Shared CG also lacked signed word division, remainder, and ordered stores for a void leaf. | Bind the output addresses through the existing LP64D classifier and lower `I4DIV`, `I4REM`, and `I4ISTORE` through shared expansion and allocation. The original emits `divw`, `sw`, `remw`, `sw` in order. Open64 and Clang pass the same QEMU checks for signed values, exact store width, and aliased outputs. [OpenCTI checks](../RISCV64Divmod/Src/check.sh) |
| `read-thread-pointer.c` failed at `-O0` with `RV64 CG requires a supported scalar result`. The earlier WHIRL also contained an external `thread_pointer` call. | The mapper lacked a RISC-V builtin lowering. CG's result gate excluded pointer types even though the ABI returns them in the integer register bank. | Map the builtin to a typed read of the dedicated `tp` PREG and reuse shared integer result expansion for pointer leaves. OpenCTI passes the original and independent pointer-return variants. QEMU checks two live `tp` values, the integer representation, and pointers passed in separate ABI registers against Clang. [OpenCTI checks](../RISCV64ThreadPointer/Src/check.sh) |
| `pr89835.c` failed at RV64GC/LP64D `-O0` with `RV64 CG does not support this atomic intrinsic`. | The mapper already emitted by-value `ATOM_STORE_N_4` with relaxed ordering. The RV64 admission gate and CG had no corresponding lowering, including access to an address-taken formal's home. | Admit the existing word and XLEN intrinsic IDs. Expand validated relaxed stores to a single `sw` or `sd`, keep source order, and use shared frame layout for the addressed formals. OpenCTI checks the original and independent store sequences against Clang under QEMU and verifies the rejection boundaries. [OpenCTI checks](../RISCV64RelaxedAtomicStore/Src/check.sh) |
| Aligned ordered atomic accesses and fences failed RV64GC/LP64D assembly at `-O0`. C11 scalar stores mapped to the GNU address form, and `ATOM_LOAD_N` was marked pure. | The mapper used one store ID family for two distinct operand conventions. RV64 CG had no A6S lowering for ordered accesses or fences. | Preserve the existing by-value and address protocols in WHIRL. Mark atomic loads as effectful and lower admitted loads, stores and fences with LLVM's A6S mapping. OpenCTI compares operation sequences with Clang and runs the same reference caller under QEMU. [Ordered-access checks](../RISCV64OrderedAtomics/Src/check.sh) |
| Modern word or XLEN read-modify-write in a scalar leaf failed RV64GC/LP64D assembly at `-O0`. | The gate and CG only recognized limited legacy full-barrier forms. They lacked ordered native AMO selection and the old-value, new-value and discarded-result contracts for the modern forms. | Decode the existing WHIRL forms, select the LLVM A6S AMO, preserve width and result semantics, and verify the AMO encodings and shared-memory counter against Clang under QEMU. [Native RMW checks](../RISCV64AtomicRMW/Src/check.sh) |
| Byte and halfword atomic access leaves failed RV64GC/LP64D at `-O0` with a scalar result, formal, or intrinsic admission diagnostic. | The access lowering selected memory width from word-sized WHIRL results, and the scalar binder lacked the narrow integer ABI promotion contract. | Use the pointee type for access width and extension and the promoted word type for LP64 argument and return registers. Verify byte and halfword fence sequences, adjacent guards and full register values against Clang. [Subword checks](../RISCV64SubwordAtomics/Src/check.sh) |
| Plain C11 `_Atomic` reads and assignments emitted ordinary WHIRL accesses, and increment could crash in `ConvertPrePostIncDec`. | Clang's lvalue retained its atomic type, but the mapper followed its ordinary scalar load/store and arithmetic paths after translating the type to its storage representation. | Recognize atomic lvalues before ordinary conversion and emit the existing sequentially consistent intrinsic forms. Save a used assignment value exactly once, preserve old/new increment results, and diagnose complex implicit updates through Clang. [Implicit atomic checks](../RISCV64ImplicitAtomics/Src/check.sh) |
| Word and XLEN NAND updates stopped at RV64 CG intrinsic admission. | Base RV64 has no native NAND AMO, and CG lacked a constrained LR/SC expansion that kept the live address, old value and status distinct. | Pass one early-clobber pseudo through allocation and emit the five-instruction NAND reservation loop afterward. OpenCTI checks the exact loop encoding, LLVM order bits, old and new values, discarded results and shared-memory contention. [NAND checks](../RISCV64AtomicRMW/Src/verify-reservations.py) |
| GNU `__atomic_exchange` by address stopped at RV64 intrinsic admission. | Open64 emitted the existing four-operand WHIRL form, but RV64 only lowered exchange with a direct value and result register. | Capture the desired bits from their address, reuse the native or masked exchange, and write the old bits to the result address. All four widths match LLVM under QEMU, including when the desired and output addresses coincide. [By-address exchange checks](../RISCV64AddressExchange/Src/check.sh) |
| Typed byte and halfword RMWs stopped at RV64 CG intrinsic admission. | The RMW decoder admitted only word and doubleword IDs, and the backend lacked a masked containing-word update and promoted lane return. | Reuse the typed IDs and lower LLVM-style masked word AMOs or constrained LR/SC, as appropriate. Preserve adjacent lanes and extend the result at the ABI boundary. Nine native procedures match Clang and pass QEMU. The ten upstream subword add sources still require qualification for the diagnosed pointer-to-integer conversion. [Masked RMW checks](../RISCV64MaskedAtomicRMW/Src/check.sh) |
| Clang's `<stdatomic.h>` flag operations and constant native-width lock-free queries stopped in RV64 CG. | The atomic binder required the pointer's base type to name the scalar directly, and the backend had no evaluator for the C11 size-only query. | Bind aligned effective addresses with a fixed byte displacement and reuse the masked exchange and ordered byte store. Return the LLVM target result for 1-, 2-, 4- and 8-byte size-only queries on tested RV64GC. OpenCTI validates flags, nonzero field offsets, neighbor preservation and the dynamic-query diagnostic. [Standard atomic API checks](../RISCV64StdAtomics/Src/check.sh) |
| RV64 accepted an atomic unsigned i128 load and emitted a 64-bit load. | clang2whirl converted i128 to its existing I8/U8 representation before atomic lowering selected the access width. | Check source storage width before type conversion and reject widths above 64 bits through the mapper diagnostic handler. OpenCTI verifies the diagnostic and absence of WHIRL or assembly for C11, GNU by-value and by-address, and legacy wide forms. [Wide atomic diagnostics](../RISCV64WideAtomicDiagnostic/Src/check.sh) |
| Byte and halfword compare-exchange stopped at RV64 intrinsic admission. | The existing typed WHIRL was readable, but CAS only reserved word and doubleword values and lacked a masked comparison and replacement. | Share the containing-word setup and lane extraction with subword RMW. Expand a masked CAS pseudo after allocation. Compare only the selected lane and preserve neighboring bytes on failure and success. OpenCTI verifies four LLVM-compatible machine sequences and QEMU failure writeback. [Masked CAS checks](../RISCV64NativeCompareExchange/Src/check.sh) |
| `pr114130.c` reached RV64 CAS code generation but stopped on a scalar-local assignment at `-O0`. | The CFG emitter had formal and PREG homes and only accepted PREG assignments. It also lacked lazy code generation for a scalar conditional expression. | Use the shared fixed-frame allocator for automatic scalar symbols, emit width-specific loads and stores, and select one conditional arm with ordinary control flow. The original compile screen and the Clang/QEMU local-writeback check pass. [Local CAS checks](../RISCV64NativeCompareExchange/Src/check.sh) |
| Word and doubleword compare-exchange failed RV64 code generation, including taking the address of a by-value argument. | RV64 admission lacked the ordered CAS contract, CG lacked an indivisible reservation operation, and the scalar CFG emitter could not reference a formal home by address. | Consume the existing CAS WHIRL, allocate a two-result pseudo, and expand LLVM A6S LR/SC after allocation. Emit failure writeback through the existing CFG and use fixed-frame homes for address-taken formals. OpenCTI verifies five native sequences and QEMU behavior. All 14 baseline `amo-table` compare-exchange inputs pass the compile screen. The next entry records the scalar-local case. [Native compare-exchange checks](../RISCV64NativeCompareExchange/Src/check.sh) |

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

## RV64 generated target information for shared CG

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| The target-table probe failed on integer-only and F/D profiles. Shared CG could see a full FP register bank on an integer-only ISA. | Register descriptions exposed FPRs in every ISA. The probe inferred FP allocatability from LP64D and inferred instruction legality from enum ordering. | Select the FPR bank by ISA subset and keep the ABI register roles independent. Check named opcode membership and both RV64GC ABIs. The OpenCTI consistency and reproducibility checks pass. [Probe](../Open64/RISCV64/Src/target-tables-probe.c) |
| Generated RV64 metadata could not distinguish calls and returns from ordinary jumps. Compiling additional shared CG passes exposed missing instruction property queries. | The call group was empty and both kinds of control transfer used the same TOPs. The tables described the classifiers used by the private emitter rather than all classifiers exercised by shared CG. | Generate separate call and return forms, with operand, encoding, print, and resource descriptions. Expose the shared floating arithmetic, fill, and issue-group queries. OpenCTI verifies the table contracts. Whole-procedure expansion and common emitter validation are separate gates. [Table checks](../Open64/RISCV64/Src/target-tables-check.sh) |

## RV64 shared CG assembly and execution

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| The standard `cg.so` build could not compile the ELF, DWARF, and assembly emitter or load all of its callbacks. | The earlier RV64 module supplied its own emitter and omitted the hooks linked and called by normal CG. The shared ELF code also assumed legacy machine-specific records. | Build the standard CG module and supply RV64 section, ABI, and assembly hooks. Share ELF section bookkeeping with SL and MIPS. Reject integrated object, debug, and unwind output at the emitter entry. Eager symbol binding succeeds with the normal backend. |
| Shared CG could not expand and allocate the formal and stack-local `add64` fixtures. | The separate RV64 phase owned opcode dispatch, stack adjustment, and assembly. The native target directory lacked the hooks used by shared WN-to-OP expansion, allocation, and frame finalization. | Move RV64 expansion, addressing, and entry/exit to the standard CG hooks and use the shared instruction printer. The native trace records allocation of both operands of `U8ADD`. |
| The linked RV64IM objects stopped at the architecture-attribute check before QEMU. | The harness accepted only the older ISA spelling. The installed assembler reports `Zmmul` along with its parent `M` extension. | Accept the implied `Zmmul` suffix on RV64IM. Both C++ storage fixtures and the mapped-WHIRL allocation fixture pass carry and wraparound under QEMU at `-O0 -march=rv64im -mabi=lp64`. |
| The RV64 tree retained a second CG module, a leaf-only allocator, and reservation pseudos specific to that module. | The earlier generator bypassed shared procedure generation and expanded reservations with its private emitter. | Remove the parallel module, its LRA exception, and its private pseudos. Keep architectural AMO, LR and SC records and test fixtures for requalification through shared CG. |

## RV64 binary16 through shared CG

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| At RV64GC `-O0`, `float16-basic.c` rejected the variadic definition `vafn(TYPE arg1, ...)`. | The mapper excluded variadic binary16 signatures and had no LP64 pointer-list `va_arg` path. The RV64 classifier tracked register banks but did not distinguish named arguments from the variadic tail. Shared layout based register saves on the last named formal, which can belong to the independent floating-point bank. | Use the named binary16 ABI carrier only for fixed arguments and transport variadic binary16 as integer payload bits. Shared frame layout places unused integer saves next to stack arguments. `VA_START` uses the resulting frame address, and `va_arg` reads a halfword while advancing by eight bytes. The focused OpenCTI cases pass GCC-to-Open64, Open64-to-GCC, and Open64-to-Open64 execution on LP64 and LP64D at `-O0`. [Focused OpenCTI checks](../RISCV64Float16/Src/variadic-check.sh) |
| `float16-basic.c` rejected `return arg + 1;` in `krfn` at `-O0` on LP64 and LP64D. A prototype-style function with the same return also failed. | The binary16 return gate accepted arithmetic on two formals only. Clang represents the second operand of `arg + 1` as an implicit conversion of the integer literal to binary16. | Admit exact literal operands and reuse the F4 expression builder for returns and stores. Narrow at the binary16 return boundary with the existing LLVM compiler-rt helper. OpenCTI verifies mixed addition, multiplication, and division against GCC 14.3 on both ABIs, including ties-to-even and a subnormal result. [K&R arithmetic fixture](../RISCV64Float16/Src/kr-arithmetic.c) |
| A direct binary16 call with a known old-style definition could fail when the caller returned its result or assigned it to a volatile halfword. | The frontend only admitted unchanged-parameter forwarding for fixed calls. An admitted assignment also needs to extract the halfword from the call's ABI return carrier. | Match Clang's post-promotion actual types to the known fixed signature, then use ordinary shared call lowering and the existing payload extraction for storage. OpenCTI covers calls and returns in both directions with GCC 14.3, exact LP64D boxing, volatile halfword storage, type-mismatch rejection, and unknown-signature rejection. [K&R OpenCTI checks](../RISCV64Float16/Src/variadic-check.sh) |
| `float16-basic.c` rejected `volatile TYPE r;` in `int main(void)` at `floatn-basic.h:67` on LP64 and LP64D. | The frontend tied automatic binary16 storage admission to a `void` function result. A local has the same two-byte type and volatile semantics in a C function returning an integer. | Apply the existing binary16 storage checks to fixed-prototype C functions independently of their result type. The focused integer-returning case verifies initialization, assignment, volatile halfword loads and stores, the integer result, and adjacent bytes on both ABIs. The same execution peer passes with GCC 14.3. [Indexed storage fixture](../RISCV64Float16/Src/indexed-storage.c) |
| The shared RV64 emitter placed a constant two-byte object in writable data. | Clang-to-WHIRL emitted the constant initializer without setting the existing read-only symbol flag. | Mark statically initialized, nonvolatile scalar const objects when the frontend writes their initializer records. The existing layout and emitter place them in read-only storage. LP64 and LP64D pass the OpenCTI assembly and QEMU checks, and the same storage peer passes with GCC 14.3. |
| The LP64D by-value fixture stopped on NaN-boxed binary16 literals. | Shared lowering supplied an F8 TCON to the RV64 constant-expansion hook, which only materialized integer constants. | Materialize scalar FP payloads through generated integer-to-FPR bit copies in the existing target hook. The assembly peer verifies boxed finite values, NaN payloads, negative zero, subnormals, argument registers, stack alignment, and restoration at `-O0`. |
| The indexed binary16 case passed WHIRL inspection without exercising native arithmetic. | The required integer-to-FPR and FPR-to-integer type assertions had no RV64 TOP mapping. | Select the generated register moves through the existing `TAS_To_TOP` callback. The LP64D QEMU case runs indexed addition and copying with LLVM compiler-rt and checks exact element bits and adjacent elements. |
| LP64 by-value half calls were rejected in the frontend. After admission, mixing a half and a double caused an operand register-class failure in assembly. | The prior frontend used the LP64D FPR carrier for every by-value half. The target load/store hooks chose a floating-memory opcode from the object type even when the shared LP64 ABI assigned its value to a GPR. | Map fixed, register-only LP64 half arguments and results with a U4 payload carrier and let shared ABI classification place them. RV64 load/store selection also considers the carrier's register class. C, C++, and QEMU by-value checks pass on both ABIs, alongside the GCC 14.3 execution reference. |
| LP64 indexed binary16 arithmetic stopped in shared call lowering at an F4-to-XLEN type assertion or used an integer return register as a floating-point operand. | The conversion helper's mapped signature used FPR-style F4/F8 types across the LP64 runtime boundary. | Give the compiler-rt helper LP64 integer payload types for its binary16 and binary32 endpoints. Existing RV64 TAS lowering converts the F4 operand before the call and reconstructs the F4 result after the call. Both ABIs pass the indexed arithmetic, exact halfword storage, and adjacent-element QEMU checks. GCC 14.3 passes the same peer. |
| `_Alignof(_Float16)` stopped in the frontend even though no value or temporary was needed. | The binary16 capability visitor checked the operand type of a constant size or alignment query as if code generation would consume it. | Allow scalar typedefs and leave fixed-size queries to the existing Clang constant evaluator. LP64 and LP64D mapped-WHIRL checks see integer constants 2 for natural alignment and size, and 8 for the explicit alignment. |
| The volatile binary16 object copy could not enter the frontend, and after admission its halfword OPs lost the volatile marker at `-O0`. | The mapper excluded automatic binary16 storage. Shared CG returned before propagating volatility when alias mapping was disabled. | Use the ordinary two-byte declaration and copy lowering. Preserve volatility on the actual memory OPs independently of optional alias tracking. LP64 and LP64D retain the volatile `sh` and `lhu` in the trace and pass the QEMU peer. |
| Direct binary16 division stopped at the frontend capability check. Earlier scalar comparisons and arithmetic had only partial execution evidence. | The admitted operators omitted division, although the existing F4 expansion supports it. | Extend the same conversion and F4 operation path to division. Both ABIs pass add, subtract, multiply, divide, and a comparison with an unordered NaN through OpenCTI and QEMU. GCC 14.3 passes the same peers. |
| Clang 19 rejected complex binary16 declarations during parsing. Clang 23 accepts them, but the mapper's ordinary complex type path used the wider complex float representation. | A binary16 pair occupies four bytes and the legacy complex WHIRL machine types start at two single-precision components. | Map static complex binary16 objects to a four-byte record with two U2 fields and existing INITV blocks. Shared layout and emission produce exact `.data`, `.rodata`, and `.bss` contents on both ABIs. LP64 and LP64D QEMU checks verify component order, negative zero, and subnormal bits. |
| A file-scope binary16 array was rejected before its initializer could reach CG. | Binary16 admission only recognized scalar definitions. Array shape and initializer recursion already exist in the mapper. | Admit fixed-size arrays of binary16 for static storage. Existing initializer recursion emits two-byte elements, implicit zero fill, and the original array dimensions. Both ABIs verify the bytes and ELF symbol sizes under QEMU. |
| A volatile halfword global load reached RV64 expansion and failed the stack-base assertion. Both half and ordinary unsigned halfword objects had the same blocker. | RV64 symbol expansion only handled the stack and frame pointer bases supplied by shared layout. | Select the real AUIPC and low ADDI or LD forms in the existing load, store, and address hooks. The shared OP tag identifies the high relocation for each low relocation. LP64 and LP64D QEMU checks verify volatile loads and stores with direct and GOT addressing. |
| The half-array fixture's global definition compiled once array admission was enabled, but a returned element was rejected. | Half-return admission excluded storage reads, and the LP64D return needs a boxed carrier after an unsigned halfword load. | Use the common array subscript and load path, then box only at the LP64D boundary. The ELF and QEMU checks verify contents, implicit zero fill, and dynamic indexing that returns negative zero on both ABIs. |

## Shared-CG atomic recovery at `-O0`

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| `amo-table-a-6-compare-exchange-1.c` and the other retained compare-exchange cases failed intrinsic expansion on the PR #295 merge. | The mapper already emitted typed compare-exchange WHIRL with the observed value for failure writeback. The RV64 intrinsic hook lacked instruction selection and received only three of the evaluated operands. | Supply the existing hook with typed WHIRL and all evaluated operands. Select one RV64 reservation OP with unique results, then expand it after allocation. Shared WHIRL writes back on failure. The original OpenCTI assembly check counts one `lr.w` and one `sc.w`. LLVM-based QEMU controls verify success, failure writeback, and adjacent subword preservation. |
| Retained atomic load, store, and fence cases reached shared CG and were rejected. | The RV64 hooks lacked selection for the typed accesses and their ordering operands. | Reuse ordinary memory expansion and select the corresponding RV64 A6S fences. QEMU controls cover value and by-address forms, discarded loads, and RV64 word extension. |
| After the first repair, `inline-atomics-{1,2,3,4,7,8}.c` and `interrupt-4.c` still failed. | Some already-mapped two-operand legacy RMW and Boolean CAS forms failed backend admission. The RV64 expansion hook lacked ordered arithmetic and bitwise RMW, NAND, and scalar and by-address exchange. | Admit the existing legacy WHIRL forms and use native AMOs, masked word AMOs, or allocated LR/SC OPs. Compute new-value results from the observed value and preserve surrounding lanes. The LLVM and Open64 QEMU control verifies old and new results, wraparound, adjacent lanes, aliased exchange operands, legacy NAND, and Boolean CAS. |

OpenCTI replayed the same 47 source packets and recipes from the
`d9101e8bb4` PR #295 merge campaign at `-O0` on RV64GC/LP64D.
The first repair passed 40 of 47 and the completed repair passed 47 of 47.
The separate original compare-exchange check and all five LLVM comparison
controls passed. The corpus result covers compile-only replay and any
recorded assembly checks. Fixtures named Ztso use the saved RV64GC profile.
The replay leaves full DejaGnu evaluation, upstream inline-atomic flags,
Ztso-specific instruction selection, and interrupt runtime outside its scope.

## Shared CG atomic, call ABI, and alignment follow-up at `-O0`

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| All 47 recovered atomic recipes compiled. Memory-order policy and post-update arithmetic were still implemented inside RV64 instruction selection. | The initial recovery put order decoding, compare-exchange order combination, and arithmetic for the returned new value next to the RV64 fences and reservation loops. | Move the order rules and new-value computation from the observed operand into common CG. Reuse ordinary arithmetic expansion and the existing typed WHIRL failure writeback. RV64 selects its fences, AMOs, and allocated reservation sequences. |
| `popcount-run-1.c`, `misalign-1.c`, and `shorten-memrefs-8.c` hit the misaligned-access rejection. A reduced packed scalar store also selected a wide access at an odd byte offset. | The shared indirect-store path omitted the displacement when deriving alignment. RV64's existing misaligned hooks rejected accesses that reached them. | Include the scalar displacement in shared alignment selection. Use the RV64 hooks to combine or split exact-width byte accesses with the shared address and arithmetic expansion. |
| `losum-overflow.c` appeared to exhaust assembler storage while compiling adjacent packed bit-field initializers. | Subtracting the number of previously emitted bytes from an earlier field's byte offset underflowed. The mapper emitted a 4 GiB zero-fill directive. | Compare the byte positions before subtracting and reuse the existing shared-byte bit-field initializer path. The resulting 18-byte data section matches LLVM byte for byte. |
| `pr96759.c` and `pr96759.C` rejected an LP64D mixed integer and double result. The synthesized C++ initializer additionally appeared unprototyped. | ABI admission covered integer aggregate results, and the mapper omitted the prototype flag on the fixed initializer signature. | Describe the natural eight-byte slots in the existing `RETURN_INFO` contract and let shared lowering place them in `a0` and `fa0`. Set the prototype flag on the existing C++ signature. Resolve a direct zero-argument call's aggregate result through the same ABI classification. |
| `call-with-empty-struct-int.C` and the saved `pr113087-{1,2}.c` projections rejected nested integer-only records. | Admission looked for top-level XLEN fields and overlooked small records that fit the existing integer transport slots. | Walk the field types recursively and use the existing shared integer aggregate moves for one or two XLEN slots. |
| `call-with-empty-struct-float.C` rejected a record whose sole real field is at byte offset four. A probe with eight preceding FP arguments exposed a write outside the callee frame. | The argument classifier and shared aggregate walk could describe a register and width but had no way to express leading object padding. Independent FP register homes counted against the size of the integer argument stream. | Return the exact real-field location through `PLOC` and use it in both shared MLOAD walks. The RV64 LP64D classifier falls back to integer transport when FP slots are exhausted. Use the shared fixed-temporary segment for independent FP homes in ordinary nonvariadic procedures. |

The pinned RV64GC/LP64D compile-only replay passed 47 of 47 atomic, 4 of 4
unaligned-access, and 6 of 14 call-ABI projections. The eight failing ABI
projections were `flattened-struct-abi-{1,2}.c`, `mode-switch-ice-1.c`,
`pr116720.c`, `pr98777.c`, `rvv/autovec/bug-8.c`, `zcmp_push_fpr.c`,
and `zero-extend-4.c`. Their upstream fixtures require a different target
profile or optimization level, or skip `-O0`. The replay uses the historical
case commands and assembly checks.

Five OpenCTI atomic QEMU controls and two mapped unaligned assembly checks
passed. Separate QEMU checks passed for C11 failure writeback and RMW,
packed scalar loads and stores, mixed LP64D returns in both directions,
both original C++ empty-record fixtures with their constructors, and
Open64/LLVM single-real record calls including FP-register exhaustion.

## RV64 P0 complex global constants and profile qualification

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| The saved `rvv/autovec/bug-3.c` projection and a scalar RV64GC/LP64D control hit `Invalid machine type C4 in RV64 Targ_Emit_Const` at `-O0`. | Shared layout and initializer traversal produced a valid complex TCON. The RV64 assembly constant hook accepted scalar components but lacked C4 and C8 cases. | Use the existing TCON extractors and scalar directive emission for the real and imaginary component of each repetition. Shared CG still calculates the section offsets and initializer sizes. SimpLight emits the same component order in its `Targ_Emit_Const` hook. |
| A C8 initializer with real value −3 and imaginary value 4 held `(-3,-3)` in mapped WHIRL. A subnormal imaginary component was also replaced. | The common Clang mapper passed the evaluated real component twice to the C8 TCON constructor. | Pass the evaluated imaginary component independently. The source-interleaved WHIRL now retains both components. This common frontend change applies before target CG, including SimpLight when using the mapper. |
| `predef-6.c` reported medlow under the saved recipe while the original source expects PIC to select medany. | The saved compile-only recipe omitted the fixture's `-fpic` directive. | Both compilers accept the fixture with `-fpic` restored. Record it as a recipe correction. |
| `target-attr-bad-{04,08,09,10}.c` appeared as four raw compile failures. | These intentionally invalid sources expect rejection. The frozen GCC image warns that the target attribute is unsupported. | The declared RV64GC/LP64 profile produces four Open64 errors at the intended declarations for a non-string or duplicate attribute field. Score these as expected diagnostics. |
| Fourteen vector and cryptography records remained raw failures after the scalar repair. | The saved commands project tests for vector ABI, big-endian RVV, Zvfh and Zve profiles, RV32 crypto, or individual RV64 crypto extensions onto a broader RV64 screen. | Preserve the raw results. Assign eight vector records to P3, three crypto cases to RV32, and three to their RV64 extension lane. The two RVV overload tests completed with frontend diagnostics on replay. Their original timeouts remain in the historical snapshot. |

The exact saved projection of `rvv/autovec/bug-3.c` passed the OpenCTI
compile-only replay. Its original RVV `-O2` assembly expectations are a
separate test. The other 19 saved compile-only checks and the corrected
profiles are recorded independently. The C4/C8 OpenCTI assembly and QEMU
checks passed. Four symbols totaling 96 initialized bytes match the
frozen GCC reference, including signed zeros, subnormals, repeated
components, and a scalar in read-only storage. Shared layout places the
const-qualified C8 array in `.data` and GCC places it in `.rodata`. The
scalar read-only control lands in `.rodata` with both compilers.

## RV64 P1 scalar half fields and partial aggregate ABI

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| `_Float16-nanboxing.c` rejected a union member. A function loading a half field after another statement also failed admission. | The mapper rejected all half field declarations and limited half-return bodies to one return statement. The ordinary member lvalue-to-rvalue path could use the ABI carrier instead of the two-byte memory type. | Admit ordinary half field storage and validate each return through the existing scalar ABI checks. Use the shared member layout and two-byte load, then apply the existing LP64 or LP64D return carrier. Keep by-value records containing half fields behind the ABI guard. |
| The saved `mode-switch-ice-1.c` projection rejected a twelve-byte integer-only record. | RV64 aggregate admission required a multiple of eight bytes even though shared WHIRL lowering can transport an exact final byte, halfword, or word. | Classify the short final piece through `PLOC` and use the existing `RETURN_INFO` register slots. Shared formal, actual, and return lowering use the correct-width load or store. SimpLight and MIPS provide the equivalent aggregate-slot hooks. |

Both lead fixtures now compile in the saved OpenCTI projection. Their
original `-O` and `-O2` options and assembly expectations are separate
from the `-O0` controls. The six OpenCTI half tests passed, including
`float16-basic.c` on LP64 and LP64D, two half-field QEMU checks, and two
rejection checks. The twelve-byte record passed the independent
Open64/GCC checks in both directions on both ABIs. The caller guard
checks confirm the final word does not overwrite adjacent fields.

The 474 original binary16 rows were qualified from the frozen inputs.
The 466 rows under RVV carry vector-related directives. Six root-level
cases select Zfa with additional half extensions. One case uses an
`-Ofast` atomic half increment. The remaining root-level case is
`_Float16-nanboxing.c`. Seven other historical call-ABI failures still
have RV32, skip, or other optimization requirements.

## RV64 P2 scalar operations and compatibility at `-O0`

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| Scalar FP-to-integer operations rejected double precision or rounding beyond truncation. | The RV64 conversion hook had only single-precision truncation encodings. Source-language casts also used the general conversion operator. | Emit explicit WHIRL truncation for C and C++ casts. Use the existing target expansion hooks and generated F/D word and XLEN conversions for truncation, nearest, up, down, and dynamic rounding. Preserve the floating-point rounding and exception dependence in the target data. SimpLight and MIPS use the same rounding expansion interface. |
| `__builtin_lrint`, `__builtin_lceil`, and `__builtin_lfloor` lacked scalar lowering. | The Clang mapper lacked the conversion mapping and typed declarations for the GCC ceil and floor builtin names. | Map `lrint` to the dynamic conversion and admit the long-result ceil and floor spellings through the existing compatibility path. Use the existing WHIRL operations and emit no external builtin call. |
| `fle.c`, `flt.c`, and their scalar variants failed at the FP intrinsic. | RV64 recognized ordinary relational OPs but lacked the ISO quiet comparison intrinsic cases. Native FLT and FLE signal on a quiet NaN. | Detect NaNs with FEQ, mask unordered operands before the native relation, and preserve signaling-NaN invalid while leaving quiet-NaN exceptions clear. Reuse shared intrinsic IDs and expansion dispatch. |
| A scalar 16-bit byte swap failed in intrinsic expansion. | RV64 lacked a selector for the existing `BSWAP16` intrinsic. | Swap and mask the two bytes with existing integer expansion primitives. The RV64GC path needs no Zbb extension. SimpLight has the same shift and bitwise hooks. |
| `li.c` rejected ordinary inline assembly. A tied output with a separate input selected the wrong value, and explicit register clobbers were not carried into CG. | The RV64 guard admitted only empty compiler barriers. The mapper did not preserve source operand numbering when synthesizing a read-write input, and shared temporary renaming could split a matching input and output before allocation. | Route through shared `Handle_ASM`, register allocation and template substitution. Use target hooks for register/immediate TNs and canonical clobber registers. Preserve source indices and matching temporaries in shared CG, including localization, renaming, and spilling. The assembler expands `li` and diagnoses an out-of-range immediate on an actual `addi`. SimpLight provides the same operand-selection and matching-constraint hook. |
| Twenty atomic input fixtures passed a pointer to an integer parameter. | Their GCC acceptance relied on a pointer-to-integer warning policy. The default Clang policy reports an error. | Preserve strict checking. Two representative word and subword cases compile through CG when the conversion is explicitly demoted to a warning in the mapper. Keep them outside the typed atomic regression gate. |
| `pr114639-1.c` and `pr114639-2.c` rejected an implicit parameter declaration in the saved screen. | The replay used a newer C dialect. In the declared GNU89 dialect, the next requirement is GCC's ABI-capturing `__builtin_apply`. | Record the GNU89 frontend probes and leave `__builtin_apply` in the later GNU compatibility work. The original fixtures request `-O3`, and two sibling cases also require RV32. |

The frozen compile-only replay passed 80 of the 168 original P2 records.
The other 88 comprise 53 GNU builtin names, 20 ill-typed atomic inputs,
10 language and diagnostic profiles, four other intrinsics, and one
RV32 RVV inline-asm case. None timed out. The 13 comparison and 23
conversion projections all compiled. The original DejaGnu FP flag and
instruction-count oracles, Zfa and Zbb selections, RVV and LTO profiles,
and optimized-only checks are recorded separately from the RV64
`-O0` scalar semantic gate.

The OpenCTI scalar QEMU test passed with a nondefault runtime rounding
mode, both NaN classes, signed zero, and byte-swap and asm controls.
The tied `+r` result and the independent input use distinct registers.
The original `li.c` also ran successfully under QEMU with freestanding
entry and abort stubs. The separate invalid `addi` control reached the
assembler and diagnosed 2048 outside the signed 12-bit range. Nearby
checks passed for generated target tables, complex globals, unaligned
loads and stores, both binary16 ABIs, and atomic execution.

#### RV64 scalar GCC rounding builtin spellings at `-O0`

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| Twelve saved scalar projections failed on `__builtin_iceil[f]` or `__builtin_llceil[f]`. | Clang did not recognize the GCC-specific builtin spellings. The existing RV64 compatibility declarations and mapper recognized only the `long` ceil spellings. | Supply typed F4/F8 to I4/I8 builtin declarations and map the calls to the existing `OPR_CEIL`. Shared CG selects the existing `Expand_Float_To_Int_Ceil` hook. All twelve original source projections compile, retain the expected WHIRL conversion, and emit the RV64 `fcvt.w/l.s/d` instruction with RUP. |
| Twelve saved scalar projections failed on `__builtin_ifloor[f]` or `__builtin_llfloor[f]`. | The same compatibility-name admission gap affected floor, including the signed 32-bit and 64-bit destinations. | Map through typed `OPR_FLOOR` and existing `Expand_Float_To_Int_Floor`. All twelve source projections compile with the expected WHIRL and RDN instruction form. |
| Six saved scalar projections failed on `__builtin_irint[f]`. | The Clang frontend did not declare these GNU int-result spellings. Their rounding direction is the current FP mode. | Map the typed call to `OPR_CVT`, reusing the existing `lrint` conversion contract and `Expand_Float_To_Int_Cvt` target hook. All six source projections compile with the expected WHIRL and DYN instruction form. |

The 30 byte-pinned sources from the PR #305 merge comparison all fail
with unknown-builtin diagnostics before producing mapped WHIRL when
replayed under identical RV64GC/LP64D `-O0` options with the original mapper.
The repaired mapper compiles all 30 under these same scalar options.
The original sources request RVV optimization (generally `-O3`); their
vector assembly, optimizer and original execution directives remain deferred.
This result qualifies their scalar source operations and does not mark
the RVV DejaGnu oracles as passing.

The existing shared path is
`be/be/driver.cxx` -> `CG_Generate_Code` ->
`Convert_WHIRL_To_OPs` -> `Expand_Expr` ->
`Exp_OP`/conversion dispatch in `be/cg/cgexp.cxx` ->
`Expand_Float_To_Int_{Ceil,Floor,Cvt}`. SimpLight
(`be/cg/SL/expand.cxx`), MIPS, x86-64 and RISC-V already provide those
target hooks. The two frontend changes preserve the existing compatibility
entry points and make no change to target CG, WHIRL encoding or optimization
rules. The new GNU spellings are source-compatibility names only; no GNU
implementation code or new compiler-library dependency is introduced.

OpenCTI unit `Regression/Open64/RISCV64ScalarRounding` verifies the 30
scalar projections and two freestanding QEMU controls on LP64 and LP64D.
All 32 checks pass: the pinned inputs compile through the normal driver,
produce source-interleaved `ir_b2a -st -src` output, include register
assignment evidence and assemble to ELF64. Both ABI runtime controls
exercise all ten new spellings, input precision, integer width, negative
and positive fractional values, ties, exact values, 64-bit results beyond
the word range, and all five RISC-V rounding modes. The GCC 14.3.0 LP64D
reference executable independently passes the same finite-result oracle;
its own math library is used only for that independent reference.
The existing long-result scalar semantics QEMU control also passes.
The `iround` ties-away variants, half conversions, RV32 and vector
profiles retain their own later qualification.

[OpenCTI scalar rounding group](../Open64/RISCV64ScalarRounding/README.md).
The exact source, dependency and packet digests, before diagnostics,
candidate mapped WHIRL and phase traces, GCC and Open64 assembly/ELF
objects, per-case OpenCTI verdicts and QEMU receipts are retained at
`artifacts/review/riscv/shared-cg/rv64-scalar-rounding-builtins-o0/sha256-773120314fdd94a331eab51f98e8f43aac83a0955246900b453ac328c5f11503`.

### RV64 scalar iround ties-away rounding at `-O0`

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| Six saved original source projections reject `__builtin_iround[f]` as an unknown builtin. Four independent precision/ABI controls reproduce the same rejection. | Clang's RV64 compatibility declarations omit these int-result GCC spellings. The existing NINT intrinsic IDs already represent nearest-integral, ties-away rounding; ordinary WHIRL `RND` and current-mode `CVT` have different rounding contracts. | Declare the two typed builtins and construct the existing high-level `I4F4NINT` or `I4F8IDNINT` intrinsic with a by-value operand, following the Fortran frontend's NINT construction. The ten scalar cases now compile. |
| The shared NINT emulation can introduce floating-point addition before truncation, while the RV64 generated ISA description omitted the static RMM conversion. | Common lowering normally emulates NINT. Fixed nearest, current-mode and ties-away rounding differ, so reusing an existing RNE or DYN instruction would produce the wrong half-way results. | Add a target capability hook for a native intrinsic expression to the existing shared lowering decision. RV64 retains only matching signed I4, scalar by-value NINT expressions for CG; existing targets return false. Generate the RMM conversion forms with rm=100 through the standard ISA generators. The shared intrinsic and operand expansion dispatch reaches the RV64 floating conversion selector and emits `fcvt.w.s/d ... rmm`. |
| The constant `iround(0.49999999999999994)` incorrectly returns 1 with construction-time simplification. | The existing scalar TCON implementation shared by PPC32 and RV64 folded NINT through `RND`, using addition of 0.5 before integer truncation. Host FP rounding can turn the sum into exactly 1. | Correct I4 NINT folding in the reused scalar TCON implementation by splitting the integral and fractional components exactly with `modf`, applying ties-away to the integral part, and declining to fold values outside the signed I4 result range. The mapped WHIRL before/after trace changes only `I4INTCONST 1` to `I4INTCONST 0`. The direct controls check both precisions, positive and negative neighbors of the half-way boundary, exact ties, and integer limits. |

The shared call path is `be/be/driver.cxx` -> `CG_Generate_Code` ->
`Convert_WHIRL_To_OPs` -> `Handle_INTRINSIC_OP` ->
`Exp_Intrinsic_Op` -> the RV64 rounding selector. The new
`Targ_CG_Intrinsic_Op` entry is consulted by shared WHIRL lowering
before legacy emulation. SimpLight, MIPS, x86-64 and the other targets
keep their existing intrinsic lowering via the default false result.
SimpLight and MIPS already implement general FP-to-integer conversion
hooks; their existing NINT path uses the legacy emulation, while RV64
can directly use RMM. The RV64 TCON folder includes the existing PPC32
scalar implementation. The older separate target constant folders
retain their prior NINT behavior. No existing WHIRL intrinsic IDs,
opcode encodings or binary image formats change. The ISA manual defines
the RMM selection in the scalar floating-point rounding-mode field.
[RISC-V ISA specification](https://docs.riscv.org/reference/isa/_attachments/riscv-unprivileged.pdf#page=141)

All 42 OpenCTI checks in `Regression/Open64/RISCV64ScalarRounding` pass
at `-O0`, including 32 previous checks, six exact-source iround projections
and four new precision/ABI controls. All ten new checks independently
failed with unknown builtin on the prior PR #308 compiler. The four
new Open64 QEMU executables and four matching GCC 14.3.0 freestanding
executables all pass. GCC selects RMM at `-O0 -fno-math-errno
-frounding-math`. Each control verifies formals, volatile local and
global values, array operands and stored results, positive and negative
ties, just-below and just-above ties, exact values, current rounding-mode
independence across all five modes, and accrued flags for exact and
fractional inputs. The previous ABI QEMU controls, the separate prior
scalar semantics QEMU control and the extended target-table consistency
check also pass. No candidate or new GCC ties-away executable links
a math or other runtime library.

The two retained constant-folding images differ by the single intended
integer result. At this checkpoint (`c15732e013`), the third replay with
`-OPT:wn_simp=off` still produced the corrected default WHIRL. The
following entry records the separate driver and frontend fix.

The six original scalar-source fixtures still require RVV optimization
for their upstream DejaGnu oracles, and half-precision/vector work
remains deferred. Source inputs, prior diagnostic evidence, separate
mapped `.B` and `.T` images, raw before/after diff, allocated CG, ELF
assembly/objects, table checks, QEMU and reference receipts are retained
at `artifacts/review/riscv/shared-cg/rv64-iround-ties-away-o0/sha256-6bc78a3494f29fbade8cbfb06e1747128b68d0e7ee088e5cbf87f66b58f3c4ca`.

### clang2whirl construction-time simplifier control at `-O0`

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| With `-OPT:wn_simp=off`, `__builtin_iround(0.49999999999999994)` was already `I4INTCONST 0` in the frontend image. The on and off dumps matched. | The driver routed `-OPT:` to the backend and legacy WHIRL producer but skipped `P_clangfe`. Backend option handling occurs after the frontend has built and folded the tree. | Forward complete groups in order to the integrated mapper, preserving existing phase routing. Both phase commands now show the requested settings. |
| Passing the group directly to `mapclang -cc1` or changing only the driver produced `invalid integral value 'PT:wn_simp=off'`. | Clang interpreted the group as a joined `-O` value. The mapper had no step to apply the WHIRL switch before Clang validated the command line. | Use the cc1 option table to separate groups from option operands. Pass only the simplifier members to Open64's `Process_Command_Line_Group` and `Common_Option_Groups`. Both spellings control `Enable_WN_Simp`. Later settings take precedence and unrelated members stay with their owning phases. |

SimpLight and MIPS use the same option service in `osprey/wgen/main.c`
and the older `osprey/kgccfe/wfe_misc.cxx`. The Clang argument split
is specific to the integrated frontend. No target hook, WHIRL encoding,
constant folder or CG change was required.

For the same RV64GC/LP64D source and disabled switch, the sole difference
in `ir_b2a -st -src` is the return operand in `constant`. The new image
retains `F8CONST`, a by-value `F8PARM` and `I4F8IDNINT`. Shared CG
emits `fcvt.w.d ... rmm`. Default, explicit on and restored-on dumps
match the original enabled trace. The separate literal probe returned
zero under QEMU for the old and new disabled builds, the enabled build
and GCC 14.3.

All 47 scalar checks in `Regression/Open64/RISCV64ScalarRounding` passed
using Clang 23.1.7. The 42 prior checks and five new controls include
11 Open64 and 10 GCC reference executions under QEMU. Across F4/F8 and
LP64/LP64D, disabling the simplifier retains all five literal operations
alongside four dynamic operations. Reenabling it leaves four conversions.
The original vector oracles remain deferred. The five new controls
measure option handling and do not change the GCC campaign case count.

Review `probe/probe.before.T`, `probe/probe.after.T`,
`probe/probe.before-after.diff` and `verified-results.csv` under
`artifacts/review/riscv/shared-cg/clang2whirl-wn-simp-o0/sha256-57bb372d01028db48690fb6574c8a0839734689c6d4ff1dbfc6edcb0708fd59e`.

### Scalar IEEE constants, RV64GC at `-O0`

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| `zfa-fli-4.c` through `-8.c` stopped at a half infinity or NaN return. Eleven isolated forms failed on each ABI, including negative signs, zero payloads and signaling NaNs. | The half checker recognized literals and ordinary ABI calls. It tried to validate builtin constructors as calls, and the return mapper expected a call block. | Ask Clang to evaluate only the four recognized binary16 constructors. Use the exact APFloat bits as an integer payload and reuse halfword storage, LP64 returns and LP64D NaN boxing. Ordinary calls still require a result read. A runtime NaN payload remains a diagnostic. |
| `zfa-fli-zfh.c` stopped at a volatile local in `void foo_float16()`. The same declaration in a `(void)` definition worked. | A prototype requirement for calls also controlled local storage in a C definition with no formals. | Allow local storage in a zero-formal C definition. Keep call checks intact. The original procedure emits 32 halfword stores and runs on both ABIs. A separate pointer probe checks the value and adjacent bytes. |
| After frontend recovery, LP64 assembly asserted on the first `float` return in `-4`, `-7` and `-8`. With `-OPT:wn_simp=off`, conversion in `-4` and negation in `-8` also tried to define an integer register with an FP instruction. | The scalar expanders used the floating WHIRL type to choose a destination even when the ABI had supplied an integer TN. The trace includes `x10 :- fmv_w_x`, `fcvt_s_d` and `fsgnjn_s`. | Materialize the TCON bits directly in a GPR when requested. Reuse the arithmetic register transfers for F/D negation and conversion. Shared CG continues to select the ABI destination, allocate registers and check the instructions. |
| `zfa-fli-8.c` compiled but its single and double signaling NaNs became quiet NaNs. | Converting through host `long double` quieted the input before TCON interning. A quiet and a signaling NaN with payload one shared a symbol. | Intern matching IEEE widths using `Host_To_Targ_Float_4` and `Host_To_Targ_Float` before widening the numeric side-table copy. The returned signaling patterns are `0x7f800001` and `0x7ff0000000000001`. The corresponding quiet patterns remain distinct. |

The frontend check and TCON construction have no SimpLight-specific mapper.
SL supplies the same typed constructors in `common/com/SL/targ_const.cxx`.
The backend path is `be/be/driver.cxx` → `CG_Generate_Code` →
`Convert_WHIRL_To_OPs` → `Expand_Expr` → `Exp_OP1` → `Expand_OP`.
SL and MIPS supply the same `Expand_Const`, `Expand_Neg` and
`Expand_Float_To_Float` hooks in their respective `be/cg/*/expand.cxx`.
SL can flip a sign in integer registers. RV64 uses sign injection in
an FP register and a bit transfer at an integer ABI boundary.

The PR #305 inventory contains six distinct GCC files in this batch.
Each passes on RV64GC LP64 and LP64D with the unmodified source.
The five numbered files skip `-O0` upstream. These are scalar source
checks. Zfa instruction counts, vector profiles and a rerun of the full
4,059-case campaign remain outside this result.

[OpenCTI scalar unit](../Open64/RISCV64ScalarRounding/README.md) using
Clang 23.1.7 and GCC 14.3.0 — **67/67 passed**. The 47 previous checks
and 20 new ones include 12 source/ABI pairs, four simplifier-off replays,
two independent payload and storage probes and two expected errors.
All 57 OpenCTI QEMU executions passed (29 Open64, 28 GCC). Two further
GCC-caller checks passed under QEMU with register arguments on both ABIs.
The isolated before/after runs recovered 14 distinct snippets per ABI
(11 return forms, two stores and the empty-parameter definition). Three
positive controls per ABI have zero WHIRL diff. Dynamic payloads still
reject on both ABIs. These probes do not add GCC campaign case IDs.

The original rejected sources produced no valid before image. The paired
control in `paired/trace-control.before.T`, `paired/trace-control.after.T`
and `paired/trace-control.before-after.diff` shows separate constant symbols
for signaling and quiet NaNs, with the resulting symbol renumbering.
See `paired/trace-control.assembly.diff` for exact bits. The finite return
and ordinary call are unchanged. The optional Clang 19 syntax check
reproduces the baseline's missing `BI__builtin_c23_va_start` in the
builtin and consumer files. Clang 19 remains outside this validation.

Review `verified-results.csv`, `isolation.csv` and the paired controls under
`artifacts/review/riscv/shared-cg/rv64-half-constants-o0/sha256-8bf2ccda117d3e5f2e873749b15c6c349f210ce2b653215ee4dbd1321a01d7e6`.

#### RV64GC scalar binary16 compound assignments at `-O0`

The validated PR #310 compiler rejected all 20 GCC 14.3.0 sources
`gather_load_64-{1..10}.c` and `mask_gather_load_64-{1..10}.c` under
`rvv/autovec/gather-scatter`. These checks use the unmodified C sources
on RV64GC/LP64D. The conditional form uses a scalar `if`. The upstream
RVV options, vectorization scans and full campaign remain deferred.

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| All 20 files stopped at `dest[i] += src[indices[i]]` in the half function. | Clang visits compound assignments separately. The half checker had no rule for them. Enabling admission alone exposed a second error, `U4ADD` on the two stored half encodings. | Validate the computation types and reuse the existing half conversions and F4 arithmetic for discarded C updates. The compiler widens both operands, adds, narrows once and stores two bytes. All 20 sources compile and both implementations pass QEMU. |
| An indexed destination can have side effects, and a volatile object must be read only once for an update. | Rebuilding the lvalue for writeback can repeat an index expression. Conversions can overwrite the call result register. | Save the computed address and widened left value in WHIRL pseudo-registers. Use the ordinary assignment builder. Both ABIs passed `i++`, aliasing, ties, subnormals and all four operations (`+=`, `-=`, `*=`, `/=`). |
| A condition could treat negative zero as true. A float RHS can change the computation type. | The stored half bits are an integer payload, and the half-only lowering cannot represent every consumer or mixed computation. | Check the Clang parent map and both computation types. Four LP64/LP64D expected-error checks confirm rejection before image or assembly publication. Consumed results and wider computation remain unsupported. |

The [indexed unit](../Open64/RISCV64ScalarIndexed/README.md) passed
**26/26 OpenCTI checks** and **44/44 QEMU executions** (22 Open64 and
22 GCC). Four separate storage runs passed for globals, volatile locals,
pointer dereferences and record fields across the two ABIs.

The earlier scalar rounding and constants unit passed **67/67**. Its 65
positive object disassemblies matched the PR #310 merge byte for byte.
The unit ran 57 executables and both separate ABI checks passed. Together
the two units passed **93/93 OpenCTI checks**, including six expected
diagnostics. All **107 QEMU executions** passed (44 indexed and arithmetic,
four storage, 57 prior scalar and two ABI controls).

The frontend uses existing WHIRL operators. Shared CG dispatches through
`Expand_Flop` as in `SL/expand.cxx` and `MIPS/expand.cxx` (`OPC_F4ADD`
selects `TOP_add_s`). RISC-V already selects `fadd.s`. SimpLight has no
matching Clang half-storage admission or RV64 ABI test.

Review `qualified/verified-results.csv`, `qualified/reopen.log` and
`final-comparisons/gather_load_64-1.before-after.diff` under
`artifacts/review/riscv/shared-cg/rv64-scalar-half-updates-o0/sha256-f51b124f6554dd9b170bbead5337df8f634a5ea736047aff0a9e481b463041f7`.
The original compiler produced no image. The before image uses the
checker-only build to expose integer arithmetic. Conversion declarations
renumber later symbols and types. All ten other functions in each of the
two comparison sources kept identical assembly instructions.

## RV64 scalar half parameters in arithmetic stores at `-O0`

On `8955cd8797`, 12 GCC 14.3.0 sources failed before WHIRL on both
RV64GC/LP64 and RV64GC/LP64D. GCC compiled all 24 combinations. Eight
`binop/v{add,sub,mul,div}-rv64gcv{,-nofm}.c` wrappers share four loop
templates. Four `vls/floating-point-{add,sub,mul,div}-2.c` sources use
fixed loop lengths. These are scalar C checks. The original RVV profiles,
fast-math options and vectorization scans remain deferred.

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| A function such as `void f(_Float16 *p, _Float16 b)` failed even when it never read `b`. | The Clang checker admitted pointers to half storage in ordinary C definitions. It rejected a named half value unless a separate function rule, such as the half-return rule, handled the signature first. | Reuse the scalar register counts for prototyped, nonvariadic C definitions with the ordinary calling convention. Ignore pointer `restrict` only in a local validation copy. Keep the original parameter types and ABI mapping. |
| Once the signature passed, `dst[i] = src[i] / b` and its add, subtract and multiply counterparts still failed. | The store checker recognized object loads and literals. A parameter is an incoming ABI value and cannot be treated as a two-byte lvalue. | Accept a read of a validated half parameter as an arithmetic operand. Existing lowering widens both values, computes in F4, rounds once and stores two bytes. All 24 cases passed assembly and 48 QEMU executions with GCC callers and separate Open64 and GCC callees. |
| A ninth half or an attempt to update the formal could reach an unsupported representation. | The register-only path does not model overflow arguments or mutable parameter storage. | Keep the register limits and lvalue checks. All four expected-error cases passed with no published image or assembly. |

The [indexed unit](../Open64/RISCV64ScalarIndexed/README.md) passed
**54/54** checks (28 new) and **92/92** QEMU executions. The earlier
rounding unit passed **67/67** checks and **57/57** executions. Two
separate ABI and four storage runs passed, for **121/121 OpenCTI**
(including ten expected errors) and **155/155 QEMU** in total. The 87
prior positive object disassemblies matched their respective baselines.

SimpLight has no Clang RV64 binary16 admission rule. Shared CG already
calls `Expand_Flop` as in `SL/expand.cxx` and `MIPS/expand.cxx`. The
existing RISC-V hook selects `fadd.s`, `fsub.s`, `fmul.s` and `fdiv.s`.
This change covers scalar definitions and arithmetic reads. It does
not expand the set of calls Open64 can issue.

Review `qualified/verified-results.csv`, `qualified/qemu-results.csv`,
`regress/summary.json` and `review.md` under
`artifacts/review/riscv/shared-cg/rv64-half-formals-o0/sha256-43dbf96d33282b0ff6d3aad0660a0eee3d4f9563d74f207357568bd37f48ce59`.

## RV64 scalar binary16 conditional stores at `-O0`

PR #311 (`d8a1e1d7c3`) rejected ten GCC 14.3.0 inputs on RV64GC with
both LP64 and LP64D. GCC compiled all 20 combinations. The two
`binop/v{min,max}-rv64gcv.c` wrappers contain variable-length scalar loops.
The eight `vls/floating-point-{min,max}-{1..4}.c` files contain scalar loops
at twelve fixed lengths. The source paths reflect their upstream test
group. RVV, vectorization scans and fast-math options remain deferred.

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| A half store such as `dst[i] = x[i] <= y ? x[i] : y` failed before WHIRL. An equivalent `if/else` with object operands compiled. | The store checker had no rule for a conditional expression. The comparison checker also excluded incoming half parameters. | Validate the comparison and both reads separately. Reuse the existing half comparison and the ordinary conditional-expression builder. Only the selected arm executes. |
| The checker-only LP64D image gave `U4CSELECT` an `F8` child when one arm read a parameter. | The register ABI carries a boxed half in a floating register. An object read already supplies an integer payload. | Use the existing payload helper on boxed arms before selection. The comparison widens its operands to F4. The selected half goes directly to the two-byte store, preserving NaN bits and the sign of zero. |

The frontend keeps the comparison and selection distinct. Shared VHO
lowers `CSELECT` and shared CG handles branches, allocation and emission.
SimpLight uses `SL/exp_branch.cxx` and `SL/expand.cxx` for these target
hooks. Its frontend has no RV64 boxed-argument rule. No CG hook changed.

The [indexed suite](../Open64/RISCV64ScalarIndexed/README.md) passed
**76/76 OpenCTI checks** and **136/136 QEMU executions**. The new
checks account for 20 GCC source/ABI combinations and two independent
arm-evaluation tests, each with Open64 and GCC callees. They verify
the selected bits on ties and unordered inputs and exercise null pointers
on the unselected side. All 200 half loop instances across the two ABIs
use the expected ordered comparison and halfword store in both objects.

The rounding suite passed **67/67** checks and **57/57** executions.
Including two argument-bank and four storage executions gives
**143/143 OpenCTI** (ten expected diagnostics) and **199/199 QEMU**.
All 111 prior positive object disassemblies matched their baselines.
Computed conditional arms remain outside this change.

Review `comparisons/floating-point-min-4.before-after.diff`,
`qualified/verified-results.csv`, `regress/summary.json` and `review.md`
under `artifacts/review/riscv/shared-cg/rv64-half-select-o0/sha256-beff11ceca380d559715425cf65e04aef0f6d71bab1771f2060165e5b43561a5`.
The before image uses the checker-only build because the original
compiler rejected the source before publishing WHIRL.

## RV64 scalar binary16 conditional arithmetic at `-O0`

At `7b0a42b4e2`, GCC 14.3.0 compiled all 38 RV64GC combinations and
Open64 rejected them before writing WHIRL. The batch covers 19 GCC case
IDs under `rvv/autovec/cond` and 18 distinct source digests.
`cond_fms_fnms-4.c` and `cond_fms_fnms-5.c` are identical. Seven
`cond_arith` files exercise the four basic operations. Six
`cond_fma_fnma` and six `cond_fms_fnms` files use a product with
addition or subtraction. These are scalar C runs on LP64 and LP64D.
The original RV32GCV/Zvfh profiles, vector scans and fast-math options
remain deferred. The frozen campaign count is unchanged.

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| A store such as `x[i] = pred[i] != 1 ? y[i] + z[i] : y[i]` failed in clang2whirl. | The half store checker required two reads and a half comparison. An arithmetic arm, a literal fallback or an integer predicate failed this check. | Validate both arms recursively with the existing half operand rules. Send ordinary predicates and comparisons through the normal AST visitor. |
| Admitting the expression alone produced integer arithmetic on half bits. Two LP64D probes with a boxed parameter also hit the assembly register-class assertion. | Only assignment recognized binary half arithmetic. A conditional arm reached ordinary integer expansion with the U2 storage representation, sometimes paired with an F8 carrier. | Build the value at the binary operator. Reuse the half conversions and F4 operations inside the current arm. Ordinary `COMMA` and `CSELECT` keep side effects local to the selected arm. |
| A direct half predicate tested the bit pattern of negative zero as true. | The generic condition builder saw an integer payload. | Widen the read once before the ordinary floating truth test. Both zeros are false and NaN is true. |
| Three LP64 runtime checks selected zero for a fallback of 1 or 5. | The constant folder used by RISC-V moved a 32-bit `TAS` payload between words unconditionally. On a little-endian compiler host, `fval` already occupies `v0`. | Follow the x86-64 host-layout rule in the reused `ppc32/Targ_WhirlOp` implementation. Move the word only on big-endian hosts, in both directions. With simplification enabled the LP64 helper receives `0x40a00000` for 5. |

The integer, float, double and previous read-only half controls retain
their mapped WHIRL and assembly on both ABIs, ignoring the build path
comment. The half result uses `U4CSELECT` and `U2ISTORE`. The ordinary
`ConvertConditionalOperator`, shared VHO and shared CG own selection,
branching, allocation and emission. SimpLight and MIPS use
`Expand_Flop` and `Expand_Branch` at the same CG boundaries. Their
separate `Targ_WhirlOp` copies still have the unconditional word move.
Only the implementation used by RISC-V and PPC32 changed. PPC32 and
big-endian hosts were not tested.

The [indexed unit](../Open64/RISCV64ScalarIndexed/README.md) passed
**116/116 OpenCTI checks** and **216/216 QEMU executions**. The new
batch contributed **40/40** checks and **80/80** executions. It covers
38 source/ABI combinations and two independent tests of lazy evaluation,
rounding, signed zeros, subnormal and NaN predicates. The 104 half loop
functions across both ABIs contain 120 conditional sites. Both compilers'
objects use the expected scalar operations and halfword stores.

The rounding unit passed **67/67** checks and **57/57** executions.
Including two argument-bank and four storage executions gives
**183/183 OpenCTI** (ten expected errors) and **279/279 QEMU**.
Counts exclude repeated tests and intermediate builds. All 133 older
positive object disassemblies matched their baselines. The native
constant-folder probe passed **32/32** bit checks. Reopening 227 images
with `ir_b2a -st -src` reproduced their traces.

Review `comparisons/half-lp64d.before-after.diff`, `tas/on/literal.T`,
`tas/off/literal.T` and `qualified/verified-results.csv` under
`artifacts/review/riscv/shared-cg/rv64-half-conditional-o0/sha256-50e4f6a59a1f665afac1781312ed2d9c37d3126133278cf2c68530e95276893e`.
The arithmetic before image comes from a checker-only build. The
earlier commit rejected the expression before a mapped image existed.

## RV64 scalar binary16 minimum and maximum at `-O0`

At `f797596d98`, GCC 14.3.0 compiled all 20 RV64GC combinations and
Open64 rejected them before writing WHIRL. Ten distinct GCC inputs
share one builtin boundary. They are `binop/f{min,max}_zvfh-1.c` and
`cond/cond_f{min,max}_zvfh-{1,2,3,4}.c` under `rvv/autovec`. Only their
scalar C code was tested at `-O0` on LP64 and LP64D. Vector profiles,
vector instruction scans and fast math remain deferred. No change to
the full campaign count is inferred.

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| A half store failed for both a direct builtin and a builtin inside `?:`. | Clang declares the two builtins with `__fp16` parameters and result. Its implicit casts crossed the checker's `_Float16` storage boundary. | Identify the two Clang builtin IDs. Accept half reads and exactly representable literals in scalar stores. Keep the diagnostic for 2049, which requires rounding before selection. |
| Admitting the calls alone produced `F4CALL fminf16` or `F4CALL fmaxf16`. LP64 hit a register-class assertion. LP64D emitted an external call with the wrong argument representation. | Ordinary call handling used the promoted F4 expression type as the library interface. RV64 lacked single-precision min/max selection. | Build ordinary `F4MIN` or `F4MAX`. Reuse shared expansion and the RV64 `Expand_Flop` register handling. Add the two scalar instructions to the generated target descriptions. Leave the enclosing cast and half store in charge of narrowing. |
| In the first lowering attempt the two-array LP64 loops lost the min/max instruction. | Both widening calls returned through the same ABI register. The two operands could refer to the second result. | Save the first F4 result with the existing half arithmetic helper before widening the second. Keep the whole expression inside its owning block so only the selected arm reads memory or increments an index. |

The shared path is `CG_Generate_Code`, `Convert_WHIRL_To_OPs`,
`Expand_Expr`, `Exp_OP` and `Expand_OP` through the existing
`Expand_Min` and `Expand_Max` hooks. SimpLight implements the integer
cases in `osprey/be/cg/SL/expand.cxx` and uses `Expand_Flop` for FP.
Its ISA descriptions use the same print, property and packing
generators. It has no equivalent half builtin mapper. MIPS uses
comparison and conditional move for FP. The new RV64 F4 path selects
`fmin.s` or `fmax.s`. Shared conditional lowering, allocation, frame
layout and emission are unchanged.

The [indexed unit](../Open64/RISCV64ScalarIndexed/README.md) added
**24/24 passing OpenCTI checks** and **44/44 QEMU executions**.
Twenty checks cover the GCC source and ABI pairs. Two more exercise
volatile reads, null unselected pointers and postincrements. Two
expect the inexact-argument diagnostic. GCC emits external half math
calls, so the GCC executables alone link Clang-built definitions.
The caller independently checks the expected bits. Each direct loop
checks all 289 pairs, including signed zeros, subnormals, infinities
and quiet NaNs. The tests do not check signaling NaN flags. Open64
objects contain 28 instructions of each kind across both ABIs and no
external half min/max relocations.

The complete scalar rerun passed **207/207 OpenCTI checks**, including
12 expected errors, and **323/323 QEMU executions**. LP64 accounted for
75 checks and 140 executions, LP64D for 132 and 183. The indexed unit
contributed 140 checks and 260 executions. Rounding contributed 67 and
57. Two separate register-bank and four storage executions complete
the QEMU total. All 173 earlier positive object disassemblies matched
their baselines. Reopening 269 mapped images with `ir_b2a -st -src`
reproduced the saved traces. Counts exclude intermediate runs.

Review `comparisons/fmax_zvfh-1-lp64.before-after.diff`,
`before-after.csv`, `opencti-all.csv` and `qemu-all.csv` under
`artifacts/review/riscv/shared-cg/rv64-half-minmax-o0/sha256-ad87146c0189701c4dc74bbd92ea212996e2c14cc32ebd89d5d7bbdeb45c0abe`.
The before image is from the checker-only build. The original
rejection is recorded in `before-lp64/fmax_zvfh-1/compile.log`.

## RV64 scalar binary16 to integer casts at `-O0`

Ten previously failing GCC sources were replayed unchanged as scalar
RV64GC loops on LP64 and LP64D. At `55cd42c5f6` GCC 14.3 compiled all
20 source and ABI pairs. Open64 rejected every pair before emitting a
mapped image. The two conditional files also exercise the second row.

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| Assigning `*x` to a long worked, but writing `(long)*x` rejected the same half load. The failure affected signed and unsigned destinations of 8, 16, 32 and 64 bits. | The Clang checker admitted `CK_FloatingToIntegral` on implicit casts. Its C-style cast visitor recognized only widening to float. Both already use the same expression mapper. | Share the cast check and existing storage validation. Retain the 64-bit limit. Reuse widening to F4, WHIRL `TRUNC`, integer narrowing and the typed store. |
| An integer `pred[i] ? (T)a[i] : b` also failed when the predicate was half. The reduced `*p ? a : b` failed even with two integer operands. | A direct half predicate was recognized in the half-store path. The ordinary integer conditional visitor reached the unsupported half read before the mapper could apply its floating truth test. | Validate the predicate as a half read and visit both arms normally. Existing conditional lowering emits the comparison against zero and keeps the cast on the selected arm. |

The backend driver calls `CG_Generate_Code`. After conditional lowering,
`Convert_WHIRL_To_OPs`, `Expand_Expr`, `Exp_OP` and `Expand_OP` dispatch
`OPR_TRUNC` to `Expand_Float_To_Int_Trunc`. SimpLight saves the FP control
register, sets truncation, converts and restores it in `SL/expand.cxx`.
MIPS uses `ROUND_CHOP`. RV64 already selects `fcvt.w.s`, `fcvt.wu.s`,
`fcvt.l.s` or `fcvt.lu.s` with `rtz` in `RISCV/exp_fp.cxx`. The existing
allocator, frame finalization and emitter handle the result. The checker
change has no corresponding target-specific CG change.

Both ABIs passed the ten new positive OpenCTI checks and one expected
error for a cast to `__int128`. Per ABI the GCC caller exercises 9
variable-bound, 70 fixed-bound and 16 conditional half loops. All 40
new QEMU executions passed across the Open64 and GCC implementations.
The callers check truncation, destination guards, signed zeros, quiet NaN
and subnormal predicates, and a null source on an unselected arm.
The upstream files live under `rvv/autovec`. Their vector options,
vectorization scans and full DejaGnu verdicts remain deferred.

The focused scalar rerun passed **229/229 OpenCTI checks** including
14 expected errors and **363/363 QEMU executions**. LP64 contributed
86 checks and 160 executions, LP64D contributed 143 and 203. The totals
include this batch once. The indexed unit supplied 162 checks and 300
executions, rounding supplied 67 and 57, and register-bank and storage
controls supplied six further executions. All 195 earlier positive
disassemblies matched their baselines. All 255 retained validation
images reopened with identical `ir_b2a -st -src` dumps. The implicit
and explicit cast controls differ only in source records and comments.

See `before-after.csv`, `opencti-all.csv`, `qemu-all.csv` and
`comparisons/implicit-explicit-lp64.T.diff` under
`artifacts/review/riscv/shared-cg/rv64-half-integer-o0/sha256-47768685ce9a34093a3d48f5fe55f8f2c724057dd88320666c43af0f339372d3`.
An early GCC test caller introduced a link to `__truncdfhf2` when
creating its inputs. Exact half literals removed that dependency.
Only the corrected runs are counted. The first link logs are retained
under `caller-trial`.

## Scalar half rounding through ordinary typed calls at `-O0`

Parent `76039970e5` rejected 12 distinct GCC sources on both RV64GC
ABIs. Each of `ceil`, `floor`, `rint`, `round`, `roundeven` and `trunc`
appears in `unop/math-*-0.c` and `vls/math-*-1.c`. These are ordinary
scalar C loops under the selected options. No vector profile or scan
is counted.

| Symptom | Root cause | Resolution |
|---|---|---|
| The first half call in each of 24 source and ABI pairs stopped before WHIRL. The matching float and double probes produced ordinary calls. | Clang declares these builtins as `__fp16 (__fp16)`. The existing half checker only admitted this result spelling for promoted min/max. The generic expression type also lost the distinction between a half payload and an F4 calculation. | Validate the unary builtin ID and the implicit spelling change of a checked half read or literal. Use the existing named binary16 carrier for the prototype, parameter and result. Let ordinary call lowering select the symbol and extract the payload once for the two-byte store. A conversion of the integer 2049 still requires real rounding and is rejected on both ABIs. |
| On LP64 the isolated float and double calls hit the matching-register-class assertion when saving a return value. | LP64 returns scalar FP bits in an integer register. The shared copy request can have an FP destination, but RV64 required matching classes and inferred width only from the destination. | Use the FP endpoint to select the width in the RV64 copy hook. Reuse the bit moves in both directions. Only same-class copies are marked for coalescing. All 12 float and double control pairs retain identical WHIRL. |

The shared mapper follows `ConvertCallExpr` through builtin dispatch,
`WhirlSymBuilder::ConvertFunction`, `ConvertFunctionType` and
`SetCallParm`. As in GCC 14.3, the names for the ceiling family are
`ceilf16`, `ceilf` and `ceil`. The generic `ConvertBuiltinType` lookup
still prints its F2 promotion warning. The half call uses `U4PARM` and
`U4CALL` on LP64, or NaN-boxed `F8PARM` and `F8CALL` on LP64D. Both
end in `U2ISTORE`. No widening or narrowing call appears in those loops.

From the backend driver, `CG_Generate_Code` and `Convert_WHIRL_To_OPs`
reach `Handle_STID`, `Handle_LDID`, `Exp_COPY` and `Expand_Copy` for the
return transfer. Shared allocation, frame finalization and emission
remain in place. SimpLight's `SL/expand.cxx` uses OR with zero and
register pairs for doubles. MIPS uses typed FP moves. Neither needs
the RV64 LP64 bank crossing here. There is no separate SimpLight
Clang half spelling rule.

**Batch results** — 26/26 OpenCTI checks and 48/48 QEMU executions.
The 24 positive checks cover 156 half, 132 float and 120 double loops
across the ABIs. Two additional checks require the inexact-argument
diagnostic. The Open64 and GCC objects call the same Clang-built test
callees. A separate caller checks expected bits under five rounding
modes. Applications need the matching math library symbols. These
checks do not qualify a production libm, exception flags or signaling NaNs.

**Combined rerun including this batch** — 255/255 OpenCTI checks
(239 positive, 16 expected diagnostics) and 411/411 QEMU executions.
LP64 contributed 99 checks and 184 executions. LP64D contributed
156 and 227. The execution count includes six additional register
and storage controls. All 215 prior positive disassemblies matched
their baselines. All 305 validation images reopened with identical
`ir_b2a -st -src` dumps. These are targeted results.

See `review.md`, `before-after.csv`, `opencti-all.csv` and `qemu-all.csv`
under `artifacts/review/riscv/shared-cg/rv64-half-rounding-o0/sha256-8559a52a58c993faa3859472594833c8f240cc7a629170a7052e901a2fca9ee1`.

## RV64 scalar half math calls at `-O0`

On parent `dec312684a`, 14 distinct GCC source packets failed before
WHIRL on both RV64GC/LP64 and RV64GC/LP64D. Twelve involve half
builtins and two use the double prototype of `__builtin_fabs`.
Only the scalar C loops were replayed. The original vector profiles
and instruction scans remain deferred.

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| Five sign-copy sources, four conditional unary sources and three square-root sources stopped at the half-expression check. | Clang declares these builtins with `__fp16`. The mapper recognized only the unary rounding family and missed half call results promoted in an arithmetic expression or conditional arm. | Extend the existing named math call path by Clang ID and arity. Validate each half read and losslessly representable floating literal. Use `SetCallParm` and the existing ABI carriers. Keep calls within the selected expression and store two bytes. |
| `abs-1.c` and `abs-rv64gcv.c` rejected the argument of `fabs`. | The half read could widen to float, but the generic builtin takes double. | Widen exactly through F4 to F8, make the ordinary `fabs` call and narrow directly with `__truncdfhf2`. |
| In the first executable trial, three LP64 sign products failed and both LP64D generic absolute-value cases returned wrong bits. | A bit reinterpretation or further widening hid the direct return-register load from shared `vho_lower_comma`. A sibling conversion reused `a0` on LP64. LP64D passed the single result to `fabs` without `fcvt.d.s`. | Make the return-register load the value of `COMMA`, then reinterpret or widen its result. Existing VHO preserves the first operand. The two conversions feed distinct multiply operands and `fabs` receives a double. |
| A discarded call passed 2049.0 as an F8 argument to a half callee. A nested discarded call crashed in `SetCallParm`. | Both skipped the enclosing assignment and promotion checks. Parameter construction assumed every remaining argument was a cast. | Validate named arguments during call traversal too. Reject unsupported nested calls and lossy conversions before WHIRL. Six expected-error cases cover used and discarded results across the two ABIs. |
| The first OpenCTI staging attempt tried to execute `math-driver.c`. | Test support filenames were placed on the timeout line. | Stage the five helper sources in `TEST_AUXFILES`. Keep the 90-second limit. Exclude this setup failure and intermediate compiler attempts from the final totals. |

The normal float and double builtin path supplies the named call. A
named half argument uses U4 on LP64 and NaN-boxed F8 on LP64D.
The backend driver enters `CG_Generate_Code`, then
`Convert_WHIRL_To_OPs` and `Handle_Call_Site` dispatch to `Exp_Call`.
Shared allocation, frame finalization and emission remain unchanged.
SimpLight shares the VHO contract and uses `SL/exp_branch.cxx` for
`Exp_Call` and `SL/expand.cxx` for `Expand_Copy`, `Expand_Select` and
`Expand_Float_To_Float`. It has no equivalent Clang half spelling or
RV64 NaN-boxing rule. No CG source, WHIRL format or optimizer changed.

**New checks** — 34/34 OpenCTI and 56/56 QEMU. The 28 positive
source/ABI pairs exercise 81 half loops per ABI. The GCC 14.3 caller
compares the two separately linked implementations against independent
expected bits and guards. Both links use Clang-built test callees.
Application links need the corresponding math symbols. Exact roots,
signs and argument transport are covered. General libm rounding,
exception flags and signaling NaNs are outside this check.

**Combined targeted rerun** — 289/289 OpenCTI (267 positive and
22 expected errors) and 467/467 QEMU executions. LP64 contributed
116 checks and 212 executions. LP64D contributed 173 and 255.
Six executions are additional register and storage controls.
The 239 prior positive disassemblies matched their baselines.
All 335 validation images reopened with identical `ir_b2a -st -src`
output. These totals cover the targeted scalar units.

See `review.md`, `before-after.csv`, `opencti-all.csv` and `qemu-all.csv`
under `artifacts/review/riscv/shared-cg/rv64-half-math-o0/sha256-9de052f97f0ab70017c0496d49e86ae2ccf7c97644ad9e73f7b39521636fb466`.

## RV64 scalar half arrays and index casts at `-O0`

The ten distinct GCC programs `gather_load_run-1.c` through
`gather_load_run-10.c` all failed before WHIRL on parent `87bcb79d33`
on both LP64 and LP64D. The earlier kernel checks supplied a separate
caller. These programs build their own `main`, including the arrays,
index initialization, calls and assertions. The original sources and
included kernels match the pinned campaign packets. This replay uses
scalar RV64GC. RVV profiles and DejaGnu vector scans remain deferred.

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| All ten programs stopped at the declaration of `dest__Float16[128]` inside `RUN_LOOP`. | The Clang mapper recognized an array of half elements but rejected automatic arrays before the ordinary declaration mapper could allocate them. | Admit fixed-size local half arrays without initializers. The existing mapper and common frame layout own their two-byte elements. Static initialization rules are unchanged. |
| Assigning a cast of the integer loop expression to a half element failed. Converting the same rounded value to an integer index also failed. | The store check accepted integer sources through 16 bits. The outer cast check required a read from storage, so it rejected the intermediate half value. | Validate the input once for both uses. Represent 32-bit variables exactly in F8, round once with `__truncdfhf2`, then store or widen via `__extendhfsf2` and truncate toward zero. Keep the diagnostic for 64-bit integer inputs. |
| The assertion comparing the updated element with a sum failed admission. | Comparison validation accepted half reads and literals but missed arithmetic already supported in assignments. | Reuse the existing half arithmetic check. As in GCC 14.3, the sum and equality use single precision without an intervening half store. |
| The first trial broke the link for `cond_fms_fnms-6.c` on both ABIs. | The exact implicit fallback literal `5` unnecessarily selected `__truncdfhf2`. That existing test links the single-precision helper. | Reuse `C2W_Binary16_Literal_Operand`. Keep F4 for narrow integers and recognized exact literals. Both prior objects regain their original disassembly without changing their link commands. |

Only the Clang mapper changed. Shared `cgexp.cxx` dispatches `CVT` and
`TRUNC` to `Expand_Int_To_Float` and `Expand_Float_To_Int_Trunc`.
SimpLight and MIPS implement these in their respective `expand.cxx`
files. RISC-V uses the existing `RISCV/exp_fp.cxx` implementations.
SimpLight has no corresponding Clang binary16 admission rule. Shared
WHIRL, call lowering, layout, allocation and emission are unchanged.

**New checks** — 24/24 OpenCTI and 44/44 QEMU executions. Each ABI
ran the ten original programs and a signed and unsigned rounding
control under Open64 and GCC 14.3. Each also checked one expected
64-bit input rejection. Each original main checks 128 elements in
each of eleven loops. Both builds use a freestanding assertion
handler and LLVM compiler-rt. Clang warns that it ignores the GCC
`noclone` attribute. These tests cover scalar execution only.

**Combined targeted rerun** — 313/313 OpenCTI checks (289 positive,
24 expected rejections) and 511/511 QEMU executions. LP64 contributed
128 checks and 234 executions. LP64D contributed 185 and 277.
Six executions cover additional register and storage controls.
All 267 earlier positive disassemblies matched their baselines.
All 331 validation images reopened with identical `ir_b2a -st -src`
output. These are targeted totals, separate from the full campaign.

See `review.md`, `before-after.csv`, `opencti-all.csv` and `qemu-all.csv`
under `artifacts/review/riscv/shared-cg/rv64-half-arrays-o0/sha256-086c0d63f8e859452efbdbdad10e2a054d69e7b8f9d8eb6f049294ce7211ce01`.

## RV64 initialized scalar half arrays and explicit rounding at `-O0`

On parent `b73b207f57`, 22 distinct GCC sources failed before WHIRL
on both RV64GC/LP64 and RV64GC/LP64D. The ten
`mask_gather_load_run-{1..10}.c` and twelve
`ternop_run_zvfh-{1..12}.c` programs include their original kernels,
`main` functions and checks. This batch exercises their scalar C behavior.
The historical RV64GCV campaign, fast math and vector scans remain deferred.

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| All 22 programs rejected a local `_Float16` array at its declaration. Ten used `{0}` and twelve used `{}`. | The RV64 Clang visitor admitted fixed-size automatic half arrays only when the declaration had no initializer. It stopped before Open64 could emit the element stores and clear the rest. | Validate the explicit elements and implicit zero filler of a flat C initializer list. Reuse `EmitArrayInitialization` and shared `MSTORE` lowering. A 128-element array initialized with `{0}` stores two bytes and clears the next 254. |
| After declaration admission, a product check such as `actual != (_Float16)(a * b + c)` still failed. | The comparison check accepted arithmetic directly but missed Clang's explicit same-type `CK_NoOp` cast. The cast determines where excess precision ends. | Check the enclosed arithmetic recursively and retain the cast. The existing mapper rounds once to half and extends for the comparison. Without a cast the sum stays in F4. The control distinguishes 2049 from its rounded value 2048. |
| The original loops overwrite their arrays before they can expose an incorrect initial value. | A successful loop alone cannot verify the initial contents or a partially initialized tail. | Read all elements before overwriting and repeat after reusing the stack. Check the 12-byte tail at offset 6 for three explicit elements in a nine-element array. Keep a clean rejection for a 64-bit integer after a valid first initializer. |

Only `c2w_consumer.cxx` changed in the compiler. SimpLight has no
corresponding RV64 Clang admission check. Shared `lower_mstore`, frame
layout, expansion, allocation and assembly emission are unchanged.
SimpLight, MIPS and RISC-V provide the existing `Expand_Store`,
`Expand_Flop` and `Exp_Call` hooks in their respective `exp_loadstore.cxx`,
`expand.cxx` and `exp_branch.cxx` files.

**New checks** — 48/48 OpenCTI and 92/92 QEMU executions. Each ABI
ran the 22 original programs and a storage and rounding control under
Open64 and GCC 14.3.0, plus one expected rejection. Both builds use
freestanding support and LLVM compiler-rt. Clang ignores GCC's
`noipa`, `noclone` and `optimize` attributes. Both builds use `-O0`.

**Combined scalar rerun** — 361/361 OpenCTI checks (335 positive,
26 expected rejections) and 603/603 QEMU executions. LP64 contributed
152 checks and 280 executions. LP64D contributed 209 and 323.
Six executions cover additional register and storage controls.
All 289 prior positive disassemblies matched their baselines.
All 399 validation images reopened with identical `ir_b2a -st -src`
output. The 22 previously admitted before/after pairs have empty diffs.

**Precision note** — A separate Clang 23.1.7 probe on RV64GC emits
a half comparison even for an uncast multiply and add. GCC 14.3.0
compares the uncast sum in single precision. Open64 keeps the GCC
behavior for uncast arithmetic and rounds at the explicit cast.
With a following subtraction, both reference compilers distinguish
the explicit cast from an uncast intermediate sum.

See `review.md`, `before-after.csv`, `opencti-all.csv` and `qemu-all.csv`
under `artifacts/review/riscv/shared-cg/rv64-half-zero-o0/sha256-1c4a062d730dffc521264ea49abd0a1856aa0400e9d7a90075568565ece573bb`.

## RV64 conditional half initializers and calls at `-O0`

On parent `ac22be7c6e`, GCC 14.3.0 compiled 19 distinct programs that
Open64 rejected before producing WHIRL on both LP64 and LP64D. Seven
are `cond_arith_run-{1,3,5,7,8,9,10}.c`. The other twelve are
`cond_fma_fnma_run-{1..6}.c` and `cond_fms_fnms_run-{1..6}.c`.
All initialize a local half named `expected` in the caller and compare
it with the kernel output. Only the original programs count as recoveries.

| Symptom | Root cause | Resolution |
|---|---|---|
| Five programs stopped at the conditional initializer. Removing the kernel call from diagnostic copies of the other 14 still left a frontend rejection. | The declaration visitor accepted fewer expressions than a store to the same automatic object. | Reuse `Check_half_store_value` at declaration time. Keep the ordinary declaration mapper and conditional lowering. Verify `U4CSELECT`, a two-byte store and reload of the same symbol, and `I4F4NE` in each half loop. |
| Two callers passed `z[0]` and `z[1]` to a void kernel. Twelve passed an integer factor and also cast that factor to half inside the checking expression. | The visitor checked named half formals in the definition but the fixed-call path expected a half return. The arithmetic operand validator rejected explicit integer-to-half casts. | Use the same visible definition, prototype, type and register checks at each end of a direct call. Validate integer inputs up to 32 bits with the existing conversion checker and keep the rounding operation before multiplication. |
| The new side-effect and rounding control exited 2 on LP64 after the frontend began admitting the call. LP64D passed. | Payload extraction obscured the conversion helper's return preg. Setting up the first argument overwrote `a0` before the seventh argument read its half payload. | Keep the call and direct return load inside `COMMA` and extract the payload outside. Shared VHO now protects the result. The LP64 assembly copies `a0` to `a6` before loading the output pointer into `a0`. Both arms execute exactly once when chosen. |

**Shared lowering and SimpLight.** The RV64 Clang visitor has no
SimpLight counterpart. `ConvertCastExpr` uses the existing WHIRL form
consumed by `vho_lower_comma`. Shared conditional lowering keeps
side effects in the chosen arm. CG uses normal expansion, allocation,
frame layout and emission. The corresponding SL and MIPS hooks are
`Exp_Call`, `Expand_Flop` and `Expand_Store`. No target CG changes.

**New checks** — 44/44 OpenCTI and 80/80 QEMU executions. Each ABI
ran 19 unmodified programs and a control under both Open64 and GCC,
plus two expected rejections of 64-bit integer conversions. Across the
two ABIs the original verification loops cover 102,364 element comparisons
per compiler, including 10,512 for half. The runs use RV64GC and GNU C99
for the original inline memory barriers. LLVM compiler-rt supplies the
conversion helpers. RVV, vector scans and fast math remain deferred.

**Combined rerun** — 405/405 OpenCTI checks, including 375 positive
cases and 30 expected rejections. All 683 QEMU executions passed.
LP64 contributed 174 checks and 320 executions. LP64D contributed
231 checks and 363 executions. Six executions cover additional
register and storage controls. All 335 prior positive disassemblies
matched their baselines. All 465 validation images reopened with
byte-identical `ir_b2a -st -src` output.

**Outside the recovery count.** The LP64D screen also found seven
conditional add or multiply programs with casts from floating literals
and eight min/max programs blocked by missing target math headers.
The latter need a qualified header environment before compiler triage.
Twenty scatter programs already passed. Four include-only wrappers
were excluded. No full campaign or vector result is implied.

See `review.md`, `before-after.csv`, `opencti-all.csv` and `qemu-all.csv`
under `artifacts/review/riscv/shared-cg/rv64-half-local-o0/sha256-b5c87cebea9b3d69b9cf10c2fde0dd5ec745a6afc70a3be16d4737c4bd2dae98`.

## RV64 scalar binary16 operands and predicate lifetime at `-O0`

On parent `5dffef89b4`, GCC 14.3 compiled 27 distinct source files
on LP64 and LP64D. Open64 rejected all 54 compilations before emitting
WHIRL. The first 14 files comprise seven conditional add and multiply
kernels and seven programs that include them. Four more programs
exercise unary operations, two convert between floating types and
seven compare scalar array results. This gives 20 distinct programs
even when the included kernels are counted only once.

| Symptom | Root cause | Resolution |
|---|---|---|
| A cast from double to half worked as an assignment but failed as an operand in a conditional add or multiply. The validation loops also rejected conditional and integer operands in comparisons. | The frontend applied different admission rules to the same value depending on its location. The comparison visitor accepted only a subset of the scalar forms, narrowing was restricted to the outer store and the truth-test visitor omitted double results. | Use the existing recursive half-value checker for both comparison operands. Reuse the checked integer and real conversions at every depth and admit double arms with a checked half predicate. Keep rounding boundaries, the 32-bit integer limit and lazy evaluation. |
| After admission, `cond_unary_run-{1,2,3}.c` aborted in QEMU on each ABI. In variant 2 the generated comparison used the wrong predicate. | The widening call for the predicate was outside its expression. Widening the other operand then reused the same return register. An intermediate fix let `Handle_cond_wn` push the truth test inside the LP64D `COMMA`, hiding the direct return load. | Keep the helper call and its return load together using `RV64_Half_Promotion`. Test the resulting F4 value against zero outside `COMMA`. Shared VHO protects the return value. The LP64D trace shows `F4COMMA` before `I4F4NE` and the assembly saves `fa0` between calls. |
| Freestanding links needed absolute-value symbols and the GCC conversion programs called `__extendhfdf2`. The upstream min/max assertions can accept wrong values because of operator precedence. | No target libc is linked. The supplied compiler-rt objects widen half to single. The assertions compare the result to a relational expression. | Reuse the Clang-built math test callees, supply exact half-to-single-to-double widening in the test entry point and check both min/max signatures independently after the upstream main. The compiler gains no library dependency. |

**Shared lowering and SimpLight.** SimpLight has no corresponding
RV64 Clang visitor or half ABI conversion. The existing
`vho_lower_comma` and `vho_lower_cselect` consume the same WHIRL on
all targets. The backend driver calls `CG_Generate_Code` and uses
shared WHIRL-to-OP expansion, allocation, frame layout and emission.
The SL and MIPS counterparts are `Exp_Call` in `exp_branch.cxx`,
`Expand_Flop` in `expand.cxx` and `Expand_Store` in `exp_loadstore.cxx`.
No CG source, optimizer, ABI, binary format or target table changed.

**New checks** — 60/60 OpenCTI and 112/112 QEMU executions. Each
ABI runs 20 original mains, seven kernel callers and one rounding and
side-effect control with both compilers. The kernel callers exercise
30 half functions per ABI. Four expected errors keep 64-bit integers
and long double outside the supported operand conversions. RV64GC
scalar tests preserve the original C sources. The vector profiles,
optimization flags and assembly scans remain deferred.

**Combined rerun** — 465/465 OpenCTI checks passed, including 431
positive checks and 34 expected diagnostics. All 795 QEMU executions
passed. LP64 accounted for 204 checks and 376 executions, LP64D for
261 checks and 419 executions. The QEMU count includes four additional
storage and two register-bank runs. All 375 previous positive
disassemblies matched. All 487 validation images reopened with
byte-identical `ir_b2a -st -src` output. Twelve indexed OpenCTI cases
ran concurrently in separate local working directories.

**Frontend screen** — the same 196 candidates on LP64D went from
104 to 151 mapped sources. All 104 earlier admissions held. Of the
47 new admissions, 27 have full checks here. The other 20 have
frontend evidence only. The 45 remaining first diagnostics split into
33 binary16 rejections and 12 missing headers. A separate reduced
call using `&a` on a scalar half still hit the address-of guard.
These counts apply only to this screen.

See `review.md`, `new-results.csv`, `before-after.csv` and
`predicate-evidence.txt` under
`artifacts/review/riscv/shared-cg/rv64-half-operands-o0/sha256-20dfd2fb62ac6d877a5a93d5ddb548c3a943e43e3b9a7db382c31d37f2c50512`.

## RV64 scalar binary16 values and conversions at `-O0`

On `491fa681eb`, GCC 14.3 compiled all 33 source paths on LP64 and
LP64D. Open64 rejected all 66 before producing WHIRL. The common
failure was in the mapper's scalar admission rules. They checked
individual syntax and storage forms before shared lowering could
consume the underlying typed operations. The first six rows partition
the 33 paths by first rejection. The later rows record issues exposed
while running the admitted programs.

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| 12 paths including `cvt-0.c` rejected conversion to half. | The checker limited integer sources to 32 bits because double cannot represent every 64-bit integer exactly. | Accept signed and unsigned inputs through XLEN. Convert wide inputs through F8 and narrow once. Every integer near a binary16 rounding boundary is exactly representable in F8. Test 2049, 2051, 65519, 65520 and the high bit. |
| 8 paths including `live-1.c` rejected half-returning functions. | The result check excluded C definitions with otherwise supported pointers, qualifiers or attributes. | Reuse the existing scalar storage signature and register checks for these C definitions. Keep the separate C++ and variadic checks. |
| 4 reduction paths rejected fixed rows. | Parameter validation recognized an immediate half pointee only. | Check the base element of a nonvariably modified pointee. Preserve the row type for shared array addressing. Test the second row at strides of 512 and 643 half elements. |
| 4 conditional widening reductions rejected `if` on half. | C can use a half load directly as a predicate. Only the conditional operator handled numeric truth. | Share the predicate builder with `?:`. Widen once and compare with zero outside the call's COMMA. Check negative zero, NaN and a skipped null load. |
| 3 conversion and sign-copy programs rejected casts or library arguments. | Their operand checks accepted a narrower set of inputs than ordinary scalar expressions. | Reuse recursive operand validation and preserve real narrowing at the argument boundary. |
| 2 programs, `vfsqrt-zvfh-run.c` and `vfwcvt-zvfh-run.c`, rejected nested math or mixed precision. | Library promotion only handled float and updates assumed a half right operand. | Widen the returned half through F4 to the requested precision. Use Sema's computation type for the update, evaluate the destination once and narrow at the store. |
| After admission, initializing a local from a half call failed on LP64D. | The initializer passed an F8 ABI carrier directly to a two-byte store. | Reuse the assignment payload extractor. The trace shows `F8COMMA → U8TAS → U4U8CVT → U2STID`. |
| The LP64D midpoint control exited 1 despite correct `F8F4CVT` WHIRL. | RV64 inferred the source precision from the eight-byte dedicated return register holding a single. | Pass WHIRL's descriptor through the existing typed expansion hook. Replaying the same image changed `fsgnj.d` to `fcvt.d.s` and the QEMU exit to 0. |
| Three upstream mains omit a return. A freestanding replay after the compiler fixes gave five nonzero Open64 exits out of six. GCC gave six zero exits. | Freestanding C lacks the hosted guarantee that reaching the end of main returns zero. Hosted Clang also found the worker's libc header. | Compile the 15 upstream mains in hosted mode. Give Open64 the target-width typedefs for the test header. Retain the freestanding entry point and check each returned status. |

**Shared CG and SimpLight.** The backend driver calls `CG_Generate_Code`,
`Convert_WHIRL_To_OPs`, `Expand_Expr`, `Exp_OP` and `Expand_OP`.
`SL/expand.cxx` and `MIPS/expand.cxx` already implement the five-argument
`Expand_Float_To_Float`. Use that interface in shared dispatch and
`RISCV/exp_fp.cxx`. IA-64 delegates to its existing normalization helper.
SimpLight has no RV64-specific Clang half checker or NaN-boxing rule.
Its counterparts for calls, arithmetic and storage are `Exp_Call`,
`Expand_Flop` and `Expand_Store`. Shared VHO, allocation, frame layout
and emission remain in place. No WHIRL format or dependency changed.

**Evidence.** 33 source paths have 32 distinct source hashes. The two
`cond_convert_int2float-rv32-{1,2}.c` files are identical. On each ABI
15 original mains and 18 kernel checks passed. The focused set also
includes eight former guard probes, one boundary control and two
expected errors per ABI. This gives 88/88 OpenCTI checks and 168/168
QEMU runs, including the GCC reference executables.

The complete scalar run peaked at 12 concurrent cases. OpenCTI passed
240 LP64 and 297 LP64D checks, including 22 expected rejections.
QEMU passed 460 LP64 and 503 LP64D executions, including two separate
register-bank callers and four storage controls. All 431 previous
positive checks retained identical instruction and relocation dumps.
All 709 retained qualification images reopened with `ir_b2a -st -src`.

The 196-input LP64D frontend screen moved from 151 to 184 mapped
inputs. The other 12 require `math.h`. Vector profiles, RV32 behavior,
optimization scans and the full campaign remain outside this result.
See `before-after.csv`, `opencti-all.csv`, `qemu-all.csv` and `comparisons/`
under `artifacts/review/riscv/shared-cg/rv64-half-values-o0/sha256-9ec0ea0017078f83f4e4adbf1e6fa93a5c0c8d32536630d076b05727703d4810`.

## RV64 scalar binary16 programs using `math.h` at `-O0`

The 12 remaining inputs in the 196-source LP64D screen share a header
search failure. They comprise two pairwise and eight conditional min/max
programs, one reduction and one integer-to-half conversion. Run their
unmodified C sources and original mains on scalar RV64GC for both ABIs.

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| All 12 inputs stopped before WHIRL with a missing `math.h`. The driver instead reached a host header and failed on a nested `bits` include. | The Clang resource headers lacked the target C library headers. The GCC 14.3 reference sysroot also lacked the LP64 glibc stubs. | Generate `math.h` and `stdint.h` with LLVM libc 23.1.7 and supply the directory to these OpenCTI cases with `-I`. Check both compilers' `-H` traces. Open64 uses LLVM's integer definitions and the GCC reference retains its private `stdint-gcc.h`. |
| Generating every math declaration exposed an unused `cbrtf16` prototype that the frontend rejected. | The unrestricted generator included half math functions outside LLVM libc's Linux RISC-V entry-point list. | Use that list with LLVM's header generator in `prepare-llvm-headers.cmake`. This leaves the frontend checks intact and makes no claim about calls to `cbrtf16`. |
| Three mains require an external `nan` call at link time. | The freestanding test link has no target libm. The programs only need a quiet NaN. | Compile a test-only callee with Clang against LLVM's prototype for these three links. Run the original checks and the independent min/max bit-pattern checks. NaN payload selection and libm exceptions remain untested. |
| Three LP64 pilot checks expected an `F4CONST` argument for infinity. | The check assumed LP64D's floating argument convention on both ABIs. | Check both signs at `__truncsfhf2`. LP64 passes `0x7f800000` and `0xff800000` as `U4PARM` low words. LP64D uses `F4CONST` and `F4PARM`. Both execute correctly. |

Shared CG already handles these operations. The common dispatcher in
`cgexp.cxx` calls `Expand_Min` and `Expand_Max`. RV64 uses `Expand_Flop`
and `fmin.s` or `fmax.s`. The SimpLight hooks in `SL/expand.cxx`
handle integers and reject floating operands. MIPS also handles floating
inputs. The call and store counterparts are `SL/exp_branch.cxx::Exp_Call`
and `SL/exp_loadstore.cxx::Expand_Store`. Header preparation belongs to
the test environment. No compiler, ABI or library dependency changed.

All 24 new checks passed, with 48 QEMU executions of separate Open64 and
GCC builds. These are included in the full scalar results below.

| RV64GC profile | OpenCTI passes | Expected rejections included | QEMU passes |
| --- | ---: | ---: | ---: |
| LP64 | 252/252 | 11 | 484/484 |
| LP64D | 309/309 | 11 | 527/527 |
| Total | 561/561 | 22 | 1011/1011 |

The run reached 12 concurrent checks. All 515 previous positive cases
retained identical disassembly and relocations. All 745 qualification
images reopened with `ir_b2a -st -src`. The LP64D frontend screen
advanced from 184 to 196 mapped inputs. Vector profiles, optimizer
scans and the full 4,059-case campaign remain outside this result.
See `before-after.csv`, `opencti-all.csv`, `qemu-all.csv` and
`call-path.md` under
`artifacts/review/riscv/shared-cg/rv64-half-math-o0/sha256-1d0dbc854c543872fb1391101752448b58d649c1d9cc6f91dca71882e1e303d5`.

## RV64 frontend-only scalar cases from `491fa681eb` at `-O0`

Of 47 new admissions in that increment, 27 had execution coverage.
The other 20 now have independent OpenCTI records for LP64 and LP64D.
All 40 pairs already produced assembly at `95595a33b6`. This closes
a coverage gap. The compiler and the original GCC sources are unchanged.

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| Four conditional conversion sources had no runtime verdict. | They instantiate six kernels from two headers without a main. The false arm is an array in one signature and a value in the other. | Extend the existing GCC caller for all six half, float and double conversions. Check both outcomes, signed zeros, a NaN predicate, the smallest half subnormal, a guard element and direct double-to-half rounding. |
| Fourteen masked load/store programs lacked end-to-end checks. The first pilot then failed all 28 ABI checks on the 16-bit mask. | No runner checked the included loops. The pilot counted a `uint16_t` predicate as another binary16 input because both use `U2ILOAD`. | Run the original 76 calls in each main. Check source loads separately from the predicate in all four half kernels. For widths two through eight, verify the number of loads, additions and stores in the mapped loop and the scalar instructions. |
| `struct_vect_run-10.c` and `pr112694-1.c` had no evidence for data movement or in-place multiplication. | The screen stopped at frontend mapping, before the original mains could check their arrays. | Reuse hosted C semantics, the existing LLVM integer headers and the freestanding entry point. Run all 14 interleave/deinterleave loops and the 512-element in-place multiply. |

The normal pipeline uses shared VHO for conditional evaluation and
shared CG for expansion, allocation, frame layout and emission.
SimpLight and MIPS use `Expand_Load` and `Expand_Store` in
`exp_loadstore.cxx`, `Expand_Flop` and `Expand_Float_To_Float` in
`expand.cxx`, and `Exp_Call` in `exp_branch.cxx`. RV64 keeps its
existing scalar hooks and compiler-rt calls. No new target hook was
needed for the OpenCTI caller or checks.

| Scalar RV64GC | New checks | New QEMU runs | Total OpenCTI | Total QEMU |
| --- | ---: | ---: | ---: | ---: |
| LP64 | 20/20 | 40/40 | 272/272 | 524/524 |
| LP64D | 20/20 | 40/40 | 329/329 | 567/567 |
| Both | 40/40 | 80/80 | 601/601 | 1,091/1,091 |

Totals include 22 expected diagnostics and six additional QEMU controls.
The run reached 12 concurrent cases. All 539 earlier positive cases
retained identical disassembly and relocation dumps. All 785 qualification
images reopened with matching `ir_b2a -st -src` output. The LP64D frontend
screen still maps 196/196 inputs. This covers the identified 20 sources
on scalar RV64GC. Some mains have a GCC `optimize(1)` attribute. Both
compiler commands use `-O0`. Original RV32 and vector profiles, instruction
scans and the full 4,059-case campaign are outside this run.
See `before-after.csv`, `opencti-all.csv`, `qemu-all.csv` and
`call-path.md` under
`artifacts/review/riscv/shared-cg/rv64-scalar-coverage-o0/sha256-ac06c9fb99f2deb6e74816132dc334160050d3b0738b8787387e8c12656a7c59`.

## RV64 scalar binary16 rounding calls at `-O0`

Parent `30a6f457a7` failed all 30 upstream source and ABI pairs and
ten additional direct-call controls before producing WHIRL. GCC 14.3
emitted calls to the typed math symbols on RV64GC. The 15 original
sources have distinct hashes. Eight use variable bounds and seven use
fixed bounds. The five by-value probes are separate from the GCC index.

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| Thirteen GCC sources stop at an unknown `__builtin_lrintf16`, `__builtin_llrintf16`, `__builtin_lroundf16` or `__builtin_llroundf16` on both ABIs. | Clang lacks these builtin declarations. The mapper also expects a visible definition for an ordinary function taking a half and returning an integer. | Supply missing unary prototypes with the exact `long` or `long long` result. Admit only these checked fallback signatures without a body. Use the normal half parameter, signed `I8CALL` and full-width store or return. All 26 original checks and eight direct probes pass. |
| Two more sources reject `__builtin_nearbyintf16` on both ABIs. An explicit declaration alone leaves an unresolved `__builtin_` name. | The same missing Clang identity prevents the existing symbol builder from selecting the library name. | Share the five-signature check between admission and symbol creation. Use `nearbyintf16` with the existing half parameter and result carriers. All four original checks and both direct probes pass. |

The same call path handles both rows. LP64 uses `U4PARM` and LP64D
uses `F8PARM`. Shared `Handle_Call_Site` dispatches to `Exp_Call` in
`RISCV/exp_branch.cxx`, as in `SL/exp_branch.cxx` and
`MIPS/exp_branch.cxx`. Their `exp_loadstore.cxx` hooks handle typed
loads and stores. SimpLight has no separate Clang spelling rule.
Shared CG, allocation, layout, emission and ABI tables are unchanged.

| Scalar RV64GC | New checks | New QEMU runs | Total OpenCTI | Total QEMU |
| --- | ---: | ---: | ---: | ---: |
| LP64 | 20/20 | 40/40 | 292/292 | 564/564 |
| LP64D | 20/20 | 40/40 | 349/349 | 607/607 |
| Both | 40/40 | 80/80 | 641/641 | 1,171/1,171 |

The totals include 22 expected diagnostics. The run reached 12 concurrent
checks. All 579 earlier positive cases have unchanged disassembly and
relocations. The separate frontend screen maps 196/196. All 837 images
reopened with matching `ir_b2a -st -src` dumps, including 12 comparison
images. The explicit prototype control changes only the symbol spelling,
its printed layout and the ten bytes occupied by the prefix. Native
rounding and ordinary integer controls have empty diffs.

GCC and Open64 objects call the same Clang-built test functions under
five rounding modes. Application links require the corresponding math
symbols. Libm exception flags and invalid integer conversions are outside
these checks. Four filenames containing `rv32` use the scalar RV64GC
profile here. Vector work and the full campaign remain deferred.
See `before-after.csv`, `call-path.md`, `opencti-all.csv`, `qemu-all.csv`
and `contrasts/lp64d/prototype/prototype.before-after.diff` under
`artifacts/review/riscv/shared-cg/rv64-half-rounding-calls-o0/sha256-760ac3f739c82c51ea8916c1efca84aebad23b4d1cc21fe90f121332f8eb1b60`.

## RV64 scalar count trailing zeros without Zbb at `-O0`

The campaign recorded a timeout for `rvv/autovec/unop/popcount.c`.
On parent `f52e368462`, the scalar RV64GC replay reached a specific
diagnostic. The full source, 64 individually compiled `DEFCTZ32` kernels
and one side-effect control reproduced it on both ABIs. GCC 14.3
compiled all 132 with calls to `__ctzdi2`. The 64 kernels cover every
ordered source and destination pair of signed and unsigned 8-, 16-,
32- and 64-bit integers. Only the full source enters the upstream index.

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| All 64 word-count loops and the full program stop at `RV64 count-trailing-zeros requires Zbb` on LP64 and LP64D. | The intrinsic table retained `INTRN_CTZ` for CG unconditionally. Shared call discovery and expression lowering both skipped the target query. RV64GC has neither `ctzw` nor `ctz`. | Both shared callers now use the target's effective decision. RV64 checks the selected ISA. For a non-native count, shared lowering widens the by-value operand after the C word conversion and uses the existing `INTRN_CTZ64` runtime entry. The result remains I4. |
| A word and an XLEN count of post-incremented operands also failed in one expression. | The same intrinsic serves both widths. Narrowing the XLEN value or evaluating either operand twice would change the result or its side effects. | Preserve the XLEN operand and pass each argument once through ordinary call lowering. The control checks the sum of 31 and 63 and both updates. Two separate Zbb controls still emit native `ctzw` and `ctz`. |

SimpLight and MIPS return the table default from `Targ_CG_Intrinsic_Op`
in `be/com/{SL,MIPS}/betarget.cxx`, as do five other targets. Their
previous decisions are unchanged by inspection. Shared call lowering
uses `Handle_Call_Site` and the existing `Exp_Call` in each target's
`exp_branch.cxx`. There is no new expander or host runtime dependency.
The scalar tests link LLVM compiler-rt for the target.

| ABI | New OpenCTI | New QEMU | Total OpenCTI including Zbb | Total QEMU including Zbb |
| --- | ---: | ---: | ---: | ---: |
| LP64 | 66/66 | 132/132 | 359/359 | 697/697 |
| LP64D | 66/66 | 132/132 | 416/416 | 740/740 |
| Both | 132/132 | 264/264 | 775/775 | 1,437/1,437 |

The totals include 22 expected diagnostics and the two native controls.
The run reached 12 concurrent OpenCTI cases. All 196 frontend inputs
mapped and 1,095 images reopened with matching `ir_b2a -st -src` dumps.
Of 619 prior positives, 617 had identical disassembly and relocations.
For `struct_vect_run-10` on both ABIs, 336 section offsets changed.
ELF symbol checks confirmed identical instructions, referenced objects
and offsets within them. Both programs passed QEMU.

The full 769-function program calls CTZ on zero for some elements.
Its exit status does not define that result. The separate shift-based
oracle uses only nonzero converted inputs and checks store guards.
This is one upstream scalar replay. The original RVV profile, vector
scans, higher optimization levels and full campaign remain deferred.
See `before-after.csv`, `call-path.md`, `opencti-all.csv`, `qemu-all.csv`,
`layout.csv` and `checkpoint/lp64d/ctz.before-after.diff` under
`artifacts/review/riscv/shared-cg/rv64-ctz-runtime-o0/sha256-b897d6356ffd92d78371d31c69db005ae35771e3ff8619081ca7b86d17955f36`.

## RV64 scalar binary16 pointer loads and stores at `-O0`

On parent `4884ef0294`, GCC 14.3 compiled all 86 case and ABI
combinations. Open64 rejected them before publishing mapped WHIRL.
Three source files come from GCC's `gather-scatter` directory. The
32- and 64-bit compile fixtures share the C body. Here both use
RV64GC. The run fixture calls the 64-bit kernels from its own main.
The other 40 cases are independent tests of eight address forms
with assignment, addition, subtraction, multiplication and division.

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| `gather_load_32-11.c`, `gather_load_64-11.c` and `gather_load_run-11.c` reject `_Float16 *restrict *src`. Even an empty function taking `_Float16 **p` fails. | The RV64 frontend recognized direct half pointer parameters. Traversal of nested pointers and local pointer arrays reached the general rejection of a scalar half type. | Recognize the scalar pointee during pointer type traversal inside admitted bodies. Continue checking the enclosing declaration, bounds and initializer. Pointer parameters keep their ordinary ABI. |
| `*p` works, but `*(p + 1)`, `*rows[i]`, `rows[i][j]` and local aliases fail as half sources or destinations. | The storage validator required the address expression to read an incoming parameter directly. A pointer loaded from a table or produced by arithmetic fails that test. | Validate the type and child expressions of the pointer, then reuse ordinary dereference and subscript mapping. Existing update lowering saves the destination once. The post-increment control checks both final indices and guarded storage. |

Only `mapclang` changed among the 25 pinned components. The frontend
uses the existing scalar mapper and shared CG. SimpLight has no RV64
half admission check. The common `Handle_ILOAD` and `Handle_ISTORE`
path reaches `Expand_Load` and `Expand_Store` in each target's
`exp_loadstore.cxx`, including SL, MIPS and RISCV. No target hook,
binary WHIRL, ABI or optimization policy changed.

| ABI | New OpenCTI | New QEMU | Total OpenCTI | Total QEMU |
| --- | ---: | ---: | ---: | ---: |
| LP64 | 43/43 | 86/86 | 402/402 | 783/783 |
| LP64D | 43/43 | 86/86 | 459/459 | 826/826 |
| Both | 86/86 | 172/172 | 861/861 | 1,609/1,609 |

The totals include 22 expected diagnostics and two native Zbb controls.
The run reached 12 concurrent cases. All 196 frontend inputs mapped.
All 1,394 images reopened with matching `ir_b2a -st -src` dumps.
Of 751 earlier disassemblies, 749 matched exactly. Both ABIs of
`struct_vect_run-10` changed section offsets. All 336 checked
references still select the same symbols, sizes and in-object offsets.
The reduced address-of-parameter, consumed update and variable-bound
row controls remain rejected. The supplemental LP64D scalar compilation
screen improved from 154 to 157 of 168 files. The 11 remaining first
diagnostics concern call ABI (7), intrinsic selection (2), atomic half
update (1) and `__builtin_exit` (1). Some source directives require
other profiles. These results apply to the scalar screen only.

The full campaign, original RV32 options, vector ISA and vectorization
scans remain outside this run. See `scalar-screen.csv`, `before-after.csv`,
`call-path.md`, `opencti-all.csv` and `qemu-all.csv` under
`artifacts/review/riscv/shared-cg/rv64-half-indirection-o0/sha256-d53bd2695280570bd7c046e0c076f552772984eda12c380079ea99def6a26e41`.

## RV64 scalar record arguments and hidden results at `-O0`

On `e616066c24`, all seven sources failed in the RV64 signature checks
on both LP64 and LP64D. GCC 14.3 compiled every combination. These are
scalar RV64GC checks of the original C sources. Four upstream tests
select RV32 and the other three skip `-O0`. Their original optimization,
diagnostic and extension-specific scans are outside this result.

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| `flattened-struct-abi-1.c` and `-2.c` rejected two-field arguments. Forwarding also failed after local layout raised the home alignment. | Classification covered integer records and one real field. Zero-width bit-fields and a stronger local alignment obscured the actual pair. | Inspect the field offsets. Reserve both LP64D pieces together in field order, using FP plus integer or two FP registers. Use integer transport on LP64 or when either bank cannot fit the pair. |
| `pr116720.c` rejected a three-byte record. | The old integer transfer required a one-, two-, four- or eight-byte piece. A four-byte access would touch a neighboring byte. | Let shared formal and actual lowering transfer exactly the remaining bytes in target byte order. A separate three-byte control observes every byte. |
| `bug-8.c` rejected a union passed to a callback. | The struct filter rejected unions before integer classification. | Pass the union's object representation in the integer convention on both ABIs. Check both branches with a GCC peer. |
| `pr98777.c` rejected a call without a prototype and 21 large record arguments. | The guard allowed no such actuals and the outgoing walk lacked independent by-value copies. | Admit this direct-call form when all actuals are indirect by-value records. Reuse the shared temporary and address path before assigning eight registers and 13 stack slots. A GCC callee checks both ends of each 192-byte copy and changes the copies while the caller checks the originals. |
| `zero-extend-4.c` and `zcmp_push_fpr.c` rejected large results. | The hidden-address rule allowed only a particular three-word layout. | Use the target return descriptor and shared hidden first argument for supported records wider than two XLENs. A returning control checks the 44-byte buffer and the following scalar argument. |
| After enabling the record transfers, `zcmp_push_fpr.c` emitted `jal x1,unwind_init`. | The frontend treated a request to save registers as an external function call. | Represent the request with a side-effecting intrinsic. Reuse the shared asm clobber save list and normal frame generation. Verify one save and restore per applicable register even for repeated requests. |

The 20 new OpenCTI checks passed, covering the seven GCC sources and
three controls on each ABI. The 32 QEMU runs paired each defined case
with a GCC reference. The original `zero-extend-4.c` loops forever.
The original `zcmp_push_fpr.c` uses uninitialized storage. These two
stop at assembly and object checks on each ABI.

The parallel scalar run passed all 881 OpenCTI checks (412 LP64,
469 LP64D), including 22 expected rejections. All 1,641 QEMU
executions passed (799 LP64, 842 LP64D), including six independent
storage and argument-bank controls. The two Zbb checks were rerun
with the local collector hook after a staging error before enumeration.
Of 837 prior positive indexed and rounding disassemblies, 835 matched
exactly. The remaining two, `struct_vect_run-10` on each ABI, differed
only in section-relative addresses. Both ELF symbol tables resolved
all 336 changed references to the same objects and field offsets.

The separate LP64D compilation screen improved from 157 to 164 of
168. The four remaining first diagnostics concern atomic binary16
post-increment, two intrinsic selections and `__builtin_exit`.
No vector feature, native Zcmp encoding, exception unwinding or
general inbound large-record support is claimed.

SimpLight uses the same return and structure location interfaces in
`common/com/SL/targ_sim.cxx`, shared formal and actual lowering and
the CG callee-save machinery. LP64D register choices belong to the
RISC-V ABI. The existing RV64 admission checks have no SL equivalent.
See `call-path.md`, `lowering.csv`, `scalar-screen.csv`, `opencti-all.csv`
and `qemu-all.csv` under
`artifacts/review/riscv/shared-cg/rv64-scalar-record-abi-o0/sha256-363d69e6ba3dd355541d01d2ea3e08090d4ca34ef5d2301edaf0b5c3f3d7e8b8`.

## RV64 scalar operations and source profiles at `-O0`

The remaining four sources in the 168-source screen failed on both
ABIs at `b52e92a147`. GCC 14.3 compiled all eight combinations. The
screen uses the original C inputs with RV64GC and `-O0`. The upstream
optimization and instruction scans use different options.

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| `pr116308.c` rejected the named `_Atomic _Float16` local and its postfix increment. | The half checker had no atomic update form. An integer fetch-add would add to the encoded bits. | Admit named C atomic halves without initializers and their unary updates. Load once, widen, add or subtract one, narrow and compare-exchange the two-byte representation. Retry with the observed bits. Prefix yields the new value and postfix the successful old value. Share the ordered CAS builder with explicit failure writeback. |
| `xtheadbb-ff1.c` stopped at intrinsic expansion. | The frontend uses `CLZ32` even for the 64-bit `clzl` operand. The RV64GC hook left the operation for a missing native expansion. | Use the existing common zero-count lowering and the by-value operand width. Left-align narrow CLZ inputs in 64 bits, then call `__clzdi2`. Keep native Zbb CTZ selection. |
| `xtheadbb-rev.c` rejected both byte swaps. | The native intrinsic entries lacked runtime names and the 64-bit result was described as U4. | Supply `__bswapsi2` and `__bswapdi2`, preserve the U8 result and use ordinary shared call lowering. Link the tests with LLVM compiler-rt. |
| `zba-shNadd-10.c` rejected `__builtin_exit(0)`. | Clang lacked this GCC spelling. An implicit call would name the wrong external function. | Supply a typed non-returning declaration when absent. Bind the matching C prototype to `exit` and retain the normal call and its status argument. |
| Strict WHIRL verification rejected the same source's bit-field store. | The verifier compared the BS access marker to the underlying U4 storage type before shared bit-field lowering. | Require a resolved, nonempty integer bit-field for BS. Both ABIs accept the original image and reject a deliberately malformed BS store to plain U4. |

OpenCTI passed 895 checks (419 LP64, 476 LP64D), including 22 expected
diagnostics. The 1,665 QEMU executions passed (811 LP64, 854 LP64D).
The 14 new checks account for 24 executions. `pr116308.c` reads an
uninitialized local and stops at object inspection. Defined atomic peers
exercise opposite lanes, signed zero, a rounding tie, both update forms,
a forced compare-exchange retry and explicit failure writeback. The
tests assume default floating-point behavior. Exception flags after
a failed attempt remain unqualified.

The separate LP64D screen improved from 164 to 168 sources emitting
assembly. LP64 also emitted 168. LLVM assembled 166 per ABI for RV64GC.
`gather_load_run-12.c` and `strided_load_run-1.c` contain literal
`vsetivli` inline assembly. Both stay deferred with vectors.

### Separate 29-case OpenCTI handoff from the PR 314 merge

All 29 packet digests matched. The qualification checks include
expected diagnostics. They are separate from the 895 checks above.

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| Two original sources failed in the older screen. | Atomic half updates and the missing exit spelling. | The unchanged `pr116308.c` and `zba-shNadd-10.c` now produce RV64GC objects. |
| Twenty A.6 and Ztso inputs failed at the second argument of `__atomic_add_fetch`. | The input passes a pointer for an integer value. GCC silently accepts it and Clang rejects it by default. | Preserve the diagnostic. All 20 typed controls and all 20 originals with explicit `-Wf,-Wno-error=int-conversion` produce word AMO or subword LR/SC operations. This checks RV64GC, without claiming Ztso scans. |
| `predef-6.c` sees medlow and three cache tests reject builtins. | The projection omits PIC or selects the wrong ISA and ABI. | Restoring `-fpic` or the requested Zicbom, Zicbop and Zicboz extension with LP64 produces four objects. Check the cache instruction counts. |
| `pr114639-{1,2}.c` reject implicit parameter types. | GNU89 exposes a separate missing `__builtin_apply` mapping. The second source also requests unsupported RV64IMAC. | Open. Both request `-O3`. A correct implementation must forward the captured stack and register arguments. No substitution with an ordinary call. |
| `zbkb64.c` rejects the pack builtins. | Plain RV64GC lacks Zbkb and the driver does not admit the requested extension. | Open. The source requests `-O2` with RV64GC_Zbkb and LP64. GCC 14.3 emits `pack`, `packh` and `packw` on that ISA at `-O0`. |

SimpLight and MIPS use the same WHIRL lowerer, verifier and intrinsic
dispatch. Their `expand.cxx` hooks do not supply these binary16
operations. The RV64 changes reuse the installed subword CAS and
normal call, allocation and emission path. See `call-path.md`,
`lowering.csv`, `scalar-screen.csv`, `screen-objects.log`, `review-29.csv`,
`opencti-all.csv` and `qemu-all.csv` under
`artifacts/review/riscv/shared-cg/rv64-scalar-ops-o0/sha256-daec5c59536cb70d2d9b831852aadeb49ec5b5727dbe1b3628bd07b0c8db230f`.

## RV64 GNU scalar compatibility and extension profiles at `-O0`

The OpenCTI PR 314 P1/P2 handoff contained 29 scalar candidates. The
older projection used RV64GC/LP64D and omitted several source flags.
GCC 14.3 served as the independent reference on the original sources
and corrected profiles. The 23 previously unresolved or diagnostic
cases and four profile-qualified cases now emit RV64 objects. The
two earlier recovered sources (`pr116308.c` and `zba-shNadd-10.c`)
remain covered in the scalar indexed unit.

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| Twenty A.6 and Ztso atomic fixtures diagnosed a pointer passed as an integer operand. | Clang's int-conversion warning group was an error by default; GCC accepts the source. Shared atomics already accept the resulting integer bits and memory order. | The shared Clang frontend defaults to `-Wno-error=int-conversion` before user options. The original sources compile with warnings on LP64 and LP64D. Explicit `-Wf,-Werror=int-conversion` still rejects each source. QEMU checks truncation, signed wrap and adjacent lanes. Check all five ordering suffixes. |
| Ten Ztso fixtures originally ran in an RV64GC projection. | The driver omitted or rejected the Ztso ISA spelling. | Carry `rv64gc_ztso` through the frontend/backend target tuple. Existing conservative A-extension ordering is valid for the stronger memory model. QEMU 7.2 executes the AMO/LR-SC instructions but exposes no Ztso property. |
| `pr114639-1.c` and `pr114639-2.c` rejected GNU `__builtin_apply` after GNU89 was restored. | Clang has no mapping for the captured argument-block builtin. Its stack byte count and the two register banks have distinct ABI ownership. | Build the argument block application with the existing WHIRL ALLOCA/DEALLOCA, MLOAD/MSTORE and typed indirect-call lowering. Copy the requested stack bytes and forward the integer and LP64D FP banks through the shared parameter classifier. Snapshot the return banks in an automatic capsule. GCC supplies the independent argument capture and caller. |
| `pr114639-2.c` also rejected RV64IMAC/LP64. | Target admission required F/D for the LP64 mapper and omitted the IMAC profile. | Add the exact IMAC driver and frontend tuple. The base IMA generated instruction subset suffices for CG; the assembler owns compression. Keep unsupported floating operations diagnosed. |
| `zbkb64.c` rejected the three pack builtins. | The requested extension, instruction descriptions and typed builtin mapping were absent. | Admit RV64GC_Zbkb, append pack/packh/packw TOP and intrinsic IDs, use shared WN-to-OP dispatch and standard generated operand, packer, print, bundle and processor tables. The LP64 and LP64D QEMU peers verify concatenation and packw sign extension. |
| `predef-6.c` and the three cache-management fixtures failed the RV64GC projection. | The original PIC flag or ISA extension and LP64 ABI were missing from the saved recipe. | Reverify the PIC source with `-fpic`/LP64D through QEMU. Compile Zicbom, Zicbop and Zicboz on their required LP64 profiles and verify exact cache instruction counts. Their original invalid addresses require compile-only validation. |

The certified regression gate passed 945 OpenCTI checks (445 LP64,
500 LP64D) and 1,755 QEMU executions (855 LP64, 900 LP64D).
Four direct frontend ABI checks also passed. All 29 original input hashes
matched the OpenCTI handoff.

The dedicated `RISCV64ScalarLegacy` unit passed 50 OpenCTI checks,
including 40 atomic source/ABI combinations with strict error controls
inside each check. All 90 execution receipts passed. The two GNU89
upstream apply fixtures and three cache fixtures are compile-only.
The apply execution controls exercise GCC-created argument capsules,
eight integer registers, eight LP64D FP registers, two stack words,
zero stack bytes, both register return banks and repeated calls.
The builtin consumes an existing argument record; Open64's own
`__builtin_apply_args` and `__builtin_return` remain separate features.

SimpLight and MIPS supply the structural APPLY/RETURN dispatch and
use shared ALLOCA, MSTORE and ordinary calls. Here the existing shared
parameter lowering owns register assignment instead of target-specific
register restoration at the call boundary. SL's old GNU frontend
diagnoses its APPLY family. Zbkb follows the generated target hooks
used by the other targets. The diagnostic default belongs to the
shared Clang frontend; it introduces no new atomic backend path.

The original source directives for the two GNU89 apply cases select
`-O3` and for Zbkb select `-O2`. This run validates the source semantics
at `-O0`. Optimized scans and all vector features remain deferred.
See `opencti-all.csv`, `qemu-all.csv`, `strict-atomic.csv`, `lowering.csv`
and `call-path.md` under
`artifacts/review/riscv/shared-cg/rv64-scalar-legacy-o0/sha256-0c182417e87c16a2d172af08242bca1f14a12ba176673529654fc9ae0d1a44d3`.

## RV64 asm operand diagnostic at `-O0`

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| `pr106544.c` compiled even though the extended asm template uses an invalid `%A0` operand modifier. | The shared formatter validated operand index zero but left the RV64 modifier unresolved. The assembler ignored it as part of a comment. | Keep shared operand substitution and use the existing RV64 postprocessing hook to reject unresolved references at the asm source line. The hook still unescapes `%%A0` as literal comment text. SimpLight reaches the same hook and has no target postprocessing for this syntax. |

The RV64GC/LP64D `-O0` replay of the original `pr106544.c` reports
`invalid 'asm': invalid operand reference` at line 5 and exits with
status 2. The OpenCTI expected-error case checks the diagnostic and
confirms the invalid asm line is absent from the assembly prefix.
The scalar QEMU check passes with ordinary operands and an escaped
`%%A0` in the same template.

### RV64 driver profiles and diagnostic qualification at `-O0`

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| The normal driver selected `-march=rv64gcv`, but Clang received the scalar G/C features only. | The driver formed the backend RV64GCV/LP64D tuple without enabling V in the frontend phase arguments. | Forward Clang's `+v` for the existing RV64GCV profile. The native driver check verifies both phases and a compiled scalar control checks `__riscv_vector`. |
| Twenty saved atomic recipes passed GCC and failed Clang on their value argument. | The fixtures pass a pointer to the builtin's integer value parameter. Correctly typed atomics already reach shared lowering. | OpenCTI checks the original error, the equivalent typed integer case, and the original with explicit `-Wf,-Wno-error=int-conversion`. The typed and explicitly opted-in cases assemble with their expected word AMO or subword LR/SC operations under RV64GC at `-O0`. |
| Four malformed target-attribute fixtures appeared as compile failures. | The saved compile-only verdict does not check the intentional diagnostic at the invalid declaration. | Score the non-string argument and duplicate `arch`, `cpu`, and `tune` diagnostics in OpenCTI under RV64GC/LP64 at `-O0`. |

The 24 qualification checks passed. The atomic results concern the
RV64GC `-O0` projection. Word fixtures with explicit `-O3` and fixtures
that request Ztso retain their original profile requirements. With V
forwarded and freestanding headers, the saved vector ABI source reaches
the scalable WHIRL admission diagnostic. Its specific unprototyped
vector-call diagnostic requires an admitted vector representation.

### RV64 Zbb count trailing zeros at `-O0`

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| The saved `pr106888.c` reached WHIRL as `CTZ` and stopped in RV64 intrinsic expansion. The driver also rejected the fixture's declared `rv64gc_zbb` profile. | Clang had a mapping for the builtin, but the generated RV64 ISA had no Zbb subset and the target hook had no width-specific selection. | Pass Zbb through the ordinary driver target tuple and Clang feature arguments. Generate `ctzw` and `ctz` using the standard operand, packer, and printer tables. Select the appropriate instruction from the shared intrinsic operand type. |

The original source assembles at `-O0` with one `ctzw` on RV64GC/Zbb
and LP64. Its mask remains in the unoptimized result. The two OpenCTI
ABI controls verify both widths in WHIRL and assembly and run the
resulting ELF under QEMU. The selected input bits distinguish 31 for
the word case from 40 for the XLEN case.

### RV64 floating-point inline asm and frontend diagnostics at `-O0`

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| The RV64 projection of `spill-12.c` rejected a floating-point asm output and could print a corrupt constraint spelling. | The mapper accepted integer register constraints only. Clang 23 returns a temporary string for the constraint, while validation kept a non-owning view into it. The RV64 asm TN hook also had no F4/F8 register case. | Keep the constraint spelling alive and admit scalar `f` operands. Select an FP TN in the existing target asm operand hook, following SimpLight. Shared WHIRL mapping, tying, allocation and assembly substitution handle the rest. |
| The compile screen treated three RV64 crypto operand tests and a malformed vector calling-convention attribute as failures. | The screen counted rejection as failure without checking the intended semantic diagnostic. | OpenCTI checked required constant arguments, both immediate-range endpoints, and the invalid vector attribute under the corresponding Clang frontend profiles. These checks stop at the diagnostic boundary. |
| The GNU89 fixtures appeared to fail on implicit `int`. | The compile-only projection omitted the C dialect option. | Verify an implicit-`int` K&R control under explicit `-std=gnu89` through assembly and check its modern-dialect rejection. With GNU89, `pr114639-1.c` proceeds to the unsupported `__builtin_apply` extension. |

The scalar QEMU control passes with a single-precision early-clobber
output and a double-precision tied output. The original `spill-12.c`
assembles when projected to RV64GCV/LP64D at `-O0`. Its GCC test
oracle requires RV32GCV/ILP32, save/restore helpers, and `-O3`.

### RV64 LP64 floating-point register transfers at `-O0`

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| Both native GCC interoperability checks aborted during LP64 assembly emission for a function returning `double a + b`. Passing a computed `float` in the integer argument bank also required a 32-bit payload in an XLEN register. | Shared ABI lowering assigned the integer argument and result registers correctly. RV64 handed the return TN directly to an F/D instruction, and TAS selection rejected an F4 payload destined for an XLEN GPR. | Use the existing RV64 `Expand_Flop` hook to move payloads between integer and FP banks around native arithmetic and to keep comparisons' integer results. Select `fmv.x.w` for an F4 argument to an XLEN register. The shared call classifier, return lowering, register allocator and emitter are reused. |

Both `Regression/RISCV64LP64` interoperability directions pass under
QEMU with GCC 14.3. The generated LP64 assembly uses an FPR destination
for `fadd.d` and `fmul.s` and then transfers the result to `a0`. The
work uses the normal Clang-to-WHIRL path and shared backend.

The seven original compile-screen call ABI cases each require RV32, skip
`-O0`, or request a distinct Zcmp `-Os` profile. The LP64 interoperability
tests qualify the scalar ABI bug found during the follow-up.

### Deferred RV64 vector work and open legacy builtins

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| Six RVV shuffle entries reject GCC's runtime-mask `__builtin_shuffle`. | Clang does not recognize that spelling. Its indexed `__builtin_shufflevector` reaches the separate RV64 fixed-size WHIRL type rejection. The existing mapper's constant shuffle path also needs a backend implementation. | Deferred. Establish fixed-vector type and call support, then lower runtime mask indices modulo the number of elements in the concatenated input vectors. `perm_run-7.c` is the original `-O0` runtime case. |
| The original GNU89 `pr114639-1.c` still rejects `__builtin_apply` after dialect selection. | ABI capture and reapplication are separate from K&R argument syntax. This builtin has no Clang mapping in the tested frontend. | Pending. Its original run explicitly selects GNU89 and `-O3`. |
| `abi-call-error-1.c` stops before the expected vector call rejection. | The Clang mapper diagnoses scalable vector representation before lowering of the unprototyped call. | Deferred with scalable RVV. Recheck the precise diagnostic once vector types can reach the call boundary. |

### RV32 CORE-V reference qualification

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| The frozen RV64GC/LP64D screen reports 183 CORE-V builtin failures. | All 183 fixtures declare RV32I and ILP32. The frozen GCC 13.3.0 attempts warn about implicit builtin declarations. A raw pass under that projection can contain an external call instead of a CORE-V instruction. | Preserve the frozen comparison and qualify the original sources under their declared RV32/ILP32 options in the separate OpenCTI GCC 14.3 reference group. Treat these fixtures as outside the RV64 correctness gate. |
| The original profiles cannot reach clang2whirl through the current RV64 driver. | Open64 rejects RV32 and ILP32. Under the original profiles, the checked Clang 23.1.7 frontend also rejects one representative builtin per CORE-V family, while its integrated assembler encodes all four representative GCC outputs as RV32 ELF. | Establish RV32I/ILP32 through the shared driver, mapped WHIRL, ABI, and CG first. Then implement scalar XCValu and XCVmac through target builtin and instruction hooks. Qualify XCVelw's event-load semantics separately. The 161 XCVsimd fixtures remain deferred for Open64 implementation. |

GCC checks use each saved source and its declared ISA and ABI at `-O0`.
GCC's freestanding header supplies `stdint.h` where needed because the
local hosted sysroot is LP64D. 183 of 183 OpenCTI reference cases passed,
including 545 assembly scans, 52 expected errors and 12 expected warnings.
The four family representatives also assembled with LLVM as RISC-V ELF32.
The fixtures cover assembly and diagnostics. The pinned GCC assembler rejected the representative `cv.add.div2`
encoding, and LLVM produced and disassembled the RV32 ELF object.
[OpenHW extension definitions](https://github.com/openhwfoundation/cv32e40p/blob/master/docs/source/instruction_set_extensions.rst)
· [GCC CORE-V builtins](https://gcc.gnu.org/onlinedocs/gcc-14.2.0/gcc/CORE-V-Built-in-Functions.html)

### RV32 CORE-V scalar qualification of the PR #305 campaign

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| The frozen 4,059-case RV64 comparison at revision `b25dc1ece8` lists 193 CORE-V failures, including ten additional XCValu cases. | The source directives require RV32 and ILP32, but the recorded commands select RV64GC/LP64D. GCC 13.3.0 reported implicit builtin declaration warnings in the projected screen. | Apply the existing RV64 regression qualification to the exact retained source bytes and classify all 193 as out of profile. Preserve the frozen comparison. Route 32 upstream scalar fixtures to the native RV32 OpenCTI group. Keep the other 161 XCVsimd cases deferred. Removing this specific subset alone reduces the projected RV64 GCC-pass/Open64-fail count from 1,944 to 1,751. |
| Eight upstream warning cases, `cv-alu-fail-compile-{addn,addrn,addun,addurn,subn,subrn,subun,suburn}.c`, failed under the projected profile. | The builtin's shift argument is `unsigned char`. Conversion of the integer 65536 to that type produces zero before instruction selection. The RV64 projection rejects the extension before checking the conversion. | Enroll the exact sources with `rv32i_xcvalu/ilp32` at `-O0`. Require successful compilation, the original source-line conversion warning with both values and destination type, the corresponding intrinsic in mapped WHIRL, and GCC-matching CORE-V instruction form and zero immediate in ELF32 assembly. All eight pass. |
| `cv-alu-fail-compile-clip.c` and `cv-alu-fail-compile-clipu.c` failed in the RV64 projection. GCC's signed clip warning reports conversion to `int`, while Open64 reports conversion to `unsigned int`. | Both builtins consume 32-bit bounds. The source constant 4294967296 converts to zero, and the existing Open64 catalog declares the bound unsigned, consistent with the published GCC builtin interface. GCC 14.3.0's diagnostic for signed clip differs in destination signedness. | Enroll both original sources with their declared RV32 profile. Check the compiler-specific diagnostic types, original and converted values, and `cv.clip` or `cv.clipu` with immediate 1. A separate audit of 20 signed and unsigned clip functions matched GCC's immediate and register forms for zero, one, three, a non-power-of-two bound, the largest encodable bound, out-of-range bounds, -1, unsigned maximum, the wrapping constant, and a runtime bound. Both upstream cases pass. |
| Runtime certification of CORE-V custom instructions is still pending. | The installed QEMU 7.2.22 has returned SIGILL for `cv.elw` and `cv.sle` in retained probes. | Report scalar compile, diagnostic, WHIRL and ELF32 coverage separately. Execute the custom instructions on compatible hardware or a simulator when available. |

The new OpenCTI enrollment uses the existing `Regression/Open64/RISCV32CoreV`
group and original source SHA-256 values, with GCC 14.3.0 as the external
reference. On the verified PR #305 merged compiler, all **38 of 38** scalar
cases pass at `-O0` (32 upstream and six local controls). XCValu passes 12 of
12, XCVmac 19 of 19, and XCVelw 7 of 7. Seventeen successful compiles
match 136 CORE-V mnemonic/immediate occurrences, reopen mapped WHIRL with
`ir_b2a -st -src`, and assemble to ELF32 without unresolved builtin names.
Twenty-one cases produce expected rejections, including 52 source-level
error directives, and 22 source-level warning directives are checked.
The ten newly enrolled warning fixtures all pass. The freshly replayed
XCVelw QEMU probe again returned 132 (SIGILL) under QEMU 7.2.22.

This batch extends the test harness and coverage through the existing
shared compiler path. There is no SimpLight-specific implementation
counterpart for the GCC CORE-V conversion diagnostic oracle. SimpLight
continues to use the common WHIRL-to-OP/mandatory-allocation pipeline.

The per-case RV64 applicability overlay, exact OpenCTI enrollment and
results, source hashes, diagnostic logs, source-interleaved WHIRL, CG
traces, ELF32 objects and clip-bound audit are retained at
`artifacts/review/riscv/shared-cg/rv32-corev-scalar-qualification/sha256-dc3251c5995bb5a2d51b2b827c4da1e684786af74e9ea1947b851f13e56c7504`. The original 4,059-case campaign is retained independently.
Vector implementation remains deferred.


### RV32I/ILP32 shared scalar CG at `-O0`

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| The driver rejected `-march=rv32i -mabi=ilp32`, so a simple C or C++ source could not reach shared CG. | Driver option parsing, Clang target selection, target configuration, and the RISC-V mapped ELF check assumed LP64 widths. | Forward the RV32I/ILP32 tuple. Use Clang's ILP32 type model and the existing ELF32 mapped WHIRL writer. The reader recognizes ILP32 from the ELF class and rejects mismatched ISA/ABI pairs before mapping sections. SimpLight supplies the pointer-model counterpart in `common/com/SL/config_targ.cxx` and uses the same mapped writer. |
| Applying RV64 instruction and ABI defaults to ILP32 would allocate 64-bit GPRs, consume eight-byte argument slots, and select RV64-only word operations. | The generated register width was fixed for a register class, the register profile mask had eight bits, and several expansion hooks assumed XLEN=64. | Generate an RV32I base subset and a 32-bit register set with the shared generators. Initialize ILP32 through `TI_Initialize`, use four-byte ABI slots, and select native-width instructions in the RISC-V CG hooks. SimpLight uses the same ABI and subset generators, parameter-location APIs, and local allocation, with its own 32-bit expansion. |
| A global pointer initializer occupied four bytes in shared layout but used an eight-byte assembler directive and an `R_RISCV_64` relocation. | The target's `AS_ADDRESS` was fixed to the LP64 directive while shared `Write_Symbol` advanced by ILP32 pointer width. | Make the target directive follow the selected pointer width. Shared `Write_Symbol` retains ownership of initializer traversal, layout, and addends. The OpenCTI case requires `R_RISCV_32` for the pointer. SimpLight selects its corresponding `AS_ADDRESS` during target configuration. |
| RV32 PIC reached an assertion expanding a symbolic GP displacement in a non-leaf prologue. | The legacy shared entry sequence assumed that PIC required the procedure to initialize GP. RISC-V GOT references use PC-relative relocations. | Let the target decline the legacy GP prologue and retain the shared entry/exit, allocation, and frame path. The RV32 target loads the GOT entry with `lw` and pairs its low relocation with the high relocation. SimpLight retains the default GP setup in shared `calls.cxx`. |
| GCC emits `__mulsi3` for a variable integer multiply on RV32I. Open64 cannot yet lower that source operation on the base ISA. | The M extension is unavailable and the RV32 path lacks software-helper lowering for multiplication, division, and remainder. | The compiler diagnoses the pending feature before emitting a procedure. An OpenCTI case checks the GCC helper reference and Open64's diagnostic independently. SimpLight's existing divide-to-intrinsic path in `be/com/wn_lower.cxx` provides a reference for future runtime-helper lowering. |

All seven RV32 OpenCTI cases passed. The gate uses freestanding C and C++
at `-O0` with exceptions disabled. The default C++ exception mode reached
a separate `EH_Prune_Range_List` crash during bring-up. Four QEMU executions
cover GCC alone, Open64 calling GCC, GCC calling Open64, and GCC calling
PIC Open64 code. The C++ addition template exercises
signed and unsigned values, formal, local and global storage, narrow returns,
a ninth stack argument, an indirect call, and a void call. The existing
RV64 scalar semantics and unaligned load/store checks also pass. Aggregate
and multi-register values, floating-point software helpers, and C++ exception
handling need separate coverage. The scalar CORE-V extensions and all vector
features retain their existing scope.

### Scalar XCValu and XCVmac at `-O0`

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| The original CORE-V ISA switches stopped before the RV32 backend. | Only the base RV32I/ILP32 tuple was selectable. The frontend and target tables had no path for the two extension profiles. | Admit the two independent profiles and forward the selected feature to Clang. Reuse the existing ELF32 mapped WHIRL and the generated ILP32 register, instruction, and scheduling tables through `TI_Initialize`. SimpLight uses the same initialization and generated-table interfaces. |
| Some XCValu names were unknown, while redeclaring the recognized names conflicted with Clang's operand types. XCVmac names were also unknown. | Clang supplies only part of the XCValu builtin family and uses wider operands in some declarations. | Route the public spellings through private typed declarations with GCC-compatible ILP32 types. Use existing WHIRL intrinsic calls and typed `PARM` nodes. A disabled extension diagnoses its source calls. SimpLight provides the corresponding target intrinsic-mapping pattern. |
| Valid normalized MAC calls reached CG but tripped its immediate check. | Shared expansion materialized the constant into a register before the target hook received it. | Use the existing target immediate query to retain the last constant operand for normalization and clipping. XCValu can use a register form. XCVmac requires a five-bit constant and diagnoses out-of-range or variable operands. SimpLight also implements the target immediate query. |
| Normalized register ALU and accumulate instructions need their destination value as an input. | Encoding `rd` once does not by itself tell allocation that the old value is live. | Record the read side of `rd` on a tied result TN and use the generated same-result property for shared allocation and spilling. The assembly printer encodes the register once. SimpLight has the same result/operand property for its tied instructions. |
| The encoding audit found four discrepancies in sign- and zero-extension encodings. | An older CV32E40P manual assigned different function bits to the extend operations. | Use the current OpenHW encodings and independently check all 49 generated instruction forms against LLVM's integrated assembler. |
| Native execution of the extension instruction traps in the installed RV32 QEMU. | The local emulator has no CORE-V implementation for the tested opcode. | Retain the `SIGILL` probe separately from the compile, diagnostic, and encoding results. Continue native execution verification on a CORE-V-capable simulator or target. |

All 21 original scalar fixtures passed OpenCTI against GCC 14.3.0 with
their declared RV32/ILP32 profiles at `-O0`. Four compiled, with 108
matching instruction and immediate observations across their outputs.
Seventeen were expected rejections. The checks matched 52 error sites
and 12 warning sites by source location and diagnostic category.
Seven RV32I and three RV64 OpenCTI controls also passed. Packed SIMD
and XCVelw remain deferred.

Post-merge replay on RISC-V revision `6ccd2efce209` (PR #302) passed
all 21 scalar CORE-V OpenCTI cases at `-O0` against GCC 14.3.0. Four
compiled with 108 matching instruction and immediate observations.
Seventeen produced their expected rejections. The comparison matched 52
error sites and 12 warning sites. The merge and the compiler's tested
source commit have identical Git trees, and the replay verified the
compiler and reference tool digests before running. Both positive mapped
WHIRL fixtures reopened with byte-identical `ir_b2a -st -src` output.
The local QEMU probe still returned 132 (`SIGILL`) for `cv.sle`.
The earlier RV32I and RV64 control results are reported above.

### RV32I/ILP32 XCVelw event load at `-O0`

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| `cv-elw-elw-compile-1.c` stopped at the driver ISA check. Standalone Clang 23.1.7 accepted the target feature and diagnosed the GCC builtin as unknown. | The driver and generated target tables lacked an XCVelw subset, and the mapper had no declaration or address contract for the builtin. | Admit `rv32i_xcvelw` with ILP32 through the normal tuple and forward `+xcvelw`. Match GCC 14.3.0's `unsigned int (void *)` prototype and diagnose taking its address, a missing extension, and incompatible source types or ABI. |
| An event read must execute even if its value is discarded. Consecutive event reads and memory accesses to the addressed device must keep their effects. | The existing CORE-V ALU/MAC descriptors are pure register operations. A plain load would miss the Event Unit behavior. | Append a typed, effectful WHIRL intrinsic with one dereferenced address parameter. Use shared address evaluation and mandatory allocation. The target emits one four-byte `cv.elw` OP with the volatile and side-effect flags. OpenCTI checks discard, repeat, conditional execution, single address evaluation, and ordering around volatile stores. |
| The XCVelw instruction's signed offset and extension ownership need to survive WHIRL replay without changing the ILP32 format. | The extension needs an I-format load entry and a subset, while ELF32 WHIRL already uses the surrounding phase's configured ISA. | Reuse the generated load format and existing mapped ELF32. Emit `cv.elw rd,0(rs1)` from the full computed address, as GCC does at `-O0`. LLVM verifies the fixed bits and signed immediate limits. Standalone CG diagnoses the intrinsic when the same mapped input is compiled as base RV32I. |
| The actual XCVelw instruction traps in local QEMU. | The installed QEMU 7.2.22 cannot execute the probed `cv.elw` opcode. | The post-merge probe again exited with status 132 (`SIGILL`). OpenCTI verifies assembly and ELF32 objects. The Event Unit wait and wake-up still require a compatible cluster target or simulator. |

All seven XCVelw OpenCTI cases passed against GCC 14.3.0 at `-O0`.
Three compiled and matched 17 event-load instructions. Four produced
their expected diagnostics. The 21 existing XCValu/XCVmac checks, seven
RV32I controls, and three RV64 controls passed, including five base-ISA
QEMU runs. Three XCVelw and three existing ELF32 WHIRL fixtures reopened
with byte-identical `ir_b2a -st -src` output. The first variable-address
fixture used a byte index. The scaled word case is covered below.
Vector work remains deferred.
[XCVelw design and implementation](../../../../../doc/OPEN64-RISCV-XCVELW-DESIGN.md)

Post-merge OpenCTI replay on RISC-V revision `8bd839a6cab6` (PR #303)
passed all 28 scalar CORE-V cases at `-O0` against GCC 14.3.0.
XCVelw passed 7 of 7, with three successful compiles matching 17 event
loads and four expected rejections. XCValu and XCVmac passed 21 of 21,
with four successful compiles matching 108 instructions and 17 expected
rejections. The merge and the tested implementation commit have identical
source trees. The replay verified the compiler and reference-tool digests
before running. Vector work remains deferred.

### RV32I/ILP32 power-of-two index scaling at `-O0`

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| An RV32I pointer expression such as `base + index` with a four-byte element stopped at the runtime-helper diagnostic. | The backend driver rejected every explicit `MPY` on base RV32I before instruction selection could inspect its factor. | Move the multiply legality check to the target's existing `Expand_Multiply` hook. Use a shared helper to emit the target shift for a single-bit coefficient. GCC 14.3.0 likewise emits a word shift on RV32I. SimpLight's constant multiplier also uses `Expand_Shift`, and x86-64 now uses the shared helper for its existing positive power-of-two case. |
| A subscript represented as `ARRAY` could pass the early check and reach assembly emission with an unsupported `mulw` OP. | Shared array lowering creates the multiply after the driver checks the initial WHIRL. The old selector chose the RV64 word instruction based on width alone. | Keep shared array and address lowering, then check native multiply against the active ISA subset. The power-of-two batch selected shifts for scales 1, 2, 4 and 8. The constant-word follow-up below covers three-byte elements. |
| A left literal could lose its value before selection, and a constant subscript could leave two literal operands when the WHIRL simplifier was disabled. | Shared expansion normally retains the right literal. Its generic multiply path expects at most one constant TN. The RV32 top bit can arrive in a sign-extended host value. | Retain the left literal through the existing target hook when the right operand is nonliteral. Normalize the coefficient to its RV32 bit pattern before testing for a single set bit. OpenCTI checks shift 31, source-level scaling with simplification disabled, and signed and unsigned indices. A raw mapped-WHIRL replay separately verifies a literal on the left. |
| XCVelw could use a variable byte address but rejected a variable word index. | The word index requires the same base-ISA address scaling as an ordinary load, before XCVelw consumes the address. | Reuse the same shared path and verify `slli` by 2 before `cv.elw` in the Open64 and GCC outputs. A freshly assembled `cv.elw` probe on the PR #304 replay exited with `SIGILL` (132) under QEMU 7.2.22. OpenCTI covers the instruction and encoding. Event Unit execution remains pending on a compatible simulator or target. |

OpenCTI passed all 9 RV32I checks, 28 scalar CORE-V checks, and 3 RV64
controls. The seven XCVelw checks are included and match 18 event loads
across the three successful compiles. The new RV32I fixture passed QEMU
twice using the same GCC-built driver, once with the Open64-generated
functions and once with the GCC 14.3.0 reference. Five existing base-ISA
QEMU checks and the separate raw mapped-WHIRL QEMU probe also passed.
Vector work remains deferred.

The post-merge replay on RISC-V revision `b2a957d19df3` (PR #304)
passed the same 40 OpenCTI checks at `-O0`, with 9 RV32I, 28 scalar
CORE-V, and 3 RV64 passes. XCVelw matched 18 event loads across three
successful compiles and passed four expected-diagnostic cases.
XCValu and XCVmac passed 21 checks, with 108 matching instructions
across four compiles and 17 expected rejections. All seven OpenCTI
QEMU runs passed, as did the separate raw mapped-WHIRL literal-left
probe. All 16 OpenCTI WHIRL artifacts reopened with byte-identical
`ir_b2a -st -src` output. The merge has the same Git tree as the tested
implementation, and the replay verified the retained compiler-phase
and reference-tool digests before running. Vector work remains deferred.

### RV32I/ILP32 constant word products at `-O0`

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| An array of three-byte elements or a pointer advanced by a variable index stopped at the RV32I runtime-helper diagnostic. A fixed subscript could fail when WHIRL simplification was disabled. | Direct subscripts reached shared lowering as `ARRAY` and became a multiply by three. Pointer arithmetic already contained the equivalent multiply. The no-M selector only accepted single-bit factors. | Extend shared CG to emit shift and add for factor three, as GCC 14.3.0 does. SimpLight and MIPS also use the target shift and add hooks for this sequence. Reuse the evaluated index TN and ordinary address lowering. |
| Sparse and dense constants, signed negative factors, and a volatile input multiplied by zero could reach the same diagnostic. | The selector recognized only powers of two. The volatile operand still had to be evaluated before the result could become zero. | Legalize the low word with shared shifts, adds, subtracts and copies, including a bounded signed-digit sequence for dense factors. Compute coefficient digits in unsigned host arithmetic and discard carry above bit 31. Preserve the original operand until its last use. Verify a volatile load in emitted code and replay a mapped literal on the left. |
| The XCVelw event-load probe on the PR #305 merge exited 132 (`SIGILL`). | The installed RV32 QEMU 7.2.22 cannot execute the probed `cv.elw` instruction. | All seven XCVelw cases pass the assembly, ELF encoding, and expected-diagnostic checks. Event Unit execution remains pending on a capable target or simulator. |

On the same 26 focused inputs used for the pre-change GCC comparison,
Open64 compiled 22, including 18 that previously failed. At this
checkpoint, two variable word products required runtime-call lowering
and two wide products stopped at the RV32 multi-register ABI guard.
The independent divide diagnostic also passed.

OpenCTI passed 41 scalar checks at `-O0` with 10 RV32I, 28 scalar
CORE-V, and 3 RV64 passes. All 13 OpenCTI QEMU runs passed, including
GCC and both Open64 simplifier settings for the stride and word-product
fixtures. The separate literal-left run passed. An additional QEMU
comparison against independently calculated results passed 4,336
products per compiler. A fresh XCVelw probe still raised `SIGILL`
(exit 132) under QEMU 7.2.22. The seven OpenCTI XCVelw checks cover
assembly, encoding, and expected diagnostics. Vector work remains deferred.

The post-merge replay on RISC-V revision `b25dc1ece82` (PR #305)
passed all 41 OpenCTI cases at `-O0` again (10 RV32I, 28 scalar
CORE-V, 3 RV64). The 26 focused compile probes retained 22 passes,
two variable-word diagnostics, and two wide ABI diagnostics. All
13 OpenCTI QEMU runs passed. The standalone literal-left probe and
both 4,336-product QEMU comparisons against independent expected
values passed. All 20 retained WHIRL artifacts reopened with
byte-identical `ir_b2a -st -src` output. The XCVelw compile cases
matched 18 event-load instructions and the standalone opcode probe
again exited 132. The merged and tested implementation trees are
identical. Compiler-phase and reference-tool digests and the staged
test inputs were checked before replay. Vector work remains deferred.

### RV32I/ILP32 variable word products at `-O0`

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| Signed and unsigned variable word multiplication reached the RV32I runtime-helper diagnostic. GCC 14.3.0 and Clang 23.1.7 emit calls to `__mulsi3`. | Base RV32I lacks native multiply. Constant legalization cannot implement two variable operands, and the shared lowering had no target query requesting a runtime call for this expression. | Add the backend target hook for runtime multiply selection. Use a canonical word prototype and the existing `PURE_CALL_OP` lowering before CG. Shared call lowering assigns the arguments, captures the result, and exposes the call to frame sizing and register allocation. SimpLight retains its existing native multiply path and provides the reference for arithmetic runtime calls through shared lowering. |
| The pinned LLVM SDK resolved an RV32 compiler-rt archive pathname but the archive was absent. | The installed SDK did not contain the required RV32 builtins library. | Build LLVM's unmodified RV32 `mulsi3.S` and `int_mul_impl.inc` from revision `6532c21545b7` with the LLVM assembler and archiver. Link the resulting ILP32 archive at the target program boundary. The OpenCTI builder script can reproduce it, and the tests accept its path via `OPEN64_RV32_COMPILER_RT`. |

The 26 focused GCC/Open64 probes now pass 24 inputs, including the two
previously rejected variable word products. The two wide products still
stop at the separate RV32 calling-convention guard. The independent
wide-product and division expected-diagnostic checks pass.

OpenCTI passed 42 scalar checks at `-O0` (11 RV32I, 28 scalar CORE-V,
3 RV64). All 16 OpenCTI QEMU runs passed. The new variable-product
fixture passed with GCC and with both Open64 simplifier settings,
checking signed and unsigned inputs, nested products, results live over
calls, single operand evaluation, short-circuit behavior, global
storage, and a variable address. The call wrapper verifies 16-byte
stack alignment and exercises caller-saved register clobbers. Both
compilers link the pinned LLVM runtime archive.

An archived x86-64 backend with the same shared change and default
target hook passed signed and unsigned variable multiplication with
identical native instructions. The RISC-V backend shared-library
dependency list is unchanged and has no unresolved `__mulsi3` symbol.

The standalone literal-left and both 4,336-product constant QEMU
controls also passed. The 26 retained mapped WHIRL artifacts reopened
with identical `ir_b2a -st -src` output, including a before/after
checkpoint of the shared CG lowering showing the original multiply,
typed call and captured result. XCVelw again passed its seven OpenCTI
checks with 18 matching event-load instructions. Its standalone opcode
probe exited 132 (`SIGILL`) under local QEMU 7.2.22. Event Unit runtime
verification remains pending. Vector work remains deferred.

## RV64 cache management at `-O0`

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| The three cache-management recipes selected the required ISA and LP64, and the frontend invocation omitted the extension. | The driver recognized the scalar base profile separately from its few optional features. The generated backend profiles had no subsets for Zicbom, Zicbop, or Zicboz. | Forward the Clang feature, the backend ISA, and the independent ABI through the existing driver dispatch. Initialize the matching generated ISA subset with the shared RV64GC scalar register banks. |
| `cmo-zicbom-1.c` and `cmo-zicboz-1.c` rejected the CBO calls as undeclared builtins, including in isolated frontend probes with the features enabled. | The Clang mapper had no declarations or WHIRL mapping for these source spellings. RV64 lacked the target OPs for the cache block effects. | Add feature-scoped typed declarations and append effectful intrinsic calls. Reuse shared address expansion, allocation, and instruction emission. The generated RV64 OPs carry the cache block effect through scheduling. |
| `cmo-zicbop-1.c` rejected the historical `prefetchi` spelling. Ordinary `__builtin_prefetch` lacked direction and target selection. | The mapper discarded the read/write hint. The RV64 target disabled software prefetch and had no instruction-prefetch intrinsic. The legacy GCC spelling has an integer result even though the architectural hint has no result. | Use the shared `PREFETCH` node and target prefetch hook for read and write hints. Map the historical integer argument to the instruction-prefetch address and define its compatibility return value as zero. LLVM's prefetch lowering and the integrated assembler provided the instruction-selection and encoding references. |

The original LP64 `-O0` fixtures pass all three OpenCTI checks with Open64
and GCC 13.3.0. The assembly and ELF checks count three each of
`cbo.clean`, `cbo.flush`, and `cbo.inval`, one `prefetch.i` and four
each of `prefetch.r` and `prefetch.w`, and three `cbo.zero`. The objects
have no undefined builtin calls. The mapped WHIRL checks retain typed CBO
calls and shared prefetch nodes with source lines. Separate checks verify
frontend and backend diagnostics when the required extension is absent.

## RV64 constant-pool relocations at `-O0`

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| The saved RV64GCV/LP64D `strcmp-run.c` compile stopped in assembly emission with `relocation requires a named symbol`. A reduced literal address could instead leave an undefined `redef_B` reference in the ELF object. | Shared layout had already allocated the TCON-backed `CLASS_CONST` string data. RV64's relocation hook always requested an individual symbol name, which constants do not have. | Follow SimpLight's use of the shared base-symbol relocation path for the affected constant symbols. Shared emission supplies the allocated section symbol and adds the constant's displacement to the high relocation. The low relocation keeps referring to the AUIPC anchor. |

The unchanged `strcmp-run.c` and the reduced `literal-address.c`
passed the OpenCTI compile checks at `-O0` on RV64GCV/LP64D.
The original object has ten verified section-based HI20/LO12 pairs.
The reduced object has two constant-pool pairs and retains the literal
suffix addend. Its QEMU check also validates the named-static address.
The counted QEMU harness verified all 100 comparisons in the original
object. At that revision, direct execution exited with status 10 because
the frontend emitted a bare return when `main` fell through.

## RV64 string comparisons at -O0

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| After the shared-layout relocation fix, the unmodified `strcmp-run.c` finished its comparisons but exited with status 10 under QEMU. | The shared Clang mapper emitted a valueless WHIRL return at the end of `main`. The previously computed value was left in the ABI return register. | Honor Clang's implicit-return-zero flag and emit a typed WHIRL return of zero on fallthrough. Explicit returns use the existing path. The unmodified fixture passes OpenCTI and exits 0 under QEMU. |
| `strncmp-run.c` was killed or timed out at `-O0` when shared CG emitted the assembly. | Shared long-branch fixup repeatedly inserted stubs that left the original branch out of range. The generic stub search uses a 16 KiB placement window while the RV64 conditional branch displacement is about 4 KiB. | Keep shared CFG, allocation and label layout. For RV64 assembly output, let the LLVM integrated assembler relax symbolic branches once their offsets are known. It expanded all four long branches into an inverted condition and `jal`. SimpLight and MIPS use the default shared stub path. The unmodified fixture passes OpenCTI and exits 0 under QEMU. |

All ten string comparison fixtures passed the saved GCC regression
compile-only profiles at `-O0` in OpenCTI. Both runtime fixtures used
RV64GCV/LP64D under QEMU at VLEN 128 with LLVM-built freestanding
comparison routines. These results cover the saved `-O0` projection.
GCC's `-O3 -minline-strcmp` assembly directives are outside that projection.

## RV64 local branch and jump reach at -O0

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| Large RV64 procedures could fail to link when a local branch or jump spanned more than the `jal` range. | Conditional relaxation in the assembler could invert the condition over a `jal`, but the resulting jump still had a signed 21-bit displacement. An unconditional `jal` had the same range limit. | Choose a direct conditional, an inverted condition over `jal`, or an inverted condition over `auipc`/`jalr` using GCC's three forms as a reference. An unconditional far jump uses the PC-relative pair directly. Shared CG retains BB and label layout. RV64 reserves `t6` for the late pair and keeps the return address intact. |

All eight enrolled branch checks passed in OpenCTI. They cover the
4,092-byte direct conditional, the 4,096-byte inverted branch and `jal`,
a 1,048,568-byte `jal`, and a 1,048,584-byte `auipc`/`jalr` transfer.
The four QEMU cases each check both outcomes and equality. The ten saved
string-comparison compile checks and both original QEMU fixtures pass.
[OpenCTI branch cases](../../../README.md)
[GCC far-branch reference](https://gcc.gnu.org/pipermail/gcc-cvs/2023-October/390861.html)

## Index status

The five `_Float16-*.c` entries cover the historical RV64GC/LP64D
projection. The strict screen excludes their requested LP64F or Zhinx
profiles. Use `--project-targets` to reproduce the recorded compile checks.

- `compile-pass` means the original fixture passed the OpenCTI compile
  screen under the indexed options, including any explicit scalar alignment
  mode. An empty alignment field means the profile default.
- `frontend-pass` means the original fixture produced a valid mapped WHIRL
  image. Evidence records whether the later stage was deferred or rejected.

## Upstream binary16 follow-up

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| On LP64 and LP64D at `-O0`, `float16-basic.c` stopped at `if (r != c)` in `floatn-basic.h:69`. A focused reproduction reached shared CG after frontend admission and failed during conditional branch expansion. | The frontend admitted half comparisons only in a special return path. The RV64 `Expand_Branch` hook did not handle the single-precision branch variant issued by shared CG after binary16 widening. | Admit half storage reads and exact literals as comparison operands in ordinary C expressions. Lower to F4 comparison WHIRL with conversions scoped to the expression. The existing RV64 branch hook emits the F4 predicate and tests it with the requested branch sense. The focused OpenCTI cases compare GCC 14.3 and Open64 on both ABIs, covering all six relations, signed zero, quiet NaN, volatile halfword accesses, and short-circuit evaluation. A reduced copy of the upstream fixture runs its first three checks under QEMU on both ABIs. [Focused comparison checks](../RISCV64Float16/Src/variadic-check.sh) |
| `r = 2 * c` at line 77 was rejected in both ABI runs. Its next comparison uses the signed integer literal in `if (r != -5)`. | Clang represents the integers as implicit integer-to-half casts. The store checker skipped the exact-literal recognizer, and that recognizer did not look through the unary sign on `-5`. | Admit exact half literals inside arithmetic stores and recognize a single unary sign using the integer type's semantics. Reuse F4 multiplication and the existing runtime narrowing to a halfword. GCC 14.3 uses F4 addition for doubling. Open64 retains the source multiply at `-O0`. |
| `volatile int i = r` at line 89 was rejected before WHIRL. | The frontend did not admit an implicit conversion of a binary16 storage read to an integer. The halfword holds the floating-point bits, which must be widened before truncation. | Read the volatile halfword once, widen it to F4, and use existing WHIRL truncation. Shared CG selects `fcvt.w.s` with round toward zero. The fixture checks that `-7.5` becomes `-7`. |
| `r = vafn (a, c)` at line 92 was rejected after the integer cast was admitted. | Half assignment used the fixed-call validator even for a supported direct variadic call. | Use the same direct-call validator as half returns. Keep the existing ABI rules for the named argument, variadic tail and return payload. |
| The fixture reached mapped WHIRL and failed in CG at `if (i != -7)` with `unsupported RV64 branch variant I4EQ`. | Shared branch expansion inverted the inequality to skip the abort on equality. The RV64 target hook lacked the 32-bit equality variants. | Use existing word subtraction to compare low 32 bits, then branch on zero or nonzero through the target hook. The unmodified fixture now passes under QEMU on LP64 and LP64D in OpenCTI with both Open64 and GCC 14.3. [Upstream OpenCTI replay](../RISCV64Float16/Src/variadic-check.sh) |

## Shared CG recovery from the RV64 -O0 compile screen

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| The C++ fixture `_Float16.C` stopped at the declaration of `foo1` after the shared CG change. | The mapper required C linkage for free functions with a binary16 return. These functions have C++ names and ordinary scalar argument and return locations. | Preserve the C++ names and admit the free functions through the existing binary16 path. The original source passes OpenCTI on RV64GC LP64 and LP64D at `-O0`. A GCC 14.3 caller checks addition, multiplication and both comparison outcomes under QEMU. |
| `_Float16-zfhmin-4.c` and `_Float16-zhinxmin-4.c` rejected the definition of `foo()`. | C represents the empty parameter list in these definitions with a no-prototype function type. The mapper required a prototype even to lower a definition with zero formals. | Admit the zero-formal definition through scalar return lowering. Continue to validate calls according to their own types. Both originals pass OpenCTI with RV64GC LP64 and LP64D at `-O0`. A GCC caller checks the returned payload `0x3b2e`. This verifies the campaign's scalar ABI projection. |
| `pr111533-1.c` rejected a scalar `_Complex float` formal in the RV64GCV/LP64D screen. The first replay after ABI admission stopped at `I8LT` during branch expansion. | RV64 lacked the named complex float register pair and the signed XLEN ordering cases in its branch hook. Shared WHIRL already lowered the complex operations and formed the signed loop condition. | Assign the scalar formal two consecutive FP registers through the existing ABI classifier. Reuse shared complex lowering and select native `blt`/`bge` via the RV64 branch hook. A GCC 14.3 caller verifies the values in memory for the loop and zero-trip path under QEMU. The original passes the scalar OpenCTI replay at `-O0`. This covers the register-pair ABI and finite complex arithmetic. |

OpenCTI also passed all 41 existing `RISCV64Float16` checks. The seven
focused replays retained the source, binary WHIRL, `ir_b2a -st -src` output,
phase trace, assembly, ELF objects and QEMU logs in the workspace under
`artifacts/riscv-cg-m1-whirl/gcc-regression/narrow-formals-o0.W7RkQN/shared-cg.mzvn48Aa/design-pr.rzPSudFW/binary16-expansion-review/final`.

## Shared RV64 word branch selection at -O0

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| The saved RV64 screen stopped at an unsupported `I4` or `U4` ordering variant in 845 cases. | Shared CG passed the signedness and branch sense to the RV64 target hook, which admitted word equality and lacked the eight word ordering variants. RV64 branch instructions compare XLEN registers, while the WHIRL operation defines a 32-bit relation. | Sign-extend both low words through the existing word add with a zero immediate. Materialize word literals in the same representation. Select signed or unsigned native branches, swapping operands for greater-than and less-or-equal. The two OpenCTI cases verify all eight relations in WHIRL, assembly, and QEMU on LP64 and LP64D against GCC. [Word branch check](../RISCV64WordBranch/Src/check.sh) |

The pinned 845-case replay produced 598 compile passes. After isolated retries,
246 cases reported a different first diagnostic and `strncmp-run.c` still
reached the saved compile timeout. No replay reported a word ordering
variant failure. The remaining branch diagnostics comprised 124 XLEN
integer comparisons and 30 double-precision comparisons. All 41 existing
binary16 OpenCTI checks passed.

## Shared RV64 XLEN integer branch selection at -O0

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| The saved signed 64-bit ordering fixtures reported unsupported `I8LT`, `I8GE`, `I8GT`, or `I8LE`. | The original target hook lacked signed XLEN ordering. The word-branch checkpoint carries the signed ordering introduced for the complex loop. | Verify both `blt` and `bge` under LP64 and LP64D, including signed extrema and a wide negative literal. Reuse shared relation reversal and the target inverse table. |
| Signed and unsigned 64-bit equality reached the RV64 hook as unsupported `I8EQ/NE` or `U8EQ/NE`. | The target hook had only the existing low-word equality path. The typed XLEN comparison needs both full register operands. | Map the four variants to `beq` or `bne`, materializing literals through the existing operand helper. Both ABI checks verify unequal upper halves with equal low words under QEMU. |
| Unsigned 64-bit ordering reached the RV64 hook as unsupported `U8LT/LE/GT/GE`. | The shared branch dispatcher supplied the unsigned relation, while the target hook implemented only signed XLEN ordering. | Use `bltu` and `bgeu`. Reuse `Invert_BR_Variant` for operand reversal and `CGTARG_Invert` for the false branch sense. Both ABI checks cross bit 63 and compare register and literal operands. |

Six focused OpenCTI assembly and QEMU checks and both word-branch regression
checks passed. The compile-only replay combined 188 saved XLEN first
blockers with 124 exposed by the word branch batch. Of those 312 cases,
244 passed and 68 reported a different first diagnostic. Eight of those
68 now stop at double-precision inequality. The original recipes and
source digests match the retained campaign.

## Shared RV64 empty compiler barriers and frame offsets at -O0

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| 28 saved cases reported that RV64 CG does not support inline assembly. | The mapped volatile ASM_STMT already carried a memory clobber. The backend admission and target callback rejected the empty template along with other forms. | Admit the exact operand-free empty barrier. Reuse the common ASM OP and preserve its dependency through CG. The shared assembler callback emits the empty template. Both ABIs passed OpenCTI WHIRL, assembly and QEMU. Twenty-one pinned cases compiled and seven advanced to integer-to-double conversion. |
| The assembler rejected finalized stack immediates in 24 cases. | A symbolic stack address reached assembly even when the final displacement exceeded the signed 12-bit field. | Allocate an address TN in the normal shared pipeline. Resolve it before final branch layout and use the native signed offset or the high-address plus signed-residue sequence. Both ABI controls passed GCC comparison and QEMU, and all 24 saved recipes compiled. |

## Shared RV64 double comparisons, zero-argument calls, and conversions at -O0

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| Shared CG stopped at `unsupported RV64 branch variant DNE`. The other five double-precision relations hit the same target limit. | Common branch lowering already selected the typed relation and branch sense. The RV64 branch and comparison selectors lacked the F8 predicates. | Add the D-extension compare instructions to the existing generated tables and select them through the same comparison hook as F4. For `DNE`, branch on the inverse of `feq.d` so unordered inputs compare unequal. The two OpenCTI ABI checks compare all six relations with GCC under QEMU, including signed zero, infinities, and quiet and signaling NaNs. The 163-case compile replay cleared the reported comparison blocker in every case. Of those cases, 149 compiled and 14 reached later diagnostics. |
| Four saved inputs with ordinary direct calls such as `external_value()` failed with `RV64 CG requires fixed, prototyped scalar calls`. | The RV64 admission check rejected an absent prototype even when the WHIRL call had no actuals and the return used an ordinary scalar or void ABI. | Admit direct calls with zero actuals, no declared formals, and a supported scalar or void result. Reuse the regular WHIRL call, ABI classification, and CG expansion. All four saved recipes compile. OpenCTI verifies the call and return under QEMU and checks that calls with an actual argument still receive the diagnostic on LP64 and LP64D. |
| An integer cast to double failed with `RV64 shared CG supports integer conversion to single precision`. A reduced LP64 return also exposed an incorrect result register class at emission. | The conversion hook selected only single-precision instructions. A direct double return under LP64 supplies an integer ABI register, while the conversion writes an FP register. | Select `fcvt.d.w`, `fcvt.d.wu`, `fcvt.d.l`, or `fcvt.d.lu` by source width and signedness. Transfer the bits with `fmv.x.d` when the return uses an integer register. Both ABI checks match GCC under QEMU for signed and unsigned extrema, directed rounding around 2^53, and the inexact flag. The fixture also covers the existing single-precision path. Of 18 saved cases, 17 compile and `pr110989.c` reaches the separate dynamic floating-to-integer rounding diagnostic. |

## RV64 scalar and complex binary16 frontend admission at -O0

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| Scalar half literals and direct formal-pointer dereferences failed admission. Indirect loads then requested an F8 carrier. | The checker recognized indexed operands but omitted the equivalent dereference and the plain literal storage path. The generic indirect lvalue reader applied the ABI type to a memory object. | Admit these scalar forms and use exact U2 storage through the normal lvalue builder. LP64 and LP64D OpenCTI checks verify halfword access, signed zero, and NaN payload preservation. |
| Constant block-scope half and complex-half objects were rejected. Their first assembly replay referenced undefined symbols. | The checker treated file scope as a prerequisite for the existing static initializer. The RV64 high relocation bypassed the qualified name used for procedure statics in shared emission. | Admit constant procedure statics through normal declaration and initializer lowering. Use the shared name qualifier through the RV64 relocation callback. Both ABI checks assemble, link, and run against GCC under QEMU. |
| Uninitialized automatic complex half objects and access to the real or imaginary field of a named object were rejected. | Complex half already had an exact four-byte storage record, while the generic complex expression path expects a floating complex machine type. | Admit automatic pair storage without an initializer and use the ordinary record-field access path for the two halfwords. OpenCTI compares reads and writes of both components and verifies the untouched component under QEMU. |
| Half-to-float and float/double-to-half casts were rejected. The LP64 half-to-float return then selected an invalid cross-bank move. | The mapper gate did not recognize numeric casts from half storage. A generic integer conversion would consume the bit encoding. After widening, the LP64 helper result and return destination both use GPRs. | Use the existing half conversion bridge with the original source precision and the shared copy hook for same-bank type assertions. GCC and Open64 match on both ABIs for negative zero, subnormal widening, rounding ties, and a double input that would misround through float. |
| Complex half arithmetic and by-value functions reported the scalar half capability diagnostic. | The existing four-byte storage record supplies neither executable complex value lowering nor the required multi-component calling convention. | Diagnose these two boundaries separately. Four OpenCTI negative checks verify the diagnostics and absence of a published WHIRL image. |

The eight focused checks and all 41 existing binary16 checks passed.
The pinned 538-case GCC regression subset at `-O0` produced 58 compile
passes, 470 remaining binary16 diagnostics, and 10 fixed-size vector
diagnostics. The comparison starts at the saved `e38cde7` screen and
includes intervening fixes. On the immediate local baseline, 7 of 30
reduced sources per ABI published readable WHIRL. This checkpoint
raises that count to 21 per ABI.

## Open frontend feature boundaries

| Symptom | Root cause | Required support |
| --- | --- | --- |
| `pr111935.c`, `scalar_move-10.c`, and `vlmul_ext-2.c` fail before producing WHIRL. | The baseline Clang 11 resource directory lacks the RVV intrinsic header. The Clang 19 mapper can parse the intrinsics with LLVM headers, then rejects scalable vector lowering. | Define a compatible scalable-vector WHIRL representation for the existing RVV load, lane extraction, LMUL extension, vector signatures and gather requirements before connecting the newer frontend to CG. |

## RV32 scalar profiles and intentional diagnostics at `-O0`

The PR #316 OpenCTI handoff projected 41 RV32 scalar sources onto
RV64GC/LP64D. All 32 scalar CORE-V inputs match the existing GCC 14.3
qualification sources byte for byte. The remaining nine inputs require
RV32 extension and ABI admission. Seven separate P1 fixtures intentionally
reject compilation. Their original frozen screen scores remain historical
evidence.

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| 32 scalar CORE-V cases reported unknown or unavailable builtins in the RV64 screen. | The run selected RV64GC/LP64D instead of RV32 XCValu, XCVmac, XCVelw, or the negative RV32I profile. | Reuse the existing scalar CORE-V implementations and the enrolled checks at the saved RV32/ILP32 profiles. All 32 pass, including 52 expected diagnostic locations and 22 conversion-warning locations. |
| `cmo-zicbom-2.c`, `cmo-zicbop-2.c`, and `cmo-zicboz-2.c` stopped at driver ISA admission. | The driver and generated instruction tables described only RV64 cache-management profiles. The expansion used a fixed U8 address carrier. | Admit the RV32 GC profiles, forward their features, and reuse the existing cache and prefetch expansion with the target pointer machine type. Both compilers produce ELF32 objects and match all 21 requested CMO instruction occurrences. |
| `zbkb32.c` stopped at the RV32 Zbkb ISA option. | Zbkb pack/packh declarations and generated ISA membership were RV64-only. | Share the two XLEN-independent TOPs and native operand declarations. Packw remains RV64-only. Both objects contain one pack and one packh and the defined bit-pattern checks pass under QEMU. |
| `pr114639-3.c` and `pr114639-4.c` failed driver and frontend ABI admission. | The RV32 profile list omitted IMAC, GC and ILP32D. The existing GNU apply builder used eight-byte integer slots independently of XLEN. | Resolve ISA, pointer model and double-float ABI independently through the existing target tables. Use four-byte integer argument slots, eight-byte aligned FP slots (first at offset 40), and a native RV32 result capsule. Shared call lowering assigns the GPR/FPR banks and frame. Both original GNU89 fixtures compile; defined apply probes run on ILP32 and ILP32D against GCC. |
| `zknd32.c`, `zkne32.c`, `zksed32.c` failed before the intended operand errors. | The driver did not admit the individually requested crypto extensions or ILP32D; the fixed RV64 screen expected compilation success. | Forward the exact extension and ABI to Clang, and use explicit source-line diagnostic oracles. All 18 intended errors match GCC's source locations and Clang's constant/range categories. Positive crypto instruction lowering remains outside this diagnostic batch. |
| `target-attr-bad-04.c`, `-08.c`, `-09.c`, and `-10.c` were recorded as compile errors. | They deliberately violate the string and unique-attribute contract, and the screen required compiler success. | Use explicit expected-error oracles on RV64GC/LP64. All four intended source locations pass. |
| `zknd64.c`, `zkne64.c`, and `zksed64.c` were recorded as compile errors and their exact ISA spellings were previously rejected. | The old screen checked compiler exit success and the driver admitted only a combined crypto profile. | Admit the individual RV64 GC extension spellings and forward their Clang feature. All 12 required operand errors are checked on the original profiles at -O0. |
| The shared subset generator assigned a TOP to only one ISA branch. | RV32 and RV64 profiles share many opcodes but the generator could only inherit from a single parent. | Extend the common generator with explicit additional membership for a previously declared TOP. Preserve all 13 legacy subset memberships and TOP numbering. Six new RV32 subsets contain only valid shared-width operations and the requested extensions. |

The final qualification passed 111 OpenCTI checks: 38 CORE-V, 18 scalar
profile checks (nine P2, seven P1, and two defined ABI probes), five frontend
ABI admission checks, and 50 existing RV64 scalar legacy checks. All 41
P2 inputs pass their intended rules (21 successful compilations and 20 expected
rejections); 70 error locations and 22 warning locations match. All seven P1
inputs pass at their exact profiles, matching 16 error locations. All 96
QEMU executions passed. Cache fixtures contain absolute addresses and are
compile-only. CORE-V instructions, especially XCVelw, require hardware/event-unit
runtime qualification beyond current QEMU support. Vector work remains deferred.

The complete mapped RV32 ILP32D apply trace shows U4 loads at offsets 4–32,
F8 loads at offsets 40–96, the indirect call and stack restoration. The
RV64 GNU89 apply control has identical reopened WHIRL and assembly before
and after the change. The original RV32 profiles stopped before producing
mapped WHIRL; their retained option diagnostics are the before evidence.

Reviewable sources, phase logs, mapped WHIRL, ELF objects, diagnostic oracles,
per-case OpenCTI results and the generated-table audit are at
`artifacts/review/riscv/shared-cg/rv32-scalar-profile-o0/sha256-d3157ae4eaa60bf224f23c2442b16849fa93b1f8ef39b6de2c5db145585e4cdc`.

## Scalar binary16 frontend admission at -O1

| Symptom | Root cause | Resolution and verification |
| --- | --- | --- |
| 26 scalar `_Float16` C/C++ fixtures were rejected at `-O1` although the same projected RV64GC/LP64D inputs passed at `-O0`. | `WhirlGenConsumer::HandleTopLevelDecl` passed the binary16 visitor an ABI-admission flag which required `CodeGenOpts.OptimizationLevel == 0`. The supported type and ABI uses themselves have no optimization-level dependency. | Remove that predicate and update the diagnostic and contracts. Reuse the existing binary16 storage, F4 operations, ABI carriers, mandatory lowering and shared CG. All 26 original cases now compile under the frozen RV64GC/LP64D `-O1` recipe. SimpLight has no equivalent binary16-specific frontend admission gate. |

The full 935-case scalar OpenCTI rerun used the unchanged frozen GCC 13.3.0
`-O1` baseline (GCC 14.3.0 source suite) and identical source hashes, input
packets and compile arguments. Mutual passes increased from 779 to 805, and
GCC-pass/Open64-fail decreased from 86 to 60. `be`, `be.so`, `cg.so`, and
`ir_b2a` are byte-identical to the original phases. All 55 profile-qualified
checks reproduced their prior verdicts, leaving nine compiler failures and
eleven instruction-count differences after 40 qualified passes.

| Remaining symptom | Root cause | Proposed resolution |
| --- | --- | --- |
| Four double MIN/MAX expansion failures. | VHO selects F8 MIN/MAX from conditional selects, while RV64 expansion covers F4 only. NaN and signed-zero legality also matters. | Preserve shared VHO semantics and implement legal F8 instruction selection through existing hooks. |
| Two qualified prefetch scheduler failures. | The shared memory operand query uses the three-operand prefetch layout, while RV64 prefetch has two operands. | Provide the correct target memory operand contract. |
| Two qualified floating-point memory-width assertions. | The RV64 memory-width hook omits fixed-width FP loads/stores, so shared EBO and scheduler dependence analysis cannot determine their width. | Complete the existing target width hook. |
| One aggregate argument-register-class failure. | VHO scalarizes an aggregate to an integer payload despite shared call lowering classifying its FP field into a floating register. | Preserve the aggregate ABI classification through the common lowering pipeline. |
| Eleven CORE-V instruction-count differences. | The current mnemonic-count oracle compares optimized zero-shift, extension and constant expression selections against a distinct sequence. | Qualify the -O1 instruction oracle and prove semantic equivalence before changing selection. |

Three source families on LP64 and LP64D passed all 12 Open64 and 12 GCC
QEMU executions at `-O0` and `-O1`. Six mapped WHIRL pairs match apart from
source paths. All 24 mapper-only invocations at `-O0` through `-O3` produced
the same source-interleaved WHIRL within each source/ABI family. Native
Zfh/Zhinx/Zfa and LP64F qualification and vector work remain deferred.

Reviewable evidence and the per-case ledger are retained at
`artifacts/review/riscv/shared-cg/scalar-binary16-o1/sha256-736a7be820b39c4e219812f94377fc91344d05ff767fd5792f2b0f02c323da54`.

## Scalar -O1 shared CG recovery

| Symptom | Root cause | Resolution and verification |
| --- | --- | --- |
| `pr114639-1.c`, `pr114639-3.c` failed in shared dependence analysis at the qualified GNU89 profiles. | The RV64 `CGTARG_Mem_Ref_Bytes` hook omitted F4/F8 loads and stores. Shared EBO and scheduling could not determine the reference size. | Return four bytes for `flw/fsw` and eight for `fld/fsd`, following SL/MIPS `lwc1/swc1` and `ldc1/sdc1`. Both original cases and all four defined GNU apply QEMU checks pass. |
| `cmo-zicbop-1.c`, `cmo-zicbop-2.c` failed in the scheduler at their required Zicbop profiles. | The shared prefetch operand lookup assumed a leading hint operand, while RISC-V has base and offset only. | Use the generated operand-use table for prefetch. SL/MIPS retains hint/base/offset positions and RV64/RV32 uses base/offset positions. Both original assembly checks pass, and the pointer-based functions run using valid buffers under QEMU. |
| `call-with-empty-struct-float.C` reported an incorrect register class during assembly. | VHO changed an FP-containing small `MPARM` into a U8 value while shared argument classification still assigned its F4 field to a floating register. | Reuse VHO's existing MIPS/x86-64 recursive floating-field guard, including empty-record handling. Preserve the aggregate carrier. The original LP64D fixture passes QEMU, as do the reduced LP64D FP and LP64 integer record controls. |
| `smax.c`, `smax-ieee.c`, `smin.c`, and `smin-ieee.c` failed at F8 extrema expansion. | VHO introduced F8 MIN/MAX unconditionally for the conditional pattern, and RV64 expansion covered only F4. Strict conditionals may select different NaN and signed-zero operands. | Preserve strict compare/select in VHO and permit the floating MIN/MAX rewrite only with explicitly relaxed IEEE semantics. Add F8 operations through the standard generated F4/F8 target descriptions and expansion path. All original cases compile, strict bitwise QEMU checks pass, and relaxed assembly contains both F4 and F8 extrema instructions. |
| Strict extrema initially compiled at `-O1` but returned the wrong value under QEMU. | The shared EBO dead-result pass removed `jal x0` because its modeled destination was unused. The jump to the join block remained semantically essential; the other arm overwrote the result. SL/MIPS direct jumps have no result and were already retained by the result-count check. | Retain control transfers in shared EBO unused-result deletion independently of result liveness. Explicit branch resolution owns control-flow mutation. The `-O0` and `-O1` QEMU checks pass, and the O1 assembly retains the join branch. |

The final 935-case frozen GCC 13.3.0 scalar `-O1` comparison improved
from 805 to 810 mutual passes relative to PR #318. The remaining 55
raw GCC-pass/Open64-fail cases were replayed at their qualified profiles:
44 pass and 11 CORE-V assembly-count differences remain. No compiler
failure remains in that group. The 59 qualified tests (including the
four existing apply runtime probes) and six runtime OpenCTI cases were
replayed on the final candidate. Four additional focused checks also
passed with optional CFLOW disabled. All 63 QEMU executions passed.
The 3,124 vector workloads remain deferred.

The strict smax function's mapped post-VHO text is identical at O0 and
O1. Relaxed smax selects F8MAX at O1. The aggregate trace preserves MPARM
and MMLDID through VHO. The validation-only backend snapshot producer
uses the existing mapped WHIRL writer, with independently reopened traces.

The project guide now explicitly requires optimization-independent lowering
and CFG-preserving basic-block-local O1 optimization. The existing shared CG
first optional CFLOW invocation still runs at `CG_opt_level > 0`; phase
scheduling and mandatory CFG maintenance require a separate all-target
scope audit. These scalar fixes pass without optional CFLOW. Exploratory
LP64 FP/empty-record passing and default exception-enabled C++ processing
fail at O0 even in the frontend-only baseline and remain outside this
qualified nine-case recovery.

The complete per-case results, three-column ledger, diffs, generated tables,
QEMU commands, mapped images, and source-interleaved traces are at
`artifacts/review/riscv/shared-cg/scalar-o1-cg-recovery/sha256-0e29ed6a0d1ed36897ccc772042e23b517e9793def56e2d0d6d74c38f8d4ce7f`.

## Shared CFLOW scheduling at -O2 and above

| Symptom | Root cause | Resolution and verification |
| --- | --- | --- |
| Optional CFLOW could execute at `-O0` or `-O1`. | The pre-GPO cleanup was unconditional; the first scheduled CFLOW pass required a CG level greater than zero; the common entry relied solely on the enable flag. | Gate shared `CFLOW_Optimize`, its early scheduled calls, and whole-procedure GPO on both the PU and effective CG optimization levels being at least 2. SimpLight and MIPS use the same CFLOW entry. Maintain mandatory CFG initialization, liveness, register allocation and target-specific branch fixups. |
| EBO could resolve constant conditional branches or extend analysis across successive basic blocks at `-O1`. | EBO's conditional branch resolver and successor traversal lacked the same scope test. | Apply the shared scope predicate to branch resolution and cross-block growth. Preserve basic-block-local EBO. The long-branch test passes at O0 and O1; the CG-only O2 trace confirms optional CFLOW executes at O2. Optional CFLOW remains disabled at O1 with `-CG:opt_level=2`. |
| Eleven qualified CORE-V O1 assembly-count checks differ from their GCC oracles. | The tests expect specified instruction counts; Open64 and GCC select different sequences. QEMU 7.2.22 lacks the XCValu and XCVmac CPU properties required for executing the retained custom instructions. | All eleven compile. Retain the assembly checks and separate QEMU differential evidence. At O0 both compilers' eleven binaries trap; at O1 ten GCC binaries execute while all eleven Open64 binaries and one GCC binary trap. No paired CORE-V result comparison was possible. A supported emulator or hardware is required for semantic verification. |

The same 935 scalar case identities were run at each of `-O0` and `-O1`
using 53 native Java dTM jobs per level. The frozen comparison at both
levels has 810 mutual passes, 55 GCC-pass/Open64-fail, 10 Open64-only
passes, and 60 mutual failures. No per-case Open64 compilation verdict
changed between O0 and O1 or from the prior same-level compiler. The 55
profile-sensitive mismatches and four additional GNU apply controls
were replayed in qualified configurations. All 59 qualified O0 checks
pass. At O1, 48 pass and the eleven compile-success assembly-count
checks described above differ. All seven focused runtime OpenCTI checks
and all 55 ordinary QEMU executions pass. The 44 additional CORE-V
execution attempts are retained separately. Vector extensions and a full
O2 campaign remain deferred.

The shared phase trace at both O0 and O1 contains zero optional CFLOW
passes even with `-CG:cflow=on`. The independent GCC caller verifies
both paths of a conditional branch spanning more than 4096 bytes, with
values 42 and 554. The required long jump is present at both levels. The
CG-only O2 phase control records the expected CFLOW passes.

The complete comparison, source diffs, QEMU command receipts, mapped
WHIRL, source-interleaved text, and native CG traces are retained at
`artifacts/review/riscv/shared-cg/cflow-o2-scope/sha256-543714970ddb385e4efa44e7652282f11d04f35bb24f2e589dd8b8f8758ff703`.

## RV64 scalar -O2 shared CG recovery (5571eb37)

| Symptom | Root cause | Resolution |
|---|---|---|
| 17 atomic fixtures report a nonconstant order at CG expansion. | WOPT gives repeated constants a PREG home. The shared order reader only recognized a direct INTCONST. | Resolve a matching direct INTCONST home before validation, following SL exp_slintrn. All 17 compile. Runtime orders and invalid failure orders still diagnose at O0 through O2. |
| li.c loses its inline assembly immediate. | Constant PRE visits assembly inputs without preserving the immediate constraint. | Shared LPRE numbers the statement then skips assembly operands for all targets including SL. The immediate survives and ordinary C constants still undergo PRE. QEMU passes at all three levels. |
| Eight floating extrema fail during SELECT expansion. | WOPT produces a floating result and the RISC-V SELECT hook rejected floating arms. | Follow SL and MIPS Expand_Select dispatch. Select raw FP bits with the existing integer mask and restore the result register class. All eight compile. LP64 and LP64D extrema pass 16 QEMU runs across both compilers. |
| inline-atomics-3.c and inline-atomics-4.c aborted at O2 in the first fetch-and comparison. | COPYPROP widened raw signed byte and halfword initializers to 255 and 65535. The old atomic value correctly sign-extended to -1. | Resolved in 75c5b15f. Decode the narrow typed initializer with Targ_To_Host before Host_To_Targ builds the promoted constant. Both cases pass QEMU at O0 through O3. |

OpenCTI scalar screen at RV64GC/LP64D -O2 recovered 26 of 935 with zero
new compile failures against b45c33b81f. Open64 emitted 818 distinct
objects. Of 117 failures, 57 passed GCC and 60 failed both compilers.
Separate QEMU fixtures passed 19 of 21 runs in addition to the 16 extrema
runs. Nine expected-error controls passed. The two diagnostic reruns with
constant PRE disabled are excluded from those counts.

Review evidence under artifacts/review/riscv/shared-cg/rv64-o2-asm-select/
uses comparison.csv SHA-256
`77657856952f20be09b933271579cd46a160061c665ac4c7660cc8c52a515b67`.

### Focused rerun after signed widening (75c5b15f)

The 935-case compile screen above predates the initializer fix. All six
inline-atomics fixtures (3 through 8) and a signed/unsigned boundary control
passed 28/28 RV64 QEMU runs across O0 through O3. A separate non-atomic
reproducer passed O0 through O2. The optimized WHIRL now carries -1 for
each signed comparison while unsigned controls retain 255 and 65535.
Both OpenCTI extrema cases passed on LP64 and LP64D, including eight
Open64 and eight reference QEMU runs. Cross-target review covered the
typed constant readers in SimpLight, MIPS, x86-64, IA64, NVISA, Loongson
and PPC32. Runtime evidence covers RV64.

Review evidence under artifacts/review/riscv/shared-cg/narrow-initializer-promotion/
uses review.md SHA-256
`480fa8000a830697157f3a09b6816efb847bd56c39420b0db3b3a1556500ad26`.

### RV64GC -O2 aggregate call results (6b168603, ff5f2660, e63db36e)

| Symptom | Root cause | Resolution |
|---|---|---|
| Both pr96759.c and pr96759.C stopped in WOPT while building the call AUX table. | Reconstructing a TY from MTYPE_M erased the record fields before ABI classification. A single aggregate PREG could not represent a mixed result. | Use the direct function or indirect WHIRL prototype for aggregate-valued calls and enter each classified result PREG with its own type. LP64D uses a0 and fa0. The common path leaves scalar and lowered void calls intact. |
| The C++ global initializer called the producer but lost both stores at -O2. | The synthetic function had no explicit return after its guards. Exit memory uses were absent during dead store elimination. | Emit the same void return used by adjacent synthetic functions. The caller stores the integer at offset 0 and the double at offset 8. |
| The additional exception-enabled driver probe crashed in EH range pruning. | The shared parent visitor fell off the end of a bool function. | Give the mutating visitor a void result. The driver now reports the existing unsupported RV64 exception-table diagnostic. This profile remains outside the two passing campaign cases. |

The frozen scalar recipes produced two RV64 LP64D objects. OpenCTI
o2-pr96759-c and o2-pr96759-cxx both passed at -O2. Four QEMU executions
passed, covering Open64 and GCC callers linked separately against a
GCC-built peer. The GNU++17 runtime check uses the campaign's exception-free
mapping. Fifteen additional RV64 QEMU executions passed across -O0, -O1
and -O2. Each checked both direct and indirect calls for one of five
layouts, including reversed fields, hidden storage and a scalar control.
These are targeted results against the two GCC-pass/O1-pass O2 failures.

Evidence under artifacts/review/riscv/shared-cg/rv64-o2-record-calls/
uses review.md SHA-256
`5b536aed9fc37d9055913c3eb910591707cdc4a42ecb1e2518d92a6a8cc5ccc1`.

## Scalar Zicbop scheduling at `-O2`

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| `cmo-zicbop-1.c` (RV64GC_Zicbop/LP64) and `cmo-zicbop-2.c` (RV32GC_Zicbop/ILP32) stalled in the hyperblock scheduler. Both exceeded 12 seconds at `-O2` and `-O3` with identical saved inputs. Disabling local scheduling cleared both `-O2` stalls. | The generic scheduling machine used the sibling RV64GCV subset. The generator replaced all three prefetch rows with dummy reservations. The scheduler could never issue those candidates. | Select `generic_zicbop` on both widths using the existing one-issue model and retain the requested ISA and ABI. Like SimpLight and MIPS prefetch operations, each hint reserves issue at cycle zero. Both OpenCTI cases now schedule and emit one instruction, four read and four write hints apiece. |

OpenCTI passed 51/51 RV64 and 19/19 RV32 checks, including
`cmo-zicbop-1-lp64-o2` and `cmo-zicbop-2-o2`. All 96 suite QEMU
executions passed. Separately, 14/14 focused QEMU checks passed across both
widths. Eight replayed saved WHIRL at backend levels `-O0` through `-O3`,
four ran the pointer functions from OpenCTI Open64 and GCC objects, and two
used mapped buffers for all three hints. The original address-1 function
received static checks only. QEMU establishes execution, not cache performance.

## RV64 LP64D C++ initializer exception table

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| The normal driver rejected `g++.target/riscv/pr96759.C` at `-O0` through `-O3`. With exceptions disabled it emitted an object. | Shared CG had already emitted the table header and call range. The RISC-V constant hook aborted on the zero landing-pad field. Disabling inlining still reached that hook. | Reuse the shared layout and typed constant reader. Emit unsigned LEB128 call-site fields and signed LEB128 actions, preserving fixed-width type entries. The original source now produces RV64 ELF objects at all four levels with default exceptions. |

OpenCTI passed both `o2-pr96759-c` and `o2-pr96759-cxx`. The GNU++17
initializer test checks the object bytes and both encoding directives.
The exception-free control retained its original behavior. Four local
QEMU checks passed for Open64 and reference callers linked to separate
peers. These cover ordinary aggregate return and constructor completion.
Throwing across a frame and unwinding are separate runtime checks. The frozen
campaign scores remain historical evidence.

## RV64 LP64D C++ frame recovery through shared CG, phase 1

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| A typed integer throw across an ordinary Open64 function aborted under QEMU at -O0, -O1, -O2 and -O3 (exit 134). | The assembly path provided no runtime frame entry. The unwinder could not recover the caller PC and saved registers. Save offsets vary with the allocated frame. | Use the shared PU and OP emission hooks and saved TNs. RV64 emits CFA, register, spill and restore directives at actual instruction boundaries. The same four binaries rebuilt with frame rules exited 0. |
| An initial frame ended in a data section and the linked PC range was invalid. | PU data can switch sections before producer finalization. | Close the frame after the last emitted block in text. Verify linked frame coverage at every direct test call with both linker relaxation settings. |
| A multi-function translation unit failed assembly at a backward section origin. | A fixed origin assumed a byte count for variable-width exception records. | Reuse shared x86-64 and Loongson symbolic placement for .except_table. Assemble all seven functions together and check seven FDEs. |

OpenCTI passed 8/8 targeted checks. The four RISCV64FrameRecovery cases
ran eight QEMU images with 96 successful typed catches. The C and C++
aggregate controls and LP64 and LP64D extrema controls added 20 passing
QEMU runs. The thrower and handler use Clang with LLVM libc++abi and
libunwind. Open64-generated catch and cleanup landing pads remain open.

## Shared CG frame recovery using allocated save slots

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| Recovering a caller save depended on recognizing RV64 address instructions. In the large -O0 frame the return-address store had displacement 920, yet the correct caller offset was -24. | Expanding the stack address can leave only part of the displacement on the final store. The earlier emitter reconstructed the missing part from scratch registers. | Shared CGSPILL retains the slot symbol on the save store through allocation. Shared emission resolves it against the completed layout and frame length. Remove the RV64 instruction evaluator. |
| The first shared version described a second stack allocation immediately before the restored SP in the leaf epilogue. | One block served as both entry and exit, so its SP restore triggered both rules. | Give the annotated exit adjustment priority and end prologue tracking at the shared entry adjustment. All four transit objects match the previous verified objects byte for byte. |

The final targeted OpenCTI run passed 8/8 cases and 28/28 QEMU executions,
including 96 typed catches through Open64 frames. At -O0 through -O3, turning
frame rules off removed the FDEs and preserved every byte of .text.
SimpLight and MIPS retain their existing producers. No live hardware run
or Open64-generated handler was part of this check.

## RV64 LP64D Open64 destructor cleanup and resume, phase 2

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| The isolated C++ guard failed the RV64 fixed-prototype check at -O0 through -O3. Mapped WHIRL showed a pointer result from _Unwind_Resume. | The frontend declared zero formal arguments without a prototype, supplied one actual with an extra pointer level and emitted a pointer-valued call. | Generate a fixed void(pointer) helper and a nonreturning VCALL with one pointer actual. The ordinary unprototyped scalar call still fails and its typed control compiles. |
| The pad reloaded an uninitialized exception slot after the destructor. | Entry/exit lowering selected targets by name and excluded RV64. The unwinder's two inputs had no definitions in the exception homes. | Reuse shared label lowering with ABI-provided PREGs. Save the unwind object and selector before the first clobber. The runtime peer overwrites both registers and verifies the original payload and object address outside the Open64 frame. |
| The first generated pad saved the unwinder's incoming RA into the caller's original return-address slot. | The return-address copy in shared entry generation was outside the existing handler test. | Skip the normal entry RA save for a handler. Keep the established stack and caller rules through every destructor and resume. |
| The plain transit frame had valid CFA rules, but no function-to-cleanup association. | The assembler frame path had no personality or LSDA binding. A cleanup-only call site uses action zero even when its pad is nonzero. | Publish the retained PU table on emission of a nonzero pad and attach the exact symbol in shared CG. Check linked call coverage, unique table ownership, a real in-function pad and action zero. Reject disabled frame directives for protected cleanups. |

Targeted OpenCTI passed 12/12 cases and QEMU passed 36/36 executions.
Eight new images exercised normal and exceptional paths for one guard,
two guards and a transit control. Sixteen exceptional paths ran Open64
cleanups and resumed into a Clang-generated handler. The other eight
exceptions crossed the transit control. The independent normal-driver
probe also passed eight QEMU executions with default inlining. Existing
throw and typed-handler probes still fail call admission at -O0.

## RV64 LP64D typed catches and throws, phase 3

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| The same typed translation unit failed the fixed-prototype guard at every level. A catch-all also had a void begin call. | Generated C++ ABI declarations omitted the prototype bit and begin used different result types depending on whether the result was consumed. | Shared clang2whirl uses ordinary function types with fixed parameters for the exception runtime. All begin calls return a pointer. Four old-style negative controls still reject and four typed controls compile. |
| A Clang exception could not select the Open64 handler in the linked PIE. | The table advertised absolute pointers. The linked handler needed signed PC-relative references to indirect RTTI slots, with matching catch-all width. | Shared CG reuses the x86-64 PIC symbol writer for assembler CFI. The linked verifier resolves three type slots and the null catch-all at both relaxation settings. The empty initializer control also checks the new 0x9b byte. |
| Returning from a catch left an active exception or extended its lifetime. | Normal return bypassed the closing call at the end of the compound statement. A nested catch also cleared the parent flag. | Evaluate the result first, then emit end-catch at the active handler delimiters in the existing destructor walk. Restore the enclosing context and use the existing cleanup for rethrow. The peer checks lifetime, active type and mutated payload. |
| At -O2 and -O3 a returning handler could loop after its final ABI call. | The pad has no normal predecessor. Global allocation lost the prologue definitions of the link and frame saves. | Extend the shared MIPS handler boundary rule to carry the forced saves and original FP into the handler. The optimized exit reloads the original link before returning. No extra CFG optimization is enabled. |

Targeted RV64GC -O0 through -O3, PIC C++17. OpenCTI passed 16/16 including
four new typed cases. QEMU passed 44/44 enrolled runs including all eight
typed links. Eight separate focused probes passed 64/64 with inlining
disabled and 64/64 with the normal driver. The Clang peer uses LLVM libc++abi
and libunwind. These results cover the listed scalar paths under emulation.

## RV64 LP64D inheritance and base adjustments

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| The Clang peer caught the second public base but read the wrong value from the Open64 throw. Both links exited 11 at -O0. Member-by-member construction passed. | The runtime aggregate initializer walked named members first. It assigned the first base initializer to the trailing member and lost the two actual base payloads. | Consume the direct bases before members through the existing field map and initialization path. Mapped WHIRL now stores 11, 77 and 33 at offsets 0, 8 and 16. Clang reads 77 through the adjusted second base. |
| A repeated nonvirtual base had flag 2. A diamond with a nonvirtual child under the shared root had flag 3. | Open64 reversed the two Itanium VMI masks. After fixing the masks, revisiting a virtual base descended into its children again and falsely marked repetition. | Use bit 0 for distinct repeated subobjects and bit 1 for a diamond. Stop descending on another path to an already visited virtual subobject. Inspect the unlinked RTTI and check private and ambiguous rejection plus the shared virtual match. |
| A leaf handler could load a base member after releasing the exception. | The return temporary depended on a call-region predicate. A simple field read has no call, even though leaving the handler ends the exception lifetime. | Evaluate the result with the existing temporary builder before lexical cleanup on catch returns. Check the load and save before end-catch in mapped WHIRL and verify the payload and destructor count under QEMU. |

Targeted OpenCTI at -O0 through -O3 passed 20/20 cases and 52/52 enrolled
QEMU executions. Eight of those executions are the new inheritance images.
The independent default-inlining check passed 8/8 more. Replacing only the
frontend with the parent compiler on the final fixture reproduced exit 11 in
8/8 baseline runs. Each pair comprises one relaxed and one unrelaxed image.
All results are scalar RV64GC emulation with the existing LP64 controls.

## RV64 C++ construction, rollback, termination and dynamic frames

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| The Open64 virtual diamond compiled, but LLD rejected absolute references from its vtable in a PIE. | The RV64 constant section lacked a writable relocation phase. | Select .data.rel.ro through the existing shared allocator and RV64 section table. Verify the actual vtable section, adjusted address on both paths and rethrow to Clang. |
| A failed member initializer left the successful base alive. The parent returned 32. | A protected call saw the lexical scope without the completed constructor prefix. | Snapshot completed direct bases and members at each call. Destroy the prefix in reverse order only when the exception escapes. Check all four failure points and normal destruction. |
| A failed thrown-object constructor could destroy an unconstructed temporary or leak exception storage. | Initialization and runtime ownership transfer shared a cleanup lifetime. | Construct in ABI storage and free it on failed initialization before local or external dispatch. Transfer ownership only on success. Wrappers check the two failed allocations and one successful object. |
| An int escaped noexcept or a second exception reached the caller during cleanup. The parent returned 73. | A missing terminal action let the search pass the function or reuse lexical handlers while unwinding. | Try local handlers first, enforce the nonthrowing boundary and give a throwing phase-two destructor its own terminal pad. Keep declared nonthrowing cleanups on their direct path. |
| A dynamically aligned frame left an unresolved alloca_with_align call. | The builtin fell through to an external call before the normal dynamic frame path. | Use the existing alloca operator and round the result inside its allocation. Verify the frame pointer CFA at the linked call and pad, register saves, alignment and resume. |
| Prior inheritance tests left complete-object construction with the peer. | A passing handler alone could hide object placement, lifetime and frame defects. | Enroll independent ownership, lifetime, termination and dynamic-frame checks at every level. Recheck the original EH and scalar controls and the four scalar C++ campaign inputs. |

The integrated run passed 36/36 OpenCTI checks and 108/108 QEMU invocations.
This includes 32 EH checks with 88 invocations and four existing controls with
20 invocations. Three extra staged OpenCTI checks and four QEMU runs completed
the scalar RISC-V C++ inventory at -O2 alongside the enrolled aggregate test.
With the default inliner the four new contracts passed 56/56 further runs.
The parent failed 16 links and 24 of 40 executions. The remaining 16 parent
executions passed. Preserve the frozen campaign verdicts separately.

Counterparts by file
* sections.h, data_layout.cxx and RISCV64/sections.cxx use the section-table
  mechanism from x8664/sections.cxx. SimpLight selects ordinary data for
  constants and MIPS uses the read-only fallback. Their tables retain their
  own indices. Only RV64 opts into the new vtable placement rule.
* c2w_func.cxx and its header share subobject addressing. c2w_expr.cxx owns
  exception storage. c2w_stmt.cxx and its header own lexical cleanup and
  terminal actions. x8664, SL and MIPS consume ordinary EH regions through
  shared cg/eh_region.cxx and cg/calls.cxx. SL and MIPS frame producers
  restrict personalities. Their target runtimes were not exercised.
* c2w_builtin.cxx uses shared WHIRL alloca and cg/whirl2ops.cxx. The x8664,
  SL and MIPS cgdwarf_targ.cxx files describe their own frames. No new
  target unwind interpreter or compiler library was required.

### C++ automatic fixed-size arrays, partial construction

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| Throwing in the third constructor of a four-element array skipped destruction of elements 2 and 1 (one-based). The cleanup-only reproducer returned 100 at all four levels. | The frontend used a loop PREG and registered the entire array only on completion. The protected constructor had no cleanup for the live prefix. | Advance an automatic pointer after each successful return. Protect the element call with a prefix cleanup, reuse the reverse loop and resume the original exception. The four OpenCTI prefix cases passed at -O0 through -O3 with both linker modes, including first through last failures, full success, a later throw and an older lexical guard. |

### Conditional temporaries in a C++ full expression

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| The two-arm reproducer exited 46 at every level. It ran destructors for both arms, including when initialization threw. | Both cleanup snapshots included storage for objects that never completed construction. | Emit a per-object local, set it only after success, test and clear it on either exit before invoking the destructor. Keep a reference-extended object on its lexical stack. |
| An inner arm could lose its cleanup and a skipped logical operand could still construct its object. | Region lookup saw a composite statement instead of individual calls. Operand statements escaped the short-circuit edge. | Visit nested branches, retain RHS effects and the value-producing call together, and save the condition before destroying its objects. |
| A lexical object could die ahead of a temporary. A failed suffix match could reverse a saved pad. Explicit throw skipped an earlier live temporary. | Snapshot collection appended expression entries after lexical ones. Suffix testing mutated both lists. The exception transfer excluded the entire temporary stack. | Schedule expression cleanups first, compare suffixes through reverse iterators, and retain guarded obligations across exception transfer. The temporary cases passed at all four levels with both link modes and 49 paths per run. |

### C++ scope exits on RV64GC LP64D, -O0 through -O3

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| `goto_out` and `break_out` recorded 2 instead of 12. `continue_out` recorded 2 instead of 112. | The frontend emitted the body's destructor on lexical fallthrough. Each unconditional branch jumped past it. | Reuse return cleanup up to the destination depth before emitting the jump. All 12 level/case pairs passed with both linker modes. |
| `goto_inside` recorded 1 instead of 21. | The branch left the inner scope without destroying its object. The outer object survived to the label. | Preserve the common lexical prefix and destroy just the inner object before the GOTO. All four levels passed with both linker modes. |
| A same-scope control destroyed live locals early during development. A loop initializer survived into the statement after the loop. | Cached translation-unit parents missed a later function body. The initializer shared the enclosing compound's lifetime. | Resolve labels per function and end the initializer at the shared loop exit. All 11 paths in each transfer image passed, including catch release and cleanup interrupted by a throw. |

At -O0 through -O3 the five families passed 20/20 OpenCTI and 40/40 QEMU runs.
The full FrameRecovery group passed 64/64 OpenCTI and 164/164 QEMU,
including those focused results.

### C++ constructor and destructor unwind order, RV64GC LP64D

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| `init_try` recorded 1 instead of 13. The initializer failure bypassed the constructor handler. | The frontend opened the try region after initialization and skipped an empty written body. | Enter the existing try scope before initialization. Destroy only the completed member before dispatch. Trace 13 and payload 41 passed at all four levels. |
| `ctortry` returned 95. The constructor swallowed the exception after its handler. | Rollback occurred outside the protected body and handler fallthrough closed the active catch normally. | Roll back the completed base before dispatch and rethrow on handler fallthrough. The peer saw 123 and caught 41. |
| `ctor_explicit` recorded 213 at -O0 and -O1 and timed out at -O2 and -O3. | The local handler received control before the member cleanup. The frontend also described the rethrow as a returning call. | Transfer through the rollback pad before the handler and use the common nonreturning rethrow call. All four levels reached the outer handler with 123 and 41. The two changes were verified together. |
| `delegate` recorded 1 instead of 12. | The completed delegation target transferred no destruction action to the delegating body. | Register the object destructor only after target success. The body failure recorded 12. The failed-target and normal controls recorded 14 and 123. |
| `dtor_body` recorded 3 instead of 321. | The frontend built member calls after the written destructor body, leaving the exceptional edge without pending member destructors. | Register the existing calls before body emission and pop each before normal invocation. Unwinding recorded 321. The throwing-member control recorded 32145 without repeating the failing destructor. |
| `dtor_try` returned 95. The destructor handler missed the member cleanup and consumed the exception. | Teardown lay outside the function-try boundary and handler fallthrough followed ordinary catch rules. | Include teardown in the protected region and use the existing catch cleanup on rethrow. The peer saw 12 and caught 41. |

At -O0 through -O3 the six inputs passed 24/24 OpenCTI cases and 48/48
QEMU runs. The additional subobject controls passed 4/4 and 8/8. The full
FrameRecovery group includes both subsets and passed 92/92 and 220/220.
An independent default-inliner replay passed 24/24. GCC and Clang reference
replays passed 24/24 each with the frozen payloads and observers.

The 45-program lifetime study advanced from 124/180 to 140/180, with
35/45 at each level and no losses. Four of these six programs belong to
the study. The delegating and base cases are supplemental. Six programs
still fail at runtime (member and automatic arrays, scalar and array new,
delete, catch by value). Static initialization and aggregate return each
block two programs at compilation. The latter four never reached QEMU.

### C++ array and allocation cleanup, RV64 LP64D, -O0 through -O3

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| array_normal left no destructor events. | Member lookup treated the array type as a record and missed the element destructor. | Register a completed field with its extent and stride. Expand the existing reverse cleanup at each exit. Trace 321. |
| array_simple destroyed the same elements twice at lower levels and returned 130 at -O3. | A same-type C++17 prvalue acquired a temporary cleanup in addition to array ownership. | Construct in the destination slot and commit each element after success. Trace 321 exactly once. |
| new_one propagated 41 after event 1 without release. | Clang lacked the general EH flag for matching delete lookup. Initializer calls also needed a protected storage action. | Enable lookup with C++ EH and arm the selected ordinary release between allocation and completed initialization. Trace 13. |
| new_array lost both completed elements and storage when element three threw. | The loop had no committed prefix for the pad and cookie adjustment moved the user pointer beyond the allocation base. | Save the raw pointer, unwind the live prefix in reverse and release once. Trace 213 with payload 41. |
| delete_one propagated 41 after event 1 without releasing storage. Successful array delete ran forward. | Deallocation followed destruction only on fallthrough. The array loop started at the first element. | Guard null, protect destruction with the existing cleanup stack and walk backwards. Scalar trace 13. Array teardown completes earlier elements even after a normal-path destructor throws. |

The shared clang2whirl producer covers x86-64, SimpLight, MIPS and RISC-V.
No target hook, WOPT or CG changes. Scope covers ordinary single-pointer
deallocation. Placement, sized and aligned overloads need separate coverage.

OpenCTI passed 120/120 with 276/276 QEMU runs, including 20/20 original
checks and 8/8 boundary checks in two link modes. Independent GCC and Clang
reference runs passed 20/20 each. The separate 45-program study improved
from 140 to 160 passes out of 180. Each level passed 40/45 without losses.
Four concurrent compile timeouts prompted a complete isolated rerun.
Of 164 executions, catch_copy returned 233 at all four levels. The other
16 builds stopped before execution. static_ok and static_retry reached
the fixed scalar call restriction, result and result_ok the aggregate ABI
restriction. The study uses the same source and observer hashes throughout.

### C++ catch by value, RV64 LP64D, -O0 through -O3

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| catch_copy returned 233 at every level. The body ran before any copy, producing 133 instead of 2133. | The mapper always loaded the adjusted object as plain data and bypassed Clang's selected nontrivial copy constructor. | Query the adjusted exception address, initialize the parameter with the shared complete constructor emitter and enter the handler on success. All four observers now accept 2133. |
| A catch parameter was treated as a temporary. An empty handler had no compound cleanup scope. | The temporary stack ends at a full expression. Handler lifetime spans the entire body, including its exit edges. | Place the completed parameter on the existing lexical destructor stack below body locals. Empty, borrowed-reference, fallthrough, return and exceptional exits pass the independent observer. |
| A copy that throws must terminate before handler entry. | Ordinary handler propagation would treat the failed copy as a live parameter and could expose the new exception to the outer handler. | Use the existing terminal region during construction. The separate process verifies exception 41, only event 2 and no propagation or premature destruction. |

OpenCTI passed 128/128 and both link modes together passed 300/300 QEMU
runs. The two focused checks account for 8 checks and 24 runs. Independent
GCC and Clang replays each passed 4/4. The separate 45-program study
advanced from 160 to 164 passes in 180 entries. All 164 executables passed,
41 per level. The four remaining programs at each level stop in RV64 CG
before QEMU. Two require static initialization guard calls and two require
aggregate result handling. No earlier pass regressed.

### Local-static guards and indirect C++ results, RV64 LP64D, -O0 through -O3

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| static_ok failed RV64 signature validation at all four levels. | The ordinary runtime helper had a parameter list but no prototype flag. The actual argument described an integer while passing its address. | Use the shared fixed-prototype runtime builder for acquire, release and abort. Use the address of the same guard for each operation. The observer records 12 after two visits. |
| static_retry could leave a guard locked on constructor failure. A throwing scalar initializer in static_edges also caused libc++abi to diagnose recursive initialization on retry. | A symbol for abort existed without an exceptional call. In the scalar path the enclosing statement formed a call region after the guard action had expired. | Snapshot abort in the existing EH stack while lowering the initializer. Close the remaining initializer calls before dropping that action. Acquire is outside the retry region. Register any complete-object destructor with the actual object before release. Constructor retry records 112. The independent probe also checks successful reuse, scalar retry and one exit registration. |
| result_ok and result failed aggregate admission even for a one-byte class. | The frontend had already made the function return void and inserted the result address as argument zero. The RV64 driver rejected the function flag unconditionally. | Validate the explicit first record pointer on the definition and call. Keep the existing legality checks for all other values. Shared lowering consumes that one address using the normal integer parameter bank. Open64 and Clang exchange a result and two scalar arguments in both directions. |
| The admission-only build ran result_ok with status 100 and no destructor event. | Direct initialization by a class-returning call bypassed the constructor-expression branch that normally registers the automatic variable. | Protect the call with the prior owners. Push the destination on the lexical destructor stack only after successful completion. The normal observer sees 2 once. A failing producer leaves no completed caller object. |
| The admission-only build ran result with status 101. The local destructor threw 41 after event 1 and the completed result leaked. | Only the callee knows the result is complete while local teardown is in progress. The caller has yet to complete initialization. | Arm a detached complete destructor at the existing result address after construction. Let exceptional exit pads snapshot it through teardown. Disarm it before successful transfer. The peer sees events 12 with payload 41 at each level. |

The four original sources recovered 16/16 entries. The 45-program frozen
study rose from 164/180 to 180/180 with all 45 passing at every level.
The separate driver-default inline control passed 16/16. All enrolled
OpenCTI checks passed (152/152, 348/348 RV64 user-mode QEMU runs).
The six focused fixtures account for 24 checks and 48 of those runs.
Their GCC reference replay for the four original sources passed 16/16.
Clang passed 12/16. Its result executable returned 101 at each level.
The existing observer and its cleanup order stayed fixed.

The frontend and lifetime rules are shared. RV64 admission recognizes
only an explicit, fixed-prototype result pointer on an otherwise legal
LP64 signature. The separate target ABI rules for memory-classified
aggregates, ordinary scalar returns and RV32 keep their existing checks.
WOPT and target instruction expansion have no changes in this batch.

### RISC-V floating-point register budget, scalar -O3

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| `pr105666.c`, `pr111466.c`, `zba-adduw.c` raised SIGFPE during RV64GC/LP64D inner-loop fission. | RISC-V left Target_FPRs at zero. Shared LNO counted reserved registers as pressure and divided by zero when estimating spills. | Select the 32-register F/D budget with the ISA. The internal -TARG:fp_regs option accepts 16 or 32 on F/D profiles. All three emit RV64 objects at -O3. |
| `zbs-bext-02.c` faults during loop unswitching. Disabling unswitching previously exposed the same divide by zero. | The phase-two early-exit helper can fall off a non-void function. Its separate register-model failure was masked by the first crash. | Open at default -O3. The budget change clears the second failure. Disabling unswitching alone now emits an object. |
| The integer-only RV64IMAC/LP64 sum loop raises SIGFPE at -O3. | The ISA has zero FP registers. Shared LNO estimates spills using a zero divisor even without FP demand. | Open. Preserve the zero budget. The loop compiles through -O2 and at -O3 with fission disabled. |

Focused OpenCTI compile-only replay with the merged develop baseline and
the RISC-V target change produced 0/5 and 3/5 passes respectively. The
four GCC fixtures used RV64GC/LP64D. The fifth case was a freestanding
unsigned word reduction compiled for RV64IMAC/LP64. Phase controls are
diagnostic replays and do not contribute to these totals.

The same integer loop emitted an ELF64 soft-float object at -O3 with
RV64GC/LP64. Holding the ABI fixed isolates the F/D profile difference.
Backend replays accepted 16 and 32 on RV64GC, rejected 17 and rejected
positive FP budgets on RV64IMAC. The shared parser warns and uses its
default for an out-of-range request such as 33.

### Scalar -O3 shared LNO register pressure and loop unswitching

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| The unsigned reduction in the integer-only RV64IMAC/LP64 control reached register estimation in inner-loop fission and raised SIGFPE. | The register model charged an FP pipeline reservation against a zero FP budget. The spill calculation divided by the number of live FP values, which was zero. The loop cost model had the same calculation. | Shared LNO discounts the FP reservation for a register class with no demand. Both models now use the same spill estimate for integer and FP pressure. The control compiles at -O3 with fission enabled. |
| The saved bit-extraction loop crashed during the second loop-unswitching phase. | The early-exit helper fell through its BOOL contract for a loop-dependent index test and the caller lost the change indication on insertions. The failed profile ran through the unswitching code even after the preceding FP budget correction. | Reject index-dependent conditions before updating WHIRL. Return success only for an inserted exit and pass the result to the shared optimizer. The original scalar loop emits an RV64 object at -O3. |

The five-case OpenCTI rerun at -O3 compiled all four GCC inputs and the
integer-only reduction with loop fission and unswitching enabled. The
three RV64GC cases recovered by the FP budget change still pass. This is a
focused compile-only run. Vectors remain deferred. The MIPS and SL LNO paths
use the same register and loop transformation source files.

### RV32 scalar CORE-V checker, ILP32, `-O0` through `-O3`

| Symptom | Root cause | Resolution |
| --- | --- | --- |
| Eight ALU warning fixtures failed instruction comparison after a shift narrowed from 65536 to zero. | The checker required a nonempty GCC opcode list. The optimized reference uses plain arithmetic, including an extra one in four rounded forms at zero shift. | Require the pinned conversion warning at its source line, object validation and independent word checks. Zero shift has zero rounding bias. With inputs 5 and 3 the rounded add and subtract must produce 8 and 2. A deliberately added bias failed the check. |
| The combined ALU test reported eight extra operations. | Unconditional GCC equality applied four zero-shift and four extension checks even when the fixture excluded them. | Validate both assemblies against 46 active scans at `-O0` and 38 at each optimized level. Retain the immediate, count and disassembly checks. Exercise signed and unsigned operations with shifts 0, 1, 7 and 31 and byte and halfword boundaries. |
| The MAC and MSU warning tests reported six extra operations each. | GCC folded each constant product. The checker treated that choice as a required instruction sequence. | Verify all six narrowing warnings per fixture. Compare each accumulator store modulo 2^32 against independent multiplication and addition or subtraction. The signed return sum can overflow. |

OpenCTI passed 11/11 at each level (44/44) and 27/27 other scalar unit
controls at `-O0` using PR #325. The GCC RV32 reference is 14.3.0.
The existing default remains `-O0`. Set `OPEN64_CORE_V_OPT` to select
a level for both compilers. The 11 profiles need `OPEN64_QEMU_RISCV32`,
Clang and LLD in the configured LLVM toolchain. Original objects raised
SIGILL on all 44 probes. Separate scalar expansions passed 432 observed
words per level in QEMU, 1,728 total. Native XCValu/XCVmac execution
and the GCC zero-shift discrepancy still require an extension-capable
runner. Eight negative controls were rejected. This corrects the checker
verdicts recorded earlier and leaves the frozen compile screen intact.

Evidence under the primary checkout:

`artifacts/review/riscv/shared-cg/corev-scalar-checks/sha256-1f89f78338151a7d8e2ea8e1e16c4a3ee3fa6c503cb6e04938ec79a5de9abcd9/matrix.csv`

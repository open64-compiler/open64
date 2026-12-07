# Host/target compiler development protocol

Version: v1.0. Status: development and evidence handoff contract; target-specific
adapters must declare which parts are implemented. This document does not create
a remote service or claim a hardware test has run. First application:
[H20 BF16 integration](AI-COMPILER-H20-BF16-TILING-INTEGRATION-PLAN-v0.1.md#hbt5-h20-verification-handoff).
The same protocol applies to RISC-V retargeting, other accelerators and native
compiler testing. [Artifact retention](REVIEW-ARTIFACT-RETENTION-POLICY.md),
[impact selection](IMPACTFUL-TEST-STRATEGY.md) and the owning milestone's semantic
contracts remain authoritative.

## 1. Roles and responsibilities

A role is not a machine name. One physical machine may perform several roles;
record the actual machine and environment for each operation. Distinguish the
machine that runs a compiler from the architecture of the program it generates.

| Role | Responsibility | Boundary |
| --- | --- | --- |
| Development host | Own source changes, code review, commits, experiment definitions and focused/offline tests. | Cannot claim target execution or native performance from compilation, simulation or a mock. |
| Build machine | Build the compiler and/or compile a frozen test program with a recorded source tree, toolchain, sysroot, flags and environment. | A build is an identified producer; different build locations/environments may produce different binaries even from the same commit. |
| Target machine | Admit the exact hardware/runtime, execute the frozen workload, collect raw results and return failures as well as successes. | Does not silently edit generated code, select another variant, change the oracle or tune the acceptance policy. |
| Receiving host / independent reviewer | Authenticate identity/completeness, recheck outputs and raw measurements against independently held expectations, publish dispositions. | Returned pass flags are evidence to examine, never their own acceptance authority. |

Choose and record one build mode per experiment: cross-compile on the build host,
native compile on the target, or a declared multi-stage combination. Native
compilation/search on the target is permitted only when it is part of the frozen
experiment. Record compiler cost on the machine where compilation actually runs;
record program performance on the execution target. Keep those metrics separate.
For HBT5, the initial target action runs fixed selected programs, with no search.
When configuring a toolchain, record its build/host/target triples explicitly;
"development host" here is a workflow role, not an implicit configure `--host`.

## 2. Four independently identified objects

| Object | Required binding |
| --- | --- |
| Source revision | Repository URL, full commit/tree IDs, submodule/dependency revisions, clean/dirty status and any reviewed patch bytes. Prefer a clean committed source; an uncommitted delta must be explicit and retained. |
| Build product | Source identity, compiler/build-tool binaries and versions/hashes, build options, target triple/ISA/ABI, sysroot/runtime/header/link inputs, environment/container identity, build commands/exits and resulting compiler/program hashes. |
| Experiment request / source packet | Baseline and candidate identities, workload/input/oracle hashes, semantic/numerical contracts, selected IR/native/launch identities, target eligibility, exact commands, adapter/protocol versions, budgets and acceptance policy. |
| Returned result | Request/packet ID and full file inventory, actual machine/device/tool/runtime facts, binary/input/launch identities, command exits, outputs/guards, raw diagnostics and samples, coverage and explicit incomplete/failure reasons. |

A branch name, PR number, folder name, timestamp, compiler version string or
`current` symlink is a locator, not an immutable identity. Hold the expected
request/packet digest at the receiving side before results arrive. A digest
proves byte identity, not that an arbitrary remote producer is trustworthy;
also retain runner/source identity, execution provenance and reviewer decision.

Use the existing versioned packet/result schema and transport of the owning
subsystem. Extend it additively after an applicability review. This protocol
defines common obligations; it does not invent a second archive/benchmark engine
or prescribe a new JSON schema for every compiler target.

## 3. Experiment lifecycle and handshakes

1. **Define.** Freeze the question, baseline/candidate, affected contract,
   applicable cases, numerical rules and native regression policy. Record the
   maximum runtime/samples and mandatory versus optional evidence before seeing
   candidate results. Identify developer, target operator, receiving reviewer
   and artifact custodian; missing assignments remain an explicit handoff gap.
2. **Verify on host.** Run impact-selected builds, focused/negative tests,
   compatible old/current IR readers and independent audits. Retain IR before
   and after transformations, source, complete options, native products and
   raw differences where applicable. A documentation change reuses authenticated
   unchanged expensive producers; a changed producer invalidates its descendants.
3. **Prepare and freeze.** Create a fresh immutable packet using existing
   package tooling. Include or explicitly reference every required input,
   runtime and source-interleave dependency. Pin adapter/oracle/protocol hashes.
   Verify the complete canonical inventory, including nested manifests. Exclude
   only designated self-identification files from their own checksum calculation.
4. **Transfer and acknowledge.** Use the existing authenticated transport
   (manual SSH/rsync, managed service or physical/offline transfer as applicable).
   Transfer into a new destination and independently check expected packet ID,
   full inventory and all hashes. Never execute code from an unverified archive.
   The target acknowledges packet ID, actual environment, adapter availability
   and requested test coverage before execution. Missing prerequisites stop here.
5. **Execute.** Acquire the target's existing exclusive resource/lease where
   required; keep device/mask/board binding fixed. First validate eligibility,
   correctness/resources and mandatory diagnostics; only then time. Preserve
   every command, exit, output and interruption. Collect setup/build/load costs
   separately. Profiling/sanitizer/emulator observations do not become native
   uninstrumented latency samples.
6. **Return.** Stop and drain owned child processes before collecting. Return
   a data archive, checksum and independently held request ID through the
   existing collector. Include partial/failing results and missing evidence;
   do not retry silently or replace a previous run. A bounded retry gets a new
   attempt ID linked to the same request and prior failure.
7. **Validate independently.** Use trusted receiver code outside returned-data
   paths. Reject unsafe paths/symlinks, unlisted/duplicate members, altered
   expectations, swapped source/binary/target/input identities and incomplete
   coverage. Never import or execute returned scripts to validate their own
   data. Recompute numerical checks, diagnostic coverage and statistics from
   raw outputs/logs/samples, not a returned summary alone.
8. **Accept or iterate.** Review each gate, promote a new no-replace immutable
   receipt, independently reopen it, then update indexes/current pointers.
   For a failure, send the reduced reproducer plus exact request/result/attempt
   IDs back to development. Fix and commit source or adapter changes, issue a
   new packet and rerun only invalidated dependencies. Preserve every old packet
   and failed result; never rebaseline or relax the oracle merely to pass.

Use statuses per gate: `planned`, `offline_verified`, `ready_for_target`,
`running`, `returned`, `validated`, `accepted`, `failed` or `incomplete`, with
reasons. These are conceptual states mapped to existing subsystem statuses.
`ready_for_target` requires a usable adapter/receiver and all prerequisites;
a written plan or compiled kernel alone cannot satisfy it. Track correctness,
races/resources, timing, model calibration and automatic selection separately.
A returned archive or native correctness pass does not automatically close them.

## 4. Target-specific admission records

Every retarget supplies an applicability record and focused positive/negative
tests before it reuses a target adapter. Do not make CUDA required for RISC-V,
or treat a generic architecture name as a complete machine description.

| Common obligation | H20/CUDA application | RISC-V application |
| --- | --- | --- |
| Exact execution target | GPU name/UUID, capacity/variant, SM feature support, full-device/MIG state and physical-device/mask binding. | Board/SoC/core identification, execution mode, implemented ISA/extensions, XLEN and relevant vector configuration; distinguish physical silicon, FPGA, simulator and emulator. |
| Compiler/program contract | CUDA/PTX/assembler bytes and flags, cubin entry/ABI, tensor dtype/accumulation/acceptance, grid/block/shared/map contracts. | Target triple, `-march`/`-mabi` or corresponding implemented Open64 controls, endianness, data layout/calling convention, ELF attributes, relocation/code model, linker script and runtime/sysroot identities. These are fields to record, not newly registered options. |
| Software/environment | Driver, toolkit, runtime, sanitizer/profiler capabilities, actual function/resource queries. | OS/kernel or bare-metal firmware/monitor, loader, libraries, emulator/FPGA configuration, runtime/tool versions, clock/counter/timebase and measurement capability. |
| Execution and completion | Selected symbol, buffers/maps, dynamic opt-in, stream, event/completion and resource lease. | Program entry, arguments/input/output transport, memory map/stack/heap, threads/affinity, interrupts and completion convention as applicable; board reset/recovery ownership and timeout. |
| Numerical and concurrency rules | Storage/operand/accumulator/conversion policy, subnormal/NaN handling, barriers/async races. | Scalar/vector FP and rounding/exception rules, vector-length-sensitive cases where relevant, atomics/fences/threading and memory assumptions admitted by the workload. |
| Performance applicability | Same device/driver/launch, clocks/power/thermal/sharing/cache policy; unprofiled event and synchronized wall batches. | Same board/core/frequency/cache/OS/affinity and declared wall/counter boundary. Emulator time or simulator cycles must retain their own label; they do not certify silicon speed. |

Do not fabricate unavailable facts. A missing counter may leave profiling open;
a missing ISA/ABI/runtime requirement blocks execution. Device- or board-specific
sanitizer/debug capabilities require their own reviewed equivalent coverage;
a CUDA sanitizer command is not a portable requirement for a CPU target.

For RISC-V retargeting, begin with the existing target's compiler bootstrap and
ABI/code-generation/assembler/link/execute smoke tests. Freeze an independent
reference implementation and reduced `.B` plus source where relevant. Prove the
actual target's scalar ABI and instruction legality before extending vector,
atomic or optimized-loop coverage. An emulator may establish its stated
functional/ABI scope, followed by a separately identified silicon run. Keep
cross-toolchain validation distinct from a native compiler bootstrap.

## 5. Required experiment record and release checklist

Each owning milestone records the following, using its existing schema:

- Request ID, purpose, owners, source/base revisions and dependency graph.
- Build/execution mode and identities for every actual producer/machine.
- Baseline/candidate artifact digests, expected packet digest and all inputs,
  source-interleave paths, runtime/tool/protocol/oracle dependencies.
- Target admission fields, exact commands, leases/timeouts/retries and recovery.
- Case census, required outputs, deliberate refusals and numerical policy;
  performance sample/uncertainty/regression rules frozen before measurement.
- Current per-gate status and target-readiness blockers, with an explicit next
  action and responsible role for each.
- Returned archive identity, raw evidence and independent receiver result;
  no-replace durable receipt, full inventory and final-path replay.

Before declaring release/qualification, enumerate every changed file and review
its actual contracts against scoped instructions. Passing tests do not replace
that review. Missing/failed gates remain visible; a target operator should be
able to reproduce a failure from the packet without reconstructing undocumented
host state. Git commits carry source and plans; ignored binary evidence requires
an explicit transfer or artifact service and is never assumed present in a clone.

## 6. First exercise: HBT0-HBT4 PR and HBT5 handoff

Host work is frozen at the baseline and integrated producer identities in the
[HBT5 handoff](AI-COMPILER-H20-BF16-TILING-INTEGRATION-PLAN-v0.1.md#hbt5-h20-verification-handoff).
The offline matrix has 195 protected case/context rows, 65 HBT tests and 13 selector
tests. Its immutable HBT4 receipt binds all B/T/native/host and compiler-cost
proof; the separate completion receipt binds commit and final-path replay.

The first exercise's current state is `offline_verified`, with BF16 hardware
execution `incomplete`. The receiving H20 operator can perform the documented
receipt/environment/native-compile checks immediately after transfer. It is
**not ready for the full hardware run**: BF16 package/Driver/correctness adapter,
independent BF16 receiver, approved native numerical/timing policy and assigned
handoff roles remain explicit work items. The old H7 F32 packet and WGMMA host
mocks do not supply them. Historical GPU authentication remains unverified.

PR submission publishes the source and this plan. It does not transfer the
ignored raw evidence, provision a target, run an experiment or enable automatic
selection. A later H20 return must name the exact PR head/packet/producer and
close only the gates it actually proves. The RISC-V effort follows the same
handshakes with its own admitted target and adapter.

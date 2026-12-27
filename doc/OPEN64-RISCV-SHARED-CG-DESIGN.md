# RV64 shared code generation

December 14, 2026 · Design change for review

The native RV64 backend uses the standard Open64 code generator. The backend
driver loads the standard `cg.so` and enters CG through its ordinary
registration and procedure dispatch. Future RV64 work extends this path.
The earlier RV64 procedure generator and its leaf-only allocator entry point
are removed. Repository history preserves individual target routines for
migration through shared CG hooks. Each migrated feature is qualified
through the standard module.

This decision updates the implementation and qualification path in the
[RV64 retargeting plan](OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md).

## Phase and target ownership

```text
Backend driver loads cg.so
  -> CG_Init initializes registers and opens assembly emission
  -> CG_PU_Initialize establishes per-procedure state
  -> CG_Generate_Code
       -> Convert_WHIRL_To_OPs and build the machine CFG
       -> allocate registers and finalize the frame
       -> EMT_Emit_PU writes the procedure
  -> CG_PU_Finalize releases per-procedure state
  -> CG_Fini finalizes the output file
```

| Area | Owner |
| --- | --- |
| Phase lifetime, WN-to-OP dispatch, machine CFG, mandatory register allocation, frame finalization, and output-file lifetime | Shared [backend driver](../osprey/be/be/driver.cxx), [CG registration](../osprey/be/cg/init.cxx), [CG driver](../osprey/be/cg/cgdriver.cxx), and [whole-procedure CG](../osprey/be/cg/cg.cxx). |
| Global and static object layout, initializer traversal, stack slots, spill slots, size and alignment | Shared [data layout](../osprey/be/com/data_layout.cxx), [procedure entry and exit](../osprey/be/cg/calls.cxx), and [emitter](../osprey/be/cg/cgemit.cxx). The symbol, type, and initializer tables define object layout. |
| Instruction selection, dedicated register bindings, ABI-specific entry and exit, address legalization, and assembler section and relocation syntax | RV64 implements these through the existing target hooks in `osprey/be/cg/RISCV`. ELF and DWARF interfaces follow the existing `common/com` target structure. [SimpLight CG](../osprey/be/cg/SL) · [MIPS CG](../osprey/be/cg/MIPS). |
| ISA opcodes, operands, register classes, literal ranges, instruction properties, printing, ABI register roles, and processor resources | The RV64 descriptions feed the standard [target-info generators](../osprey/common/targ_info/Makefile.gbase). Shared `TI_Initialize` selects the ABI, ISA subset, and processor tuple. The ISA governs physical register availability, and the ABI governs calling-convention roles. |
| Frontend handoff | Target-matched mapped WHIRL and the existing `ir_b2a -st -src` inspection path. This decision preserves `ET_IR`, the mapped-image layout, existing opcode and type encodings, and the binary reader and writer contracts. |

Trace each required RV64 hook from its shared caller and compare it with
SimpLight, MIPS, and other relevant targets. Reuse the existing
implementation wherever the behavior and ownership agree. If shared CG
needs another target callback, define its inputs, outputs, invariants and
existing-target behavior at the shared call site, and put the
architecture-specific implementation in the target directory.

Global and static initialization follows Open64's existing initializer
records through common data layout and `Process_Initos_And_Literals` in the
shared emitter. The RV64 hooks provide assembler directives, scalar bit
representations, and relocation rules at the relevant target boundaries.
Static object offsets and byte counts come from shared layout.

## Qualification and migration

1. Build the standard `cg.so` and load it from the expected phase directory.
   Qualify the generated tables for clean reproducibility and validate
   the register, opcode, operand, instruction-printing, and resource
   contracts consumed by shared CG.
2. Bring up the leaf addition, then exercise storage and ABI boundaries.
   Start with formal operands and a return value, then stack-local
   operands and a stack-local result. Extend coverage to global operands
   and destinations, followed by a C++ template driver that exercises the
   applicable types, including complex types and `_Float16`.
3. Enroll each check in OpenCTI. Keep the input, mapped `.B`,
   `ir_b2a -st -src` listing, whole-procedure CG trace, assembly, linked ELF,
   and QEMU result. Qualify existing behavior at the relevant ABI and ISA
   before crediting it to the shared implementation.
4. Verify correctness in order at `-O0`, `-O1`, `-O2`, and `-O3`.
   At `-O0`, perform semantic lowering and mandatory CG work. Keep `-O1`
   optimization within a basic block. Put cross-block transformations
   that require data-flow analysis in their owning `-O2` or higher pass.

The first shared gate is RV64IM/LP64 assembly through `-S`. The harness
uses an external assembler and linker and runs the resulting static ELF
under QEMU. Integrated object, debug, and unwind output have an explicit
diagnostic boundary until the corresponding target contracts are qualified.

## Initial implementation evidence

The local candidate at `962802f839` built and loaded the standard CG module.
The generated table consistency and reproducibility checks passed. The three
OpenCTI checks below passed at both `-O0` and `-O1` on RV64IM/LP64.

| OpenCTI check | Evidence |
| --- | --- |
| `asm-add64-formals` | Two C++ formals feed an RV64 add and its return value. |
| `asm-add64-locals` | Volatile stack-local operands are loaded, added, stored, and reloaded for return. |
| `asm-shared-op-allocation` | The whole-procedure trace shows `U8ADD` expanding to `add` and assigning both operand registers. |

Each check assembled and linked the compiler's output, then tested
`0xffffffff + 1 = 0x100000000` and `UINT64_MAX + 1 = 0` under QEMU.
This gives six passing executions per optimization level. The focused
gate establishes shared-CG bring-up for these fixtures. Broader ABI,
addressing, scalar, and vector coverage follow the migration gates above.

## RV64 synchronous frame recovery (phase 1)

At all optimization levels, shared CG owns PU layout, spills, save TNs and
final OP order. The RV64 assembler path opens a frame at the function label.
The pre-instruction hook restores the body state after a preceding exit.
An optional post-instruction hook receives the allocated OP and its saved
caller TN when available. It changes the row at the next PC. Shared CG closes
the frame before switching to PU data. Variable-length exception records use
the same symbolic section placement as x86-64 and Loongson.

SimpLight and MIPS walk allocated OPs in Build_Fde_For_Proc and identify
saved registers with TN_is_save_reg. RV64 uses that ownership contract and
lets the assembler calculate PC deltas. The target tracks SP and FP relative
to the caller's stack pointer, forgets scratch addresses at block boundaries,
and resolves legalized stack stores against final layout. A save without a
known location fails compilation. No pass modifies WHIRL, schedules OPs or
adds instructions for frame recovery.

The default RV64 assembly path produces .eh_frame through .cfi directives.
Use -CG:emit_unwind_directives=off for a control. Integrated object and
debug producers retain the original diagnostic boundary. Qualification
covers synchronous exception transit through scalar LP64D frames with an
external thrower and catcher. Open64-owned landing pads, personality and
cleanup actions require separate qualification. See
test/opencti/groups/Regression/Open64/RISCV64FrameRecovery/README.md.

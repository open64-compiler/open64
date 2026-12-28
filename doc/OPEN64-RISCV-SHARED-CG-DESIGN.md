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

Shared CG owns frame recovery at every optimization level. CGSPILL
captures the original stack symbol when the save expands, before its OP
belongs to a BB. A PU-local table associates the final store with that
symbol. OP_MAP requires an attached block and a TN can be split or renamed.
The table borrows the OP and ST until CGSPILL_Finalize_For_PU. Address
expansion may replace scratch definitions and displacements. It must preserve
the save store, or a replacement must carry the same slot. Shared emission
diagnoses a tagged save without a slot or with a non-frame base.

At the function label, the common emitter uses Frame_Len from final layout.
An SP-based offset becomes offset minus frame length. An FP-based offset
is already relative to the incoming SP under this contract. The common
emitter consumes BB_entry_sp_adj_op and BB_exit_sp_adj_op and the definitions
of SP_TN and FP_TN. The exit annotation takes priority for a single-block
procedure. Caller saves use OU_storeval and TN_is_save_reg. Copies use
OP_COPY_OPND. Before an exit, remember the body rules if more blocks
follow. Emit each change after the associated OP and close the frame in
text before PU data. The assembler calculates PC deltas.

SimpLight and MIPS use these save tags and adjustment annotations in
Build_Fde_For_Proc. Their store operands retain the slot symbol. An expanded
RV64 store may have only the low displacement. The shared assembler service
preserves the slot without interpreting arithmetic instructions. Targets
select the supported ABI and map physical registers to DWARF columns.
The service assumes fixed downward-growing frames, FP at incoming SP when
established, and a stable memory OP for a save. Other producer paths keep
their existing hooks. No pass changes WHIRL, register allocation or scheduling.

The default RV64 assembly path produces .eh_frame through .cfi directives.
Use -CG:emit_unwind_directives=off for a control. Integrated object and
debug producers retain the original diagnostic boundary. Qualification
covers synchronous exception transit through scalar LP64D frames with an
external thrower and catcher. Phase 2 adds the cleanup path below. See
test/opencti/groups/Regression/Open64/RISCV64FrameRecovery/README.md.

## Shared C++ destructor cleanup and resume (phase 2)

The normal C++ frontend supplies the existing protected regions, destructor
calls, exception homes and resume operation. Its declaration for
`_Unwind_Resume` has one pointer parameter, returns void and never returns
control. No special symbol exception in call admission is needed. This is a
correction to generated runtime WHIRL at construction. It introduces no new
WHIRL operator, table field, binary contract or optimization permission.

Landing-pad entry is a continuation in a live frame. The ABI descriptions in
`osprey/common/com/<target>/targ_sim.h` supply the two dedicated input PREGs.
Shared entry/exit lowering preserves the original label and writes both
existing exception homes before calls can clobber them. x86-64 keeps RAX
and RDX. IA-64 and Loongson retain their existing mappings. RV64 uses the
first two integer parameters, a0 and a1. SimpLight and ordinary MIPS keep
their existing opt-out. The old MIPS branch was inside an inactive gate.
Shared entry generation preserves the original caller RA across a handler.
The normal allocator can keep a live pointer in a temporary or spill it.
An unused selector can die under the normal optimization rules.

The shared range writer owns protected labels, cleanup action zero and the
final table symbol. It records the symbol only when it emits an actual pad.
The shared assembler frame emitter borrows that symbol for the current
C++ procedure only, before the section switch. A procedure without scopes
skips the query. The body of the table still uses the existing INITV writer.
The assembler CFI path uses an indirect PC-relative signed four-byte C++
personality reference through one hidden weak COMDAT pointer slot per file
and a direct PC-relative signed four-byte LSDA reference. The personality
slot resets for each assembly file. No compiler-side unwinder is linked.
An explicit request to disable runtime frame rules with a retained cleanup
is rejected. Ordinary transit keeps the phase 1 control.

The x86-64 counterpart associates the FDE with the exception-table symbol in
the shared DWARF producer. The SimpLight and MIPS legacy assembly producers
describe debug frames and require a zero personality. Preserve those paths.
No landing-pad opcode, address interpreter or new exception-table builder
is required in RISCV. The tests qualify scalar LP64D cleanup and resume to a
separately compiled typed handler. Native catch selection, RTTI dispatch,
Open64-originated throw and rethrow, termination and asynchronous transfers
are separate gates.

## Typed handlers and throw expressions on RV64 LP64D

The shared clang2whirl mapper owns generated C++ ABI declarations. It builds
ordinary fixed prototypes for allocation, release, throw, rethrow, begin,
end and resume. A catch-all still calls a pointer-returning begin helper.
The handler's compound delimiter in the existing destructor stack marks
where a return leaves the catch. Evaluate a returned value before cleanup,
destroy handler locals, close the active catch, then unwind enclosing
lexical scopes. A copy of the stack serves the return edge. Fallthrough
closes the catch in the handler and exceptional exits use the EH region.
This is semantic lowering at every level. The WHIRL image format is stable.

For the assembler CFI path, shared CG uses the existing x86-64 PIC writer
for type references. The LSDA type byte 0x9b describes a signed four-byte
PC-relative displacement to a pointer slot. A null catch-all occupies four
bytes. Header and entries must use the same policy. The ordinary range and
action writers still choose the protected intervals and filters.

Shared GRA extends the MIPS handler boundary convention. A pad re-enters
the current procedure with the caller's frame intact. On register-return
targets exposing exception inputs, seed the handler with the forced entry
saves and any original caller FP save. The current PU owns those temporaries.
The handler must never recapture the link register after an unwinder call.
Saves reach the pad before normal liveness propagation. Existing uses and
allocation determine whether restores survive. This requires no CFG rewrite
or change to level controls. The MIPS GP rule stays local to its ABI.

The qualification is synchronous C++17 on RV64GC LP64D with PIC, LLVM
libc++abi and libunwind. Follow the typed cases in RISCV64FrameRecovery.
The tests cover exact matching, a catch-all, nonmatching propagation,
a nontrivial object, early return and bare rethrow.

## Inheritance and base subobjects

Keep four responsibilities separate. The shared C++ mapper initializes
an aggregate from Clang's semantic list in declaration order. Each direct
base consumes one entry ahead of the members. Its existing field descriptor
locates the destination, including nested bases. Empty bases may overlap a
member. The ordinary member walk resumes after the base descriptors.
This is source semantics for automatic aggregates and exception payloads.

The shared type builder owns Itanium RTTI for one complete type definition.
Flag 1 records distinct repeated nonvirtual subobjects. Flag 2 records a
diamond. After the first traversal of a virtual base, reaching it again
contributes the diamond bit and stops that descent. Walking its children
twice would invent another copy of each nonvirtual child. Direct public
and virtual bits and offsets still come from the existing layout service.

Shared CG writes the ordered type actions and unwind ranges. The C++ ABI
personality decides whether a publicly reachable unambiguous match exists
and supplies the adjusted view through __cxa_begin_catch. Lowering uses it
once for references, pointer values and slicing. A scalar handler return
must capture its operand before __cxa_end_catch releases the object, even
when the expression contains no call. No optimization switch controls this
lifetime rule. The existing WHIRL, register allocation and target ABI suffice.

The earlier base-adjustment control keeps construction in the peer. The
following qualification moves construction and the throw to Open64.

### Ownership of protected operations

Use the same language rules from -O0 through -O3. Clang determines the
exception specification. The WHIRL mapper owns the active PU's construction
prefix and escape policy. It saves and restores them when mapping nested
definitions. A protected call snapshots the completed prefix. A pad may be
shared only while that prefix, lexical cleanup obligations and escape policy
agree. The templates live in the PU pool. Each emitted call gets a private
tree. No WHIRL operator, file layout, backend option or runtime dependency
is added to the compiler.

1. Absolute references in Open64's virtual diamond need load-time relocation.
   The RV64 section table opts into relocatable read-only data. Shared layout
   assigns the vtable to this section before shared CG emits initializers.
   An independent peer checks adjusted addresses, payload and rethrow.
2. While constructing a nontrivial direct base or member, arm its destructor
   only after its initializer returns. Exit the body through lexical cleanups
   and then roll back completed parts in reverse order. A failed exception
   initializer must release its storage before local dispatch or propagation.
   Successful initialization transfers ownership to the runtime at the throw.
3. Local matching precedes the nonthrowing boundary. An unmatched exception
   there uses a final catch-all and std::terminate. A second exception escaping
   a cleanup runs a terminal pad without the in-progress cleanup list. A
   declared nonthrowing destructor enforces its own boundary. A potential
   escape from an ordinary function still resumes the original unwind.
4. A validated aligned stack request lowers to an ordinary WHIRL allocation
   with room for padding and an aligned pointer inside that storage. Shared
   frame layout and CG keep the caller CFA stable through SP movement. Check
   the actual call and landing PC after linking, in both relaxation modes.
5. Qualify the integrated change with the scalar ABI peer, the existing EH
   controls and the scalar C++ slice of the pinned RISC-V tests. Keep the
   compile-only and executable oracles distinct.

The tested contract covers synchronous scalar RV64GC LP64D under QEMU.
Arrays of nontrivial subobjects, delegating and inherited constructor failure,
constructor function-try-blocks, foreign exceptions, asynchronous unwinding,
RV32 EH and physical hardware require separate qualification. The tests
exercise ordinary nonthrowing boundaries and double throws. They do not
specify a universal destruction trace for all termination paths.

### Partial construction of automatic arrays

For a fixed automatic array with a potentially throwing element constructor
and nontrivial destruction, clang2whirl initializes .array.next to the base.
The element call alone owns a cleanup region. Its normal continuation advances
the cursor by the element size. A failed element never joins the completed
prefix. The pad takes the cursor as the exclusive end of the existing reverse
destructor loop, then releases older locals and continues dispatch or resume.
Once the loop finishes, the lexical array destructor owns the whole array.
The unwind loop has private labels and belongs to a single constructor pad.

The cleanup-only region supplement names the handler. Its read of the local
before assignment exposes the cursor through the existing WOPT handler chi
and call mu. The landing pad can therefore reload construction progress even
when the normal loop uses registers. This is shared frontend lowering at
every level. x86-64, SimpLight and MIPS receive the same WHIRL. Target unwind
and personality support still determine which targets can execute the test.
Regression/Open64/RISCV64FrameRecovery uses an external observer to check
the prefix, exception identity and lexical order without a catch in the PU.

### Conditionally evaluated C++ temporaries

clang2whirl owns construction progress in the current PU. A nontrivial
temporary in a conditional arm or short-circuit RHS has an ordinary local
completion flag. Clear it at the enclosing evaluation entry, arm it after
successful initialization and consume it before invoking the destructor.
Direct construction into a shared conditional result uses one flag at the
join. The flag belongs to the materialized storage. Scope extension still
uses the lexical cleanup stack. The normal expression stack can be popped
before emission of a saved landing pad, so the symbol association lives
until PU exit and is isolated during nested function emission.

The existing reverse cleanup order applies on normal and exceptional
exits. Full-expression temporaries precede older automatic locals. Compare
pad suffixes without mutating snapshots on a failed match. Keep calls on
the selected path in their own EH regions. Save an if-condition result
across pending destruction before entering either branch. A throw transfers
only its exception object. An earlier live conditional object remains owned
by the full expression.

All levels use the same frontend lowering. Handler loads of the scalar
flags feed the standard WOPT exposed-use analysis. The existing shared CG
emits the guard, protected call, frame stores and unwind transfer. The
x86-64, SimpLight and MIPS counterparts use this same producer for C++
WHIRL, subject to their own exception runtime support. The execution
contract here is the scalar RV64 OpenCTI FrameRecovery temporary family.

### Direct C++ scope exits

In clang2whirl, the destination of a direct transfer owns a prefix of
the active destructor stack. Emit_exit_cleanups walks the remaining
objects in reverse construction order before the WHIRL GOTO. It reuses
the return path, including catch release. While emitting a destructor
call, the existing EH machinery sees the objects still owed if that call
throws. Restore the stack for sibling paths. A compound ending in a direct
transfer drops its registrations without repeating the normal cleanup.

Break uses the innermost loop or switch depth. Continue skips switches.
A for initializer stays live until the shared loop exit. A direct goto
finds the innermost active owner enclosing its label using a per-function
Clang parent map. For a visited label, cap the retained prefix at its
recorded depth so jumping back over a declaration ends that lifetime.
A nested function saves and restores the enclosing function's label state.

This follows WGEN's Cleanup_To_Scope and handler exit model. x86-64,
SimpLight and MIPS share the same frontend lowering. Ordinary calls,
EH regions and branches carry the behavior at every optimization level.
The existing WOPT and CG paths consume those nodes unchanged. Coverage
here is for direct labels, compound locals and classic for initializers.

### Constructor and destructor unwind boundaries

The clang2whirl function builder and statement builder share one try scope.
Begin_try records the enclosing compound, control targets and pad count.
Finish_try attaches the protected body to the usual WHIRL try region, then
uses the existing handler list and dispatch. Special members enter before
evaluating any initializer and leave after the implicit epilogue, even for
an empty written compound. A nested ordinary try retains the enclosing
object's subobjects until execution actually leaves the special member.

Each potentially throwing call snapshots the PU's live cleanup actions.
Acquire a base or member after successful initialization. For delegation,
the target owns rollback until it returns. The delegating body then owns
one destructor for this object, using the constructor's base or complete
variant. On success, disarm constructor obligations before emitting catches.
On exit from a throwing destructor body, drain the live subobjects in
reverse order. Normal teardown pops each template before protecting its
call so an exception from that call can destroy the remaining objects once.

A function-try landing pad runs the completed subobject cleanups before
dispatch. A catch that falls through in a constructor or destructor resumes
the original exception through the same protected, nonreturning ABI call as
an explicit rethrow. The existing catch cleanup closes the catch on unwind.
Ordinary handlers keep their ordinary fallthrough behavior.

The shared mapper produces the same REGION, CALL, label and cleanup inputs
for x86-64, SimpLight, MIPS and RISC-V. The corresponding legacy producer
is WGEN_Expand_Try in osprey/wgen/wgen_stmt.cxx. WOPT and CG continue to
consume their existing region, exposed-use and landing-pad contracts. Each invocation must
produce the specified lifetime trace and preserve the propagated exception.

### C++ array lifetime and storage ownership in clang2whirl

The frontend represents a live array as the half-open range from its first
element to its first unconstructed element. Advance the cursor only after a
constructor returns. For a complete field the existing subobject action
carries its byte extent and element stride in the current procedure. Each
use expands a fresh reverse loop, including fresh labels. Decrement before
the destructor call so exceptional continuation visits only earlier live
elements. An already unwinding cleanup retains the existing terminate rule.
A C++17 same-type prvalue constructs its destination element directly.

When C++ exceptions are enabled, cc1 sets the general exception language
flag for Clang's deallocation lookup. For ordinary single-pointer delete
functions selected by Sema, the mapper registers the original allocation
address after acquisition and before initialization. The completed prefix
is younger than storage and unwinds first. Successful initialization removes
the rollback action. Explicit deletion guards null, protects destruction
with storage release and consumes the release once on either exit.

These actions use the existing cleanup stack and WHIRL exception regions at
every optimization level. The array bounds are frontend bookkeeping and
ordinary WHIRL operands. The shared frontend serves RISC-V, x86-64, SimpLight
and MIPS. WOPT and CG consume the existing calls and regions unchanged.

### By-value C++ catch parameters

A nontrivial handler copy belongs to clang2whirl. Clang selects the
constructor. The runtime query returns the address already adjusted for
the matched type. Save it across argument evaluation and use the existing
complete-object constructor emitter with the catch symbol as destination.
Place potentially throwing initialization inside the existing terminal
exception region. A failed copy terminates before handler entry.

On success, enter the catch and register the parameter destructor in the
handler compound scope beneath its body locals. Even an empty body owns
that cleanup. A reference borrows the exception. Scalar and trivial copies
keep their existing initialization path. The lexical destructor stack and
the ABI end-catch cleanup retain their ordinary exit and unwind roles.

This is common language lowering at every optimization level for RISC-V,
x86-64, SimpLight and MIPS. It reuses the existing EH region, adjusted
object and call contracts. No new WHIRL representation or target hook is
required. See catch_copy and catch_edges in the frame recovery group.

### Guarded local initialization and explicit C++ result addresses

The mapper uses the existing fixed runtime prototype builder. For an
Itanium-style function-local static, all guard operations consume a pointer
to the same guard. Call acquire even on repeat visits to preserve the
runtime's ordering guarantee. This trades a plain-load shortcut for a
runtime call. Only the acquired branch runs the initializer. The detached
abort action is present while initializer calls capture their EH pads.
A preexisting constructor region keeps its own snapshot. Wrap remaining
calls, including scalar calls, before leaving that scope. Register a
complete destructor with its receiver before publishing with release.
The guard belongs to the declaration, and cleanup snapshots belong to its PU.

For a language-required indirect result, the WHIRL type builder has
already represented the destination as pointer formal zero. The definition
returns void. The producer constructs into that address. An initializer
failure precedes result ownership. After successful construction, retain a
complete-object rollback action through temporary and local teardown.
A pad runs it after remaining lexical cleanups on exceptional exit. The
ordinary caller registers a lexical destructor only after a successful call.

The RV64 driver validates this shape at entry and call admission. ABI
classification, incoming formals and outgoing placements continue to use
the shared parameter-location machinery. In particular Get_Return_Info
must not manufacture an additional pointer for a void return. x86-64,
SimpLight and MIPS already recognize the frontend's return-to-parameter
flag in their parameter setup. Their variadic accounting belongs to those
ABIs. This change covers fixed prototypes and uses ordinary RV64 pointer
transport, without a second assignment of argument registers.

The lexical cleanup and result contracts live in clang2whirl at all
levels. Existing WHIRL operators, REGION tables, optimization scopes and
CG expansion contracts apply. The frame recovery group exercises both
ownership boundaries, mixed compiler calls and guard retry.

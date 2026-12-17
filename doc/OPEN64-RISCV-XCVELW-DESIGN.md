# XCVelw support for Open64 on RV32I/ILP32

The initial implementation covers the scalar
`__builtin_riscv_cv_elw_elw` at `-O0` under
`-march=rv32i_xcvelw -mabi=ilp32`. It reuses the merged RV32 pipeline.
Fixed-size vectors, RVV, and CORE-V packed SIMD remain deferred.

## Source and instruction contract

- The GCC 14.3.0 executable uses `unsigned int (void *)` on ILP32.
  It accepts ordinary object pointers, including signed-word and wider
  object pointers, through conversion to `void *`. Its C frontend warns
  on implicit conversions that discard pointee `const` or `volatile`.
  The C++ frontend rejects those conversions. The GCC manual spells the
  parameter `uint32_t *`. The OpenHW C builtin specification and GCC's
  executable agree on `void *`, which is the proposed source signature.
  The pointer type controls conversion at the call site. The transfer is
  always one 32-bit word. [GCC builtin manual](https://gcc.gnu.org/onlinedocs/gcc-14.2.0/gcc/CORE-V-Built-in-Functions.html) · [OpenHW builtin specification](https://github.com/openhwfoundation/core-v-sw/blob/master/specifications/corev-builtin-spec.md#listing-of-event-load-word-builtins-xcvelw)
- `cv.elw rd,imm(rs1)` reads a word at `rs1 + sign_extend(imm12)` and
  writes the result to `rd`. The instruction takes a signed byte
  displacement from −2048 through 2047. The encoding has opcode
  `0x0b` and funct3 `0b011`. On a cluster-enabled CV32E40P, an
  external Event Unit can hold the transaction pending and gate the
  core clock. The instruction can therefore participate in a device
  barrier or semaphore. A normal `lw`, a separate sleep instruction,
  or multiple narrower loads would change the observable transaction.
  [OpenHW instruction description](https://docs.openhwgroup.org/projects/cv32e40p-user-manual/en/latest/instruction_set_extensions.html#event-load-instruction) · [OpenHW Cluster Sleep Unit](https://docs.openhwgroup.org/projects/cv32e40p-user-manual/en/latest/sleep.html#pulp-cluster-extension)
- Treat the event read as observable whether or not the program uses
  its result. Keep separate calls separate and preserve conditional
  execution. Keep dependencies on the addressed memory and on
  ordered volatile device operations. XCVelw supplies no C atomic
  acquire or release operation and this design adds no implicit
  hardware fence or general compiler memory barrier. Code that
  requires additional ordering uses the platform's prescribed fences.

## GCC and LLVM observations

| Probe | Observation |
| --- | --- |
| GCC 14.3.0 at `-O0`, with a direct pointer, `p + 8`, aligned offsets at and beyond the signed 12-bit limits, a variable index, and a global address | GCC computes the full address with ordinary address instructions and uses `cv.elw rd,0(rs1)`. The original fixture uses `p + 8`, which advances by 32 bytes. |
| GCC RTL and result-discard probes | RTL uses `UNSPECV_CV_ELW` inside `unspec_volatile`. The emitted instruction survives a discarded result, occurs twice for two executed calls, and stays in the taken path of a conditional call. These observations hold at `-O0` and at `-O2` in the GCC reference. The latter probe is evidence about effects, outside the Open64 implementation checkpoint. |
| GCC device ordering probe | GCC keeps the event read between two volatile stores at `-O2`. It eliminates the overwritten, nonvolatile store to a separate `restrict` object. The event read is therefore insufficient as a general compiler memory barrier. |
| Feature and toolchain probes | GCC and Clang both define `__riscv_xcvelw` as `1000000` for the selected RV32 profile. The pinned GCC rejects the builtin under base RV32I and also under the RV64 XCVelw probe when undeclared builtins are errors. Standalone Clang 23.1.7 accepts RV32 XCVelw but reports the builtin as unknown. Its assembler encodes signed limits and zero correctly, including `0005b50b` for `cv.elw a0,0(a1)`. |

## Implementation

```text
Open64 driver and clang2whirl
  -> typed, effectful INTRINSIC_CALL in mapped ELF32 WHIRL
  -> backend driver selects ABI, ISA subset, and processor via TI_Initialize
  -> shared CG compiles the procedure and Handle_INTRINSIC_CALL expands the pointer
  -> RISCV instruction selector appends one volatile cv.elw OP
  -> shared allocation, frame finalization, and assembly emission
```

| Area | Files and ownership |
| --- | --- |
| Driver and target tuple | Extend the existing scalar profile pattern in `osprey/driver/{OPTIONS,opt_actions.c,opt_actions.h,phases.c}`, `osprey/common/com/RISCV64/config_targ.{h,cxx}`, and `osprey/be/be/RISCV64/driver_targ.cxx`. Admit one RV32I/ILP32 XCVelw subset and forward `+xcvelw`. Reuse the ILP32 GPR bank and mapped ELF32 format. The phase configuration supplies the subset when reading WHIRL. |
| Frontend and WHIRL | Add a feature-scoped declaration matching GCC in `osprey/clang2whirl/cc1_main.cxx` and use the existing typed intrinsic-call builder in `c2w_builtin.cxx` with normal source conversions. The AST consumer checks that the builtin is called directly, so its private declaration cannot become an external function pointer. Append an effectful `IRETURN_U4` CG intrinsic in `osprey/common/com/intrn_entry.def` and update the existing checksum in `osprey/jfe/Makefile.gbase`. Use `NOT_PURE` and `SIDEEFFECTS`, following the existing cache intrinsic pattern. Keep it outside the pure ALU/MAC descriptors. Mark the address parameter as dereferenced and retain conservative alias treatment when precise alias information is unavailable. The result-discard form still emits the call and needs no WHIRL return-preg consumer. |
| Target tables | In `osprey/common/targ_info/isa/RISCV64`, describe a single I-format operation with a 32-bit result, base GPR, and signed 12-bit offset. Reuse the load operand, pack, and print patterns. Define the generated `load`, `side_effects`, `memtrap`, and `unsafe` properties. Extend the existing processor descriptions in `osprey/common/targ_info/proc/RISCV64` with a conservative scheduling entry, without assuming a fixed device response time. |
| Target expansion | Dispatch through the existing `Exp_Intrinsic_Call` in `osprey/be/cg/RISCV/exp_atomic.cxx` before its A-extension gate. Put the event-load implementation with the target memory intrinsics in `exp_loadstore.cxx` and declare it in `expand_riscv.h`. Evaluate the address once in shared expansion, issue `cv.elw` with displacement zero, and mark the OP volatile. Use a normal result TN even when the result is unused. There is no tied destination requirement. A feature mismatch in mapped input must diagnose before appending an OP. Preserve the pointer and volatile dependency information for existing shared CG consumers. |
| SimpLight counterparts | `osprey/be/be/SL/driver_targ.cxx` uses the same `TI_Initialize` boundary. `osprey/be/cg/SL/expand.cxx` uses `Exp_SL_Intrinsic_Call` to select target intrinsics and has a separate volatile OP example. The SL generated properties classify memory and effectful operations. The external Event Unit wait is specific to XCVelw. |

Using displacement zero at this checkpoint matches GCC and avoids
introducing address folding. Out-of-range offsets and global relocations
stay with the common address and layout paths. The variable-address check
uses a byte index. The existing RV32I multiply diagnostic still applies if
address calculation lowers a scaled variable index to `MPY`. If we later fold a
displacement, the owning CG pass must preserve pointer evaluation,
relocations, and the signed immediate range.

## Acceptance checks

1. Enroll the original GCC `cv-elw-elw-compile-1.c` and focused C/C++
   probes in OpenCTI. Check the correct profile and ISA macro, source
   conversions, return and discard, two calls to the same address,
   conditional execution, and diagnostics for a missing extension,
   incompatible ABI, incompatible pointer qualifiers, or a function-value use.
2. Retain a source-interleaved `ir_b2a -st -src` trace for the used
   and discarded forms. Check that the memory-referencing parameter,
   effectful intrinsic, and resulting volatile load OP are visible,
   with real data dependencies on same-address memory and volatile
   stores in the machine trace.
3. Compare the original and reduced GCC `-O0` output with Open64.
   Check one `cv.elw` per executed source call without an external
   builtin relocation. Cover ordinary pointer arithmetic and aligned
   offsets `-2048`, `2044`, `-2052`, and `2048` as byte offsets.
   Use LLVM's integrated assembler for the complete instruction and
   ELF32 checks. Keep the separate signed-field probe at `-2048` and
   `2047` for the encoder.
4. Rerun the 21 scalar XCValu/XCVmac checks and the RV32I/RV64 controls
   after implementation. Qualify execution separately on a PULP
   cluster target or a simulator with an Event Unit model. Exercise
   both prompt response and a held response released by an event, and
   verify the returned word and resumed execution. Existing local
   QEMU evidence is an illegal-instruction probe for XCValu and
   supplies no evidence about XCVelw event or sleep behavior.

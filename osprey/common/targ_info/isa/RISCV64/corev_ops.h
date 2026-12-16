// Describe scalar XCValu, XCVmac, and XCVelw encodings for the RISC-V
// table generators. See doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.
// Fixed fields follow the OpenHW CV32E40P instruction set manual.
#ifndef OPEN64_RISCV_COREV_OPS_H
#define OPEN64_RISCV_COREV_OPS_H

#define CORE_V_MISC_BITS(funct7) (((funct7) << 25) | 0x302b)
#define CORE_V_NORMALIZE_BITS(funct2, funct3) (((funct2) << 30) | ((funct3) << 12) | 0x5b)

#define XCVALU_UNARY(X) \
  X(abs, CORE_V_MISC_BITS(0x28)) X(exths, CORE_V_MISC_BITS(0x30)) \
  X(exthz, CORE_V_MISC_BITS(0x31)) X(extbs, CORE_V_MISC_BITS(0x32)) \
  X(extbz, CORE_V_MISC_BITS(0x33))
#define XCVALU_BINARY(X) \
  X(sle, CORE_V_MISC_BITS(0x29)) X(sleu, CORE_V_MISC_BITS(0x2a)) \
  X(min, CORE_V_MISC_BITS(0x2b)) X(minu, CORE_V_MISC_BITS(0x2c)) \
  X(max, CORE_V_MISC_BITS(0x2d)) X(maxu, CORE_V_MISC_BITS(0x2e)) \
  X(clipr, CORE_V_MISC_BITS(0x3a)) X(clipur, CORE_V_MISC_BITS(0x3b))
#define XCVALU_CLIP_IMMEDIATE(X) \
  X(clip, CORE_V_MISC_BITS(0x38)) X(clipu, CORE_V_MISC_BITS(0x39))
#define XCVALU_NORMALIZE_IMMEDIATE(X) \
  X(addn, CORE_V_NORMALIZE_BITS(0u, 2)) X(addun, CORE_V_NORMALIZE_BITS(1u, 2)) \
  X(addrn, CORE_V_NORMALIZE_BITS(2u, 2)) X(addurn, CORE_V_NORMALIZE_BITS(3u, 2)) \
  X(subn, CORE_V_NORMALIZE_BITS(0u, 3)) X(subun, CORE_V_NORMALIZE_BITS(1u, 3)) \
  X(subrn, CORE_V_NORMALIZE_BITS(2u, 3)) X(suburn, CORE_V_NORMALIZE_BITS(3u, 3))
#define XCVALU_NORMALIZE_REGISTER(X) \
  X(addnr, CORE_V_MISC_BITS(0x40u)) X(addunr, CORE_V_MISC_BITS(0x41u)) \
  X(addrnr, CORE_V_MISC_BITS(0x42u)) X(addurnr, CORE_V_MISC_BITS(0x43u)) \
  X(subnr, CORE_V_MISC_BITS(0x44u)) X(subunr, CORE_V_MISC_BITS(0x45u)) \
  X(subrnr, CORE_V_MISC_BITS(0x46u)) X(suburnr, CORE_V_MISC_BITS(0x47u))

#define XCVMAC_REGISTER(X) \
  X(mac, CORE_V_MISC_BITS(0x48u)) X(msu, CORE_V_MISC_BITS(0x49u))
#define XCVMAC_MULTIPLY_IMMEDIATE(X) \
  X(mulsn, CORE_V_NORMALIZE_BITS(0u, 4)) X(mulhhsn, CORE_V_NORMALIZE_BITS(1u, 4)) \
  X(mulsrn, CORE_V_NORMALIZE_BITS(2u, 4)) X(mulhhsrn, CORE_V_NORMALIZE_BITS(3u, 4)) \
  X(mulun, CORE_V_NORMALIZE_BITS(0u, 5)) X(mulhhun, CORE_V_NORMALIZE_BITS(1u, 5)) \
  X(mulurn, CORE_V_NORMALIZE_BITS(2u, 5)) X(mulhhurn, CORE_V_NORMALIZE_BITS(3u, 5))
#define XCVMAC_ACCUMULATE_IMMEDIATE(X) \
  X(macsn, CORE_V_NORMALIZE_BITS(0u, 6)) X(machhsn, CORE_V_NORMALIZE_BITS(1u, 6)) \
  X(macsrn, CORE_V_NORMALIZE_BITS(2u, 6)) X(machhsrn, CORE_V_NORMALIZE_BITS(3u, 6)) \
  X(macun, CORE_V_NORMALIZE_BITS(0u, 7)) X(machhun, CORE_V_NORMALIZE_BITS(1u, 7)) \
  X(macurn, CORE_V_NORMALIZE_BITS(2u, 7)) X(machhurn, CORE_V_NORMALIZE_BITS(3u, 7))

#define XCVALU_OPS(X) XCVALU_UNARY(X) XCVALU_BINARY(X) XCVALU_CLIP_IMMEDIATE(X) \
  XCVALU_NORMALIZE_IMMEDIATE(X) XCVALU_NORMALIZE_REGISTER(X)
#define XCVMAC_OPS(X) XCVMAC_REGISTER(X) XCVMAC_MULTIPLY_IMMEDIATE(X) XCVMAC_ACCUMULATE_IMMEDIATE(X)

#define XCVELW_OPS(X) X(elw, 0x0000300bu)

#define CORE_V_TOP(name, bits) TOP_cv_##name,
#define CORE_V_ISA(name, bits) "cv_" #name,
#define CORE_V_PACK(name, bits) TOP_cv_##name, static_cast<unsigned long long>(bits),

#endif

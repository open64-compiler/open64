// Provide RV64 directives to the shared constant and initializer emitter.
// Direct object emission is gated. See doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include "defs.h"
#include "erglob.h"
#include "errors.h"
#include "config_asm.h"
#include "targ_const.h"
#include "targ_const_private.h"
#include "strtab.h"
#include "irbdata_defs.h"

// Emit the exact requested bytes, including embedded and terminal zeros.
void Targ_Emit_String(FILE *file, char *bytes, INT32 length, INTSC)
{
  for (INT32 index = 0; index < length; ++index)
    fprintf(file, "\t.byte %u\n", (unsigned)(unsigned char)bytes[index]);
}

// Emit exact scalar bit patterns. Each complex repetition emits the real
// component followed by the imaginary component using its scalar width.
// The shared initializer emitter owns the object size and section offset.
void Targ_Emit_Const(FILE *file, TCON value, BOOL add_null, INTSC count, INTSC)
{
  const TYPE_ID type = TCON_ty(value);
  for (INTSC index = 0; index < count; ++index) {
    switch (type) {
      case MTYPE_I1: case MTYPE_U1:
        fprintf(file, "\t.byte 0x%x\n", (unsigned)(TCON_v0(value) & 0xff));
        break;
      case MTYPE_I2: case MTYPE_U2:
        fprintf(file, "\t.2byte 0x%x\n", (unsigned)(TCON_v0(value) & 0xffff));
        break;
      case MTYPE_I4: case MTYPE_U4: case MTYPE_F4:
        fprintf(file, "\t.4byte 0x%x\n", (unsigned)TCON_word0(value));
        break;
      case MTYPE_I8: case MTYPE_U8: case MTYPE_F8: {
        UINT64 bits;
        if (type == MTYPE_F8) {
          const double floating = TCON_R8(value);
          memcpy(&bits, &floating, sizeof(bits));
        } else {
          bits = TCON_U8(value);
        }
        fprintf(file, "\t.8byte 0x%llx\n", (unsigned long long)bits);
        break;
      }
      case MTYPE_C4: case MTYPE_C8:
        Targ_Emit_Const(file, Extract_Complex_Real(value), FALSE, 1, 0);
        Targ_Emit_Const(file, Extract_Complex_Imag(value), FALSE, 1, 0);
        break;
      case MTYPE_STRING:
        Targ_Emit_String(file, Index_to_char_array(TCON_cp(value)),
                         TCON_len(value) + (add_null ? 1 : 0), 0);
        break;
      default:
        ErrMsg(EC_Inv_Mtype, Mtype_Name(type), "RV64 Targ_Emit_Const");
        return;
    }
  }
}

void Em_Targ_Emit_Const(void *, TCON, BOOL, INTSC)
{
  FmtAssert(FALSE, ("RV64 object constant requested after output validation"));
}

// Shared CG supplies the call-site and action records. The assembler
// encodes the integer fields, including negative action displacements.
void Targ_Emit_EH_Const(FILE *file, TCON value, BOOL add_null, INTSC count,
                        INTSC offset, INT format)
{
  // The absolute type table uses fixed-width pointers, including a null
  // catch-all. Non-null symbol relocations go through shared Write_Symoff.
  if (format == INITVFLAGS_TYPEINFO) {
    Targ_Emit_Const(file, value, add_null, count, offset);
    return;
  }
  if (!MTYPE_is_integral(TCON_ty(value))) {
    ErrMsg(EC_Inv_Mtype, Mtype_Name(TCON_ty(value)), "RISC-V Targ_Emit_EH_Const");
    return;
  }
  // The common TCON reader extends narrow values according to their type.
  const INT64 field = Targ_To_Host(value);
  for (INTSC index = 0; index < count; ++index) {
    if (format == INITVFLAGS_ACTION_REC)
      fprintf(file, "\t.sleb128\t%lld\n", (long long)field);
    else
      fprintf(file, "\t.uleb128\t%llu\n", (unsigned long long)field);
  }
}

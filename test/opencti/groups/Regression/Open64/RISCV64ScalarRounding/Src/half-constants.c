/* Observe binary16 constants at object and ABI boundaries without FP arithmetic. */
_Float16 inf_value(void) { return __builtin_inff16(); }
_Float16 huge_value(void) { return __builtin_huge_valf16(); }
_Float16 neg_inf_value(void) { return -__builtin_inff16(); }
_Float16 nan_value(void) { return __builtin_nanf16(""); }
_Float16 nan_zero_value(void) { return __builtin_nanf16("0"); }
_Float16 nan_payload_value(void) { return __builtin_nanf16("1"); }
_Float16 snan_value(void) { return __builtin_nansf16(""); }
_Float16 snan_zero_value(void) { return __builtin_nansf16("0"); }
_Float16 snan_payload_value(void) { return __builtin_nansf16("1"); }
_Float16 neg_nan_value(void) { return -__builtin_nanf16(""); }
_Float16 neg_snan_value(void) { return -__builtin_nansf16("0x2a"); }

/* A volatile halfword must retain the signaling bit and payload. */
_Float16 local_value(void)
{
  volatile _Float16 h = __builtin_nansf16("1");
  return h;
}

/* A unary sign changes only bit 15 of the stored quiet NaN. */
void store_value(volatile _Float16 *p)
{
  *p = -__builtin_nanf16("0x2a");
}

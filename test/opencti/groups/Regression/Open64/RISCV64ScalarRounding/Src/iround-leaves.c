/* Test the same ties-away operation on formal, local, global and array values. */
#ifdef TEST_F32
typedef float real;
#define IROUND __builtin_iroundf
#define BELOW_HALF 0x1.fffffep-2f
#define ABOVE_HALF 0x1.000002p-1f
#else
typedef double real;
#define IROUND __builtin_iround
#define BELOW_HALF 0x1.fffffffffffffp-2
#define ABOVE_HALF 0x1.0000000000001p-1
#endif

volatile real iround_input;
volatile int iround_output;

int round_formal(real value)
{
  return IROUND(value);
}

int round_local(real value)
{
  volatile real local = value;
  return IROUND(local);
}

int round_global(void)
{
  iround_output = IROUND(iround_input);
  return iround_output;
}

void round_array(int *out, const real *in, unsigned count)
{
  for (unsigned i = 0; i < count; ++i)
    out[i] = IROUND(in[i]);
}

// Literal inputs exercise the existing construction-time NINT constant folder.
int round_constant_below(void) { return IROUND(BELOW_HALF); }
int round_constant_above(void) { return IROUND(ABOVE_HALF); }
int round_constant_negative_below(void) { return IROUND(-BELOW_HALF); }
int round_constant_negative_above(void) { return IROUND(-ABOVE_HALF); }
int round_constant_tie(void) { return IROUND((real)-2.5); }

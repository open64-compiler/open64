/* Independent ties-away oracle with representable signed word results. */
#ifdef TEST_F32
typedef float real;
#define BELOW_HALF 0x1.fffffep-2f
#define ABOVE_HALF 0x1.000002p-1f
#define MAX_INPUT 2147483520.0f
#define MAX_RESULT 2147483520
#else
typedef double real;
#define BELOW_HALF 0x1.fffffffffffffp-2
#define ABOVE_HALF 0x1.0000000000001p-1
#define MAX_INPUT 2147483646.5
#define MAX_RESULT 2147483647
#endif

extern volatile real iround_input;
extern volatile int iround_output;
extern int round_formal(real), round_local(real), round_global(void);
extern void round_array(int *, const real *, unsigned);
extern int round_constant_below(void), round_constant_above(void);
extern int round_constant_negative_below(void), round_constant_negative_above(void);
extern int round_constant_tie(void);

struct sample {
  real input;
  int result;
};

static const struct sample cases[] = {
  {-2147483648.0, (-2147483647 - 1)},
  {-3.5, -4}, {-2.5, -3}, {-1.5, -2}, {-1.25, -1},
  {-ABOVE_HALF, -1}, {-0.5, -1}, {-BELOW_HALF, 0},
  {-0.25, 0}, {-0.0, 0}, {0.0, 0}, {0.25, 0},
  {BELOW_HALF, 0}, {0.5, 1}, {ABOVE_HALF, 1},
  {1.25, 1}, {1.5, 2}, {2.5, 3}, {3.5, 4}, {MAX_INPUT, MAX_RESULT}
};

enum { count = sizeof(cases) / sizeof(cases[0]) };

/* The static ties-away selector must not consume or modify the dynamic mode. */
static int verify(void)
{
  unsigned saved_mode;
  __asm__ volatile("frrm %0" : "=r"(saved_mode));
  real input[count];
  int output[count];
  for (unsigned i = 0; i < count; ++i)
    input[i] = cases[i].input;
  for (unsigned mode = 0; mode < 5; ++mode) {
    __asm__ volatile("fsrm %0" : : "r"(mode) : "memory");
    if (round_constant_below() != 0 || round_constant_above() != 1 ||
        round_constant_negative_below() != 0 || round_constant_negative_above() != -1 ||
        round_constant_tie() != -3)
      return 9;
    round_array(output, input, count);
    for (unsigned i = 0; i < count; ++i) {
      real value = input[i];
      int expected = cases[i].result;
      if (round_formal(value) != expected || round_local(value) != expected)
        return 1;
      iround_input = value;
      if (round_global() != expected || iround_output != expected)
        return 2;
      if (output[i] != expected)
        return 3;
      unsigned actual_mode;
      __asm__ volatile("frrm %0" : "=r"(actual_mode));
      if (actual_mode != mode)
        return 4;
    }
    unsigned flags;
    __asm__ volatile("fsflags zero" : : : "memory");
    if (round_formal((real)0.5) != 1)
      return 5;
    __asm__ volatile("frflags %0" : "=r"(flags) : : "memory");
    if (flags != 1)
      return 6;
    __asm__ volatile("fsflags zero" : : : "memory");
    if (round_formal((real)2.0) != 2)
      return 7;
    __asm__ volatile("frflags %0" : "=r"(flags) : : "memory");
    if (flags != 0)
      return 8;
  }
  __asm__ volatile("fsrm %0" : : "r"(saved_mode) : "memory");
  return 0;
}

void _start(void)
{
  register long status __asm__("a0") = verify();
  register long syscall __asm__("a7") = 93;
  __asm__ volatile("ecall" : : "r"(status), "r"(syscall) : "memory");
  __builtin_unreachable();
}

/* Independent finite-value and FP-mode oracle, compiled by GCC. */
extern int iceil_d(double), iceil_s(float);
extern int ifloor_d(double), ifloor_s(float);
extern int irint_d(double), irint_s(float);
extern long long llceil_d(double), llceil_s(float);
extern long long llfloor_d(double), llfloor_s(float);

struct sample {
  double input;
  int ceil_value;
  int floor_value;
  int rounded[5];
};

static const struct sample samples[] = {
  {-3.0, -3, -3, {-3, -3, -3, -3, -3}},
  {-2.5, -2, -3, {-2, -2, -3, -2, -3}},
  {-1.5, -1, -2, {-2, -1, -2, -1, -2}},
  {-0.5, 0, -1, {0, 0, -1, 0, -1}},
  {-0.25, 0, -1, {0, 0, -1, 0, 0}},
  {-0.0, 0, 0, {0, 0, 0, 0, 0}},
  {0.25, 1, 0, {0, 0, 0, 1, 0}},
  {0.5, 1, 0, {0, 0, 0, 1, 1}},
  {1.5, 2, 1, {2, 1, 1, 2, 2}},
  {2.5, 3, 2, {2, 2, 2, 3, 3}},
  {3.0, 3, 3, {3, 3, 3, 3, 3}}
};

/* Exercise every result width, input precision and rounding direction. */
static int verify_rounding(void)
{
  unsigned old_frm;
  __asm__ volatile("frrm %0" : "=r"(old_frm));
  for (unsigned mode = 0; mode < 5; ++mode) {
    __asm__ volatile("fsrm %0" : : "r"(mode) : "memory");
    for (unsigned i = 0; i < sizeof(samples) / sizeof(samples[0]); ++i) {
      const struct sample *s = &samples[i];
      double d = s->input;
      float f = (float)d;
      if (iceil_d(d) != s->ceil_value || iceil_s(f) != s->ceil_value ||
          llceil_d(d) != s->ceil_value || llceil_s(f) != s->ceil_value)
        return 1;
      if (ifloor_d(d) != s->floor_value || ifloor_s(f) != s->floor_value ||
          llfloor_d(d) != s->floor_value || llfloor_s(f) != s->floor_value)
        return 2;
      if (irint_d(d) != s->rounded[mode] || irint_s(f) != s->rounded[mode])
        return 3;
      unsigned actual_frm;
      __asm__ volatile("frrm %0" : "=r"(actual_frm));
      if (actual_frm != mode)
        return 4;
    }
    if (llceil_d(4294967296.25) != 4294967297LL ||
        llfloor_d(-4294967296.25) != -4294967297LL ||
        llceil_s(4294967296.0f) != 4294967296LL ||
        llfloor_s(-4294967296.0f) != -4294967296LL)
      return 5;
  }
  __asm__ volatile("fsrm %0" : : "r"(old_frm) : "memory");
  return 0;
}

#ifdef REFERENCE_HOSTED
int main(void)
{
  return verify_rounding();
}
#else
void _start(void)
{
  register long status __asm__("a0") = verify_rounding();
  register long syscall __asm__("a7") = 93;
  __asm__ volatile("ecall" : : "r"(status), "r"(syscall) : "memory");
  __builtin_unreachable();
}
#endif

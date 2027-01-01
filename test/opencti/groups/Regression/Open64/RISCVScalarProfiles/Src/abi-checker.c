extern long fold(long, long, long, long, long, long, long, long);
#ifdef ABI_SINGLE
extern float blend(long, float, long, float);
#endif

/* The caller and the callee are compiled by different toolchains. */
int main(void)
{
  if (fold(1, 2, 3, 4, 5, 6, 7, 8) != 36) return 1;
#ifdef ABI_SINGLE
  if (blend(7, 1.25f, 11, 2.5f) != 3.75f) return 2;
#endif
  return 0;
}

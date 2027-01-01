/* Exercise the integer register limit using values that survive a call. */
long
fold(long a, long b, long c, long d, long e, long f, long g, long h)
{
  return a + b + c + d + e + f + g + h;
}

#ifdef ABI_SINGLE
/* A named float is carried by fa0 even between two integer arguments. */
float
blend(long x, float f, long y, float g)
{
  return x == 7 && y == 11 ? f + g : f;
}
#endif

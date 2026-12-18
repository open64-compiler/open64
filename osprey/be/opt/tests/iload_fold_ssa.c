/* Regression for indirect-load folding after dead-store elimination.
 * Compile and execute with opencc -O2 and -O3 (SSA verification enabled).
 */
unsigned char buffer[501];

int f(unsigned int limit)
{
  int loc = 0, v;
  if (limit >= sizeof(buffer)) return 0;
  buffer[limit] = 33;
  v = buffer[loc];
  buffer[limit] = 32;
  return v + buffer[0];
}

/* Join two may-defs before the indirect load to exercise PHI liveness. */
int joined(unsigned int limit, int choose)
{
  int loc = 0, v;
  if (limit >= sizeof(buffer)) return 0;
  if (choose)
    buffer[limit] = 33;
  else
    buffer[limit] = 44;
  v = buffer[loc];
  buffer[limit] = 32;
  return v + buffer[0];
}

int main(void)
{
  unsigned int i;
  int choose;
  for (i = 0; i < sizeof(buffer); ++i) {
    buffer[0] = 7;
    if (f(i) != (i == 0 ? 65 : 14) || buffer[i] != 32 ||
        buffer[0] != (i == 0 ? 32 : 7)) return 1;
    for (choose = 0; choose < 2; ++choose) {
      buffer[0] = 7;
      if (joined(i, choose) != (i == 0 ? (choose ? 65 : 76) : 14) ||
          buffer[i] != 32 || buffer[0] != (i == 0 ? 32 : 7)) return 2;
    }
  }
  buffer[0] = 7;
  if (f(sizeof(buffer)) != 0 || joined(sizeof(buffer), 1) != 0 ||
      buffer[0] != 7) return 3;
  return 0;
}

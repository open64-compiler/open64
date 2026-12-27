// Check the ABI externally at the call inside the variable-sized frame.
// See doc/OPEN64-RISCV-SHARED-CG-DESIGN.md.
extern void dynamic(long, int);
static int total;
void record(int n) { total += n; }
void through(volatile char *p, long n, int mode) {
  unsigned long sp;
  asm volatile("mv %0, sp" : "=r"(sp));
  if ((sp & 15) || (long(p) & 63) || p[0] != 17 || p[n-1] != 39) throw 4;
  if (mode) throw 82;
}
int main() {
  const long sizes[] = {17, 31, 32, 2047, 2048, 4095, 4096, 8195};
  for (long size : sizes) {
    volatile unsigned long canary = 0xa631;
    total = 0;
    dynamic(size, 0);
    if (total != 65) return 81;
    total = 0;
    try { dynamic(size, 1); return 82; }
    catch (int value) {
      if (value != 82 || total != 9 || canary != 0xa631) return 83;
    }
  }
  return 0;
}

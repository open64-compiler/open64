// Compile scalar pass-through frames with Open64, one translation unit per level.
// Only the external peer owns the throw, cleanup and catch. See
// doc/OPEN64-RISCV-SHARED-CG-DESIGN.md and the unit README.md.

extern void foreign();
extern int after();
extern int mode();
extern int value();
extern double initial();
extern void touch(volatile char *);

// Control for a leaf without a saved return address.
int leaf(int x)
{
  return x + 1;
}

// Prevent a tail transfer. Either call can throw through this frame.
int cross()
{
  foreign();
  return after() + 1;
}

// Keep a value across the call in a callee-save GPR or a spill slot.
int preserved()
{
  int a = value();
  int b = value();
  int c = value();
  foreign();
  return after() + 1 + a + b + c;
}

// LP64D requires the caller's floating-point callee saves as well.
int floating()
{
  double x = initial();
  foreign();
  return after() + (x == 2.5 ? 1 : 0);
}

// Force an allocated address temporary beyond a signed 12-bit displacement.
int large()
{
  volatile char bytes[5000];
  bytes[4999] = 5;
  touch(bytes);
  foreign();
  return after() + bytes[4999] - 4;
}

// The fall-through epilogue precedes another protected call in assembly.
int split()
{
  if (mode()) return 43;
  foreign();
  if (mode()) return 39;
  return after() + 1;
}

// Recover two consecutive Open64 frames with distinct return addresses.
int nested()
{
  return cross() + 1;
}

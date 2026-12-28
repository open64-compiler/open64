// Two independent guards for doc/OPEN64-RISCV-SHARED-CG-DESIGN.md.
// The owner of a previous successful object survives a failed neighbor.
extern void observe(int);
extern void fail();
struct Stable {
  int tag;
  Stable() : tag(3) { observe(tag); }
  ~Stable() noexcept { observe(tag); }
};
struct Retry {
  static int tries;
  Retry() { observe(1); if (++tries == 1) fail(); }
};
int Retry::tries;

// No action from either initializer may survive into the last throw.
int next_id() {
  static int attempts;
  observe(4);
  if (++attempts == 1) fail();
  return 2;
}
// A later throw must not re-arm a released guard.
void exercise() {
  static Stable first;
  static Retry second;
  static int id = next_id();
  observe(id);
  fail();
}

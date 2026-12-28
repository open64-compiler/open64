// Ownership controls for doc/OPEN64-RISCV-SHARED-CG-DESIGN.md.
// Events are checked at each boundary before moving to the next object.
extern void fail();
extern void observe(int);
static int trace;
static void record(int n) { trace = trace * 10 + n; }

struct Target {
  Target(int n) { record(1); if (!n) fail(); }
  Target(bool ok) : Target(int(ok)) { record(2); }
  ~Target() noexcept { record(3); }
};

struct Part {
  int id;
  Part(int i) : id(i) {}
  ~Part() noexcept(false) {
    record(id);
    if (id == 2) fail();
  }
};

struct Pair {
  Part a, b;
  Pair() : a(1), b(2) {}
  ~Pair() noexcept(false) try { record(3); }
  catch (int) { record(4); }
};

// A failed target owns no complete object. A successful delegation
// transfers destruction to the caller. A throwing member is consumed
// before the pad destroys the remaining member and enters the handler.
void exercise() {
  try { Target a(false); }
  catch (int n) { if (n == 41) record(4); }
  if (trace != 14) observe(1);
  trace = 0;
  { Target b(true); }
  if (trace != 123) observe(2);
  trace = 0;
  try { Pair p; }
  catch (int n) { if (n == 41) record(5); }
  if (trace != 32145) observe(3);
}

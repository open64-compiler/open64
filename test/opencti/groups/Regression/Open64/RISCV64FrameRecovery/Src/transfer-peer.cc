// Observe the frozen scope transfers in doc/OPEN64-RISCV-SHARED-CG-DESIGN.md.
// Only the Open64 translation unit owns the local objects and branches.
extern void exercise();
static int events;

// The short decimal trace preserves iteration count and destruction order.
void observe(int id) { events = events * 10 + id; }

// A missing transfer or unexpected exception cannot pass the trace oracle.
int main() {
  try {
    exercise();
  } catch (...) {
    return 98;
  }
  return events == EXPECTED_TRACE ? 0 : 100 + events % 150;
}

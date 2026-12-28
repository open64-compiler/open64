// Independent observer for doc/OPEN64-RISCV-SHARED-CG-DESIGN.md.
// Open64 owns every special member. The peer supplies a single throw
// site and rejects a swallowed exception, a replacement or a wrong order.
extern void exercise();
static int events;

void observe(int digit) { events = events * 10 + digit; }
void fail() { throw 41; }

// Require a single propagation to the outer handler for the original six.
// The control exercises both continuations and handles its own exceptions.
int main() {
  int value = 0;
  try {
    exercise();
  } catch (int n) {
    value = n;
  } catch (...) {
    return 98;
  }
  if (value != (EXPECTED_EVENTS ? 41 : 0))
    return 95;
  return events == EXPECTED_EVENTS ? 0 : 100 + events % 150;
}

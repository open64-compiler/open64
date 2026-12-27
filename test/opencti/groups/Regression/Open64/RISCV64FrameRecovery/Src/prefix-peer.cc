// Independent observer for the array lifetime contract in
// doc/OPEN64-RISCV-SHARED-CG-DESIGN.md. Only Open64 manages object lifetime.
extern void exercise();
static int stop, calls, trace;

void attempt() {
  if (++calls == stop)
    throw 41;
}

void finish() {
  if (stop == 5)
    throw 42;
}

void record(int id) {
  trace = trace * 10 + id;
}

// Replay both ownership boundaries on the same stack. Exit codes identify
// the failure position and distinguish dispatch from destruction order.
int main() {
  const int expected[] = {43219, 9, 19, 219, 3219, 43219};
  for (stop = 0; stop <= 5; ++stop) {
    calls = trace = 0;
    try {
      exercise();
      if (stop)
        return 10 + stop;
    } catch (int value) {
      if (!stop || value != (stop == 5 ? 42 : 41))
        return 20 + stop;
    } catch (...) {
      return 30 + stop;
    }
    if (trace != expected[stop] || calls != (stop && stop < 5 ? stop : 4))
      return 40 + stop;
  }
  return 0;
}

// Independent observer for doc/OPEN64-RISCV-SHARED-CG-DESIGN.md.
// Mode two must reach termination with just the copy attempt recorded.
extern void exercise(int);
extern "C" void _Exit(int);
namespace std {
  using terminate_handler = void (*)();
  terminate_handler set_terminate(terminate_handler) noexcept;
}
static int mode, events;
void observe(int n) { events = events * 10 + n; }
void may_fail(int n) { if (mode == n) throw 41; }
static void finish() {
  try { throw; }
  catch (int n) { if (mode == 2 && n == 41 && events == 2) _Exit(0); }
  catch (...) {}
  _Exit(91);
}

// An outer catch detects propagation of a failed parameter initialization.
int main(int argc, char **) {
  std::set_terminate(finish);
  if (argc > 1) {
    mode = 2;
    try { exercise(mode); } catch (...) { return 93; }
    return 94;
  }
  int modes[] = {0, 1, 3, 4, 5};
  for (int i : modes) {
    mode = i;
    events = 0;
    int got = 0;
    try { exercise(mode); } catch (int n) { got = n; }
    if (got != (mode == 4 ? 41 : 0)) return 70 + i;
    if (events != (i == 0 ? 234 : i == 1 ? 44 : 21534)) return 80 + i;
  }
  return 0;
}

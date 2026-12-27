// The independently compiled observer for doc/OPEN64-RISCV-SHARED-CG-DESIGN.md
// exits only after proving the expected termination path and payload.
extern void invoke(int);
extern void internal() noexcept;
extern void boundary(int) noexcept;
extern "C" void _Exit(int);
extern "C" const void *__cxa_current_exception_type() noexcept;
namespace std {
  using terminate_handler = void (*)();
  terminate_handler set_terminate(terminate_handler) noexcept;
}
static int mode;
static int seen;
void observe(int value) { seen += value; }
void fail_at(int n) { if (n) throw n; }

// Observe the active object. An escaping throw cannot be mistaken for
// the intended noexcept or double-exception boundary.
static void finish() {
  if (!__cxa_current_exception_type()) _Exit(70);
  try { throw; }
  catch (int value) {
    if (mode == 1 && value == 1 && seen == 1) _Exit(0);
    if (mode == 2 && value == 2 && !seen) _Exit(0);
    if (mode == 3 && value == 1 && !seen) _Exit(0);
  }
  _Exit(71);
}

int main(int argc, char **argv) {
  mode = argc == 2 ? argv[1][0] - '0' : 0;
  std::set_terminate(finish);
  if (mode == 3) invoke(0);
  try {
    if (mode) invoke(mode);
    boundary(0);
    internal();
    if (seen != 2) return 72;
    invoke(0);
  } catch (int n) {
    return mode == 0 && n == 1 ? 0 : 73;
  }
  return 74;
}

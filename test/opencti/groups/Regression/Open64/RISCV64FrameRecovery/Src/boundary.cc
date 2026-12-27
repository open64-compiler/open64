// Shared function-exit policy for doc/OPEN64-RISCV-SHARED-CG-DESIGN.md.
// A throwing peer remains catchable outside a potentially throwing function.
extern void fail_at(int);
extern void observe(int);
struct Guard {
  ~Guard() noexcept;
};
Guard::~Guard() noexcept { observe(1); }

void boundary(int mode) noexcept {
  Guard guard;
  // A mismatched local handler must not let an int cross noexcept.
  try { fail_at(mode); }
  catch (long) { observe(100); }
}

void allow(int mode) noexcept(false) {
  // A mismatched local handler must not let an int cross noexcept.
  try { fail_at(mode); }
  catch (long) { observe(100); }
}

void internal() noexcept {
  try { fail_at(1); }
  catch (int value) { observe(value); }
}

struct During {
  ~During() noexcept(false);
};
During::~During() noexcept(false) { fail_at(2); }

void unwind_twice() {
  During item;
  fail_at(1);
}

void invoke(int mode) {
  if (mode == 1) boundary(1);
  if (mode == 2) unwind_twice();
  allow(1);
}

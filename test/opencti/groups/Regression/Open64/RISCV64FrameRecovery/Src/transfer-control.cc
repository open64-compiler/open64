// Independent ABI observer for doc/OPEN64-RISCV-SHARED-CG-DESIGN.md.
// This peer owns the throw and checks both sides of each transfer.
extern void split(bool);
extern void same();
extern void back();
extern void select_edge(bool);
extern void caught();
extern void interrupt_exit();
extern void initial(bool);
extern void empty_handler();
extern "C" const void *__cxa_current_exception_type() noexcept;
static int events;

// Each destructor appends exactly one digit. These traces contain at most eight digits.
void observe(int n) { events = events * 10 + n; }
void fail() { throw 41; }

// Distinct exits identify the first broken destination or unwind invariant.
int main() {
  split(true);
  if (events != 3251) return 11;
  events = 0;
  split(false);
  if (events != 43251) return 12;
  events = 0;
  same();
  if (events != 321) return 13;
  events = 0;
  back();
  if (events != 2431) return 14;
  events = 0;
  select_edge(false);
  if (events != 34234251) return 15;
  events = 0;
  select_edge(true);
  if (events != 323251) return 16;
  events = 0;
  caught();
  if (events != 35) return 17;
  events = 0;
  try {
    interrupt_exit();
    return 18;
  } catch (int n) {
    if (n != 41 || events != 21) return 19;
  } catch (...) {
    return 20;
  }
  events = 0;
  initial(true);
  if (events != 2451) return 21;
  events = 0;
  initial(false);
  if (events != 22451) return 22;
  events = 0;
  empty_handler();
  if (events != 6 || __cxa_current_exception_type()) return 23;
  return 0;
}

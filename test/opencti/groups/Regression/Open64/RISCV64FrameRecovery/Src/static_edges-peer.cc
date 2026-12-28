// Distinguish constructor failure from an ordinary later exception.
// See doc/OPEN64-RISCV-SHARED-CG-DESIGN.md for guard ownership.
extern void exercise();
static int seen;
void observe(int n) { seen = 10 * seen + n; }
void fail() { throw 41; }

// This executable omits the target CRT. Observe the application's own
// exit registration without changing libc++abi's internal registrations.
extern "C" {
  void *__dso_handle;
}
static void (*callback)(void *);
static void *receiver;
static int registered;
extern "C" int __wrap___cxa_atexit(void (*fn)(void *), void *obj, void *) {
  ++registered;
  callback = fn;
  receiver = obj;
  return 0;
}

// Expect one Stable, two Retry attempts and two later throws.
int main() {
  for (int i = 0; i < 4; ++i) {
    try { exercise(); return 81; }
    catch (int n) { if (n != 41) return 82; }
  }
  if (seen != 3114422) return 83;
  if (registered != 1 || !receiver || !callback) return 84;
  callback(receiver);
  return seen == 31144223 ? 0 : 85;
}

// Independent C++ ABI oracle for doc/OPEN64-RISCV-SHARED-CG-DESIGN.md.
// Check the active handler stack and object lifetime after each transition.
struct Item {
  int value;
  ~Item() noexcept;
};
extern void launch(int);
extern int dispatch(int);
extern int local_handler(int);
extern void bounce(int);
extern "C" void *__cxa_current_exception_type() noexcept;

static int destroyed;
Item::~Item() noexcept { ++destroyed; }

void foreign(int mode) {
  if (mode == 1) throw -41;
  if (mode == 2) throw 0x100000003L;
  if (mode == 3) throw Item{76};
  if (mode == 4) throw 3.5;
}

int main() {
  const int expected[] = {0, -37, -1, 77, -8};
  for (int i = 0; i <= 4; ++i) {
    if (dispatch(i) != expected[i]) return 10 + i;
    if (__cxa_current_exception_type() || destroyed != (i >= 3)) return 20 + i;
  }
  try {
    launch(1);
    return 31;
  } catch (int n) {
    if (n != -41) return 32;
  }
  try {
    launch(2);
    return 33;
  } catch (long n) {
    if (n != 0x100000003L) return 34;
  }
  try {
    launch(3);
    return 35;
  } catch (const Item &x) {
    if (x.value != 76 || destroyed != 1) return 36;
  }
  if (destroyed != 2) return 37;
  try {
    bounce(1);
    return 38;
  } catch (int n) {
    if (n != -38) return 39;
  }
  try {
    bounce(2);
    return 40;
  } catch (long n) {
    if (n != 0x100000003L) return 41;
  }
  if (local_handler(1) != -32 || __cxa_current_exception_type()) return 42;
  return 0;
}

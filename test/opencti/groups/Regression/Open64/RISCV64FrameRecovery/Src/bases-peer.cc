// Independent Clang ABI witness for doc/OPEN64-RISCV-SHARED-CG-DESIGN.md.
// Compare adjusted addresses by identity and verify object lifetime.
#include "bases.hpp"

extern "C" void *__cxa_current_exception_type() noexcept;
static int destroyed;
Life::~Life() noexcept { ++destroyed; }

Both object{{11}, {77}, 33};
void foreign(int mode) {
  if (mode == 7) throw Right{97};
  if (mode == 8) throw Left{41};
  if (mode == 1) throw Both{{11}, {77}, 33};
  if (mode == 2) throw &object;
  if (mode == 3) throw Hidden{};
  if (mode == 4) throw Repeat{{{51}}, {{63}}};
  if (mode == 5) {
    Join join;
    join.second = 51;
    join.value = 88;
    throw join;
  }
  if (mode == 6) throw Life{{11}, {77}};
}
int main() {
  try { launch(1, &object); return 30; }
  catch (const Right &r) { if (r.second != 77) return 11; }
  catch (...) { return 12; }
  try { launch(2, &object); return 30; }
  catch (Right *p) { if (p != &object) return 13; }
  catch (...) { return 14; }
  try { launch(3, &object); return 30; }
  catch (const Right &) { return 15; }
  catch (...) {}
  try { launch(4, &object); return 30; }
  catch (const Right &) { return 16; }
  catch (...) {}
  if (dispatch(0) != 0 || dispatch(1) != 77 || dispatch(7) != 97) return 17;
  if (dispatch(3) != -5 || dispatch(4) != -5) return 18;
  if (dispatch(8) != 41 || adjust() != &object) return 19;
  if (receive() != 139) return 22;
  if (slice() != 86) return 29;
  if (dispatch(6) != 77 || destroyed != 1) return 23;
  if (__cxa_current_exception_type()) return 24;
  Join join;
  try { send(&join); return 30; }
  catch (Root *p) { if (p != &join) return 25; }
  catch (...) { return 26; }
  try { launch(2, nullptr); return 30; }
  catch (Right *p) { if (p) return 27; }
  catch (...) { return 28; }
  try { bounce(); }
  catch (const Both &b) {
    if (b.first != 11 || b.second != 82 || b.tail != 33) return 20;
    return 0;
  }
  return 21;
}

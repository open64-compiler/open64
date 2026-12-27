// Independent virtual-base layout and payload observer for
// doc/OPEN64-RISCV-SHARED-CG-DESIGN.md. Neither throw site is in this TU.
struct Right { long second; };
struct Root : Right { long value; };
struct V1 : virtual Root { long first; };
struct V2 : virtual Root { long other; };
struct Join : V1, V2 {};

extern void launch();
extern long local_diamond();

int main() {
  try {
    launch();
    return 10;
  } catch (const Root &shared) {
    if (shared.second != 11 || shared.value != 22) return 11;
    try {
      throw;
    } catch (const Join &whole) {
      const Root *left = static_cast<const V1 *>(&whole);
      const Root *right = static_cast<const V2 *>(&whole);
      if (&shared != left || &shared != right) return 12;
      if (whole.first != 33 || whole.other != 44) return 13;
    }
  } catch (...) {
    return 14;
  }
  try {
    local_diamond();
  } catch (const Join &original) {
    if (original.second != 16 || original.value != 22) return 15;
    if (original.first != 33 || original.other != 44) return 16;
    return 0;
  }
  return 17;
}

// Test the shared construction and unwind paths in
// doc/OPEN64-RISCV-SHARED-CG-DESIGN.md. Only the peer catches the exception.
extern void attempt();
extern void record(int);
extern void finish();
struct Element {
  static int count;
  int id;
  Element() : id(++count) { attempt(); }
  ~Element() noexcept { record(id); }
};
int Element::count;
struct Guard {
  ~Guard() noexcept { record(9); }
};

// Keep an older lexical cleanup live while the array changes ownership.
void exercise() {
  Element::count = 0;
  Guard guard;
  Element a[4];
  finish();
}

// Storage transfer probes for doc/OPEN64-RISCV-SHARED-CG-DESIGN.md.
// The independent peer decides whether allocation or initialization fails.
extern void *allocate(unsigned long);
extern void release(void *);
extern void observe(int);
extern void fail();
extern int choose();

struct Cell {
  static int count;
  int id;
  static void *operator new(unsigned long n) { return allocate(n); }
  static void operator delete(void *p) noexcept { release(p); }
  static void *operator new[](unsigned long n) { return allocate(n); }
  static void operator delete[](void *p) noexcept { release(p); }
  Cell() : id(++count) { if (choose() == id) fail(); }
  ~Cell() noexcept(false) {
    observe(id);
    if (choose() == 6 && id == 2) fail();
  }
};
int Cell::count;

// A later throw belongs to the caller. Completed allocation must have
// transferred ownership and explicit deletion must not leave a stale pad.
void exercise() {
  Cell::count = 0;
  if (choose() == 7) {
    Cell *none = nullptr;
    delete none;
    delete[] none;
  } else if (choose() == 4) {
    Cell *cell = new Cell;
    delete cell;
  } else {
    Cell *cells = new Cell[3];
    delete[] cells;
  }
  fail();
}

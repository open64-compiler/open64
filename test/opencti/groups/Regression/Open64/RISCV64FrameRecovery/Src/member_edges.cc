// Field-array boundary controls for doc/OPEN64-RISCV-SHARED-CG-DESIGN.md.
// A nonzero field offset distinguishes this from its first array member.
extern void observe(int);
extern int choose();
extern void fail();
struct Item {
  static int count;
  int id;
  Item() : id(++count) { if (choose() == id) fail(); }
  ~Item() noexcept { observe(id); }
};
int Item::count;
struct Older {
  int tag;
  Older() : tag(4) {}
  ~Older() noexcept { observe(tag); }
};
struct Table {
  Older first;
  Item entries[3];
  Table() : first(), entries{} { if (choose() == 4) fail(); }
};

// The lexical table becomes live only once all its members have committed.
void exercise() { Item::count = 0; Table table; }

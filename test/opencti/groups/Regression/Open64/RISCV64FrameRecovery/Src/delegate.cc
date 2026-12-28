extern void observe(int); extern void fail();
struct Item {
  Item(int) { observe(1); }
  Item() : Item(1) { fail(); }
  ~Item() noexcept { observe(2); }
};
void exercise() { Item a; }

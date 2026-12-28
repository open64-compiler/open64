extern void observe(int); extern void fail();
struct Base {
  Base() { observe(1); }
  ~Base() noexcept { observe(2); }
};
struct Item : Base {
  Item() try : Base() { fail(); }
  catch (int) { observe(3); }
};
void exercise() { Item a; }

// Conditional full-expression lifetime from doc/OPEN64-RISCV-SHARED-CG-DESIGN.md.
// Only the external observer catches. No manual lifetime checks in this PU.
extern void step(int);
extern void record(int);
extern void completed(int, const void *);
extern void destroyed(int, const void *);
struct Item {
  int id;
  Item(int n) : id(n) {
    step(n);
    completed(id, this);
  }
  ~Item() noexcept(false) {
    destroyed(id, this);
    step(10 + id);
  }
};

void use(const Item &obj) {
  step(5 + obj.id);
}

// Reach the same throwing call with two, one or zero outstanding objects.
void exercise(int n) {
  (n == 1 ? (use(Item(1)), use(Item(2))) :
   n == 2 ? use(Item(3)) : (void)0), step(5);
  record(9);
}

// On a bypass even the construction side effects must be absent.
void logical(bool skip) {
  (void)(skip || (use(Item(4)), true)), step(5);
  record(9);
}

// One destination spans both branches. Older lexical ownership remains
// active even when a destructor throws on a normal expression exit.
void joined(bool left) {
  Item older(8);
  use(left ? Item(1) : Item(2)), step(5);
  record(9);
}

// Discarded values use CXXBindTemporaryExpr without reference materialization.
void discarded(bool left) {
  (left ? (void)Item(1) : (void)Item(2)), step(5);
  record(9);
}

// A scope-extended object survives the end of the use expression.
void extended(bool left) {
  Item older(8);
  const Item &chosen = left ? Item(1) : Item(2);
  use(chosen);
  step(5);
  record(9);
}

// Bypass and completion must work on successive executions of one site.
void repeated() {
  for (int n = 0; n != 3; ++n) {
    (void)(n != 1 && (use(Item(4)), true));
    record(9);
  }
}

// The RHS supplies both a throwing call and its scalar result.
extern bool accept(const Item &);
void condition(bool enabled) {
  if (enabled && accept(Item(4)))
    record(9);
  else
    record(7);
}

// Transfer only the exception object to the runtime.
void explicit_throw(bool take) {
  (take ? (use(Item(3)), throw 15) : (void)0);
  record(9);
}

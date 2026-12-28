// Handler lifetime probes for doc/OPEN64-RISCV-SHARED-CG-DESIGN.md.
// Distinguish a committed parameter from the runtime-owned exception.
extern void observe(int);
extern void may_fail(int);
struct Value {
  int id;
  Value() : id(4) {}
  Value(const Value &source) : id(source.id - 1) {
    observe(2);
    may_fail(2);
  }
  ~Value() noexcept { observe(id); }
};
struct Local { ~Local() noexcept { observe(5); } };

// Empty handlers still own the parameter. A reference borrows the object.
// A failing copy must terminate before either destructor becomes eligible.
void exercise(int mode) {
  if (mode == 0) {
    try { throw Value{}; } catch (Value v) {}
  } else if (mode == 1) {
    try { throw Value{}; } catch (const Value &v) { observe(v.id); }
  } else {
    try { throw Value{}; }
    catch (Value v) {
      Local local;
      observe(1);
      if (mode == 3) return;
      may_fail(4);
    }
  }
}

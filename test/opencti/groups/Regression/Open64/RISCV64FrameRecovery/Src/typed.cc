// Open64 PU boundaries for doc/OPEN64-RISCV-SHARED-CG-DESIGN.md.
// An independent peer owns the observable destructor and foreign exceptions.
struct Item {
  int value;
  ~Item() noexcept;
};
extern void foreign(int);

void launch(int mode) {
  if (mode == 1) throw -41;
  if (mode == 2) throw 0x100000003L;
  throw Item{76};
}

int dispatch(int mode) {
  try {
    foreign(mode);
    return 0;
  } catch (long n) {
    return int(n - 4);
  } catch (int i) {
    return i + 4;
  } catch (const Item &x) {
    return x.value + 1;
  } catch (...) {
    return -8;
  }
}

void bounce(int mode) {
  try {
    foreign(mode);
  } catch (int &value) {
    value += 3;
    throw;
  }
}

int local_handler(int mode) {
  try {
    launch(mode);
  } catch (int n) {
    return n + 9;
  }
  return -7;
}

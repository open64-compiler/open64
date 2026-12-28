// Independent destination observer for doc/OPEN64-RISCV-SHARED-CG-DESIGN.md.
// The peer supplies one result and consumes two Open64 calls.
extern void exercise();
static int seen;
void observe(int n) { seen = seen * 10 + n; }
void fail() { throw 41; }
struct Product {
  int value;
  Product(int n) : value(n) { observe(1); if (n == 6) fail(); }
  ~Product() noexcept { observe(value); }
};
Product produce(int, int);
Product from_peer(int a, int b) { return Product(a + b); }

// Distinguish the copy destination, a successful result and an unbuilt object.
int main() {
  exercise();
  if (seen != 177) return 81;
  seen = 0;
  { Product value = produce(2, 5); if (value.value != 9) return 82; }
  if (seen != 19) return 83;
  seen = 0;
  try { Product bad = produce(2, 2); return 84; }
  catch (int n) { if (n != 41) return 85; }
  return seen == 1 ? 0 : 86;
}

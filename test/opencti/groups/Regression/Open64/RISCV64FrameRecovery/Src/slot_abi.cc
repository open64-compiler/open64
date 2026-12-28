// Cross-compiler result ownership for doc/OPEN64-RISCV-SHARED-CG-DESIGN.md.
// Check result slot zero, two ordinary arguments and failed construction.
extern void observe(int);
extern void fail();
struct Product {
  int value;
  Product(int n) : value(n) { observe(1); if (n == 6) fail(); }
  ~Product() noexcept { observe(value); }
};
extern Product from_peer(int, int);
Product produce(int a, int b) { return Product(a * 2 + b); }

// A borrowed ABI slot becomes live only on normal completion.
void exercise() {
  Product local = from_peer(3, 4);
  observe(local.value);
}

extern void observe(int);
extern void fail();
struct Mark {
 int n;
 Mark(int i) : n(i) {}
 ~Mark() noexcept { observe(n); }
};
struct B { B(){} B(const B&){ observe(2); } ~B() noexcept { observe(3); } };
struct D : B {};
void exercise(){ try {throw D{};} catch (B b) { observe(1); } }

extern void observe(int);
extern void fail();
struct Mark {
 int n;
 Mark(int i) : n(i) {}
 ~Mark() noexcept { observe(n); }
};
struct B { B(){ fail(); } };
struct T { Mark a; B b; T() try : a(1),b() {} catch(int) { observe(3); } };
void exercise(){ T t; }

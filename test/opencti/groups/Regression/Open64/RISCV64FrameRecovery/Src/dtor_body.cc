extern void observe(int);
extern void fail();
struct Mark {
 int n;
 Mark(int i) : n(i) {}
 ~Mark() noexcept { observe(n); }
};
struct T { Mark a,b; T():a(1),b(2){} ~T() noexcept(false) { observe(3); fail(); } };
void exercise(){ T t; }

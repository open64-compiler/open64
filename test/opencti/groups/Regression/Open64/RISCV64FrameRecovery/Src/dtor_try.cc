extern void observe(int);
extern void fail();
struct Mark {
 int n;
 Mark(int i) : n(i) {}
 ~Mark() noexcept { observe(n); }
};
struct T { Mark a; T():a(1){} ~T() noexcept(false) try { fail(); } catch(int) { observe(2); } };
void exercise(){ T t; }

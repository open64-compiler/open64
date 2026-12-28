extern void observe(int);
extern void fail();
struct Mark {
 int n;
 Mark(int i) : n(i) {}
 ~Mark() noexcept { observe(n); }
};
struct A { A(){ observe(1); } };
void once(){static A a;}
void exercise(){ once(); once(); observe(2); }

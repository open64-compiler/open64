extern void observe(int);
extern void fail();
struct Mark {
 int n;
 Mark(int i) : n(i) {}
 ~Mark() noexcept { observe(n); }
};
struct R { R(){} ~R() noexcept { observe(2); } };
struct G { ~G() noexcept(false) { observe(1); fail(); } };
R g(){ G x; return R{}; }
void exercise(){ R r=g(); }

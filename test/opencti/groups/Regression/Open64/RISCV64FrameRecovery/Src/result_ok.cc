extern void observe(int);
extern void fail();
struct Mark {
 int n;
 Mark(int i) : n(i) {}
 ~Mark() noexcept { observe(n); }
};
struct R { R(){} ~R() noexcept { observe(2); } };
R g(){ return R{}; }
void exercise(){ R r=g(); }

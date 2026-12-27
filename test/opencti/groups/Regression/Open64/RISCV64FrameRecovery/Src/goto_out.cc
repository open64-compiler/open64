extern void observe(int);
extern void fail();
struct Mark {
 int n;
 Mark(int i) : n(i) {}
 ~Mark() noexcept { observe(n); }
};
void exercise(){ { Mark x(1); goto out; } out: observe(2); }

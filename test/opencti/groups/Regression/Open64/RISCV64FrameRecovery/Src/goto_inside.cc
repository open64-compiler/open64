extern void observe(int);
extern void fail();
struct Mark {
 int n;
 Mark(int i) : n(i) {}
 ~Mark() noexcept { observe(n); }
};
void exercise(){ Mark a(1); {Mark b(2); goto out;} out:; }

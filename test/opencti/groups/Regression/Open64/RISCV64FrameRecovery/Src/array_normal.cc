extern void observe(int);
extern void fail();
struct Mark {
 int n;
 Mark(int i) : n(i) {}
 ~Mark() noexcept { observe(n); }
};
struct A { static int count; int i; A():i(++count){} ~A() noexcept { observe(i); } };
int A::count;
struct Z { A a[3]; Z():a{} {} };
void exercise() { Z x; }

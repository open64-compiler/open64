extern void observe(int);
extern void fail();
struct Mark {
 int n;
 Mark(int i) : n(i) {}
 ~Mark() noexcept { observe(n); }
};
struct T { static int count; T(){ observe(1); if(++count==1) fail(); } };
int T::count;
void once(){ static T instance; }
void exercise(){ try { once(); } catch(int) {} once(); once(); observe(2); }

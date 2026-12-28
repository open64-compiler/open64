extern void observe(int);
extern void fail();
struct Mark {
 int n;
 Mark(int i) : n(i) {}
 ~Mark() noexcept { observe(n); }
};
extern void *allocate(unsigned long);
extern void release(void*);
struct A {
 static void *operator new(unsigned long n) { return allocate(n); }
 static void operator delete(void *p) noexcept { release(p); }
 static void *operator new[](unsigned long n) { return allocate(n); }
 static void operator delete[](void *p) noexcept { release(p); }
 static int count; int i;
 A():i(++count) { if (i==3) fail(); } ~A() noexcept { observe(i); }
};
int A::count;
void exercise(){ A *p=new A[4]; (void)p; }

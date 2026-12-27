/* Exercise the same small-record call carrier used by the original C++
   regression. LP64 uses an integer record as a scalarization control. */
#ifdef INTEGER_RECORD
struct Record { unsigned long value; };
static Record global = {42};
static bool check(Record obj) { return obj.value == global.value; }
#else
struct Empty {};
struct Record {
    Empty empty;
    struct { float value; } inner;
};
static Record global = {{}, {2.5f}};
static bool check(Record obj) { return obj.inner.value == global.inner.value; }
#endif

extern "C" int verify_record()
{
    return check(global) ? 0 : 1;
}

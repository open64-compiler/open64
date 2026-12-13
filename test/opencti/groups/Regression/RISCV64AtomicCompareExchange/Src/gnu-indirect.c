unsigned *next_object(void);
unsigned *next_expected(void);
unsigned *next_desired(void);
int next_weak(void);
int next_success_order(void);
int next_failure_order(void);

_Bool compare_indirect(void)
{
    return __atomic_compare_exchange(next_object(), next_expected(), next_desired(),
                                     next_weak(), next_success_order(), next_failure_order());
}

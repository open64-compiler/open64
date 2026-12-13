/* Capture the assignment value once, even when it comes from a call. */
int get_implicit_operand(void);
int assignment_result(_Atomic int *p)
{
    _Atomic int result = (*p = get_implicit_operand());
    return result;
}

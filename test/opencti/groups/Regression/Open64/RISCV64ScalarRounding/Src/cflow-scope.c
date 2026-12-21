/* The volatile body spans more than a B-type branch displacement. Its
   execution is a correctness obligation even when CFLOW is disabled. */
#define STEP *value += 1;
#define EIGHT STEP STEP STEP STEP STEP STEP STEP STEP
#define SIXTY_FOUR EIGHT EIGHT EIGHT EIGHT EIGHT EIGHT EIGHT EIGHT

unsigned long branch_guard(unsigned long enabled, volatile unsigned long *value)
{
    if (enabled) {
        SIXTY_FOUR SIXTY_FOUR SIXTY_FOUR SIXTY_FOUR
        SIXTY_FOUR SIXTY_FOUR SIXTY_FOUR SIXTY_FOUR
    }
    return *value;
}

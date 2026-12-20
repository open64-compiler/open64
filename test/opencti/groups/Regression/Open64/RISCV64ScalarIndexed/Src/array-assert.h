/* Freestanding check for the unchanged GCC run fixtures. Evaluate the
   expression once and report its source line to the test entry point. */
#ifndef OPEN64_SCALAR_ASSERT_H
#define OPEN64_SCALAR_ASSERT_H
extern void scalar_assert_fail(int);
#define assert(value) do { if (!(value)) scalar_assert_fail(__LINE__); } while (0)
#endif

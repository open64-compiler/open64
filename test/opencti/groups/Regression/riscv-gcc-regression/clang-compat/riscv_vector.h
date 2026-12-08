/* End the GCC regression wrapper's search if Clang lacks the RVV header.
 * See test/opencti/groups/Regression/riscv-gcc-regression/README.md.
 */
#error "This Clang frontend requires an RVV-capable resource directory for riscv_vector.h"

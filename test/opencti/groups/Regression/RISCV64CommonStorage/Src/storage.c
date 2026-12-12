unsigned int tentative;
extern unsigned int extern_then_tentative;
unsigned int extern_then_tentative;
unsigned int tentative_then_init;
unsigned int tentative_then_init = 17;
unsigned int explicit_zero = 0;
unsigned int no_common_attr __attribute__((nocommon));
unsigned int common_attr __attribute__((common));
const unsigned int const_tentative;
static unsigned int local __attribute__((used));

#ifdef CHECK_DECLARATIONS
extern unsigned int external_only;
extern unsigned int referenced_before_definition;
unsigned int *external_address = &external_only;
unsigned int *earlier_address = &referenced_before_definition;
unsigned int referenced_before_definition;
unsigned int referenced_before_definition = 29;
unsigned int incomplete_array[];
unsigned int section_override __attribute__((section(".test_data")));
#endif

#ifdef TEST_AGGREGATE
unsigned short unsupported_array[2] = { 1, 2 };
#else
signed char data_byte = -128;
short data_half = -32767;
int data_word = -2147483647;
unsigned long data_dword = 0x8877665544332211UL;
const unsigned int read_only_word = 0x10203040U;
static unsigned char local_byte __attribute__((used)) = 0xa5;
unsigned char zero_byte;
long zero_dword;
#endif

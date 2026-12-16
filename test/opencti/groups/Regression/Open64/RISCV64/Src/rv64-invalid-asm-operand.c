/* A target operand modifier must be valid even in an assembly comment. */
void bad_asm_operand(int value)
{
    __asm__("#%A0" : : "r"(value));
}

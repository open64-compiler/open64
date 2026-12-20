/* The comparison must round the XLEN operand to binary16 first. */
int compare(_Float16 *value, long input)
{
    return *value == input;
}

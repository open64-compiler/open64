/* Implicit comparison conversion must retain the integer width limit. */
int compare(_Float16 *value, long input)
{
    return *value == input;
}

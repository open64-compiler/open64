/* Narrowing from extended precision needs its own conversion contract. */
void add(_Float16 *value, long double input)
{
    *value = *value + (_Float16)input;
}

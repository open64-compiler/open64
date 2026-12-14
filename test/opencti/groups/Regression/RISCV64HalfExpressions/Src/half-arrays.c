/* Verify binary16 array bounds, initialized payloads and halfword access. */
_Float16 half_initialized[2][2] = { { 1.0f16, -0.0f16 }, { 0x1p-24f16 } };
_Float16 half_tentative[3];

_Float16 half_array_element(unsigned row, unsigned column)
{
    return half_initialized[row][column];
}

/* OpenCTI selects one address expression and one assignment operator.
   The caller owns disjoint rows and values. Return the final subscripts
   so a repeated evaluation of the destination is observable. */
int update(_Float16 *restrict *rows, _Float16 *restrict values,
           unsigned row, unsigned col)
{
#if defined(READ_STAR)
    values[col] UPDATE *rows[row];
#elif defined(READ_INDEX)
    values[col] UPDATE rows[row][col];
#elif defined(READ_OFFSET)
    values[col] UPDATE *(rows[row] + col);
#elif defined(READ_ALIAS)
    const _Float16 *alias = rows[row];
    values[col] UPDATE alias[col];
#elif defined(WRITE_STAR)
    *rows[row] UPDATE values[col];
#elif defined(WRITE_INDEX)
    rows[row][col] UPDATE values[col];
#elif defined(WRITE_LOCAL)
    _Float16 *slots[3];
    slots[row] = rows[row];
    slots[row][col] UPDATE values[col];
#elif defined(WRITE_ONCE)
    rows[row++][col++] UPDATE values[1];
#else
#error Missing scalar address expression
#endif
    return 10 * row + col;
}

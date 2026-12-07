#include "defs.h"

// Multiply two unsigned 128-bit fractions for the host quad decimal scaler.
// Inputs and output are arrays of most-significant-word-first 64-bit limbs.
// The temporary permits an output that overlaps either input.
void c_qwmultu(UINT64 *result, UINT64 *left, const UINT64 *right)
{
    UINT64 words[4] = {0, 0, 0, 0};
    int i, j;

    for (i = 1; i >= 0; --i) {
        unsigned __int128 carry = 0;
        for (j = 1; j >= 0; --j) {
            const int low_word = i + j + 1;
            const unsigned __int128 sum =
                (unsigned __int128)left[i] * right[j] + words[low_word] + carry;
            words[low_word] = (UINT64)sum;
            carry = sum >> 64;
        }
        words[i] = (UINT64)carry;
    }

    for (i = 0; i < 4; ++i) {
        result[i] = words[i];
    }
}

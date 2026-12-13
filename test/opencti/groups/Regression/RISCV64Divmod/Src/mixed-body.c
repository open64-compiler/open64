extern volatile int seen;

void mixed_body(int left, int right, int *quotient)
{
    *quotient = left / right;
    /* The word-store leaf cannot discard this separate volatile effect. */
    seen = left;
}

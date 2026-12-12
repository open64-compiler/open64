extern volatile int observer;

int mixed_arm(int parameter, int *values)
{
    if (parameter != 9) {
        values[0] = 6;
        /* An additional effect makes this arm ineligible for the word-store leaf. */
        observer = parameter;
    } else {
        values[1] = 6;
    }
    return 3;
}

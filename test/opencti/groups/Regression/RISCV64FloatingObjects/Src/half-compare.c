/* Return each binary16 predicate as a C int for the RV64GC ABI oracle. */
int half_eq(_Float16 lhs, _Float16 rhs) { return lhs == rhs; }
int half_ne(_Float16 lhs, _Float16 rhs) { return lhs != rhs; }
int half_lt(_Float16 lhs, _Float16 rhs) { return lhs < rhs; }
int half_le(_Float16 lhs, _Float16 rhs) { return lhs <= rhs; }
int half_gt(_Float16 lhs, _Float16 rhs) { return lhs > rhs; }
int half_ge(_Float16 lhs, _Float16 rhs) { return lhs >= rhs; }

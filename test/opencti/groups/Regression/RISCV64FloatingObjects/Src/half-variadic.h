#ifndef RV64_HALF_VARIADIC_H
#define RV64_HALF_VARIADIC_H

typedef unsigned long word;
typedef _Float16 (*half_variadic_fn)(_Float16, ...);

word rv_variadic_count(int count, ...);
word rv_variadic_call_count(_Float16);
word gcc_check_count(int, _Float16, int);
word gcc_variadic_count(int count, ...);

_Float16 rv_variadic_register(_Float16 tag, ...);
word rv_variadic_mixed(word, word, word, word, word, word, _Float16 tag, ...);
_Float16 rv_variadic_stack(word, word, word, word, word, word, word, word, word, _Float16 tag, ...);
_Float16 rv_variadic_indirect(half_variadic_fn, _Float16, _Float16, word);
word rv_variadic_call_mixed(_Float16, _Float16, word, _Float16);
_Float16 rv_variadic_call_stack(_Float16, _Float16, word);
word gcc_check_mixed(_Float16, _Float16, word, _Float16);
_Float16 gcc_check_half(_Float16, word, _Float16);
word gcc_variadic_mixed(word, word, word, word, word, word, _Float16 tag, ...);
_Float16 gcc_variadic_stack(word, word, word, word, word, word, word, word, word, _Float16 tag, ...);

#endif

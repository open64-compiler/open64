#!/bin/sh
# Confirm unsupported RV64 asm is diagnosed before publishing WHIRL.
set -eu
export LC_ALL=C
ulimit -c 0

case_name=${1%.case}
frontend=${OPEN64_RV64_CLANG_FRONTEND:-mapclang}
source=$(readlink -f rejected.c)
case "$case_name" in
    reject-symbol)
        define=-DTEST_SYMBOL
        expected="asm input constraint 's' requires a symbol address"
        ;;
    reject-goto)
        define=-DTEST_GOTO
        expected='does not support asm goto'
        ;;
    *) exit 2 ;;
esac

mkdir "$case_name.artifacts"
cd "$case_name.artifacts"
status=0
"$frontend" -cc1 -emit-llvm -O0 -triple riscv64-unknown-linux-gnu -target-abi lp64d \
    -target-feature +m -target-feature +a -target-feature +f -target-feature +d \
    -target-feature +c "$define" -x c "$source" -o rejected.B > frontend.log 2>&1 || status=$?
printf 'Exit status: %s\n' "$status" >> frontend.log
if [ "$status" -ne 1 ] || ! grep -Fq "$expected" frontend.log; then
    cat frontend.log >&2
    exit 1
fi
test ! -e rejected.B
test -z "$(find . -name 'rejected.B.*' -print)"

#!/bin/sh
# Exercise target admission at -O0 before any WHIRL output can be opened.
set -eu
export LC_ALL=C
ulimit -c 0

case_name=${1##*/}
. ./rv64-harness.sh
mapclang=${OPEN64_RV64_CLANG_FRONTEND:-mapclang}
source=$(readlink -f ./rv64-lp64d-add64.c)
triple=riscv64-unknown-linux-gnu

case "$case_name" in
    frontend-reject-lp64.case)
        abi=lp64
        set -- ;;
    frontend-reject-lp64f.case)
        abi=lp64f
        set -- -target-feature +f ;;
    frontend-accept-ilp32d.case)
        abi=ilp32d
        triple=riscv32-unknown-linux-gnu
        set -- -target-feature +m -target-feature +a -target-feature +f \
            -target-feature +d -target-feature +c ;;
    frontend-reject-ilp32f.case)
        abi=ilp32f
        triple=riscv32-unknown-linux-gnu
        set -- -target-feature +f ;;
    frontend-accept-lp64d.case)
        abi=lp64d
        set -- -target-feature +m -target-feature +a -target-feature +f \
            -target-feature +d -target-feature +c ;;
    *) exit 1 ;;
esac

mkdir "${case_name%.case}.artifacts"
cd "${case_name%.case}.artifacts"
set -- "$mapclang" -cc1 -emit-llvm -O0 -triple "$triple" -target-abi "$abi" \
    "$@" "$source" -o source.B.pending
printf '%s\n' "$*" > frontend-command.log
if [ "$abi" = lp64d ] || [ "$abi" = ilp32d ]; then
    run_stage frontend.log "$@"
    test -s source.B.pending
    mv source.B.pending source.B
    run_stage inspect.log "$bin_dir/ir_b2a" -st -src source.B source.T
    grep -Fq 'return a + b;' source.T
    grep -Fq 'F8ADD' source.T
    if [ "$abi" = ilp32d ]; then
        test "$(od -An -tu1 -j4 -N1 source.B | tr -d ' ')" = 1
        test "$(od -An -tu4 -j36 -N4 source.B | tr -d ' ')" = 4
    fi
else
    status=0
    "$@" > frontend.log 2>&1 || status=$?
    printf 'Exit status: %s\n' "$status" >> frontend.log
    if [ "$triple" = riscv32-unknown-linux-gnu ]; then
        expected="error: RISC-V clang2whirl requires riscv32 ILP32 or ILP32D with F/D (got '$triple', ABI '$abi')"
    else
        expected="error: RISC-V clang2whirl requires a riscv64 LP64D target or LP64 with F and D or IMAC (got '$triple', ABI '$abi')"
    fi
    if [ "$status" -ne 1 ] || ! grep -Fxq "$expected" frontend.log ||
        grep -Eq 'Stack dump:|Segmentation fault' frontend.log ||
        [ -e source.B.pending ] || [ -e source.B ]; then
        cat frontend.log >&2
        exit 1
    fi
fi

printf 'PASS %s\n' "$case_name"

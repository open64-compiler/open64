#!/bin/sh
# Require a clean rejection and preserve previously published WHIRL output.
set -eu
export LC_ALL=C
ulimit -c 0

frontend=${OPEN64_RV64_CLANG_FRONTEND:-mapclang}
source=$(readlink -f fixed-vector.c)
case_name=${1%.case}
mkdir "$case_name.artifacts"
cd "$case_name.artifacts"

check_rejection()
{
    status=0
    "$frontend" -cc1 -emit-llvm -O0 -triple riscv64-unknown-linux-gnu \
        -target-abi lp64d -target-feature +f -target-feature +d \
        -x c "$source" -o fixed-vector.B > "$1.log" 2>&1 || status=$?
    printf 'Exit status: %s\n' "$status" >> "$1.log"
    if [ "$status" -ne 1 ] ||
        ! grep -Fq 'RISC-V clang2whirl does not support fixed-size vector types' "$1.log"; then
        cat "$1.log" >&2
        exit 1
    fi
    test -z "$(find . -name 'fixed-vector.B.*' -print)"
}

check_rejection new-output
test ! -e fixed-vector.B
printf '%s\n' 'previous output' > previous-output
cp previous-output fixed-vector.B
check_rejection existing-output
cmp previous-output fixed-vector.B
mv fixed-vector.B preserved-output

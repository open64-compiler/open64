#!/bin/sh
# A rejected wide atomic must leave no mapped WHIRL or assembly.
set -eu
export LC_ALL=C
driver=${OPEN64_RV64_DRIVER:?set the Open64 driver}
frontend=${OPEN64_RV64_CLANG_FRONTEND:?set the mapclang path}
phase=${OPEN64_RV64_PHASE_DIR:?set the RV64 phase directory}
llvm=${OPEN64_RV64_LLVM_BIN:?set the standalone LLVM tools directory}
source=$(readlink -f wide.c)
stem=${1%.case}
case "$stem" in
    c11) macro=C11 ;;
    gnu-scalar) macro=GNU_SCALAR ;;
    gnu-address) macro=GNU_ADDRESS ;;
    legacy) macro=LEGACY ;;
    *) exit 2 ;;
esac
mkdir "$stem.artifacts"
cd "$stem.artifacts"
status=0
"$driver" -show -clang -O0 -S -keep -march=rv64gc -mabi=lp64d \
    "-Yf,$(dirname "$frontend")" "-Yb,$phase" "-D$macro" "$source" -o wide.s > open64.log 2>&1 || status=$?
printf '%s\n' "$status" > open64.exit
test "$status" -ne 0
test ! -e wide.B
test ! -e wide.s
grep -Fq 'RISC-V clang2whirl does not support atomic objects wider than 64 bits' open64.log

"$llvm/clang" --target=riscv64-unknown-linux-gnu -march=rv64gc -mabi=lp64d \
    -O0 -ffreestanding "-D$macro" -S -emit-llvm "$source" -o clang-reference.ll > clang.log 2>&1
grep -Eq 'load atomic i128|cmpxchg .*i128|@__atomic_load' clang-reference.ll

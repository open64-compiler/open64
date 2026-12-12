#!/bin/sh
# Verify frontend-only -O0 atomic lowering after reopening the mapped image.
set -eu
export LC_ALL=C

case "${1%.case}" in
    gnu-scalar|gnu-indirect|c11|legacy) stem=${1%.case} ;;
    *) exit 2 ;;
esac
frontend=${OPEN64_RV64_CLANG_FRONTEND:?set the mapclang path}
ir=${OPEN64_RV64_IR_TOOLS:?set the WHIRL tools directory}/ir_b2a
source=$(readlink -f "$stem.c")
verify=$(readlink -f verify-whirl.py)

mkdir "$stem.artifacts"
cd "$stem.artifacts"
"$frontend" -cc1 -emit-llvm -O0 -triple riscv64-unknown-linux-gnu -target-abi lp64d \
    -target-feature +m -target-feature +a -target-feature +f -target-feature +d \
    -target-feature +c -x c "$source" -o "$stem.B" > frontend.log 2>&1
"$ir" -st -src "$stem.B" "$stem.T" > inspect.log 2>&1
python3 "$verify" "$stem.T"

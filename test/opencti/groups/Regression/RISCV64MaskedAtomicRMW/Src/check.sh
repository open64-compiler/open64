#!/bin/sh
# Compare native subword atomics with LLVM and retain their mapped inputs.
set -eu
export LC_ALL=C
driver=${OPEN64_RV64_DRIVER:?set the Open64 driver}
frontend=${OPEN64_RV64_CLANG_FRONTEND:?set the mapclang path}
phase=${OPEN64_RV64_PHASE_DIR:?set the RV64 phase directory}
tools=${OPEN64_RV64_IR_TOOLS:?set the WHIRL tools directory}
llvm=${OPEN64_RV64_LLVM_BIN:?set the standalone LLVM tools directory}
qemu=${OPEN64_QEMU_RISCV64:-qemu-riscv64}
export LD_LIBRARY_PATH="$phase${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
source=$(readlink -f masked.c)
caller=$(readlink -f caller.c)
start=$(readlink -f start.s)
verify=$(readlink -f verify-masked.py)

clang_rv64()
{
    "$llvm/clang" --target=riscv64-unknown-linux-gnu -march=rv64gc -mabi=lp64d "$@"
}

test "$1" = masked.case
mkdir masked.artifacts
cd masked.artifacts
"$driver" -show -clang -O0 -fno-inline -S -keep -march=rv64gc -mabi=lp64d \
    "-Yf,$(dirname "$frontend")" "-Yb,$phase" -Wb,-tt14:1 -Wb,-tt41:2 "$source" -o masked.s > compile.log 2>&1
mv masked.t masked.cg.t
"$tools/ir_b2a" -st -src masked.B masked.T > inspector.log 2>&1
grep -Eq 'U4INTRINSIC_CALL .*FETCH_AND_ADD_I1' masked.T
grep -Eq 'I4INTRINSIC_CALL .*ADD_AND_FETCH_I2' masked.T
grep -Fq 'FETCH_AND_ADD_I1 -> masked_rmw_w' masked.cg.t
grep -Fq 'AND_AND_FETCH_I1 -> amoand_w_aq' masked.cg.t
clang_rv64 -O0 -S "$source" -o clang-reference.s
clang_rv64 -O0 -S -emit-llvm "$source" -o clang-reference.ll
grep -Eq 'atomicrmw add .* monotonic, align 1' clang-reference.ll
grep -Eq 'atomicrmw nand .* seq_cst, align 2' clang-reference.ll
clang_rv64 -O0 -ffreestanding -c "$caller" -o caller.o
clang_rv64 -c "$start" -o start.o
for name in masked clang-reference; do
    clang_rv64 -c "$name.s" -o "$name.o"
    "$llvm/llvm-objdump" -dr -M no-aliases "$name.o" > "$name.disassembly.txt"
    "$llvm/llvm-nm" --undefined-only "$name.o" > "$name.undefined.txt"
    test ! -s "$name.undefined.txt"
    "$llvm/ld.lld" -m elf64lriscv --no-relax -static -e _start \
        start.o caller.o "$name.o" -o "$name.elf"
    status=0
    timeout 10s "$qemu" "$name.elf" > "$name.qemu.log" 2>&1 || status=$?
    printf '%s\n' "$status" > "$name.qemu.exit"
    test "$status" -eq 0
done
python3 "$verify" masked.s clang-reference.s masked.disassembly.txt > sequences.txt

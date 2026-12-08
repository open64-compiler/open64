#!/bin/sh
# Verify an explicit WHIRL word shift and unsigned widening under both ABIs.
set -eu

abi=${1%.case}
driver=${OPEN64_RV64_DRIVER:?set the Open64 driver}
frontend=${OPEN64_RV64_CLANG_FRONTEND:?set the mapclang path}
phase=${OPEN64_RV64_PHASE_DIR:?set the RV64 phase directory}
ir=${OPEN64_RV64_IR_TOOLS:?set the WHIRL tools directory}/ir_b2a
llvm=${OPEN64_RV64_LLVM_BIN:?set the LLVM tools directory}
qemu=${OPEN64_QEMU_RISCV64:-qemu-riscv64}
source=$(readlink -f word-shift.c)
oracle=$(readlink -f start.s)
frontend_dir=$(dirname "$frontend")

mkdir "$abi.artifacts"
cd "$abi.artifacts"
"$driver" -show -keep -clang -O0 -fno-inline -S -march=rv64gc "-mabi=$abi" \
    "-Yf,$frontend_dir" "-Yb,$phase" "$source" -o word-shift.s > compile.log 2>&1
if [ -f word-shift.t ]; then mv word-shift.t word-shift.cg.t; fi
"$ir" -st -src word-shift.B word-shift.T > inspect.log 2>&1
grep -Fq 'return value >> 1;' word-shift.T
grep -Fq U4LSHR word-shift.T
grep -Fq U8U4CVT word-shift.T
grep -Eq '^[[:space:]]+srliw[[:space:]]+[^,]+,[^,]+,[[:space:]]*1$' word-shift.s
grep -Eq '^[[:space:]]+srliw[[:space:]]+[^,]+,[^,]+,[[:space:]]*31$' word-shift.s

"$llvm/clang" --target=riscv64-linux-gnu -march=rv64gc "-mabi=$abi" -mno-relax \
    -c word-shift.s -o word-shift.o > assemble.log 2>&1
"$llvm/clang" --target=riscv64-linux-gnu -march=rv64gc "-mabi=$abi" -mno-relax \
    -c "$oracle" -o start.o > start.log 2>&1
"$llvm/ld.lld" -m elf64lriscv --no-relax -static -e _start \
    -o word-shift.elf start.o word-shift.o > link.log 2>&1
"$llvm/llvm-readelf" -hlWd word-shift.elf > elf.log
grep -q 'Machine:.*RISC-V' elf.log
if grep -Eq 'INTERP|NEEDED' elf.log; then exit 1; fi
status=0
"$qemu" ./word-shift.elf > qemu.log 2>&1 || status=$?
printf 'QEMU exit status: %s\n' "$status" >> qemu.log
test "$status" -eq 0

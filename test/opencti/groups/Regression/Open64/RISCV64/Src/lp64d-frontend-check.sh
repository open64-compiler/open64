#!/bin/sh
# Compile actual C with native Clang-to-WHIRL and execute its Open64 assembly.
set -eu
export LC_ALL=C
case_name=${1##*/}
. ./rv64-harness.sh
require_rv64_compiler
require_rv64_execution_tools
mapclang=${OPEN64_RV64_CLANG_FRONTEND:-mapclang}
gcc=${OPEN64_RV64_GCC:-riscv64-linux-gnu-gcc}
sysroot=${OPEN64_RV64_SYSROOT:-}
target_root="$sysroot/usr/riscv64-linux-gnu"
if ! command -v "$mapclang" >/dev/null 2>&1 || ! command -v "$gcc" >/dev/null 2>&1 ||
   [ -z "$sysroot" ] || [ ! -f "$target_root/lib/crti.o" ]; then
    printf '%s\n' 'Native RV64 mapclang, GCC, and OPEN64_RV64_SYSROOT are required' >&2
    exit 77
fi
export LD_LIBRARY_PATH="$phase_dir${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}" LD_BIND_NOW=1

mkdir lp64d-frontend
cd lp64d-frontend
cp ../rv64-lp64d-add64.c ../rv64-lp64d-frontend-main.c .
source="$PWD/rv64-lp64d-add64.c"
set -- "$mapclang" -cc1 -triple riscv64-unknown-linux-gnu -target-abi lp64d \
    -target-feature +m -target-feature +a -target-feature +f -target-feature +d -target-feature +c
run_stage source.ast "$@" -ast-dump "$source"
grep -Fq 'BinaryOperator' source.ast
run_stage frontend.log "$@" -emit-llvm -o source.B.pending "$source"
mv source.B.pending source.B
run_stage compile.log "$driver" -show -O0 -S -fno-inline -x whirl "-Yb,$phase_dir" \
    -march=rv64gc -mabi=lp64d -Wb,-tt14:0xffffffff,-tt39:1,-tt41:3,-tt54:3 source.B -o source.s
mv source.t source.cg.t
run_stage inspector.log "$bin_dir/ir_b2a" -st -src source.B source.T
run_stage header.log "${cross}readelf" -h source.B
grep -Fq 'double-float ABI' header.log
grep -Fq 'return a + b;' source.T
grep -Fq 'F8ADD' source.T
grep -Fq 'WHIRL expression input to Convert_WHIRL_Binary_To_OPs: OPC_F8ADD' source.cg.t
grep -Eq '^[[:space:]]+fadd\.d fa0,fa0,fa1' source.s
run_stage assemble.log "${cross}as" -march=rv64gc -mabi=lp64d -o source.o source.s
run_stage link.log "$gcc" "--sysroot=$sysroot" "-B$target_root/lib/" \
    -march=rv64gc -mabi=lp64d -O2 rv64-lp64d-frontend-main.c source.o -o frontend.elf
run_stage elf.log "${cross}readelf" -hlA frontend.elf
grep -Fq '/lib/ld-linux-riscv64-lp64d.so.1' elf.log
run_stage qemu.log timeout -k 2s 20s "$qemu" -L "$target_root" ./frontend.elf
printf 'QEMU exit status: 0\n' >> qemu.log
printf 'PASS %s\n' "$case_name"

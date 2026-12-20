#!/bin/sh
# Check scalar FP modes, integer intrinsics and inline assembly at -O0.
set -eu
export LC_ALL=C
case_name=${1##*/}
. ./rv64-harness.sh
require_rv64_execution_tools
mapclang=${OPEN64_RV64_CLANG_FRONTEND:-mapclang}
export LD_LIBRARY_PATH="$phase_dir${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}" LD_BIND_NOW=1

stem=rv64-scalar-semantics
mkdir "$case_name.artifacts"
cd "$case_name.artifacts"
cp "../$stem.c" "../$stem-start.s" .
run_stage frontend.log "$mapclang" -cc1 -triple riscv64-unknown-linux-gnu -target-abi lp64d \
    -target-feature +m -target-feature +a -target-feature +f -target-feature +d -target-feature +c \
    -O0 -emit-llvm -o "$stem.B.pending" "$PWD/$stem.c"
mv "$stem.B.pending" "$stem.B"
run_stage compile.log "$driver" -O0 -S -fno-inline -x whirl "-Yb,$phase_dir" \
    -march=rv64gc -mabi=lp64d "$stem.B" -o "$stem.s"
inspect_rv64_whirl "$stem" inspector.log
for expression in I8F8TRUNC I8F8CVT I8F8CEIL I8F4FLOOR ISLESS BSWAP16 ASM_STMT; do
    grep -Fq "$expression" "$stem.T"
done
for form in 'fcvt.l.d.*rtz' 'fcvt.l.d.*dyn' 'fcvt.l.d.*rup' 'fcvt.l.s.*rdn' 'feq.d' 'flt.d'; do
    grep -Eq "$form" "$stem.s"
done
grep -Eq '^[[:space:]]*# %A0[[:space:]]*$' "$stem.s"
# The asm statements must receive floating-point register names after allocation.
fpr='f[ast]?[0-9]+'
grep -Eq "^[[:space:]]+fadd\.s $fpr, $fpr, $fpr[[:space:]]*$" "$stem.s"
grep -Eq "^[[:space:]]+fadd\.d ($fpr), \\1, $fpr[[:space:]]*$" "$stem.s"

run_stage assemble.log "${cross}as" -march=rv64gc -mabi=lp64d -mno-relax -o "$stem.o" "$stem.s"
run_stage assemble-start.log "${cross}as" -march=rv64gc -mabi=lp64d -mno-relax \
    -o "$stem-start.o" "$stem-start.s"
run_stage link.log "${cross}ld" -m elf64lriscv --no-relax -static -e _start \
    -o "$stem.elf" "$stem-start.o" "$stem.o"
run_rv64_executable "$stem.elf" rv64gc
printf 'PASS %s\n' "$case_name"

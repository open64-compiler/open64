#!/bin/sh
# Verify the driver profile, typed shared intrinsic and emitted instruction widths.
set -eu
export LC_ALL=C
. ./rv64-harness.sh

case_name=${1##*/}
case "$case_name" in
    qemu-zbb-ctz-lp64.case) abi=lp64 ;;
    qemu-zbb-ctz-lp64d.case) abi=lp64d ;;
    *) exit 2 ;;
esac
frontend=${OPEN64_RV64_CLANG_FRONTEND:?set the mapclang path}
llvm=${OPEN64_RV64_LLVM_BIN:?set the standalone LLVM tools directory}
export LD_LIBRARY_PATH="$phase_dir${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}" LD_BIND_NOW=1
stem=rv64-zbb-ctz

mkdir "$case_name.artifacts"
cd "$case_name.artifacts"
cp "../$stem.c" "../$stem-start.s" .
run_stage driver.log "$driver" -show -clang -keep -O0 -S -fno-inline \
    "-Yf,$(dirname "$frontend")" "-Yb,$phase_dir" -march=rv64gc_zbb "-mabi=$abi" \
    -Wb,-tt41:2 "$PWD/$stem.c" -o "$stem.s"
inspect_rv64_whirl "$stem" inspector.log
grep -Fq 'return __builtin_ctz(value);' "$stem.T"
grep -Fq 'return __builtin_ctzl(value);' "$stem.T"
grep -Eq 'INTRINSIC_OP.*CTZ' "$stem.T"
grep -Fq -- '-target-feature +zbb' driver.log
grep -Fq -- "-TARG:isa=rv64gc_zbb:abi=$abi:processor=generic" driver.log
grep -Eq '^[[:space:]]+ctzw[[:space:]]' "$stem.s"
grep -Eq '^[[:space:]]+ctz[[:space:]]' "$stem.s"

assemble()
{
    run_stage "$1.assemble.log" "$llvm/clang" --target=riscv64-unknown-linux-gnu \
        -march=rv64gc_zbb "-mabi=$abi" -fintegrated-as -c "$1.s" -o "$1.o"
}
assemble "$stem"
assemble "$stem-start"
run_stage disassembly.log "$llvm/llvm-objdump" -dr "$stem.o"
grep -Eq '[[:space:]]ctzw[[:space:]]' disassembly.log
grep -Eq '[[:space:]]ctz[[:space:]]' disassembly.log
run_stage link.log "$llvm/ld.lld" -m elf64lriscv --no-relax -static -e _start \
    "$stem-start.o" "$stem.o" -o "$stem.elf"
run_stage elf.log "$llvm/llvm-readelf" -h -A "$stem.elf"
grep -Eq '_zbb1p0(_|$)' elf.log
run_stage qemu.log timeout -k 2s 10s "$qemu" -cpu rv64,zbb=true "./$stem.elf"
printf 'QEMU exit status: 0\n' >> qemu.log
printf 'PASS %s\n' "$case_name"

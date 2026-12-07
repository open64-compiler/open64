#!/bin/sh
# Verify the hard-float ABI against independent GCC code and QEMU.
set -eu
export LC_ALL=C
case_name=${1##*/}
. ./rv64-harness.sh
require_rv64_compiler
require_rv64_execution_tools
gcc=${OPEN64_RV64_GCC:-riscv64-linux-gnu-gcc}
if ! command -v "$gcc" >/dev/null 2>&1; then
    printf 'Unavailable RV64 reference compiler: %s\n' "$gcc" >&2
    exit 77
fi
export LD_LIBRARY_PATH="$phase_dir${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}" LD_BIND_NOW=1

mkdir lp64d-scalar
cd lp64d-scalar
cp ../rv64-lp64d-add64.c ../rv64-lp64d-div32.c ../rv64-lp64d-scalar-start.c ../rv64-lp64d-scalar-start.s .
run_stage gcc-version.log "$gcc" --version
# Keep the small caller's constant pool in the text load segment. The
# pinned QEMU user loader misses a standalone read-only small-data segment.
run_stage gcc-caller.log "$gcc" -O2 -frounding-math -ffreestanding -fno-pic -fno-pie -msmall-data-limit=0 \
    -march=rv64gc -mabi=lp64d -mno-relax -S rv64-lp64d-scalar-start.c -o gcc-caller.s
for source in gcc-caller rv64-lp64d-scalar-start; do
    run_stage "$source-as.log" "${cross}as" -march=rv64gc -mabi=lp64d -mno-relax \
        -o "$source.o" "$source.s"
done
for stem in add64 div32; do
    run_stage "$stem-writer.log" "$bin_dir/riscv64_whirl_fixture" "--lp64d-$stem" \
        "$PWD/rv64-lp64d-$stem.c" "$stem.B.pending"
    mv "$stem.B.pending" "$stem.B"
    run_stage "$stem-header.log" "${cross}readelf" -h "$stem.B"
    grep -Fq '0x4, double-float ABI' "$stem-header.log"
    run_stage "$stem-gcc.log" "$gcc" -O2 -frounding-math -ffreestanding -fno-pic -fno-pie \
        -march=rv64gc -mabi=lp64d -mno-relax "-Dlp64d_$stem=reference_$stem" \
        -S "rv64-lp64d-$stem.c" -o "$stem-reference.s"
    run_stage "$stem-reference-as.log" "${cross}as" -march=rv64gc -mabi=lp64d -mno-relax \
        -o "$stem-reference.o" "$stem-reference.s"
done

status=0
"$driver" -O0 -S -fno-inline -x whirl "-Yb,$phase_dir" add64.B -o inconsistent.s \
    > abi-mismatch.log 2>&1 || status=$?
test "$status" -eq 2
test ! -e inconsistent.s
grep -Fq 'WHIRL image for the selected RV64 ABI' abi-mismatch.log
for stem in add64 div32; do
    inspect_rv64_whirl "$stem" "$stem-inspector.log"
done
grep -Fq 'return a + b;' add64.T
grep -Fq 'return a / b;' div32.T

for level in O0 O1 O2 O3; do
    mkdir "$level"
    (
        cd "$level"
        for stem in add64 div32; do
            run_stage "$stem-compile.log" "$driver" -show "-$level" -S -fno-inline -x whirl \
                "-Yb,$phase_dir" -march=rv64gc -mabi=lp64d \
                -Wb,-tt14:0xffffffff,-tt39:1,-tt41:3,-tt54:3 "../$stem.B" -o "$stem.s"
            mv "$stem.t" "$stem.cg.t"
            grep -Fq 'Register Assignment for BB' "$stem.cg.t"
            run_stage "$stem-as.log" "${cross}as" -march=rv64gc -mabi=lp64d -mno-relax \
                -o "$stem.o" "$stem.s"
        done
        grep -Eq '^[[:space:]]+fadd\.d fa0,fa0,fa1' add64.s
        grep -Eq '^[[:space:]]+fdiv\.s fa0,fa0,fa1' div32.s
        run_stage link.log "${cross}ld" -m elf64lriscv --no-relax -static -e _start \
            -o lp64d.elf ../rv64-lp64d-scalar-start.o ../gcc-caller.o add64.o div32.o \
            ../add64-reference.o ../div32-reference.o
        run_rv64_executable lp64d.elf rv64gc
    )
done
printf 'PASS %s\n' "$case_name"

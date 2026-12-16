#!/bin/sh
# Lower typed C++ branches through shared CG and compare the results with GCC.
set -eu

abi=${1%.case}
case "$abi" in lp64|lp64d) ;; *) exit 2 ;; esac
frontend=${OPEN64_RV64_CLANG_FRONTEND:?set the mapclang path}
resource=${OPEN64_RV64_CLANG_RESOURCE_INCLUDE:?set the Clang resource include path}
driver=${OPEN64_RV64_DRIVER:?set the Open64 driver}
phase=${OPEN64_RV64_PHASE_DIR:?set the RV64 phase directory}
ir=${OPEN64_RV64_IR_TOOLS:?set the WHIRL tools directory}/ir_b2a
cross=${OPEN64_RV64_CROSS_PREFIX:?set the cross tool prefix}
gcc=${OPEN64_RV64_GCC14:?set the GCC reference compiler}
qemu=${OPEN64_QEMU_RISCV64:-qemu-riscv64}
source=$(readlink -f word-branch.C)
caller=$(readlink -f caller.c)
start=$(readlink -f start.s)

mkdir "$abi.artifacts"
cd "$abi.artifacts"
export LD_LIBRARY_PATH="$phase${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}" LD_BIND_NOW=1

run()
{
    log=$1
    shift
    printf '%s\n' "$*" > "$log"
    if ! "$@" >> "$log" 2>&1; then
        cat "$log" >&2
        return 1
    fi
}

run frontend.log "$frontend" -cc1 -emit-llvm -O0 -triple riscv64-unknown-linux-gnu \
    -target-abi "$abi" -target-feature +m -target-feature +a -target-feature +f \
    -target-feature +d -target-feature +c -internal-isystem "$resource" -x c++ \
    "$source" -o word-branch.B.pending
mv word-branch.B.pending word-branch.B
status=0
run compile.log "$driver" -O0 -fno-inline -x whirl -S -march=rv64gc "-mabi=$abi" \
    "-Yb,$phase" -Wb,-tt14:0xffffffff,-tt54:3 word-branch.B -o word-branch.s || status=$?
if [ -f word-branch.t ]; then mv word-branch.t word-branch.cg.t; fi
run inspect.log "$ir" -st -src word-branch.B word-branch.T
test "$status" -eq 0

for type in I4 U4; do
    for relation in LT LE GT GE; do
        grep -Eq "[A-Z0-9]+${type}${relation}([[:space:]]|$)" word-branch.T
    done
done
for mnemonic in blt bge bltu bgeu; do
    grep -Eq "^[[:space:]]+$mnemonic[[:space:]]" word-branch.s
done
grep -Eq '^[[:space:]]+addiw[[:space:]].*,0([[:space:]]|$)' word-branch.s

run open64-as.log "${cross}as" -march=rv64gc "-mabi=$abi" -mno-relax -o open64.o word-branch.s
run gcc.log "$gcc" -O0 -ffreestanding -fno-stack-protector -march=rv64gc "-mabi=$abi" \
    -x c++ -c "$source" -o reference.o
run caller.log "$gcc" -O0 -ffreestanding -fno-stack-protector -march=rv64gc "-mabi=$abi" \
    -c "$caller" -o caller.o
run start.log "${cross}as" -march=rv64gc "-mabi=$abi" -mno-relax -o start.o "$start"
for variant in open64 reference; do
    run "$variant-link.log" "${cross}ld" -m elf64lriscv --no-relax -static -e _start \
        -o "$variant.elf" start.o caller.o "$variant.o"
    run "$variant-qemu.log" "$qemu" "./$variant.elf"
    printf '%s\n' 'QEMU exit status: 0' >> "$variant-qemu.log"
done

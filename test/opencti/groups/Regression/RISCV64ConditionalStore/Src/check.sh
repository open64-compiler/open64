#!/bin/sh
# Replay the original -Os fixture at the campaign's explicit -O0.
set -eu
export LC_ALL=C

driver=${OPEN64_RV64_DRIVER:?set the Open64 driver}
frontend=${OPEN64_RV64_CLANG_FRONTEND:?set the mapclang path}
phase=${OPEN64_RV64_PHASE_DIR:?set the backend phase directory}
tools=${OPEN64_RV64_IR_TOOLS:?set the WHIRL tools directory}
llvm=${OPEN64_RV64_LLVM_BIN:?set the standalone Clang and LLVM tools directory}
qemu=${OPEN64_QEMU_RISCV64:-qemu-riscv64}
export LD_LIBRARY_PATH="$phase${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
frontend_dir=$(dirname "$frontend")
stem=${1%.case}
start=$(readlink -f start.s)
harness=$(readlink -f check-offsets.c)
case "$stem" in
    gcse-const-o0)
        suite=${OPEN64_GCC_RISCV_TESTSUITE:?import GCC 14.3 and set its testsuite path}
        source=$(readlink -f "$suite/gcc.target/riscv/gcse-const.c")
        ;;
    reject-mixed-arm) source=$(readlink -f mixed-arm.c) ;;
    *) exit 2 ;;
esac

compile()
{
    "$driver" -show -clang -O0 -S -keep -fno-inline -march=rv64gc -mabi=lp64d \
        "-Yf,$frontend_dir" "-Yb,$phase" "$@"
}

clang_rv64()
{
    "$llvm/clang" --target=riscv64-unknown-linux-gnu -march=rv64gc -mabi=lp64d "$@"
}

mkdir "$stem.artifacts"
cd "$stem.artifacts"
if [ "$stem" = reject-mixed-arm ]; then
    status=0
    compile "$source" -o mixed-arm.s > compile.log 2>&1 || status=$?
    test "$status" -eq 2
    grep -Fq 'RV64 CG requires one word store per conditional arm and a shared exit' compile.log
    test ! -e mixed-arm.s
    "$tools/ir_b2a" -st -src mixed-arm.B mixed-arm.T > inspector.log 2>&1
    grep -Fq 'observer = parameter;' mixed-arm.T
    grep -Eq '^[[:space:]]+I4STID.*observer' mixed-arm.T
    exit
fi

grep -Fq 'dg-options "-Os"' "$source"
compile -Wb,-tt14:1 -Wb,-tt41:2 "$source" -o gcse-const.s > compile.log 2>&1
mv gcse-const.t gcse-const.cg.t
"$tools/ir_b2a" -st -src gcse-const.B gcse-const.T > inspector.log 2>&1
grep -Fq 'if (p!=9)' gcse-const.T
grep -Eq '^[[:space:]]+I4ISTORE 0[[:space:]]' gcse-const.T
grep -Eq '^[[:space:]]+I4ISTORE 4[[:space:]]' gcse-const.T
grep -Eq '^[[:space:]]+I4RETURN_VAL[[:space:]]' gcse-const.T
grep -Fq 'Right before CG_Generate_Code (PU)' gcse-const.cg.t
grep -Eq 'RV64 -O0 conditional word stores: .*FALSEBR -> beq$' gcse-const.cg.t
test "$(grep -Fc 'RV64 shared word store: ISTORE -> sw' gcse-const.cg.t)" -eq 2

test "$(grep -Ec '^[[:space:]]*addi[[:space:]]+[^,]+,zero,6$' gcse-const.s)" -eq 2
test "$(grep -Ec '^[[:space:]]*sw[[:space:]]' gcse-const.s)" -eq 2
grep -Eq '^[[:space:]]*sw[[:space:]]+[^,]+,0\(a1\)$' gcse-const.s
grep -Eq '^[[:space:]]*sw[[:space:]]+[^,]+,4\(a1\)$' gcse-const.s
grep -Eq '^[[:space:]]*addi[[:space:]]+a0,zero,3$' gcse-const.s

clang_rv64 -O0 -S "$source" -o clang-reference.s > reference.log 2>&1
for name in gcse-const clang-reference; do
    clang_rv64 -fintegrated-as -c "$name.s" -o "$name.o" > "$name.assemble.log" 2>&1
    "$llvm/llvm-readelf" -h -A "$name.o" > "$name.elf.txt"
    grep -Eq 'Flags:.*double-float ABI' "$name.elf.txt"
    sed -n 's/^[[:space:]]*Value: \(rv64.*\)/\1/p' "$name.elf.txt" > "$name.isa.txt"
    test -s "$name.isa.txt"
done
cmp gcse-const.isa.txt clang-reference.isa.txt

clang_rv64 -fintegrated-as -c "$start" -o start.o > start.assemble.log 2>&1
clang_rv64 -O0 -ffreestanding -fno-stack-protector -c "$harness" -o check-offsets.o \
    > harness.compile.log 2>&1
for name in gcse-const clang-reference; do
    "$llvm/ld.lld" -m elf64lriscv --no-relax -static -e _start \
        start.o check-offsets.o "$name.o" -o "$name.elf" > "$name.link.log" 2>&1
    status=0
    timeout 10s "$qemu" "$name.elf" > "$name.qemu.log" 2>&1 || status=$?
    printf '%s\n' "$status" > "$name.qemu.exit"
    test "$status" -eq 0
done

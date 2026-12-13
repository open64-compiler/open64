#!/bin/sh
# Verify the original signed divmod fixture against Clang and QEMU.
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
harness=$(readlink -f check-divmod.c)
case "$stem" in
    divmod-1)
        suite=${OPEN64_GCC_RISCV_TESTSUITE:?import GCC 14.3 and set its testsuite path}
        source=$(readlink -f "$suite/gcc.target/riscv/divmod-1.c")
        ;;
    reject-mixed-body) source=$(readlink -f mixed-body.c) ;;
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
if [ "$stem" = reject-mixed-body ]; then
    status=0
    compile "$source" -o mixed-body.s > compile.log 2>&1 || status=$?
    test "$status" -eq 2
    grep -Fq 'RV64 CG requires a direct typed address in a register formal' compile.log
    test ! -e mixed-body.s
    "$tools/ir_b2a" -st -src mixed-body.B mixed-body.T > inspector.log 2>&1
    grep -Fq 'seen = left;' mixed-body.T
    grep -Eq '^[[:space:]]+I4STID.*seen' mixed-body.T
    exit
fi

compile -Wb,-tt41:2 "$source" -o divmod-1.s > compile.log 2>&1
mv divmod-1.t divmod-1.cg.t
"$tools/ir_b2a" -st -src divmod-1.B divmod-1.T > inspector.log 2>&1
grep -Fq '*c = a / b;' divmod-1.T
grep -Fq '*d = a % b;' divmod-1.T
grep -Eq '^[[:space:]]+I4DIV([[:space:]]|$)' divmod-1.T
grep -Eq '^[[:space:]]+I4REM([[:space:]]|$)' divmod-1.T
test "$(grep -Ec '^[[:space:]]+I4ISTORE[[:space:]]' divmod-1.T)" -eq 2
grep -Eq '^WHIRL expression input to Convert_WHIRL_Binary_To_OPs: .*I4DIV$' divmod-1.cg.t
grep -Eq '^WHIRL expression input to Convert_WHIRL_Binary_To_OPs: .*I4REM$' divmod-1.cg.t
test "$(grep -Fc 'RV64 shared word store: ISTORE -> sw' divmod-1.cg.t)" -eq 2

clang_rv64 -O0 -S "$source" -o clang-reference.s > reference.log 2>&1
for name in divmod-1 clang-reference; do
    test "$(grep -Ec '^[[:space:]]+divw[[:space:]]' "$name.s")" -eq 1
    test "$(grep -Ec '^[[:space:]]+remw[[:space:]]' "$name.s")" -eq 1
    clang_rv64 -fintegrated-as -c "$name.s" -o "$name.o" > "$name.assemble.log" 2>&1
    "$llvm/llvm-readelf" -h -A "$name.o" > "$name.elf.txt"
    grep -Eq 'Flags:.*double-float ABI' "$name.elf.txt"
    sed -n 's/^[[:space:]]*Value: \(rv64.*\)/\1/p' "$name.elf.txt" > "$name.isa.txt"
    test -s "$name.isa.txt"
done
cmp divmod-1.isa.txt clang-reference.isa.txt
printf '%s\n' divw sw remw sw > expected.order
awk '$1 == "divw" || $1 == "remw" || $1 == "sw" { print $1 }' divmod-1.s > divmod-1.order
cmp expected.order divmod-1.order

clang_rv64 -fintegrated-as -c "$start" -o start.o > start.assemble.log 2>&1
clang_rv64 -O0 -ffreestanding -fno-stack-protector -c "$harness" -o check-divmod.o \
    > harness.compile.log 2>&1
for name in divmod-1 clang-reference; do
    "$llvm/ld.lld" -m elf64lriscv --no-relax -static -e _start \
        start.o check-divmod.o "$name.o" -o "$name.elf" > "$name.link.log" 2>&1
    status=0
    timeout 10s "$qemu" "$name.elf" > "$name.qemu.log" 2>&1 || status=$?
    printf '%s\n' "$status" > "$name.qemu.exit"
    test "$status" -eq 0
done

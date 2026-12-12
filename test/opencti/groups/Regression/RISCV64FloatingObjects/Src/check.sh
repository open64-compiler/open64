#!/bin/sh
# Verify RV64 mapped complex values and exact floating object storage.
set -eu
export LC_ALL=C
ulimit -c 0

frontend=${OPEN64_RV64_CLANG_FRONTEND:?set the mapclang path}
tools=${OPEN64_RV64_IR_TOOLS:?set the WHIRL tools directory}
stem=${1%.case}
start=$(readlink -f start.s)
oracle=$(readlink -f oracle.c)
set --
case "$stem" in
    complex-constructor) source=$(readlink -f construct.c) ;;
    reject-complex-half) source=$(readlink -f rejected.c) ;;
    reject-complex-long-double) source=$(readlink -f rejected.c); set -- -DTEST_LONG_DOUBLE ;;
    complex-globals) source=$(readlink -f complex-globals.c) ;;
    half-copy) source=$(readlink -f copy-half.c) ;;
    *) exit 2 ;;
esac

mkdir "$stem.artifacts"
cd "$stem.artifacts"

case "$stem" in
    complex-constructor|reject-*)
        status=0
        "$frontend" -cc1 -emit-llvm -O0 -triple riscv64-unknown-linux-gnu -target-abi lp64d \
            -target-feature +m -target-feature +a -target-feature +f -target-feature +d \
            -target-feature +c -x c "$@" "$source" -o "$stem.B" > frontend.log 2>&1 || status=$?
        printf 'Exit status: %s\n' "$status" >> frontend.log
        if [ "$stem" != complex-constructor ]; then
            test "$status" -eq 1
            test ! -e "$stem.B"
            test -z "$(find . -name "$stem.B.*" -print)"
            grep -Fq 'supports complex values with float or double components' frontend.log
            exit
        fi
        test "$status" -eq 0
        "$tools/ir_b2a" -st -src "$stem.B" "$stem.T" > inspect.log 2>&1
        grep -Fq 'return __builtin_complex(real, imag);' "$stem.T"
        test "$(grep -c '^[[:space:]]*C8PAIR' "$stem.T")" -eq 2
        test "$(grep -c '^[[:space:]]*F8CALL.*get_real' "$stem.T")" -eq 1
        test "$(grep -c '^[[:space:]]*F8CALL.*get_imag' "$stem.T")" -eq 1
        exit
        ;;
esac

driver=${OPEN64_RV64_DRIVER:?set the Open64 driver}
phase=${OPEN64_RV64_PHASE_DIR:?set the backend phase directory}
llvm=${OPEN64_RV64_LLVM_BIN:?set the standalone Clang and LLVM tools directory}
qemu=${OPEN64_QEMU_RISCV64:-qemu-riscv64}
export LD_LIBRARY_PATH="$phase${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"

object=$(basename "$source" .c)
"$driver" -show -clang -O0 -fno-inline -S -keep -march=rv64gc -mabi=lp64d \
    "-Yf,$(dirname "$frontend")" "-Yb,$phase" -Wb,-tt41:2 "$source" -o "$object.s" > compile.log 2>&1
test ! -f "$object.t" || mv "$object.t" "$object.cg.t"
"$tools/ir_b2a" -st -src "$object.B" "$object.T" > inspect.log 2>&1
case "$stem" in
    complex-globals)
        grep -Fq 'Variable of type .predef_C8' "$object.T"
        grep -Eq 'C8: *1\.5000+[ ,]+2\.7500+' "$object.T"
        grep -Fq '.size c4_data,8' "$object.s"
        grep -Fq '.size c8_data,16' "$object.s"
        ;;
    half-copy)
        grep -Fq 'out[index] = in[index]' "$object.T"
        test "$(grep -Ec 'U(4|8)U2ILOAD' "$object.T")" -eq 3
        test "$(grep -c 'U2ISTORE' "$object.T")" -eq 3
        test "$(grep -c '^[[:space:]]*lhu[[:space:]]' "$object.s")" -eq 3
        test "$(grep -c '^[[:space:]]*sh[[:space:]]' "$object.s")" -eq 3
        grep -Fq 'RV64 shared halfword store: ISTORE -> sh' "$object.cg.t"
        set -- -DCHECK_COPY
        ;;
esac

clang_rv64()
{
    "$llvm/clang" --target=riscv64-unknown-linux-gnu -march=rv64gc -mabi=lp64d "$@"
}

clang_rv64 -fintegrated-as -c "$object.s" -o "$object.o" > assemble.log 2>&1
clang_rv64 -fintegrated-as -c "$start" -o start.o > start.log 2>&1
clang_rv64 -O0 -ffreestanding -fno-stack-protector "$@" -c "$oracle" -o oracle.o > oracle.log 2>&1
"$llvm/llvm-readelf" -h -A -s "$object.o" > object.elf.txt
grep -Eq 'Flags:.*double-float ABI' object.elf.txt
"$llvm/ld.lld" -m elf64lriscv --no-relax -static -e _start \
    start.o oracle.o "$object.o" -o "$object.elf" > link.log 2>&1
"$llvm/llvm-nm" --undefined-only "$object.elf" > undefined.txt
test ! -s undefined.txt
status=0
timeout 10s "$qemu" "$object.elf" > qemu.log 2>&1 || status=$?
printf '%s\n' "$status" > qemu.exit
test "$status" -eq 0

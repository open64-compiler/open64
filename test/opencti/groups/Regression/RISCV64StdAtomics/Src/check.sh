#!/bin/sh
# Validate stdatomic flag and constant-query lowering against LLVM and QEMU.
set -eu
export LC_ALL=C
driver=${OPEN64_RV64_DRIVER:?set the Open64 driver}
frontend=${OPEN64_RV64_CLANG_FRONTEND:?set the mapclang path}
phase=${OPEN64_RV64_PHASE_DIR:?set the RV64 phase directory}
tools=${OPEN64_RV64_IR_TOOLS:?set the WHIRL tools directory}
resource=${OPEN64_CLANG_RESOURCE_DIR:?set the frontend Clang resource directory}
llvm=${OPEN64_RV64_LLVM_BIN:?set the standalone LLVM tools directory}
qemu=${OPEN64_QEMU_RISCV64:-qemu-riscv64}
export LD_LIBRARY_PATH="$phase${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
source=$(readlink -f standard.c)
caller=$(readlink -f caller.c)
start=$(readlink -f start.s)
dynamic=$(readlink -f dynamic.c)
stem=${1%.case}

clang_rv64()
{
    "$llvm/clang" --target=riscv64-unknown-linux-gnu -march=rv64gc -mabi=lp64d "$@"
}

open64()
{
    "$driver" -show -clang -O0 -fno-inline -ffreestanding -S -keep -march=rv64gc -mabi=lp64d \
        "-I$resource/include" "-Yf,$(dirname "$frontend")" "-Yb,$phase" -Wb,-tt14:1 -Wb,-tt41:2 "$@"
}

mkdir "$stem.artifacts"
cd "$stem.artifacts"
case "$stem" in
    reject-dynamic-query)
        status=0
        open64 "$dynamic" -o dynamic.s > compile.log 2>&1 || status=$?
        printf '%s\n' "$status" > open64.exit
        test "$status" -ne 0
        test ! -e dynamic.s
        grep -Fq 'C11 lock-free query requires a constant byte size' compile.log
        if test -e dynamic.t; then mv dynamic.t dynamic.cg.t; fi
        "$tools/ir_b2a" -st -src dynamic.B dynamic.T > inspector.log 2>&1
        exit 0
        ;;
    standard) ;;
    *) exit 2 ;;
esac

open64 "$source" -o standard.s > compile.log 2>&1
mv standard.t standard.cg.t
"$tools/ir_b2a" -st -src standard.B standard.T > inspector.log 2>&1
grep -Eq 'U4INTRINSIC_CALL .*LOCK_TEST_AND_SET_I1' standard.T
grep -Eq 'VINTRINSIC_CALL .*ATOM_STORE_N_1' standard.T
grep -Eq 'U4INTRINSIC_OP .*ATOM_LOCK_FREE' standard.T
clang_rv64 -O0 -ffreestanding -S "$source" -o clang-reference.s
clang_rv64 -O0 -ffreestanding -S -emit-llvm "$source" -o clang-reference.ll
grep -Eq 'atomicrmw xchg .* acquire, align 1' clang-reference.ll
grep -Eq 'store atomic i8 .* release, align 1' clang-reference.ll
test "$(grep -c 'ret i1 true' clang-reference.ll)" -eq 4
for name in standard clang-reference; do
    awk '/^[a-zA-Z_][a-zA-Z0-9_]*:/ { split($1, name, ":"); procedure = name[1] }
         /^[[:space:]]*(lr\.|sc\.|fence|sb[[:space:]])/ {
             if (procedure ~ /flag$/) print procedure, $1
         }' "$name.s" > "$name.sequences.txt"
done
for name in standard clang-reference; do
    grep -Fxq 'set_flag lr.w.aq' "$name.sequences.txt"
    grep -Fxq 'set_flag sc.w' "$name.sequences.txt"
    grep -Fxq 'set_positioned_flag lr.w.aqrl' "$name.sequences.txt"
    grep -Fq 'set_positioned_flag sc.w.rl' "$name.sequences.txt"
    grep -Fq 'clear_flag fence' "$name.sequences.txt"
    grep -Fq 'clear_flag sb' "$name.sequences.txt"
    grep -Fq 'clear_positioned_flag fence' "$name.sequences.txt"
    grep -Fq 'clear_positioned_flag sb' "$name.sequences.txt"
done

clang_rv64 -O0 -ffreestanding -c "$caller" -o caller.o
clang_rv64 -c "$start" -o start.o
for name in standard clang-reference; do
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

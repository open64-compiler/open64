#!/bin/sh
# Reopen mapped CAS WHIRL and check machine code and failure writeback.
set -eu
export LC_ALL=C
driver=${OPEN64_RV64_DRIVER:?set the Open64 driver}
frontend=${OPEN64_RV64_CLANG_FRONTEND:?set the mapclang path}
phase=${OPEN64_RV64_PHASE_DIR:?set the RV64 phase directory}
tools=${OPEN64_RV64_IR_TOOLS:?set the WHIRL tools directory}
llvm=${OPEN64_RV64_LLVM_BIN:?set the standalone LLVM tools directory}
qemu=${OPEN64_QEMU_RISCV64:-qemu-riscv64}
export LD_LIBRARY_PATH="$phase${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
reject=$(readlink -f reject.c)
start=$(readlink -f start.s)
verify=$(readlink -f verify-cas.py)
stem=${1%.case}
case "$stem" in
    masked|locals) caller=$(readlink -f "$stem-caller.c") ;;
    *) caller=$(readlink -f caller.c) ;;
esac
fixture=$(readlink -f "$stem.c")

clang_rv64()
{
    "$llvm/clang" --target=riscv64-unknown-linux-gnu -march=rv64gc -mabi=lp64d "$@"
}

open64()
{
    "$driver" -show -clang -O0 -fno-inline -S -keep -march=rv64gc -mabi=lp64d \
        "-Yf,$(dirname "$frontend")" "-Yb,$phase" -Wb,-tt14:1 -Wb,-tt41:2 "$@"
}

mkdir "$stem.artifacts"
cd "$stem.artifacts"
case "$stem" in
    reject-dynamic|reject-failure-release)
        set --
        if test "$stem" = reject-dynamic; then
            set -- -DDYNAMIC_ORDER
            expected='atomic accesses currently require a constant memory order'
        else
            expected='compare-exchange has an invalid failure memory order'
        fi
        status=0
        open64 "$@" "$reject" -o reject.s > compile.log 2>&1 || status=$?
        printf '%s\n' "$status" > open64.exit
        test "$status" -ne 0
        test ! -e reject.s
        grep -Fq "$expected" compile.log
        if test -e reject.t; then mv reject.t reject.cg.t; fi
        "$tools/ir_b2a" -st -src reject.B reject.T > inspector.log 2>&1
        exit 0
        ;;
    cas|masked|locals) ;;
    *) exit 2 ;;
esac

open64 "$fixture" -o "$stem.s" > compile.log 2>&1
mv "$stem.t" "$stem.cg.t"
"$tools/ir_b2a" -st -src "$stem.B" "$stem.T" > inspector.log 2>&1
clang_rv64 -O0 -S "$fixture" -o clang-reference.s
clang_rv64 -O0 -S -emit-llvm "$fixture" -o clang-reference.ll
if test "$stem" = masked; then
    grep -Eq 'I4INTRINSIC_CALL .*COMPARE_AND_SWAP_I1' masked.T
    grep -Eq 'U4INTRINSIC_CALL .*COMPARE_AND_SWAP_I2' masked.T
    grep -Fq 'COMPARE_AND_SWAP_I1 -> cmpxchg_masked_w' masked.cg.t
    grep -Fq 'COMPARE_AND_SWAP_I2 -> cmpxchg_masked_w' masked.cg.t
    grep -Eq 'cmpxchg .* seq_cst acquire, align 1' clang-reference.ll
    grep -Eq 'cmpxchg weak .* monotonic monotonic, align 2' clang-reference.ll
elif test "$stem" = locals; then
    grep -Eq 'U4INTRINSIC_CALL .*COMPARE_AND_SWAP_I4' locals.T
    grep -Eq 'U4STID .*expected' locals.T
    grep -Fq 'CSELECT' locals.T
    grep -Fq 'COMPARE_AND_SWAP_I4 -> cmpxchg_rmw_w' locals.cg.t
    grep -Eq 'cmpxchg .* monotonic monotonic, align 4' clang-reference.ll
    grep -Eq 'cmpxchg .* acq_rel acquire, align 4' clang-reference.ll
else
    grep -Eq 'U4INTRINSIC_CALL .*COMPARE_AND_SWAP_I4' cas.T
    grep -Eq 'U8INTRINSIC_CALL .*COMPARE_AND_SWAP_I8' cas.T
    grep -Fq 'COMPARE_AND_SWAP_I4 -> cmpxchg_rmw_w' cas.cg.t
    grep -Fq 'COMPARE_AND_SWAP_I8 -> cmpxchg_rmw_d' cas.cg.t
    grep -Eq 'cmpxchg .* seq_cst acquire, align 4' clang-reference.ll
    grep -Eq 'cmpxchg weak .* release monotonic, align 8' clang-reference.ll
    grep -Eq 'cmpxchg .* release acquire, align 4' clang-reference.ll
fi

clang_rv64 -O0 -ffreestanding -c "$caller" -o caller.o
clang_rv64 -c "$start" -o start.o
for name in "$stem" clang-reference; do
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
python3 "$verify" "$stem" "$stem.s" clang-reference.s "$stem.disassembly.txt" > reservation-sequences.txt

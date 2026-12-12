#!/bin/sh
# Compare generated AMOs and retain the scope-rejection evidence per case.
set -eu
export LC_ALL=C
driver=${OPEN64_RV64_DRIVER:?set the Open64 driver}
frontend=${OPEN64_RV64_CLANG_FRONTEND:?set the mapclang path}
phase=${OPEN64_RV64_PHASE_DIR:?set the RV64 phase directory}
tools=${OPEN64_RV64_IR_TOOLS:?set the WHIRL tools directory}
llvm=${OPEN64_RV64_LLVM_BIN:?set the standalone LLVM tools directory}
qemu=${OPEN64_QEMU_RISCV64:-qemu-riscv64}
export LD_LIBRARY_PATH="$phase${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
source=$(readlink -f rmw.c)
nand_source=$(readlink -f nand.c)
reject=$(readlink -f reject.c)
caller=$(readlink -f caller.c)
start=$(readlink -f start.s)
verify=$(readlink -f match-amos.py)
verify_reservations=$(readlink -f verify-reservations.py)
stem=${1%.case}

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
    reject-cas|reject-dynamic)
        case "$stem" in
            reject-cas) flag=-DCAS ;;
            reject-dynamic) flag=-DDYNAMIC_ORDER ;;
        esac
        expected='does not support this atomic intrinsic'
        if test "$stem" = reject-dynamic; then
            expected='atomic accesses currently require a constant memory order'
        fi
        status=0
        open64 "$flag" "$reject" -o "$stem.s" > compile.log 2>&1 || status=$?
        printf '%s\n' "$status" > open64.exit
        test "$status" -ne 0
        test ! -e "$stem.s"
        grep -Fq "$expected" compile.log
        if test -e reject.t; then mv reject.t reject.cg.t; fi
        "$tools/ir_b2a" -st -src reject.B reject.T > inspector.log 2>&1
        exit 0
        ;;
    rmw) set -- ;;
    nand) source=$nand_source; set -- -DCHECK_NAND ;;
    *) exit 2 ;;
esac

open64 "$source" -o "$stem.s" > compile.log 2>&1
mv "$stem.t" "$stem.cg.t"
"$tools/ir_b2a" -st -src "$stem.B" "$stem.T" > inspector.log 2>&1
clang_rv64 -O0 -S "$source" -o clang-reference.s
clang_rv64 -O0 -S -emit-llvm "$source" -o clang-reference.ll
if test "$stem" = rmw; then
    grep -Eq 'U4INTRINSIC_CALL .*FETCH_AND_ADD_I4' rmw.T
    grep -Eq 'U8INTRINSIC_CALL .*LOCK_TEST_AND_SET_I8' rmw.T
    grep -Fq 'FETCH_AND_ADD_I4 -> amoadd_w_aqrl' rmw.cg.t
    grep -Eq 'atomicrmw add .* acq_rel, align 4' clang-reference.ll
    grep -Eq 'atomicrmw xchg .* seq_cst, align 8' clang-reference.ll
    python3 "$verify" rmw.s clang-reference.s > sequences.txt
else
    grep -Eq 'U4INTRINSIC_CALL .*FETCH_AND_NAND_I4' nand.T
    grep -Eq 'U8INTRINSIC_CALL .*NAND_AND_FETCH_I8' nand.T
    grep -Fq 'FETCH_AND_NAND_I4 -> nand_rmw_w' nand.cg.t
    grep -Eq 'atomicrmw nand .* seq_cst, align 8' clang-reference.ll
fi

clang_rv64 -O0 -ffreestanding "$@" -c "$caller" -o caller.o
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
if test "$stem" = nand; then
    python3 "$verify_reservations" nand.s clang-reference.s nand.disassembly.txt > reservation-sequences.txt
fi

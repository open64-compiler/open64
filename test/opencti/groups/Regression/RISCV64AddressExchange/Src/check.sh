#!/bin/sh
# Compare LLVM by-address exchange and verify the order of its observable values.
set -eu
export LC_ALL=C
driver=${OPEN64_RV64_DRIVER:?set the Open64 driver}
frontend=${OPEN64_RV64_CLANG_FRONTEND:?set the mapclang path}
phase=${OPEN64_RV64_PHASE_DIR:?set the RV64 phase directory}
tools=${OPEN64_RV64_IR_TOOLS:?set the WHIRL tools directory}
llvm=${OPEN64_RV64_LLVM_BIN:?set the standalone LLVM tools directory}
qemu=${OPEN64_QEMU_RISCV64:-qemu-riscv64}
export LD_LIBRARY_PATH="$phase${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
source=$(readlink -f exchange.c)
caller=$(readlink -f caller.c)
start=$(readlink -f start.s)

clang_rv64()
{
    "$llvm/clang" --target=riscv64-unknown-linux-gnu -march=rv64gc -mabi=lp64d "$@"
}

test "$1" = exchange.case
mkdir exchange.artifacts
cd exchange.artifacts
"$driver" -show -clang -O0 -fno-inline -S -keep -march=rv64gc -mabi=lp64d \
    "-Yf,$(dirname "$frontend")" "-Yb,$phase" -Wb,-tt14:1 -Wb,-tt41:2 "$source" -o exchange.s > compile.log 2>&1
mv exchange.t exchange.cg.t
"$tools/ir_b2a" -st -src exchange.B exchange.T > inspector.log 2>&1
for width in 1 2 4 8; do
    grep -Eq "VINTRINSIC_CALL .*ATOM_XCHG_$width" exchange.T
done
grep -Fq 'ATOM_XCHG_1 -> masked_rmw_w' exchange.cg.t
grep -Fq 'ATOM_XCHG_2 -> masked_rmw_w' exchange.cg.t
grep -Fq 'ATOM_XCHG_4 -> amoswap_w_rl' exchange.cg.t
grep -Fq 'ATOM_XCHG_8 -> amoswap_d_aqrl' exchange.cg.t

clang_rv64 -O0 -S "$source" -o clang-reference.s
clang_rv64 -O0 -S -emit-llvm "$source" -o clang-reference.ll
grep -Eq 'atomicrmw xchg .* monotonic, align 1' clang-reference.ll
grep -Eq 'atomicrmw xchg .* acq_rel, align 2' clang-reference.ll
grep -Eq 'atomicrmw xchg .* release, align 4' clang-reference.ll
grep -Eq 'atomicrmw xchg .* seq_cst, align 8' clang-reference.ll
clang_rv64 -O0 -ffreestanding -c "$caller" -o caller.o
clang_rv64 -c "$start" -o start.o
for name in exchange clang-reference; do
    awk '/^[a-zA-Z_][a-zA-Z0-9_]*:/ { split($1, name, ":"); procedure = name[1] }
         /^[[:space:]]*(lr\.|sc\.|amo)/ { print procedure, $1 }' "$name.s" > "$name.sequences.txt"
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
diff -u exchange.sequences.txt clang-reference.sequences.txt > sequences.diff

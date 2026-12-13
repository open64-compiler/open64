#!/bin/sh
# Qualify the Open64 assembly against the LLVM A6S mapping and execute it.
set -eu
export LC_ALL=C

driver=${OPEN64_RV64_DRIVER:?set the Open64 driver}
frontend=${OPEN64_RV64_CLANG_FRONTEND:?set the mapclang path}
phase=${OPEN64_RV64_PHASE_DIR:?set the RV64 backend phase directory}
tools=${OPEN64_RV64_IR_TOOLS:?set the WHIRL tools directory}
llvm=${OPEN64_RV64_LLVM_BIN:?set the standalone LLVM tools directory}
qemu=${OPEN64_QEMU_RISCV64:-qemu-riscv64}
export LD_LIBRARY_PATH="$phase${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
source=$(readlink -f ordered.c)
caller=$(readlink -f caller.c)
start=$(readlink -f start.s)
verify=$(readlink -f match-sequences.py)
test "$1" = ordered.case

clang_rv64()
{
    "$llvm/clang" --target=riscv64-unknown-linux-gnu -march=rv64gc -mabi=lp64d "$@"
}

mkdir ordered.artifacts
cd ordered.artifacts
"$driver" -show -clang -O0 -fno-inline -S -keep -march=rv64gc -mabi=lp64d \
    "-Yf,$(dirname "$frontend")" "-Yb,$phase" -Wb,-tt14:1 -Wb,-tt41:2 "$source" \
    -o ordered.s > compile.log 2>&1
mv ordered.t ordered.cg.t
"$tools/ir_b2a" -st -src ordered.B ordered.T > inspector.log 2>&1
grep -Fq '__c11_atomic_store(p, value, __ATOMIC_RELEASE)' ordered.T
grep -Eq 'VINTRINSIC_CALL .*ATOM_STORE_N_4' ordered.T
grep -Eq 'U4INTRINSIC_OP .*ATOM_LOAD_N' ordered.T
grep -Eq 'VINTRINSIC_CALL .*ATOM_SIGNAL_FENCE' ordered.T
grep -Fq 'ATOM_LOAD_N -> lw' ordered.cg.t
grep -Fq 'ATOM_LOAD_N -> ld' ordered.cg.t
grep -Fq 'ATOM_LOAD -> lw' ordered.cg.t
grep -Fq 'ATOM_STORE_8 -> sd' ordered.cg.t

clang_rv64 -O0 -S "$source" -o clang-reference.s
clang_rv64 -O0 -S -emit-llvm "$source" -o clang-reference.ll
grep -Eq 'store atomic i32 .*release, align 4' clang-reference.ll
grep -Eq 'load atomic i64.*seq_cst, align 8' clang-reference.ll
grep -Fq 'fence syncscope("singlethread") seq_cst' clang-reference.ll
python3 "$verify" ordered.s clang-reference.s > sequences.txt

clang_rv64 -O0 -ffreestanding -c "$caller" -o caller.o
clang_rv64 -c "$start" -o start.o
for name in ordered clang-reference; do
    clang_rv64 -c "$name.s" -o "$name.o"
    "$llvm/llvm-objdump" -dr "$name.o" > "$name.disassembly.txt"
    "$llvm/llvm-nm" --undefined-only "$name.o" > "$name.undefined.txt"
    test ! -s "$name.undefined.txt"
    "$llvm/ld.lld" -m elf64lriscv --no-relax -static -e _start \
        start.o caller.o "$name.o" -o "$name.elf"
    status=0
    timeout 10s "$qemu" "$name.elf" > "$name.qemu.log" 2>&1 || status=$?
    printf '%s\n' "$status" > "$name.qemu.exit"
    test "$status" -eq 0
done

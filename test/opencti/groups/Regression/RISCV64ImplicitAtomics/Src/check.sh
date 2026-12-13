#!/bin/sh
# Verify implicit C11 atomics through the mapped and native boundaries.
set -eu
export LC_ALL=C
driver=${OPEN64_RV64_DRIVER:?set the Open64 driver}
frontend=${OPEN64_RV64_CLANG_FRONTEND:?set the mapclang path}
phase=${OPEN64_RV64_PHASE_DIR:?set the RV64 phase directory}
tools=${OPEN64_RV64_IR_TOOLS:?set the WHIRL tools directory}
llvm=${OPEN64_RV64_LLVM_BIN:?set the standalone LLVM tools directory}
qemu=${OPEN64_QEMU_RISCV64:-qemu-riscv64}
export LD_LIBRARY_PATH="$phase${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
source=$(readlink -f implicit.c)
assignment=$(readlink -f assignment-result.c)
unsupported=$(readlink -f unsupported.c)
caller=$(readlink -f caller.c)
start=$(readlink -f start.s)
verify=$(readlink -f match-implicit.py)
stem=${1%.case}

clang_rv64()
{
    "$llvm/clang" --target=riscv64-unknown-linux-gnu -march=rv64gc -mabi=lp64d "$@"
}

mapclang_rv64()
{
    "$frontend" -cc1 -emit-llvm -O0 -triple riscv64-unknown-linux-gnu -target-abi lp64d \
        -target-feature +m -target-feature +a -target-feature +f -target-feature +d \
        -target-feature +c -x c "$@"
}

mkdir "$stem.artifacts"
cd "$stem.artifacts"
case "$stem" in
    assignment-result)
        mapclang_rv64 "$assignment" -o assignment-result.B > frontend.log 2>&1
        "$tools/ir_b2a" -st -src assignment-result.B assignment-result.T > inspect.log 2>&1
        test "$(grep -Ec 'I4CALL .*get_implicit_operand' assignment-result.T)" -eq 1
        grep -Eq 'VINTRINSIC_CALL .*ATOM_STORE_N_4' assignment-result.T
        grep -Fq 'atomic.assignment' assignment-result.T
        grep -Eq '^[[:space:]]*I4RETURN_VAL' assignment-result.T
        exit 0
        ;;
    reject-multiply)
        status=0
        mapclang_rv64 "$unsupported" -o unsupported.B > frontend.log 2>&1 || status=$?
        printf '%s\n' "$status" > mapclang.exit
        test "$status" -eq 1
        grep -Fq 'does not support this implicit atomic compound assignment' frontend.log
        test ! -e unsupported.B
        test ! -e unsupported.B.pending
        exit 0
        ;;
    implicit) ;;
    *) exit 2 ;;
esac

"$driver" -show -clang -O0 -fno-inline -S -keep -march=rv64gc -mabi=lp64d \
    "-Yf,$(dirname "$frontend")" "-Yb,$phase" -Wb,-tt14:1 -Wb,-tt41:2 "$source" \
    -o implicit.s > compile.log 2>&1
mv implicit.t implicit.cg.t
"$tools/ir_b2a" -st -src implicit.B implicit.T > inspector.log 2>&1
grep -Eq 'I4INTRINSIC_OP .*ATOM_LOAD_N' implicit.T
grep -Eq 'VINTRINSIC_CALL .*ATOM_STORE_N_4' implicit.T
grep -Eq 'I4INTRINSIC_CALL .*ADD_AND_FETCH_I4' implicit.T
grep -Eq 'I4INTRINSIC_CALL .*FETCH_AND_SUB_I4' implicit.T
grep -Eq 'U8INTRINSIC_CALL .*XOR_AND_FETCH_I8' implicit.T
grep -Fq 'FETCH_AND_SUB_I4 -> amoadd_w_aqrl' implicit.cg.t

clang_rv64 -O0 -S "$source" -o clang-reference.s
clang_rv64 -O0 -S -emit-llvm "$source" -o clang-reference.ll
grep -Eq 'load atomic i32, .* seq_cst, align 4' clang-reference.ll
grep -Eq 'store atomic i32 .* seq_cst, align 4' clang-reference.ll
grep -Eq 'atomicrmw (add|sub) .* seq_cst, align 4' clang-reference.ll
python3 "$verify" implicit.s clang-reference.s > sequences.txt

clang_rv64 -O0 -ffreestanding -c "$caller" -o caller.o
clang_rv64 -c "$start" -o start.o
for name in implicit clang-reference; do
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

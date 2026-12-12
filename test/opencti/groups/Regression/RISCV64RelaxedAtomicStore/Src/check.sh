#!/bin/sh
# Retain the mapped, allocated, assembled, and QEMU evidence for each case.
set -eu
export LC_ALL=C

driver=${OPEN64_RV64_DRIVER:?set the Open64 driver}
frontend=${OPEN64_RV64_CLANG_FRONTEND:?set the mapclang path}
phase=${OPEN64_RV64_PHASE_DIR:?set the backend phase directory}
tools=${OPEN64_RV64_IR_TOOLS:?set the WHIRL tools directory}
llvm=${OPEN64_RV64_LLVM_BIN:?set the standalone Clang and LLVM tools directory}
suite=${OPEN64_GCC_RISCV_TESTSUITE:?import GCC 14.3 and set its testsuite path}
qemu=${OPEN64_QEMU_RISCV64:-qemu-riscv64}
export LD_LIBRARY_PATH="$phase${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
frontend_dir=$(dirname "$frontend")
stem=${1%.case}
original=$(readlink -f "$suite/gcc.target/riscv/pr89835.c")
variants=$(readlink -f variants.c)
rejected=$(readlink -f rejected.c)
caller=$(readlink -f caller.c)
start=$(readlink -f start.s)
march=rv64gc
abi=lp64d

clang_rv64()
{
    "$llvm/clang" --target=riscv64-unknown-linux-gnu -march="$march" -mabi="$abi" "$@"
}

open64()
{
    "$driver" -show -clang -O0 -S -keep -fno-inline -march="$march" -mabi="$abi" \
        "-Yf,$frontend_dir" "-Yb,$phase" -Wb,-tt14:1 -Wb,-tt41:2 "$@"
}

inspect()
{
    input=$1
    if test -e "$input.t"; then mv "$input.t" "$input.cg.t"; fi
    "$tools/ir_b2a" -st -src "$input.B" "$input.T" > inspector.log 2>&1
}

mkdir "$stem.artifacts"
cd "$stem.artifacts"
case "$stem" in
    pr89835) source=$original; companion=$variants ;;
    variants) source=$variants; companion=$original ;;
    reject-acquire|reject-dynamic|reject-computed-address|reject-rv64im)
        case "$stem" in
            reject-acquire)
                set -- -DACQUIRE "$rejected"
                expected='acquire ordering is invalid for an atomic store' ;;
            reject-dynamic)
                set -- -DDYNAMIC_ORDER "$rejected"
                expected='atomic accesses currently require a constant memory order' ;;
            reject-computed-address)
                set -- -DCOMPUTED_ADDRESS "$rejected"
                expected='atomic access requires a direct pointer formal or the address of an integer formal' ;;
            reject-rv64im)
                # Construct an LP64 image with the mapper's supported F/D
                # features, then exercise the backend boundary under RV64IM.
                "$frontend" -cc1 -emit-llvm -O0 -triple riscv64-unknown-linux-gnu -target-abi lp64 \
                    -target-feature +m -target-feature +a -target-feature +f -target-feature +d \
                    -x c "$original" -o pr89835.B > frontend.log 2>&1
                expected='does not support atomic operations under RV64IM' ;;
        esac
        status=0
        if test "$stem" = reject-rv64im; then
            "$driver" -show -O0 -S -fno-inline -x whirl -march=rv64im -mabi=lp64 \
                "-Yb,$phase" pr89835.B -o "$stem.s" > compile.log 2>&1 || status=$?
        else
            open64 "$@" -o "$stem.s" > compile.log 2>&1 || status=$?
        fi
        printf '%s\n' "$status" > open64.exit
        test "$status" -ne 0
        test ! -e "$stem.s"
        grep -Fq "$expected" compile.log
        case "$stem" in reject-rv64im) inspect pr89835 ;; *) inspect rejected ;; esac
        exit 0
        ;;
    *) exit 2 ;;
esac

open64 "$source" -o "$stem.s" > compile.log 2>&1
inspect "$stem"
grep -Fq '__ATOMIC_RELAXED' "$stem.T"
grep -Eq 'VINTRINSIC_CALL .*ATOM_STORE_N_4' "$stem.T"
grep -Fq 'ATOM_STORE_N_4 -> sw' "$stem.cg.t"
if test "$stem" = variants; then
    grep -Eq 'VINTRINSIC_CALL .*ATOM_STORE_N_8' "$stem.T"
    grep -Fq 'ATOM_STORE_N_8 -> sd' "$stem.cg.t"
fi

clang_rv64 -O0 -S -emit-llvm "$source" -o clang-reference.ll
grep -Eq 'store atomic i32 .*monotonic, align 4' clang-reference.ll
if test "$stem" = variants; then
    grep -Eq 'store atomic i64 .*monotonic, align 8' clang-reference.ll
fi
clang_rv64 -O0 -S "$source" -o clang-reference.s
for name in "$stem" clang-reference; do
    clang_rv64 -fintegrated-as -c "$name.s" -o "$name.o" > "$name.assemble.log" 2>&1
    "$llvm/llvm-nm" --undefined-only "$name.o" > "$name.undefined.txt"
    test ! -s "$name.undefined.txt"
    "$llvm/llvm-objdump" -dr "$name.o" > "$name.disassembly.txt"
    grep -Eq '[[:space:]]sw[[:space:]]' "$name.disassembly.txt"
    if test "$stem" = variants; then
        grep -Eq '[[:space:]]sd[[:space:]]' "$name.disassembly.txt"
    fi
    # Check the original DejaGNU no-amoswap condition and the relaxed mapping.
    if grep -Eq '[[:space:]](amo[[:alpha:]]+|lr|sc|fence)(\.|[[:space:]])' "$name.disassembly.txt"; then
        exit 1
    fi
    "$llvm/llvm-readelf" -h -A "$name.o" > "$name.elf.txt"
    grep -Eq 'Flags:.*double-float ABI' "$name.elf.txt"
    sed -n 's/^[[:space:]]*Value: \(rv64.*\)/\1/p' "$name.elf.txt" > "$name.isa.txt"
    test -s "$name.isa.txt"
done
cmp "$stem.isa.txt" clang-reference.isa.txt
if test "$stem" = variants; then
    grep -Eq '[[:space:]]sw[[:space:]][^,]+,[[:space:]]*(0x)?4\(' "$stem.disassembly.txt"
fi

clang_rv64 -O0 -ffreestanding -c "$companion" -o companion.o
clang_rv64 -O0 -ffreestanding -c "$caller" -o caller.o
clang_rv64 -fintegrated-as -c "$start" -o start.o
for name in "$stem" clang-reference; do
    "$llvm/ld.lld" -m elf64lriscv --no-relax -static -e _start \
        start.o caller.o "$name.o" companion.o -o "$name.elf" > "$name.link.log" 2>&1
    status=0
    timeout 10s "$qemu" "$name.elf" > "$name.qemu.log" 2>&1 || status=$?
    printf '%s\n' "$status" > "$name.qemu.exit"
    test "$status" -eq 0
done

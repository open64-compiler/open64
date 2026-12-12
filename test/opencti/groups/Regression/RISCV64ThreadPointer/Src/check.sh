#!/bin/sh
# Check the original builtin and independent pointer returns through the ABI.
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
original=$(readlink -f "$suite/gcc.target/riscv/read-thread-pointer.c")
variants=$(readlink -f pointer-returns.c)
start=$(readlink -f start.s)
case "$stem" in
    read-thread-pointer) source=$original; companion=$variants ;;
    pointer-returns) source=$variants; companion=$original ;;
    *) exit 2 ;;
esac

clang_rv64()
{
    "$llvm/clang" --target=riscv64-unknown-linux-gnu -march=rv64gc -mabi=lp64d "$@"
}

mkdir "$stem.artifacts"
cd "$stem.artifacts"
"$driver" -show -clang -O0 -S -keep -fno-inline -march=rv64gc -mabi=lp64d \
    "-Yf,$frontend_dir" "-Yb,$phase" -Wb,-tt41:2 "$source" -o "$stem.s" > compile.log 2>&1
if test -e "$stem.t"; then mv "$stem.t" "$stem.cg.t"; fi
"$tools/ir_b2a" -st -src "$stem.B" "$stem.T" > inspector.log 2>&1
grep -Fq '__builtin_thread_pointer ();' "$stem.T" ||
    grep -Fq '__builtin_thread_pointer();' "$stem.T"
grep -Eq '^[[:space:]]+U8U8LDID 5 .*preg_' "$stem.T"
if grep -Eq '^[[:space:]]+U8CALL .*thread_pointer' "$stem.T"; then exit 1; fi

clang_rv64 -O0 -S "$source" -o clang-reference.s > reference.log 2>&1
for name in "$stem" clang-reference; do
    clang_rv64 -fintegrated-as -c "$name.s" -o "$name.o" > "$name.assemble.log" 2>&1
    "$llvm/llvm-nm" --undefined-only "$name.o" > "$name.undefined.txt"
    test ! -s "$name.undefined.txt"
    "$llvm/llvm-objdump" -dr "$name.o" > "$name.disassembly.txt"
    grep -Eq '[[:space:]]mv[[:space:]]+a0, tp' "$name.disassembly.txt"
    "$llvm/llvm-readelf" -h -A "$name.o" > "$name.elf.txt"
    grep -Eq 'Flags:.*double-float ABI' "$name.elf.txt"
    sed -n 's/^[[:space:]]*Value: \(rv64.*\)/\1/p' "$name.elf.txt" > "$name.isa.txt"
    test -s "$name.isa.txt"
done
cmp "$stem.isa.txt" clang-reference.isa.txt

# Keep the other translation unit from Clang, so this case isolates the object
# produced by Open64 while using the same caller for both runs.
clang_rv64 -O0 -c "$companion" -o companion.o > companion.compile.log 2>&1
clang_rv64 -fintegrated-as -c "$start" -o start.o > start.assemble.log 2>&1
for name in "$stem" clang-reference; do
    "$llvm/ld.lld" -m elf64lriscv --no-relax -static -e _start \
        start.o "$name.o" companion.o -o "$name.elf" > "$name.link.log" 2>&1
    status=0
    timeout 10s "$qemu" "$name.elf" > "$name.qemu.log" 2>&1 || status=$?
    printf '%s\n' "$status" > "$name.qemu.exit"
    test "$status" -eq 0
done

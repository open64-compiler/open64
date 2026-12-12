#!/bin/sh
# Check exact ISA forwarding and the ordinary LP64D void return.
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
case "$stem" in
    pr109092)
        suite=${OPEN64_GCC_RISCV_TESTSUITE:?import GCC 14.3 and set its testsuite path}
        source=$(readlink -f "$suite/gcc.target/riscv/rvv/base/pr109092.c")
        ;;
    reject-effectful-void) source=$(readlink -f effectful-void.c) ;;
    *) exit 2 ;;
esac

mkdir "$stem.artifacts"
cd "$stem.artifacts"
if [ "$stem" = reject-effectful-void ]; then
    status=0
    "$driver" -clang -O0 -S -keep -fno-inline -march=rv64imafdc -mabi=lp64d \
        "-Yf,$frontend_dir" "-Yb,$phase" "$source" -o effectful-void.s > compile.log 2>&1 || status=$?
    grep -Fq 'RV64 CG requires a terminal void return without other statements' compile.log
    test "$status" -eq 2
    test ! -e effectful-void.s
    exit
fi

# Check both driver spellings and the exact frontend feature macros.
"$driver" -### -clang -O0 -S -fno-inline -TARG:isa=rv64imafdc:abi=lp64d \
    "-Yf,$frontend_dir" "-Yb,$phase" "$source" > targ-option.log 2>&1
grep -Fq -- '-TARG:isa=rv64imafdc:abi=lp64d:processor=generic' targ-option.log
printf '#if __riscv_zicsr != 2000000 || defined(__riscv_zifencei)\n#error unexpected ISA macros\n#endif\n' \
    > profile.c
"$driver" -clang -E -march=rv64imafdc -mabi=lp64d "-Yf,$frontend_dir" profile.c > profile.log 2>&1

"$driver" -show -clang -O0 -S -keep -fno-inline -march=rv64imafdc -mabi=lp64d \
    "-Yf,$frontend_dir" "-Yb,$phase" -Wb,-tt41:2 "$source" -o pr109092.s > compile.log 2>&1
test -s pr109092.B
test -s pr109092.s
mv pr109092.t pr109092.cg.t
"$tools/ir_b2a" -st -src pr109092.B pr109092.T > inspector.log 2>&1
grep -Fq 'void foo(int i) {}' pr109092.T
grep -Eq '^[[:space:]]+RETURN[[:space:]]+\{' pr109092.T
grep -Fq 'RV64 shared void return: RETURN -> jalr' pr109092.cg.t
grep -Eq '^[[:space:]]*\.attribute arch, "rv64imafdc"' pr109092.s

"$llvm/clang" --target=riscv64-unknown-linux-gnu -march=rv64imafdc -mabi=lp64d -O0 \
    -S "$source" -o clang-reference.s > reference.log 2>&1
for name in pr109092 clang-reference; do
    "$llvm/clang" --target=riscv64-unknown-linux-gnu -march=rv64imafdc -mabi=lp64d \
        -fintegrated-as -c "$name.s" -o "$name.o" > "$name.assemble.log" 2>&1
    "$llvm/llvm-readelf" -h -A "$name.o" > "$name.elf.txt"
    grep -Eq 'Flags:.*double-float ABI' "$name.elf.txt"
    sed -n 's/^[[:space:]]*Value: \(rv64.*\)/\1/p' "$name.elf.txt" > "$name.isa.txt"
    test -s "$name.isa.txt"
    grep -q '_zicsr' "$name.isa.txt"
    if grep -q '_zifencei' "$name.isa.txt"; then exit 1; fi
    "$llvm/llvm-objdump" -dr "$name.o" > "$name.disassembly.txt"
    grep -Eq '[[:space:]]ret[[:space:]]*$' "$name.disassembly.txt"
done
cmp pr109092.isa.txt clang-reference.isa.txt

"$llvm/clang" --target=riscv64-unknown-linux-gnu -march=rv64imafdc -mabi=lp64d \
    -fintegrated-as -c "$start" -o start.o > start.assemble.log 2>&1
for name in pr109092 clang-reference; do
    "$llvm/ld.lld" -m elf64lriscv --no-relax -static -e _start \
        start.o "$name.o" -o "$name.elf" > "$name.link.log" 2>&1
    status=0
    timeout 10s "$qemu" "$name.elf" > "$name.qemu.log" 2>&1 || status=$?
    printf '%s\n' "$status" > "$name.qemu.exit"
    test "$status" -eq 0
done

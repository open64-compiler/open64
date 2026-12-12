#!/bin/sh
# Compare the original C fallthrough leaf with Clang and check its scope.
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
    pr102957-2|reject-compressed)
        suite=${OPEN64_GCC_RISCV_TESTSUITE:?import GCC 14.3 and set its testsuite path}
        source=$(readlink -f "$suite/gcc.target/riscv/pr102957-2.c")
        ;;
    reject-effectful-fallthrough) source=$(readlink -f effectful.c) ;;
    *) exit 2 ;;
esac

compile()
{
    "$driver" -show -clang -O0 -S -keep -fno-inline "-Yf,$frontend_dir" "-Yb,$phase" "$@"
}

mkdir "$stem.artifacts"
cd "$stem.artifacts"
case "$stem" in
    reject-effectful-fallthrough)
        status=0
        compile -march=rv64gzk -mabi=lp64 "$source" -o effectful.s > compile.log 2>&1 || status=$?
        test "$status" -eq 2
        grep -Fq 'RV64 CG requires a lowered scalar return in its ABI register' compile.log
        test ! -e effectful.s
        "$tools/ir_b2a" -st -src effectful.B effectful.T > inspector.log 2>&1
        grep -Fq 'sink = 37;' effectful.T
        grep -Eq '^[[:space:]]+I4STID.*sink' effectful.T
        exit
        ;;
    reject-compressed)
        status=0
        compile -march=rv64gzk -mabi=lp64d -CG:compressed=on "$source" -o compressed.s \
            > compile.log 2>&1 || status=$?
        test "$status" -eq 2
        grep -Fq 'RV64 CG compressed instructions require an ISA with the C extension' compile.log
        test ! -e compressed.s
        exit
        ;;
esac

"$driver" -### -clang -O0 -S -fno-inline -TARG:isa=rv64gzk:abi=lp64 \
    "-Yf,$frontend_dir" "-Yb,$phase" "$source" > targ-option.log 2>&1
grep -Fq -- '-TARG:isa=rv64gzk:abi=lp64:processor=generic' targ-option.log
cat > profile.c <<'EOF'
#if !defined(__riscv_float_abi_soft) || __riscv_flen != 64 || defined(__riscv_compressed)
#error unexpected ISA or ABI
#endif
#if __riscv_zicsr != 2000000 || __riscv_zifencei != 2000000
#error unexpected G predefines
#endif
EOF
"$driver" -clang -E -march=rv64gzk -mabi=lp64 "-Yf,$frontend_dir" profile.c > profile.log 2>&1
"$llvm/clang" --target=riscv64-unknown-linux-gnu -E -march=rv64gzk -mabi=lp64 profile.c \
    > clang-profile.log 2>&1

compile -march=rv64gzk -mabi=lp64 -Wb,-tt41:2 "$source" -o pr102957-2.s > compile.log 2>&1
grep -Fq 'warning: non-void function does not return a value' compile.log
mv pr102957-2.t pr102957-2.cg.t
"$tools/ir_b2a" -st -src pr102957-2.B pr102957-2.T > inspector.log 2>&1
grep -Fq 'int foo()' pr102957-2.T
grep -Eq '^[[:space:]]+RETURN[[:space:]]+\{' pr102957-2.T
grep -Fq 'RV64 shared C fallthrough: RETURN -> jalr' pr102957-2.cg.t
grep -Eq '^\.attribute arch, "rv64gzk"$' pr102957-2.s

"$llvm/clang" --target=riscv64-unknown-linux-gnu -march=rv64gzk -mabi=lp64 -O0 \
    -S "$source" -o clang-reference.s > reference.log 2>&1
grep -Fq 'warning: non-void function does not return a value' reference.log
for name in pr102957-2 clang-reference; do
    "$llvm/clang" --target=riscv64-unknown-linux-gnu -march=rv64gzk -mabi=lp64 \
        -fintegrated-as -c "$name.s" -o "$name.o" > "$name.assemble.log" 2>&1
    "$llvm/llvm-readelf" -h -A "$name.o" > "$name.elf.txt"
    grep -Eq 'Flags:[[:space:]]+0x0[[:space:]]*$' "$name.elf.txt"
    sed -n 's/^[[:space:]]*Value: \(rv64.*\)/\1/p' "$name.elf.txt" > "$name.isa.txt"
    grep -q '_zk1p0_' "$name.isa.txt"
    "$llvm/llvm-objdump" -dr "$name.o" > "$name.disassembly.txt"
    grep -Eq '[[:space:]]ret[[:space:]]*$' "$name.disassembly.txt"
done
cmp pr102957-2.isa.txt clang-reference.isa.txt

# The caller checks that control returns and deliberately discards a0.
"$llvm/clang" --target=riscv64-unknown-linux-gnu -march=rv64gzk -mabi=lp64 \
    -fintegrated-as -c "$start" -o start.o > start.assemble.log 2>&1
for name in pr102957-2 clang-reference; do
    "$llvm/ld.lld" -m elf64lriscv --no-relax -static -e _start \
        start.o "$name.o" -o "$name.elf" > "$name.link.log" 2>&1
    status=0
    timeout 10s "$qemu" "$name.elf" > "$name.qemu.log" 2>&1 || status=$?
    printf '%s\n' "$status" > "$name.qemu.exit"
    test "$status" -eq 0
done

#!/bin/sh
# Compare GCC 14.3 and Open64 under the generic scalar alignment policy.
set -eu
export LC_ALL=C
ulimit -c 0

name=${1%.case}
driver=${OPEN64_RV64_DRIVER:-/opt/open64-rv64/bin/opencc}
phase=${OPEN64_RV64_PHASE_DIR:-/opt/open64-rv64/libexec}
frontend=${OPEN64_RV64_CLANG_FRONTEND:-$phase/mapclang}
inspector=${OPEN64_RV64_IR_TOOLS:-/opt/open64-rv64/bin}/ir_b2a
cross=${OPEN64_RV64_CROSS_PREFIX:-riscv64-linux-gnu-}
qemu=${OPEN64_QEMU_RISCV64:-qemu-riscv64}
gcc=${OPEN64_RV64_GCC14:-riscv64-linux-gnu-gcc}
source=$(readlink -f packed.c)
start=$(readlink -f packed-start.s)
export LD_LIBRARY_PATH="$phase${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}" LD_BIND_NOW=1

# Keep each command and its output so failures can be replayed.
run_stage()
{
    log=$1
    shift
    printf '%s\n' "$*" > "$log"
    if ! "$@" >> "$log" 2>&1; then
        cat "$log" >&2
        exit 1
    fi
}

attribute=0
macro=__riscv_misaligned_slow
set --
case "$name" in
    default) ;;
    strict) macro=__riscv_misaligned_avoid; set -- -mstrict-align ;;
    relaxed) attribute=1; set -- -mno-strict-align ;;
    last-strict)
        macro=__riscv_misaligned_avoid; set -- -mno-strict-align -mstrict-align ;;
    last-relaxed)
        attribute=1; set -- -mstrict-align -mno-strict-align ;;
    gcc-attribute-5)
        attribute=1
        set -- -mriscv-attribute -mno-strict-align
        source="${OPEN64_SOURCE_ROOT:-/src}/test/opencti/groups/Regression/riscv-gcc-regression"
        source="$source/upstream/gcc-14.3.0/gcc/testsuite/gcc.target/riscv/attribute-5.c"
        ;;
    *) exit 2 ;;
esac

stem=${source##*/}
stem=${stem%.c}
mkdir "$name.artifacts"
cd "$name.artifacts"
run_stage gcc-version.log "$gcc" -dumpfullversion
grep -qx '14.3.0' gcc-version.log
run_stage open64-macros.log "$frontend" -cc1 -E -dM -triple riscv64-unknown-linux-gnu \
    -target-abi lp64d -target-feature +f -target-feature +d "$@" -x c /dev/null
run_stage gcc-macros.log "$gcc" -march=rv64gc -mabi=lp64d -mtune=rocket -O0 \
    "$@" -dM -E -x c /dev/null
for log in open64-macros.log gcc-macros.log; do
    count=$(grep -c '^#define __riscv_misaligned_' "$log")
    test "$count" -eq 1
    grep -qx "#define $macro 1" "$log"
done

run_stage compile.log "$driver" -show -clang -keep -O0 -S -fno-inline -march=rv64gc -mabi=lp64d \
    "-Yf,$(dirname "$frontend")" "-Yb,$phase" -Wb,-tt14:0xffffffff,-tt39:1,-tt41:3,-tt54:3 \
    "$@" "$source" -o "$stem.s"
if [ -f "$stem.t" ]; then
    mv "$stem.t" "$stem.cg.t"
fi
run_stage inspect.log "$inspector" -st -src "$stem.B" "$stem.T"
run_stage gcc-compile.log "$gcc" -march=rv64gc -mabi=lp64d -mtune=rocket -O0 \
    "$@" -S "$source" -o gcc.s
# The assembler can infer arch from -march even when the compiler omits it.
# Check both producers before assembly and reject dropped CG options.
if grep -Ei 'warning.*strict_align' compile.log; then
    exit 1
fi
for assembly in "$stem.s" gcc.s; do
    test "$(grep -Ec '^[[:space:]]*\.attribute[[:space:]]+arch,[[:space:]]*"rv64' "$assembly")" -eq 1
    test "$(grep -Ec '^[[:space:]]*\.attribute[[:space:]]+unaligned_access,' "$assembly")" -eq 1
    grep -Eq "^[[:space:]]*\.attribute[[:space:]]+unaligned_access,[[:space:]]*$attribute[[:space:]]*$" "$assembly"
done
run_stage assemble.log "${cross}as" -march=rv64gc -mabi=lp64d -o open64.o "$stem.s"
run_stage gcc-assemble.log "${cross}as" -march=rv64gc -mabi=lp64d -o gcc.o gcc.s
for compiler in open64 gcc; do
    run_stage "$compiler-elf.log" "${cross}readelf" -hA "$compiler.o"
    grep -Fq 'double-float ABI' "$compiler-elf.log"
    if [ "$attribute" -eq 1 ]; then
        grep -Fq 'Tag_RISCV_unaligned_access: Unaligned access' "$compiler-elf.log"
    else
        if grep -Fq 'Tag_RISCV_unaligned_access' "$compiler-elf.log"; then
            exit 1
        fi
    fi
done

if [ "$name" = gcc-attribute-5 ]; then
    grep -Fq 'return 0;' "$stem.T"
    grep -Fq 'I4RETURN_VAL' "$stem.T"
    exit 0
fi
grep -Fq 'return p->value;' "$stem.T"
for width in 2 4 8; do
    grep -Eq "U8U${width}ILOAD.*field_id:2" "$stem.T"
    grep -Eq "U${width}ISTORE.*field_id:2" "$stem.T"
done
test "$(grep -c '^[[:space:]]*lbu[[:space:]]' "$stem.s")" -eq 14
test "$(grep -c '^[[:space:]]*sb[[:space:]]' "$stem.s")" -eq 14
for instruction in lbu sb; do
    grep -Eq "^[[:space:]]*$instruction[[:space:]]" gcc.s
done
run_stage start.log "${cross}as" -march=rv64gc -mabi=lp64d -o start.o "$start"
for compiler in open64 gcc; do
    run_stage "$compiler-link.log" "${cross}ld" -m elf64lriscv --no-relax -static -e _start \
        -o "$compiler.elf" start.o "$compiler.o"
    run_stage "$compiler-qemu.log" timeout -k 2s 10s "$qemu" "./$compiler.elf"
    printf '%s\n' 'QEMU exit status: 0' >> "$compiler-qemu.log"
done

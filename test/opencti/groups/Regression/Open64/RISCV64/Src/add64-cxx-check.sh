#!/bin/sh
# Retain source, mapped WHIRL, assembly, and execution evidence for C++ add.
set -eu
export LC_ALL=C
. ./rv64-harness.sh
require_rv64_compiler

case_name=${1##*/}
march=rv64gc
case "$case_name" in
    asm-add64-formals.case) stem=rv64-add64-formals; procedure=add64; march=rv64im ;;
    asm-add64-locals.case) stem=rv64-add64-locals; procedure=add64_locals; march=rv64im ;;
    asm-add64-globals.case) stem=rv64-add64-globals; procedure=add64_globals ;;
    asm-add64-types.case) stem=rv64-add64-types; procedure=main ;;
    *) printf 'Unknown add64 storage case: %s\n' "$case_name" >&2; exit 2 ;;
esac
mapclang=${OPEN64_RV64_CLANG_FRONTEND:-mapclang}
for tool in "$mapclang" "${cross}as"; do
    if ! command -v "$tool" >/dev/null 2>&1; then
        printf 'Unavailable add64 tool: %s\n' "$tool" >&2
        exit 77
    fi
done
export LD_LIBRARY_PATH="$phase_dir${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}" LD_BIND_NOW=1

mkdir "${case_name%.case}"
cd "${case_name%.case}"
cp "../$stem.cxx" .
# The current mapper requires F and D for LP64. Use RV64GC/LP64 throughout.
run_stage frontend.log "$mapclang" -cc1 -triple riscv64-unknown-linux-gnu \
    -target-abi lp64 -target-feature +m -target-feature +a -target-feature +f \
    -target-feature +d -target-feature +c -x c++ -std=gnu++17 -O0 \
    -emit-llvm -o "$stem.B.pending" "$PWD/$stem.cxx"
mv "$stem.B.pending" "$stem.B"

# Preserve the lowered trace and inspect the input even when CG rejects it.
compile_status=0
"$driver" -show "-march=$march" -mabi=lp64 -O0 -S -fno-inline -x whirl "-Yb,$phase_dir" \
    -Wb,-tt14:0xffffffff,-tt39:1,-tt41:3,-tt54:3 "$stem.B" -o "$stem.s.pending" \
    > backend.log 2>&1 || compile_status=$?
inspect_rv64_whirl "$stem" inspector.log
grep -Eq '^[[:space:]]+U8ADD$' "$stem.T"
if [ "$compile_status" -ne 0 ]; then
    printf 'Backend failed for %s with exit %s\n' "$case_name" "$compile_status" >&2
    cat backend.log >&2
    exit "$compile_status"
fi

mv "$stem.s.pending" "$stem.s"
run_stage assemble.log "${cross}as" "-march=$march" -mabi=lp64 -mno-relax \
    -o "$stem.o" "$stem.s"
grep -Eq "^$procedure:" "$stem.s"
grep -Eq '^[[:space:]]+add[[:space:]]' "$stem.s"
case "$case_name" in
    asm-add64-locals.case)
        grep -Eq '^[[:space:]]+ld[[:space:]].*\((sp|fp|s0|x2|x8)\)' "$stem.s"
        grep -Eq '^[[:space:]]+sd[[:space:]].*\((sp|fp|s0|x2|x8)\)' "$stem.s"
        ;;
    asm-add64-globals.case)
        for symbol in add64_left add64_right add64_sum; do
            grep -Eq "^$symbol:" "$stem.s"
        done
        grep -Eq '^[[:space:]]+ld[[:space:]]' "$stem.s"
        grep -Eq '^[[:space:]]+sd[[:space:]]' "$stem.s"
        ;;
esac
if [ "$march" = rv64im ]; then
    grep -Fq 'WHIRL tree input to Convert_WHIRL_To_OPs:' "$stem.cg.t"
    set --
    if [ "$procedure" = add64_locals ]; then
        set -- --defsym ADD64_LOCALS=1
    fi
    for vector in carry wraparound; do
        mkdir "$vector"
        cp "$stem.s" "$vector/add64.s"
        cp ../rv64-add64-start.s "$vector/add64-start.s"
        (
            cd "$vector"
            case "$vector" in
                carry) run_rv64_qemu add64 "$@" --defsym ADD64_A=0xffffffff --defsym ADD64_EXPECTED=0x100000000 ;;
                wraparound) run_rv64_qemu add64 "$@" --defsym ADD64_A=-1 --defsym ADD64_EXPECTED=0 ;;
            esac
        )
    done
fi
printf 'PASS %s\n' "$case_name"

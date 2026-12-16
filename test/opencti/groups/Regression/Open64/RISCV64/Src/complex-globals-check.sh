#!/bin/sh
# Verify complex initializer order and load the values through the LP64D ABI.
set -eu
export LC_ALL=C
case_name=${1##*/}
read -r mode < "$1"
case "$mode" in
    asm|qemu) ;;
    *) printf 'Unexpected complex global check: %s\n' "$mode" >&2; exit 1 ;;
esac

. ./rv64-harness.sh
mapclang=${OPEN64_RV64_CLANG_FRONTEND:-mapclang}
for tool in "$mapclang" "$driver" "$bin_dir/ir_b2a" "${cross}as" "${cross}readelf"; do
    if ! command -v "$tool" >/dev/null 2>&1; then
        printf 'Unavailable RV64 tool: %s\n' "$tool" >&2
        exit 77
    fi
done
if [ "$mode" = qemu ]; then require_rv64_execution_tools; fi
export LD_LIBRARY_PATH="$phase_dir${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}" LD_BIND_NOW=1

stem=rv64-complex-globals
mkdir "$case_name.artifacts"
cd "$case_name.artifacts"
cp "../$stem.c" "../$stem-start.s" .
run_stage frontend.log "$mapclang" -cc1 -triple riscv64-unknown-linux-gnu -target-abi lp64d \
    -target-feature +m -target-feature +a -target-feature +f -target-feature +d -target-feature +c \
    -O0 -emit-llvm -o "$stem.B.pending" "$PWD/$stem.c"
mv "$stem.B.pending" "$stem.B"
run_stage compile.log "$driver" -O0 -S -fno-inline -x whirl "-Yb,$phase_dir" \
    -march=rv64gc -mabi=lp64d "$stem.B" -o "$stem.s"
inspect_rv64_whirl "$stem" inspector.log
grep -Fq 'return __imag__ complex_c4[1];' "$stem.T"
grep -Eq 'C4:.*1\.000000,.*2\.000000' "$stem.T"
grep -Eq 'C8:.*-3\.000000000000000,.*4\.000000000000000' "$stem.T"

# A symbol's directives must contain only its exact sequence of components.
check_components()
{
    symbol=$1
    directive=$2
    awk -v label="$symbol:" -v directive="$directive" '
        $1 == label { active = 1; next }
        active && $1 != directive { exit }
        active { print $2 }
    ' "$stem.s" > "$symbol.components"
    run_stage "$symbol.diff" diff -u - "$symbol.components"
}

check_components complex_c4 .4byte <<'C4'
0x3f800000
0x40000000
0x80000000
0x80000001
0x3f800000
0x40000000
C4
check_components complex_c8 .8byte <<'C8'
0xc008000000000000
0x4010000000000000
0x8000000000000000
0x1
0xc008000000000000
0x4010000000000000
C8
check_components complex_c8_ro .8byte <<'C8_RO'
0x8000000000000000
0x4010000000000000
C8_RO

run_stage assemble.log "${cross}as" -march=rv64gc -mabi=lp64d -mno-relax -o "$stem.o" "$stem.s"
run_stage object.log "${cross}readelf" -SsW "$stem.o"
awk '
    /^[[:space:]]*\[[[:space:]]*[0-9]+\][[:space:]]+\.rodata[[:space:]]/ &&
        /[[:space:]]A[[:space:]]+[0-9]/ {
        rodata = $0
        sub(/^[[:space:]]*\[[[:space:]]*/, "", rodata)
        sub(/\].*$/, "", rodata)
    }
    $8 == "complex_c4" && $4 == "OBJECT" && $3 == 24 { c4 = 1 }
    $8 == "complex_c8" && $4 == "OBJECT" && $3 == 48 { c8 = 1 }
    $8 == "complex_c8_ro" && $4 == "OBJECT" && $3 == 16 { c8_ro = $7 }
    END { exit !(c4 && c8 && rodata != "" && c8_ro == rodata) }
' object.log

if [ "$mode" = qemu ]; then
    run_stage assemble-start.log "${cross}as" -march=rv64gc -mabi=lp64d -mno-relax \
        -o "$stem-start.o" "$stem-start.s"
    run_stage link.log "${cross}ld" -m elf64lriscv --no-relax -static -e _start \
        -o "$stem.elf" "$stem-start.o" "$stem.o"
    run_rv64_executable "$stem.elf" rv64gc
fi
printf 'PASS %s\n' "$case_name"

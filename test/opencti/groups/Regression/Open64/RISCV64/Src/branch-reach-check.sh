#!/bin/sh
# Exercise the fixed-width B/J reach boundary at -O0.
set -eu
export LC_ALL=C
case_name=${1##*/}
read -r span < "$1"
case "$span" in
    near) large=113; small=4; distance=4092; expected=0x8091a2b3c4d5e688 ;;
    far) large=113; small=5; distance=4096; expected=0x8091a2b3c4d5e689 ;;
    jal-limit) large=29126; small=7; distance=1048572; expected=0x72ea61d950c7c5e6 ;;
    out-of-range) large=29126; small=8; distance=1048576 ;;
    *) printf 'Unrecognized branch fixture: %s\n' "$span" >&2; exit 1 ;;
esac

. ./rv64-harness.sh
require_rv64_compiler
export LD_LIBRARY_PATH="$phase_dir${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
test_root=$PWD
mkdir "$case_name.artifacts"
cd "$case_name.artifacts"
source=rv64-branch-reach.c
cp "$test_root/$source" "$source"
run_stage writer.log "$bin_dir/riscv64_whirl_fixture" --branch-reach "$large" "$small" "$PWD/$source" branch.B.pending
mv branch.B.pending branch.B
run_stage inspector.log "$bin_dir/ir_b2a" -st -src branch.B branch.T
grep -Fq 'if (a < b)' branch.T
grep -Eq 'I4U8LT' branch.T
grep -Fq 'return 29;' branch.T

# Save both the driver's verdict and the same lowered input viewed as a trace.
status=0
"$driver" -O0 -S -fno-inline -x whirl "-Yb,$phase_dir" branch.B -o branch.s > compile.log 2>&1 || status=$?
printf 'Driver exit status: %s\n' "$status" > compile-status.log
trace_status=0
"$phase_dir/be" -O0 -S -fs,branch.trace.s -ft,branch.verified-lower.t \
    -tt14:0xffffffff -tt39:1 -fB,branch.B "$source" > trace.log 2>&1 || trace_status=$?
grep -Eq '^[[:space:]]+FALSEBR ' branch.verified-lower.t
if [ "$span" = out-of-range ]; then
    test "$status" -ne 0
    test "$trace_status" -ne 0
    diagnostic="RV64 CG conditional target is $distance bytes from JAL and outside its range"
    grep -Fq "$diagnostic" compile.log
    grep -Fq "$diagnostic" trace.log
    test ! -e branch.s
    test ! -e branch.trace.s
    printf 'PASS %s\n' "$case_name"
    exit 0
fi
test "$status" -eq 0
test "$trace_status" -eq 0
run_stage trace-assembly.diff diff -u branch.s branch.trace.s

for tool in "${cross}as" "${cross}readelf" "${cross}objdump"; do
    if ! command -v "$tool" >/dev/null 2>&1; then
        printf 'Unavailable RV64 assembly tool: %s\n' "$tool" >&2
        exit 77
    fi
done
run_stage assemble.log "${cross}as" -march=rv64im -mabi=lp64 -mno-relax -o branch.o branch.s
run_stage object-disassembly.log "${cross}objdump" -dr -M no-aliases branch.o
run_stage relocations.log "${cross}readelf" -Wr branch.o

# Validate the distances and opcodes in machine code, with the JAL
# displacement measured from its own instruction at byte 4.
jump_count=0
if [ "$span" = near ]; then
    target=$(printf '%x' "$distance")
else
    jump_count=1
    target=$(printf '%x' "$((distance + 4))")
fi
awk -v target="$target" -v jumps="$jump_count" '
    $1 == "0:" && $3 == "bgeu" && $4 == "a0,a1," target && !jumps { ++branch }
    $1 == "0:" && $3 == "bltu" && $4 == "a0,a1,8" && jumps { ++branch }
    $1 == "4:" && $3 == "jal" && $4 == "zero," target { ++jump }
    $1 == target ":" && $3 == "addi" && $4 == "a0,zero,29" { ++destination }
    END { exit !(branch == 1 && jump == jumps && destination == 1) }
' object-disassembly.log
awk -v jumps="$jump_count" '
    $3 ~ /^R_RISCV_/ { ++relocs }
    $3 == "R_RISCV_BRANCH" && $1 ~ /^0+$/ { ++branch }
    $3 == "R_RISCV_JAL" && $1 ~ /^0+4$/ { ++jump }
    END { exit !(branch == 1 && jump == jumps && relocs == 1 + jumps) }
' relocations.log
printf '%s: target offset 0x%s, transfer displacement %s bytes\n' "$span" "$target" "$distance" > branch-layout.log

case "$case_name" in
    qemu-*)
        cp "$test_root/rv64-branch-reach-start.s" branch-start.s
        run_rv64_qemu branch --defsym "FALLTHROUGH=$expected"
        ;;
esac
printf 'PASS %s\n' "$case_name"

#!/bin/sh
# Check the typed WHIRL, native RV64 assembly, and optional LP64 execution.
set -eu
export LC_ALL=C
case_name=${1##*/}
read -r mode < "$1"
case "$mode" in
    assembly|qemu) ;;
    *) printf 'Unrecognized indirect-call mode: %s\n' "$mode" >&2; exit 1 ;;
esac

. ./rv64-harness.sh
require_rv64_compiler
for tool in "${cross}as" "${cross}readelf" "${cross}objdump"; do
    if ! command -v "$tool" >/dev/null 2>&1; then
        printf 'Unavailable RV64 assembly tool: %s\n' "$tool" >&2
        exit 77
    fi
done
export LD_LIBRARY_PATH="$phase_dir${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
test_root=$PWD
mkdir "$case_name.artifacts"
cd "$case_name.artifacts"

for stem in indirect-caller indirect-three indirect-seven; do
    source="rv64-$stem.c"
    cp "$test_root/$source" "$source"
    run_stage "$stem.writer.log" "$bin_dir/riscv64_whirl_fixture" "--$stem" "$PWD/$source" "$stem.B.pending"
    mv "$stem.B.pending" "$stem.B"
    run_stage "$stem.inspector.log" "$bin_dir/ir_b2a" -st -src "$stem.B" "$stem.T"
    run_stage "$stem.compile.log" "$driver" -O0 -S -fno-inline -x whirl "-Yb,$phase_dir" "$stem.B" -o "$stem.s"
    sed -n 's/^ //p' "$stem.s" > "$stem.instructions"
    run_stage "$stem.assemble.log" "${cross}as" -march=rv64im -mabi=lp64 -mno-relax -o "$stem.o" "$stem.s"
done

grep -Eq '^[[:space:]]+U8ICALL[[:space:]]' indirect-caller.T
grep -Fq 'unsigned long result = target(value);' indirect-caller.T
grep -Fq 'return result + value;' indirect-caller.T
run_stage trace.log "$phase_dir/be" -O0 -S -fs,indirect-caller.trace.s -ft,indirect-caller.verified-lower.t \
    -tt14:0xffffffff -tt39:1 -fB,indirect-caller.B rv64-indirect-caller.c
run_stage trace-assembly.diff diff -u indirect-caller.s indirect-caller.trace.s
grep -Eq '^[[:space:]]+U8ICALL[[:space:]]' indirect-caller.verified-lower.t

printf '%s\n' 'addi a0,a0,3' 'jalr zero,0(ra)' > indirect-three.expected
printf '%s\n' 'addi a0,a0,7' 'jalr zero,0(ra)' > indirect-seven.expected
run_stage indirect-three.diff diff -u indirect-three.expected indirect-three.instructions
run_stage indirect-seven.diff diff -u indirect-seven.expected indirect-seven.instructions

# Allow the allocator to place the save slots while requiring aligned,
# distinct in-frame storage and matching saves/restores around the call.
frame=$(sed -n '1s/^addi sp,sp,-\([0-9][0-9]*\)$/\1/p' indirect-caller.instructions)
ra_slot=$(sed -n '2s/^sd ra,\([0-9][0-9]*\)(sp)$/\1/p' indirect-caller.instructions)
s2_slot=$(sed -n '3s/^sd s2,\([0-9][0-9]*\)(sp)$/\1/p' indirect-caller.instructions)
test -n "$frame"
test -n "$ra_slot"
test -n "$s2_slot"
test "$frame" -gt 0
test "$((frame % 16))" -eq 0
test "$ra_slot" != "$s2_slot"
for slot in "$ra_slot" "$s2_slot"; do
    test "$((slot % 8))" -eq 0
    test "$((slot + 8))" -le "$frame"
done
printf '%s\n' "addi sp,sp,-$frame" "sd ra,$ra_slot(sp)" "sd s2,$s2_slot(sp)" \
    'addi s2,a1,0' 'addi t0,a0,0' 'addi a0,s2,0' 'jalr ra,0(t0)' 'add a0,a0,s2' \
    "ld s2,$s2_slot(sp)" "ld ra,$ra_slot(sp)" "addi sp,sp,$frame" 'jalr zero,0(ra)' \
    > indirect-caller.expected
run_stage indirect-caller.diff diff -u indirect-caller.expected indirect-caller.instructions
run_stage caller-relocations.log "${cross}readelf" -r indirect-caller.o
grep -Fq 'There are no relocations' caller-relocations.log
run_stage caller-disassembly.log "${cross}objdump" -dr indirect-caller.o
grep -Eq '[[:space:]]000280e7[[:space:]]' caller-disassembly.log
grep -Eq '[[:space:]]00008067[[:space:]]' caller-disassembly.log

if [ "$mode" = qemu ]; then
    require_rv64_execution_tools
    cp "$test_root/rv64-indirect-call-start.s" indirect-call-start.s
    run_stage assemble-start.log "${cross}as" -march=rv64im -mabi=lp64 -mno-relax \
        -o indirect-call-start.o indirect-call-start.s
    run_stage link.log "${cross}ld" -m elf64lriscv --no-relax -static -e _start \
        -o indirect-call.elf indirect-call-start.o indirect-caller.o indirect-three.o indirect-seven.o
    run_rv64_executable indirect-call.elf
fi
printf 'PASS %s\n' "$case_name"

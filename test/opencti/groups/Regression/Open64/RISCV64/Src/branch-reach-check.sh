#!/bin/sh
# Exercise the fixed-width B and JAL limits with the shared RV64 backend.
set -eu
export LC_ALL=C
case_name=${1##*/}
read -r span < "$1"
case "$span" in
    near) large=90; small=8; distance=4092; expected=0x6666666666666613 ;;
    far) large=92; small=1; distance=4096; expected=0x68acf13579be01ea ;;
    jal-limit) large=23360; small=90; distance=1048568; expected=0xd27d27d27d27711f ;;
    out-of-range) large=23360; small=91; distance=1048584; expected=0xd27d27d27d277120 ;;
    *) printf 'Unrecognized branch fixture: %s\n' "$span" >&2; exit 1 ;;
esac

. ./rv64-harness.sh
require_rv64_compiler
require_rv64_execution_tools
export LD_LIBRARY_PATH="$phase_dir${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
test_root=$PWD
mkdir "$case_name.artifacts"
cd "$case_name.artifacts"
source=rv64-branch-reach.c
cp "$test_root/$source" "$source"
run_stage writer.log "$bin_dir/riscv64_whirl_fixture" --branch-reach "$large" "$small" "$PWD/$source" branch.B.pending
mv branch.B.pending branch.B

run_stage compile.log "$driver" -O0 -S -fno-inline -march=rv64im -mabi=lp64 \
    -x whirl "-Yb,$phase_dir" branch.B -o branch.s
inspect_rv64_whirl branch inspector.log
grep -Fq 'if (a < b)' branch.T
grep -Eq 'I4U8LT' branch.T
grep -Fq 'return 29;' branch.T

run_stage assemble.log "${cross}as" -march=rv64im -mabi=lp64 -mrelax -o branch.o branch.s
run_stage relocations.log "${cross}readelf" -Wr branch.o
run_stage inspect-link.log "${cross}ld" -m elf64lriscv --no-relax -static \
    -Ttext=0x10000 -e branch_reach -o branch-inspect.elf branch.o
run_stage disassembly.log "${cross}objdump" -d -M no-aliases --stop-address=0x10060 branch-inspect.elf

# Measure from each transfer instruction, using resolved instruction
# addresses. The long form uses the AUIPC PC for both halves of the address.
awk -v span="$span" -v distance="$distance" '
    function hex(s,    n, i, digit) {
        sub(/^0x/, "", s)
        sub(/:$/, "", s)
        n = 0
        for (i = 1; i <= length(s); ++i) {
            digit = index("0123456789abcdef", substr(s, i, 1)) - 1
            if (digit < 0) exit 1
            n = 16 * n + digit
        }
        return n
    }
    $3 == "bgeu" || $3 == "bltu" {
        if (branch++) exit 1
        split($4, op, ",")
        pc = hex($1)
        skip = hex(op[3]) - pc
        if (span == "near") {
            if ($3 != "bgeu" || skip != distance) exit 1
            verified = 1
        } else if ($3 != "bltu" || skip != (span == "out-of-range" ? 12 : 8)) {
            exit 1
        }
    }
    branch && $3 == "jal" && hex($1) == pc + 4 {
        split($4, op, ",")
        if (span == "near" || span == "out-of-range" ||
            op[1] != "zero" || hex(op[2]) - pc - 4 != distance) exit 1
        verified = 1
    }
    branch && $3 == "auipc" && hex($1) == pc + 4 {
        split($4, op, ",")
        if (span != "out-of-range" || op[1] != "t6") exit 1
        high = hex(op[2]) * 4096
    }
    branch && $3 == "jalr" && hex($1) == pc + 8 {
        split($4, op, ",")
        if (span == "near") next
        if (span != "out-of-range" || op[1] != "zero" || op[2] !~ /\(t6\)$/) exit 1
        sub(/\(t6\)$/, "", op[2])
        if (high + op[2] != distance) exit 1
        verified = 1
    }
    END { if (!verified) exit 1 }
' disassembly.log

if [ "$span" = out-of-range ]; then
    grep -q 'R_RISCV_PCREL_HI20' relocations.log
    grep -q 'R_RISCV_PCREL_LO12_I' relocations.log
fi
printf '%s: resolved transfer displacement %s bytes\n' "$span" "$distance" > branch-layout.log

case "$case_name" in
    qemu-*)
        cp "$test_root/rv64-branch-reach-start.s" branch-start.s
        run_rv64_qemu branch --defsym "FALLTHROUGH=$expected"
        ;;
esac
printf 'PASS %s\n' "$case_name"

#!/bin/sh
# Drive the native compiler on fixed frames and full-width constant leaves.
set -eu
export LC_ALL=C

case_name=$(basename "$1")
read -r mode fixture < "$1"
case "$mode:$fixture" in
    assembly:large-constant|qemu:large-constant|assembly:stack-spill|qemu:stack-spill) ;;
    *) printf 'Unrecognized stack or constant case: %s\n' "$case_name" >&2; exit 1 ;;
esac

. ./rv64-harness.sh
require_rv64_compiler
LD_LIBRARY_PATH="$phase_dir${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
export LD_LIBRARY_PATH
test_root=$PWD
mkdir "$case_name.artifacts"
cd "$case_name.artifacts"

# Retain the native output and source-interleaved mapped WHIRL for one input.
compile_fixture()
{
    stem=$1
    shift
    run_stage writer.log "$bin_dir/riscv64_whirl_fixture" "$@" "$PWD/$stem.c" "$stem.B.pending"
    mv "$stem.B.pending" "$stem.B"
    run_stage inspector.log "$bin_dir/ir_b2a" -st -src "$stem.B" "$stem.T"
    run_stage compile.log "$driver" -O0 -S -fno-inline -x whirl "-Yb,$phase_dir" "$stem.B" -o "$stem.s"
    test ! -e "$stem.o"
    symbol=$(printf '%s' "$stem" | tr '-' '_')
    awk -v symbol="$symbol" '
        $0 == symbol ":" { in_body = 1; next }
        index($0, ".size " symbol ",") == 1 { in_body = 0 }
        in_body { sub(/^[[:space:]]+/, ""); print }
    ' "$stem.s" > instructions.log
    test -s instructions.log
}

# Check one unsigned bit pattern at the native assembly and QEMU boundaries.
check_constant()
(
    bits=$1
    mkdir "$bits"
    cd "$bits"
    printf 'unsigned long large_constant(void)\n{\n    return %sUL;\n}\n' "$bits" > large-constant.c
    compile_fixture large-constant --large-constant "$bits"
    grep -Fq "$(printf 'return %sUL;' "$bits")" large-constant.T
    grep -Eq '^[[:space:]]+U8INTCONST ' large-constant.T
    awk '
        /^(lui a0,[0-9]+|addi a0,(zero|a0),-?[0-9]+|addiw a0,a0,-?[0-9]+|slli a0,a0,12)$/ { count++; next }
        /^jalr zero,0\(ra\)$/ { returns++; next }
        { bad = 1 }
        END { if (bad || count == 0 || returns != 1 || $0 != "jalr zero,0(ra)") exit 1 }
    ' instructions.log
    case "$bits" in
        0x0123456789abcdef|0xfedcba9876543210|0x7fffffffffffffff|0x8000000000000000)
            grep -qx 'slli a0,a0,12' instructions.log ;;
        0x000000007fffffff)
            grep -qx 'addiw a0,a0,-1' instructions.log ;;
    esac
    if [ "$mode" = qemu ]; then
        printf '.equ EXPECTED_CONSTANT,%s\n' "$bits" > large-constant-start.s
        cat "$test_root/rv64-large-constant-start.s" >> large-constant-start.s
        run_rv64_qemu large-constant
    fi
)

if [ "$fixture" = large-constant ]; then
    for bits in 0x0000000000000800 0x000000007fffffff 0x0000000080000000 \
        0x00000000ffffffff 0xffffffff7fffffff 0xfffffffffffff7ff 0x0123456789abcdef \
        0xfedcba9876543210 0x7fffffffffffffff 0x8000000000000000 0xffffffffffffffff; do
        check_constant "$bits"
    done
else
    cp "$test_root/rv64-stack-spill.c" stack-spill.c
    compile_fixture stack-spill --stack-spill
    grep -Fq 'slots[511] = a;' stack-spill.T
    grep -Fq 'return (a + b) * (slots[511] ^ b);' stack-spill.T
    grep -Eq 'U8STID 4088[[:space:]]' stack-spill.T
    grep -Eq 'U8U8LDID 4088[[:space:]]' stack-spill.T
    run_stage stack-layout.log awk -f "$test_root/rv64-stack-assembly.awk" instructions.log
    if [ "$mode" = qemu ]; then
        cp "$test_root/rv64-stack-spill-start.s" stack-spill-start.s
        run_rv64_qemu stack-spill
    fi
fi
printf 'PASS %s\n' "$case_name"

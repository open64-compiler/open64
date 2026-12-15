#!/bin/sh
# Verify the native shared pass traces and execute the resulting add64 leaf.
set -eu
export LC_ALL=C
. ./rv64-harness.sh
require_rv64_compiler

mkdir asm-shared-op-allocation
cd asm-shared-op-allocation
cp ../rv64-add64.c .
run_stage writer.log "$bin_dir/riscv64_whirl_fixture" --add64 "$PWD/rv64-add64.c" add64.B.pending
mv add64.B.pending add64.B
LD_LIBRARY_PATH="$phase_dir${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
export LD_LIBRARY_PATH
compile_status=0
"$driver" -O0 -S -fno-inline -x whirl "-Yb,$phase_dir" \
    -Wb,-tt14:0xffffffff,-tt39:1,-tt41:3,-tt54:3 add64.B -o add64.s.pending \
    > compile.log 2>&1 || compile_status=$?
if [ -f add64.t ]; then
    mv add64.t add64.shared-cg.t
fi
run_stage inspector.log "$bin_dir/ir_b2a" -st -src add64.B add64.T
grep -Fq 'return a + b; /* RV64 add64 source fixture */' add64.T
grep -Eq '^[[:space:]]+U8ADD$' add64.T
if [ "$compile_status" -ne 0 ]; then
    printf '%s\n' 'Stage failed: compile.log' >&2
    cat compile.log >&2
    exit "$compile_status"
fi
mv add64.s.pending add64.s
test -s add64.s
test ! -e add64.o

for vector in carry wraparound; do
    mkdir "$vector"
    cp add64.s "$vector/"
    cp ../rv64-add64-start.s "$vector/add64-start.s"
    (
        cd "$vector"
        case "$vector" in
            carry) run_rv64_qemu add64 --defsym ADD64_A=0xffffffff --defsym ADD64_EXPECTED=0x100000000 ;;
            wraparound) run_rv64_qemu add64 --defsym ADD64_A=-1 --defsym ADD64_EXPECTED=0 ;;
        esac
    )
done

# Require whole-PU expansion and a register assignment for an ADD input
# or result. The return PREG can already be dedicated, and a successful
# preference can bypass the allocator's "Allocated register" message.
if [ ! -s add64.shared-cg.t ] ||
    ! grep -Fq 'WHIRL tree input to Convert_WHIRL_To_OPs:' add64.shared-cg.t; then
    printf '%s\n' 'Missing shared whole-procedure WHIRL-to-OP trace for add64' >&2
    exit 1
fi
if ! awk '
    /^expand (OPC_)?U8ADD:/ {
        for (field = 3; field <= NF; ++field) {
            if ($field ~ /^TN[0-9]+$/) add_tn[$field] = 1
        }
    }
    /^Register Assignment for BB/ { assigning = 1 }
    assigning && /^Allocated register [^[:space:]]+ for TN[0-9]+/ && ($5 in add_tn) {
        matched = 1
    }
    assigning && /^OP:[[:digit:]]+>> .* :- add[[:space:]]/ {
        for (field = 1; field <= NF; ++field) {
            if ($field ~ /^TN[0-9]+\([^)]+\)$/) {
                split($field, parts, "(")
                if (parts[1] in add_tn) matched = 1
            }
        }
    }
    END { exit !matched }
' add64.shared-cg.t; then
    printf '%s\n' 'LRA did not record a register allocation for an unassigned U8ADD input or result' >&2
    exit 1
fi
printf '%s\n' 'PASS asm-shared-op-allocation.case'

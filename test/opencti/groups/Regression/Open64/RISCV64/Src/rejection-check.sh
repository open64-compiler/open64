#!/bin/sh
# Require the exact user diagnostic, expected exit status, and absent output.
set -eu
export LC_ALL=C
case_name=${1##*/}
read -r mode < "$1"

. ./rv64-harness.sh
require_rv64_compiler
export LD_LIBRARY_PATH="$phase_dir${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
test_root=$PWD
mkdir "$case_name.artifacts"
cd "$case_name.artifacts"

fixture="--reject-$mode"
source=rv64-rejections.c
arch=
case "$mode" in
    fp-return|fp-expression)
        diagnostic='RV64 CG does not support floating-point or complex values'
        marker='F8ADD' ;;
    atomic-rmw)
        diagnostic='RV64 CG does not support atomic operations'
        marker='INTRINSIC_CALL .*FETCH_AND_ADD_I8' ;;
    atomic-fence)
        diagnostic='RV64 CG does not support atomic operations'
        marker='INTRINSIC_CALL .*ATOM_THREAD_FENCE' ;;
    rv64ima-atomic-fence)
        arch=rv64ima
        fixture=--reject-atomic-fence
        diagnostic='RV64 CG does not support this atomic intrinsic'
        marker='INTRINSIC_CALL .*ATOM_THREAD_FENCE' ;;
    variadic|variadic-call)
        diagnostic='RV64 CG does not support variadic calling conventions'
        marker='flags: varargs prototype' ;;
    aggregate)
        diagnostic='RV64 CG does not support aggregate or wide calling conventions'
        marker='Variable of type Payload .*KIND_STRUCT' ;;
    asm-operand)
        source=rv64-invalid-asm-operand.c
        diagnostic="invalid 'asm': invalid operand reference"
        marker='ASM_STMT .*#%A0' ;;
    object|backend-object|debug)
        fixture=
        source=rv64-leaf.c
        marker='U8INTCONST 42' ;;
    *) printf 'Unrecognized RV64 rejection case: %s\n' "$mode" >&2; exit 1 ;;
esac
cp "$test_root/$source" "$source"
case "$mode" in
    asm-operand)
        mapclang=${OPEN64_RV64_CLANG_FRONTEND:-mapclang}
        run_stage frontend.log "$mapclang" -cc1 -triple riscv64-unknown-linux-gnu -target-abi lp64d \
            -target-feature +m -target-feature +a -target-feature +f -target-feature +d -target-feature +c \
            -O0 -emit-llvm -o reject.B.pending "$PWD/$source"
        ;;
    *)
        case "$mode" in
            object|backend-object|debug) set -- ;;
            *) set -- "$fixture" ;;
        esac
        run_stage writer.log "$bin_dir/riscv64_whirl_fixture" "$@" "$PWD/$source" reject.B.pending
        ;;
esac
mv reject.B.pending reject.B
# Unlike a normal stage, a rejection succeeds only on the documented error path.
require_rejection()
{
    log=$1
    expected_status=$2
    expected_diagnostic=$3
    output=$4
    shift 4
    status=0
    "$@" > "$log" 2>&1 || status=$?
    printf 'Exit status: %s\n' "$status" > "$log.status"
    if [ "$status" -ne "$expected_status" ] ||
       ! grep -Fq "$expected_diagnostic" "$log" || [ -e "$output" ]; then
        printf 'Incorrect rejection of %s (status %s)\n' "$case_name" "$status" >&2
        cat "$log" >&2
        exit 1
    fi
}

case "$mode" in
    object)
        require_rejection driver.log 2 'RV64 driver does not produce object files from compiler input' reject.o \
            "$driver" -O0 -c -fno-inline -x whirl "-Yb,$phase_dir" reject.B -o reject.o
        ;;
    backend-object)
        require_rejection backend.log 4 'RV64 CG does not emit object files' reject.o \
            "$phase_dir/be" -O0 -S -fo,reject.o -fB,reject.B "$source"
        ;;
    debug)
        require_rejection driver.log 2 'RV64 CG does not emit debug information' reject.s \
            "$driver" -O0 -S -g -fno-inline -x whirl "-Yb,$phase_dir" reject.B -o reject.s
        run_stage debug-disabled.log "$driver" -O0 -S -g0 -fno-inline -x whirl \
            "-Yb,$phase_dir" reject.B -o no-debug.s
        grep -Fq 'jalr zero,0(ra)' no-debug.s
        ;;
    asm-operand)
        # Keep any assembly prefix written before CG reports the error.
        require_rejection driver.log 2 "$diagnostic" reject.s \
            "$driver" -O0 -S -fno-inline -x whirl "-Yb,$phase_dir" -march=rv64gc -mabi=lp64d \
            -Wb,-tt41:2 reject.B -o reject.s.pending
        grep -Fq ",[1:4],Error,$diagnostic" driver.log
        if [ -f reject.s.pending ] && grep -Eq '^[[:space:]]*#%A0[[:space:]]*$' reject.s.pending; then
            printf 'Invalid asm reached assembly output\n' >&2
            exit 1
        fi
        ;;
    *)
        require_rejection driver.log 2 "$diagnostic" reject.s \
            "$driver" -O0 -S -fno-inline -x whirl "-Yb,$phase_dir" ${arch:+"-march=$arch"} reject.B -o reject.s
        require_rejection backend.log 4 "$diagnostic" reject.trace.s \
            "$phase_dir/be" -O0 -S -tr11 -tt14:0xffffffff ${arch:+"-TARG:isa=$arch"} \
            -fs,reject.trace.s -ft,reject.admission.t -fB,reject.B "$source"
        grep -Fq 'Driver dump after IR_READ' reject.admission.t
        if grep -Fq 'driver, after lowering' reject.admission.t; then
            printf 'Unexpected lowering before rejection of %s\n' "$case_name" >&2
            exit 1
        fi
        ;;
esac
inspect_rv64_whirl reject inspector.log
grep -Eq "$marker" reject.T
case "$mode" in
    variadic-call) grep -Eq 'U8CALL.*variadic_external' reject.T ;;
esac
printf 'PASS %s\n' "$case_name"

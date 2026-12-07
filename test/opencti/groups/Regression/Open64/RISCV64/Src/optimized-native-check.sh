#!/bin/sh
# Compile the same mapped fixture at each level and reuse the RV64 execution oracles.
set -eu
export LC_ALL=C
case_name=${1##*/}
read -r mode stem < "$1"
case "$mode" in
    matrix) levels='0 1 2 3' ;;
    schedule-off|phase-images) levels= ;;
    *) printf 'Unrecognized RV64 optimization check: %s\n' "$mode" >&2; exit 1 ;;
esac

. ./rv64-harness.sh
require_rv64_compiler
for phase in wopt.so lno.so ipl.so; do
    if [ ! -r "$phase_dir/$phase" ]; then
        printf 'Unavailable RV64 optimizer: %s\n' "$phase_dir/$phase" >&2
        exit 77
    fi
done
LD_LIBRARY_PATH="$phase_dir${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
# Require immediate symbol resolution for the loaded optimizer components.
LD_BIND_NOW=1
export LD_LIBRARY_PATH LD_BIND_NOW
test_root=$PWD
source="rv64-$stem.c"
start="rv64-$stem-start.s"
definitions=
constant=
writer_option="--$stem"
case "$stem" in
    leaf) writer_option= ;;
    large-constant)
        constant=0x89abcdef01234567
        definitions="EXPECTED_CONSTANT=$constant"
        ;;
    signed-branch) start=rv64-branch-start.s; definitions='SIGNED_BRANCH=1' ;;
    unsigned-branch) start=rv64-branch-start.s ;;
    mul64) start=rv64-arithmetic-start.s; definitions='CHECK_ARITHMETIC=1' ;;
    div64) start=rv64-arithmetic-start.s; definitions='CHECK_ARITHMETIC=2' ;;
    udiv64) start=rv64-arithmetic-start.s; definitions='CHECK_ARITHMETIC=3' ;;
    rem64) start=rv64-arithmetic-start.s; definitions='CHECK_ARITHMETIC=4' ;;
    urem64) start=rv64-arithmetic-start.s; definitions='CHECK_ARITHMETIC=5' ;;
    add64|u32-to-u64|counted-loop|scheduled-integer) ;;
    *) printf 'Unrecognized RV64 optimization fixture: %s\n' "$stem" >&2; exit 1 ;;
esac

mkdir "$case_name.artifacts"
cd "$case_name.artifacts"
if [ -n "$constant" ]; then
    printf 'unsigned long large_constant(void)\n{\n    return %sUL;\n}\n' "$constant" > "$source"
else
    cp "$test_root/$source" .
fi
set --
if [ -n "$writer_option" ]; then
    set -- "$writer_option"
    if [ -n "$constant" ]; then
        set -- "$@" "$constant"
    fi
fi
run_stage writer.log "$bin_dir/riscv64_whirl_fixture" "$@" "$PWD/$source" "$stem.B.pending"
mv "$stem.B.pending" "$stem.B"
run_stage inspector.log "$bin_dir/ir_b2a" -st -src "$stem.B" "$stem.T"

# Test both existing CG controls for disabling postallocation scheduling.
check_schedule()
{
    trace=$1
    awk '
        /^RV64 allocated leaf schedule/ { seen = 1; last = -1; next }
        seen && $1 == "cycle" {
            if ($2 <= last) bad = 1
            last = $2
            cycle[$3] = $2
        }
        END {
            exit !(seen && !bad && ("mul" in cycle) && ("add" in cycle) &&
                   ("xor" in cycle) && ("jalr" in cycle) &&
                   cycle["mul"] < cycle["xor"] && cycle["add"] < cycle["xor"] &&
                   cycle["xor"] < cycle["jalr"])
        }
    ' "$trace"
}

for level in $levels; do
    mkdir "O$level"
    (
        cd "O$level"
        cp "../$stem.B" .
        run_stage compile.log "$driver" -show "-O$level" -S -fno-inline -x whirl "-Yb,$phase_dir" \
            -Wb,-tt14:0xffffffff,-tt39:1,-tt25:1,-tt31:1,-tt41:3,-tt52:1,-tt54:3 \
            "$stem.B" -o "$stem.s"
        mv "$stem.t" "$stem.O$level.t"
        case "$level" in
            0|1) grep -Fq -- '-PHASE:l=off:w=off:c' compile.log ;;
            2) grep -Fq -- '-PHASE:l=off:w:c' compile.log ;;
            3) grep -Fq -- '-PHASE:l:w:c' compile.log
               grep -Fq 'processed to RL_LNO' "$stem.O$level.t" ;;
        esac
        if [ "$level" -ge 2 ]; then
            grep -Fq 'processed to RL_MAINOPT' "$stem.O$level.t"
            if [ "$stem" = scheduled-integer ]; then
                check_schedule "$stem.O$level.t"
            fi
            if [ "$stem" = counted-loop ]; then
                awk '
                    $1 == "addi" && $2 ~ /^sp,sp,-[0-9]+$/ {
                        frame = -substr($2, 7)
                    }
                    ($1 == "ld" || $1 == "sd") && $2 ~ /\(sp\)$/ {
                        addr = $2
                        sub(/^[^,]*,/, "", addr)
                        sub(/\(sp\)$/, "", addr)
                        if (addr < 0 || addr % 8 || addr + 8 > frame) bad = 1
                        if ($1 == "ld") loads++
                        else stores++
                    }
                    END { exit !(frame > 0 && frame % 16 == 0 && loads && stores && !bad) }
                ' "$stem.s"
            fi
        fi
        if [ "$stem" = add64 ]; then
            for vector in carry wraparound; do
                mkdir "$vector"
                (
                    cd "$vector"
                    cp "../$stem.s" .
                    cp "$test_root/$start" "$stem-start.s"
                    case "$vector" in
                        carry) run_rv64_qemu "$stem" --defsym ADD64_A=0xffffffff --defsym ADD64_EXPECTED=0x100000000 ;;
                        wraparound) run_rv64_qemu "$stem" --defsym ADD64_A=-1 --defsym ADD64_EXPECTED=0 ;;
                    esac
                )
            done
        else
            cp "$test_root/$start" "$stem-start.s"
            set --
            if [ -n "$definitions" ]; then
                set -- --defsym "$definitions"
            fi
            run_rv64_qemu "$stem" "$@"
        fi
    )
done

if [ "$mode" = schedule-off ]; then
    for option in local_sched post_local_sched; do
        mkdir "$option"
        (
            cd "$option"
            cp "../$stem.B" .
            cp "$test_root/$start" "$stem-start.s"
            run_stage compile.log "$driver" -show -O2 -S -fno-inline -x whirl "-Yb,$phase_dir" \
                "-CG:$option=off" -Wb,-tt14:0xffffffff,-tt39:1,-tt25:1,-tt52:1 "$stem.B" -o "$stem.s"
            mv "$stem.t" "$stem.unscheduled.t"
            grep -Fq 'processed to RL_MAINOPT' "$stem.unscheduled.t"
            if grep -Fq 'RV64 allocated leaf schedule' "$stem.unscheduled.t"; then
                printf 'Scheduling ran with %s disabled\n' "$option" >&2
                exit 1
            fi
            run_rv64_qemu "$stem"
        )
    done
fi
if [ "$mode" = phase-images ]; then
    for phase in wopt lno; do
        mkdir "$phase"
        (
            cd "$phase"
            cp "../$stem.B" stage-input.B
            case "$phase" in
                wopt) phase_flags=-PHASE:l=off:w:c=off; level=-O2; suffix=O ;;
                lno) phase_flags=-PHASE:l:w=off:c=off; level=-O3; suffix=N ;;
            esac
            run_stage optimizer.log "$phase_dir/be" "$phase_flags" "$level" \
                -TARG:isa=rv64im:abi=lp64:processor=generic -fB,stage-input.B stage-input.B
            mv "stage-input.$suffix" "$stem.after-$phase.B"
            run_stage inspector.log "$bin_dir/ir_b2a" -st -src \
                "$stem.after-$phase.B" "$stem.after-$phase.T"
            grep -Fq 'FUNC_ENTRY' "$stem.after-$phase.T"
            grep -Fq 'while (n != 0)' "$stem.after-$phase.T"
        )
    done
fi
printf 'PASS %s\n' "$case_name"

#!/bin/sh
# Verify final WHIRL storage classes and common-symbol merging at link time.
set -eu
export LC_ALL=C

stem=${1%.case}
frontend=${OPEN64_RV64_CLANG_FRONTEND:?set the mapclang path}
ir=${OPEN64_RV64_IR_TOOLS:?set the WHIRL tools directory}/ir_b2a
source=$(readlink -f storage.c)
peer=$(readlink -f peer.c)
oracle=$(readlink -f start.s)
expected=UGLOBAL
case "$stem" in
    default) set -- ;;
    no-common) set -- -fcommon -fno-common ;;
    common) set -- -fno-common -fcommon; expected=COMMON ;;
    link-common) set -- -fno-common -fcommon; expected=COMMON ;;
    *) exit 2 ;;
esac

mkdir "$stem.artifacts"
cd "$stem.artifacts"
if [ "$stem" = link-common ]; then
    driver=${OPEN64_RV64_DRIVER:?set the Open64 driver}
    phase=${OPEN64_RV64_PHASE_DIR:?set the RV64 phase directory}
    llvm=${OPEN64_RV64_LLVM_BIN:?set the LLVM tools directory}
    qemu=${OPEN64_QEMU_RISCV64:-qemu-riscv64}
    frontend_dir=$(dirname "$frontend")
    for input in "$source" "$peer"; do
        base=${input##*/}
        base=${base%.c}
        "$driver" -show -keep -clang -O0 -S -fno-inline -march=rv64gc -mabi=lp64d \
            "-Yf,$frontend_dir" "-Yb,$phase" "$@" "$input" -o "$base.s" > "$base.compile.log" 2>&1
        if [ -f "$base.t" ]; then mv "$base.t" "$base.cg.t"; fi
    done
else
    "$frontend" -cc1 -emit-llvm -O0 -triple riscv64-unknown-linux-gnu -target-abi lp64d \
        -target-feature +m -target-feature +a -target-feature +f -target-feature +d \
        -target-feature +c "$@" -DCHECK_DECLARATIONS -x c "$source" -o storage.B > frontend.log 2>&1
fi

"$ir" -st -src storage.B storage.T > inspect.log 2>&1
awk -v expected="$expected" -v link_case="$stem" '
    BEGIN {
        want["tentative"] = expected
        want["extern_then_tentative"] = expected
        want["tentative_then_init"] = "DGLOBAL"
        want["explicit_zero"] = "DGLOBAL"
        want["no_common_attr"] = "UGLOBAL"
        want["common_attr"] = "COMMON"
        want["const_tentative"] = expected
        want["local"] = "FSTATIC"
        if (link_case != "link-common") {
            want["external_only"] = "EXTERN"
            want["referenced_before_definition"] = "DGLOBAL"
            want["incomplete_array"] = expected
            want["section_override"] = "UGLOBAL"
        }
    }
    /^\[[0-9]+\]:[[:space:]]/ {
        symbol = $2
        sub(/\[.*$/, "", symbol)
    }
    $1 == "Sclass:" && symbol in want && $2 == want[symbol] { seen[symbol]++ }
    END {
        for (name in want) {
            if (seen[name] != 1) {
                print name, "expected", want[name] > "/dev/stderr"
                failed = 1
            }
        }
        exit failed
    }
' storage.T

if [ "$stem" = link-common ]; then
    grep -Eq '^\.comm tentative,4,4$' storage.s
    grep -Eq '^\.comm tentative,4,4$' peer.s
    grep -Eq '^\.comm extern_then_tentative,4,4$' storage.s
    for input in storage.s peer.s "$oracle"; do
        base=${input##*/}
        base=${base%.s}
        "$llvm/clang" --target=riscv64-linux-gnu -march=rv64gc -mabi=lp64d -mno-relax \
            -c "$input" -o "$base.o" > "$base.assemble.log" 2>&1
    done
    "$llvm/ld.lld" -m elf64lriscv --no-relax -static -e _start \
        -o common.elf start.o storage.o peer.o > link.log 2>&1
    status=0
    timeout -k 2s 10s "$qemu" ./common.elf > qemu.log 2>&1 || status=$?
    printf 'QEMU exit status: %s\n' "$status" >> qemu.log
    test "$status" -eq 0
fi

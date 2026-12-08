#!/bin/sh
# Compare LP64 code and the Zihintntl frontend profile with GCC 14.3.
set -eu
export LC_ALL=C
ulimit -c 0

name=${1%.case}
driver=${OPEN64_RV64_DRIVER:-/opt/open64-rv64/bin/opencc}
phase=${OPEN64_RV64_PHASE_DIR:-/opt/open64-rv64/libexec}
frontend=${OPEN64_RV64_CLANG_FRONTEND:-$phase/mapclang}
inspector=${OPEN64_RV64_IR_TOOLS:-/opt/open64-rv64/bin}/ir_b2a
cross=${OPEN64_RV64_CROSS_PREFIX:-riscv64-linux-gnu-}
qemu=${OPEN64_QEMU_RISCV64:-qemu-riscv64}
gcc=${OPEN64_RV64_GCC14:-riscv64-linux-gnu-gcc}
source=$(readlink -f open64-soft.c)
gcc_source=$(readlink -f gcc-soft.c)
start=$(readlink -f start.s)
march=rv64gc
case "$name" in
    assembly|gcc-to-open64|open64-to-gcc|whirl-abi) ;;
    profile|profile-versioned)
        march=rv64gc_zihintntl
        if [ "$name" = profile-versioned ]; then
            march=rv64gc_zihintntl1p0
        fi
        source="${OPEN64_SOURCE_ROOT:-/src}/test/opencti/groups/Regression/riscv-gcc-regression"
        source="$source/upstream/gcc-14.3.0/gcc/testsuite/gcc.target/riscv/predef-28.c"
        ;;
    *) exit 2 ;;
esac

export LD_LIBRARY_PATH="$phase${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}" LD_BIND_NOW=1

# Capture a replayable command and diagnostics for each stage.
run_stage()
{
    log=$1
    shift
    printf '%s\n' "$*" > "$log"
    if ! "$@" >> "$log" 2>&1; then
        cat "$log" >&2
        exit 1
    fi
}

stem=${source##*/}
stem=${stem%.c}
mkdir "$name.artifacts"
cd "$name.artifacts"
run_stage gcc-version.log "$gcc" -dumpfullversion
grep -qx '14.3.0' gcc-version.log

case "$name" in
    profile|profile-versioned)
        # Check driver routing without starting code generation. Map the
        # exact upstream source separately and inspect its binary WHIRL.
        run_stage driver-profile.log "$driver" -### -clang -O0 -S -fno-inline "-march=$march" \
            -mabi=lp64 -mcmodel=medlow "-Yf,$(dirname "$frontend")" "-Yb,$phase" "$source"
        grep -Eq 'mapclang.*-target-abi.*lp64.*-riscv-zihintntl' driver-profile.log
        if grep -Eq -- '-CG:[^ ]*zihintntl' driver-profile.log; then
            exit 1
        fi
        run_stage gcc-syntax.log "$gcc" -O0 "-march=$march" -mabi=lp64 -mcmodel=medlow \
            -fsyntax-only "$source"
        run_stage gcc-macros.log "$gcc" -O0 "-march=$march" -mabi=lp64 -mcmodel=medlow \
            -dM -E -x c /dev/null
        set -- -cc1 -triple riscv64-unknown-linux-gnu -target-abi lp64 \
            -target-feature +m -target-feature +a -target-feature +f -target-feature +d \
            -target-feature +c
        run_stage frontend.log "$frontend" "$@" -emit-llvm -O0 -riscv-zihintntl \
            -x c "$source" -o "$stem.B"
        run_stage inspect.log "$inspector" -st -src "$stem.B" "$stem.T"
        run_stage open64-macros.log "$frontend" "$@" -dM -E -riscv-zihintntl -x c /dev/null
        run_stage base-macros.log "$frontend" "$@" -dM -E -x c /dev/null
        for log in open64-macros.log gcc-macros.log; do
            grep -qx '#define __riscv_arch_test 1' "$log"
            grep -qx '#define __riscv_float_abi_soft 1' "$log"
            grep -qx '#define __riscv_flen 64' "$log"
            grep -qx '#define __riscv_zihintntl 1000000' "$log"
        done
        for log in open64 gcc; do
            grep -E '^#define __riscv_(i|m|a|f|d|c|zicsr|zifencei|zihintntl) ' \
                "$log-macros.log" | sort > "$log-extensions.txt"
            test "$(wc -l < "$log-extensions.txt")" -eq 9
        done
        cmp open64-extensions.txt gcc-extensions.txt
        if grep -q '^#define __riscv_zihintntl ' base-macros.log; then
            exit 1
        fi
        grep -Fq 'return 0;' "$stem.T"
        grep -Fq 'I4RETURN_VAL' "$stem.T"
        exit 0
        ;;
esac

run_stage compile.log "$driver" -show -clang -keep -O0 -S -fno-inline "-march=$march" \
    -mabi=lp64 -mcmodel=medlow "-Yf,$(dirname "$frontend")" "-Yb,$phase" \
    -Wb,-tt14:0xffffffff,-tt39:1,-tt41:3,-tt54:3 "$source" -o "$stem.s"
if [ -f "$stem.t" ]; then
    mv "$stem.t" "$stem.cg.t"
fi
run_stage inspect.log "$inspector" -st -src "$stem.B" "$stem.T"
run_stage assemble.log "${cross}as" "-march=$march" -mabi=lp64 -o open64.o "$stem.s"
run_stage open64-elf.log "${cross}readelf" -hA open64.o
grep -Fq 'soft-float ABI' open64-elf.log

if [ "$name" = whirl-abi ]; then
    status=0
    "$driver" -O0 -S -fno-inline -x whirl -march=rv64gc -mabi=lp64d "-Yb,$phase" \
        "$stem.B" -o incompatible.s > mismatch.log 2>&1 || status=$?
    test "$status" -eq 2
    grep -Fq 'ELF64 little-endian WHIRL image for the selected RV64 ABI' mismatch.log
    test ! -e incompatible.s
    exit 0
fi

run_stage gcc-compile.log "$gcc" -O0 -fno-inline -ffreestanding "-march=$march" -mabi=lp64 \
    -c "$gcc_source" -o gcc.o
run_stage gcc-elf.log "${cross}readelf" -hA gcc.o
grep -Fq 'soft-float ABI' gcc-elf.log
case "$name" in
    assembly)
        grep -Fq 'return a + b;' "$stem.T"
        grep -Eq 'F8ADD' "$stem.T"
        grep -Eq 'F4MPY' "$stem.T"
        grep -Eq 'fmv\.d\.x[[:space:]]+ft[0-7],[[:space:]]*a[12]' "$stem.s"
        grep -Eq 'fmv\.w\.x[[:space:]]+ft[0-7],[[:space:]]*a[12]' "$stem.s"
        grep -Eq 'fmv\.x\.d[[:space:]]+a0,[[:space:]]*ft[0-7]' "$stem.s"
        grep -Eq 'fmv\.x\.w[[:space:]]+a0,[[:space:]]*ft[0-7]' "$stem.s"
        grep -Eq 'fadd\.d[[:space:]]' "$stem.s"
        grep -Eq 'fmul\.s[[:space:]]' "$stem.s"
        grep -Eq 'call[[:space:]]+gcc_soft_double' "$stem.s"
        grep -Eq 'call[[:space:]]+gcc_soft_float' "$stem.s"
        exit 0
        ;;
    gcc-to-open64) entry=check_gcc_to_open64 ;;
    open64-to-gcc) entry=check_open64_to_gcc ;;
esac

run_stage start.log "$gcc" "-march=$march" -mabi=lp64 -x assembler-with-cpp \
    "-DCHECK_ENTRY=$entry" -c "$start" -o start.o
run_stage link.log "${cross}ld" -m elf64lriscv --no-relax -static -e _start \
    -o mixed.elf start.o open64.o gcc.o
run_stage qemu.log timeout -k 2s 10s "$qemu" ./mixed.elf
printf '%s\n' 'QEMU exit status: 0' >> qemu.log

#!/bin/sh
# Validate the RV64 two-byte data emitted from binary16 WHIRL.
set -eu
export LC_ALL=C
ulimit -c 0

case_name=${1##*/}
stem=${case_name%.case}
abi=lp64d
integer_abi=0
mode=$stem
case "$stem" in
    *-lp64) abi=lp64; integer_abi=1; mode=${stem%-lp64} ;;
esac
frontend=${OPEN64_RV64_CLANG_FRONTEND:-mapclang}
driver=${OPEN64_RV64_DRIVER:-/opt/open64-rv64/bin/opencc}
phase=${OPEN64_RV64_PHASE_DIR:-/opt/open64-rv64/libexec}
inspector=${OPEN64_RV64_IR_TOOLS:-/opt/open64-rv64/bin}/ir_b2a
cross=${OPEN64_RV64_CROSS_PREFIX:-riscv64-linux-gnu-}
qemu=${OPEN64_QEMU_RISCV64:-qemu-riscv64}
case "$mode" in
    qemu-complex-globals) data=complex-globals ;;
    qemu-array-globals) data=array-globals ;;
    *) data=globals ;;
esac
source=$(readlink -f "$data.c")
start=$(readlink -f "$data-start.s")
export LD_LIBRARY_PATH="$phase${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}" LD_BIND_NOW=1

# Retain the full command and diagnostics in the case directory.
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

set --
if [ "$mode" = qemu-globals ]; then
    set -- -DDATA_ONLY
fi
mkdir "$stem.artifacts"
cd "$stem.artifacts"
run_stage frontend.log "$frontend" -cc1 -emit-llvm -O0 -triple riscv64-unknown-linux-gnu \
    -target-abi "$abi" -target-feature +m -target-feature +a -target-feature +f \
    -target-feature +d -target-feature +c "$@" "$source" -o globals.B.pending
mv globals.B.pending globals.B
run_stage compile.log "$driver" -show -O0 -S -fno-inline -x whirl "-Yb,$phase" \
    -march=rv64gc -mabi="$abi" globals.B -o globals.s
if [ -f globals.t ]; then
    mv globals.t globals.cg.t
fi
run_stage inspect.log "$inspector" -st -src globals.B globals.T

if [ "$mode" = asm-globals ]; then
    grep -Fq 'return 23;' globals.T
    grep -E -A1 '^\[[0-9]+\]: half_minus_zero \[' globals.T | grep -Fq 'VAL: 32768'
else
    if grep -Fq 'globals_control' globals.s; then
        printf '%s\n' 'The data-only case emitted a procedure' >&2
        exit 1
    fi
fi

run_stage assembler.log "${cross}as" -march=rv64gc -mabi="$abi" -mno-relax \
    -o globals.o globals.s
run_stage elf.log "${cross}readelf" -hSWsr globals.o
run_stage symbols.log "${cross}objdump" -t globals.o
run_stage bytes.log "${cross}objdump" -s -j .data -j .rodata globals.o
grep -Eq '\.bss[[:space:]]+NOBITS' elf.log
case "$abi" in
    lp64) grep -Eq 'Flags:[[:space:]]+0x[01]([[:space:]]|,|$)' elf.log ;;
    lp64d) grep -Fq 'double-float ABI' elf.log ;;
esac
if [ "$mode" = qemu-complex-globals ]; then
    grep -Eq '\.complex_half.*size 4.*STRUCT' globals.T
    grep -Eq '[[:space:]]g[[:space:]]+O[[:space:]]+\.data[[:space:]]+0*4[[:space:]]+c2_data$' symbols.log
    grep -Eq '[[:space:]]g[[:space:]]+O[[:space:]]+\.rodata[[:space:]]+0*4[[:space:]]+c2_const$' symbols.log
    grep -Eq '[[:space:]]g[[:space:]]+O[[:space:]]+\.bss[[:space:]]+0*4[[:space:]]+c2_bss$' symbols.log
elif [ "$mode" = qemu-array-globals ]; then
    grep -Eq '[[:space:]]g[[:space:]]+O[[:space:]]+\.data[[:space:]]+0*8[[:space:]]+half_initialized$' symbols.log
    grep -Eq '[[:space:]]g[[:space:]]+O[[:space:]]+\.bss[[:space:]]+0*6[[:space:]]+half_tentative$' symbols.log
    grep -Eq 'size 8 M: ARRAY' globals.T
    grep -Eq 'U(4|8)U2ILOAD' globals.T
    grep -Eq 'R_RISCV_PCREL_HI20' elf.log
else
awk '
    BEGIN {
        expected["half_one_and_half"] = ".data"
        expected["half_minus_zero"] = ".data"
        expected["half_min_subnormal"] = ".data"
        expected["half_round_even"] = ".data"
        expected["half_explicit_zero"] = ".data"
        expected["half_zero_initialized"] = ".bss"
        expected["half_read_only"] = ".rodata"
        expected["half_local"] = ".data"
    }
    $NF in expected {
        binding = $NF == "half_local" ? "l" : "g"
        if ($2 == binding && $3 == "O" && $4 == expected[$NF] && $5 ~ /^0*2$/)
            found[$NF]++
    }
    END {
        for (sym in expected)
            if (found[sym] != 1) exit 1
    }
' symbols.log
grep -Eiq '003e0080[[:space:]]+0100003c[[:space:]]+00000040' bytes.log
grep -Eiq '^[[:space:]]*0+[[:space:]]+00c0[[:space:]]' bytes.log
fi

case "$mode" in
qemu-*)
    run_stage start-as.log "${cross}as" -march=rv64gc -mabi="$abi" -mno-relax \
        --defsym HALF_LP64="$integer_abi" -o start.o "$start"
    run_stage link.log "${cross}ld" -m elf64lriscv --no-relax -static -e _start \
        -o globals.elf start.o globals.o
    run_stage executable-elf.log "${cross}readelf" -hSWs globals.elf
    run_stage qemu.log timeout -k 2s 10s "$qemu" ./globals.elf
    printf '%s\n' 'QEMU exit status: 0' >> qemu.log
    ;;
esac

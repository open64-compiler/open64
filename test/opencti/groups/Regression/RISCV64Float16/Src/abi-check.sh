#!/bin/sh
# Verify the LP64D and LP64 register conventions with an independent assembly peer.
set -eu
export LC_ALL=C
ulimit -c 0

case_name=${1##*/}
stem=${case_name%.case}
frontend=${OPEN64_RV64_CLANG_FRONTEND:-mapclang}
driver=${OPEN64_RV64_DRIVER:-/opt/open64-rv64/bin/opencc}
phase=${OPEN64_RV64_PHASE_DIR:-/opt/open64-rv64/libexec}
inspector=${OPEN64_RV64_IR_TOOLS:-/opt/open64-rv64/bin}/ir_b2a
cross=${OPEN64_RV64_CROSS_PREFIX:-riscv64-linux-gnu-}
qemu=${OPEN64_QEMU_RISCV64:-qemu-riscv64}
source=$(readlink -f abi.c)
start=$(readlink -f abi-start.s)
export LD_LIBRARY_PATH="$phase${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}" LD_BIND_NOW=1
abi=lp64d
integer_abi=0
mode=$stem
case "$stem" in
    *-lp64) abi=lp64; integer_abi=1; mode=${stem%-lp64} ;;
esac
language=c
if [ "$mode" = asm-abi-cxx ]; then
    language=c++
fi

# Preserve the invocation and any failure diagnostics in the case directory.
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

mkdir "$stem.artifacts"
cd "$stem.artifacts"
run_stage frontend.log "$frontend" -cc1 -emit-llvm -O0 -triple riscv64-unknown-linux-gnu \
    -target-abi "$abi" -target-feature +m -target-feature +a -target-feature +f \
    -target-feature +d -target-feature +c -x "$language" "$source" -o abi.B.pending
mv abi.B.pending abi.B
compile_status=0
(run_stage compile.log "$driver" -show -O0 -S -fno-inline -x whirl "-Yb,$phase" \
    -march=rv64gc -mabi="$abi" -Wb,-tt14:0xffffffff,-tt39:1,-tt41:3,-tt54:3 abi.B -o abi.s) ||
    compile_status=$?
if [ -f abi.t ]; then
    mv abi.t abi.cg.t
fi
run_stage inspect.log "$inspector" -st -src abi.B abi.T
test "$compile_status" -eq 0
grep -Fq 'return oracle_half(tag, first, second);' abi.T
case "$abi" in
    lp64)
        grep -Eq 'U4PARM.*by_value' abi.T
        grep -Eq 'U4CALL.*oracle_half' abi.T
        grep -Fq 'U4INTCONST 32768 (0x8000)' abi.T
        grep -Fq 'U4INTCONST 1 (0x1)' abi.T
        ;;
    lp64d)
        grep -Eq 'F8PARM.*by_value' abi.T
        grep -Eq 'F8CALL.*oracle_half' abi.T
        grep -Fq 'F8TAS' abi.T
        grep -Fq '0xffffffffffff8000' abi.T
        grep -Fq '0xffffffffffff0001' abi.T
        ;;
esac

run_stage assemble.log "${cross}as" -march=rv64gc -mabi="$abi" -mno-relax -o abi.o abi.s
run_stage elf.log "${cross}readelf" -hAr abi.o
run_stage disassembly.log "${cross}objdump" -dr -M no-aliases abi.o
case "$abi" in
    lp64) grep -Eq 'Flags:[[:space:]]+0x[01]([[:space:]]|,|$)' elf.log ;;
    lp64d) grep -Fq 'double-float ABI' elf.log ;;
esac
# The freestanding peer is within the JAL range. A longer direct call with
# a call relocation satisfies the same ABI test.
grep -Eq 'R_RISCV_(JAL|CALL(_PLT)?)[[:space:]].*oracle_half' elf.log
# A shared CG leaf may use a bit-preserving copy or a stack slot for an
# incoming FP carrier. QEMU below checks the exact returned bits.
if [ "$abi" = lp64d ]; then
    grep -Eq '^[[:space:]]+fmv\.d\.x[[:space:]]+(fa0|f10),' abi.s
fi
awk '
    /^half_forward:/ { in_forward = 1 }
    in_forward && $1 == "addi" && $2 ~ /^(sp,sp|x2,x2),/ {
        split($2, operands, ",")
        size = operands[3] + 0
        if (size < 0 && size % 16 == 0) frame = -size
    }
    in_forward && /^[[:space:]]*[.]type[[:space:]]+half_literal,/ { in_forward = 0 }
    END { exit frame == 0 }
' abi.s

if [ "$mode" = qemu-abi ]; then
    run_stage start-as.log "${cross}as" -march=rv64gc -mabi="$abi" -mno-relax \
        --defsym HALF_LP64="$integer_abi" -o start.o "$start"
    run_stage link.log "${cross}ld" -m elf64lriscv --no-relax -static -e _start \
        -o abi.elf start.o abi.o
    run_stage executable-elf.log "${cross}readelf" -hA abi.elf
    status=0
    printf 'timeout -k 2s 10s %s ./abi.elf\n' "$qemu" > qemu.log
    timeout -k 2s 10s "$qemu" ./abi.elf >> qemu.log 2>&1 || status=$?
    printf 'QEMU exit status: %s\n' "$status" >> qemu.log
    if [ "$status" -ne 0 ]; then
        cat qemu.log >&2
        exit 1
    fi
fi

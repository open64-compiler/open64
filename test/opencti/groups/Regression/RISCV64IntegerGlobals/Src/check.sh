#!/bin/sh
# Check mapped integer storage, ELF placement, and selected linked object bytes.
set -eu
export LC_ALL=C
stem=${1%.case}
frontend=${OPEN64_RV64_CLANG_FRONTEND:?set the mapclang path}
driver=${OPEN64_RV64_DRIVER:?set the Open64 driver}
phase=${OPEN64_RV64_PHASE_DIR:?set the RV64 phase directory}
ir=${OPEN64_RV64_IR_TOOLS:?set the WHIRL tools directory}/ir_b2a
llvm=${OPEN64_RV64_LLVM_BIN:?set the LLVM tools directory}
qemu=${OPEN64_QEMU_RISCV64:-qemu-riscv64}
source=$(readlink -f integer-globals.c)
oracle=$(readlink -f start.s)
case "$stem" in
    bss) set -- ;;
    reject-aggregate) set -- -DTEST_AGGREGATE ;;
    *) exit 2 ;;
esac

mkdir "$stem.artifacts"
cd "$stem.artifacts"
"$frontend" -cc1 -emit-llvm -O0 -triple riscv64-unknown-linux-gnu -target-abi lp64d \
    -target-feature +m -target-feature +a -target-feature +f -target-feature +d \
    -target-feature +c -fno-common "$@" -x c "$source" -o integer-globals.B > frontend.log 2>&1
status=0
"$driver" -show -O0 -S -fno-inline -x whirl -march=rv64gc -mabi=lp64d \
    "-Yb,$phase" integer-globals.B -o integer-globals.s > compile.log 2>&1 || status=$?
if [ -f integer-globals.t ]; then mv integer-globals.t integer-globals.cg.t; fi
"$ir" -st -src integer-globals.B integer-globals.T > inspect.log 2>&1
if [ "$stem" = reject-aggregate ]; then
    test "$status" -ne 0
    grep -Fq 'requires a supported standalone integer object' compile.log
    test ! -e integer-globals.s
    exit 0
fi
test "$status" -eq 0

"$llvm/clang" --target=riscv64-linux-gnu -march=rv64gc -mabi=lp64d -mno-relax \
    -c integer-globals.s -o integer-globals.o > assemble.log 2>&1
"$llvm/llvm-objdump" -t integer-globals.o > symbols.log
"$llvm/llvm-readelf" -hSW integer-globals.o > sections.log
grep -Fq 'double-float ABI' sections.log
awk '
    BEGIN {
        bytes["data_byte"] = 1
        bytes["data_half"] = 2
        bytes["data_word"] = 4
        bytes["data_dword"] = 8
        bytes["read_only_word"] = 4
        bytes["local_byte"] = 1
    }
    $NF in bytes {
        binding = $NF == "local_byte" ? "l" : "g"
        section = $NF == "read_only_word" ? ".rodata" : ".data"
        if ($2 == binding && $3 == "O" && $4 == section && $5 ~ ("^0*" bytes[$NF] "$"))
            checked[$NF]++
    }
    END {
        for (name in bytes) if (checked[name] != 1) exit 1
    }
' symbols.log
grep -Eq '\.bss[[:space:]]+NOBITS' sections.log
grep -Eq 'g[[:space:]]+O[[:space:]]+\.bss[[:space:]]+0*1[[:space:]]+zero_byte$' symbols.log
grep -Eq 'g[[:space:]]+O[[:space:]]+\.bss[[:space:]]+0*8[[:space:]]+zero_dword$' symbols.log

"$llvm/clang" --target=riscv64-linux-gnu -march=rv64gc -mabi=lp64d -mno-relax \
    -c "$oracle" -o start.o > start.log 2>&1
"$llvm/ld.lld" -m elf64lriscv --no-relax -static -e _start \
    -o integer-globals.elf start.o integer-globals.o > link.log 2>&1
"$llvm/llvm-readelf" -hlWd integer-globals.elf > executable.log
if grep -Eq 'INTERP|NEEDED' executable.log; then exit 1; fi
status=0
timeout -k 2s 10s "$qemu" ./integer-globals.elf > qemu.log 2>&1 || status=$?
printf 'QEMU exit status: %s\n' "$status" >> qemu.log
test "$status" -eq 0

#!/bin/sh
# Compare mapped static storage, ELF placement, and linked bytes with GCC.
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
language=c
case "$stem" in
    bss) abi=lp64d; set -- ;;
    bss-lp64) abi=lp64; set -- ;;
    ctor-lp64|ctor-lp64d)
        abi=${stem##*-}
        source=$(readlink -f default-constructor.C)
        oracle=$(readlink -f ctor-start.s)
        language=c++
        set -- -std=gnu++17
        ;;
    reject-aggregate) abi=lp64d; set -- -DTEST_AGGREGATE ;;
    *) exit 2 ;;
esac

mkdir "$stem.artifacts"
cd "$stem.artifacts"
"$frontend" -cc1 -emit-llvm -O0 -triple riscv64-unknown-linux-gnu -target-abi "$abi" \
    -target-feature +m -target-feature +a -target-feature +f -target-feature +d \
    -target-feature +c -fno-common "$@" -x "$language" "$source" -o integer-globals.B > frontend.log 2>&1
status=0
"$driver" -show -O0 -S -fno-inline -x whirl -march=rv64gc -mabi="$abi" \
    "-Yb,$phase" integer-globals.B -o integer-globals.s > compile.log 2>&1 || status=$?
if [ -f integer-globals.t ]; then mv integer-globals.t integer-globals.cg.t; fi
"$ir" -st -src integer-globals.B integer-globals.T > inspect.log 2>&1
if [ "$stem" = reject-aggregate ]; then
    test "$status" -ne 0
    grep -Fq 'cannot emit the mapped global object or initializer' compile.log
    test ! -e integer-globals.s
    exit 0
fi
test "$status" -eq 0

"$llvm/clang" --target=riscv64-linux-gnu -march=rv64gc -mabi="$abi" -mno-relax \
    -c integer-globals.s -o integer-globals.o > assemble.log 2>&1
"$llvm/llvm-objdump" -t integer-globals.o > symbols.log
"$llvm/llvm-readelf" -hSW integer-globals.o > sections.log
case "$abi" in
    lp64) grep -Eq 'Flags:[[:space:]]+0x[01](, RVC)?$' sections.log ;;
    lp64d) grep -Fq 'double-float ABI' sections.log ;;
esac
case "$stem" in
ctor-*)
    "$llvm/llvm-readelf" -rW integer-globals.o > relocations.log
    grep -Eq '\.init_array[[:space:]]+INIT_ARRAY' sections.log
    grep -Fq '.rela.init_array' relocations.log
    grep -Fq 'R_RISCV_64' relocations.log
    grep -Eq '[[:space:]]l[[:space:]]+F[[:space:]]+\.text.*_GLOBAL__sub_I_' symbols.log
    grep -Fq 'SYMOFF: _GLOBAL__sub_I_' integer-globals.T
    ;;
*)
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
grep -Eq 'g[[:space:]]+O[[:space:]]+\.bss[[:space:]]+0*10[[:space:]]+zero_record$' symbols.log
grep -Eq 'g[[:space:]]+O[[:space:]]+\.bss[[:space:]]+0*6[[:space:]]+zero_array$' symbols.log
grep -Eq 'g[[:space:]]+O[[:space:]]+\.bss[[:space:]]+0*8[[:space:]]+zero_pointer$' symbols.log
grep -Fq 'Variable of type zero_record' integer-globals.T
    ;;
esac

"$llvm/clang" --target=riscv64-linux-gnu -march=rv64gc -mabi="$abi" -mno-relax \
    -c "$oracle" -o start.o > start.log 2>&1
gcc=${OPEN64_RV64_GCC_ORACLE:?set the GCC reference compiler}
"$gcc" -O0 -S -ffreestanding -fno-common -march=rv64gc -mabi="$abi" \
    "$@" -x "$language" "$source" -o gcc-reference.s > gcc.log 2>&1
"$llvm/clang" --target=riscv64-linux-gnu -march=rv64gc -mabi="$abi" -mno-relax \
    -c gcc-reference.s -o gcc-reference.o > gcc-reference.assemble.log 2>&1
"$llvm/llvm-objdump" -t gcc-reference.o > gcc-reference.symbols.log
for variant in integer-globals gcc-reference; do
    "$llvm/ld.lld" -m elf64lriscv --no-relax -static -e _start \
        -o "$variant.elf" start.o "$variant.o" > "$variant.link.log" 2>&1
    "$llvm/llvm-readelf" -hlWd "$variant.elf" > "$variant.executable.log"
    if grep -Eq 'INTERP|NEEDED' "$variant.executable.log"; then exit 1; fi
    status=0
    timeout -k 2s 10s "$qemu" "./$variant.elf" > "$variant.qemu.log" 2>&1 || status=$?
    printf 'QEMU exit status: %s\n' "$status" >> "$variant.qemu.log"
    test "$status" -eq 0
done

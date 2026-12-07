#!/bin/sh
# Inspect both relocation pairs and the compiler-defined data word.
set -eu
export LC_ALL=C
case_name=${1##*/}
read -r mode < "$1"
case "$mode" in
    assembly|qemu|bad-anchor|bad-range) ;;
    *) printf 'Unrecognized PC-relative data mode: %s\n' "$mode" >&2; exit 1 ;;
esac

. ./rv64-harness.sh
require_rv64_compiler
for tool in "${cross}as" "${cross}ld" "${cross}readelf" "${cross}objdump"; do
    if ! command -v "$tool" >/dev/null 2>&1; then
        printf 'Unavailable RV64 assembly tool: %s\n' "$tool" >&2
        exit 77
    fi
done
export LD_LIBRARY_PATH="$phase_dir${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
test_root=$PWD
mkdir "$case_name.artifacts"
cd "$case_name.artifacts"

for side in before after; do
    stem="pcrel-$side"
    source="rv64-$stem.c"
    label=".Lrv64_pcrel_pcrel_$side"
    cp "$test_root/$source" "$source"
    run_stage "$stem.writer.log" "$bin_dir/riscv64_whirl_fixture" "--$stem" "$PWD/$source" "$stem.B.pending"
    mv "$stem.B.pending" "$stem.B"
    run_stage "$stem.inspector.log" "$bin_dir/ir_b2a" -st -src "$stem.B" "$stem.T"
    grep -Fq 'return pcrel_data;' "$stem.T"
    grep -Eq 'U8U8LDID 0 .*pcrel_data' "$stem.T"
    run_stage "$stem.compile.log" "$driver" -O0 -S -fno-inline -x whirl "-Yb,$phase_dir" "$stem.B" -o "$stem.s"
    run_stage "$stem.trace.log" "$phase_dir/be" -O0 -S "-fs,$stem.trace.s" "-ft,$stem.verified-lower.t" \
        -tt14:0xffffffff -tt39:1 "-fB,$stem.B" "$source"
    run_stage "$stem.trace-assembly.diff" diff -u "$stem.s" "$stem.trace.s"
    if [ "$side" = before ]; then
        grep -Eq 'U8LDA 0 .*\.data>' "$stem.verified-lower.t"
    else
        grep -Eq 'U8LDA 0 .*pcrel_data' "$stem.verified-lower.t"
    fi
    grep -Eq 'U8U8ILOAD 0 ' "$stem.verified-lower.t"
    grep -Fxq "$label:" "$stem.s"
    grep -Fxq ' auipc a0,%pcrel_hi(pcrel_data)' "$stem.s"
    grep -Fxq " ld a0,%pcrel_lo($label)(a0)" "$stem.s"
    if [ "$side" = before ]; then
        grep -Fxq ' .dword 0x89abcdef01234567' "$stem.s"
    fi
    run_stage "$stem.assemble.log" "${cross}as" -march=rv64im -mabi=lp64 -mno-relax -o "$stem.o" "$stem.s"
    run_stage "$stem.relocations.log" "${cross}readelf" -Wr -Ws "$stem.o"
    run_stage "$stem.disassembly.log" "${cross}objdump" -dr "$stem.o"

    # Verify the LO12 symbol's value equals the HI20 relocation offset.
    # Exact relocation counts also exclude relaxation and GOT references.
    awk -v label="$label" -v reader="pcrel_$side" -v side="$side" '
        $3 ~ /^R_RISCV_/ {
            ++relocations
            if ($3 == "R_RISCV_PCREL_HI20" && $5 == "pcrel_data" &&
                $6 == "+" && $7 == "0" && $1 ~ /^0+$/) ++high
            if ($3 == "R_RISCV_PCREL_LO12_I" && $5 == label &&
                $6 == "+" && $7 == "0" && $1 ~ /^0+4$/ && $4 ~ /^0+$/) ++low
        }
        $8 == label && $2 ~ /^0+$/ && $5 == "LOCAL" && $7 != "UND" { section = $7 }
        $8 == reader && $2 ~ /^0+$/ && $4 == "FUNC" { text = $7 }
        $8 == "pcrel_data" && $7 == "UND" && side == "after" { ++data }
        $8 == "pcrel_data" && $4 == "OBJECT" && $3 == "8" && $7 != "UND" &&
            side == "before" { ++data }
        END { exit !(relocations == 2 && high == 1 && low == 1 &&
                     section != "" && section == text && data == 1) }
    ' "$stem.relocations.log"
done

cp "$test_root/rv64-pcrel-layout.ld" "$test_root/rv64-pcrel-start.s" .
run_stage assemble-start.log "${cross}as" -march=rv64im -mabi=lp64 -mno-relax \
    -o pcrel-start.o rv64-pcrel-start.s
run_stage link.log "${cross}ld" -m elf64lriscv --no-relax -static -T rv64-pcrel-layout.ld \
    -Map=pcrel-data.map -o pcrel-data.elf pcrel-before.o pcrel-after.o pcrel-start.o
run_stage linked-symbols.log "${cross}readelf" -Wr -Ws pcrel-data.elf
run_stage linked-disassembly.log "${cross}objdump" -dr pcrel-data.elf
grep -Fq 'There are no relocations' linked-symbols.log

# Read an unambiguous linked symbol address and print it in shell arithmetic form.
symbol_address()
{
    awk -v name="$1" '
        $8 == name && $7 != "UND" { address = $2; ++matches }
        END { if (matches != 1) exit 1; print "0x" address }
    ' linked-symbols.log
}

target=$(symbol_address pcrel_data)
for side in before after; do
    site=$(symbol_address "pcrel_$side")
    displacement=$((target - site))
    case "$side" in
        before) test "$displacement" -eq 6144 ;;
        after) test "$displacement" -eq -6148 ;;
    esac

    # Recompute the split from the linked addresses, then match both instruction
    # words at the exact site. The constants encode auipc a0 and ld a0,imm(a0).
    high=$(((displacement + 2048) >> 12))
    low=$((displacement - (high << 12)))
    auipc=$(printf '%08x' "$(( ((high & 0xfffff) << 12) | 0x517 ))")
    load=$(printf '%08x' "$(( ((low & 0xfff) << 20) | 0x53503 ))")
    high_pc=$(printf '%x:' "$((site))")
    low_pc=$(printf '%x:' "$((site + 4))")
    awk -v hi_pc="$high_pc" -v lo_pc="$low_pc" -v hi_word="$auipc" -v lo_word="$load" '
        $1 == hi_pc && $2 == hi_word { ++high }
        $1 == lo_pc && $2 == lo_word { ++low }
        END { exit !(high == 1 && low == 1) }
    ' linked-disassembly.log
    printf '%s: site=0x%x target=0x%x displacement=%+d HI20=%+d LO12=%+d\n' \
        "$side" "$((site))" "$((target))" "$displacement" "$high" "$low"
done > linked-pairs.log

if [ "$mode" = bad-anchor ] || [ "$mode" = bad-range ]; then
    mkdir "$mode"
    (
        cd "$mode"
        cp ../pcrel-after.o ../pcrel-start.o ../rv64-pcrel-layout.ld .
        set --
        if [ "$mode" = bad-anchor ]; then
            awk '
                /^\.Lrv64_pcrel_pcrel_before:$/ { label = $0; next }
                { print }
                /^ auipc / { print label }
            ' ../pcrel-before.s > pcrel-before.s
            diagnostic='%pcrel_lo missing matching %pcrel_hi'
        else
            sed 's/%pcrel_hi(pcrel_data)/%pcrel_hi(pcrel_far)/' ../pcrel-before.s > pcrel-before.s
            set -- --defsym pcrel_far=0x90000000
            diagnostic='relocation truncated to fit: R_RISCV_PCREL_HI20'
        fi
        run_stage assemble.log "${cross}as" -march=rv64im -mabi=lp64 -mno-relax -o pcrel-before.o pcrel-before.s
        status=0
        "${cross}ld" -m elf64lriscv --no-relax -static -T rv64-pcrel-layout.ld \
            "$@" -o rejected.elf pcrel-before.o pcrel-after.o pcrel-start.o > rejection.log 2>&1 || status=$?
        printf 'Linker exit status: %s\n' "$status" > rejection.status
        test "$status" -eq 1
        grep -Fq "$diagnostic" rejection.log
        test ! -e rejected.elf
    )
fi

if [ "$mode" = qemu ]; then
    require_rv64_execution_tools
    run_rv64_executable pcrel-data.elf
fi
printf 'PASS %s\n' "$case_name"

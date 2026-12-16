#!/bin/sh
# Check the exact boundary offsets for bytes and the nearest aligned offsets
# for larger widths. Each access has its own source, WHIRL and output directory.
set -eu
export LC_ALL=C

case_name=${1##*/}
read -r mode access < "$1"
case "$mode:$access" in
    assembly:load|assembly:store|qemu:load|qemu:store|unaligned:load|unaligned:store) ;;
    *) printf 'Unrecognized memory offset case: %s\n' "$case_name" >&2; exit 1 ;;
esac
. ./rv64-harness.sh
require_rv64_compiler
LD_LIBRARY_PATH="$phase_dir${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
export LD_LIBRARY_PATH

# The mapped fixture deliberately promises only byte alignment at offset 1.
# Exercise the same load/store hooks and check that they use eight byte ops.
if [ "$mode" = unaligned ]; then
    stem="offset-$access"
    source="rv64-unaligned-$access.c"
    test_root=$PWD
    mkdir "$case_name.artifacts"
    cd "$case_name.artifacts"
    cp "$test_root/$source" "$source"
    run_stage writer.log "$bin_dir/riscv64_whirl_fixture" "--$stem" 8 1 "$PWD/$source" "$stem.B.pending"
    mv "$stem.B.pending" "$stem.B"
    run_stage compile.log "$driver" -O0 -S -fno-inline -x whirl "-Yb,$phase_dir" "$stem.B" -o "$stem.s"
    inspect_rv64_whirl "$stem" inspector.log
    if [ "$access" = load ]; then
        grep -Eq 'U8U8ILOAD 1 ' "$stem.T"
        opcode=lbu
    else
        grep -Eq 'U8ISTORE 1 ' "$stem.T"
        opcode=sb
    fi
    awk -v opcode="$opcode" '$1 == opcode { count++ } END { exit count != 8 }' "$stem.s"
    printf 'PASS %s\n' "$case_name"
    exit 0
fi

# Build, inspect and test one naturally aligned slot of the matrix.
check_access()
(
    width=$1
    offset=$2
    folder="u$((width * 8))-$offset"
    mkdir "$folder"
    cd "$folder"
    stem="offset-$access"
    symbol="offset_$access"
    index=$((offset / width))
    if [ "$access" = load ]; then
        printf 'unsigned long %s(%s *base)\n{\n    return base[%s];\n}\n' \
            "$symbol" "$ctype" "$index" > "$stem.c"
        opcode=$load_op
        operands=a0
    else
        printf 'unsigned long %s(%s *base, unsigned long value)\n{\n    base[%s] = (%s)value;\n    return value;\n}\n' \
            "$symbol" "$ctype" "$index" "$ctype" > "$stem.c"
        opcode=$store_op
        operands=a1
    fi
    run_stage writer.log "$bin_dir/riscv64_whirl_fixture" "--$stem" "$width" "$offset" \
        "$PWD/$stem.c" "$stem.B.pending"
    mv "$stem.B.pending" "$stem.B"
    run_stage compile.log "$driver" -O0 -S -fno-inline -x whirl "-Yb,$phase_dir" "$stem.B" -o "$stem.s"
    inspect_rv64_whirl "$stem" inspector.log
    grep -Fq "base[$index]" "$stem.T"
    if [ "$access" = load ]; then
        grep -Eq "U8U${width}ILOAD $offset[[:space:]]" "$stem.T"
    else
        grep -Eq "U${width}ISTORE $offset[[:space:]]" "$stem.T"
    fi
    test ! -e "$stem.o"
    awk -v symbol="$symbol" '
        $0 == symbol ":" { in_body = 1; next }
        index($0, ".size " symbol ",") == 1 { in_body = 0 }
        in_body { sub(/^[[:space:]]+/, ""); print }
    ' "$stem.s" > instructions.log

    {
        if [ "$offset" -lt -2048 ]; then
            printf 'addi t0,a0,-2048\n%s %s,%s(t0)\n' "$opcode" "$operands" "$((offset + 2048))"
        elif [ "$offset" -gt 2047 ]; then
            printf 'addi t0,a0,%s\n%s %s,%s(t0)\n' \
                "$((2048 - width))" "$opcode" "$operands" "$((offset - 2048 + width))"
        else
            printf '%s %s,%s(a0)\n' "$opcode" "$operands" "$offset"
        fi
        if [ "$access" = store ]; then
            printf 'addi a0,a1,0\n'
        fi
        printf 'jalr zero,0(ra)\n'
    } > instructions.expected
    run_stage instructions.diff diff -u instructions.expected instructions.log

    if [ "$mode" = qemu ]; then
        cp ../../rv64-offset-start.s "$stem-start.s"
        set -- --defsym "ACCESS_WIDTH=$width" --defsym "ACCESS_OFFSET=$offset"
        if [ "$access" = store ]; then
            set -- "$@" --defsym ACCESS_STORE=1
        fi
        run_rv64_qemu "$stem" "$@"
    fi
)

mkdir "${case_name%.case}.memory"
cd "${case_name%.case}.memory"
printf 'width\tbyte_offset\n' > coverage.tsv
for width in 1 2 4 8; do
    case "$width" in
        1) ctype='unsigned char'; load_op=lbu; store_op=sb ;;
        2) ctype='unsigned short'; load_op=lhu; store_op=sh ;;
        4) ctype='unsigned int'; load_op=lwu; store_op=sw ;;
        8) ctype='unsigned long'; load_op=ld; store_op=sd ;;
    esac
    for offset in "$((-2048 - width))" -2048 "$((2048 - width))" 2048; do
        check_access "$width" "$offset"
        printf '%s\t%s\n' "$width" "$offset" >> coverage.tsv
    done
done
printf 'PASS %s\n' "$case_name"

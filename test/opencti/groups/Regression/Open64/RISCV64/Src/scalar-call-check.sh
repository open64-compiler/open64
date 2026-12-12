#!/bin/sh
# Compile separate LP64 caller and callee objects, optionally mixing compilers.
set -eu
export LC_ALL=C
case_name=$(basename "$1")
read -r mode family < "$1"
case "$family" in
    '') caller=scalar-caller; callee=scalar-callee ;;
    stack) caller=lp64-stack-caller; callee=lp64-stack-callee ;;
    vararg) caller=lp64-vararg-caller; callee=lp64-vararg-callee ;;
    pair) caller=lp64-pair-caller; callee=lp64-pair-callee ;;
    hidden) caller=lp64-hidden-caller; callee=lp64-hidden-callee ;;
    return-pair) caller=lp64-return-pair-caller; callee=lp64-return-pair-callee ;;
    *) printf 'Unrecognized LP64 call family: %s\n' "$family" >&2; exit 1 ;;
esac
callee_symbol=$(printf '%s' "$callee" | tr '-' '_')
gcc_stem=
case "$mode" in
    assembly|qemu) ;;
    open64-calls-gcc) gcc_stem=$callee ;;
    gcc-calls-open64) gcc_stem=$caller ;;
    *) printf 'Unrecognized scalar-call case: %s\n' "$case_name" >&2; exit 1 ;;
esac

. ./rv64-harness.sh
require_rv64_compiler
for tool in "${cross}as" "${cross}readelf"; do
    if ! command -v "$tool" >/dev/null 2>&1; then
        printf 'Unavailable RV64 assembly tool: %s\n' "$tool" >&2
        exit 77
    fi
done
LD_LIBRARY_PATH="$phase_dir${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
export LD_LIBRARY_PATH
test_root=$PWD
mkdir "$case_name.artifacts"
cd "$case_name.artifacts"

if [ -n "$gcc_stem" ]; then
    gcc=${OPEN64_RV64_GCC:-${cross}gcc}
    if ! command -v "$gcc" >/dev/null 2>&1; then
        printf 'Unavailable RV64 GCC: %s\n' "$gcc" >&2
        exit 77
    fi
    run_stage gcc-version.log "$gcc" --version
    run_stage gcc-target.log "$gcc" -dumpmachine
    grep -Eq '^riscv64-' gcc-target.log
fi

for stem in "$caller" "$callee"; do
    source="rv64-$stem.c"
    cp "$test_root/$source" "$source"
    if [ "$stem" = "$gcc_stem" ]; then
        run_stage "$stem.compile.log" "$gcc" -v -O2 -S -march=rv64im -mabi=lp64 -mcmodel=medany -mno-relax \
            -ffreestanding -fno-pic -fno-pie "$source" -o "$stem.s"
        grep -Eq '^[[:space:]]*\.ident[[:space:]]+"GCC:' "$stem.s"
    else
        run_stage "$stem.writer.log" "$bin_dir/riscv64_whirl_fixture" "--$stem" "$PWD/$source" "$stem.B.pending"
        mv "$stem.B.pending" "$stem.B"
        set --
        if [ -n "$gcc_stem" ]; then
            set -- -show -march=rv64im -mabi=lp64 -Wb,-tt14:0xffffffff,-tt39:1
        fi
        run_stage "$stem.compile.log" "$driver" -O0 -S -fno-inline -x whirl "-Yb,$phase_dir" \
            "$@" "$stem.B" -o "$stem.s"
        if [ -n "$gcc_stem" ]; then
            mv "$stem.t" "$stem.verified-lower.t"
        fi
        run_stage "$stem.inspector.log" "$bin_dir/ir_b2a" -st -src "$stem.B" "$stem.T"
    fi
    symbol=$(printf '%s' "$stem" | tr '-' '_')
    awk -v symbol="$symbol" '
        $0 == symbol ":" { in_body = 1; next }
        index($0, ".size " symbol ",") == 1 { in_body = 0 }
        in_body { sub(/^[[:space:]]+/, ""); print }
    ' "$stem.s" > "$stem.instructions"
    run_stage "$stem.assemble.log" "${cross}as" -march=rv64im -mabi=lp64 -mno-relax -o "$stem.o" "$stem.s"
    if [ -n "$gcc_stem" ]; then
        run_stage "$stem.elf.log" "${cross}readelf" -h -A -Wr "$stem.o"
        grep -Eq 'Class:[[:space:]]+ELF64' "$stem.elf.log"
        grep -Eq 'Machine:[[:space:]]+RISC-V' "$stem.elf.log"
        grep -Eq 'Flags:[[:space:]]+0x0[[:space:]]*$' "$stem.elf.log"
    fi
done

if [ -z "$family" ] && [ "$gcc_stem" != scalar-callee ]; then
    grep -Eq '^[[:space:]]+U8DIV$' scalar-callee.T
    grep -Fq 'return a / b;' scalar-callee.T
    printf '%s\n' 'divu a0,a0,a1' 'jalr zero,0(ra)' > scalar-callee.expected
    run_stage scalar-callee.diff diff -u scalar-callee.expected scalar-callee.instructions
fi

if [ -z "$family" ] && [ "$gcc_stem" != scalar-caller ]; then
    grep -Eq 'U8CALL.*scalar_callee' scalar-caller.T
    grep -Fq 'return result + a + b;' scalar-caller.T
    # Decode the frame size and slots from the compiler's actual instructions.
    frame=$(sed -n '1s/^addi sp,sp,-\([0-9][0-9]*\)$/\1/p' scalar-caller.instructions)
    ra_slot=$(sed -n '2s/^sd ra,\([0-9][0-9]*\)(sp)$/\1/p' scalar-caller.instructions)
    s1_slot=$(sed -n '3s/^sd s1,\([0-9][0-9]*\)(sp)$/\1/p' scalar-caller.instructions)
    s2_slot=$(sed -n '5s/^sd s2,\([0-9][0-9]*\)(sp)$/\1/p' scalar-caller.instructions)
    test -n "$frame" && test -n "$ra_slot" && test -n "$s1_slot" && test -n "$s2_slot"
    test "$frame" -gt 0 && test "$((frame % 16))" -eq 0
    for slot in "$ra_slot" "$s1_slot" "$s2_slot"; do
        test "$((slot % 8))" -eq 0 && test "$((slot + 8))" -le "$frame"
    done
    test "$ra_slot" != "$s1_slot" && test "$ra_slot" != "$s2_slot" && test "$s1_slot" != "$s2_slot"
    printf 'Call-site frame: %s bytes (16-byte aligned)\nra: %s(sp)\ns1: %s(sp)\ns2: %s(sp)\n' \
        "$frame" "$ra_slot" "$s1_slot" "$s2_slot" > frame.log
    printf '%s\n' "addi sp,sp,-$frame" "sd ra,$ra_slot(sp)" \
        "sd s1,$s1_slot(sp)" 'addi s1,a0,0' "sd s2,$s2_slot(sp)" 'addi s2,a1,0' \
        'addi a0,s2,0' 'addi a1,s1,0' 'call scalar_callee' \
        'add a0,a0,s1' "ld s1,$s1_slot(sp)" 'add a0,a0,s2' "ld s2,$s2_slot(sp)" \
        "ld ra,$ra_slot(sp)" "addi sp,sp,$frame" 'jalr zero,0(ra)' > scalar-caller.expected
    run_stage scalar-caller.diff diff -u scalar-caller.expected scalar-caller.instructions
fi
if [ "$family" = stack ]; then
    if [ "$gcc_stem" != "$callee" ]; then
        grep -Eq '^[[:space:]]+U8DIV$' "$callee.T"
        printf '%s\n' 'ld t1,0(sp)' 'ld t2,8(sp)' 'divu a0,t1,t2' \
            'jalr zero,0(ra)' > "$callee.expected"
        run_stage "$callee.diff" diff -u "$callee.expected" "$callee.instructions"
    fi
    if [ "$gcc_stem" != "$caller" ]; then
        grep -Eq 'U8CALL.*lp64_stack_callee' "$caller.T"
        grep -Eq 'U8STID[[:space:]]+0 .*\.SP>' "$caller.verified-lower.t"
        grep -Eq 'U8STID[[:space:]]+8 .*\.SP>' "$caller.verified-lower.t"
        grep -Fxq 'sd a1,0(sp)' "$caller.instructions"
        grep -Fxq 'sd a0,8(sp)' "$caller.instructions"
        frame=$(sed -n '1s/^addi sp,sp,-\([0-9][0-9]*\)$/\1/p' "$caller.instructions")
        test -n "$frame" && test "$frame" -ge 32 && test "$((frame % 16))" -eq 0
    fi
fi
if [ "$family" = vararg ]; then
    if [ "$gcc_stem" != "$callee" ]; then
        grep -Eq '^[[:space:]]+U8DIV$' "$callee.T"
        grep -Fq 'return numerator / denominator;' "$callee.T"
        grep -Eq 'I8I8LDID[[:space:]]+18 .*preg_I8' "$callee.verified-lower.t"
        grep -Eq 'I8STID[[:space:]]+0 .*vararg' "$callee.verified-lower.t"
        printf '%s\n' 'addi sp,sp,-16' 'sd a7,8(sp)' 'ld t1,8(sp)' 'ld t2,16(sp)' \
            'divu a0,t1,t2' 'addi sp,sp,16' 'jalr zero,0(ra)' > "$callee.expected"
        run_stage "$callee.diff" diff -u "$callee.expected" "$callee.instructions"
    fi
    if [ "$gcc_stem" != "$caller" ]; then
        grep -Eq 'U8CALL.*lp64_vararg_callee' "$caller.T"
        grep -Eq 'U8STID[[:space:]]+0 .*\.SP>' "$caller.verified-lower.t"
        grep -Eq 'I8STID[[:space:]]+18 .*preg_I8' "$caller.verified-lower.t"
        grep -Fxq 'sd a0,0(sp)' "$caller.instructions"
        grep -Eq '^ld a7,[[:digit:]]+\(sp\)$' "$caller.instructions"
    fi
fi
if [ "$family" = pair ]; then
    if [ "$gcc_stem" != "$callee" ]; then
        grep -Fq 'return pair.x / pair.y;' "$callee.T"
        grep -Eq 'I8STID[[:space:]]+0 .*pair>' "$callee.verified-lower.t"
        printf '%s\n' 'ld t2,0(sp)' 'divu a0,a7,t2' 'jalr zero,0(ra)' > "$callee.expected"
        run_stage "$callee.diff" diff -u "$callee.expected" "$callee.instructions"
    fi
    if [ "$gcc_stem" != "$caller" ]; then
        grep -Eq 'MPARM .*Payload' "$caller.T"
        grep -Eq 'I8STID[[:space:]]+18 .*preg_I8' "$caller.verified-lower.t"
        grep -Eq 'U8ISTORE[[:space:]]+8 ' "$caller.verified-lower.t"
        grep -Fxq 'sd t1,0(sp)' "$caller.instructions"
    fi
fi
if [ "$family" = hidden ]; then
    if [ "$gcc_stem" != "$callee" ]; then
        grep -Fq 'return *p;' "$callee.T"
        grep -Eq 'MRETURN_VAL' "$callee.T"
        grep -Eq 'U8ISTORE[[:space:]]+16 ' "$callee.verified-lower.t"
        grep -Eq '^[[:space:]]*sd t3,16\(a0\)$' "$callee.instructions"
    fi
    if [ "$gcc_stem" != "$caller" ]; then
        grep -Eq 'MCALL.*lp64_hidden_callee' "$caller.T"
        grep -Eq 'VCALL.*lp64_hidden_callee' "$caller.verified-lower.t"
        grep -Eq 'I8STID[[:space:]]+11 .*preg_I8' "$caller.verified-lower.t"
        grep -Fxq 'call lp64_hidden_callee' "$caller.instructions"
    fi
fi
if [ "$family" = return-pair ]; then
    if [ "$gcc_stem" != "$callee" ]; then
        grep -Fq 'return *p;' "$callee.T"
        grep -Eq 'U8STID[[:space:]]+11 .*preg_I8' "$callee.verified-lower.t"
        grep -Eq 'U8STID[[:space:]]+12 .*preg_I8' "$callee.verified-lower.t"
        printf '%s\n' 'ld a1,8(a0)' 'ld a0,0(a0)' 'jalr zero,0(ra)' > "$callee.expected"
        run_stage "$callee.diff" diff -u "$callee.expected" "$callee.instructions"
    fi
    if [ "$gcc_stem" != "$caller" ]; then
        grep -Eq 'MCALL.*lp64_return_pair_callee' "$caller.T"
        grep -Eq 'U8STID[[:space:]]+8 .*result>' "$caller.verified-lower.t"
        grep -Fxq 'call lp64_return_pair_callee' "$caller.instructions"
    fi
fi
run_stage caller-relocations.log "${cross}readelf" -Wr "$caller.o"
grep -Eq "R_RISCV_CALL(_PLT)?[[:space:]].*$callee_symbol" caller-relocations.log
if grep -q 'R_RISCV_RELAX' caller-relocations.log; then
    printf 'Unexpected relaxation relocation in caller object\n' >&2
    exit 1
fi

if [ "$mode" != assembly ]; then
    require_rv64_execution_tools
    start_source=rv64-scalar-call-start.s
    set --
    if [ "$family" = stack ]; then
        set -- --defsym RV64_STACK_ARGUMENT_CASE=1
    elif [ "$family" = vararg ]; then
        set -- --defsym RV64_STACK_ARGUMENT_CASE=1 --defsym RV64_VARIADIC_CASE=1
    elif [ "$family" = pair ]; then
        start_source=rv64-lp64-aggregate-start.s
    elif [ "$family" = hidden ]; then
        start_source=rv64-lp64-aggregate-start.s
        set -- --defsym RV64_HIDDEN_RESULT=1
    elif [ "$family" = return-pair ]; then
        start_source=rv64-lp64-aggregate-start.s
        set -- --defsym RV64_REGISTER_RESULT=1
    fi
    cp "$test_root/$start_source" scalar-call-start.s
    run_stage assemble-start.log "${cross}as" -march=rv64im -mabi=lp64 -mno-relax \
        "$@" -o scalar-call-start.o scalar-call-start.s
    run_stage link.log "${cross}ld" -m elf64lriscv --no-relax -static -e _start \
        --wrap="$callee_symbol" -o scalar-call.elf scalar-call-start.o "$caller.o" "$callee.o"
    run_rv64_executable scalar-call.elf
    # GCC can tail-call a callee whose returned value is forwarded unchanged.
    grep -Eq "[[:space:]](jalr|jr)[[:space:]].*<__wrap_$callee_symbol>" disassembly.log
    grep -Eq "[[:space:]]j[[:space:]].*<$callee_symbol>" disassembly.log
fi
printf 'PASS %s\n' "$case_name"

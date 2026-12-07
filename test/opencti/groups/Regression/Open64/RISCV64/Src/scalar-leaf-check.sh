#!/bin/sh
# Compile a mapped leaf, optionally execute it and test ELF ABI admission.
set -eu
export LC_ALL=C

case_name=${1##*/}
read -r mode fixture vector < "$1"
case "$mode:$fixture:$vector" in
    assembly::|qemu::|reject-abi::) stem=leaf ;;
    assembly:add64:|qemu:add64:carry|qemu:add64:wraparound) stem=add64 ;;
    assembly:u32-to-u64:|qemu:u32-to-u64:|\
    assembly:signed-branch:|qemu:signed-branch:|assembly:unsigned-branch:|qemu:unsigned-branch:)
        stem=$fixture ;;
    assembly:counted-loop:|qemu:counted-loop:|assembly:mul64:|qemu:mul64:|\
    assembly:div64:|qemu:div64:|assembly:udiv64:|qemu:udiv64:|\
    assembly:rem64:|qemu:rem64:|assembly:urem64:|qemu:urem64:)
        stem=$fixture ;;
    *) printf 'Unrecognized leaf case configuration: %s\n' "$case_name" >&2; exit 1 ;;
esac
source="rv64-$stem.c"
opcode=
case "$stem" in
    mul64) opcode=mul; whirl_opcode=U8MPY; operator='*'; arithmetic=1 ;;
    div64) opcode=div; whirl_opcode=I8DIV; operator='/'; arithmetic=2 ;;
    udiv64) opcode=divu; whirl_opcode=U8DIV; operator='/'; arithmetic=3 ;;
    rem64) opcode=rem; whirl_opcode=I8REM; operator='%'; arithmetic=4 ;;
    urem64) opcode=remu; whirl_opcode=U8REM; operator='%'; arithmetic=5 ;;
esac
. ./rv64-harness.sh
require_rv64_compiler

mkdir "${case_name%.case}.leaf"
cd "${case_name%.case}.leaf"
cp "../$source" "$source"
set --
if [ "$stem" != leaf ]; then
    set -- "--$stem"
fi
run_stage writer.log "$bin_dir/riscv64_whirl_fixture" "$@" "$PWD/$source" "$stem.B.pending"
mv "$stem.B.pending" "$stem.B"
run_stage inspector.log "$bin_dir/ir_b2a" -st -src "$stem.B" "$stem.T"
case "$stem" in
    add64)
        grep -Fq 'return a + b; /* RV64 add64 source fixture */' "$stem.T"
        grep -Eq '^[[:space:]]+U8ADD$' "$stem.T"
        ;;
    u32-to-u64)
        grep -Fq 'return (unsigned long)a; /* RV64 widening fixture */' "$stem.T"
        grep -Eq '^[[:space:]]+U8U4LDID ' "$stem.T"
        ;;
    signed-branch|unsigned-branch)
        grep -Fq 'if (a < b)' "$stem.T"
        if [ "$stem" = signed-branch ]; then
            grep -Eq '^[[:space:]]+I4I8LT$' "$stem.T"
        else
            grep -Eq '^[[:space:]]+I4U8LT$' "$stem.T"
        fi
        ;;
    counted-loop)
        grep -Fq 'while (n != 0)' "$stem.T"
        grep -Eq '^[[:space:]]+WHILE_DO ' "$stem.T"
        ;;
    mul64|div64|udiv64|rem64|urem64)
        grep -Fq "return a $operator b;" "$stem.T"
        grep -Eq "^[[:space:]]+$whirl_opcode\$" "$stem.T"
        ;;
    leaf)
        grep -Fq 'return 42UL; /* RV64 source fixture */' "$stem.T"
        ;;
esac
LD_LIBRARY_PATH="$phase_dir${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
export LD_LIBRARY_PATH
run_stage compile.log "$driver" -O0 -S -fno-inline -x whirl "-Yb,$phase_dir" "$stem.B" -o "$stem.s"
test -s "$stem.s"
test ! -e "$stem.o"
# Compare just the named function body, with labels preserved for branch checks.
symbol=$(printf '%s' "$stem" | tr '-' '_')
[ "$stem" != leaf ] || symbol=rv64_leaf
awk -v symbol="$symbol" '
    $0 == symbol ":" { in_body = 1; next }
    index($0, ".size " symbol ",") == 1 { in_body = 0 }
    in_body { sub(/^[[:space:]]+/, ""); print }
' "$stem.s" > instructions.log
case "$stem" in
    add64) printf '%s\n' 'add a0,a0,a1' 'jalr zero,0(ra)' > instructions.expected ;;
    u32-to-u64)
        printf '%s\n' 'slli a0,a0,32' 'srli a0,a0,32' 'jalr zero,0(ra)' > instructions.expected
        ;;
    signed-branch|unsigned-branch)
        mnemonic=bge
        [ "$stem" != unsigned-branch ] || mnemonic=bgeu
        # Check the target against the actual local label, independent of its number.
        target=$(sed -n '4s/^\(\.L[[:alnum:]_]*\):$/\1/p' instructions.log)
        test -n "$target"
        printf '%s\n' "$mnemonic a0,a1,$target" 'addi a0,zero,17' 'jalr zero,0(ra)' \
            "$target:" 'addi a0,zero,29' 'jalr zero,0(ra)' > instructions.expected
        ;;
    counted-loop)
        head=$(sed -n '3s/^\(\.L[[:alnum:]_]*\):$/\1/p' instructions.log)
        exit_label=$(sed -n '7s/^\(\.L[[:alnum:]_]*\):$/\1/p' instructions.log)
        test -n "$head"
        test -n "$exit_label"
        test "$head" != "$exit_label"
        printf '%s\n' 'addi t0,zero,0' "beq a0,zero,$exit_label" "$head:" \
            'add t0,t0,a0' 'addi a0,a0,-1' "bne a0,zero,$head" "$exit_label:" \
            'addi a0,t0,0' 'jalr zero,0(ra)' > instructions.expected
        ;;
    mul64|div64|udiv64|rem64|urem64)
        printf '%s\n' "$opcode a0,a0,a1" 'jalr zero,0(ra)' > instructions.expected
        ;;
    leaf) printf '%s\n' 'addi a0,zero,42' 'jalr zero,0(ra)' > instructions.expected ;;
esac
run_stage instructions.diff diff -u instructions.expected instructions.log

if [ "$mode" = qemu ] || [ "$mode" = reject-abi ]; then
    caller="rv64-$stem-start.s"
    case "$stem" in
        signed-branch|unsigned-branch) caller=rv64-branch-start.s ;;
        mul64|div64|udiv64|rem64|urem64) caller=rv64-arithmetic-start.s ;;
    esac
    cp "../$caller" "$stem-start.s"
    set --
    case "$vector" in
        carry) set -- --defsym ADD64_A=0xffffffff --defsym ADD64_EXPECTED=0x100000000 ;;
        wraparound) set -- --defsym ADD64_A=-1 --defsym ADD64_EXPECTED=0 ;;
    esac
    if [ "$stem" = signed-branch ]; then
        set -- --defsym SIGNED_BRANCH=1
    elif [ -n "$opcode" ]; then
        set -- --defsym "CHECK_ARITHMETIC=$arithmetic"
    fi
    if [ "$stem" = add64 ]; then
        printf '%s\n' "$vector" "$@" > expected.log
    fi
    run_rv64_qemu "$stem" "$@"
fi
if [ "$mode" = reject-abi ]; then
    # Perturb only the little-endian ELF64 e_flags word at byte 48.
    mkdir wrong-abi
    cp "$stem.elf" wrong-abi/
    (
        cd wrong-abi
        printf '\004\000\000\000' | dd of="$stem.elf" bs=1 seek=48 conv=notrunc > patch.log 2>&1
        status=0
        (run_rv64_executable "$stem.elf") > rejection.log 2>&1 || status=$?
        test "$status" -eq 1
        grep -Eq 'Flags:[[:space:]]+0x4' elf.log
        grep -Fq 'RV64IM execution requires integer LP64 ELF flags' rejection.log
        test ! -e qemu-command.log
    )
fi

printf 'PASS %s\n' "$case_name"

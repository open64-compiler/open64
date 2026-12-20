#!/bin/sh
# Exercise the built driver's normal parser and phase-option forwarding.
set -eu
export LC_ALL=C

driver=${OPEN64_RV64_DRIVER:-/opt/open64-rv64/bin/opencc}
case_name=${1##*/}
IFS='|' read -r mode flags expected < "$1"
work="${case_name%.case}.driver"
mkdir "$work"
cd "$work"

# Each space-separated entry is one trusted option in the tracked case file.
set -f
set -- $flags
printf '%s\n' "$driver $*" > command.txt
status=0
if [ "$mode" = reject ]; then
    "$driver" -dumpmachine "$@" > driver.out 2> driver.err || status=$?
    if [ "$status" -ne 1 ] || ! grep -Fq -- "$expected" driver.err; then
        cat driver.out driver.err >&2
        exit 1
    fi
else
    isa=rv64im
    abi=lp64
    case "$mode" in
        accept-ima) isa=rv64ima ;;
        accept-gc) isa=rv64gc; abi=lp64d ;;
        accept-gc-lp64) isa=rv64gc ;;
        accept-gcv) isa=rv64gcv; abi=lp64d ;;
    esac
    "$driver" -dumpmachine "$@" > driver.out 2> driver.err
    grep -Fxq riscv64-unknown-linux-gnu driver.out
    test ! -s driver.err

    # The empty file is only a pathname for phase planning under -###.
    : > input.B
    "$driver" -### -O0 -S -fno-inline -x whirl "$@" input.B > phase.log 2>&1
    grep -E '"/[^"]*/riscv64-open64-linux/[^"]*/be"' phase.log > backend-command.txt
    grep -Fq -- "\"-TARG:isa=$isa:abi=$abi:processor=generic\"" backend-command.txt
    grep -Fq -- '"-fs,input.s"' backend-command.txt
    if [ -n "$expected" ]; then
        grep -Fq -- "$expected" backend-command.txt
    fi
    if [ "$mode" = accept-gcv ]; then
        : > input.c
        "$driver" -### -clang -O0 -S -fno-inline "$@" input.c > frontend-phase.log 2>&1
        grep -E '"/[^"]*/mapclang"' frontend-phase.log > frontend-command.txt
        grep -Fq -- '"-target-feature" "+v"' frontend-command.txt
    fi
    test ! -e input.s
fi
printf 'PASS %s\n' "$case_name"

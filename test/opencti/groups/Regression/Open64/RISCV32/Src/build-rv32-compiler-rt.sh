#!/bin/sh
# Build the LLVM compiler-rt word multiply builtin for the freestanding tests.
# The arguments are the compiler-rt source directory, LLVM bin directory,
# and the destination directory for libclang_rt.builtins-rv32i.a.
set -eu

if [ "$#" -ne 3 ]; then
    printf 'Usage: %s <compiler-rt-source> <llvm-bin> <output-dir>\n' "$0" >&2
    exit 2
fi
source=$1
llvm=$2
output=$3
mkdir -p "$output"
work=$(mktemp -d "$output/.rv32-compiler-rt.XXXXXXXX")
trap 'rm -f "$work/mulsi3.o" "$work/libclang_rt.builtins-rv32i.a"; rmdir "$work"' 0

"$llvm/clang" --target=riscv32-unknown-elf -march=rv32i -mabi=ilp32 -mno-relax \
    -c "$source/lib/builtins/riscv/mulsi3.S" -o "$work/mulsi3.o"
"$llvm/llvm-ar" rcsD "$work/libclang_rt.builtins-rv32i.a" "$work/mulsi3.o"
archive="$output/libclang_rt.builtins-rv32i.a"
mv "$work/libclang_rt.builtins-rv32i.a" "$archive"
printf '%s\n' "$archive"

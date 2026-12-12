#!/bin/sh
# Exercise configure and the generated make setup without building a compiler.
set -eu

export LC_ALL=C
source_root=${OPEN64_SOURCE_ROOT:-/opt/open64-src}
source_root=$(cd "$source_root" && pwd -P)
build=x86_64-unknown-linux-gnu
IFS='|' read -r host target expected directory_or_diagnostic < "$1"
case_name=${1##*/}
work="${case_name%.case}.configure"
mkdir "$work"
cd "$work"

if [ "$expected" = RISCV64 ]; then
    # Exercise default RV64 configuration without any frontend prerequisites.
    set --
else
    # Exercise only the top-level configure path in the x86 baseline.
    set -- --no-recursion --disable-jfe
    CLANG_HOME=$source_root
    export CLANG_HOME
fi
status=0
{
    printf 'configure --srcdir=%s --build=%s --host=%s --target=%s' "$source_root" "$build" "$host" "$target"
    printf ' %s' "$@"
    printf '\n'
} > command.txt
"$source_root/configure" --srcdir="$source_root" --build="$build" \
    --host="$host" --target="$target" "$@" > configure.out 2>&1 || status=$?

if [ "$expected" = reject ]; then
    if ! { [ "$status" -eq 1 ] && grep -Fq "$directory_or_diagnostic" configure.out &&
        [ ! -e osprey/Makefile.gsetup ]; }; then
        printf 'Expected configure rejection: %s (exit status 1)\n' "$directory_or_diagnostic" >&2
        cat configure.out >&2
        exit 1
    fi
    printf 'PASS %s\n' "$case_name"
    exit 0
fi
if [ "$status" -ne 0 ]; then
    cat configure.out >&2
    exit "$status"
fi

cat > target-identity.mk <<'EOF'
include osprey/Makefile.gsetup
.PHONY: target-identity
target-identity: ; @printf '%s\n' '$(BUILD_ARCH) $(BUILD_HOST) $(BUILD_ABI) $(BUILD_TARGET) $(BUILD_TARGET_DIR) $(filter -DTARG_%,$(STD_COMPILE_OPTS))'
EOF
"${MAKE:-make}" -s -f target-identity.mk BUILD_AREA="$PWD/osprey/targdir/targ_info" \
    BUILD_BASE="$source_root/osprey/common/targ_info" target-identity > make.out
grep -Fxq "X8664 X8664 I64BIT $expected $directory_or_diagnostic -DTARG_$expected" make.out

if [ "$expected" = RISCV64 ]; then
    for flag in BUILD_MULTILIB BUILD_GNU3 BUILD_FORTRAN BUILD_JFE; do
        grep -Eq "^$flag[[:space:]]*=[[:space:]]*NO$" Makefile
    done
    grep -Eq '^BUILD_SKIP_IPA[[:space:]]*=[[:space:]]*YES$' Makefile
    for legacy in binutils osprey/cygnus osprey-gcc-4.2.0 osprey/targdir_lib2 \
        osprey/targdir_lib/libopenmp osprey/targdir_lib/libmv osprey/targdir_lib/libhugetlbfs; do
        test ! -e "$legacy"
    done
fi
printf 'PASS %s\n' "$case_name"

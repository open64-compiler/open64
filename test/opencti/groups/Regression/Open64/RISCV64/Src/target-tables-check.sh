#!/bin/sh
# Build or check generated target info for the selected case.
set -eu
export LC_ALL=C

source_root=${OPEN64_SOURCE_ROOT:-/opt/open64-src}
source_root=$(cd "$source_root" && pwd -P)
case_name=${1##*/}
read -r mode < "$1"
mkdir "${case_name%.case}.tables"
cd "${case_name%.case}.tables"

# The standard acceptance route builds from source in separate directories.
# Local bring-up can supply host-built directories for the same checks.
build_tables()
{
    mkdir "$1"
    (
        cd "$1"
        "$source_root/configure" --srcdir="$source_root" \
            --build=x86_64-unknown-linux-gnu --host=x86_64-unknown-linux-gnu \
            --target=riscv64-unknown-linux-gnu > configure.out 2>&1
        "${MAKE:-make}" targ_info > make.out 2>&1 || { cat make.out >&2; exit 1; }
    )
}

first=${OPEN64_RV64_TABLES_A:-$PWD/first}
if [ -z "${OPEN64_RV64_TABLES_A:-}" ]; then
    build_tables "$first"
fi
first_tables="$first/osprey/targdir/targ_info"
test -s "$first_tables/libtarginfo.a"

case "$mode" in
    consistency)
        access="$source_root/osprey/common/targ_info/access"
        # An optional local host shim can provide CPP flags for the probe.
        ${CC:-cc} ${OPEN64_RV64_TEST_CPPFLAGS:-} -DTARG_RISCV64 \
            -I"$first_tables" -I"$first/osprey/targdir/include" -I"$access" \
            -I"$source_root/osprey/common/com" -I"$source_root/osprey/common/util" \
            ../target-tables-probe.c "$access/ti_init.c" \
            "${OPEN64_RV64_TEST_LIB:-$first_tables/libtarginfo.a}" \
            -o probe > probe-build.log 2>&1 || { cat probe-build.log >&2; exit 1; }
        for profile in rv64im rv64ima rv64gc rv64gcv; do
            ./probe "$profile" > "probe-$profile.log" 2>&1 || { cat "probe-$profile.log" >&2; exit 1; }
        done
        ./probe rv64gc lp64 > probe-rv64gc-lp64.log 2>&1 || { cat probe-rv64gc-lp64.log >&2; exit 1; }
        ;;
    reproducible)
        second=${OPEN64_RV64_TABLES_B:-$PWD/second}
        if [ -z "${OPEN64_RV64_TABLES_B:-}" ]; then
            build_tables "$second"
        fi
        second_tables="$second/osprey/targdir/targ_info"
        test "$(cd "$first" && pwd -P)" != "$(cd "$second" && pwd -P)"
        (
            cd "$first_tables"
            printf '%s\n' topcode.[ch] topcode.Exported targ_*.c targ_*.h targ_*.Exported | sort
        ) > first-files.txt
        (
            cd "$second_tables"
            printf '%s\n' topcode.[ch] topcode.Exported targ_*.c targ_*.h targ_*.Exported | sort
        ) > second-files.txt
        diff -u first-files.txt second-files.txt
        while read -r file; do
            cmp "$first_tables/$file" "$second_tables/$file"
        done < first-files.txt
        ;;
    *) exit 1 ;;
esac
printf 'PASS %s\n' "$case_name"

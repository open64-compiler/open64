#!/bin/sh
# Dispatch RV64 binary16 checks and verify the frontend visitor on a C++ template.
set -eu
export LC_ALL=C
ulimit -c 0

case_name=${1##*/}
case "$case_name" in
    qemu-variadic-*.case|qemu-kr-*.case|gcc-float16-basic-*.case|qemu-half-branch-*.case)
        exec sh ./variadic-check.sh "$case_name" ;;
    asm-globals.case|qemu-globals.case|asm-globals-lp64.case|qemu-globals-lp64.case|qemu-complex-globals*.case|qemu-array-globals*.case)
        exec ./globals-check.sh "$case_name" ;;
    asm-abi.case|asm-abi-cxx.case|qemu-abi.case|asm-abi-lp64.case|asm-abi-cxx-lp64.case|qemu-abi-lp64.case)
        exec ./abi-check.sh "$case_name" ;;
esac
stem=${case_name%.case}
frontend=${OPEN64_RV64_CLANG_FRONTEND:-mapclang}
inspector=${OPEN64_RV64_IR_TOOLS:-/opt/open64-rv64/bin}/ir_b2a
language=c
abi=lp64d
source=storage.c
set --
case "$stem" in
    storage-c) ;;
    align-lp64|align-lp64d) abi=${stem#align-}; source=alignment.c ;;
    indexed-storage|qemu-indexed-storage) source=indexed-storage.c ;;
    qemu-indexed-storage-lp64) abi=lp64; source=indexed-storage.c ;;
    qemu-scalar-operations-*) abi=${stem##*-}; source=scalar-operations.c ;;
    qemu-half-records-*) abi=${stem##*-}; source=half-records.c ;;
    qemu-volatile-global-*) abi=${stem##*-}; source=volatile-global.c ;;
    storage-cxx) language=c++ ;;
    dependent-initializer) source=dependent-initializer.C; language=c++ ;;
    reject-abi) source=rejected.c; set -- -DTEST_ABI ;;
    reject-abi-pressure) source=rejected.c; set -- -DTEST_ABI_PRESSURE ;;
    reject-expression) source=rejected.c; set -- -DTEST_EXPRESSION ;;
    reject-aggregate) source=rejected.c; set -- -DTEST_AGGREGATE ;;
    reject-dynamic) source=rejected.c; language=c++; set -- -DTEST_DYNAMIC ;;
    *) exit 1 ;;
esac
source=$(readlink -f "$source")
mkdir "$stem.artifacts"
cd "$stem.artifacts"
set -- "$frontend" -cc1 -emit-llvm -O0 -triple riscv64-unknown-linux-gnu -target-abi "$abi" \
    -target-feature +m -target-feature +a -target-feature +f -target-feature +d \
    -target-feature +c -x "$language" "$@" "$source" -o "$stem.B"

case "$stem" in
    align-*)
        "$@" > frontend.log 2>&1 || { cat frontend.log >&2; exit 1; }
        "$inspector" -st -src "$stem.B" "$stem.T" > inspect.log 2>&1 ||
            { cat inspect.log >&2; exit 1; }
        awk '
            /FUNC_ENTRY.*natural_half_alignment/ { expected = 2 }
            /FUNC_ENTRY.*required_half_alignment/ { expected = 8 }
            /FUNC_ENTRY.*half_size/ { expected = 2 }
            expected && $1 == "I4INTCONST" && $2 == expected { matched++; expected = 0 }
            END { exit matched != 3 }
        ' "$stem.T"
        ;;
    dependent-initializer)
        "$@" > frontend.log 2>&1 || { cat frontend.log >&2; exit 1; }
        "$inspector" -st -src "$stem.B" "$stem.T" > inspect.log 2>&1 ||
            { cat inspect.log >&2; exit 1; }
        grep -Fq 'return 42;' "$stem.T"
        grep -Fq 'I4INTCONST 42' "$stem.T"
        ;;
    qemu-volatile-global-*)
        "$@" > frontend.log 2>&1 || { cat frontend.log >&2; exit 1; }
        "$inspector" -st -src "$stem.B" "$stem.T" > inspect.log 2>&1 ||
            { cat inspect.log >&2; exit 1; }
        grep -Eq 'U2STID.*observed_half.*,[Vv]>' "$stem.T"
        grep -Eq 'U(4|8)U2LDID.*observed_half.*,[Vv]>' "$stem.T"
        sh ../expression-run.sh "$stem" "$abi"
        ;;
    qemu-half-records-*)
        "$@" > frontend.log 2>&1 || { cat frontend.log >&2; exit 1; }
        "$inspector" -st -src "$stem.B" "$stem.T" > inspect.log 2>&1 ||
            { cat inspect.log >&2; exit 1; }
        grep -Fq 'return input->half;' "$stem.T"
        grep -Eq 'U(4|8)U2ILOAD.*<field_id:' "$stem.T"
        grep -Eq 'U(4|8)U2LDID.*value.*<field_id:' "$stem.T"
        sh ../expression-run.sh "$stem" "$abi"
        ;;
    qemu-scalar-operations-*)
        "$@" > frontend.log 2>&1 || { cat frontend.log >&2; exit 1; }
        "$inspector" -st -src "$stem.B" "$stem.T" > inspect.log 2>&1 ||
            { cat inspect.log >&2; exit 1; }
        for op in F4ADD F4SUB F4MPY F4DIV I4F4LT; do
            grep -Eq "^[[:space:]]+$op" "$stem.T"
        done
        sh ../expression-run.sh "$stem" "$abi"
        ;;
    indexed-storage|qemu-indexed-storage|qemu-indexed-storage-lp64)
        "$@" > frontend.log 2>&1 || { cat frontend.log >&2; exit 1; }
        "$inspector" -st -src "$stem.B" "$stem.T" > inspect.log 2>&1 ||
            { cat inspect.log >&2; exit 1; }
        grep -Fq 'out[i] = left[i] + right[i];' "$stem.T"
        grep -Fq 'out[i] = in[i];' "$stem.T"
        test "$(grep -Ec 'U(4|8)U2ILOAD' "$stem.T")" -eq 4
        test "$(grep -c 'U2ISTORE' "$stem.T")" -eq 3
        for local in initialized temporary; do
            grep -Eq "U2STID.*$local.*,[Vv]>" "$stem.T"
            grep -Eq "U(4|8)U2LDID.*$local.*,[Vv]>" "$stem.T"
        done
        widen_carrier=F4
        narrow_carrier=F8
        if [ "$abi" = lp64 ]; then widen_carrier=U4; narrow_carrier=U4; fi
        test "$(grep -c "${widen_carrier}CALL.*__extendhfsf2" "$stem.T")" -eq 2
        test "$(grep -c "${narrow_carrier}CALL.*__truncsfhf2" "$stem.T")" -eq 1
        grep -Fq 'F4ADD' "$stem.T"
        if grep -q 'F8F8ILOAD' "$stem.T"; then exit 1; fi
        case "$stem" in
            qemu-*) sh ../expression-run.sh "$stem" "$abi" ;;
        esac
        ;;
    storage-*)
        "$@" > frontend.log 2>&1 || { cat frontend.log >&2; exit 1; }
        "$inspector" -st -src "$stem.B" "$stem.T" > inspect.log 2>&1 ||
            { cat inspect.log >&2; exit 1; }
        grep -Eq 'predef_U2.*size 2 U2: SCALAR' "$stem.T"
        grep -Fq 'return 23;' "$stem.T"
        awk '
            BEGIN {
                expected["half_one_and_half"] = 15872
                expected["half_minus_zero"] = 32768
                expected["half_min_subnormal"] = 1
                expected["half_round_even"] = 15360
            }
            /^Types:/ { symbols_done = 1 }
            !symbols_done && ($2 in expected || $2 == "half_zero_initialized") { symbol = $2 }
            !symbols_done && /Variable of type .predef_U2/ { if (symbol) storage[symbol] = 1 }
            !symbols_done && /Alignment: 2 bytes/ && (symbol in storage) {
                aligned[symbol] = 1
                symbol = ""
            }
            /^INITOs:/ { initializers = 1 }
            initializers && ($2 in expected) { init = $2 }
            initializers && / VAL:/ && init {
                if ($2 == expected[init]) verified[init] = 1
                init = ""
            }
            END {
                for (name in expected)
                    if (!(name in verified) || !(name in aligned)) exit 1
                if (!("half_zero_initialized" in aligned)) exit 1
            }
        ' "$stem.T"
        ;;
    reject-*)
        status=0
        "$@" > frontend.log 2>&1 || status=$?
        printf 'Exit status: %s\n' "$status" >> frontend.log
        if [ "$status" -ne 1 ] || [ -e "$stem.B" ] ||
            ! grep -Fq -- '-O0 LP64 or LP64D register arguments and returns in scalar leaf or forwarding functions' frontend.log; then
            cat frontend.log >&2
            exit 1
        fi
        # Seed the requested destination to verify atomic failure handling.
        printf '%s\n' 'existing output' > expected
        cp expected "$stem.B"
        status=0
        "$@" > existing-output.log 2>&1 || status=$?
        cmp expected "$stem.B"
        mv "$stem.B" preserved-output.txt
        test "$status" -eq 1
        test -z "$(find . -name "$stem.B.*" -print)"
        ;;
esac

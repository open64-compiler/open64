#!/bin/sh
# Check binary16 array WHIRL and run scalar expression binaries from both compilers.
set -eu
stem=${1%.case}
abi=${stem##*-}
gcc=${OPEN64_RV64_GCC_ORACLE:?set the GCC reference compiler}
frontend=$OPEN64_RV64_CLANG_FRONTEND
case "$stem" in
    kr-unresolved-lp64d)
        src=$(readlink -f half-kr.c)
        mkdir "$stem.artifacts"
        cd "$stem.artifacts"
        status=0
        "$frontend" -cc1 -emit-llvm -O0 -std=gnu89 -triple riscv64-unknown-linux-gnu \
            -target-abi "$abi" -target-feature +m -target-feature +a -target-feature +f \
            -target-feature +d -target-feature +c -DTEST_UNRESOLVED -x c "$src" \
            -o half-kr.B > frontend.log 2>&1 || status=$?
        printf '%s\n' "$status" > frontend.exit
        test "$status" -eq 1
        test ! -e half-kr.B
        grep -Fq 'error: RISC-V clang2whirl does not support this _Float16 use' frontend.log
        grep -Fq 'return callee(value);' frontend.log
        exit
        ;;
    array-lp64|array-lp64d)
        src=$(readlink -f half-arrays.c)
        mkdir "$stem.artifacts"
        cd "$stem.artifacts"
        "$frontend" -cc1 -emit-llvm -O0 -triple riscv64-unknown-linux-gnu -target-abi "$abi" \
            -target-feature +m -target-feature +a -target-feature +f -target-feature +d \
            -target-feature +c -x c "$src" -o half-arrays.B > frontend.log 2>&1
        "$OPEN64_RV64_IR_TOOLS/ir_b2a" -st -src half-arrays.B half-arrays.T > inspect.log 2>&1
        "$gcc" -O0 -march=rv64gc -mabi="$abi" -S "$src" -o gcc-reference.s > gcc.log 2>&1
        grep -Fq 'return half_initialized[row][column];' half-arrays.T
        grep -Eq 'predef_U2.*size 2 U2: SCALAR' half-arrays.T
        grep -Eq 'size 8 M: ARRAY .* align 2 ' half-arrays.T
        grep -Eq 'size 6 M: ARRAY .* align 2 ' half-arrays.T
        grep -Eq 'U[48]U2ILOAD' half-arrays.T
        awk '
            /^\[[0-9]+\]: half_initialized \[/ { array = 1 }
            array && / VAL:/ { values[++count] = $2 }
            array && /FINITOs/ { array = 0 }
            END {
                exit !(count == 4 && values[1] == 15360 && values[2] == 32768 &&
                       values[3] == 1 && values[4] == 0)
            }
        ' half-arrays.T
        grep -Eq '^[[:space:]]*\.size[[:space:]]+half_initialized,[[:space:]]*8' gcc-reference.s
        grep -Eq '^[[:space:]]*\.size[[:space:]]+half_tentative,[[:space:]]*6' gcc-reference.s
        grep -Eq '^[[:space:]]*\.half[[:space:]]+-32768' gcc-reference.s
        exit
        ;;
esac
case "$abi" in
    lp64) runtime=${OPEN64_RV64_LP64_COMPILER_RT:?set the LLVM LP64 runtime objects} ;;
    lp64d) runtime=${OPEN64_RV64_COMPILER_RT:?set the LLVM LP64D runtime objects} ;;
    *) exit 2 ;;
esac
object=half-expressions
oracle=oracle.c
start=start.s
resource=
llvm=$OPEN64_RV64_LLVM_BIN
trace=-Wb,-tt14:1
set --
case "$stem" in
    basic-*)
        object=float16-basic
        oracle=
        start=basic-start.s
        resource=$("$llvm/clang" --print-resource-dir)/include
        suite=${OPEN64_GCC_RISCV_TESTSUITE:?set the GCC 14.3.0 testsuite path}
        torture=$(readlink -f "$suite/gcc.dg/torture")
        trace=$trace,-tt54:3
        ;;
    kr-*)
        object=half-kr
        oracle=half-kr-oracle.c
        set -- -std=gnu89
        ;;
    global-*)
        object=half-volatile-global
        oracle=half-volatile-global-oracle.c
        trace=$trace,-tt54:3
        ;;
esac
if [ -n "$oracle" ]; then
    src=$(readlink -f "$object.c")
    oracle=$(readlink -f "$oracle")
fi
start=$(readlink -f "$start")
phase=$OPEN64_RV64_PHASE_DIR
qemu=${OPEN64_QEMU_RISCV64:-qemu-riscv64}
mkdir "$stem.artifacts"
cd "$stem.artifacts"
if [ "$object" = float16-basic ]; then
    # Keep the pinned source available at the path recorded in mapped WHIRL.
    cp "$torture/float16-basic.c" "$torture/floatn-basic.h" .
    sha256sum float16-basic.c floatn-basic.h > sources.sha256
    src=$PWD/float16-basic.c
fi

"$OPEN64_RV64_DRIVER" -clang -S -keep -O0 -fno-inline -march=rv64gc -mabi="$abi" \
    "-Yf,$(dirname "$frontend")" "-Yb,$phase" "$trace" \
    ${resource:+-isystem} ${resource:+"$resource"} "$@" "$src" \
    -o "$object.s" > compile.log 2>&1
mv "$object.t" "$object.cg.t"
"$OPEN64_RV64_IR_TOOLS/ir_b2a" -st -src "$object.B" "$object.T" > inspect.log 2>&1
case "$stem" in
    basic-*)
        grep -Fq 'volatile int i = r;' "$object.T"
        grep -Fq 'I4F4TRUNC' "$object.T"
        test "$(grep -Ec 'I4STID.*,i>.*[, ]V>' "$object.T")" -eq 3
        test "$(grep -Ec 'I4I4LDID.*,i>.*[, ]V>' "$object.T")" -eq 3
        test "$(grep -Ec '^OP: [[:digit:]]+> .*:- sw .*; volatile' "$object.cg.t")" -eq 3
        test "$(grep -Ec '^OP: [[:digit:]]+> .*:- lw .*; volatile' "$object.cg.t")" -eq 3
        ;;
    kr-*)
        grep -Fq '_Float16 result = half_kr_add(half_kr_input);' "$object.T"
        grep -Fq 'return half_kr_multiply(result);' "$object.T"
        grep -Eq 'F8CALL.*[,<]half_kr_add>' "$object.T"
        grep -Eq 'F8CALL.*[,<]half_kr_multiply>' "$object.T"
        test "$(grep -Ec 'F8PARM.*rv64\.binary16_value' "$object.T")" -eq 2
        ;;
    global-*)
        grep -Fq '(void)half_global;' "$object.T"
        test "$(grep -Ec 'U[48]U2ILOAD.*[, ]V>' "$object.T")" -eq 5
        test "$(grep -Ec '^OP: [[:digit:]]+> .*:- lhu .*; volatile' "$object.cg.t")" -eq 5
        ;;
    *)
        grep -Fq '__truncdfhf2' "$object.T"
        grep -Fq 'F4U4CVT' "$object.T"
        grep -Eq '^[[:space:]]*fcvt\.w\.s[[:space:]]+.*rtz' "$object.s"
        grep -Eq '^[[:space:]]*fsgnjn\.s[[:space:]]' "$object.s"
        grep -Eq '^[[:space:]]*fsgnjn\.d[[:space:]]' "$object.s"
        ;;
esac

"$gcc" -O0 -march=rv64gc -mabi="$abi" -ffreestanding -fno-stack-protector \
    -fexcess-precision=standard "$@" -S "$src" -o gcc-reference.s > gcc.log 2>&1
case "$stem" in
    basic-*)
        for assembly in "$object.s" gcc-reference.s; do
            # Compare the access sequence on one word slot in main.
            awk '
                /^main:/ { in_main = 1 }
                /^[[:space:]]*\.cfi_endproc/ { in_main = 0 }
                in_main && ($1 == "sw" || $1 == "lw") {
                    address = $0
                    sub(/^.*,/, "", address)
                    gsub(/[[:space:]]/, "", address)
                    if (address ~ /^-?[0-9]+\((sp|s0)\)$/)
                        access[address] = access[address] " " $1
                }
                END {
                    for (address in access)
                        if (access[address] == " sw lw sw lw sw lw")
                            exit 0
                    exit 1
                }' "$assembly"
        done
        ;;
    kr-*)
        for assembly in "$object.s" gcc-reference.s; do
            grep -Eq '^[[:space:]]*call[[:space:]]+half_kr_add' "$assembly"
            grep -Eq '^[[:space:]]*call[[:space:]]+half_kr_multiply' "$assembly"
        done
        ;;
    global-*)
        for assembly in "$object.s" gcc-reference.s; do
            awk '
                /^half_read_global:/ { function_name = "read" }
                /^half_add_global:/ { function_name = "add" }
                /^[[:space:]]*\.cfi_endproc/ { function_name = "" }
                function_name && ($1 == "lhu" || $1 == "lh") && $0 !~ /\((sp|s0)\)/ {
                    loads[function_name]++
                }
                END { exit !(loads["read"] == 3 && loads["add"] == 2) }
            ' "$assembly"
        done
        ;;
esac
set --
if [ -n "$oracle" ]; then
    # The freestanding oracle uses LLVM's builtin headers under both ABIs.
    "$llvm/clang" --target=riscv64-linux-gnu -march=rv64gc -mabi="$abi" \
        -ffreestanding -fno-stack-protector -O0 -c "$oracle" -o oracle.o > oracle.log 2>&1
    set -- oracle.o
fi
"$llvm/clang" --target=riscv64-linux-gnu -march=rv64gc -mabi="$abi" \
    -fintegrated-as -c "$start" -o start.o > start.log 2>&1
for variant in gcc-reference "$object"; do
    "$llvm/clang" --target=riscv64-linux-gnu -march=rv64gc -mabi="$abi" \
        -fintegrated-as -c "$variant.s" -o "$variant.o" > "$variant.assemble.log" 2>&1
    "$llvm/llvm-readelf" -h "$variant.o" > "$variant.elf.txt"
    "$llvm/ld.lld" -m elf64lriscv -static --no-relax -e _start \
        start.o "$@" "$variant.o" "$runtime/extendhfsf2.o" \
        "$runtime/truncsfhf2.o" "$runtime/truncdfhf2.o" -o "$variant.elf" > "$variant.link.log" 2>&1
    status=0
    timeout 10s "$qemu" "$variant.elf" > "$variant.qemu.log" 2>&1 || status=$?
    printf '%s\n' "$status" > "$variant.qemu.exit"
    test "$status" -eq 0
done

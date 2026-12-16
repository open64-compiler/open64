#!/bin/sh
# Compare GCC and Open64 and retain the mapped WHIRL and emitted assembly.
set -eu
stem=${1%.case}
abi=${stem##*-}
frontend=${OPEN64_RV64_CLANG_FRONTEND:?set the Clang-based Open64 frontend}
driver=${OPEN64_RV64_DRIVER:?set the Open64 driver}
phase=${OPEN64_RV64_PHASE_DIR:?set the Open64 backend directory}
inspector=${OPEN64_RV64_IR_TOOLS:?set the Open64 IR tools directory}/ir_b2a
gcc=${OPEN64_RV64_GCC14:?set the GCC 14.3 cross compiler}
cross=${OPEN64_RV64_CROSS_PREFIX:-riscv64-linux-gnu-}
qemu=${OPEN64_QEMU_RISCV64:-qemu-riscv64}
case "$abi" in
    lp64) integer_abi=1; runtime=${OPEN64_RV64_LP64_COMPILER_RT:?set LP64 compiler-rt} ;;
    lp64d) integer_abi=0; runtime=${OPEN64_RV64_COMPILER_RT:?set LP64D compiler-rt} ;;
    *) exit 2 ;;
esac
export LD_LIBRARY_PATH="$phase${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}" LD_BIND_NOW=1

# Record each command and propagate its exit status to the OpenCTI case.
run_stage()
{
    log=$1
    shift
    printf '%s\n' "$*" > "$log"
    if ! "$@" >> "$log" 2>&1; then
        cat "$log" >&2
        return 1
    fi
}

# Keep the GCC reference separate from the Open64 object under test.
compile_gcc()
{
    name=$1
    source=$2
    run_stage "$name.gcc.log" "$gcc" -O0 -ffreestanding -fno-stack-protector \
        -march=rv64gc -mabi="$abi" -S "$source" -o "$name.gcc.s"
    run_stage "$name.gcc-as.log" "${cross}as" -march=rv64gc -mabi="$abi" -mno-relax \
        -o "$name.gcc.o" "$name.gcc.s"
}

# Use the same target options for successful and rejected frontend inputs.
emit_whirl()
{
    "$frontend" -cc1 -emit-llvm -O0 \
        -triple riscv64-unknown-linux-gnu -target-abi "$abi" -target-feature +m \
        -target-feature +a -target-feature +f -target-feature +d -target-feature +c "$@"
}

# Materialize the frontend boundary before invoking the shared backend.
compile_open64()
{
    name=$1
    source=$2
    shift 2
    run_stage "$name.frontend.log" emit_whirl "$@" "$source" -o "$name.B"
    run_stage "$name.inspect.log" "$inspector" -st -src "$name.B" "$name.T"
    mv "$name.T" "$name.before-cg.T"
    status=0
    run_stage "$name.compile.log" "$driver" -show -S -O0 -fno-inline -x whirl \
        "-Yb,$phase" -march=rv64gc -mabi="$abi" -Wb,-tt14:0xffffffff,-tt54:3 \
        "$name.B" -o "$name.s.pending" || status=$?
    if [ -f "$name.t" ]; then
        mv "$name.t" "$name.cg.t"
    fi
    run_stage "$name.inspect-after.log" "$inspector" -st -src "$name.B" "$name.T"
    test "$status" -eq 0
    mv "$name.s.pending" "$name.s"
    run_stage "$name.as.log" "${cross}as" -march=rv64gc -mabi="$abi" -mno-relax \
        -o "$name.o" "$name.s"
}

# Link freestanding objects with LLVM compiler-rt, then run the value checks.
link_and_run()
{
    name=$1
    shift
    run_stage "$name.link.log" "${cross}ld" -m elf64lriscv --no-relax -static \
        -e _start -o "$name.elf" start.o "$@" "$runtime/extendhfsf2.o" \
        "$runtime/truncsfhf2.o" "$runtime/truncdfhf2.o"
    run_stage "$name.qemu.log" timeout -k 2s 10s "$qemu" "./$name.elf"
    printf '%s\n' 'QEMU exit status: 0' >> "$name.qemu.log"
}

mkdir "$stem.artifacts"
cd "$stem.artifacts"
case "$stem" in
    gcc-float16-basic-*)
        torture=${OPEN64_GCC_RISCV_TESTSUITE:?set the GCC 14.3 testsuite path}/gcc.dg/torture
        headers=${OPEN64_RV64_CLANG_RESOURCE_INCLUDE:?set the Clang builtin include directory}
        cp -p "$torture/float16-basic.c" "$torture/floatn-basic.h" .
        sha256sum float16-basic.c floatn-basic.h > sources.sha256
        run_stage start.log "${cross}as" -march=rv64gc -mabi="$abi" -mno-relax \
            -o start.o ../float16-basic-start.s
        compile_gcc float16-basic "$PWD/float16-basic.c"
        link_and_run gcc-reference float16-basic.gcc.o
        compile_open64 float16-basic "$PWD/float16-basic.c" -std=gnu17 -internal-isystem "$headers"
        link_and_run open64 float16-basic.o
        ;;
    qemu-half-branch-*)
        source=$(readlink -f ../half-branch.c)
        compile_gcc half-branch "$source"
        run_stage start.log "${cross}as" -march=rv64gc -mabi="$abi" -mno-relax \
            -o start.o ../half-branch-start.s
        link_and_run gcc-reference half-branch.gcc.o
        compile_open64 half-branch "$source"
        for relation in EQ NE LT LE GT GE; do
            grep -Eq "(I4|B)F4$relation" half-branch.T
        done
        grep -Eq 'U4U2LDID.*half_branch_rhs.*,[Vv]>' half-branch.T
        for listing in half-branch.s half-branch.gcc.s; do
            for instruction in 'feq.s' 'flt.s' 'fle.s' lhu sh; do
                grep -Fwq "$instruction" "$listing"
            done
            # One halfword read per volatile operand, plus local initialization.
            awk '
                /^half_ne:/ { in_ne = 1 }
                /^half_eq:/ { in_ne = 0 }
                in_ne && $1 == "lhu" { loads++ }
                in_ne && $1 == "sh" { stores++ }
                END { exit !(loads == 3 && stores == 1) }
            ' "$listing"
        done
        link_and_run open64 half-branch.o
        ;;
    qemu-kr-*)
        invalid=$(readlink -f ../kr-invalid-call.c)
        for form in mismatched unknown; do
            set --
            if [ "$form" = unknown ]; then set -- -DUNKNOWN_KR_CALLEE; fi
            status=0
            emit_whirl -std=gnu17 "$@" "$invalid" -o "$form.B" > "$form.log" 2>&1 || status=$?
            test "$status" -eq 1
            test ! -e "$form.B"
            grep -Fq 'error: RISC-V clang2whirl supports _Float16' "$form.log"
        done
        for name in kr-arithmetic kr-caller; do
            source=$(readlink -f "../$name.c")
            compile_gcc "$name" "$source"
            compile_open64 "$name" "$source" -std=gnu17
        done
        for op in F4ADD F4MPY F4DIV; do
            grep -Fq "$op" kr-arithmetic.T
        done
        for op in fadd.s fmul.s fdiv.s; do
            grep -Fq "$op" kr-arithmetic.s
            grep -Fq "$op" kr-arithmetic.gcc.s
        done
        grep -Fq 'return kr_half_add(kr_half_input);' kr-arithmetic.T
        grep -Eq 'U2STID.*kr_half_result.*,[Vv]>' kr-arithmetic.T
        run_stage start.log "${cross}as" -march=rv64gc -mabi="$abi" -mno-relax \
            --defsym HALF_LP64="$integer_abi" -o start.o ../kr-start.s
        link_and_run gcc-reference kr-caller.gcc.o kr-arithmetic.gcc.o
        link_and_run gcc-to-open64 kr-caller.gcc.o kr-arithmetic.o
        link_and_run open64-to-gcc kr-caller.o kr-arithmetic.gcc.o
        link_and_run open64 kr-caller.o kr-arithmetic.o
        ;;
    qemu-variadic-*)
        for name in variadic-callee variadic-caller; do
            source=$(readlink -f "../$name.c")
            compile_gcc "$name" "$source"
            compile_open64 "$name" "$source"
        done
        grep -Fq 'INTRINSIC_CALL' variadic-callee.T
        grep -Fq 'VA_START' variadic-callee.T
        grep -Eq 'U(4|8)U2ILOAD' variadic-callee.T
        grep -Eq '^[[:space:]]+lhu[[:space:]]' variadic-callee.s
        grep -Eq '^[[:space:]]+lhu[[:space:]]' variadic-callee.gcc.s
        run_stage start.log "${cross}as" -march=rv64gc -mabi="$abi" -mno-relax \
            --defsym HALF_LP64="$integer_abi" -o start.o ../variadic-start.s
        link_and_run gcc-reference variadic-caller.gcc.o variadic-callee.gcc.o
        link_and_run gcc-to-open64 variadic-caller.gcc.o variadic-callee.o
        link_and_run open64-to-gcc variadic-caller.o variadic-callee.gcc.o
        link_and_run open64 variadic-caller.o variadic-callee.o
        ;;
esac

#!/bin/sh
# Verify RV64 floating values, comparisons, ABI and exact object storage.
set -eu
export LC_ALL=C
ulimit -c 0

frontend=${OPEN64_RV64_CLANG_FRONTEND:?set the mapclang path}
tools=${OPEN64_RV64_IR_TOOLS:?set the WHIRL tools directory}
stem=${1%.case}
start=$(readlink -f start.s)
oracle=$(readlink -f oracle.c)
fixture_dir=$(pwd -P)
abi=lp64d
isa=rv64gc
opt=-O0
set --
case "$stem" in
    complex-constructor) source=$(readlink -f construct.c) ;;
    complex-header) source=$(readlink -f complex-header.c); set -- -internal-isystem "$fixture_dir" ;;
    reject-complex-header-use)
        source=$(readlink -f complex-header.c)
        set -- -internal-isystem "$fixture_dir" -DTEST_USE_WIDE
        ;;
    reject-complex-half) source=$(readlink -f rejected.c); opt=-O1 ;;
    reject-complex-long-double) source=$(readlink -f rejected.c); set -- -DTEST_LONG_DOUBLE ;;
    complex-components) source=$(readlink -f complex-components.c) ;;
    complex-control-flow)
        source=$(readlink -f complex-control-flow.c); oracle=$(readlink -f complex-control-oracle.c)
        ;;
    complex-arithmetic) source=$(readlink -f complex-arithmetic.c) ;;
    complex-globals) source=$(readlink -f complex-globals.c) ;;
    complex-half-globals) source=$(readlink -f complex-half-globals.c) ;;
    complex-half-values) source=$(readlink -f complex-half-values.c); set -- -DTEST_PRESSURE ;;
    complex-half-int) source=$(readlink -f complex-half-values.c); abi=lp64 ;;
    complex-memory) source=$(readlink -f complex-memory.c) ;;
    complex-registers) source=$(readlink -f complex-registers.c) ;;
    complex-int-abi) source=$(readlink -f complex-fallback.c); abi=lp64 ;;
    complex-pressure-abi) source=$(readlink -f complex-fallback.c); set -- -DTEST_PRESSURE ;;
    reject-complex-multiply) source=$(readlink -f complex-memory.c); opt=-O1; set -- -DTEST_MULTIPLY ;;
    reject-complex-by-value) source=$(readlink -f complex-memory.c); opt=-O1; set -- -DTEST_BY_VALUE ;;
    complex-mixed)
        source=$(readlink -f complex-mixed.c); oracle=$(readlink -f complex-mixed-oracle.c)
        ;;
    reject-complex-volatile) source=$(readlink -f complex-memory.c); set -- -DTEST_VOLATILE ;;
    half-copy) source=$(readlink -f copy-half.c) ;;
    half-arithmetic) source=$(readlink -f half-arithmetic.c) ;;
    half-record-pointer|half-record-pic)
        source=$(readlink -f half-record-pointer.c); oracle=$(readlink -f half-record-oracle.c)
        if [ "$stem" = half-record-pic ]; then
            set -- -fPIC
        fi
        ;;
    half-storage-calls|half-storage-lp64)
        source=$(readlink -f half-storage-calls.c); oracle=$(readlink -f half-storage-oracle.c)
        if [ "$stem" = half-storage-lp64 ]; then
            abi=lp64
            set -- -DTEST_HALF_LP64
        fi
        ;;
    half-volatile-*)
        source=$(readlink -f half-volatile.c); oracle=$(readlink -f half-volatile-oracle.c)
        abi=${stem#half-volatile-}
        ;;
    half-va-arithmetic-*)
        source=$(readlink -f half-va-arithmetic.c); oracle=$(readlink -f half-va-arithmetic-oracle.c)
        abi=${stem#half-va-arithmetic-}
        standalone=${OPEN64_RV64_LLVM_BIN:?set the standalone LLVM tools directory}
        set -- -isystem "$("$standalone/clang" --print-resource-dir)/include"
        ;;
    half-variadic-*)
        source=$(readlink -f half-variadic.c); oracle=$(readlink -f half-variadic-oracle.c)
        case "$stem" in half-variadic-lp64-*) abi=lp64 ;; esac
        standalone=${OPEN64_RV64_LLVM_BIN:?set the standalone LLVM tools directory}
        set -- -isystem "$("$standalone/clang" --print-resource-dir)/include"
        ;;
    half-compare)
        source=$(readlink -f half-compare.c); oracle=$(readlink -f half-compare-oracle.c)
        ;;
    half-compare-original)
        suite=${OPEN64_GCC_RISCV_TESTSUITE:?set the GCC testsuite path}
        source=$(readlink -f "$suite/g++.target/riscv/_Float16.C")
        oracle=$(readlink -f half-compare-oracle.c)
        set -- -fno-exceptions
        ;;
    *) exit 2 ;;
esac

mkdir "$stem.artifacts"
cd "$stem.artifacts"

case "$stem" in
    complex-constructor|complex-header|reject-complex-half|reject-complex-long-double|reject-complex-header-use)
        status=0
        "$frontend" -cc1 -emit-llvm "$opt" -triple riscv64-unknown-linux-gnu -target-abi lp64d \
            -target-feature +m -target-feature +a -target-feature +f -target-feature +d \
            -target-feature +c -x c "$@" "$source" -o "$stem.B" > frontend.log 2>&1 || status=$?
        printf 'Exit status: %s\n' "$status" >> frontend.log
        if [ "${stem#reject-}" != "$stem" ]; then
            test "$status" -eq 1
            test ! -e "$stem.B"
            test -z "$(find . -name "$stem.B.*" -print)"
            grep -Fq 'supports complex values with float or double components' frontend.log
            exit
        fi
        test "$status" -eq 0
        "$tools/ir_b2a" -st -src "$stem.B" "$stem.T" > inspect.log 2>&1
        grep -Fq 'return __builtin_complex(real, imag);' "$stem.T"
        if [ "$stem" = complex-constructor ]; then
            test "$(grep -c '^[[:space:]]*C8PAIR' "$stem.T")" -eq 2
            test "$(grep -c '^[[:space:]]*F8CALL.*get_real' "$stem.T")" -eq 1
            test "$(grep -c '^[[:space:]]*F8CALL.*get_imag' "$stem.T")" -eq 1
        else
            test "$(grep -c '^[[:space:]]*C8PAIR' "$stem.T")" -eq 1
            if grep -Fq 'wider_complex_function' "$stem.T"; then exit 1; fi
        fi
        exit
        ;;
esac

driver=${OPEN64_RV64_DRIVER:?set the Open64 driver}
phase=${OPEN64_RV64_PHASE_DIR:?set the backend phase directory}
llvm=${OPEN64_RV64_LLVM_BIN:?set the standalone Clang and LLVM tools directory}
qemu=${OPEN64_QEMU_RISCV64:-qemu-riscv64}
export LD_LIBRARY_PATH="$phase${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"

filename=${source##*/}
object=${filename%.*}
status=0
"$driver" -show -clang "$opt" -fno-inline -S -keep -march="$isa" -mabi="$abi" \
    "-Yf,$(dirname "$frontend")" "-Yb,$phase" -Wb,-tt14:1 -Wb,-tt41:2 \
    "$@" "$source" -o "$object.s" > compile.log 2>&1 || status=$?
test ! -f "$object.t" || mv "$object.t" "$object.cg.t"
"$tools/ir_b2a" -st -src "$object.B" "$object.T" > inspect.log 2>&1
case "$stem" in
    complex-registers)
        grep -Fq 'C4PAIR' "$object.T"
        grep -Fq 'C8ADD' "$object.T"
        grep -Eq '^[[:space:]]*fadd\.d[[:space:]]' "$object.s"
        grep -Eq '^[[:space:]]*fsgnj\.s[[:space:]]' "$object.s"
        grep -Eq '^[[:space:]]*call[[:space:]]+gcc_add_c8' "$object.s"
        grep -Eq '^[[:space:]]*jalr[[:space:]]+ra,' "$object.s"
        grep -Eq '^[[:space:]]*addiw[[:space:]]+a0,.*,[[:space:]]*0' "$object.s"
        set -- -DCHECK_COMPLEX_REGISTERS
        ;;
    half-arithmetic)
        test "$(grep -c 'F4CALL.*__extendhfsf2' "$object.T")" -eq 8
        test "$(grep -c 'F8CALL.*__truncsfhf2' "$object.T")" -eq 4
        for op in add sub mul div; do
            grep -Eq "^[[:space:]]*f$op\\.s[[:space:]]" "$object.s"
        done
        set -- -DCHECK_HALF_ARITHMETIC
        ;;
    complex-mixed)
        grep -Fq 'return z + real;' "$object.T"
        grep -Fq 'F8ADD' "$object.T"
        for op in fadd fsub fmul fdiv; do
            grep -Eq "^[[:space:]]*$op\\.d[[:space:]]" "$object.s"
        done
        grep -Eq '^[[:space:]]*call[[:space:]]+__open64_divdc3' "$object.s"
        ;;
    complex-control-flow)
        grep -Fq 'WHILE_DO' "$object.T"
        grep -Fq 'return oracle_complex(value);' "$object.T"
        grep -Eq '^[[:space:]]*call[[:space:]]+oracle_complex' "$object.s"
        grep -Eq '^[[:space:]]*b(eq|ne)[[:space:]].*\.Lrv64_opt_skip_' "$object.s"
        grep -Eq '^[[:space:]]*jal[[:space:]].*\.Lrv64_frame_' "$object.s"
        ;;
    half-record-pointer|half-record-pic)
        grep -Fq 'return local.value;' "$object.T"
        grep -Fq 'U2ISTORE' "$object.T"
        grep -Eq 'U(4|8)U2ILOAD' "$object.T"
        grep -Eq '^[[:space:]]*sh[[:space:]]' "$object.s"
        grep -Eq '^[[:space:]]*lhu[[:space:]]' "$object.s"
        ;;
    half-storage-calls|half-storage-lp64)
        grep -Fq '.rv64.binary16_value' "$object.T"
        grep -Fq 'U2STID' "$object.T"
        grep -Eq 'U(4|8)U2LDID' "$object.T"
        grep -Eq '^[[:space:]]*sh[[:space:]]' "$object.s"
        grep -Eq '^[[:space:]]*lhu[[:space:]]' "$object.s"
        grep -Eq '^[[:space:]]*jalr[[:space:]]+ra,' "$object.s"
        grep -Eq '^[[:space:]]*call[[:space:]]+oracle_half_stack' "$object.s"
        ;;
    half-volatile-*)
        test "$status" -eq 0
        grep -Fq 'volatile _Float16 slot = first;' "$object.T"
        test "$(grep -Ec 'U2STID.*,slot>.*[, ]V>' "$object.T")" -eq 2
        test "$(grep -Ec 'U(4|8)U2LDID.*,slot>.*[, ]V>' "$object.T")" -eq 4
        ;;
    half-va-arithmetic-*)
        test "$status" -eq 0
        grep -Fq 'sum = left + va_arg(args, _Float16);' "$object.T"
        test "$(grep -Ec 'U(4|8)U2ILOAD' "$object.T")" -eq 4
        test "$(grep -c 'F4CALL.*__extendhfsf2' "$object.T")" -eq 8
        test "$(grep -c 'F8CALL.*__truncsfhf2' "$object.T")" -eq 4
        for op in add sub mul div; do
            grep -Eq "^[[:space:]]*f$op\.s[[:space:]]" "$object.s"
        done
        set --
        ;;
    half-variadic-*)
        test "$status" -eq 0
        grep -Fq 'va_arg(args, _Float16)' "$object.T"
        test "$(grep -Ec 'U(4|8)U2ILOAD' "$object.T")" -eq 5
        grep -Eq '^[[:space:]]*lhu[[:space:]]' "$object.s"
        grep -Eq '^[[:space:]]*add(i|iw)[[:space:]].*,8$' "$object.s"
        grep -Eq '^[[:space:]]*sd[[:space:]]+a7,[[:digit:]]+\(sp\)' "$object.s"
        grep -Eq '^[[:space:]]*jalr[[:space:]]+ra,' "$object.s"
        grep -Eq '^[[:space:]]*call[[:space:]]+gcc_variadic_mixed' "$object.s"
        grep -Eq '^[[:space:]]*call[[:space:]]+gcc_variadic_stack' "$object.s"
        set --
        ;;
    half-compare-original)
        grep -Fq 'return a > b;' "$object.T"
        grep -Fq 'I4F4GT' "$object.T"
        # Shared lowering can reverse the operands and express GT as LT.
        grep -Eq 'Convert_WHIRL_Binary_To_OPs: OPC_I4F4(GT|LT)' "$object.cg.t"
        grep -Eq '^[[:space:]]*flt\.s[[:space:]]' "$object.s"
        set -- -DCHECK_ORIGINAL_FLOAT16
        ;;
    half-compare)
        for op in EQ NE LT LE GT GE; do
            grep -Fq "I4F4$op" "$object.T"
            grep -Fq "Convert_WHIRL_Binary_To_OPs: OPC_I4F4$op" "$object.cg.t"
        done
        for op in feq flt fle; do
            test "$(grep -Ec "^[[:space:]]*$op\\.s[[:space:]]" "$object.s")" -eq 2
        done
        grep -Eq '^[[:space:]]*xori[[:space:]].*,1$' "$object.s"
        set --
        ;;
    complex-arithmetic)
        for op in C4MPY C4DIV C8MPY C8DIV; do
            grep -Fq "$op" "$object.T"
        done
        for helper in mulsc3 open64_divsc3 muldc3 open64_divdc3; do
            grep -Eq "^[[:space:]]*call[[:space:]]+__$helper" "$object.s"
            grep -Eq "F[48](PIC)?CALL.*__$helper" "$object.cg.t"
        done
        set -- -DCHECK_COMPLEX_ARITHMETIC
        ;;
    reject-*)
        test "$status" -eq 2
        test ! -e "$object.s"
        grep -Fq 'RV64 CG does not support floating-point or complex values' compile.log
        exit
        ;;
esac
test "$status" -eq 0
case "$stem" in
    complex-half-values|complex-half-int)
        grep -Fq '.rv64.complex_binary16_value' "$object.T"
        grep -Fq 'C4ADD' "$object.T"
        grep -Fq 'C4SUB' "$object.T"
        grep -Fq 'C4MPY' "$object.T"
        grep -Fq 'C4DIV' "$object.T"
        grep -Eq '^[[:space:]]*call[[:space:]]+oracle_half_pressure' "$object.s"
        grep -Eq '^[[:space:]]*jalr[[:space:]]+ra,' "$object.s"
        set -- "$@" -DCHECK_COMPLEX_HALF_VALUES
        ;;
    complex-int-abi|complex-pressure-abi)
        grep -Fq 'C8ICALL' "$object.T"
        grep -Eq '^[[:space:]]*call[[:space:]]+oracle_fallback_stack' "$object.s"
        grep -Eq '^[[:space:]]*jalr[[:space:]]+ra,' "$object.s"
        if [ "$abi" = lp64d ]; then
            grep -Eq '^[[:space:]]*fsd[[:space:]]+fa7,' "$object.s"
        fi
        set -- "$@" -DCHECK_COMPLEX_FALLBACK
        ;;
    complex-memory)
        grep -Fq 'C4ADD' "$object.T"
        grep -Fq 'C8SUB' "$object.T"
        grep -Fq 'C8ISTORE' "$object.T"
        test "$(grep -Ec '^[[:space:]]*fadd\.s[[:space:]]' "$object.s")" -eq 2
        test "$(grep -Ec '^[[:space:]]*fsub\.d[[:space:]]' "$object.s")" -eq 2
        grep -Fq 'Convert_WHIRL_Binary_To_OPs: OPC_F4ADD' "$object.cg.t"
        grep -Fq 'Convert_WHIRL_Binary_To_OPs: OPC_F8SUB' "$object.cg.t"
        set -- -DCHECK_COMPLEX_MEMORY
        ;;
    complex-components)
        grep -Fq 'return __imag__ *value;' "$object.T"
        grep -Fq '__imag__ *value = imag;' "$object.T"
        grep -Eq '^[[:space:]]*F8F8ILOAD 8 ' "$object.T"
        grep -Eq '^[[:space:]]*F4ISTORE 4 ' "$object.T"
        grep -Eq '^[[:space:]]*flw[[:space:]]' "$object.s"
        grep -Eq '^[[:space:]]*fld[[:space:]].*,8\(' "$object.s"
        grep -Eq '^[[:space:]]*fsw[[:space:]].*,4\(' "$object.s"
        grep -Eq '^[[:space:]]*fsd[[:space:]]' "$object.s"
        grep -Eq '^[[:space:]]*fadd\.s[[:space:]]' "$object.s"
        grep -Fq 'RV64 shared FP store: ISTORE -> fsw' "$object.cg.t"
        set -- -DCHECK_COMPONENTS
        ;;
    complex-globals)
        grep -Fq 'Variable of type .predef_C8' "$object.T"
        grep -Eq 'C8: *1\.5000+[ ,]+2\.7500+' "$object.T"
        grep -Fq '.size c4_data,8' "$object.s"
        grep -Fq '.size c8_data,16' "$object.s"
        ;;
    complex-half-globals)
        grep -Fq '.rv64.complex_binary16' "$object.T"
        grep -Fq '.size c2_data,4' "$object.s"
        grep -Fq '.size c2_const,4' "$object.s"
        grep -Fq '.size c2_bss,4' "$object.s"
        grep -Fq '.2byte 0x8000' "$object.s"
        grep -Fq '.2byte 0x0001' "$object.s"
        set -- -DCHECK_COMPLEX_HALF_GLOBALS
        ;;
    half-copy)
        grep -Fq 'out[index] = in[index]' "$object.T"
        test "$(grep -Ec 'U(4|8)U2ILOAD' "$object.T")" -eq 3
        test "$(grep -c 'U2ISTORE' "$object.T")" -eq 3
        test "$(grep -c '^[[:space:]]*lhu[[:space:]]' "$object.s")" -eq 3
        test "$(grep -c '^[[:space:]]*sh[[:space:]]' "$object.s")" -eq 3
        grep -Fq 'RV64 shared halfword store: ISTORE -> sh' "$object.cg.t"
        set -- -DCHECK_COPY
        ;;
esac

clang_rv64()
{
    "$llvm/clang" --target=riscv64-unknown-linux-gnu -march="$isa" -mabi="$abi" "$@"
}

clang_rv64 -fintegrated-as -c "$object.s" -o "$object.o" > assemble.log 2>&1
case "$stem" in
    half-record-pointer|half-record-pic)
        "$llvm/llvm-readelf" -r "$object.o" > relocations.txt
        high=R_RISCV_PCREL_HI20
        if [ "$stem" = half-record-pic ]; then
            high=R_RISCV_GOT_HI20
            test "$(grep -c 'R_RISCV_PCREL_LO12_I' relocations.txt)" -eq 4
        else
            test "$(grep -c 'R_RISCV_PCREL_LO12_I.*\.Lrv64_data_' relocations.txt)" -eq 4
        fi
        test "$(grep -c "$high.*half_pair_global" relocations.txt)" -eq 2
        test "$(grep -c "$high.*half_scalar_global" relocations.txt)" -eq 2
        ;;
    half-compare|half-compare-original)
        "$llvm/llvm-objdump" -d "$object.o" > "$object.disassembly.txt"
        grep -Eq '[[:space:]]f(lt|gt)\.s[[:space:]]' "$object.disassembly.txt"
        ;;
esac
case "$stem" in
    half-variadic-*-asm)
        "$llvm/llvm-readelf" -h -A "$object.o" > object.elf.txt
        "$llvm/llvm-objdump" -d "$object.o" > "$object.disassembly.txt"
        if [ "$abi" = lp64d ]; then
            grep -Eq 'Flags:.*double-float ABI' object.elf.txt
        else
            grep -Eq 'Flags:.*0x[01]([,[:space:]]|$)' object.elf.txt
        fi
        exit
        ;;
esac
clang_rv64 -fintegrated-as -c "$start" -o start.o > start.log 2>&1
if [ "$stem" != "${stem#half-variadic-}" ] || [ "$stem" != "${stem#half-va-arithmetic-}" ] || [ "$stem" = complex-registers ] || [ "$stem" = half-arithmetic ] ||
   [ "$stem" != "${stem#half-volatile-}" ] || [ "$stem" = half-record-pointer ] || [ "$stem" = half-record-pic ] || [ "$stem" = complex-control-flow ] || [ "$stem" = complex-mixed ] || [ "$stem" = half-compare ] || [ "$stem" = half-compare-original ] || [ "$stem" = half-storage-calls ] || [ "$stem" = half-storage-lp64 ] ||
   [ "$stem" = complex-arithmetic ] || [ "$stem" = complex-half-globals ] ||
   [ "$stem" = complex-int-abi ] || [ "$stem" = complex-pressure-abi ] ||
   [ "$stem" = complex-half-int ] || [ "$stem" = complex-half-values ]; then
    gcc=${OPEN64_RV64_GCC_ORACLE:?set the GCC executable for the ABI oracle}
    "$gcc" -O0 -ffreestanding -fno-stack-protector -march="$isa" -mabi="$abi" \
        "$@" -c "$oracle" -o oracle.o > oracle.log 2>&1
    if [ "$stem" = half-compare-original ]; then
        set -- "$@" -fno-exceptions
    fi
    "$gcc" -O0 -ffreestanding -fno-stack-protector -fexcess-precision=standard -march="$isa" -mabi="$abi" \
        "$@" -S "$source" -o gcc-reference.s > gcc-reference.log 2>&1
    clang_rv64 -fintegrated-as -c gcc-reference.s -o gcc-reference.o
    case "$stem" in
        half-volatile-*)
            # Check the ordered accesses to the same stack slot in each function.
            for assembly in "$object.s" gcc-reference.s; do
                awk '
                    /^half_volatile_local:/ { in_function = 1 }
                    /^[[:space:]]*\.cfi_endproc/ { in_function = 0 }
                    in_function && ($1 == "sh" || $1 == "lhu") {
                        address = $0
                        sub(/^.*,/, "", address)
                        gsub(/[[:space:]]/, "", address)
                        if (address ~ /^-?[0-9]+\((sp|s0)\)$/)
                            access[address] = access[address] " " $1
                    }
                    END {
                        for (address in access)
                            if (access[address] == " sh lhu lhu sh lhu lhu")
                                exit 0
                        exit 1
                    }' "$assembly"
            done
            ;;
    esac
    set --
    case "$stem" in
        half-compare|half-compare-original)
            runtime=${OPEN64_RV64_COMPILER_RT:?set the LLVM LP64D compiler-rt objects directory}
            set -- "$runtime/extendhfsf2.o" "$runtime/truncsfhf2.o"
            ;;
        half-arithmetic|half-va-arithmetic-*|complex-half-values|complex-half-int)
            if [ "$abi" = lp64d ]; then
                runtime=${OPEN64_RV64_COMPILER_RT:?set the LLVM LP64D compiler-rt objects directory}
            else
                runtime=${OPEN64_RV64_LP64_COMPILER_RT:?set the LLVM LP64 compiler-rt objects directory}
            fi
            set -- "$runtime/extendhfsf2.o" "$runtime/truncsfhf2.o" "$runtime/truncdfhf2.o"
            case "$stem" in
                complex-half-values|complex-half-int)
                    complex_rt=${OPEN64_RV64_COMPLEX_COMPILER_RT:?set the LLVM complex compiler-rt objects directory}
                    set -- "$@" "$complex_rt/$abi-mulsc3.o" "$complex_rt/$abi-divsc3.o"
                    ;;
            esac
            ;;
        complex-arithmetic|complex-mixed)
            # Only the independent GCC reference executable uses libgcc.
            set -- "$("$gcc" -print-libgcc-file-name)"
            ;;
    esac
    "$llvm/ld.lld" -m elf64lriscv --no-relax -static -e _start \
        start.o oracle.o gcc-reference.o "$@" -o gcc-reference.elf
    status=0
    timeout 10s "$qemu" gcc-reference.elf > gcc-qemu.log 2>&1 || status=$?
    printf '%s\n' "$status" > gcc-qemu.exit
    test "$status" -eq 0
    if [ "$stem" = complex-half-values ] || [ "$stem" = complex-half-int ]; then
        if [ "$abi" = lp64d ]; then
            wide=${OPEN64_RV64_DIVISION_RUNTIME:?set the Open64 LP64D complex division object}
            quad=${OPEN64_RV64_QUAD_COMPILER_RT:?set the RV64 LP64D LLVM binary128 archive}
        else
            wide=${OPEN64_RV64_LP64_DIVISION_RUNTIME:?set the Open64 LP64 complex division object}
            quad=${OPEN64_RV64_LP64_QUAD_COMPILER_RT:?set the RV64 LP64 LLVM binary128 archive}
        fi
        set -- "$@" "$complex_rt/$abi-divdc3.o" "$wide" "$quad"
    elif [ "$stem" = complex-arithmetic ] || [ "$stem" = complex-mixed ]; then
        runtime=${OPEN64_RV64_COMPLEX_COMPILER_RT:?set the LLVM complex compiler-rt objects directory}
        wide=${OPEN64_RV64_DIVISION_RUNTIME:?set the Open64 complex division object}
        quad=${OPEN64_RV64_QUAD_COMPILER_RT:?set the RV64 LLVM compiler-rt binary128 archive}
        set -- "$runtime/lp64d-mulsc3.o" "$runtime/lp64d-divsc3.o" \
            "$runtime/lp64d-muldc3.o" "$runtime/lp64d-divdc3.o" "$wide" "$quad"
    fi
else
    clang_rv64 -O0 -ffreestanding -fno-stack-protector "$@" -c "$oracle" -o oracle.o > oracle.log 2>&1
    set --
fi
"$llvm/llvm-readelf" -h -A -s "$object.o" > object.elf.txt
if [ "$abi" = lp64d ]; then
    grep -Eq 'Flags:.*double-float ABI' object.elf.txt
else
    grep -Eq 'Flags:.*0x[01]([,[:space:]]|$)' object.elf.txt
fi
"$llvm/ld.lld" -m elf64lriscv --no-relax -static -e _start \
    start.o oracle.o "$object.o" "$@" -o "$object.elf" > link.log 2>&1
"$llvm/llvm-nm" --undefined-only "$object.elf" > undefined.txt
test ! -s undefined.txt
status=0
timeout 10s "$qemu" "$object.elf" > qemu.log 2>&1 || status=$?
printf '%s\n' "$status" > qemu.exit
test "$status" -eq 0

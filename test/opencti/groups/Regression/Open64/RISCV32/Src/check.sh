#!/bin/sh
# Verify RV32I/ILP32 across the normal Open64 phases and GCC call boundaries.
set -eu
export LC_ALL=C
driver=${OPEN64_RV32_DRIVER:-opencc}
frontend=${OPEN64_RV32_FRONTEND_DIR:-/opt/open64/bin}
phase=${OPEN64_RV32_PHASE_DIR:-/opt/open64/libexec}
inspector=${OPEN64_RV32_IR_B2A:-ir_b2a}
gcc=${OPEN64_RV32_GCC:-riscv64-linux-gnu-gcc}
gxx=${OPEN64_RV32_GXX:-riscv64-linux-gnu-g++}
llvm=${OPEN64_RV32_LLVM_BIN:-/usr/bin}
qemu=${OPEN64_QEMU_RISCV32:-qemu-riscv32}
export LD_LIBRARY_PATH="$phase${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"

name=${1##*/}
read -r mode < "$1"
mkdir "${name%.case}"
cd "${name%.case}"
cp ../rv32-scalar.cxx ../rv32-caller.c ../rv32-start.s ../rv32-multiply.c .

# Preserve each command and its diagnostics in the case directory.
run()
{
    log=$1
    shift
    printf '%s\n' "$@" > "$log.argv"
    if ! "$@" > "$log" 2>&1; then
        cat "$log" >&2
        exit 1
    fi
}

# Expected-error checks must fail without emitting a procedure.
reject()
{
    message=$1
    log=$2
    shift 2
    printf '%s\n' "$@" > "$log.argv"
    if "$@" > "$log" 2>&1; then
        printf 'Unexpected successful compilation\n' >&2
        exit 1
    fi
    grep -F "$message" "$log" > /dev/null || { cat "$log" >&2; exit 1; }
    if [ -f rejected.s ] && grep -Eq '^[[:alnum:]_][^[:space:]]*:' rejected.s; then
        printf 'Procedure emitted after rejection\n' >&2
        exit 1
    fi
}

# Compile normally through the driver, then reopen the retained frontend image.
compile_open64()
{
    input=$1
    stem=${input%.*}
    shift
    run "$stem.compile.log" "$driver" -show -clang -march=rv32i -mabi=ilp32 \
        -O0 -ffreestanding -fno-exceptions -fno-inline -S -keep \
        "-Yf,$frontend" "-Yb,$phase" -Wb,-tt14:0xffffffff,-tt39:1,-tt41:3,-tt54:3 \
        "$@" "$PWD/$input" -o "$stem.s"
    if [ -f "$stem.t" ]; then mv "$stem.t" "$stem.cg.t"; fi
    run "$stem.whirl.log" "$inspector" -st -src "$stem.B" "$stem.T"
    assemble "$stem.s"
}

# Use the same assembler, ABI, and ISA for both compilers' output.
assemble()
{
    stem=${1%.s}
    run "$stem.assemble.log" "$llvm/clang" --target=riscv32-unknown-linux-gnu \
        -march=rv32i -mabi=ilp32 -mno-relax -c "$1" -o "$stem.o"
}

# Link freestanding ELF32 and let the fixture return the QEMU exit status.
execute()
{
    run link.log "$llvm/ld.lld" -m elf32lriscv --no-relax -static -o program.elf "$@"
    run elf.log "$llvm/llvm-readelf" -h -A program.elf
    grep -Eq 'Class:[[:space:]]+ELF32' elf.log
    grep -Eq 'Flags:[[:space:]]+0x0$' elf.log
    grep -Eq 'Value: rv32i[0-9]+p[0-9]+$' elf.log
    run qemu.log timeout 10s "$qemu" ./program.elf
}

case "$mode" in
    profile)
        run driver.log "$driver" -### -clang -S -O0 -march=rv32i -mabi=ilp32 rv32-caller.c
        grep -Fq -- '"-triple" "riscv32-unknown-linux-gnu" "-target-abi" "ilp32"' driver.log
        grep -Fq -- '-TARG:isa=rv32i:abi=ilp32:processor=generic' driver.log
        reject 'RV32I requires ILP32' mismatch.log "$driver" -### -clang -S -O0 \
            -march=rv32i -mabi=lp64 rv32-caller.c -o rejected.s
        reject 'ILP32 requires RV32I' mismatch-rv64.log "$driver" -### -clang -S -O0 \
            -march=rv64gc -mabi=ilp32 rv32-caller.c -o rejected.s
        ;;
    mapped-and-assembly)
        compile_open64 rv32-scalar.cxx
        run mapped-elf.log "$llvm/llvm-readelf" -h rv32-scalar.B
        grep -Eq 'Class:[[:space:]]+ELF32' mapped-elf.log
        grep -Fq 'U4ADD' rv32-scalar.T
        grep -Fq 'volatile unsigned local = *rv32_total_ptr;' rv32-scalar.T
        grep -Fq 'WHIRL tree input to Convert_WHIRL_To_OPs:' rv32-scalar.cg.t
        grep -Fq 'Register Assignment for BB' rv32-scalar.cg.t
        run relocations.log "$llvm/llvm-readelf" -r rv32-scalar.o
        grep -Eq 'R_RISCV_32[[:space:]].*rv32_total \+ 0$' relocations.log
        if grep -Fq 'R_RISCV_64' relocations.log; then
            printf 'Unexpected 64-bit RV32 relocation\n' >&2
            exit 1
        fi
        run disassembly.log "$llvm/llvm-objdump" -dr rv32-scalar.o
        grep -Eq '[[:space:]]lw[[:space:]]' disassembly.log
        grep -Eq '[[:space:]]sw[[:space:]].*ra' disassembly.log
        # A backend rejection can create a same-stem .t file. Run it apart
        # from the successful .T on case-insensitive hosts.
        (
            mkdir abi-rejection
            cd abi-rejection
            reject 'expected a little-endian RISC-V WHIRL image for the selected ABI' \
                rv64-reader.log "$driver" -march=rv64gc -mabi=lp64d -O0 -S -fno-inline \
                -x whirl "-Yb,$phase" ../rv32-scalar.B -o rejected.s
        )
        ;;
    runtime-helper-diagnostic)
        cp ../rv32-wide-multiply.c .
        run gcc-wide.log "$gcc" -march=rv32i -mabi=ilp32 -ffreestanding -O0 \
            -S rv32-wide-multiply.c -o gcc-wide.s
        grep -Fq '__muldi3' gcc-wide.s
        reject 'RV32I CG does not yet support aggregate or multi-register arguments and returns' \
            rv32-wide-multiply.log "$driver" -clang -march=rv32i -mabi=ilp32 -O0 -S -fno-inline \
            "-Yf,$frontend" "-Yb,$phase" rv32-wide-multiply.c -o rejected.s
        ;;
    variable-word-multiply)
        cp ../rv32-variable-products.cxx ../rv32-variable-driver.c ../rv32-runtime-alignment.s .
        runtime_archive=${OPEN64_RV32_COMPILER_RT:-}
        if [ -z "$runtime_archive" ]; then
            runtime_archive=$("$llvm/clang" --target=riscv32-unknown-elf -march=rv32i -mabi=ilp32 \
                --rtlib=compiler-rt -print-libgcc-file-name)
        fi
        if [ ! -f "$runtime_archive" ]; then
            printf 'An RV32I/ILP32 LLVM compiler-rt archive is required: %s\n' "$runtime_archive" >&2
            printf 'Build it using Src/build-rv32-compiler-rt.sh and set OPEN64_RV32_COMPILER_RT.\n' >&2
            exit 1
        fi
        runtime_archive=$(cd "$(dirname "$runtime_archive")" && pwd)/$(basename "$runtime_archive")
        run compiler-rt-symbols.log "$llvm/llvm-nm" --defined-only "$runtime_archive"
        grep -Eq '[[:space:]]T[[:space:]]+__mulsi3$' compiler-rt-symbols.log
        run gcc-fixture.log "$gxx" -march=rv32i -mabi=ilp32 -O0 -ffreestanding \
            -fno-exceptions -fno-inline -fno-stack-protector -S rv32-variable-products.cxx -o gcc-fixture.s
        run gcc-signed.log "$gcc" -march=rv32i -mabi=ilp32 -O0 -ffreestanding \
            -fno-stack-protector -S rv32-multiply.c -o gcc-signed.s
        run gcc-driver.log "$gcc" -march=rv32i -mabi=ilp32 -O0 -ffreestanding \
            -fno-stack-protector -S rv32-variable-driver.c -o gcc-driver.s
        assemble gcc-fixture.s
        assemble gcc-signed.s
        assemble gcc-driver.s
        assemble rv32-start.s
        assemble rv32-runtime-alignment.s
        mkdir gcc-qemu open64-default open64-no-simp
        (cd gcc-qemu && execute --wrap=__mulsi3 ../rv32-start.o ../rv32-runtime-alignment.o \
            ../gcc-fixture.o ../gcc-signed.o ../gcc-driver.o "$runtime_archive")
        for flavor in open64-default open64-no-simp; do
            (
                cd "$flavor"
                cp ../rv32-variable-products.cxx ../rv32-multiply.c .
                set --
                if [ "$flavor" = open64-no-simp ]; then set -- -OPT:wn_simp=OFF; fi
                compile_open64 rv32-variable-products.cxx "$@"
                compile_open64 rv32-multiply.c "$@"
                grep -Fq 'U4MPY' rv32-variable-products.T
                grep -Fq '__mulsi3>' rv32-variable-products.cg.t
                grep -Fq 'Register Assignment for BB' rv32-variable-products.cg.t
                execute --wrap=__mulsi3 ../rv32-start.o ../rv32-runtime-alignment.o \
                    rv32-variable-products.o rv32-multiply.o ../gcc-driver.o "$runtime_archive"
            )
        done
        for object in gcc-fixture.o gcc-signed.o open64-default/rv32-variable-products.o \
                      open64-default/rv32-multiply.o open64-no-simp/rv32-variable-products.o \
                      open64-no-simp/rv32-multiply.o; do
            stem=${object%.o}
            run "$stem.disassembly.log" "$llvm/llvm-objdump" -dr "$object"
            grep -Eq 'R_RISCV_.*__mulsi3' "$stem.disassembly.log"
            if grep -Eq '[[:space:]]mulw?[[:space:]]|__muldi3' "$stem.disassembly.log"; then
                printf 'Unexpected native multiply or wide runtime call in %s\n' "$object" >&2
                exit 1
            fi
        done
        for flavor in gcc-qemu open64-default open64-no-simp; do
            run "$flavor/linked-symbols.log" "$llvm/llvm-nm" --defined-only "$flavor/program.elf"
            grep -Eq '[[:space:]]T[[:space:]]+__mulsi3$' "$flavor/linked-symbols.log"
            run "$flavor/undefined-symbols.log" "$llvm/llvm-nm" -u "$flavor/program.elf"
            test ! -s "$flavor/undefined-symbols.log"
        done
        ;;
    power-of-two-scales)
        cp ../rv32-index-scale.cxx ../rv32-index-driver.c .
        compile_open64 rv32-index-scale.cxx -OPT:wn_simp=OFF
        run gcc-scales.log "$gxx" -march=rv32i -mabi=ilp32 -O0 -ffreestanding \
            -fno-exceptions -fno-inline -fno-stack-protector -S rv32-index-scale.cxx -o gcc-scales.s
        run gcc-driver.log "$gcc" -march=rv32i -mabi=ilp32 -O0 -ffreestanding \
            -fno-stack-protector -S rv32-index-driver.c -o gcc-index-driver.s
        assemble gcc-scales.s
        assemble gcc-index-driver.s
        assemble rv32-start.s
        grep -Fq 'U4ARRAY' rv32-index-scale.T
        grep -Fq 'U4MPY' rv32-index-scale.T
        grep -Fq 'Register Assignment for BB' rv32-index-scale.cg.t
        for stem in rv32-index-scale gcc-scales; do
            run "$stem.disassembly.log" "$llvm/llvm-objdump" -dr "$stem.o"
            for shift in 1 2 3 31; do
                grep -Eq "[[:space:]]slli[[:space:]]+.*,[[:space:]]*(0x$(printf '%x' "$shift")|$shift)$" \
                    "$stem.disassembly.log"
            done
            if grep -Eq '[[:space:]]mulw?[[:space:]]|__mulsi3' "$stem.disassembly.log"; then
                printf 'Unexpected native multiply or helper in %s\n' "$stem" >&2
                exit 1
            fi
        done
        mkdir open64-qemu gcc-qemu
        (cd open64-qemu && execute ../rv32-start.o ../rv32-index-scale.o ../gcc-index-driver.o)
        (cd gcc-qemu && execute ../rv32-start.o ../gcc-scales.o ../gcc-index-driver.o)
        ;;
    non-power-of-two-scale|word-constant-products)
        if [ "$mode" = non-power-of-two-scale ]; then
            fixture=rv32-index-stride
            symbol=select_triple
            set --
        else
            fixture=rv32-word-products
            symbol=product_three_left
            set -- -DCHECK_WORD_PRODUCTS
        fi
        cp "../$fixture.cxx" ../rv32-constant-driver.c .
        run gcc-fixture.log "$gxx" -march=rv32i -mabi=ilp32 -O0 -ffreestanding \
            -fno-exceptions -fno-inline -fno-stack-protector -S "$fixture.cxx" -o gcc-fixture.s
        run gcc-driver.log "$gcc" -march=rv32i -mabi=ilp32 -O0 -ffreestanding \
            -fno-stack-protector "$@" -S rv32-constant-driver.c -o gcc-driver.s
        assemble gcc-fixture.s
        assemble gcc-driver.s
        assemble rv32-start.s
        mkdir gcc-qemu open64-default open64-no-simp
        (cd gcc-qemu && execute ../rv32-start.o ../gcc-fixture.o ../gcc-driver.o)
        for flavor in open64-default open64-no-simp; do
            (
                cd "$flavor"
                cp "../$fixture.cxx" .
                set --
                if [ "$flavor" = open64-no-simp ]; then set -- -OPT:wn_simp=OFF; fi
                compile_open64 "$fixture.cxx" "$@"
                grep -Fq 'Register Assignment for BB' "$fixture.cg.t"
                if [ "$mode" = non-power-of-two-scale ]; then
                    grep -Eq 'U4ARRAY[[:space:]]+1[[:space:]]+3' "$fixture.T"
                    grep -Fq 'U4MPY' "$fixture.cg.t"
                fi
                execute ../rv32-start.o "$fixture.o" ../gcc-driver.o
            )
        done
        for object in gcc-fixture.o "open64-default/$fixture.o" "open64-no-simp/$fixture.o"; do
            run "${object%.o}.disassembly.log" "$llvm/llvm-objdump" -dr "$object"
            if grep -Eq '[[:space:]]mulw?[[:space:]]|__mulsi3' "${object%.o}.disassembly.log"; then
                printf 'Unexpected native multiply or runtime helper in %s\n' "$object" >&2
                exit 1
            fi
            # A local relocation anchor can split a function in disassembly.
            awk -v symbol="$symbol" '
                $0 ~ "^" symbol ":" { inside = 1 }
                inside && $1 == ".type" { exit }
                inside { print }
            ' "${object%.o}.s" > "${object%.o}.times-three.log"
            grep -Eq '[[:space:]]slli[[:space:]]+.*,[[:space:]]*1([[:space:]]|$)' "${object%.o}.times-three.log"
            grep -Eq '[[:space:]]add[[:space:]]' "${object%.o}.times-three.log"
            if [ "$mode" = word-constant-products ]; then
                run "${object%.o}.volatile-zero.log" "$llvm/llvm-objdump" -d \
                    --disassemble-symbols=product_volatile_zero "$object"
                grep -Eq '[[:space:]]lw[[:space:]].*[,[:space:]](0x)?0\((a[0-7]|t[0-6])\)' \
                    "${object%.o}.volatile-zero.log"
            fi
        done
        if [ "$mode" = non-power-of-two-scale ]; then
            mkdir divide
            (
                cd divide
                reject 'RV32I CG does not yet lower multiply, divide or remainder to runtime calls' \
                    open64-divide.log "$driver" -clang -march=rv32i -mabi=ilp32 \
                    -O0 -S -fno-inline "-Yf,$frontend" "-Yb,$phase" ../../rv32-divide.c -o rejected.s
            )
        fi
        ;;
    gcc-reference|gcc-calls-open64|open64-calls-gcc|pic-gcc-calls-open64)
        assemble rv32-start.s
        if [ "$mode" = gcc-calls-open64 ]; then
            compile_open64 rv32-scalar.cxx
            callee=rv32-scalar.o
        elif [ "$mode" = pic-gcc-calls-open64 ]; then
            compile_open64 rv32-scalar.cxx -fPIC
            callee=rv32-scalar.o
            run pic-relocations.log "$llvm/llvm-readelf" -r "$callee"
            grep -Fq 'R_RISCV_GOT_HI20' pic-relocations.log
            grep -Fq 'R_RISCV_PCREL_LO12_I' pic-relocations.log
        else
            run gcc-callee.log "$gxx" -march=rv32i -mabi=ilp32 -O0 -ffreestanding \
                -fno-exceptions -fno-stack-protector -S rv32-scalar.cxx -o gcc-callee.s
            assemble gcc-callee.s
            callee=gcc-callee.o
        fi
        if [ "$mode" = open64-calls-gcc ]; then
            compile_open64 rv32-caller.c
            caller=rv32-caller.o
        else
            run gcc-caller.log "$gcc" -march=rv32i -mabi=ilp32 -O0 -ffreestanding \
                -fno-stack-protector -S rv32-caller.c -o gcc-caller.s
            assemble gcc-caller.s
            caller=gcc-caller.o
        fi
        execute rv32-start.o "$callee" "$caller"
        ;;
    *) exit 1 ;;
esac
printf 'PASS %s\n' "$name"

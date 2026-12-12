#!/bin/sh
# Compile scalar WHIRL to RVV and inspect the native assembly or execute it.
set -eu
export LC_ALL=C
case_name=${1##*/}
read -r mode < "$1"
case "$case_name" in
    *-u64.case) sew=64; lane_bytes=8; lane_shift=3; vtype=0d8 ;;
    *) sew=32; lane_bytes=4; lane_shift=2; vtype=0d0 ;;
esac
operation="U${lane_bytes}ADD"
case "$case_name" in
    *-rvv-masked-*)
        fixture="rvv-masked-add-u$sew"
        reference=rvv-masked-add-reference.c
        count_reg=a4
        array_regs='a0 a1 a2 a3'
        operation="masked $operation"
        ;;
    *)
        fixture="rvv-add-u$sew"
        reference=rvv-add-reference.c
        count_reg=a3
        array_regs='a0 a1 a2'
        ;;
esac
. ./rv64-harness.sh
require_rv64_compiler

mapclang=${OPEN64_RV64_CLANG_FRONTEND:-mapclang}
if ! command -v "$mapclang" >/dev/null 2>&1; then
    printf 'Unavailable native RV64 frontend: %s\n' "$mapclang" >&2
    exit 77
fi
cross=${OPEN64_RVV_CROSS_PREFIX:-riscv64-linux-gnu-}
qemu=${OPEN64_RVV_QEMU:-qemu-riscv64}
gcc=${OPEN64_RV64_GCC:-riscv64-linux-gnu-gcc}
export LD_LIBRARY_PATH="$phase_dir${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}" LD_BIND_NOW=1

mkdir "${case_name%.case}.rvv"
cd "${case_name%.case}.rvv"
cp "../$fixture.c" .
rejection=
case "$mode" in
    no-restrict)
        sed 's/\*restrict out/*out/' "../$fixture.c" > "$fixture.c"
        rejection='RV64GCV array add requires a writable restrict-qualified destination'
        ;;
    reversed-mask)
        sed 's/mask\[index\] != 0U/mask[index] == 0U/' "../$fixture.c" > "$fixture.c"
        rejection='RV64GCV masked array add requires a nonzero test on a unit-stride U32 mask'
        ;;
    mixed-width)
        sed 's/const unsigned long \*mask/const unsigned int *mask/' "../$fixture.c" > "$fixture.c"
        rejection='RV64GCV array add requires matching naturally aligned, nonvolatile lane types'
        ;;
esac
run_stage frontend.log "$mapclang" -cc1 -emit-llvm -triple riscv64-unknown-linux-gnu -target-abi lp64d \
    -target-feature +m -target-feature +a -target-feature +f -target-feature +d -target-feature +c \
    -o add.B.pending "$PWD/$fixture.c"
mv add.B.pending add.B

if [ -n "$rejection" ]; then
    status=0
    "$driver" -O0 -S -fno-inline -x whirl "-Yb,$phase_dir" -march=rv64gcv -mabi=lp64d \
        add.B -o rejected.s > rejected.log 2>&1 || status=$?
    test "$status" -eq 2
    grep -Fq "$rejection" rejected.log
    test ! -e rejected.s
else
    if [ "$mode" = qemu ]; then
        require_rv64_execution_tools
    else
        for tool in "${cross}as" "${cross}objdump" "${cross}readelf"; do
            if ! command -v "$tool" >/dev/null 2>&1; then
                printf 'Unavailable RVV assembly tool: %s\n' "$tool" >&2
                exit 77
            fi
        done
    fi
    if [ "$mode" = asm ]; then
        status=0
        "$driver" -O0 -S -fno-inline -x whirl "-Yb,$phase_dir" -march=rv64gc -mabi=lp64d \
            add.B -o scalar.s > disabled.log 2>&1 || status=$?
        test "$status" -eq 2
        grep -Fq 'requires -march=rv64gcv for the RVV array-add signature' disabled.log
        test ! -e scalar.s
    fi
    run_stage compile.log "$driver" -show -O0 -S -fno-inline -x whirl "-Yb,$phase_dir" \
        -march=rv64gcv -mabi=lp64d -Wb,-tt14:0xffffffff,-tt41:3,-tt54:3 add.B -o add.s
    mv add.t add.cg.t
    grep -Fq "RVV strip mining: $operation, e$sew,m1,ta,ma, hardware VL" add.cg.t
    grep -Fq 'Register Assignment for BB' add.cg.t
    grep -Fq -- '-TARG:isa=rv64gcv:abi=lp64d:processor=generic' compile.log
    grep -Fxq '.attribute arch, "rv64gcv"' add.s
    grep -Fxq " vsetvli t0,$count_reg,e$sew,m1,ta,ma" add.s
    grep -Fxq " sub $count_reg,$count_reg,t0" add.s
    grep -Fxq " slli t0,t0,$lane_shift" add.s
    for arg in $array_regs; do
        grep -Fxq " add $arg,$arg,t0" add.s
    done
    test ! -e add.o
    run_stage assembler-version.log "${cross}as" --version
    run_stage assemble.log "${cross}as" -march=rv64gcv -mabi=lp64d -mno-relax -o add.o add.s
    run_stage disassembly.log "${cross}objdump" -dr add.o
    run_stage elf.log "${cross}readelf" -h -A -r add.o
    grep -Fq 'double-float ABI' elf.log
    grep -Eq 'Tag_RISCV_arch: "rv64[^"]*_v1p0([_"])' elf.log
    vr='v[1-9][0-9]?'
    qualifier=
    vset_word="${vtype}6f2d7"
    if [ "$count_reg" = a4 ]; then
        qualifier=',v0\.t'
        vset_word="${vtype}772d7"
        grep -Eq "vle$sew\.v[[:space:]]+$vr,\(a3\)$" disassembly.log
        grep -Eq "vmsne\.vi[[:space:]]+v0,$vr,0$" disassembly.log
        test "$(grep -Ec 'v0\.t$' disassembly.log)" -eq 4
    fi
    grep -Eq "[[:space:]]$vset_word[[:space:]]+vsetvli" disassembly.log
    grep -Eq "vle$sew\.v[[:space:]]+$vr,\(a1\)$qualifier$" disassembly.log
    grep -Eq "vle$sew\.v[[:space:]]+$vr,\(a2\)$qualifier$" disassembly.log
    grep -Eq "vadd\.vv[[:space:]]+$vr,$vr,$vr$qualifier$" disassembly.log
    grep -Eq "vse$sew\.v[[:space:]]+$vr,\(a0\)$qualifier$" disassembly.log
    grep -Eq "beqz[[:space:]]+$count_reg," disassembly.log
    grep -Eq "bnez[[:space:]]+$count_reg," disassembly.log
fi
run_stage inspector.log "$bin_dir/ir_b2a" -st -src add.B add.T
grep -Fq 'out[index] = lhs[index] + rhs[index];' add.T
grep -Fq "U${lane_bytes}ADD" add.T
grep -Fq "U${lane_bytes}ISTORE" add.T
if [ "$count_reg" = a4 ]; then
    grep -Fq 'if (mask[index]' add.T
fi

if [ "$mode" = qemu ]; then
    if ! command -v "$gcc" >/dev/null 2>&1; then
        printf 'Unavailable RV64 reference compiler: %s\n' "$gcc" >&2
        exit 77
    fi
    cp "../$reference" ../rvv-array-reference.h ../rvv-add-start.s .
    run_stage reference-version.log "$gcc" --version
    run_stage reference.log "$gcc" -O2 -ffreestanding -fno-pic -fno-pie -msmall-data-limit=0 \
        -march=rv64gc -mabi=lp64d -mno-relax "-DRVV_LANE_BITS=$sew" -S "$reference" -o reference.s
    for source in reference rvv-add-start; do
        run_stage "$source-as.log" "${cross}as" -march=rv64gcv -mabi=lp64d -mno-relax \
            -o "$source.o" "$source.s"
    done
    run_stage link.log "${cross}ld" -m elf64lriscv --no-relax -static -e _start \
        -o rvv.elf rvv-add-start.o reference.o add.o
    run_stage executable-elf.log "${cross}readelf" -h -A -l rvv.elf
    run_stage qemu-version.log "$qemu" --version
    for vlen in 128 256; do
        cpu="rv64,v=true,vext_spec=v1.0,vlen=$vlen,elen=64"
        run_stage "qemu-$vlen.log" timeout -k 2s 10s "$qemu" -cpu "$cpu" ./rvv.elf "$((vlen / 8))"
        printf 'QEMU VLEN %s exit status: 0\n' "$vlen" >> "qemu-$vlen.log"
    done
fi
printf 'PASS %s\n' "$case_name"

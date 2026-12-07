#!/bin/sh
# Compare the allocated AMO and LP64 return with a GCC leaf at each Open64 level.
set -eu
export LC_ALL=C
case_name=${1##*/}
. ./rv64-harness.sh
require_rv64_compiler
require_rv64_execution_tools

gcc=${OPEN64_RV64_GCC:-riscv64-linux-gnu-gcc}
if ! command -v "$gcc" >/dev/null 2>&1; then
    printf 'Unavailable RV64 reference compiler: %s\n' "$gcc" >&2
    exit 77
fi

stem=atomic-fetch-add
mkdir "$stem"
cd "$stem"
cp ../rv64-atomic-fetch-add.c ../rv64-atomic-fetch-add-start.s .
run_stage writer.log "$bin_dir/riscv64_whirl_fixture" --atomic-fetch-add \
    "$PWD/rv64-atomic-fetch-add.c" "$stem.B.pending"
mv "$stem.B.pending" "$stem.B"
export LD_LIBRARY_PATH="$phase_dir${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
export LD_BIND_NOW=1

# Use the same mapped image to verify admission under both profiles.
status=0
"$driver" -show -O0 -S -fno-inline -x whirl "-Yb,$phase_dir" "$stem.B" \
    -o disabled.s > default-rejection.log 2>&1 || status=$?
test "$status" -eq 2
grep -Fq 'RV64 CG does not support atomic operations under RV64IM' default-rejection.log
test ! -e disabled.s

run_stage inspector.log "$bin_dir/ir_b2a" -st -src "$stem.B" "$stem.T"
grep -Fq 'return __sync_fetch_and_add(p, delta);' "$stem.T"
grep -Eq 'U8INTRINSIC_CALL .*FETCH_AND_ADD_I8' "$stem.T"

run_stage gcc-version.log "$gcc" --version
run_stage gcc.log "$gcc" -O2 -S -march=rv64ima -mabi=lp64 -ffreestanding -fno-pic -fno-pie \
    -Datomic_fetch_add64=reference_fetch_add64 rv64-atomic-fetch-add.c -o gcc-reference.s
run_stage assembler-version.log "${cross}as" --version
for source in gcc-reference rv64-atomic-fetch-add-start; do
    run_stage "assemble-$source.log" "${cross}as" -march=rv64ima -mabi=lp64 -mno-relax \
        -o "$source.o" "$source.s"
done

for level in O0 O1 O2 O3; do
    mkdir "$level"
    (
        cd "$level"
        run_stage compile.log "$driver" -show "-$level" -S -fno-inline -x whirl "-Yb,$phase_dir" \
            -march=rv64ima -mabi=lp64 -Wb,-tt14:0xffffffff,-tt39:1,-tt41:3,-tt54:3 "../$stem.B" -o "$stem.s"
        mv "$stem.t" "$stem.cg.t"
        grep -Fq -- '-TARG:isa=rv64ima:abi=lp64:processor=generic' compile.log
        grep -Fq 'RV64 intrinsic expansion: FETCH_AND_ADD_I8 -> amoadd.d.aqrl' "$stem.cg.t"
        grep -Fq 'Register Assignment for BB' "$stem.cg.t"
        case "$level" in
            O2|O3) grep -Fq 'Verify_alias, after mainopt' "$stem.cg.t" ;;
        esac
        if [ "$level" = O3 ]; then
            grep -Fq '===== After LNO' "$stem.cg.t"
        fi
        grep -Fq '.attribute arch, "rv64ima"' "$stem.s"
        grep -Eq '^[[:space:]]+amoadd\.d\.aqrl a0,a1,\(a0\)$' "$stem.s"
        test ! -e "$stem.o"
        run_stage assemble-open64.log "${cross}as" -march=rv64ima -mabi=lp64 -mno-relax \
            -o "$stem.o" "$stem.s"
        run_stage amo-encoding.log "${cross}objdump" -dr --disassemble=atomic_fetch_add64 "$stem.o"
        grep -Eq '06b5352f[[:space:]]+amoadd\.d\.aqrl[[:space:]]+a0,a1,\(a0\)' amo-encoding.log
        run_stage link.log "${cross}ld" -m elf64lriscv --no-relax -static -e _start \
            -o "$stem.elf" ../rv64-atomic-fetch-add-start.o "$stem.o" ../gcc-reference.o
        run_rv64_executable "$stem.elf" rv64ima
    )
done
printf 'PASS %s\n' "$case_name"

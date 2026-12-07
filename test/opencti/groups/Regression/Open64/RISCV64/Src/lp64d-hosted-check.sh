#!/bin/sh
# Check a dynamically loaded Open64 DSO in a GCC-built LP64D Linux process.
set -eu
export LC_ALL=C
case_name=${1##*/}
. ./rv64-harness.sh
require_rv64_compiler
require_rv64_execution_tools
gcc=${OPEN64_RV64_GCC:-riscv64-linux-gnu-gcc}
sysroot=${OPEN64_RV64_SYSROOT:-}
target_root="$sysroot/usr/riscv64-linux-gnu"
if ! command -v "$gcc" >/dev/null 2>&1 ||
   [ -z "$sysroot" ] || [ ! -f "$target_root/lib/crti.o" ] ||
   [ ! -f "$target_root/lib/ld-linux-riscv64-lp64d.so.1" ]; then
    printf '%s\n' 'An LP64D GCC toolchain and OPEN64_RV64_SYSROOT are required' >&2
    exit 77
fi
export LD_LIBRARY_PATH="$phase_dir${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}" LD_BIND_NOW=1

mkdir lp64d-hosted
cd lp64d-hosted
cp ../rv64-lp64d-forward.c ../rv64-lp64d-got.c ../rv64-lp64d-tls.c \
   ../rv64-lp64d-atomic-add.c ../rv64-lp64d-atomic-xor.c ../rv64-lp64d-sync-fence.c \
   ../rv64-lp64d-hosted-dso.c ../rv64-lp64d-hosted-main.c .
for stem in forward got tls atomic-add atomic-xor sync-fence; do
    run_stage "$stem-writer.log" "$bin_dir/riscv64_whirl_fixture" "--lp64d-$stem" \
        "$PWD/rv64-lp64d-$stem.c" "$stem.B.pending"
    mv "$stem.B.pending" "$stem.B"
    run_stage "$stem-compile.log" "$driver" -show -O0 -S -g -fno-inline -fPIC -x whirl \
        "-Yb,$phase_dir" -march=rv64gc -mabi=lp64d -CG:compressed=on:link_relax=on \
        -Wb,-tt14:0xffffffff,-tt39:1,-tt41:3,-tt54:3 "$stem.B" -o "$stem.s"
    mv "$stem.t" "$stem.cg.t"
    run_stage "$stem-inspector.log" "$bin_dir/ir_b2a" -st -src "$stem.B" "$stem.T"
    run_stage "$stem-as.log" "${cross}as" -march=rv64gc -mabi=lp64d -mrelax -o "$stem.o" "$stem.s"
    run_stage "$stem-elf.log" "${cross}readelf" -h -A -Wr "$stem.o"
    run_stage "$stem-disassembly.log" "${cross}objdump" -dr "$stem.o"
done
grep -Fq 'return lp64d_external(tag, value, scale);' forward.T
grep -Fq 'return lp64d_got_word;' got.T
grep -Fq 'return lp64d_tls_word;' tls.T
grep -Fq 'FETCH_AND_ADD_I8' atomic-add.T
grep -Fq 'FETCH_AND_XOR_I8' atomic-xor.T
grep -Fq 'SYNCHRONIZE' sync-fence.T
grep -Eq '[[:space:]]06b5352f[[:space:]]+amoadd\.d\.aqrl' atomic-add-disassembly.log
grep -Eq '[[:space:]]26b5352f[[:space:]]+amoxor\.d\.aqrl' atomic-xor-disassembly.log
grep -Eq '[[:space:]]0330000f[[:space:]]+fence' sync-fence-disassembly.log
grep -Eq 'Flags:[[:space:]]+0x5,' forward-elf.log
grep -Eq 'R_RISCV_CALL_PLT[[:space:]].*lp64d_external' forward-elf.log
grep -Fq 'R_RISCV_RELAX' forward-elf.log
grep -Eq '[[:space:]]8082[[:space:]]+ret' forward-disassembly.log
grep -Eq 'R_RISCV_GOT_HI20[[:space:]].*lp64d_got_word' got-elf.log
grep -Eq 'R_RISCV_TLS_GOT_HI20[[:space:]].*lp64d_tls_word' tls-elf.log
grep -Fq 'R_RISCV_PCREL_LO12_I' got-elf.log
grep -Fq 'R_RISCV_PCREL_LO12_I' tls-elf.log
run_stage line-table.log "${cross}readelf" --debug-dump=decodedline forward.o
grep -Eq 'rv64-lp64d-forward.c[[:space:]]+5[[:space:]]' line-table.log
run_stage unwind.log "${cross}readelf" --debug-dump=frames forward.o
grep -Fq 'DW_CFA_offset: r1 (ra) at cfa-' unwind.log

run_stage gcc-version.log "$gcc" --version
set -- "$gcc" "--sysroot=$sysroot" "-B$target_root/lib/" -isystem "$target_root/include" \
    -march=rv64gc -mabi=lp64d
run_stage dso-link.log "$@" -shared -fPIC -g -O2 -fno-optimize-sibling-calls -fasynchronous-unwind-tables \
    -Wl,--relax -o liblp64d-open64.so forward.o got.o tls.o atomic-add.o atomic-xor.o sync-fence.o \
    rv64-lp64d-hosted-dso.c -ldl
run_stage dso-elf.log "${cross}readelf" -d -Wr liblp64d-open64.so
grep -Eq 'R_RISCV_JUMP_SLOT[[:space:]].*lp64d_external' dso-elf.log
grep -Eq 'R_RISCV_TLS_TPREL64[[:space:]].*lp64d_tls_word' dso-elf.log
run_stage dso-disassembly.log "${cross}objdump" -dr --disassemble=lp64d_forward liblp64d-open64.so
grep -Eq '[[:space:]]jal[[:space:]].*<lp64d_external@plt>' dso-disassembly.log
run_stage main-link.log "$@" -O2 -pthread -fasynchronous-unwind-tables -Wl,--export-dynamic \
    -o hosted.elf rv64-lp64d-hosted-main.c -ldl
run_stage main-elf.log "${cross}readelf" -l -d hosted.elf
grep -Fq '/lib/ld-linux-riscv64-lp64d.so.1' main-elf.log
run_stage qemu-version.log "$qemu" --version
run_stage qemu.log timeout -k 2s 20s "$qemu" -L "$target_root" ./hosted.elf
printf 'QEMU exit status: 0\n' >> qemu.log
printf 'PASS %s\n' "$case_name"

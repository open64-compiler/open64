#!/bin/sh
# Compile mapped binary16 expressions and check them with an assembly peer.
set -eu
stem=$1
abi=$2
driver=${OPEN64_RV64_DRIVER:-/opt/open64-rv64/bin/opencc}
phase=${OPEN64_RV64_PHASE_DIR:-/opt/open64-rv64/libexec}
inspector=${OPEN64_RV64_IR_TOOLS:-/opt/open64-rv64/bin}/ir_b2a
cross=${OPEN64_RV64_CROSS_PREFIX:-riscv64-linux-gnu-}
qemu=${OPEN64_QEMU_RISCV64:-qemu-riscv64}
case "$abi" in
    lp64) integer_abi=1 ;;
    lp64d) integer_abi=0 ;;
esac
set --
case "$stem" in
    qemu-scalar-operations-*) start=scalar-operations-start.s ;;
    qemu-half-records-*) start=half-records-start.s ;;
    qemu-volatile-global-*)
        start=volatile-global-start.s
        case "$stem" in
            *-pic-*) set -- -fPIC; high=R_RISCV_GOT_HI20; symbol=observed_half ;;
            *) set -- -fno-pic; high=R_RISCV_PCREL_HI20; symbol='^(observed_half|[.]data)$' ;;
        esac
        ;;
    *) start=indexed-storage-start.s ;;
esac
export LD_LIBRARY_PATH="$phase${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}" LD_BIND_NOW=1

# Keep stage diagnostics visible and retain each artifact for review.
run_stage()
{
    log=$1
    shift
    if ! "$@" > "$log" 2>&1; then
        cat "$log" >&2
        exit 1
    fi
}

# Assembly generation writes a trace whose lowercase suffix may alias the listing.
mv "$stem.T" "$stem.before-cg.T"
status=0
"$driver" -show -O0 -S -fno-inline -x whirl "-Yb,$phase" \
    -march=rv64gc -mabi="$abi" "$@" -Wb,-tt14:0xffffffff,-tt54:3 \
    "$stem.B" -o "$stem.s.pending" > compile.log 2>&1 || status=$?
if [ -f "$stem.t" ]; then
    mv "$stem.t" "$stem.cg.t"
fi
run_stage inspect-after-cg.log "$inspector" -st -src "$stem.B" "$stem.T"
if [ "$status" -ne 0 ]; then
    cat compile.log >&2
    exit "$status"
fi
mv "$stem.s.pending" "$stem.s"
run_stage assemble.log "${cross}as" -march=rv64gc -mabi="$abi" -mno-relax \
    -o "$stem.o" "$stem.s"
run_stage start.log "${cross}as" -march=rv64gc -mabi="$abi" -mno-relax \
    --defsym HALF_LP64="$integer_abi" -o start.o "../$start"
run_stage relocations.log "${cross}readelf" -Wr "$stem.o"
case "$stem" in
    qemu-volatile-global-*)
        # A direct reference may use the section symbol selected by shared
        # layout. Verify that each low record points at its own high record.
        awk -v high="$high" -v symbol="$symbol" '
            $3 == high && $5 ~ symbol { high_sites[$1]++; high_count++ }
            $3 == "R_RISCV_PCREL_LO12_I" && $5 ~ /^[.]tag_/ {
                low_sites[$4]++; low_count++
            }
            END {
                if (high_count != 2 || low_count != 2) exit 1
                for (site in high_sites)
                    if (high_sites[site] != 1 || low_sites[site] != 1) exit 1
            }
        ' relocations.log
        grep -Eq ':- sh .*volatile' "$stem.cg.t"
        grep -Eq ':- lhu .*volatile' "$stem.cg.t"
        # Keep the QEMU parity check independent of compiler runtime helpers.
        set --
        ;;
    qemu-half-records-*)
        # These field loads transport the payload without arithmetic.
        set --
        ;;
    *)
        grep -Fq '__extendhfsf2' relocations.log
        grep -Fq '__truncsfhf2' relocations.log
        case "$abi" in
            lp64) runtime=${OPEN64_RV64_LP64_COMPILER_RT:?set the LLVM LP64 compiler-rt objects directory} ;;
            lp64d) runtime=${OPEN64_RV64_COMPILER_RT:?set the LLVM LP64D compiler-rt objects directory} ;;
        esac
        set -- "$runtime/extendhfsf2.o" "$runtime/truncsfhf2.o"
        ;;
esac
case "$stem" in
    qemu-indexed-*)
        grep -Eq '^[[:space:]]+lhu[[:space:]]' "$stem.s"
        grep -Eq '^[[:space:]]+sh[[:space:]]' "$stem.s"
        for local in initialized temporary; do
            # Check each local through either a direct symbolic operand or
            # the address TN defined by its symbolic frame operation.
            awk -v symbol="sym:$local+" '
                /:- frame_addr/ && index($0, symbol) && match($0, /TN[0-9]+/) {
                    addresses[substr($0, RSTART, RLENGTH)] = 1
                }
                /:- (sh|lhu) / && /volatile/ {
                    split($0, parts, ":- ")
                    split(parts[2], fields, " ")
                    op = fields[1]
                    base = fields[op == "sh" ? 3 : 2]
                    sub(/\(.*/, "", base)
                    if (index($0, symbol)) saw[op] = 1
                    else if (base ~ /^TN[0-9]+$/) references[op, base] = 1
                }
                END {
                    for (base in addresses) {
                        if (references["sh", base]) saw["sh"] = 1
                        if (references["lhu", base]) saw["lhu"] = 1
                    }
                    if (!saw["sh"] || !saw["lhu"]) exit 1
                }
            ' "$stem.cg.t"
        done
        ;;
    qemu-scalar-*)
        for op in fadd.s fsub.s fmul.s fdiv.s flt.s; do
            grep -Fq "$op" "$stem.s"
        done
        ;;
esac
run_stage link.log "${cross}ld" -m elf64lriscv --no-relax -static -e _start \
    -o "$stem.elf" start.o "$stem.o" "$@"
run_stage qemu.log timeout -k 2s 10s "$qemu" "./$stem.elf"
printf '%s\n' 'QEMU exit status: 0' >> qemu.log

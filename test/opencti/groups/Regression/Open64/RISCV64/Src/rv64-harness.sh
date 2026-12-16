# Common native-driver and freestanding RV64 execution helpers.
bin_dir=${OPEN64_RV64_IR_TOOLS:-/opt/open64-rv64/bin}
phase_dir=${OPEN64_RV64_PHASE_DIR:-/opt/open64-rv64/libexec}
driver=${OPEN64_RV64_DRIVER:-/opt/open64-rv64/bin/opencc}
cross=${OPEN64_RV64_CROSS_PREFIX:-riscv64-linux-gnu-}
qemu=${OPEN64_QEMU_RISCV64:-qemu-riscv64}

# Preserve the stage's diagnostics on failure and keep the OpenCTI master stable.
run_stage()
{
    log=$1
    shift
    if ! "$@" > "$log" 2>&1; then
        printf 'Stage failed: %s\n' "$log" >&2
        cat "$log" >&2
        exit 1
    fi
}

# Preserve a backend trace before writing its case-insensitive .T counterpart.
inspect_rv64_whirl()
{
    inspection_stem=$1
    if [ -f "$inspection_stem.t" ]; then
        mv "$inspection_stem.t" "$inspection_stem.cg.t"
    fi
    run_stage "$2" "$bin_dir/ir_b2a" -st -src "$inspection_stem.B" "$inspection_stem.T"
}


# Check that the real driver, backend, writer and inspector are available.
require_rv64_compiler()
{
    for tool in "$driver" "$bin_dir/riscv64_whirl_fixture" "$bin_dir/ir_b2a" "$phase_dir/be"; do
        if [ ! -x "$tool" ]; then
            printf 'Unavailable RV64 tool: %s\n' "$tool" >&2
            exit 77
        fi
    done
}

# Check the tools shared by single- and multiple-object execution tests.
require_rv64_execution_tools()
{
    for tool in "${cross}as" "${cross}ld" "${cross}readelf" "${cross}objdump" "$qemu" timeout; do
        if ! command -v "$tool" >/dev/null 2>&1; then
            printf 'Unavailable RV64 execution tool: %s\n' "$tool" >&2
            exit 77
        fi
    done
}

# Assemble the compiler's output and the separate caller, then inspect and run.
# The caller supplies optional assembler definitions after the artifact stem.
run_rv64_qemu()
{
    qemu_stem=$1
    shift
    require_rv64_execution_tools
    run_stage assembler-version.log "${cross}as" --version
    run_stage assemble-leaf.log "${cross}as" -march=rv64im -mabi=lp64 -mno-relax -o "$qemu_stem.o" "$qemu_stem.s"
    run_stage assemble-start.log "${cross}as" -march=rv64im -mabi=lp64 -mno-relax "$@" -o "$qemu_stem-start.o" "$qemu_stem-start.s"
    run_stage link.log "${cross}ld" -m elf64lriscv --no-relax -static -e _start -o "$qemu_stem.elf" "$qemu_stem-start.o" "$qemu_stem.o"
    run_rv64_executable "$qemu_stem.elf"
}

# Validate an already-linked freestanding ELF against its ISA and ABI.
run_rv64_executable()
{
    executable=$1
    version='[0-9]+p[0-9]+'
    isa_attr="rv64i${version}_m${version}"
    elf_flags='0x0'
    abi=integer
    case "${2:-rv64im}" in
        rv64im)
            profile=RV64IM
            # M includes Zmmul. New assemblers also list it in the attribute.
            isa_attr="${isa_attr}(_zmmul${version})?"
            ;;
        rv64ima) profile=RV64IMA; isa_attr="${isa_attr}_a${version}" ;;
        rv64gc)
            profile=RV64GC
            # Assemblers may list the implied G and M extensions explicitly.
            isa_attr="${isa_attr}_a${version}_f${version}_d${version}_c${version}"
            isa_attr="${isa_attr}(_zicsr${version})?(_zifencei${version})?(_zmmul${version})?"
            elf_flags='0x[45],'
            abi=double-float
            ;;
        *) return 1 ;;
    esac
    run_stage qemu-version.log "$qemu" --version
    run_stage elf.log "${cross}readelf" -h -A -r "$executable"
    run_stage disassembly.log "${cross}objdump" -dr "$executable"
    grep -Eq 'Class:[[:space:]]+ELF64' elf.log
    grep -Eq 'Machine:[[:space:]]+RISC-V' elf.log
    if ! grep -Eq "Flags:[[:space:]]+$elf_flags([[:space:]]|$)" elf.log; then
        printf '%s execution requires %s LP64 ELF flags\n' "$profile" "$abi" >&2
        return 1
    fi
    grep -Eq "Tag_RISCV_arch: \"$isa_attr\"" elf.log
    grep -Fq 'There are no relocations' elf.log
    printf 'timeout -k 2s 10s %s ./%s\n' "$qemu" "$executable" > qemu-command.log
    status=0
    timeout -k 2s 10s "$qemu" "./$executable" > qemu.log 2>&1 || status=$?
    printf 'QEMU exit status: %s\n' "$status" >> qemu.log
    case "$status" in
        124|137) printf 'RV64 QEMU execution timed out\n' >> qemu.log ;;
    esac
    if [ "$status" -ne 0 ]; then
        cat qemu.log >&2
        exit 1
    fi
}

#!/bin/sh
# Check header admission, mapped-image inspection, and native backend loading.
set -eu
export LC_ALL=C

source_root=${OPEN64_SOURCE_ROOT:-/opt/open64-src}
case_name=${1##*/}
read -r check < "$1"
mkdir "${case_name%.case}.whirl"
cd "${case_name%.case}.whirl"

# Preserve the source path recorded in DST and publish only a completed image.
write_leaf_fixture()
{
    cp ../rv64-leaf.c rv64-leaf.c
    "$1" "$PWD/rv64-leaf.c" leaf.B.pending > writer.log 2>&1 || {
        cat writer.log >&2
        exit 1
    }
    mv leaf.B.pending leaf.B
}

case "$check" in
    header)
        "${CXX:-c++}" -std=gnu++98 -D__MIPS_AND_IA64_ELF_H \
            -I"$source_root/osprey/common/com/RISCV64" \
            -I"$source_root/osprey/linux/include" \
            ../whirl-header-probe.cxx -o probe > compile.log 2>&1 || {
                cat compile.log >&2
                exit 1
            }
        ./probe > header.log 2>&1 || { cat header.log >&2; exit 1; }
        ;;
    inspection)
        bin_dir=${OPEN64_RV64_IR_TOOLS:-/opt/open64-rv64/bin}
        for tool in riscv64_whirl_fixture ir_b2a; do
            if [ ! -x "$bin_dir/$tool" ]; then
                printf 'Unavailable RV64 tool: %s\n' "$bin_dir/$tool" >&2
                exit 77
            fi
        done
        write_leaf_fixture "$bin_dir/riscv64_whirl_fixture"
        "$bin_dir/ir_b2a" -st -src leaf.B leaf.T > inspector.log 2>&1 || {
            cat inspector.log >&2
            exit 1
        }
        grep -Fq 'rv64_leaf' leaf.T
        grep -Fq 'RETURN_VAL' leaf.T
        grep -Fq 'return 42UL; /* RV64 source fixture */' leaf.T
        ;;
    backend)
        phase_dir=${OPEN64_RV64_PHASE_DIR:-/opt/open64-rv64/libexec}
        for tool in be be.so cg.so; do
            if [ ! -f "$phase_dir/$tool" ]; then
                printf 'Unavailable RV64 backend artifact: %s\n' "$phase_dir/$tool" >&2
                exit 77
            fi
        done
        LD_LIBRARY_PATH="$phase_dir${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
        export LD_LIBRARY_PATH
        ldd -r "$phase_dir/be" > loader.log 2>&1
        grep -Fq "$phase_dir/be.so" loader.log
        if grep -Eq 'not found|undefined symbol' loader.log; then
            cat loader.log >&2
            exit 1
        fi
        python3 - "$phase_dir" >> loader.log 2>&1 <<'PY'
import ctypes
import os
import sys

phase_dir = sys.argv[1]
mode = os.RTLD_NOW | os.RTLD_GLOBAL
backend = ctypes.CDLL(os.path.join(phase_dir, "be.so"), mode=mode)
machine = backend.Get_Elf_Target_Machine
machine.restype = ctypes.c_uint16
if machine() != 243:
    raise RuntimeError("loaded backend does not identify a RISC-V ELF target")
ctypes.CDLL(os.path.join(phase_dir, "cg.so"), mode=mode)
print("Loaded RV64 be.so and cg.so")
PY
        fixture=${OPEN64_RV64_IR_TOOLS:-/opt/open64-rv64/bin}/riscv64_whirl_fixture
        if [ ! -x "$fixture" ]; then
            printf 'Unavailable RV64 fixture writer: %s\n' "$fixture" >&2
            exit 77
        fi
        write_leaf_fixture "$fixture"
        "$phase_dir/be" -O0 "-PHASE:cpath=$phase_dir" -fB,leaf.B -S rv64-leaf.c \
            > phase.log 2>&1 || {
            cat phase.log >&2
            exit 1
        }
        test -s rv64-leaf.s
        test ! -e rv64-leaf.o
        ;;
    *) exit 1 ;;
esac
printf 'PASS %s\n' "$case_name"

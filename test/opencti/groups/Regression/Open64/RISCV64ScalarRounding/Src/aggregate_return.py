"""Exercise the original C assignment and C++ binding against a separate callee."""
import hashlib
import os
from pathlib import Path
import shutil

from check import assemble, compile_open64, flags, llvm_tool, run


def check_aggregate_return(folder, spec):
    """Preserve upstream inputs and verify both ABI fields in linked QEMU runs."""
    original = Path(os.environ["OPEN64_GCC_RISCV_TESTSUITE"]) / spec["source"]
    assert hashlib.sha256(original.read_bytes()).hexdigest() == spec["sha256"]
    source = Path(shutil.copyfile(original, folder / original.name))
    cxx = source.suffix == ".C"
    abi = "lp64d"
    # Match the frozen campaign's exception-free mapping. RV64 currently
    # diagnoses EH tables, which are independent of record classification.
    dialect = ["-std=gnu++17", "-fno-exceptions"] if cxx else []
    _, whirl = compile_open64(folder, source, abi, extra_flags=dialect, optimization="-O2")
    assert "MCALL" in whirl and "MMLDID" in whirl
    gcc = os.environ["OPEN64_RV64_GCC14"]
    options = flags(abi, optimization="-O2") + ["-fno-pic", "-fno-pie", "-msmall-data-limit=0"]
    run(folder, "gcc", [gcc, *options, *dialect, "-S", source, "-o", "gcc.s"])
    assemble(folder, "gcc", abi)
    peer_source = "aggregate-peer" + source.suffix
    shutil.copyfile("aggregate-peer.c", folder / peer_source)
    # Collect both legacy .ctors and .init_array in the freestanding image.
    (folder / "init.ld").write_text(
        "SECTIONS { .init_array : { init = .; KEEP(*(.ctors .init_array .init_array.*)) } } "
        "INSERT AFTER .text;\n"
    )
    for label in ("open64", "gcc"):
        # The C++ structured binding names its backing object differently
        # in each compiler. Locate the sole 16-byte global by its ELF type.
        names = run(folder, label + "-symbols", [
            llvm_tool("llvm-nm"), "-S", "--defined-only", label + ".o",
        ]).stdout
        objects = [row[3] for row in map(str.split, names.splitlines())
                   if len(row) == 4 and row[2] == "B" and int(row[1], 16) == 16]
        assert len(objects) == 1, names
        peer = label + "-peer"
        run(folder, peer, [
            gcc, *options, '-DRESULT_NAME="' + objects[0] + '"',
            *dialect, "-S", peer_source, "-o", peer + ".s",
        ])
        assemble(folder, peer, abi)
        run(folder, label + "-link", [
            llvm_tool("ld.lld"), "-m", "elf64lriscv", "--no-relax", "-static",
            "-e", "_start", "-T", "init.ld", "-o", label + ".elf", peer + ".o", label + ".o",
        ])
        run(folder, label + "-qemu", [os.environ["OPEN64_QEMU_RISCV64"], label + ".elf"])

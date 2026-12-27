"""Exercise the original C assignment and C++ binding against a separate callee."""
import hashlib
import os
from pathlib import Path
import shutil

from check import assemble, compile_open64, flags, llvm_tool, run


def check_initializer_table(folder, assembly):
    """Validate the sole call-site and its empty landing pad in the RV64 object."""
    # Both LEB forms encode zero identically. Check the assembler directives
    # as well as the binary so a signedness regression remains visible.
    table = assembly.split(".LSDACSB", 1)[1]
    fields = [line.split()[:2] for line in table.splitlines()
              if line.strip().startswith((".uleb128", ".sleb128"))]
    assert len(fields) == 6 and all(row[0] == ".uleb128" for row in fields[:2]), fields
    assert fields[2:] == [[".uleb128", "0"]] * 2 + [[".sleb128", "0"]] * 2, fields
    run(folder, "exception-table", [
        llvm_tool("llvm-objcopy"), "--only-section=.except_table",
        "-O", "binary", "open64.o", "call-site.bin",
    ])
    record = (folder / "call-site.bin").read_bytes()
    # Omitted LPStart, indirect PC-relative sdata4 types, displacement 8, ULEB call
    # sites and a four-byte row. The start and length fit one byte here.
    assert record[:5] == bytes([0xff, 0x9b, 8, 1, 4]), record.hex()
    assert record[5] < 128 and 0 < record[6] < 128, record.hex()
    assert record[7:11] == bytes(4), record.hex()


def check_aggregate_return(folder, spec):
    """Preserve upstream inputs and verify both ABI fields in linked QEMU runs."""
    original = Path(os.environ["OPEN64_GCC_RISCV_TESTSUITE"]) / spec["source"]
    assert hashlib.sha256(original.read_bytes()).hexdigest() == spec["sha256"]
    source = Path(shutil.copyfile(original, folder / original.name))
    cxx = source.suffix == ".C"
    abi = "lp64d"
    dialect = ["-std=gnu++17"] if cxx else []
    assembly, whirl = compile_open64(folder, source, abi, extra_flags=dialect, optimization="-O2")
    if cxx:
        check_initializer_table(folder, assembly)

        # Keep the frozen campaign control separate so both WHIRL images survive.
        control = folder / "no-eh"
        control.mkdir()
        control_source = Path(shutil.copy2(source, control))
        frozen, _ = compile_open64(control, control_source, abi,
                                   extra_flags=[*dialect, "-fno-exceptions"], optimization="-O2")
        assert ".LSDACSB" not in frozen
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

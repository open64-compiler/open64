"""Inspect and execute independently linked RV64 transit frames through OpenCTI."""
import os
from pathlib import Path
import re
import shutil
import sys

# Reuse the normal scalar driver, LLVM assembly, mapped image and log contracts.
sys.path.insert(0, str(Path(os.environ["OPEN64_RV64_EXTREMA_DIR"]) / "Src"))
from check import compile_open64, llvm_tool, run


def inspect_frames(folder, image):
    """Collect frame bytes and decoded rows after each link and before execution."""
    run(folder, image + "-sections", [llvm_tool("llvm-readelf"), "-SWr", image])
    return run(folder, image + "-frames", [
        llvm_tool("llvm-dwarfdump"), "--eh-frame", image,
    ]).stdout


def check_disabled(folder, level):
    """Keep a second mapped image. Compare code bytes independently of CFI."""
    control = folder / "disabled"
    control.mkdir()
    shutil.copy2(folder / "transit.cc", control / "transit.cc")
    asm, _ = compile_open64(control, control / "transit.cc", "lp64d",
                            extra_flags=["-std=gnu++17", "-Wb,-CG:emit_unwind_directives=off"],
                            optimization=level)
    assert ".cfi_" not in asm
    assert "FDE cie=" not in inspect_frames(control, "open64.o")
    for directory in (folder, control):
        run(directory, "text", [
            llvm_tool("llvm-objcopy"), "--dump-section=.text=text.bin",
            "open64.o", "copy.o",
        ])
    code = (folder / "text.bin").read_bytes()
    assert code and code == (control / "text.bin").read_bytes()


def check_transit(folder, level):
    """Test cross-frame transfers with and without relaxation at one CG level."""
    root = Path(os.environ["OPEN64_RV64_EH_SYSROOT"]).resolve()
    lib = root / "usr/lib"
    loader = "/lib/ld-musl-riscv64.so.1"
    libraries = [lib / name for name in ("libc++.so.1", "libc++abi.so.1", "libunwind.so.1")]
    for path in libraries + [root / loader[1:]]:
        if not path.is_file():
            raise RuntimeError(f"Missing RV64 scalar EH runtime {path}")
    for name in ("transit.cc", "peer.cc"):
        shutil.copy2(name, folder / name)
    asm, whirl = compile_open64(folder, folder / "transit.cc", "lp64d",
                                extra_flags=["-std=gnu++17"], optimization=level)
    assert "foreign" in whirl and "after" in whirl
    assert not re.search(r"__cxa_|_Unwind_|\.cfi_(personality|lsda)", asm)
    assert asm.count(".cfi_startproc") == asm.count(".cfi_endproc") == 7
    assert ".cfi_offset 1," in asm and ".cfi_offset 8," in asm
    assert asm.count(".cfi_remember_state") == asm.count(".cfi_restore_state")
    if level in ("-O2", "-O3"):
        assert ".cfi_offset 20," in asm and ".cfi_offset 53," in asm
    frames = inspect_frames(folder, "open64.o")
    assert "Return address column: 1" in frames
    assert frames.count("FDE cie=") == 7
    assert "DW_CFA_offset: X1 " in frames
    assert "DW_CFA_offset: X8 " in frames

    # Verify the caller slot even when expansion split the address and
    # the last store carries only a low displacement or a zero immediate.
    large = asm.split("_Z5largev:", 1)[1].split(".cfi_endproc", 1)[0]
    sizes = re.findall(r"\.cfi_def_cfa 2, ([0-9]+)", large)
    assert any(int(size) >= 5000 for size in sizes)
    assert ".cfi_offset 1, -" in large and ".cfi_offset 8, -" in large
    check_disabled(folder, level)

    # The external C++ ABI peer is built separately. The payload has no
    # runtime headers and the link names every input, including the unwinder.
    run(folder, "peer", [
        llvm_tool("clang++"), "--target=riscv64-linux-musl", "-march=rv64gc",
        "-mabi=lp64d", "-O2", "-fPIC", "-fexceptions", "-nostdinc++",
        "-c", "peer.cc", "-o", "peer.o",
    ])
    for relax in ("relax", "no-relax"):
        elf = relax + ".elf"
        run(folder, relax + "-link", [
            llvm_tool("ld.lld"), "-m", "elf64lriscv", "--eh-frame-hdr", "--" + relax,
            "-pie", "--dynamic-linker", loader, lib / "Scrt1.o", lib / "crti.o",
            "peer.o", "open64.o", *libraries, root / loader[1:], lib / "crtn.o",
            "-o", elf,
        ])
        linked = inspect_frames(folder, elf)
        disassembly = run(folder, relax + "-disassembly", [
            llvm_tool("llvm-objdump"), "--no-show-raw-insn", "-d", elf,
        ]).stdout
        check_call_rows(linked, disassembly)
        run(folder, relax + "-qemu", [os.environ["OPEN64_QEMU_RISCV64"], "-L", root, elf])


def check_call_rows(dump, assembly):
    """Use linked addresses because assembler compression changes PC deltas."""
    spans = {}
    for entry in dump.split("FDE cie=")[1:]:
        bounds = re.search(r"pc=([a-fA-F0-9]+)\.+([a-fA-F0-9]+)", entry)
        start, end = (int(value, 16) for value in bounds.groups())
        assert start < end
        spans[start] = (end, re.findall(r"(?m)^\s*0x([0-9a-f]+): (CFA=.*)$", entry))
    for name in ("cross", "preserved", "floating", "large", "split", "nested"):
        label = re.search(r"(?m)^([0-9a-f]+) <_Z" + str(len(name)) + name + r"v>:", assembly)
        start = int(label[1], 16)
        end, rows = spans[start]
        calls = [int(pc, 16) for pc in re.findall(r"(?m)^\s*([0-9a-f]+):\s+jalr?\s", assembly)
                 if start <= int(pc, 16) < end]
        assert calls, name
        for pc in calls:
            row = [rules for addr, rules in rows if int(addr, 16) <= pc][-1]
            assert "X1=[CFA-" in row and "X8=[CFA-" in row, (name, pc, row)


def main():
    """Leave the enrolled source, compiler logs and ELF evidence beside each case."""
    case = Path(sys.argv[1])
    level = case.read_text().strip()
    assert level in ("-O0", "-O1", "-O2", "-O3")
    folder = Path(case.name + ".artifacts").resolve()
    folder.mkdir()
    check_transit(folder, level)
    print("PASS", case.name)


if __name__ == "__main__":
    main()

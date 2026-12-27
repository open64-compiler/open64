"""Qualify scalar GCC source profiles through Open64's standard driver at -O0 and the Zicbop scheduler at -O2."""
import collections
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys


def run(folder, label, argv, expect_error=False):
    """Retain exact commands and outputs, and reject crashes or wrong exit status."""
    command = [str(arg) for arg in argv]
    result = subprocess.run(command, cwd=folder, capture_output=True, text=True, timeout=75)
    (folder / (label + ".stdout")).write_text(result.stdout)
    (folder / (label + ".stderr")).write_text(result.stderr)
    (folder / (label + ".command.json")).write_text(
        json.dumps({"argv": command, "exit": result.returncode}, indent=2) + "\n")
    assert (result.returncode == 1 if expect_error else result.returncode == 0), (
        label, result.returncode, result.stderr)
    assert not re.search(r"internal compiler error|assertion failure|segmentation fault",
                         result.stderr, re.I), result.stderr
    return result.stdout, result.stderr


def tool(name):
    return Path(os.environ["OPEN64_RV32_LLVM_BIN"]) / name


def check_diagnostics(source, stderr, expectations, compiler):
    """Match every original dg-error location and the compiler-specific semantic text."""
    diagnostics = re.findall(rf"(?m)^.*{re.escape(source)}:(\d+):(?:\d+:)?\s*error:\s*(.*)$", stderr)
    assert len(diagnostics) == len(expectations), (compiler, diagnostics, expectations)
    for expected in expectations:
        assert any(int(line) == expected["line"] and re.search(expected[compiler], text)
                   for line, text in diagnostics), (compiler, expected, diagnostics)


def assemble(folder, label, target, abi):
    """Verify actual machine, XLEN and float ABI in the independently assembled object."""
    width = target[:4]
    run(folder, label + "-as", [tool("clang"), f"--target=riscv{width[2:]}-unknown-linux-gnu",
        "-march=" + target, "-mabi=" + abi, "-mno-relax", "-c", label + ".s", "-o", label + ".o"])
    elf, _ = run(folder, label + "-elf", [tool("llvm-readelf"), "-h", "-A", "-r", label + ".o"])
    assert ("ELF32" if width == "rv32" else "ELF64") in elf and "RISC-V" in elf
    assert ("double-float ABI" in elf) == abi.endswith("d"), elf
    assert not re.search(r"\s__builtin_\w+", elf), elf
    return run(folder, label + "-disassembly", [tool("llvm-objdump"), "-dr", label + ".o"])[0]


def main():
    case = Path(sys.argv[1])
    spec = json.loads(Path("inputs.json").read_text())[case.stem]
    assert case.read_text().strip() == case.stem
    folder = Path(case.name + ".artifacts").resolve()
    folder.mkdir()
    source = Path(spec["source"]) if spec.get("local") else (
        Path(os.environ["OPEN64_SCALAR_PROFILE_TESTSUITE"]) / spec["source"])
    if not spec.get("local"):
        assert hashlib.sha256(source.read_bytes()).hexdigest() == spec["sha256"]
    source = Path(shutil.copyfile(source, folder / source.name))
    target = next(flag.split("=", 1)[1] for flag in spec["options"] if flag.startswith("-march="))
    abi = next(flag.split("=", 1)[1] for flag in spec["options"] if flag.startswith("-mabi="))
    flags = [*spec["options"], spec.get("optimization", "-O0"), "-ffreestanding", "-fno-stack-protector"]
    if spec.get("run_apply") and abi == "ilp32d":
        flags.append("-DHARD_FLOAT")
    gcc = os.environ["OPEN64_RV32_GCC"]
    cc = [os.environ["OPEN64_RV32_DRIVER"], "-clang", "-show", *flags, "-S", "-keep", "-fno-inline",
          "-I" + os.environ["OPEN64_CLANG_RESOURCE_INCLUDE"],
          "-I" + os.environ["OPEN64_GCC_RISCV_COMPAT_INCLUDE"],
          "-Yf," + os.environ["OPEN64_RV32_FRONTEND_DIR"],
          "-Yb," + os.environ["OPEN64_RV32_PHASE_DIR"], "-Wb,-tt14:0xffffffff,-tt54:3"]
    if spec.get("optimization") == "-O2":
        cc.append("-Wb,-tt52:1")
    expected = spec["errors"]
    _, gcc_diag = run(folder, "gcc", [gcc, *flags, "-S", source.name, "-o", "gcc.s"], bool(expected))
    _, cc_diag = run(folder, "open64", [*cc, source, "-o", "open64.s"], bool(expected))
    if expected:
        check_diagnostics(source.name, gcc_diag, expected, "gcc")
        check_diagnostics(source.name, cc_diag, expected, "open64")
        assert not list(folder.glob("*.B")) and not (folder/"open64.s").exists()
    else:
        stem = source.stem
        trace = folder / (stem + ".t")
        # A completed local schedule must issue all three hint kinds.
        if spec.get("optimization") == "-O2":
            for hint in ("prefetch_i", "prefetch_r", "prefetch_w"):
                assert re.search(r"(?m)^Cycle:.*\b" + hint + r"\b", trace.read_text()), hint
        assert "Register Assignment for BB" in trace.read_text()
        trace.rename(folder / (stem + ".cg.t"))
        run(folder, "whirl", [os.environ["OPEN64_RV32_IR_B2A"], "-st", "-src", stem+".B", stem+".T"])
        whirl = (folder/(stem+".T")).read_text()
        if stem.startswith("pr114639") or spec.get("run_apply"):
            assert all(op in whirl for op in ("ALLOCA", "DEALLOCA", "ICALL"))
        for label in ("gcc", "open64"):
            assemble(folder, label, target, abi)
            lines = (folder/(label+".s")).read_text().splitlines()
            opcodes = collections.Counter(line.split()[0] for line in lines if line.split())
            for opcode, count in spec["scans"].items():
                assert opcodes[opcode] == count, (label, opcode, opcodes[opcode], count)
        if spec.get("run_pack") or spec.get("run_apply"):
            peer = "pack-peer.c" if spec.get("run_pack") else "apply-peer.c"
            shutil.copyfile(peer, folder/peer)
            run(folder, "caller", [gcc, *flags, "-fno-builtin", "-S", peer, "-o", "caller.s"])
            assemble(folder, "caller", target, abi)
            for label in ("gcc", "open64"):
                run(folder, label + "-link", [tool("ld.lld"), "-m", "elf32lriscv", "--no-relax",
                    "-static", "-e", "_start", "-o", label+".elf", "caller.o", label+".o"])
                cpu = ["-cpu", "rv32,zbkb=true"] if spec.get("run_pack") else []
                run(folder, label + "-qemu", [os.environ["OPEN64_QEMU_RISCV32"], *cpu, label+".elf"])
    (folder/"coverage.json").write_text(json.dumps({"expected_errors":len(expected),
        "assembly_counts":spec["scans"],"profile":target+"/"+abi}, indent=2)+"\n")
    print("PASS " + case.name)


if __name__ == "__main__":
    main()

"""Qualify GNU scalar operands, dynamic argument forwarding and Zbkb at -O0 and the Zicbop scheduler at -O2."""
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys


def run(folder, label, argv, rejection=None):
    """Retain the invocation, stdout, stderr and exit status."""
    argv = [str(arg) for arg in argv]
    result = subprocess.run(argv, cwd=folder, capture_output=True, text=True)
    (folder / (label + ".stdout")).write_text(result.stdout)
    (folder / (label + ".stderr")).write_text(result.stderr)
    (folder / (label + ".command.json")).write_text(
        json.dumps({"argv": argv, "exit": result.returncode}, indent=2) + "\n")
    if rejection:
        assert result.returncode > 0 and rejection in result.stderr
        assert not re.search(r"INTERNAL ERROR|Assertion failure|Segmentation fault", result.stderr)
    elif result.returncode:
        raise AssertionError(f"{label}: {result.returncode}\n{result.stderr}")
    return result


def tool(name):
    """Use the same LLVM SDK for assembly and independent object inspection."""
    return Path(os.environ["OPEN64_RV64_LLVM_BIN"]) / name


def assemble(folder, label, target, abi):
    """Assemble the emitted program and check the ELF64 ABI and relocations."""
    run(folder, label + "-as", [tool("clang"), "--target=riscv64-unknown-linux-gnu",
                               "-march=" + target, "-mabi=" + abi, "-mno-relax",
                               "-c", label + ".s", "-o", label + ".o"])
    elf = run(folder, label + "-elf", [tool("llvm-readelf"), "-h", "-A", "-r",
                                      label + ".o"]).stdout
    assert "ELF64" in elf and "RISC-V" in elf
    assert ("double-float ABI" in elf) == (abi == "lp64d")
    assert not re.search(r"\s__builtin_\w+", elf)
    return run(folder, label + "-disassembly", [tool("llvm-objdump"), "-dr",
                                                label + ".o"]).stdout


def main():
    """Compile the pinned profile and run only the defined execution probes."""
    case = Path(sys.argv[1])
    assert case.read_text().strip() == case.stem
    spec = json.loads(Path("inputs.json").read_text())[case.stem]
    folder = Path(case.name + ".artifacts").resolve()
    folder.mkdir()
    abi, arch, kind = spec["abi"], spec["arch"], spec["kind"]
    source = Path(spec["source"])
    if "sha256" in spec:
        source = Path(os.environ["OPEN64_GCC_RISCV_TESTSUITE"]) / source
        assert hashlib.sha256(source.read_bytes()).hexdigest() == spec["sha256"]
    source = Path(shutil.copyfile(source, folder / source.name))
    for peer in ("atomic-peer.c", "pack-peer.c", "apply-peer.c", "pic-peer.c"):
        shutil.copyfile(peer, folder / peer)
    flags = [spec.get("optimization", "-O0"), "-march=" + arch, "-mabi=" + abi,
             "-std=gnu89" if kind == "apply-original" else "-std=gnu11",
             "-ffreestanding", "-fno-stack-protector"]
    if kind == "pic":
        flags.append("-fpic")
    if kind == "apply" and abi == "lp64d":
        flags.append("-DHARD_FLOAT")
    if kind == "atomic" and "subword" in source.name:
        flags.append("-DSUBWORD")
    gcc = os.environ["OPEN64_RV64_GCC14"]
    cc = [os.environ["OPEN64_RV64_DRIVER"], "-clang", "-show", *flags, "-S", "-keep",
          "-fno-inline", "-I" + os.environ["OPEN64_RV64_CLANG_RESOURCE_INCLUDE"],
          "-I" + os.environ["OPEN64_GCC_RISCV_COMPAT_INCLUDE"],
          "-I" + os.environ["OPEN64_RV64_LLVM_LIBC_INCLUDE"],
          "-Yf," + os.environ["OPEN64_RV64_FRONTEND_DIR"],
          "-Yb," + os.environ["OPEN64_RV64_PHASE_DIR"], "-Wb,-tt14:0xffffffff,-tt54:3"]
    if spec.get("optimization") == "-O2":
        cc.append("-Wb,-tt52:1")
    build = run(folder, "open64", [*cc, source, "-o", "open64.s"])
    if kind == "atomic":
        # GCC accepts the operand and Open64 diagnoses it as a warning by
        # default. A caller can still request the strict error explicitly.
        assert re.search(r"warning: incompatible pointer to integer conversion", build.stderr)
        strict = folder / "strict"
        strict.mkdir()
        run(strict, "compile", [*cc, "-Wf,-Werror=int-conversion", source, "-o", "strict.s"],
            rejection="error: incompatible pointer to integer conversion")
        assert not (strict / "strict.s").exists() and not list(strict.glob("*.B"))
    stem = source.stem
    trace = folder / (stem + ".t")
    # A completed local schedule must issue all three hint kinds.
    if spec.get("optimization") == "-O2":
        for hint in ("prefetch_i", "prefetch_r", "prefetch_w"):
            assert re.search(r"(?m)^Cycle:.*\b" + hint + r"\b", trace.read_text()), hint
    assert "Register Assignment for BB" in trace.read_text()
    trace.rename(folder / (stem + ".cg.t"))
    run(folder, "whirl", [os.environ["OPEN64_RV64_IR_B2A"], "-st", "-src",
                           stem + ".B", stem + ".T"])
    whirl = (folder / (stem + ".T")).read_text()
    run(folder, "gcc", [gcc, *flags, "-S", source, "-o", "gcc.s"])
    for label in ("open64", "gcc"):
        code = assemble(folder, label, arch, abi)
        if kind == "atomic":
            instructions = ["lr.w", "sc.w"] if "subword" in source.name else ["amoadd.w"]
            assert all(re.search(r"\b" + re.escape(op) + r"\b", code) for op in instructions)
        if kind == "pack":
            assert all(re.search(r"\b" + op + r"\s", code) for op in ("pack", "packh", "packw"))
    if kind == "atomic":
        # The existing generic A-extension implementation is conservative
        # under Ztso as well. Check its actual ordering suffixes independently
        # of GCC's optimized instruction-selection expectations.
        ordering = re.search(r"__ATOMIC_([A-Z_]+)", source.read_text()).group(1)
        lines = (folder / "open64.s").read_text().splitlines()
        ops = [line.split()[0] for line in lines
               if re.match(r"^\s+(?:amoadd\.w|lr\.w|sc\.w)\b", line)]
        word = {
            "RELAXED": ["amoadd.w"], "ACQUIRE": ["amoadd.w.aq"],
            "RELEASE": ["amoadd.w.rl"], "ACQ_REL": ["amoadd.w.aqrl"],
            "SEQ_CST": ["amoadd.w.aqrl"],
        }
        subword = {
            "RELAXED": ["lr.w", "sc.w"], "ACQUIRE": ["lr.w.aq", "sc.w"],
            "RELEASE": ["lr.w", "sc.w.rl"], "ACQ_REL": ["lr.w.aq", "sc.w.rl"],
            "SEQ_CST": ["lr.w.aqrl", "sc.w.rl"],
        }
        assert ops == (subword if "subword" in source.name else word)[ordering]
    if kind == "cache":
        # The original probes contain invalid absolute addresses. Inspect
        # both objects and exact instruction counts without executing them.
        extension = arch.split("_")[-1]
        scans = {"zicbom": {"cbo.clean": 3, "cbo.flush": 3, "cbo.inval": 3},
                 "zicboz": {"cbo.zero": 3},
                 "zicbop": {"prefetch.i": 1, "prefetch.r": 4, "prefetch.w": 4}}
        asm = (folder / "open64.s").read_text()
        for mnemonic, count in scans[extension].items():
            assert len(re.findall(r"(?m)^\s*" + re.escape(mnemonic) + r"\s", asm)) == count
        print("PASS " + case.name)
        return
    if kind.startswith("apply"):
        assert "ALLOCA" in whirl and "DEALLOCA" in whirl and "ICALL" in whirl
        if kind == "apply-original":
            # An arbitrary argument record is intentionally supplied by the
            # upstream compile-only test. The defined peer exercises it.
            print("PASS " + case.name)
            return
    peer = {"atomic": "atomic-peer.c", "pack": "pack-peer.c", "apply": "apply-peer.c", "pic": "pic-peer.c"}[kind]
    run(folder, "caller", [gcc, *flags, "-fno-builtin", "-S", peer, "-o", "caller.s"])
    assemble(folder, "caller", arch, abi)
    for label in ("open64", "gcc"):
        run(folder, label + "-link", [tool("ld.lld"), "-m", "elf64lriscv", "--no-relax",
                                    "-static", "-e", "_start", "-o", label + ".elf",
                                    "caller.o", label + ".o"])
        cpu = ["-cpu", "rv64,zbkb=true"] if kind == "pack" else []
        run(folder, label + "-qemu", [os.environ["OPEN64_QEMU_RISCV64"], *cpu,
                                      label + ".elf"])
    print("PASS " + case.name)


if __name__ == "__main__":
    main()

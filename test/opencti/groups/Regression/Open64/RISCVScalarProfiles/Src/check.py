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
    expected_status = 1 if expect_error else 0
    assert result.returncode == expected_status, (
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
        # GCC points to the opening brace, Clang to the declarator on
        # the preceding line. Require an exact location for each producer.
        location = expected.get(compiler + "_line", expected["line"])
        assert any(int(line) == location and re.search(expected[compiler], text)
                   for line, text in diagnostics), (compiler, expected, diagnostics)


def assemble(folder, label, target, abi, legacy_isa=False):
    """Verify the original object profile and probe base instructions on a separate copy."""
    width = target[:4]
    # GCC emits an explicit I 2.0 attribute for ISA 2.2. Its own assembler
    # accepts this spelling even when LLVM requires I 2.1.
    # Use the reference assembler for vendor attributes LLVM cannot parse.
    vendor = target.partition("_")[2]
    if label == "gcc" and (folder / "interrupt-umode.c").exists():
        # LLVM removed legacy URET. GNU as still accepts GCC's mnemonic.
        assembler = [os.environ["OPEN64_RV32_GCC"]]
    elif vendor in ("xtheadint", "xtheadfmv"):
        assembler = [os.environ["OPEN64_RV32_GCC"]]
        if label == "open64":
            # Assemble the untouched file with the vendor profile below.
            # For the independent GC-only probe, change just its ISA contract:
            # the assembler gives the file directive priority over -march.
            text = (folder / (label + ".s")).read_text()
            base = width + "gc"
            directive = r'(?m)^([ \t]*\.attribute[ \t]+arch,[ \t]*)"' + re.escape(target) + '"'
            base_text, edits = re.subn(directive, r'\g<1>"' + base + '"', text)
            assert edits == 1, target
            probe = label + "-base.s"
            (folder / probe).write_text(base_text)
            run(folder, label + "-base", [tool("clang"), "--target=riscv" + width[2:],
                "-march=" + base, "-mabi=" + abi, "-c", probe,
                "-o", label + "-base.o"])
    elif legacy_isa and label == "gcc":
        assembler = [os.environ["OPEN64_RV32_GCC"], "-misa-spec=2.2"]
    else:
        assembler = [tool("clang"), f"--target=riscv{width[2:]}-unknown-linux-gnu"]
    # The ISA spec selects the source predefines. For I 2.0, LLVM can
    # assemble only the unversioned integer base. Keep the original flags
    # on both compiles and record the assembler profile independently.
    encoding = target
    if label == "open64" and legacy_isa and target.endswith("i2p0"):
        encoding = target[:-3]
    run(folder, label + "-as", [*assembler, "-march=" + encoding, "-mabi=" + abi,
        "-mno-relax", "-c", label + ".s", "-o", label + ".o"])
    elf, _ = run(folder, label + "-elf", [tool("llvm-readelf"), "-h", "-A", "-r", label + ".o"])
    assert ("ELF32" if width == "rv32" else "ELF64") in elf and "RISC-V" in elf
    if vendor in ("xtheadint", "xtheadfmv"):
        assert vendor + "1p0" in elf, elf
    # RVE and ABI_FLEN are orthogonal to XLEN and the compressed flag.
    flags = int(re.search(r"Flags:\s*(0x[0-9a-fA-F]+)", elf).group(1), 16)
    expected_flags = {"d": 4, "e": 8, "f": 2}.get(abi[-1], 0)
    assert flags & 14 == expected_flags, (abi, elf)
    assert not re.search(r"\s__builtin_\w+", elf), elf
    return run(folder, label + "-disassembly", [tool("llvm-objdump"), "-dr", label + ".o"])[0]


def run_scalar_abi(folder, cc, gcc, flags, target, abi):
    """Exercise the unmodified program and both directions of the ABI boundary."""
    bits = target[2:4]
    embedded = abi.endswith("e")
    qemu = os.environ["OPEN64_QEMU_RISCV" + bits]
    # QEMU linux-user takes the E syscall number from t0. Keep the normal
    # Linux a7 encoding outside the test object in a freestanding shim.
    exit_call = "li t0,93" if embedded else "li a7,93"
    (folder / "start.s").write_text(
        ".globl _start\n_start:\n call main\n " + exit_call + "\n ecall\n")
    assemble(folder, "start", target, abi)

    def execute(name, objects):
        """Link freestanding objects under their original ELF ABI and check exit status."""
        run(folder, name + "-link", [tool("ld.lld"), "-m", "elf" + bits + "lriscv",
            "--no-relax", "-static", "-e", "_start", "start.o", *objects, "-o", name+".elf"])
        run(folder, name + "-qemu", [qemu, "./" + name + ".elf"])

    for compiler in ("gcc", "open64"):
        execute(compiler, [compiler + ".o"])
    for part in ("checker", "peer"):
        filename = "abi-" + part + ".c"
        shutil.copyfile(filename, folder / filename)
        for compiler in ("gcc", "open64"):
            label = compiler + "-" + part
            command = [gcc, *flags, "-fno-inline", "-S"] if compiler == "gcc" else cc
            define = [] if embedded else ["-DABI_SINGLE"]
            run(folder, label, [*command, *define, filename, "-o", label + ".s"])
            disassembly = assemble(folder, label, target, abi)
            if embedded:
                # The register bank stops at a5. Include assembly aliases
                # and numeric spellings, while excluding comments and labels.
                text = (folder / (label + ".s")).read_text()
                instructions = "\n".join(line.split("#")[0] for line in text.splitlines()
                                         if line.strip() and not line.lstrip().startswith("."))
                assert not re.search(r"\b(?:x(?:1[6-9]|2\d|3[01])|a[67]|s(?:[2-9]|1[01])|t[3-6])\b",
                                     instructions), label
            elif part == "peer":
                assert re.search(r"\bfadd\.s\b", disassembly), label
                assert not re.search(r"\b(?:fld|fsd|fadd\.d)\b", disassembly), label
    for caller, callee in (("gcc", "open64"), ("open64", "gcc")):
        execute(caller + "-to-" + callee, [caller + "-checker.o", callee + "-peer.o"])


def check_handler_return(folder, label, expected):
    """Check the privilege-specific encoding, including legacy URET on LLVM."""
    codes = {"mret": "30200073", "sret": "10200073", "uret": "00200073"}
    text = (folder / (label + "-disassembly.stdout")).read_text()
    words = re.findall(r"(?m)^\s*[0-9a-f]+:\s+([0-9a-f]{8})\b", text)
    assert [word for word in words if word in codes.values()] == [codes[expected]], text
    assert not re.search(r"\b(?:ret|jr\s+ra|jalr\s+zero,\s*0\(ra\))\b", text), text
    if label == "open64":
        # The O0 frame uses t0 for the old frame pointer. Its value and
        # the link register belong to the interrupted code, even at a leaf.
        asm = (folder / "open64.s").read_text()
        for reg in ("x1", "x5", "x31"):
            saves = re.findall(rf"(?m)^\s*sd\s+{reg},(\d+)\(x2\)", asm)
            loads = re.findall(rf"(?m)^\s*ld\s+{reg},(\d+)\(x2\)", asm)
            assert loads and saves[0] == loads[-1], (reg, saves, loads)


def check_pause(folder, label, mnemonic):
    """Check the actual base-I instruction stream, including unresolved calls."""
    assembly = (folder / (label + ".s")).read_text()
    # Open64 interleaves the source, including the builtin and dg scans.
    assembly = "\n".join(line.partition("#")[0] for line in assembly.splitlines())
    assert assembly.count("0x0100000f") == int(not mnemonic), (label, assembly)
    assert "riscv_pause" not in assembly, (label, assembly)
    # Base I has four-byte instructions. Scan little-endian .text directly:
    # the decoder may call this HINT either PAUSE or FENCE W,0.
    text = label + ".text"
    run(folder, label + "-text", [tool("llvm-objcopy"), "-O", "binary",
        "--only-section=.text", label + ".o", text])
    raw = (folder / text).read_bytes()
    assert raw and len(raw) % 4 == 0, (label, raw.hex())
    words = [int.from_bytes(raw[n:n + 4], "little") for n in range(0, len(raw), 4)]
    assert words.count(0x0100000f) == 1, (label, words)
    # A leaf may return via JALR x0,0(ra), but must never write a link.
    assert all(word & 0x7f not in (0x6f, 0x67) or word == 0x00008067
               for word in words), (label, words)
    undefined, _ = run(folder, label + "-undefined", [tool("llvm-nm"), "-u", label + ".o"])
    assert not undefined.strip(), (label, undefined)
    elf = (folder / (label + "-elf.stdout")).read_text()
    assert "R_RISCV_CALL" not in elf and "R_RISCV_JAL" not in elf, elf


def run_save_restore(folder, label, gcc, flags):
    """Check t0 linkage, the matching return and the caller's s0 at runtime."""
    asm = (folder / (label + ".s")).read_text()
    # Open64 can omit .size. A restore in main must never satisfy f's scan.
    body = asm.split("\nf:", 1)[1].split("\nmain:", 1)[0].split(".size", 1)[0]
    assert not re.search(r"(?m)^\s*sd\s+(?:ra|s0|x1|x8),", body), body
    elf = (folder / (label + "-elf.stdout")).read_text()
    for helper in ("__riscv_save_1", "__riscv_restore_1"):
        assert re.search(r"R_RISCV_CALL(?:_PLT)?\s+\w+\s+" + helper + r"\b", elf), elf
    assert re.search(r"(?m)^\s*call\s+t0,\s*__riscv_save_1\b", body), body
    assert re.search(r"(?m)^\s*tail\s+__riscv_restore_1\b", body), body
    assert not re.search(r"(?m)^\s*(?:addi\s+(?:x8,x2|s0,sp),|mv\s+s0,sp)", body), body
    diagnostics = (folder / (label + ".stderr")).read_text()
    assert not re.search(r"(?i)warning.*(?:save-restore|save_restore)", diagnostics)
    if label == "open64":
        for rule in (r"def_cfa_offset\s+16", r"offset\s+1,\s*-8", r"offset\s+8,\s*-16"):
            assert re.search(r"\.cfi_" + rule + r"\b", body), body
    # Use the same reference runtime for both objects. The original program
    # exits successfully only if f preserves the sentinel across the call.
    run(folder, label + "-link", [gcc, *flags, "-static", label+".o", "-o", label+".elf"])
    run(folder, label + "-qemu", [os.environ["OPEN64_QEMU_RISCV64"], "./"+label+".elf"])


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
    if spec.get("run_save_restore"):
        # The upstream run fixture includes stdlib.h for exit and abort.
        sysroot, _ = run(folder, "sysroot", [gcc, "-print-sysroot"])
        cc.extend(["-isystem", str(Path(sysroot.strip()) / "usr/include")])
    expected = spec["errors"]
    if spec.get("run_scalar_abi"):
        # Retain the macro checks and also require the normal WHIRL/CG path.
        run(folder, "gcc-cpp", [gcc, *flags, "-E", source.name, "-o", "gcc.i"])
        run(folder, "open64-cpp", [*cc, "-E", source, "-o", "open64.i"])
        for label in ("gcc", "open64"):
            assert re.search(r"\bmain\s*\(", (folder / (label + ".i")).read_text())
    _, gcc_diag = run(folder, "gcc", [gcc, *flags, "-S", source.name, "-o", "gcc.s"], bool(expected))
    _, cc_diag = run(folder, "open64", [*cc, source, "-o", "open64.s"], bool(expected))
    if expected:
        check_diagnostics(source.name, gcc_diag, expected, "gcc")
        check_diagnostics(source.name, cc_diag, expected, "open64")
        if case.stem == "interrupt-5":
            # The unknown mode remains a warning alongside the three errors.
            assert re.search(r":20:1: warning: argument to .*interrupt.*machine", gcc_diag), gcc_diag
            assert re.search(r":18:\d+: warning: .*interrupt.*hypervisor", cc_diag), cc_diag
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
        if spec.get("pause_hint"):
            assert len(re.findall(r"(?m)^\s*VINTRINSIC_CALL .*\bRISCV_PAUSE\b", whirl)) == 1, whirl
        for label in ("gcc", "open64"):
            assemble(folder, label, target, abi, "-misa-spec=2.2" in flags)
            if spec.get("run_save_restore"):
                run_save_restore(folder, label, gcc, flags)
            if spec.get("pause_hint"):
                check_pause(folder, label, "zihintpause" in target)
            if "trap_return" in spec:
                check_handler_return(folder, label, spec["trap_return"])
            lines = (folder/(label+".s")).read_text().splitlines()
            opcodes = collections.Counter(line.split()[0] for line in lines if line.split())
            for opcode, count in spec["scans"].items():
                assert opcodes[opcode] == count, (label, opcode, opcodes[opcode], count)
        if spec.get("run_scalar_abi"):
            run_scalar_abi(folder, cc, gcc, flags, target, abi)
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

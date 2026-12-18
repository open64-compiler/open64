"""Qualify scalar rounding builtins at -O0, independently of RVV oracles."""
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys


def run(folder, label, command):
    """Execute one stage and retain its exact arguments, output and exit."""
    args = [str(arg) for arg in command]
    result = subprocess.run(args, cwd=folder, capture_output=True, text=True)
    (folder / (label + ".stdout")).write_text(result.stdout)
    (folder / (label + ".stderr")).write_text(result.stderr)
    (folder / (label + ".command.json")).write_text(
        json.dumps({"argv": args, "exit": result.returncode}, indent=2) + "\n"
    )
    if result.returncode:
        raise AssertionError(f"{label}: {result.returncode}\n{result.stderr}")
    return result


def llvm_tool(name):
    """Resolve an LLVM tool from the same staged SDK as the mapper."""
    return Path(os.environ["OPEN64_RV64_LLVM_BIN"]) / name


def flags(abi):
    """Use scalar RV64GC, the selected ABI and the mandatory -O0 path."""
    return ["-march=rv64gc", "-mabi=" + abi, "-O0", "-std=c99", "-ffreestanding"]


def assemble(folder, label, abi):
    """Assemble and independently inspect the resulting RV64 ELF object."""
    run(folder, label + "-as", [
        llvm_tool("clang"), "--target=riscv64-unknown-linux-gnu",
        "-march=rv64gc", "-mabi=" + abi, "-mno-relax", "-c",
        label + ".s", "-o", label + ".o",
    ])
    elf = run(folder, label + "-elf", [
        llvm_tool("llvm-readelf"), "-h", "-A", "-r", label + ".o",
    ]).stdout
    # Upstream function names contain the builtin spelling as a suffix.
    # Reject a relocation to the reserved builtin symbol itself.
    assert "ELF64" in elf and not re.search(r"\s__builtin_\w+", elf)
    if abi == "lp64d":
        assert "double-float ABI" in elf
    run(folder, label + "-disassembly", [llvm_tool("llvm-objdump"), "-dr", label + ".o"])


def compile_open64(folder, source, abi, extra_flags=()):
    """Follow the normal driver through mapped WHIRL and allocated CG.

    Controls may supply scalar type definitions and Open64 option groups.
    """
    run(folder, "open64", [
        os.environ["OPEN64_RV64_DRIVER"], "-clang", "-show", *flags(abi), *extra_flags,
        "-S", "-keep", "-fno-inline",
        "-I" + os.environ["OPEN64_RV64_CLANG_RESOURCE_INCLUDE"],
        "-I" + os.environ["OPEN64_GCC_RISCV_COMPAT_INCLUDE"],
        "-Yf," + os.environ["OPEN64_RV64_FRONTEND_DIR"],
        "-Yb," + os.environ["OPEN64_RV64_PHASE_DIR"],
        "-Wb,-tt14:0xffffffff,-tt54:3", source, "-o", "open64.s",
    ])
    stem = source.stem
    phase_trace = folder / (stem + ".t")
    assert "Register Assignment for BB" in phase_trace.read_text()
    phase_trace.rename(folder / (stem + ".cg.t"))
    run(folder, "whirl", [
        os.environ["OPEN64_RV64_IR_B2A"], "-st", "-src",
        stem + ".B", stem + ".T",
    ])
    asm = (folder / "open64.s").read_text()
    assert not re.search(r"(?m)^\s*v[a-z0-9]+\.[a-z]+\s", asm)
    assert not re.search(r"(?m)^\s*(?:call|tail)\s+__builtin_", asm)
    assemble(folder, "open64", abi)
    return asm, (folder / (stem + ".T")).read_text()


def check_source(folder, spec):
    """Replay the unmodified scalar source body under a nonvector profile."""
    root = Path(os.environ["OPEN64_GCC_RISCV_TESTSUITE"])
    source = root / spec["source"]
    assert hashlib.sha256(source.read_bytes()).hexdigest() == spec["sha256"]
    shutil.copyfile(source, folder / source.name)
    for name, digest in spec["support"].items():
        support = root / name
        assert hashlib.sha256(support.read_bytes()).hexdigest() == digest
        shutil.copyfile(support, folder / support.name)
    abi = "lp64d"
    run(folder, "gcc", [
        os.environ["OPEN64_RV64_GCC14"], *flags(abi), "-S", source, "-o", "gcc.s",
    ])
    assemble(folder, "gcc", abi)
    asm, whirl = compile_open64(folder, source, abi)
    instruction = re.escape(spec["instruction"])
    mode = re.escape(spec["rounding"])
    assert re.search(rf"(?m)^\s*{instruction}\s+[^#\n]*,\s*{mode}\b", asm)
    assert spec["whirl"] in whirl


def check_runtime(folder, spec, source_dir):
    """Compare all ten spellings against explicit expected scalar values."""
    abi = spec["abi"]
    for name in ("rounding-leaves.c", "rounding-driver.c"):
        shutil.copyfile(source_dir / name, folder / name)
    source = folder / "rounding-leaves.c"
    asm, whirl = compile_open64(folder, source, abi)
    for integer in ("w", "l"):
        for real in ("s", "d"):
            for mode in ("rup", "rdn"):
                assert re.search(rf"(?m)^\s*fcvt\.{integer}\.{real}\s+[^#\n]*,\s*{mode}\b", asm)
    for real in ("s", "d"):
        assert re.search(rf"(?m)^\s*fcvt\.w\.{real}\s+[^#\n]*,\s*dyn\b", asm)
    for integer in ("I4", "I8"):
        for real in ("F4", "F8"):
            assert integer + real + "CEIL" in whirl
            assert integer + real + "FLOOR" in whirl
            if integer == "I4":
                assert integer + real + "CVT" in whirl
    gcc = os.environ["OPEN64_RV64_GCC14"]
    run(folder, "gcc-caller", [
        gcc, *flags(abi), "-fno-pic", "-fno-pie", "-msmall-data-limit=0",
        "-frounding-math", "-S", "rounding-driver.c", "-o", "gcc-caller.s",
    ])
    assemble(folder, "gcc-caller", abi)
    run(folder, "link", [
        llvm_tool("ld.lld"), "-m", "elf64lriscv", "--no-relax", "-static",
        "-e", "_start", "-o", "open64.elf", "gcc-caller.o", "open64.o",
    ])
    qemu = os.environ["OPEN64_QEMU_RISCV64"]
    run(folder, "qemu", [qemu, "open64.elf"])
    if abi == "lp64d":
        # GCC's actual -O0 ceil/floor reference may call its own libm.
        # This standalone reference program is independent of Open64.
        run(folder, "gcc-reference", [
            gcc, *flags(abi), "-frounding-math", "-fno-math-errno",
            "-DREFERENCE_HOSTED", "-static", "rounding-driver.c",
            "rounding-leaves.c", "-lm", "-o", "gcc-reference.elf",
        ])
        run(folder, "qemu-gcc-reference", [qemu, "gcc-reference.elf"])


def check_simplification(folder, options, folded, whirl, intrinsic):
    """Check driver phase ordering and each constant result in mapped WHIRL."""
    commands = [line.split() for line in (folder / "open64.stderr").read_text().splitlines()]
    for phase in ("/mapclang", "/be"):
        command, = [args for args in commands if args and args[0].endswith(phase)]
        observed = [arg for arg in command if arg.startswith("-OPT:")]
        assert observed == options, (phase, observed, options)
    constants = {"below": 0, "above": 1, "negative_below": 0,
                 "negative_above": -1, "tie": -3}
    for suffix, result in constants.items():
        name = "round_constant_" + suffix
        body = re.search(rf"FUNC_ENTRY [^\n]*,{name}>.*?I4RETURN_VAL", whirl, re.S)
        assert body, name
        if folded:
            assert intrinsic not in body[0] and f"I4INTCONST {result} (" in body[0], name
        else:
            assert intrinsic in body[0] and "I4INTCONST" not in body[0], name


def check_ties_away(folder, spec, source_dir):
    """Check constant and dynamic rounding through WHIRL, CG and QEMU against GCC."""
    abi = spec["abi"]
    single = spec["precision"] == "f32"
    define = ["-DTEST_F32=1"] if single else []
    for name in ("iround-leaves.c", "iround-driver.c"):
        shutil.copyfile(source_dir / name, folder / name)
    source = folder / "iround-leaves.c"
    options = spec.get("options", [])
    folded = spec.get("folded", True)
    asm, whirl = compile_open64(folder, source, abi, define + options)
    form = r"fcvt\.w\." + ("s" if single else "d")
    expected = "I4F4NINT" if single else "I4F8IDNINT"
    check_simplification(folder, options, folded, whirl, expected)
    # Four dynamic operands always reach CG. Disabling simplification adds
    # the five literal calls to the same native rounding path.
    conversions = 4 if folded else 9
    assert whirl.count(expected) == conversions
    pattern = rf"(?m)^\s*{form}\s+[^#\n]*,\s*rmm\b"
    assert len(re.findall(pattern, asm)) == conversions
    gcc = os.environ["OPEN64_RV64_GCC14"]
    # GCC selects its native RMM form with the no-math-errno contract.
    # The independent reference and Open64 executable use no target libm.
    ref_flags = [*flags(abi), *define, "-fno-pic", "-fno-pie",
                 "-msmall-data-limit=0", "-fno-stack-protector",
                 "-frounding-math", "-fno-math-errno"]
    run(folder, "gcc-leaves", [
        gcc, *ref_flags, "-S", "iround-leaves.c", "-o", "gcc-leaves.s",
    ])
    assert len(re.findall(pattern, (folder / "gcc-leaves.s").read_text())) >= 4
    run(folder, "gcc-caller", [
        gcc, *ref_flags, "-S", "iround-driver.c", "-o", "gcc-caller.s",
    ])
    assemble(folder, "gcc-leaves", abi)
    assemble(folder, "gcc-caller", abi)
    for label in ("open64", "gcc-leaves"):
        run(folder, label + "-link", [
            llvm_tool("ld.lld"), "-m", "elf64lriscv", "--no-relax", "-static",
            "-e", "_start", "-o", label + ".elf", "gcc-caller.o", label + ".o",
        ])
        run(folder, label + "-qemu", [os.environ["OPEN64_QEMU_RISCV64"], label + ".elf"])


def main():
    """Select the exact pinned corpus case or the per-ABI runtime control."""
    case = Path(sys.argv[1])
    name = case.read_text().strip()
    spec = json.loads(Path("inputs.json").read_text())[name]
    folder = Path(case.name + ".artifacts").resolve()
    folder.mkdir()
    if spec.get("runtime") == "ties-away":
        check_ties_away(folder, spec, Path(".").resolve())
    elif spec.get("runtime"):
        check_runtime(folder, spec, Path(".").resolve())
    else:
        check_source(folder, spec)
    print("PASS", case.name)


if __name__ == "__main__":
    main()

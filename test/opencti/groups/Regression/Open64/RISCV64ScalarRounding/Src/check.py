"""Qualify scalar rounding and constant builtins at -O0 on RV64GC."""
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import struct
import subprocess
import sys


def run(folder, label, command, rejection=None):
    """Retain each command and require success or the requested diagnostic."""
    args = [str(arg) for arg in command]
    result = subprocess.run(args, cwd=folder, capture_output=True, text=True)
    (folder / (label + ".stdout")).write_text(result.stdout)
    (folder / (label + ".stderr")).write_text(result.stderr)
    (folder / (label + ".command.json")).write_text(
        json.dumps({"argv": args, "exit": result.returncode}, indent=2) + "\n"
    )
    if rejection:
        assert result.returncode > 0 and rejection in result.stderr
        assert not re.search("INTERNAL ERROR|Assertion failure|Segmentation fault", result.stderr)
    elif result.returncode:
        raise AssertionError(f"{label}: {result.returncode}\n{result.stderr}")
    return result


def llvm_tool(name):
    """Resolve an LLVM tool from the same staged SDK as the mapper."""
    return Path(os.environ["OPEN64_RV64_LLVM_BIN"]) / name


def flags(abi, hosted=False, optimization="-O0"):
    """Select the scalar RV64GC profile and explicit optimization level.

    Hosted C gives fall-through main its zero result.
    """
    options = ["-march=rv64gc", "-mabi=" + abi, optimization, "-std=c99"]
    if not hosted:
        options.append("-ffreestanding")
    return options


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


def compile_open64(folder, source, abi, extra_flags=(), rejection=None, hosted=False,
                   optimization="-O0"):
    """Follow the normal driver through mapped WHIRL and allocated CG.

    Select hosted semantics only for programs that need the C main contract.
    Use the requested optimization level for both mapping and backend.
    An expected frontend rejection must leave no image or assembly.
    """
    run(folder, "open64", [
        os.environ["OPEN64_RV64_DRIVER"], "-clang", "-show", *flags(abi, hosted, optimization), *extra_flags,
        "-S", "-keep", "-fno-inline",
        "-I" + os.environ["OPEN64_RV64_CLANG_RESOURCE_INCLUDE"],
        "-I" + os.environ["OPEN64_GCC_RISCV_COMPAT_INCLUDE"],
        "-Yf," + os.environ["OPEN64_RV64_FRONTEND_DIR"],
        "-Yb," + os.environ["OPEN64_RV64_PHASE_DIR"],
        "-Wb,-tt14:0xffffffff,-tt54:3", source, "-o", "open64.s",
    ], rejection=rejection)
    if rejection:
        assert not (folder / (source.stem + ".B")).exists()
        assert not (folder / "open64.s").exists()
        return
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


def constant_results(stem):
    """Yield the expected symbol, width and raw IEEE bits for each leaf."""
    if stem == "half-constants":
        for name, bits in (
            ("inf", 0x7c00), ("huge", 0x7c00), ("neg_inf", 0xfc00),
            ("nan", 0x7e00), ("nan_zero", 0x7e00), ("nan_payload", 0x7e01),
            ("snan", 0x7d00), ("snan_zero", 0x7d00), ("snan_payload", 0x7c01),
            ("neg_nan", 0xfe00), ("neg_snan", 0xfc2a), ("local", 0x7c01),
        ):
            yield name + "_value", 16, bits
        return

    for suffix, width, fmt, fraction in (("h", 16, "e", 10), ("s", 32, "f", 23), ("d", 64, "d", 52)):
        if suffix != "h" and stem in ("zfa-fli-5", "zfa-fli-6"):
            continue
        sign = 1 << (width - 1)
        infinity = sign - (1 << fraction)
        quiet = infinity | (1 << (fraction - 1))
        signaling = infinity | (1 << (fraction - 2))
        if stem in ("zfa-fli-7", "zfa-fli-8"):
            patterns = ([quiet, quiet] if stem == "zfa-fli-7" else
                        [signaling, signaling, quiet | 1, infinity | 1, sign | quiet])
            for i, bits in enumerate(patterns, 1):
                yield f"const_{suffix}_{i}", width, bits
        else:
            # Slot 1 is the minimum normal. Slot 29 overflows only in half.
            values = [-1, None, 2**-16, 2**-15, 2**-8, 2**-7, 2**-4, 2**-3,
                      .25, .3125, .375, .4375, .5, .625, .75, .875,
                      1, 1.25, 1.5, 1.75, 2, 2.5, 3, 4, 8, 16, 128, 256, 32768, 65536]
            for i, value in enumerate(values):
                if i == 1:
                    bits = 1 << fraction
                elif width == 16 and i == 29:
                    bits = infinity
                else:
                    bits = int.from_bytes(struct.pack("<" + fmt, value), "little")
                yield f"const_{suffix}_{i:02}", width, bits
            yield f"const_{suffix}_30", width, infinity
            yield f"const_{suffix}_31", width, quiet


def constant_caller(folder, stem, abi):
    """Compare raw returns without quieting NaNs. Exit with the failing index."""
    lines = [".text", ".globl _start", "_start:"]
    if stem == "zfa-fli-zfh":
        # This upstream procedure only writes an automatic volatile object.
        lines.append("call foo_float16")
    else:
        for index, (name, width, bits) in enumerate(constant_results(stem), 1):
            lines.append("call " + name)
            if abi == "lp64d":
                lines.append("fmv.x.d a0, fa0")
                if width < 64:
                    bits -= 1 << width  # all higher bits must be one
            elif width < 64:
                lines += [f"slli a0, a0, {64-width}", f"srli a0, a0, {64-width}"]
            lines += [f"li t0, {bits}", f"li t1, {index}", "bne a0, t0, .Lfail"]
        if stem == "half-constants":
            lines += ["addi sp, sp, -16", "sw zero, 0(sp)", "mv a0, sp",
                      "call store_value", "lwu a0, 0(sp)", "addi sp, sp, 16",
                      "li t0, 0xfe2a", "li t1, 13", "bne a0, t0, .Lfail"]
    lines += ["li t1, 0", ".Lfail:", "mv a0, t1", "li a7, 93", "ecall"]
    (folder / "caller.s").write_text("\n".join(lines) + "\n")
    assemble(folder, "caller", abi)


def check_constants(folder, spec):
    """Check pinned scalar sources, ABI probes or a required frontend rejection."""
    abi = spec["abi"]
    source = Path(spec["source"])
    if "sha256" in spec:
        source = Path(os.environ["OPEN64_GCC_RISCV_TESTSUITE"]) / source
        assert hashlib.sha256(source.read_bytes()).hexdigest() == spec["sha256"]
    shutil.copyfile(source, folder / source.name)
    source = folder / source.name
    if spec.get("rejection"):
        compile_open64(folder, source, abi, rejection="error: RISC-V clang2whirl supports _Float16")
        return
    run(folder, "gcc", [os.environ["OPEN64_RV64_GCC14"], *flags(abi), "-S", source, "-o", "gcc.s"])
    assemble(folder, "gcc", abi)
    options = spec.get("options", [])
    asm, whirl = compile_open64(folder, source, abi, options)
    assert not re.search(r"\bCALL\b.*__builtin_", whirl)
    if options:
        # Verify the real FP operation survived construction-time simplification.
        if source.stem == "zfa-fli-4":
            assert "F4F8CVT" in whirl and "fcvt.s.d" in asm
        else:
            assert "F4NEG" in whirl and "F8NEG" in whirl
            assert "fsgnjn.s" in asm and "fsgnjn.d" in asm
        if abi == "lp64":
            assert "fmv.x.w" in asm
    if source.stem == "zfa-fli-zfh":
        assert whirl.count("U2STID") == 32
        for text in (asm, (folder / "gcc.s").read_text()):
            assert len(re.findall(r"(?m)^\s*sh\s", text)) == 32
    constant_caller(folder, source.stem, abi)
    for label in ("gcc", "open64"):
        objects = ["caller.o", label + ".o"]
        if label == "open64" and source.stem == "zfa-fli-zfh":
            variable = "OPEN64_RV64_LP64_COMPILER_RT" if abi == "lp64" else "OPEN64_RV64_COMPILER_RT"
            objects.append(Path(os.environ[variable]) / "truncdfhf2.o")
        run(folder, label + "-link", [
            llvm_tool("ld.lld"), "-m", "elf64lriscv", "--no-relax", "-static",
            "-e", "_start", "-o", label + ".elf", *objects,
        ])
        run(folder, label + "-qemu", [os.environ["OPEN64_QEMU_RISCV64"], label + ".elf"])


def main():
    """Select the exact pinned corpus case or the per-ABI runtime control."""
    case = Path(sys.argv[1])
    name = case.read_text().strip()
    spec = json.loads(Path("inputs.json").read_text())[name]
    folder = Path(case.name + ".artifacts").resolve()
    folder.mkdir()
    if spec.get("runtime") == "constants" or spec.get("rejection"):
        check_constants(folder, spec)
    elif spec.get("runtime") == "cflow-scope":
        from cflow_scope import check_cflow_scope
        check_cflow_scope(folder, spec)
    elif spec.get("runtime") == "aggregate-return":
        from aggregate_return import check_aggregate_return
        check_aggregate_return(folder, spec)
    elif spec.get("runtime") == "scalar-o1":
        from scalar_o1 import check_scalar_o1
        check_scalar_o1(folder, spec)
    elif spec.get("runtime") == "ties-away":
        check_ties_away(folder, spec, Path(".").resolve())
    elif spec.get("runtime"):
        check_runtime(folder, spec, Path(".").resolve())
    else:
        check_source(folder, spec)
    print("PASS", case.name)


if __name__ == "__main__":
    main()

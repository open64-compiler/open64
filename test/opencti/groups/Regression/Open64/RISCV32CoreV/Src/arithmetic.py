"""Check scalar CORE-V results without using GCC's optimizer as the oracle.

Run the candidate object first. On RV32 QEMU without the extension, substitute
only the custom operations in a separate assembly copy. This exercises actual
register allocation, loads, stores and calling sequences, not native CORE-V
execution. The copy advertises M only for multiply substitutions. The Python
reference computes each observable independently.
"""
import json
import os
import re
import signal
import struct
import subprocess


MASK = (1 << 32) - 1
NORMALIZE = re.compile(r"(add|sub)(u?)(r?)n(r?)")
EXTEND = re.compile(r"ext([bh])([sz])")
PAIRS = [(5, 3), (-5, 3), (0, 1), (64, 0), (63, 1), (0x40000000, 1)]


def normalized(op, a, b, shift):
    """Round once before shifting. A zero shift has no rounding bias."""
    kind, unsigned, rounded, _ = NORMALIZE.fullmatch(op).groups()
    value = a + b if kind == "add" else a - b
    if rounded and shift:
        value += 2 ** (shift - 1)
    value &= MASK
    if not unsigned and value >= 2 ** 31:
        value -= 2 ** 32
    return (value >> shift) & MASK


def probes(kind, source):
    """Yield entry, arguments, observed words and expected bit patterns."""
    if kind in ("mac", "msu"):
        # Read each converted store separately. The signed return sum can overflow.
        calls = re.findall(r"res(\d+)\s*=\s*__builtin_riscv_cv_mac_(\w+)\s*"
                           r"\((-?\d+),\s*(-?\d+),\s*(-?\d+)\)", source)
        assert [c[0] for c in calls] == list("123456")
        names, values = [], []
        for index, op, a, b, acc in calls:
            assert op == kind
            product = int(a) * int(b)
            names.append("res" + index)
            values.append((int(acc) + (product if op == "mac" else -product)) & MASK)
        yield "main", (), names, values
    elif kind == "combined":
        # These independent ABI expectations follow the pinned function definitions.
        for base, prefix in ((0, "add"), (22, "sub")):
            for offset, suffix in enumerate(("n", "rn", "un", "urn")):
                op = prefix + suffix
                index = base + 2 * offset
                for a, b in PAIRS:
                    yield "foo" + str(index), (a, b), "def", [
                        normalized(op, a, b, n) for n in (0, 7, 31)]
                    for shift in (0, 1, 7, 31):
                        yield "foo" + str(index + 1), (a, b, shift), (
                            "d" if index == 0 else "-"), [normalized(op, a, b, shift)]
        for value in (0, 0x7f, 0x80, 0xff, 0x7fff, 0x8000, 0x80ff, 0xffff, MASK):
            for index, (width, signed) in enumerate(((8, True), (8, False),
                                                      (16, True), (16, False)), 12):
                low = (value % (2 ** width)).to_bytes(width // 8, "little")
                result = int.from_bytes(low, "little", signed=signed)
                yield "foo" + str(index), (value,), "-", [result & MASK]
    else:
        assert NORMALIZE.fullmatch(kind)
        for a, b in PAIRS:
            yield "foo", (a, b), "d", [normalized(kind, a, b, 0)]


def harness(cases):
    """Collect RV32 results with a freestanding Linux write, including globals."""
    code = [".text", ".globl _start", "_start:", ".option norelax"]
    globals_used = set()
    size = 0
    for function, args, names, values in cases:
        for index, value in enumerate(args):
            code.append(f"li a{index},{value}")
        code.extend(["call " + function, "la t0,results"])
        for name in names:
            if name != "-":
                globals_used.add(name)
                code.extend(["la t1," + name, "lw a0,0(t1)"])
            code.append(f"sw a0,{size}(t0)")
            size += 4
    code.extend(["li a0,1", "la a1,results", f"li a2,{size}", "li a7,64",
                 "ecall", "li a0,0", "li a7,93", "ecall", ".data", ".balign 4",
                 f"results: .space {size}"])
    for name in sorted(globals_used):
        code.extend([".globl " + name, name + ": .word 0"])
    return "\n".join(code) + "\n"


def substitute(match):
    """Model a single instruction, preserving aliased inputs and tied destinations."""
    op, operands = match.groups()
    fields = [field.strip() for field in operands.split(",")]
    dest, first = fields[:2]
    extension = EXTEND.fullmatch(op)
    if extension:
        shift = 24 if extension[1] == "b" else 16
        right = "srai" if extension[2] == "s" else "srli"
        return f"slli {dest},{first},{shift}\n{right} {dest},{dest},{shift}"
    arithmetic = NORMALIZE.fullmatch(op)
    if not arithmetic and op not in ("mac", "msu"):
        # Other functions in the combined fixture are outside the probe set.
        return match[0]
    assert not set(fields).intersection({"sp", "x2", "zero", "x0"}), fields
    tmp, shift = [f"x{i}" for i in range(31, 24, -1) if f"x{i}" not in fields][:2]
    # Open64 uses numeric register names. Mixing aliases with the scratch
    # selection would make a substitution silently clobber a live input.
    assert all(re.fullmatch(r"x\d+", reg) for reg in fields[:3])
    # Preserve both temporaries across the expansion. For variable shifts
    # the old destination is the left operand, including when rd aliases rs2.
    code = ["addi sp,sp,-16", f"sw {tmp},0(sp)", f"sw {shift},4(sp)"]
    if arithmetic:
        action, unsigned, rounded, variable = arithmetic.groups()
        left, right, count = (dest, first, fields[2]) if variable else fields[1:]
        code.append(f"andi {shift},{count},31" if variable else f"li {shift},{int(count)}")
        code.append(f"{action} {dest},{left},{right}")
        if rounded:
            # Shifting a one left then right also handles a zero shift.
            code.extend([f"li {tmp},1", f"sll {tmp},{tmp},{shift}",
                         f"srli {tmp},{tmp},1", f"add {dest},{dest},{tmp}"])
        code.append(("srl" if unsigned else "sra") + f" {dest},{dest},{shift}")
    else:
        action = "add" if op == "mac" else "sub"
        code.extend([f"mul {tmp},{first},{fields[2]}", f"{action} {dest},{dest},{tmp}"])
    code.extend([f"lw {tmp},0(sp)", f"lw {shift},4(sp)", "addi sp,sp,16"])
    return "\n".join(code)


def verify_arithmetic(folder, kind, options, llvm):
    """Require all expected words. Only SIGILL permits a labeled model replay."""
    cases = list(probes(kind, next(folder.glob("*.c")).read_text()))
    assert cases and all(len(names) == len(values) for _, _, names, values in cases)
    expected = [word for _, _, _, values in cases for word in values]
    (folder / "probe.s").write_text(harness(cases))
    (folder / "vectors.json").write_text(json.dumps(cases, indent=2) + "\n")
    # An in-file arch overrides -march. The original object and probe keep
    # the requested ISA. Only the MAC/MSU model uses a scalar multiply.
    arch, = [flag.partition("=")[2] for flag in options if flag.startswith("-march=")]
    compile_cmd = [llvm / "clang", "--target=riscv32-unknown-linux-gnu", "-mabi=ilp32", "-c"]
    qemu = os.environ["OPEN64_QEMU_RISCV32"]
    for mode in ("original", "model"):
        obj = "open64.o"
        with (folder / (mode + ".log")).open("w") as log:
            if mode == "original":
                subprocess.run([*compile_cmd, "-march=" + arch, "probe.s", "-o", "probe.o"], cwd=folder,
                               check=True, stderr=log)
            else:
                asm = (folder / "open64.s").read_text()
                model = re.sub(r"(?m)^[ \t]*cv\.(\w+)[ \t]+([^#\n]+)", substitute, asm)
                assert model != asm
                model_arch = arch
                if re.search(r"(?m)^\s*mul\s", model):
                    # Add M only to the copy that actually contains the substitute.
                    model_arch = arch.replace("rv32i_", "rv32im_", 1)
                    assert model_arch != arch
                    directive = r'(?m)^([ \t]*\.attribute[ \t]+arch,[ \t]*)"' + re.escape(arch) + '"'
                    model, edits = re.subn(directive, r'\g<1>"' + model_arch + '"', model)
                    assert edits == 1, (arch, edits)
                (folder / "model.s").write_text(model)
                obj = "model.o"
                subprocess.run([*compile_cmd, "-march=" + model_arch, "model.s", "-o", obj], cwd=folder,
                               check=True, stderr=log)
            subprocess.run([llvm / "ld.lld", "-m", "elf32lriscv", "--no-relax",
                            "probe.o", obj, "-o", mode], cwd=folder, check=True, stderr=log)
            result = subprocess.run([qemu, "-cpu", "rv32", "./" + mode], cwd=folder,
                                    stdout=subprocess.PIPE, stderr=log, timeout=5)
            print("QEMU exit", result.returncode, file=log)
        (folder / (mode + ".stdout")).write_bytes(result.stdout)
        if mode == "original" and result.returncode == -signal.SIGILL:
            continue
        assert result.returncode == 0, (mode, result.returncode)
        actual = list(struct.unpack(f"<{len(expected)}I", result.stdout))
        (folder / "arithmetic.json").write_text(json.dumps(
            {"mode": mode, "words": len(actual), "actual": actual, "expected": expected}, indent=2) + "\n")
        assert actual == expected, (mode, [(i, a, b) for i, (a, b) in
                                           enumerate(zip(actual, expected)) if a != b][:8])
        return

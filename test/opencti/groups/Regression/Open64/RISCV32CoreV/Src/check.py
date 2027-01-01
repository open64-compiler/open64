"""Compare RV32 scalar CORE-V assembly and diagnostics against pinned GCC test contracts."""
import collections
import hashlib
import json
import os
from pathlib import Path
import re
import subprocess
import sys


DIRECTIVE = re.compile(r'dg-(error|warning)\s+"((?:\\.|[^"\\])*)"')
INSTRUCTION = re.compile(r"^\s*(cv\.\w+)\s+([^#\n]+)", re.MULTILINE)


def run(folder, name, command):
    """Retain the actual command, diagnostics and exit status."""
    result = subprocess.run(command, cwd=folder, capture_output=True, text=True)
    (folder / (name + ".stdout")).write_text(result.stdout)
    (folder / (name + ".stderr")).write_text(result.stderr)
    (folder / (name + ".command.json")).write_text(
        json.dumps({"argv": [str(arg) for arg in command], "exit": result.returncode}, indent=2)
        + "\n"
    )
    return result


def signature(path):
    """Compare instruction forms and immediates independently of register allocation."""
    forms = collections.Counter()
    for mnemonic, operands in INSTRUCTION.findall(path.read_text()):
        fields = [operand.strip() for operand in operands.split(",")]
        # All scalar CORE-V immediate forms in these fixtures take an
        # unsigned final operand, except the event-load displacement.
        operand = fields[-1]
        if mnemonic == "cv.elw":
            address = re.fullmatch(r"(-?\d+)\(\s*\w+\s*\)", operand)
            assert address, operand
            operand = address[1]
        immediate = operand if re.fullmatch(r"-?\d+", operand) else None
        forms[mnemonic, immediate] += 1
    return forms


def active_scans(data, level):
    """Decode only the scalar fixture's counted forms and no-opts selectors.

    The pinned input uses register alternatives and an optional trailing decimal
    immediate. Compare those fields independently of ABI versus numeric names.
    Reject unknown selectors rather than silently dropping coverage.
    """
    counts = collections.Counter()
    excluded = set()
    for line in data.decode().splitlines():
        if "dg-final" not in line:
            continue
        scan = re.search(r'scan-assembler-times "([^"]+)" (\d+)(.*)', line)
        assert scan, line
        pattern, count, selector = scan.groups()
        # Separate mnemonic-only scans from immediate forms. Reject selectors
        # outside this small grammar instead of treating them as unconditional.
        mnemonic, tab, operands = pattern.partition(r"\t")
        opcode = mnemonic.replace(chr(92), "")
        assert tab and re.fullmatch(r"cv\.\w+", opcode), line
        immediate = re.search(r",(\d+)$", operands)
        assert not operands or immediate, line
        key = (opcode, immediate[1] if immediate else None)
        disabled = re.findall(r'no-opts "([^"]+)"', selector)
        rest = re.sub(r'no-opts "[^"]+"', "", selector)
        assert re.sub(r"[{}*/\s]", "", rest) == ("target" if disabled else ""), line
        assert key not in counts and key not in excluded, key
        if level in disabled:
            excluded.add(key)
        else:
            counts[key] = int(count)
    return counts, excluded


def verify_forms(data, level, reference, output, warnings, arithmetic):
    """Enforce active scans on both outputs and retain the O0 selection gate.

    Only manifest entries with a separate value oracle may vary selection at
    optimized levels. Other inputs retain the existing nonempty comparison.
    """
    if arithmetic:
        counts, excluded = active_scans(data, level)
        if counts:
            for compiler, actual in (("gcc", reference), ("open64", output)):
                active = collections.Counter({k: v for k, v in actual.items() if k not in excluded})
                assert active == counts, (compiler, counts - active, active - counts)
        else:
            # In conversion-only fixtures the successful compilation and
            # pinned conversion diagnostics carry the contract, even when
            # constant folding leaves an empty instruction signature.
            assert warnings and all(item[1] == "warning" for item in warnings)
            assert not excluded and arithmetic != "combined", "missing positive scan"
        if level != "-O0":
            return
    assert reference and output == reference, {
        "missing": reference - output, "extra": output - reference
    }


def verify_event_loads(assembly, functions):
    """Check per-function event counts, single evaluation, and memory order."""
    labels = "|".join(re.escape(function) for function in functions)
    for function, expected in functions.items():
        name = re.escape(function)
        body = re.search(
            rf"(?ms)^{name}:[^\n]*\n(.*?)(?=^(?:{labels}):|\Z)", assembly)
        assert body, function
        matches = list(INSTRUCTION.finditer(body[1]))
        events = [match.start() for match in matches if match[1] == "cv.elw"]
        assert len(events) == expected, (function, events)
        if function == "conditional":
            assert re.search(r"(?m)^\s*b(?:eq|ne|lt|ge)\w*\s+", body[1][:events[0]])
        if function == "address_once":
            assert len(re.findall(r"(?m)^\s*(?:call|jal)\s+[^\n]*next_event_address", body[1])) == 1
        if function == "word_indexed":
            assert re.search(r"(?m)^\s*slli\s+[^\n]*,\s*2\b", body[1][:events[0]])
        if function == "ordered":
            stores = list(re.finditer(r"(?m)^\s*sw\s+[^\n]*,\s*0\((?!sp\)|s0\)|x2\)|x8\))\w+\)", body[1]))
            assert len(stores) == 2 and stores[0].start() < events[0] < stores[1].start()


def match_diagnostics(source, stderr, expectations, clang, conversion_destination=None):
    """Match source-line diagnostics, including exact constant-conversion values.

    Clang and GCC spell conversion warnings differently. The pinned source
    supplies the original and converted values and types. A fixture may
    document a different Clang destination type when the builtin declaration
    differs from the GCC diagnostic.
    """
    stderr = stderr.replace("‘", "'").replace("’", "'")
    for line, level, expected in expectations:
        variants = [expected]
        if clang and expected == "implicit declaration of function":
            variants.append(r"unknown builtin|undeclared function")
        if clang and expected == "overflow in conversion":
            variants.append(r"implicit conversion.*changes value")
        if clang and level == "warning":
            conversion = re.fullmatch(
                r"(?:unsigned conversion|overflow in conversion) from '([^']+)' to '([^']+)' "
                r"changes value from '(-?\d+)' to '(-?\d+)'",
                expected.replace(r"\'", "'"),
            )
            if conversion:
                source_type, destination, original, converted = conversion.groups()
                # GCC spells this type long long int in its diagnostic.
                if source_type == "long long int":
                    source_type = "long long"
                destination = conversion_destination or destination
                message = (f"implicit conversion from '{source_type}' to '{destination}' "
                           f"changes value from {original} to {converted}")
                variants = [r"^" + re.escape(message) + r"(?=\s*(?:\[|$))"]
        expression = rf"^.*{re.escape(source)}:{line}:(?:\d+:)?\s*{level}:\s*(.*)$"
        messages = re.findall(expression, stderr, re.MULTILINE)
        if not any(re.search(pattern, message) for pattern in variants for message in messages):
            raise AssertionError(f"{source}:{line}: missing {level} matching {variants}")


def main():
    """Verify pinned source, diagnostics, CG artifacts and enrolled value probes."""
    if not __debug__:
        raise RuntimeError("OpenCTI requires Python assertions enabled")
    case = Path(sys.argv[1])
    name = case.read_text().strip()
    profiles = json.loads(Path("inputs.json").read_text())
    spec = profiles[case.stem] if case.stem in profiles else profiles[name]
    source_dir = Path(".") if spec.get("local") else Path(os.environ["OPEN64_CORE_V_TESTSUITE"])
    data = (source_dir / name).read_bytes()
    assert hashlib.sha256(data).hexdigest() == spec["sha256"], name
    expectations = [
        (line, *match.groups())
        for line, text in enumerate(data.decode().splitlines(), 1)
        for match in DIRECTIVE.finditer(text)
    ]
    driver_diagnostics = spec.get("rejection", {})
    expects_errors = bool(driver_diagnostics) or any(level == "error" for _, level, _ in expectations)
    folder = Path(case.name + ".artifacts").resolve()
    folder.mkdir()
    source = folder / name
    source.write_bytes(data)
    stem = source.stem
    phase = Path(os.environ["OPEN64_RV32_PHASE_DIR"])
    llvm = Path(os.environ["OPEN64_RV32_LLVM_BIN"])
    # Select one shared optimization level for both invocations. Keep the
    # existing default for normal enrollment and record it in the commands.
    level = os.environ.get("OPEN64_CORE_V_OPT", "-O0")
    if level not in ("-O0", "-O1", "-O2", "-O3"):
        raise ValueError(level)
    flags = [*spec["options"], level, "-ffreestanding", *spec.get("extra_flags", [])]
    gcc = run(folder, "gcc", [os.environ["OPEN64_RV32_GCC"], *flags, "-S", name, "-o", "gcc.s"])
    candidate = run(folder, "open64", [
        os.environ["OPEN64_RV32_DRIVER"], "-clang", "-show", *flags, "-S", "-keep",
        "-fno-inline", "-I" + os.environ["OPEN64_CLANG_RESOURCE_INCLUDE"],
        "-Yf," + os.environ["OPEN64_RV32_FRONTEND_DIR"], "-Yb," + str(phase),
        "-Wb,-tt14:0xffffffff,-tt54:3", source, "-o", "open64.s",
    ])
    for result, compiler in ((gcc, "gcc"), (candidate, "open64")):
        assert (result.returncode != 0) == expects_errors, (compiler, result.stderr)
        match_diagnostics(name, result.stderr, expectations, compiler == "open64",
                          spec.get("clang_conversion_destination"))
        if driver_diagnostics:
            assert re.search(driver_diagnostics[compiler], result.stderr), result.stderr
    if expects_errors:
        assert not (folder / (stem + ".B")).exists()
    else:
        reference = signature(folder / "gcc.s")
        output = signature(folder / "open64.s")
        arithmetic = spec.get("arithmetic")
        verify_forms(data, level, reference, output, expectations, arithmetic)
        event_functions = spec.get("event_functions")
        if event_functions:
            for compiler in ("gcc", "open64"):
                verify_event_loads((folder / (compiler + ".s")).read_text(), event_functions)
        phase_trace = folder / (stem + ".t")
        machine_trace = phase_trace.read_text()
        assert "Register Assignment for BB" in machine_trace
        if event_functions:
            event_ops = re.findall(r"(?m)^.*:- cv_elw [^;\n]*;([^\n]*)", machine_trace)
            assert len(event_ops) >= sum(event_functions.values())
            assert all("volatile" in flags and "side_effects" in flags for flags in event_ops)
        phase_trace.rename(folder / (stem + ".cg.t"))
        whirl = run(folder, "whirl", [os.environ["OPEN64_RV32_IR_B2A"], "-st", "-src",
                                     stem + ".B", stem + ".T"])
        assert whirl.returncode == 0, whirl.stderr
        trace = (folder / (stem + ".T")).read_text()
        assert "RISCV_CV_" in trace
        if event_functions:
            parameters = re.findall(
                r"(?m)^\s*U4PARM (\d+)[^\n]*\n\s*(?:U4|V)INTRINSIC_CALL.*RISCV_CV_ELW>", trace)
            assert len(parameters) == sum(event_functions.values())
            # The printer shows by_value when both flags are present.
            assert all(int(flags) & 0x100 for flags in parameters)
        for compiler in ("gcc", "open64"):
            assembled = run(folder, compiler + "-as", [
                llvm / "clang", "--target=riscv32-unknown-linux-gnu", *spec["options"],
                "-mno-relax", "-c", compiler + ".s", "-o", compiler + ".o",
            ])
            assert assembled.returncode == 0, assembled.stderr
            elf = run(folder, compiler + "-elf",
                      [llvm / "llvm-readelf", "-h", "-A", "-r", compiler + ".o"])
            assert elf.returncode == 0 and "ELF32" in elf.stdout
            assert "__open64_corev_" not in elf.stdout and "__builtin_riscv_cv_" not in elf.stdout
            extension = spec["options"][0].partition("_")[2]
            assert extension + "1p0" in elf.stdout
            disassembly = run(folder, compiler + "-disassembly",
                              [llvm / "llvm-objdump", "-dr", compiler + ".o"])
            assert disassembly.returncode == 0, disassembly.stderr
            forms = reference if compiler == "gcc" else output
            # A folded warning fixture may have no custom op. Every retained
            # CORE-V instruction must still survive assembly and disassembly.
            if arithmetic:
                expected = collections.Counter()
                for (opcode, _), count in forms.items():
                    expected[opcode] += count
                actual = collections.Counter(re.findall(
                    r"(?m)^\s*[a-f0-9]+:\s+[a-f0-9]+\s+(cv\.\w+)\s+", disassembly.stdout))
                assert expected == actual, (compiler, expected - actual, actual - expected)
                assert not re.search(r"R_RISCV_CALL|\b(?:call|tail)\s+", disassembly.stdout), compiler
            else:
                assert "cv." in disassembly.stdout, compiler
            if event_functions:
                assert disassembly.stdout.count("cv.elw") == sum(event_functions.values())
        if arithmetic:
            from arithmetic import verify_arithmetic
            verify_arithmetic(folder, arithmetic, spec["options"], llvm)
        (folder / "assembly-counts.json").write_text(json.dumps(
            {f"{op} {immediate or ''}".strip(): count for (op, immediate), count in output.items()},
            indent=2, sort_keys=True) + "\n")
    (folder / "diagnostic-coverage.json").write_text(json.dumps(
        {"expected_errors": sum(level == "error" for _, level, _ in expectations),
         "expected_warnings": sum(level == "warning" for _, level, _ in expectations)},
        indent=2) + "\n")
    print("PASS", case.name)


if __name__ == "__main__":
    main()

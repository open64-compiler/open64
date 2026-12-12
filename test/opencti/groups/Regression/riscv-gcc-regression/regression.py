#!/usr/bin/env python3
"""Import and screen GCC RISC-V sources with the Open64 RV64 OpenCTI group."""

import argparse
from collections import Counter
from concurrent.futures import ThreadPoolExecutor
import csv
import hashlib
import json
import os
from pathlib import Path, PurePosixPath
import re
import resource
import shlex
import shutil
import subprocess
import sys
import tarfile

GROUP = Path(__file__).resolve().parent
RELEASE = "gcc-14.3.0"
DIGEST = "e0dc77297625631ac8e50fa92fffefe899a4eb702592da5c32ef04e2293aca3a"
GCC = GROUP / "upstream" / RELEASE / "gcc"
TESTSUITE = GCC / "testsuite"
SUITES = ("gcc.target/riscv", "g++.target/riscv", "gcc.dg/vect/costmodel/riscv")
IMPORT_ONLY = ("gfortran.target/riscv",)
LICENSES = {"COPYING", "COPYING.LIB", "COPYING3", "COPYING3.LIB", "COPYING.RUNTIME"}
DEPENDENCIES = {"pr90263.c", "pr117506.c"}
CXX = {".C", ".cc", ".cpp", ".cxx"}
UNIT = Path("Regression/riscv-gcc-regression")
OBJECT_GATE = "RV64 driver does not produce object files from compiler input; use -S"
PROJECTED_ARCHES = {"rv64gc", "rv64gcv"}
ZIHINTNTL_ARCHES = {"rv64gc_zihintntl", "rv64gc_zihintntl1p0"}
SCREEN_ABI = "lp64d"
EXPECTED_ERRORS = {
    "gcc.target/riscv/target-attr-bad-04.c": (6, "'target' attribute requires a string"),
}
XLEN_SELECTOR = re.compile(r"^\s*\{\s*target\s+(?:\{\s*(rv32|rv64)\s*\}|(rv32|rv64))\s*\}")
SKIP_O0 = re.compile(r'\bdg-skip-if\s+"[^"]*"\s*\{\s*\*-\*-\*\s*\}\s*'
                     r'\{[^}]*"-O0"[^}]*\}\s*(?:\{\s*""\s*\}\s*)?$')
FRONTEND_TOOLS = (
    "CTI_HOME", "OPEN64_RV64_CLANG_FRONTEND", "OPEN64_RV64_SYSROOT", "OPEN64_CLANG_RESOURCE_DIR",
)
COMPILE_TOOLS = ("OPEN64_RV64_DRIVER", "OPEN64_RV64_PHASE_DIR", "OPEN64_RV64_IR_TOOLS")


def import_suite(archive):
    """Check the pinned archive and retain test sources, test support, and licenses."""
    digest = hashlib.sha256()
    with archive.open("rb") as source:
        for block in iter(lambda: source.read(1024 * 1024), b""):
            digest.update(block)
    if digest.hexdigest() != DIGEST:
        raise ValueError(f"SHA-256 mismatch for {archive}")
    suite_prefixes = [f"{RELEASE}/gcc/testsuite/{suite}/" for suite in SUITES + IMPORT_ONLY]
    support_dirs = {f"{RELEASE}/gcc/testsuite/gcc.dg/{suffix}" for suffix in ("vect", "vect/costmodel")}
    with tarfile.open(archive, "r|xz") as package:
        for entry in package:
            parts = PurePosixPath(entry.name).parts
            if not parts:
                continue
            member = "/".join(parts)
            selected = (
                any(member.startswith(prefix) for prefix in suite_prefixes)
                or (len(parts) == 2 and parts[0] == RELEASE and parts[1] in LICENSES)
                or (parts[:-1] == (RELEASE, "gcc", "testsuite", "gcc.dg")
                    and parts[-1] in DEPENDENCIES)
                or ("/".join(parts[:-1]) in support_dirs and parts[-1].endswith(".h"))
            )
            if not selected or entry.isdir():
                continue
            if not entry.isfile() or ".." in parts:
                raise ValueError(f"Unexpected archive entry: {entry.name}")
            target = GROUP.joinpath("upstream", *parts)
            target.parent.mkdir(parents=True, exist_ok=True)
            with package.extractfile(entry) as source, target.open("wb") as output:
                shutil.copyfileobj(source, output)


def describe_source(source, project_targets=False, *, default_optimization=None):
    """Record the options and requirements outside this compile screen.

    Resolve simple XLEN alternatives for RV64. Preserve the historical handling
    of conditional options for an explicitly projected run. A campaign can
    supply its default optimization while explicit fixture options still win.
    """
    relative = source.relative_to(TESTSUITE)
    content = source.read_text(errors="replace")
    directives = re.findall(r"\{\s*(dg-[^\n]*?)\s*\}(?=\s*\*/|\s*\n)", content)
    option_lines = re.findall(r'\bdg-(?:additional-)?options\s+"((?:\\.|[^"\\])*)"([^\n]*)',
                              content)
    vector = "rvv" in relative.parts or relative.parts[:3] == ("gcc.dg", "vect", "costmodel")
    march = "rv64gcv" if vector else "rv64gc"
    supported_arches = (PROJECTED_ARCHES if project_targets else
                       PROJECTED_ARCHES | ZIHINTNTL_ARCHES | {"rv64imafdc", "rv64gzk"})
    abi = SCREEN_ABI
    code_model = None
    optimize = default_optimization or None
    frontend = []
    omitted = []
    targets = []
    alignment = None
    tune_options = []
    tags = []
    if re.search(r"\bdg-(?:error|bogus-error)\b", content):
        tags.append("gcc-diagnostic")
    if re.search(r"\bdg-(?:skip-if|require-|xfail|add-options)", content):
        tags.append("gcc-conditions")
    action = re.search(r"\bdg-do\s+(\w+)", content)
    action = action.group(1) if action else "default"
    if action in {"run", "link", "preprocess"}:
        tags.append(f"{action}-projected-to-compile")
    for options, tail in option_lines:
        if re.search(r"\b(?:target|xfail)\b", tail):
            tags.append("conditional-options")
            selector = XLEN_SELECTOR.match(tail)
            if project_targets or not selector or (selector[1] or selector[2]) != "rv64":
                omitted.append(options)
                continue
        try:
            words = shlex.split(options)
        except ValueError:
            omitted.append(options)
            continue
        for option in words:
            if option in {"-O0", "-O1", "-O2", "-O3"}:
                optimize = option
            elif not project_targets and option in {"-O", "-Og", "-Os", "-Oz", "-Ofast"}:
                optimize = "-O1" if option == "-O" else option
            elif option.startswith("-march="):
                targets.append(option)
                requested_march = option.split("=", 1)[1]
                if requested_march in supported_arches:
                    march = requested_march
            elif option.startswith("-mabi="):
                targets.append(option)
            elif option == "-mcmodel=medlow" and not project_targets:
                code_model = option
            elif option in {"-mstrict-align", "-mno-strict-align"}:
                alignment = option
                if project_targets:
                    omitted.append(option)
            elif option.startswith(("-mcpu=", "-mtune=")):
                tune_options.append(option)
                omitted.append(option)
            elif (option.startswith(("-D", "-U", "-std=")) and len(option) > 2
                  or option in {"-ansi", "-ffreestanding", "-fno-builtin",
                                "-fsigned-char", "-funsigned-char",
                                "-fcommon", "-fno-common"}):
                frontend.append(option)
            elif not project_targets and option in {"-fpic", "-fPIC", "-fno-pic", "-fno-PIC",
                                                     "-misa-spec=2.2", "-misa-spec=20191213"}:
                frontend.append(option)
            else:
                omitted.append(option)
    if optimize is None:
        # Explicit scalar profiles can appear in the RVV directory.
        optimize = "-O3" if vector and march not in {"rv64imafdc", "rv64gzk"} else "-O0"
    required_march = next((flag for flag in reversed(targets) if flag.startswith("-march=")),
                          f"-march={march}")
    required_abi = next((flag for flag in reversed(targets) if flag.startswith("-mabi=")),
                        f"-mabi={SCREEN_ABI}")
    if not project_targets and march != "rv64gcv" and required_abi == "-mabi=lp64":
        abi = "lp64"
    if any(flag not in {f"-march={march}", f"-mabi={abi}"} for flag in targets):
        tags.append("target-profile-changed")
    if omitted:
        tags.append("options-omitted")
    exclusions = []
    if required_march != f"-march={march}":
        exclusions.append(f"{required_march} is outside the supported RV64 compile profiles")
    if required_abi != f"-mabi={abi}":
        exclusions.append(f"{required_abi} is outside the {march} compile profile")
    if not project_targets:
        if re.search(r"\b__RTL\s*\(", content):
            exclusions.append("requires GCC RTL input")
        if optimize == "-O0" and any(SKIP_O0.search(directive) for directive in directives):
            exclusions.append("upstream unconditionally skips -O0")
        if optimize in {"-Og", "-Os", "-Oz", "-Ofast"}:
            exclusions.append(f"{optimize} is outside the supported optimization profiles")
        unsupported_tune = next((flag for flag in tune_options
                                 if not flag.endswith("=generic")), None)
        if unsupported_tune:
            exclusions.append(f"{unsupported_tune} is outside the generic CPU and tuning profile")
        if "-mrvv-vector-bits=zvl" in omitted:
            exclusions.append("-mrvv-vector-bits=zvl requires a fixed RVV vector length")
    return dict(source=str(relative), action=action, directives=directives,
                original_targets=targets, frontend_options=frontend, omitted_options=omitted,
                tags=sorted(set(tags)), march=march, abi=abi, code_model=code_model,
                optimization=optimize,
                coverage="frontend-whirl" if march in ZIHINTNTL_ARCHES else "compile",
                screen_exclusions=exclusions, scalar_alignment=None if project_targets else alignment)


def compile_step(directory, label, command):
    """Capture command, combined diagnostics, and exit status for one isolated stage."""
    with (directory / f"{label}.log").open("w") as log:
        print("$", shlex.join(str(arg) for arg in command), file=log, flush=True)
        try:
            status = subprocess.run(command, cwd=directory, stdout=log, stderr=subprocess.STDOUT,
                                    timeout=45, check=False).returncode
        except subprocess.TimeoutExpired:
            print("Harness timeout after 45 seconds", file=log)
            status = 124
        print(f"Exit status: {status}", file=log)
    return status


def valid_output(path):
    """Require a nonempty stage product before exposing it to a consumer."""
    return path.is_file() and path.stat().st_size > 0


def inspect_image(directory, image):
    """Retain a source-interleaved trace of the mapped WHIRL image."""
    ir_tool = Path(os.environ["OPEN64_RV64_IR_TOOLS"]) / "ir_b2a"
    trace = image.with_suffix(".T")
    return compile_step(directory, "inspection", [ir_tool, "-st", "-src", image, trace]) == 0 and valid_output(trace)


def check_expected_error(source, directory, status, pending, image):
    """Accept one fixture-specific frontend error without publishing partial WHIRL."""
    line, message = EXPECTED_ERRORS[str(source.relative_to(TESTSUITE))]
    expected = rf"{re.escape(str(source))}:{line}:\d+: error: {re.escape(message)}"
    log = (directory / "frontend.log").read_text(errors="replace")
    errors = re.findall(r"^(?:.*?:\d+(?::\d+)?: )?(?:fatal )?error: .+$", log, re.M)
    has_output = pending.exists() or image.exists()
    match = len(errors) == 1 and re.fullmatch(expected, errors[0]) is not None
    (directory / "diagnostic.log").write_text(
        f"Expected {source.name}:{line}: {message}\n"
        f"Exit status: {status}\n"
        f"Errors found: {len(errors)}\n"
        f"Expected diagnostic matched: {match}\n"
        f"Mapped WHIRL or pending image exists: {has_output}\n"
    )
    return ("pass" if status == 1 and match and not has_output else "diagnostic"), "not-attempted"


def compile_source(case, directory):
    """Check a frontend diagnostic or compile normally, retaining each stage."""
    env = os.environ
    source = TESTSUITE / case["source"]
    stem = source.stem
    image = directory / f"{stem}.B"
    pending = directory / f"{stem}.B.pending"
    assembly = directory / f"{stem}.s"
    obj = directory / f"{stem}.o"
    language = "c++" if source.suffix in CXX else "c"
    options = {"-ansi": "-std=c++98" if language == "c++" else "-std=c89"}
    char_flags = {"-fsigned-char", "-funsigned-char"}
    char_mode = next((flag for flag in reversed(case["frontend_options"]) if flag in char_flags),
                     "-funsigned-char")
    sysroot = Path(env["OPEN64_RV64_SYSROOT"])
    target_inc = sysroot / "usr/riscv64-linux-gnu/include"
    if not target_inc.is_dir():
        target_inc = sysroot / "usr/include"
    abi = case.get("abi", SCREEN_ABI)
    frontend = [env["OPEN64_RV64_CLANG_FRONTEND"], "-cc1", "-emit-llvm",
                "-triple", "riscv64-unknown-linux-gnu", "-target-abi", abi]
    extensions = ("m", "a", "f", "d") if case["march"] == "rv64gzk" else ("m", "a", "f", "d", "c")
    for extension in extensions:
        frontend.extend(("-target-feature", f"+{extension}"))
    if case["march"] == "rv64gcv":
        frontend.extend(("-target-feature", "+v"))
    if case["march"] == "rv64imafdc":
        frontend.extend(("-D__riscv_zicsr=2000000", "-U__riscv_zifencei"))
    elif case["march"] == "rv64gzk":
        frontend.extend(("-D__riscv_zicsr=2000000", "-D__riscv_zifencei=2000000"))
    if case["march"] in ZIHINTNTL_ARCHES:
        frontend.append("-riscv-zihintntl")
    expected_error = case.get("coverage") == "frontend-diagnostic"
    frontend.extend((case["optimization"] if expected_error else "-O0", "-x", language))
    if language == "c++":
        frontend.extend(("-isystem", env["OPEN64_RV64_LIBCXX_INCLUDE_DIR"]))
    frontend.extend(("-isystem", Path(env["OPEN64_CLANG_RESOURCE_DIR"]) / "include"))
    # A mismatched glibc ABI would shadow Clang's standalone standard headers.
    glibc_stubs = target_inc / "gnu/stubs.h"
    if not glibc_stubs.is_file() or glibc_stubs.with_name(f"stubs-{abi}.h").is_file():
        frontend.extend(("-isystem", target_inc))
    frontend.extend(("-idirafter", GROUP / "clang-compat"))
    if char_mode == "-funsigned-char":
        frontend.append("-fno-signed-char")
    frontend.extend(options.get(flag, flag) for flag in case["frontend_options"] if flag not in char_flags)
    alignment = case.get("scalar_alignment")
    if alignment:
        frontend.append(alignment)
    status = compile_step(directory, "frontend", [*frontend, source, "-o", pending])
    if expected_error:
        return check_expected_error(source, directory, status, pending, image)
    if status or not valid_output(pending):
        pending.unlink(missing_ok=True)
        return "frontend", "not-reached"
    pending.replace(image)
    if case.get("coverage") == "frontend-whirl":
        return ("pass" if inspect_image(directory, image) else "inspection"), "not-attempted"

    target = [f'-march={case["march"]}', f"-mabi={abi}"]
    driver = [env["OPEN64_RV64_DRIVER"], case["optimization"], "-fno-inline", "-x", "whirl",
              f'-Yb,{env["OPEN64_RV64_PHASE_DIR"]}', *target]
    if case.get("code_model"):
        driver.append(case["code_model"])
    if alignment:
        driver.append(alignment)
    driver.append(image)
    native_obj = directory / "native.o"
    native_status = compile_step(directory, "native-object", [*driver, "-c", "-o", native_obj])
    native_log = (directory / "native-object.log").read_text(errors="replace")
    if native_status == 0 and valid_output(native_obj):
        native = "pass"
    else:
        native_obj.unlink(missing_ok=True)
        native = "unsupported" if native_status and OBJECT_GATE in native_log else "failed"

    assembly_status = compile_step(directory, "assembly", [*driver, "-S", "-o", assembly])
    phase_trace = directory / f"{stem}.t"
    if phase_trace.is_file():
        phase_trace.replace(directory / f"{stem}.cg.t")
    inspection_ok = inspect_image(directory, image)
    if assembly_status or not valid_output(assembly):
        assembly.unlink(missing_ok=True)
        return "backend", native
    assembler = [env["OPEN64_RV64_LLVM_CLANG"], "--target=riscv64-unknown-linux-gnu",
                 "-fintegrated-as", "-x", "assembler", *target, "-c", assembly, "-o", obj]
    if compile_step(directory, "assembler", assembler) or not valid_output(obj):
        obj.unlink(missing_ok=True)
        return "assembler", native
    if not inspection_ok:
        return "inspection", native
    return ("native-object" if native == "failed" else "pass"), native


def run_case(filename):
    """Execute a CTI descriptor and publish its own result alongside retained evidence."""
    case = json.loads(Path(filename).read_text())
    directory = Path(os.environ["OPEN64_GCC_RUN"]) / "cases" / Path(filename).stem
    directory.mkdir(parents=True)
    outcome, native = compile_source(case, directory)
    case.update(outcome=outcome, native_object=native)
    (directory / "result.json").write_text(json.dumps(case, indent=2) + "\n")
    if outcome != "pass":
        print(f"{case['source']}: {outcome}, native -c: {native}", file=sys.stderr)
    return int(outcome != "pass")


def run_unit(run, shard, env):
    """Enumerate and execute one independent OpenCTI unit using the stock driver."""
    unit = UNIT / shard
    (run / "work" / unit).mkdir(parents=True)
    env = dict(env, CTI_MSGS_FILE=str(run / f"{shard}.cti-results"))
    command = [env["CTI_PERL"], Path(env["CTI_HOME"]) / "Scripts/drivers/script-driver.pl",
               "-unit", str(unit)]
    with (run / f"{shard}.cti.log").open("w") as log:
        discovery = dict(env, CTI_ENUMFILE=str(run / f"{shard}.enrolled"))
        subprocess.run(command, env=discovery, stdout=log, stderr=subprocess.STDOUT, check=True)
        subprocess.run(command, env=env, stdout=log, stderr=subprocess.STDOUT, check=True)


def export_results(run, enrolled):
    """Reconcile enrolled cases with actual receipts, including an empty enrollment."""
    expected = {f"{UNIT}/{shard}/{test}" for shard, test in enrolled}
    discovered = {line for log in run.glob("*.enrolled") for line in log.read_text().splitlines()}
    reported = [tuple(line.split()) for log in run.glob("*.cti-results")
                for line in log.read_text().splitlines() if line.strip()]
    results = dict(reported)
    if len(reported) != len(expected) or set(results) != expected or discovered != expected:
        raise RuntimeError(f"OpenCTI expected {len(expected)}, discovered {len(discovered)}, "
                           f"reported {len(reported)}. Inspect {run}/*.cti.log")
    (run / "enrolled.txt").write_text("".join(f"{name}\n" for name in sorted(discovered)))
    (run / "results.txt").write_text("".join(f"{name} {results[name]}\n" for name in sorted(results)))
    rows = []
    for shard, test in enrolled:
        case_id = Path(test).stem
        location = Path("cases") / case_id
        result = json.loads((run / location / "result.json").read_text())
        cti_name = f"{UNIT}/{shard}/{test}"
        cti_status = results[cti_name]
        expected_status = "SuccessExec" if result["outcome"] == "pass" else "ScriptTestFailure"
        if cti_status != expected_status:
            raise RuntimeError(f"{cti_name}: {cti_status}, expected {expected_status}")
        rows.append(dict(id=case_id, opencti=cti_name, opencti_status=cti_status,
                         evidence=str(location), **result))
    with (run / "results.csv").open("w", newline="") as output:
        fields = list(rows[0]) if rows else ["id", "opencti", "opencti_status", "evidence"]
        writer = csv.DictWriter(output, fieldnames=fields)
        writer.writeheader()
        for row in rows:
            writer.writerow({key: json.dumps(value) if isinstance(value, list) else value
                             for key, value in row.items()})
    print("Cases:", len(rows), "stage outcomes:", dict(Counter(row["outcome"] for row in rows)))
    print("Native -c:", dict(Counter(row["native_object"] for row in rows)))


def run_sources(run, jobs, sources, project_targets=False, frontend_only=False, *, expected_errors=False):
    """Validate the tools needed for the selected stages before enrolling cases."""
    selected, excluded = [], []
    for index, source in enumerate(sources, 1):
        label = re.sub(r"[^A-Za-z0-9_-]", "-", source.stem)[:80]
        filename = f"{index:05d}-{label}.case"
        case = describe_source(source, project_targets)
        if expected_errors:
            if case["source"] not in EXPECTED_ERRORS:
                raise ValueError(f"No expected frontend diagnostic registered for {source}")
            case["coverage"] = "frontend-diagnostic"
        elif frontend_only:
            case["coverage"] = "frontend-whirl"
        if case["screen_exclusions"] and not project_targets:
            excluded.append(dict(id=Path(filename).stem, **case))
        else:
            selected.append((filename, case))
    env = os.environ.copy()
    if selected:
        for variable in FRONTEND_TOOLS + (() if expected_errors else COMPILE_TOOLS):
            if not env.get(variable):
                raise ValueError(f"Set {variable} before starting OpenCTI")
        builtin_header = Path(env["OPEN64_CLANG_RESOURCE_DIR"]) / "include/stddef.h"
        if not builtin_header.is_file():
            raise ValueError(f"OPEN64_CLANG_RESOURCE_DIR does not contain {builtin_header}")
        if any(case["coverage"] == "compile" for _, case in selected):
            if not shutil.which(env.get("OPEN64_RV64_LLVM_CLANG", "")):
                raise ValueError("Set OPEN64_RV64_LLVM_CLANG to an executable LLVM clang")
        if any(Path(case["source"]).suffix in CXX for _, case in selected):
            headers = env.get("OPEN64_RV64_LIBCXX_INCLUDE_DIR")
            if not headers or not (Path(headers) / "__config").is_file():
                raise ValueError("Set OPEN64_RV64_LIBCXX_INCLUDE_DIR to LLVM libc++ headers")
        hook = Path(env["CTI_HOME"]) / "Scripts/utils/collect-riscv.sh"
        if not os.access(hook, os.X_OK):
            raise ValueError(f"Install the existing collect-riscv.sh hook at {hook}")
    run.mkdir(parents=True)
    (run / "excluded.json").write_text(json.dumps(excluded, indent=2) + "\n")
    print("Excluded by compile-screen target requirements:", len(excluded), flush=True)
    if not selected:
        export_results(run, [])
        return

    env.update(OPEN64_GCC_RUN=str(run), CTI_GROUPS=str(run / "groups"),
               TEST_WORK_DIR=str(run / "work"), CTI_REPORT_PASSES="true", CLEAN="true",
               CTI_TOOLDIR="/bin", CTI_PERL="/usr/bin/perl", CTI_SHELL="/bin/sh",
               EXT_TO_FE="c:CC C:CXX", COMPILER_VERSION="Open64-RV64-GCC-regression",
               OUTPUT_MASTER_SUFFIX="out", OUTPUT_COMPARE_SCRIPT="outDiff.pl",
               LIMIT=f'/bin/bash {env["CTI_HOME"]}/Scripts/limit -q -p ',
               LD_BIND_NOW="1",
               LD_LIBRARY_PATH=":".join(filter(None, [env.get("OPEN64_RV64_PHASE_DIR"),
                                                       env.get("LD_LIBRARY_PATH")])))
    env.pop("CTI_ENUMFILE", None)
    shards = [f"part{index + 1:02d}" for index in range(min(jobs, len(selected)))]
    for shard in shards:
        base = run / "groups" / UNIT / shard
        src = base / "Src"
        src.mkdir(parents=True)
        shutil.copyfile(GROUP / "tmconfig", base / "tmconfig")
        (src / "regression.py").symlink_to(GROUP / "regression.py")
    enrolled = []
    for index, (filename, case) in enumerate(selected):
        shard = shards[index % len(shards)]
        descriptor = run / "groups" / UNIT / shard / "Src" / filename
        descriptor.write_text(json.dumps(case, indent=2) + "\n")
        enrolled.append((shard, filename))
    with ThreadPoolExecutor(max_workers=len(shards)) as pool:
        list(pool.map(lambda shard: run_unit(run, shard, env), shards))
    export_results(run, enrolled)


def run_suite(run, jobs, pattern, project_targets=False, frontend_only=False, *, expected_errors=False):
    """Discover pinned sources or select registered expected diagnostic fixtures."""
    if expected_errors:
        sources = sorted(TESTSUITE / name for name in EXPECTED_ERRORS
                         if Path(name).match(pattern) and (TESTSUITE / name).is_file())
    else:
        sources = sorted(path for suite in SUITES for path in (TESTSUITE / suite).rglob("*")
                         if path.suffix in CXX | {".c"} and path.is_file()
                         and path.relative_to(TESTSUITE).match(pattern))
    if not sources:
        raise ValueError(f"No sources matched {pattern} under {TESTSUITE}")
    run_sources(run, jobs, sources, project_targets, frontend_only, expected_errors=expected_errors)


def main():
    """Run an enrolled case or configure a suite import or compile-screen run."""
    resource.setrlimit(resource.RLIMIT_CORE, (0, 0))
    if len(sys.argv) == 2 and sys.argv[1].endswith(".case"):
        return run_case(sys.argv[1])
    parser = argparse.ArgumentParser(description=__doc__)
    subcommands = parser.add_subparsers(dest="command", required=True)
    ingest = subcommands.add_parser("import")
    ingest.add_argument("archive", type=Path)
    execute = subcommands.add_parser("run")
    execute.add_argument("output", type=Path)
    execute.add_argument("--jobs", type=int, default=8)
    execute.add_argument("--pattern", default="*")
    execute.add_argument("--project-targets", action="store_true",
                         help="reproduce the historical RV64 projection of incompatible cases")
    execute.add_argument("--frontend-only", action="store_true",
                         help="stop after frontend translation and mapped WHIRL inspection")
    execute.add_argument("--expected-errors", action="store_true",
                         help="run only registered negative frontend diagnostic checks")
    args = parser.parse_args()
    if args.command == "import":
        import_suite(args.archive)
    elif args.jobs < 1:
        parser.error("--jobs must be positive")
    elif args.expected_errors and (args.project_targets or args.frontend_only):
        parser.error("--expected-errors uses the original target and its own frontend coverage")
    else:
        run_suite(args.output.resolve(), args.jobs, args.pattern, args.project_targets,
                  args.frontend_only, expected_errors=args.expected_errors)
    return 0


if __name__ == "__main__":
    sys.exit(main())

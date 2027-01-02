#!/usr/bin/env python3
"""Qualify source/projected callable re-entry and packed initializer printing.

Use actual native producers, optimizers, emitters and independent mapped readers.
Retain unmodified images/source, exact commands, raw dumps/diffs and C byte oracles.
Design: doc/AI-COMPILER-DSL-REGION-DRR3-REENTRY.md.
"""
import argparse
import datetime
import difflib
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import time


def digest(path):
    """Fingerprint exact bytes with bounded scratch; never normalize images."""
    value = hashlib.sha256()
    with path.open("rb") as stream:
        for block in iter(lambda: stream.read(1024 * 1024), b""):
            value.update(block)
    return value.hexdigest()


def compare_emitted(before, after, difference):
    """Retain raw source differences; allow only the emitter's timestamp comment.

    Require exact declarations and executable text, including line counts.
    Never normalize or rewrite a source file or WHIRL dump.
    """
    left = before.read_bytes().splitlines(keepends=True)
    right = after.read_bytes().splitlines(keepends=True)
    difference.write_text("".join(difflib.unified_diff(
        before.read_text().splitlines(True), after.read_text().splitlines(True),
        fromfile=str(before), tofile=str(after))))
    if left == right:
        return "exact"
    changed = [i for i, (a, b) in enumerate(zip(left, right)) if a != b]
    prefix = b" * C file translated from WHIRL "
    if len(left) != len(right) or changed != [1] or not left[1].startswith(prefix) or not right[1].startswith(prefix):
        raise RuntimeError("unclassified emitted-source difference: " + str(after))
    return "translation-time-comment-only"


def main():
    """Require fresh output and authenticated controls before crossing each boundary."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path)
    parser.add_argument("--build-root", type=Path, required=True)
    parser.add_argument("--previous-receipt", type=Path, required=True)
    parser.add_argument("--optimizer-root", type=Path)
    args = parser.parse_args()
    out = args.output.resolve()
    out.mkdir()
    (out / "logs").mkdir()
    build = args.build_root.resolve() / "osprey/targdir"
    previous = args.previous_receipt.resolve()
    old = previous / "tools/build/osprey/targdir"
    source = Path(__file__).resolve().parents[4]
    manifest = {line.split("  ", 1)[1]: line.split("  ", 1)[0]
                for line in (previous / "SHA256SUMS").read_text().splitlines()}
    authenticated = {}

    def authenticate(path):
        """Join a retained control to its immutable receipt before using it."""
        relative = str(path.relative_to(previous))
        actual = digest(path)
        if manifest.get(relative) != actual:
            raise RuntimeError("retained control authentication failed: " + relative)
        authenticated[relative] = actual
        return path

    for name in ("be/be", "be/be.so", "wopt/wopt.so", "ipl/ipl.so", "lno/lno.so",
                 "whirl2c/whirl2c", "whirl2c/whirl2c_be", "whirl2c/whirl2c.so", "ir_tools/ir_b2a"):
        authenticate(old / name)
    env = os.environ.copy()
    env["LD_LIBRARY_PATH"] = ":".join(str(build / name) for name in ("be", "wopt", "ipl", "lno"))
    old_env = env.copy()
    old_env["LD_LIBRARY_PATH"] = ":".join(str(old / name) for name in ("be", "wopt", "ipl", "lno"))
    commands = []

    def run(label, command, cwd=out, environment=None, refusal=False):
        """Retain every process disposition, selected environment and exact vector."""
        command = list(map(str, command))
        selected_env = environment or env
        started = datetime.datetime.now(datetime.timezone.utc).isoformat()
        tick = time.monotonic()
        with (out / "logs" / (label + ".log")).open("xb") as log:
            result = subprocess.run(command, cwd=cwd, env=selected_env, stdout=log,
                                    stderr=subprocess.STDOUT, timeout=180)
        commands.append(dict(label=label, command=command, cwd=str(cwd), started=started,
            elapsed_seconds=time.monotonic() - tick, exit_status=result.returncode,
            expected_refusal=refusal, library_path=selected_env.get("LD_LIBRARY_PATH")))
        (out / "commands.json").write_text(json.dumps(commands, indent=2) + "\n")
        if (result.returncode == 0) == refusal:
            raise RuntimeError(label + " unexpected disposition; see retained diagnostics")
        return (out / "logs" / (label + ".log")).read_text()

    def inspect(label, image, tools=build, environment=None):
        """Keep exact-stem dumps in a separate directory from driver phase .t files."""
        traces = image.parent / "traces"
        traces.mkdir(exist_ok=True)
        trace = traces / (image.stem + ".T")
        run(label, [tools / "ir_tools/ir_b2a", "-st", "-src", image, trace],
            environment=environment)
        return trace

    # The old compiler must independently reproduce the original admission bug.
    control = authenticate(previous / "final-driver-full-wopt/callable-O0-native/terminal.B")
    directory = out / "old-admission-control"
    directory.mkdir()
    text = run("old-admission-control", [old / "whirl2c/whirl2c", "-fB," + str(control),
        "control.c"], directory, old_env, refusal=True)
    if "DSL native result formal" not in text:
        raise RuntimeError("old compiler refused at an unrelated boundary")

    cohorts = [("frozen", previous / "final-driver-full-wopt")]
    if args.optimizer_root:
        cohorts.append(("fresh", args.optimizer_root.resolve()))
    vectors = []
    for cohort, optimizer in cohorts:
        for family in ("FX", "callable"):
            for level in range(4):
                for mode in ("legacy", "native"):
                    key = family + "-O" + str(level) + "-" + mode
                    original = optimizer / key / "terminal.B"
                    if cohort == "frozen":
                        authenticate(original)
                    case = out / cohort / key
                    case.mkdir(parents=True)
                    image = case / "reentry.before.B"
                    shutil.copy2(original, image)
                    before_hash = digest(image)
                    before_trace = inspect(cohort + "-" + key + "-before", image)
                    emission = case / "emission"
                    emission.mkdir()
                    run(cohort + "-" + key + "-emission", [build / "whirl2c/whirl2c",
                        "-fB," + str(image), "reentry.c"], emission)
                    run(cohort + "-" + key + "-compile", ["gcc", "-std=gnu89",
                        "-Wno-int-conversion", "-Werror=incompatible-pointer-types",
                        "-I" + str(source / "osprey/include"), "-c", "reentry.w2c.c",
                        "-o", "reentry.o"], emission)
                    if digest(image) != before_hash:
                        raise RuntimeError("source emission modified its input")
                    # Re-enter the actual optimizer as well; an accepted emitter
                    # alone must not hide repeated projection or stale identity.
                    again = case / "optimizer-reentry"
                    again.mkdir()
                    run(cohort + "-" + key + "-optimizer", [build / "be/be", "-O" + str(level),
                        "-PHASE:l=on:w=on:c=off", "-fB," + str(image), "reentry.c"], again)
                    after = case / "reentry.after.B"
                    shutil.copy2(again / "reentry.O", after)
                    after_trace = inspect(cohort + "-" + key + "-after", after)
                    prior_trace = case / "previous-traces/reentry.after.T"
                    prior_trace.parent.mkdir()
                    run(cohort + "-" + key + "-previous-reader",
                        [old / "ir_tools/ir_b2a", "-st", "-src", after, prior_trace],
                        environment=old_env)
                    if prior_trace.read_bytes() != after_trace.read_bytes():
                        raise RuntimeError("re-entered image changed mapped-reader semantics")
                    # A second successful optimizer must still leave a consumable
                    # image; compile the ordinary emitter's unchanged output.
                    terminal = case / "terminal-emission"
                    terminal.mkdir()
                    run(cohort + "-" + key + "-terminal-emission",
                        [build / "whirl2c/whirl2c", "-fB," + str(after), "reentry.c"], terminal)
                    run(cohort + "-" + key + "-terminal-compile", ["gcc", "-std=gnu89",
                        "-Wno-int-conversion", "-Werror=incompatible-pointer-types",
                        "-I" + str(source / "osprey/include"), "-c", "reentry.w2c.c",
                        "-o", "reentry.o"], terminal)
                    source_comparison = {}
                    for extension in ("c", "h"):
                        name = "reentry.w2c." + extension
                        source_comparison[extension] = compare_emitted(
                            emission / name, terminal / name, case / (name + ".raw.diff"))
                    (case / "reentry.before-after.raw.diff").write_text("".join(difflib.unified_diff(
                        before_trace.read_text().splitlines(True), after_trace.read_text().splitlines(True),
                        fromfile=str(before_trace), tofile=str(after_trace))))
                    vectors.append(dict(cohort=cohort, family=family, level=level, mode=mode,
                        input_sha256=before_hash, output_sha256=digest(after),
                        emitted_C_compiles=True, source_comparison=source_comparison))

    focused = out / "focused"
    focused.mkdir()
    selected = env.copy()
    selected["OPEN64_DSL_CALLABLE_TEST_DIR"] = str(focused)
    text = run("focused-callable", [build / "ir_tools/dsl_lower_contract_test"], environment=selected)
    if "results=2 restored=1" not in text or text.count("CALLABLE REENTRY owner=") != 3:
        raise RuntimeError("focused result/refusal/turnover checks did not complete")
    for image in sorted(focused.glob("*.B")):
        current = inspect("focused-" + image.stem, image)
        old_trace = image.parent / "previous-traces" / (image.stem + ".T")
        old_trace.parent.mkdir(exist_ok=True)
        run("focused-old-reader-" + image.stem,
            [old / "ir_tools/ir_b2a", "-st", "-src", image, old_trace], environment=old_env)
        if current.read_bytes() != old_trace.read_bytes():
            raise RuntimeError("prior/current reader disagreement")
    before = focused / "traces/callable.reentry.before.T"
    after = focused / "traces/callable.reentry.after.T"
    delta = "".join(difflib.unified_diff(before.read_text().splitlines(True),
        after.read_text().splitlines(True), fromfile=str(before), tofile=str(after)))
    (focused / "callable.reentry.before-after.raw.diff").write_text(delta)
    if delta or digest(focused / "callable.reentry.before.B") != digest(focused / "callable.reentry.after.B"):
        raise RuntimeError("read-only admission changed its mapped image")

    packed_results = []
    for variant in ("positive", "oversize", "cycle", "float", "relocation"):
        directory = out / ("packed-" + variant)
        directory.mkdir()
        selected = env.copy()
        selected.update(OPEN64_DSL_PACKED_INIT_TEST_DIR=str(directory),
                        OPEN64_DSL_PACKED_INIT_VARIANT=variant)
        produced = run("packed-" + variant + "-produce", [build / "ir_tools/dsl_lower_contract_test"],
                       environment=selected)
        image = directory / "packed.source.B"
        before_hash = digest(image)
        if variant == "positive":
            inspect("packed-positive-reader", image)
        emission = directory / "emission"
        emission.mkdir()
        text = run("packed-" + variant + "-emission", [build / "whirl2c/whirl2c",
            "-fB," + str(image), "packed.c"], emission, refusal=variant != "positive")
        if variant != "positive":
            if "WHIRL2C: invalid or unsupported packed byte-array initializer" not in text:
                raise RuntimeError("packed refusal at unrelated boundary: " + variant)
        else:
            endian = "little" if "endian=little" in produced else "big"
            packed = (0x1234).to_bytes(2, endian) + (-2).to_bytes(2, endian, signed=True)
            packed += (0x89abcdef).to_bytes(4, endian) + (0x0123456789abcdef).to_bytes(8, endian)
            packed += bytes([0xa5] * 3) + bytes(13)
            literal = ",".join(map(str, packed))
            oracle = emission / "byte-oracle.c"
            oracle.write_text('#include <stdio.h>\n#include <string.h>\n#include <whirl2c.h>\n'
                'void DSL_packed_observe(_UINT32, _UINT64, const void *);\n'
                '#include "packed.w2c.c"\n'
                'static unsigned seen, failed;\n'
                'void DSL_packed_observe(_UINT32 kind, _UINT64 size, const void *data) {\n'
                '  static const unsigned char packed[32] = {' + literal + '};\n'
                '  static const unsigned char block[4] = {7,7,0,0};\n'
                '  static const unsigned char text[4] = {120,121,0,0};\n'
                '  const unsigned char *expected = kind < 2 ? packed : kind == 2 ? block : text;\n'
                '  unsigned length = kind < 2 ? 32 : 4;\n'
                '  if (kind > 3 || size != length || memcmp(data, expected, length)) failed = 1;\n'
                '  seen |= 1U << kind;\n'
                '  printf("PACKED BYTES kind=%u size=%llu failed=%u\\n", kind, size, failed);\n'
                '}\nint main(void) { packed_initializer_fixture(); return failed || seen != 15; }\n')
            run("packed-byte-oracle-build", ["gcc", "-std=gnu89", "-Wall", "-Werror",
                "-I" + str(source / "osprey/include"), "byte-oracle.c", "-o", "byte-oracle"], emission)
            run("packed-byte-oracle", [emission / "byte-oracle"], emission)
            # The unchanged old emitter exposes the missing packed-array path;
            # ordinary BLOCK/string declarations must remain exactly the same.
            old_emission = directory / "old-emission"
            old_emission.mkdir()
            run("packed-old-emission", [old / "whirl2c/whirl2c", "-fB," + str(image), "packed.c"],
                old_emission, old_env)
            run("packed-old-compile-refusal", ["gcc", "-std=gnu89", "-I" + str(source / "osprey/include"),
                "-c", "packed.w2c.c", "-o", "packed.o"], old_emission, refusal=True)
            old_text = (old_emission / "packed.w2c.c").read_text()
            new_text = (emission / "packed.w2c.c").read_text()
            for name in ("block_control", "string_control"):
                pattern = r"static .* " + name + r"\[.*?;"
                if re.search(pattern, old_text).group() != re.search(pattern, new_text).group():
                    raise RuntimeError("ordinary initializer behavior changed: " + name)
            (directory / "emitted-source.raw.diff").write_text("".join(difflib.unified_diff(
                old_text.splitlines(True), new_text.splitlines(True), fromfile="old", tofile="repaired")))
        if digest(image) != before_hash:
            raise RuntimeError("initializer printing changed the mapped input")
        packed_results.append(dict(variant=variant, input_sha256=before_hash,
            disposition="compiled-byte-oracle-passed" if variant == "positive" else "explicit-refusal"))

    (out / "validation.json").write_text(json.dumps(dict(status="passed", vectors=vectors,
        authenticated_previous=authenticated, focused_three_PU_refusals=True,
        admission_binary_and_dump_noop=True, prior_reader_exact=True,
        packed_initializers=packed_results,
        qualification="X8664/n64 compiler re-entry, C compilation and host byte oracle; no target execution/performance claim"), indent=2) + "\n")
    print("DRR3 callable re-entry passed:", len(vectors), "vectors, four packed refusals and exact admission no-op")


if __name__ == "__main__":
    main()

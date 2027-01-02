#!/usr/bin/env python3
"""Qualify PU-local callable handle lowering and ordinary reference writes.

Use real native producers and independent mapped readers. Keep raw images,
source-interleaved traces, diffs, commands and tool hashes in a fresh directory.
Design: doc/AI-COMPILER-DSL-REGION-DRR3-CALLABLE.md.
"""
import argparse
import datetime
import difflib
import hashlib
import json
import os
import shutil
from pathlib import Path
import subprocess
import time


def digest(path):
    """Hash an existing artifact without modifying or normalizing its bytes."""
    return hashlib.sha256(path.read_bytes()).hexdigest()


def scalar_contract(text):
    """Require unknown reference-written values and preserved unrelated folding."""
    lines = text.splitlines()
    for kind in ("direct", "indirect"):
        for role in ("change", "constant"):
            matches = [i for i, line in enumerate(lines)
                       if "STID" in line and "," + kind + "_observed_" + role + ">" in line]
            assert len(matches) == 1, (kind, role, matches)
            rhs = lines[matches[0] - 1]
            assert ("LDID" in rhs if role == "change" else "INTCONST 9 " in rhs), (kind, role, rhs)


def main():
    """Authenticate old tools, execute native/alias lanes, and retain every result."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path)
    parser.add_argument("--build-root", type=Path, required=True)
    parser.add_argument("--previous-receipt", type=Path, required=True)
    args = parser.parse_args()
    out = args.output.resolve()
    out.mkdir()
    build = args.build_root.resolve() / "osprey/targdir"
    previous = args.previous_receipt.resolve()
    old = previous / "tools/build/osprey/targdir"
    manifest = dict(line.split("  ", 1)[::-1]
                    for line in (previous / "SHA256SUMS").read_text().splitlines())
    identities = {}
    for relative in ("be/be", "be/be.so", "wopt/wopt.so", "ipl/ipl.so", "lno/lno.so", "ir_tools/ir_b2a"):
        path = old / relative
        actual = digest(path)
        assert actual == manifest[str(path.relative_to(previous))], path
        identities["previous/" + relative] = actual
    commands = []
    env = os.environ.copy()
    env["LD_LIBRARY_PATH"] = ":".join(str(build / item) for item in ("be", "wopt", "ipl", "lno"))
    old_env = env.copy()
    old_env["LD_LIBRARY_PATH"] = ":".join(str(old / item) for item in ("be", "wopt", "ipl", "lno"))

    def run(label, command, environment=None, cwd=None, refusal=False):
        """Retain exact invocations and diagnostics, including unexpected refusals."""
        command = list(map(str, command))
        started = datetime.datetime.now(datetime.timezone.utc).isoformat()
        tick = time.monotonic()
        result = subprocess.run(command, env=environment or env, cwd=cwd,
                                stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
        (out / (label + ".log")).write_bytes(result.stdout)
        commands.append(dict(label=label, command=command, cwd=str(cwd), started=started,
                             elapsed_seconds=time.monotonic() - tick, exit_status=result.returncode,
                             library_path=(environment or env).get("LD_LIBRARY_PATH")))
        (out / "commands.json").write_text(json.dumps(commands, indent=2) + "\n")
        assert (result.returncode != 0 if refusal else result.returncode == 0), (label, result.stdout.decode(errors="replace")[-1500:])
        return result.stdout.decode(errors="replace")

    for lane, variable in (("callable", "OPEN64_DSL_CALLABLE_TEST_DIR"),
                           ("ordinary", "OPEN64_DSL_ALIAS_TEST_DIR")):
        directory = out / lane
        directory.mkdir()
        producer_env = env.copy()
        producer_env[variable] = str(directory)
        text = run(lane + "-produce", [build / "ir_tools/dsl_lower_contract_test"], producer_env)
        if lane == "callable":
            assert "six preflight refusals" in text
        before_refusal = {p.name: digest(p) for p in directory.glob("*.B")}
        run(lane + "-publication-refusal", [build / "ir_tools/dsl_lower_contract_test"],
            producer_env, refusal=True)
        assert before_refusal == {p.name: digest(p) for p in directory.glob("*.B")}
        for image in sorted(directory.glob("*.B")):
            run(image.stem + "-current", [build / "ir_tools/ir_b2a", "-st", "-src", image, image.with_suffix(".T")])
            prior = directory / (image.stem + ".previous.T")
            run(image.stem + "-previous", [old / "ir_tools/ir_b2a", "-st", "-src", image, prior], old_env)
            assert prior.read_bytes() == image.with_suffix(".T").read_bytes(), image
        if lane == "callable":
            before, after = directory / "callable.before.T", directory / "callable.after.T"
            (directory / "callable.before-after.diff").write_text("".join(difflib.unified_diff(
                before.read_text().splitlines(True), after.read_text().splitlines(True),
                fromfile=before.name, tofile=after.name)))

    # Ordinary reference writes must survive both PREOPT and full WOPT; an
    # unannotated unrelated by-value local remains eligible for constant folding.
    source = out / "ordinary/ordinary.before.B"
    for level in range(4):
        for full in (False, True):
            label = "scalar-O" + str(level) + ("-wopt" if full else "-preopt")
            directory = out / label
            directory.mkdir()
            image = directory / "ordinary.after.B"
            run(label, [build / "be/be", "-O" + str(level),
                        "-PHASE:l=on:w=" + ("on" if full else "off") + ":c=off",
                        "-fB," + str(source), "ordinary.c"], cwd=directory)
            shutil.copy2(directory / ("ordinary.O" if full else "ordinary.N"), image)
            assert image.is_file(), image
            run(label + "-reader", [build / "ir_tools/ir_b2a", "-st", "-src", image, image.with_suffix(".T")])
            scalar_contract(image.with_suffix(".T").read_text())
            (directory / "ordinary.before-after.diff").write_text("".join(difflib.unified_diff(
                (out / "ordinary/ordinary.before.T").read_text().splitlines(True),
                image.with_suffix(".T").read_text().splitlines(True),
                fromfile="ordinary.before.T", tofile="ordinary.after.T")))

    directory = out / "ordinary-baseline"
    directory.mkdir()
    image = directory / "ordinary.baseline.after.B"
    run("scalar-original", [old / "be/be", "-O0", "-PHASE:l=on:w=off:c=off",
                            "-fB," + str(source), "ordinary.c"], old_env, directory)
    shutil.copy2(directory / "ordinary.N", image)
    run("scalar-original-reader", [old / "ir_tools/ir_b2a", "-st", "-src", image, image.with_suffix(".T")], old_env)
    try:
        scalar_contract(image.with_suffix(".T").read_text())
    except AssertionError as failure:
        baseline = str(failure)
    else:
        raise AssertionError("original compiler did not reproduce the scalar reference defect")
    for relative in ("be/be", "be/be.so", "wopt/wopt.so", "ipl/ipl.so", "lno/lno.so",
                     "ir_tools/dsl_lower_contract_test", "ir_tools/ir_b2a"):
        identities["current/" + relative] = digest(build / relative)
    (out / "validation.json").write_text(json.dumps(dict(status="passed", scalar_vectors=8,
        callable_pus=3, callable_call_results=4, preflight_refusals=6, publication_refusals=2,
        previous_reader_exact=True, original_scalar_defect=baseline, tools=identities,
        qualification="mapped compiler contracts; compiled execution and timing unqualified"), indent=2) + "\n")
    print("DRR3 callable/ordinary reference contracts passed")


if __name__ == "__main__":
    main()

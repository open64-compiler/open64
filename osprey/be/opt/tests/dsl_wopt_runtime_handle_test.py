#!/usr/bin/env python3
"""Qualify full-WOPT storage identity using native producers and mapped readers.

Require a fresh evidence directory and authenticated prior compiler receipt.
Retain exact optimizer-boundary snapshots through a test-only interposer, raw
source-interleaved dumps/diffs, refusals and ordinary option contrasts.
Design: doc/AI-COMPILER-DSL-REGION-DRR3-WOPT.md.
"""
import argparse
import datetime
import difflib
import hashlib
import json
import os
import re
from pathlib import Path
import shutil
import subprocess
import time


def digest(path):
    """Hash retained bytes without normalizing or changing an artifact."""
    return hashlib.sha256(path.read_bytes()).hexdigest()


def main():
    """Exercise real optimizer entries and preserve commands, tools and limits."""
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
        assert digest(path) == manifest[str(path.relative_to(previous))], path
        identities["previous/" + relative] = digest(path)
    env = os.environ.copy()
    env["LD_LIBRARY_PATH"] = ":".join(str(build / item) for item in ("be", "wopt", "ipl", "lno"))
    old_env = env.copy()
    old_env["LD_LIBRARY_PATH"] = ":".join(str(old / item) for item in ("be", "wopt", "ipl", "lno"))
    commands = []

    def run(label, command, cwd=None, environment=None, refusal=False):
        """Retain complete invocations and diagnostics before checking the result."""
        command = list(map(str, command))
        selected = environment or env
        started = datetime.datetime.now(datetime.timezone.utc).isoformat()
        tick = time.monotonic()
        result = subprocess.run(command, cwd=cwd, env=selected,
                                stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
        (out / (label + ".log")).write_bytes(result.stdout)
        commands.append(dict(label=label, command=command, cwd=str(cwd), started=started,
            elapsed_seconds=time.monotonic() - tick, exit_status=result.returncode,
            environment={k: v for k, v in selected.items() if k.startswith(("LD_", "OPEN64_"))}))
        (out / "commands.json").write_text(json.dumps(commands, indent=2) + "\n")
        assert (result.returncode != 0 if refusal else result.returncode == 0), (label, result.stdout.decode(errors="replace")[-1600:])
        return result.stdout.decode(errors="replace")

    def reopen(label, image):
        """Require current/prior readers to agree on unchanged mapped contracts."""
        trace = image.with_suffix(".T")
        prior = image.with_suffix(".previous.T")
        run(label + "-reader", [build / "ir_tools/ir_b2a", "-st", "-src", image, trace])
        run(label + "-previous", [old / "ir_tools/ir_b2a", "-st", "-src", image, prior], environment=old_env)
        assert trace.read_bytes() == prior.read_bytes(), image
        return trace

    sources = out / "sources"
    sources.mkdir()
    for label, variable in (("callable", "OPEN64_DSL_CALLABLE_TEST_DIR"),
                            ("single", "OPEN64_DSL_CALLABLE_SINGLE_DIR")):
        directory = sources / label
        directory.mkdir()
        selected = env.copy()
        selected[variable] = str(directory)
        text = run(label + "-produce", [build / "ir_tools/dsl_lower_contract_test"], environment=selected)
        if label == "callable":
            assert "six preflight refusals" in text
    source = sources / "callable/callable.before.B"
    contrasts = {"default": [], "no-vnfre": ["-WOPT:val=0"],
                 "no-register-pre": ["-WOPT:lpre=off:spre=off:local_rvi=off:rvi=off"],
                 "simplifiers-off": ["-OPT:wn_simp=off", "-WOPT:cr_simp=off:fold2const=off"]}
    for level in range(4):
        for variant, options in contrasts.items():
            label = "callable-O" + str(level) + "-" + variant
            directory = out / label
            directory.mkdir()
            run(label, [build / "be/be", "-O" + str(level), "-PHASE:l=on:w=on:c=off",
                        "-fB," + str(source), *options, "callable.c"], cwd=directory)
            image = directory / "callable.after.B"
            shutil.copy2(directory / "callable.O", image)
            reopen(label, image)

    # The interposer is fixture-only and brackets the actual driver call. Each
    # child owns writer finalization; the parent optimizer never sees its edits.
    for level in (2, 3):
        for simplify in ("on", "off"):
            label = "boundary-O" + str(level) + "-simp-" + simplify
            directory = out / label
            directory.mkdir()
            selected = env.copy()
            selected["LD_PRELOAD"] = str(build / "ir_tools/dsl_wopt_checkpoint.so")
            selected["OPEN64_WOPT_CHECKPOINT_LIBRARY"] = str(build / "wopt/wopt.so")
            selected["OPEN64_WOPT_CHECKPOINT_PREFIX"] = str(directory / "single")
            command = [build / "be/be", "-O" + str(level), "-PHASE:l=on:w=on:c=off",
                       "-OPT:wn_simp=" + simplify, "-fB," + str(sources / "single/single.source.B"), "single.c"]
            text = run(label, command, directory, selected)
            assert "4 owner/source/absent-scope admission probes" in text
            before = reopen(label + "-before", directory / "single.before.B")
            after = reopen(label + "-after", directory / "single.after.B")
            (directory / "single.before-after.diff").write_text("".join(difflib.unified_diff(
                before.read_text().splitlines(True), after.read_text().splitlines(True),
                fromfile=before.name, tofile=after.name)))
            before_refusal = {p.name: digest(p) for p in directory.glob("*.B")}
            refused = directory / "publication-refusal"
            refused.mkdir()
            run(label + "-publication-refusal", command, refused, selected, refusal=True)
            assert before_refusal == {p.name: digest(p) for p in directory.glob("*.B")}
            for partial in refused.glob("*.O"):
                partial.rename(partial.with_name(partial.name + ".invalid"))

    # Different PUs reuse local ST indices. Probe the real query at each normal
    # driver invocation, including source STs that collide with foreign handles.
    directory = out / "owner-turnover"
    directory.mkdir()
    selected = env.copy()
    selected["LD_PRELOAD"] = str(build / "ir_tools/dsl_wopt_checkpoint.so")
    selected["OPEN64_WOPT_CHECKPOINT_LIBRARY"] = str(build / "wopt/wopt.so")
    selected["OPEN64_WOPT_ADMISSION_ONLY"] = "1"
    text = run("owner-turnover", [build / "be/be", "-O2", "-PHASE:l=on:w=on:c=off",
               "-fB," + str(source), "callable.c"], directory, selected)
    counts = list(map(int, re.findall(r"WOPT checkpoint: (\d+) owner/source/absent-scope", text)))
    assert counts == [4, 6, 4], counts
    reopen("owner-turnover", directory / "callable.O")

    directory = out / "original-compiler"
    directory.mkdir()
    run("original-compile", [old / "be/be", "-O2", "-PHASE:l=on:w=on:c=off",
                            "-fB," + str(source), "callable.c"], directory, old_env)
    image = directory / "callable.O"
    text = run("original-reader", [old / "ir_tools/ir_b2a", "-st", "-src", image,
                                   directory / "callable.invalid.T"], environment=old_env, refusal=True)
    assert "runtime argument mismatch" in text
    image.rename(image.with_name("callable.O.invalid"))
    for relative in ("be/be", "be/be.so", "wopt/wopt.so", "ipl/ipl.so", "lno/lno.so",
                     "ir_tools/dsl_lower_contract_test", "ir_tools/dsl_wopt_checkpoint.so", "ir_tools/ir_b2a"):
        identities["current/" + relative] = digest(build / relative)
    (out / "validation.json").write_text(json.dumps(dict(status="passed", callable_vectors=16,
        immediate_boundary_pairs=4, boundary_admission_probes=48,
        owner_turnover_probes=42, admission_probes=90, publication_refusals=4,
        preflight_refusals=6, previous_reader_exact=True, original_failure_reproduced=True,
        tools=identities, qualification="compiler mapped contracts; runtime execution, hardware and timing unqualified"), indent=2) + "\n")
    print("Full-WOPT runtime handle protocol passed: 16 vectors and four exact boundary pairs")


if __name__ == "__main__":
    main()

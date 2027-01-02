#!/usr/bin/env python3
"""Validate mandatory entry lifetime and real backend level/option boundaries.

Design: doc/AI-COMPILER-DSL-REGION-DRR1-C.md. Use real native tools and an
independently authenticated previous reader/backend; never fabricate WHIRL.
"""
import argparse
import datetime
import difflib
import hashlib
import json
import os
from pathlib import Path
import shutil
import subprocess
import time


def digest(path):
    """Join exact input, tool and output identities to the command receipt."""
    return hashlib.sha256(path.read_bytes()).hexdigest()


def main():
    """Run fresh processes, checking dispositions and real old/new output parity."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path)
    for name in ("test", "reader", "previous-reader", "backend", "previous-backend", "leaf", "leaf-source"):
        parser.add_argument("--" + name, type=Path, required=True)
    parser.add_argument("--libraries", required=True)
    parser.add_argument("--previous-libraries", required=True)
    args = parser.parse_args()
    for name in ("test", "reader", "previous_reader", "backend", "previous_backend", "leaf", "leaf_source"):
        value = getattr(args, name).resolve()
        if not value.is_file():
            parser.error("missing input/tool: " + str(value))
        setattr(args, name, value)
    output = args.output.resolve()
    output.mkdir()
    for name in ("logs", "binary", "traces", "driver"):
        (output / name).mkdir()
    commands = []

    def run(label, command, cwd=output, libraries=None, refusal=False):
        """Retain exact vectors, environment, time, output and expected exit class."""
        env = os.environ.copy()
        if libraries is not None:
            env["LD_LIBRARY_PATH"] = libraries
        tick = time.monotonic()
        started = datetime.datetime.now(datetime.timezone.utc).isoformat()
        result = subprocess.run([str(item) for item in command], cwd=cwd, env=env,
                                stdout=subprocess.PIPE, stderr=subprocess.STDOUT, check=False)
        (output / "logs" / (label + ".log")).write_bytes(result.stdout)
        commands.append(dict(label=label, command=[str(item) for item in command], cwd=str(cwd),
                             library_path=env.get("LD_LIBRARY_PATH"), started=started,
                             elapsed_seconds=time.monotonic() - tick, exit_status=result.returncode,
                             expected="nonzero refusal" if refusal else "zero"))
        (output / "commands.json").write_text(json.dumps(commands, indent=2) + "\n")
        if (result.returncode == 0) == refusal:
            raise RuntimeError(label + " unexpected exit; see retained log")
        return result.stdout.decode(errors="replace")

    native_text = run("native", [args.test, "produce", output / "binary"])
    if "ENTRY ALL PASS" not in native_text:
        raise RuntimeError("native matrix did not finish")
    images = {}
    for image in sorted((output / "binary").glob("*.B")):
        expected = 3 if image.stem.startswith("malformed.") else 2 if image.stem.startswith("strict.") else 0
        run("mapped-" + image.stem, [args.test, "read", image, str(expected)])
        trace = output / "traces" / (image.stem + ".T")
        run("dump-" + image.stem, [args.reader, "-st", "-src", image, trace])
        images[image.name] = dict(sha256=digest(image), status=expected)
    for stem in ("ordinary", "strict"):
        before, after = (output / "traces" / (stem + suffix) for suffix in (".before.T", ".after.T"))
        delta = "".join(difflib.unified_diff(before.read_text().splitlines(True), after.read_text().splitlines(True),
                                            fromfile=before.name, tofile=after.name))
        (output / "traces" / (stem + ".before-after.diff")).write_text(delta)
        if delta or (output / "binary" / (stem + ".before.B")).read_bytes() != (output / "binary" / (stem + ".after.B")).read_bytes():
            raise RuntimeError("admission/refusal mutated image: " + stem)
    before, after = output / "traces/strict.after.T", output / "traces/strict.clone.T"
    delta = "".join(difflib.unified_diff(before.read_text().splitlines(True), after.read_text().splitlines(True),
                                        fromfile=before.name, tofile=after.name))
    if not delta:
        raise RuntimeError("native clone has no observable callable/ownership change")
    (output / "traces/strict.clone.diff").write_text(delta)

    parity, refusals = [], []
    for level in range(4):
        for optional in ("off", "on"):
            flags = ["-O" + str(level), "-PHASE:l=on:w=off:c=off", "-DSL:wopt=" + optional]
            for stem in ("strict.before", "malformed.missing", "malformed.unknown"):
                label = "refuse-O" + str(level) + "-" + optional + "-" + stem
                case = output / "driver" / label
                case.mkdir()
                text = run(label, [args.backend, *flags, "-TARG:abi=lp64d:isa=rv64gc", "-fB," + str(output / "binary" / (stem + ".B")),
                                   "entry.c"], cwd=case,
                           libraries=args.libraries, refusal=True)
                if "DRR1C" not in text or "mandatory entry admission failed" not in text:
                    raise RuntimeError("failure did not occur at mandatory entry admission: " + label)
                if (case / "entry.N").exists():
                    # The established driver reserves its N file before PU
                    # admission. Keep that aborted reservation explicitly
                    # partial and prove it is not a readable terminal image.
                    partial = case / "entry.partial.N"
                    (case / "entry.N").rename(partial)
                    run("partial-" + label, [args.reader, "-st", "-src", partial,
                        case / "entry.partial.T"], cwd=case, refusal=True)
                refusals.append(label)
            # Ordinary native input must traverse the production driver exactly
            # as before; compare actual terminal WHIRL with the old backend.
            traces = []
            for version, backend, libraries in (("current", args.backend, args.libraries),
                                                ("previous", args.previous_backend, args.previous_libraries)):
                label = version + "-O" + str(level) + "-" + optional
                case = output / "driver" / label
                case.mkdir()
                shutil.copy2(args.leaf, case / "leaf.B")
                shutil.copy2(args.leaf_source, case / "leaf.c")
                run(label, [backend, *flags, "-fB,leaf.B", "leaf.c"], cwd=case, libraries=libraries)
                # Preserve a matching-stem inspection copy of the terminal N.
                shutil.copy2(case / "leaf.N", case / "leaf.terminal.B")
                trace = case / "leaf.terminal.T"
                run("dump-" + label, [args.reader, "-st", "-src", case / "leaf.terminal.B", trace], cwd=case)
                traces.append(trace)
                if version == "current":
                    (case / "previous-reader").mkdir()
                    previous_trace = case / "previous-reader/leaf.terminal.T"
                    run("old-reader-" + label, [args.previous_reader, "-st", "-src", case / "leaf.terminal.B", previous_trace], cwd=case)
                    if previous_trace.read_bytes() != trace.read_bytes():
                        raise RuntimeError("previous reader terminal mismatch: " + label)
            delta = "".join(difflib.unified_diff(traces[1].read_text().splitlines(True), traces[0].read_text().splitlines(True),
                                                fromfile="previous/leaf.terminal.T", tofile="current/leaf.terminal.T"))
            (output / "driver" / ("O" + str(level) + "-" + optional + ".previous-current.diff")).write_text(delta)
            if delta:
                raise RuntimeError("ordinary legacy driver behavior differs at O" + str(level) + " wopt=" + optional)
            parity.append(dict(level=level, optional_preopt=optional, terminal_sha256=digest(traces[0].with_suffix(".B"))))
    summary = dict(status="passed", native_checks=native_text.count("ENTRY PASS "), images=images,
                   mandatory_driver_refusals=refusals, legacy_driver_parity=parity, commands=commands,
                   tools={name: digest(getattr(args, name)) for name in
                          ("test", "reader", "previous_reader", "backend", "previous_backend")},
                   input_sha256=digest(args.leaf), qualification="focused native/mapped and backend compatibility; no strict-profile execution, producer migration or hardware claim")
    (output / "validation.json").write_text(json.dumps(summary, indent=2) + "\n")
    print("DRR1-C validation passed: " + str(output))


if __name__ == "__main__":
    main()

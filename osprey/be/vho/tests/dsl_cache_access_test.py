#!/usr/bin/env python3
"""Run DRR1-D native/mapped cache-authority tests with real WHIRL tools.

Design: doc/AI-COMPILER-DSL-REGION-DRR1-D.md. Preserve exact commands, images,
source-interleaved dumps and raw diffs. No append, GPU or timing qualification.
"""
import argparse
import datetime
import difflib
import hashlib
import json
import os
from pathlib import Path
import subprocess
import time


def digest(path):
    """Identify exact tool, binary and inspection bytes in the receipt."""
    return hashlib.sha256(path.read_bytes()).hexdigest()


def main():
    """Produce genuine images and independently reopen each expected disposition."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path)
    parser.add_argument("--test", type=Path, required=True)
    parser.add_argument("--reader", type=Path, required=True)
    parser.add_argument("--backend", type=Path)
    parser.add_argument("--libraries")
    args = parser.parse_args()
    if (args.backend is None) != (args.libraries is None):
        parser.error("--backend and --libraries must be supplied together")
    if args.backend is not None:
        args.backend = args.backend.resolve()
        if not args.backend.is_file():
            parser.error("missing backend")
    for name in ("test", "reader"):
        value = getattr(args, name).resolve()
        if not value.is_file():
            parser.error("missing native tool: " + str(value))
        setattr(args, name, value)
    output = args.output.resolve()
    output.mkdir()
    for name in ("logs", "binary", "traces"):
        (output / name).mkdir()
    commands = []

    def run(label, command, cwd=output, refusal=False):
        """Retain failures as well as successful command vectors and process output."""
        started = datetime.datetime.now(datetime.timezone.utc).isoformat()
        tick = time.monotonic()
        env = os.environ.copy()
        if args.libraries is not None:
            env["LD_LIBRARY_PATH"] = args.libraries
        result = subprocess.run([str(item) for item in command], cwd=cwd, env=env,
                                stdout=subprocess.PIPE, stderr=subprocess.STDOUT, check=False)
        (output / "logs" / (label + ".log")).write_bytes(result.stdout)
        commands.append(dict(label=label, command=[str(item) for item in command], cwd=str(cwd),
                             library_path=env.get("LD_LIBRARY_PATH"), started=started,
                             elapsed_seconds=time.monotonic() - tick, exit_status=result.returncode,
                             expected="nonzero refusal" if refusal else "zero"))
        (output / "commands.json").write_text(json.dumps(commands, indent=2) + "\n")
        if (result.returncode == 0) == refusal:
            raise RuntimeError(label + " failed; see retained log")
        return result.stdout.decode(errors="replace")

    native = run("native", [args.test, "produce", output / "binary"])
    if "CACHE ALL PASS" not in native:
        raise RuntimeError("native matrix did not finish")
    images = {}
    for image in sorted((output / "binary").glob("*.B")):
        stem = image.stem
        expected = (3 if stem.startswith("malformed.") else
                    2 if stem in ("attachment.before", "attachment.refused", "legacy.before", "legacy.after", "multilayer", "result.unproved") else
                    1 if stem in ("denied.before", "denied.after", "extra.use", "swapped", "legacy.denied", "legacy.unbound", "crosslayer", "return.denied") else 0)
        run("mapped-" + stem, [args.test, "read", image, str(expected), "3" if stem == "return.allowed" else "2" if expected == 0 else "0"])
        trace = output / "traces" / (stem + ".T")
        run("dump-" + stem, [args.reader, "-st", "-src", image, trace])
        images[image.name] = dict(sha256=digest(image), trace_sha256=digest(trace), status=expected)
    comparisons = [("readonly.before", "readonly.after", False),
                   ("denied.before", "denied.after", False),
                   ("legacy.before", "legacy.after", False),
                   ("attachment.before", "attachment.refused", False),
                   ("attachment.before", "attachment.after", True)]
    for before, after, changed in comparisons:
        left, right = (output / "traces" / (stem + ".T") for stem in (before, after))
        delta = "".join(difflib.unified_diff(left.read_text().splitlines(True), right.read_text().splitlines(True),
                                            fromfile=left.name, tofile=right.name))
        (output / "traces" / (before + "-" + after + ".diff")).write_text(delta)
        different = (output / "binary" / (before + ".B")).read_bytes() != (output / "binary" / (after + ".B")).read_bytes()
        if bool(delta) != changed or different != changed:
            raise RuntimeError("unexpected image mutation boundary: " + before + " -> " + after)
    refusals = []
    if args.backend is not None:
        (output / "driver").mkdir()
        for level in range(4):
            for optional in ("off", "on"):
                for stem in ("readonly.before", "denied.before", "legacy.before"):
                    label = "refuse-O" + str(level) + "-" + optional + "-" + stem
                    case = output / "driver" / label
                    case.mkdir()
                    text = run(label, [args.backend, "-O" + str(level), "-PHASE:l=on:w=off:c=off",
                        "-DSL:wopt=" + optional, "-TARG:abi=lp64d:isa=rv64gc",
                        "-fB," + str(output / "binary" / (stem + ".B")), "cache.c"], cwd=case, refusal=True)
                    if "mandatory entry admission failed" not in text or "DRR1C" not in text:
                        raise RuntimeError("unexpected driver refusal: " + label)
                    if stem == "denied.before" and "actual cache read is outside its declared operation grant" not in text:
                        raise RuntimeError("grant denial did not reach mandatory driver gate")
                    if stem == "legacy.before" and "legacy Attention v2 lacks" not in text:
                        raise RuntimeError("legacy v2 did not retain explicit unsupported contract")
                    if (case / "cache.N").exists():
                        partial = case / "cache.partial.N"
                        (case / "cache.N").rename(partial)
                        run("partial-" + label, [args.reader, "-st", "-src", partial,
                            case / "cache.partial.T"], cwd=case, refusal=True)
                    refusals.append(label)
    summary = dict(status="passed", native_checks=native.count("CACHE PASS "), images=images,
                   comparisons=comparisons, mandatory_driver_refusals=refusals, commands=commands,
                   tools={name: digest(getattr(args, name)) for name in ("test", "reader", "backend") if getattr(args, name) is not None},
                   qualification="typed identity and independent read/effect permission preflight only; legacy v2 append, full decoder admission, writable alias/freshness and GPU timing remain unproved")
    (output / "validation.json").write_text(json.dumps(summary, indent=2) + "\n")
    print("DRR1-D validation passed: " + str(output))


if __name__ == "__main__":
    main()

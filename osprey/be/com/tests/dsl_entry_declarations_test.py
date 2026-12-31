#!/usr/bin/env python3
"""Run DRR1-A native/mapped contracts and retain paired WHIRL inspection.

Design: doc/AI-COMPILER-DSL-REGION-DRR1-A.md. This driver orchestrates real
compiler services; it does not implement a second declaration verifier.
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
    """Identify the exact retained tool or image bytes."""
    return hashlib.sha256(path.read_bytes()).hexdigest()


def main():
    """Use a fresh evidence directory and fail closed on any native/test error."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path)
    parser.add_argument("--test", default=os.environ.get("OPEN64_DSL_ENTRY_TEST"))
    parser.add_argument("--reader", default=os.environ.get("OPEN64_IR_B2A"))
    parser.add_argument("--previous-reader", default=os.environ.get("OPEN64_PREVIOUS_IR_B2A"))
    args = parser.parse_args()
    if not args.test or not args.reader:
        parser.error("--test and --reader (or corresponding environment variables) are required")
    test, reader = Path(args.test).resolve(), Path(args.reader).resolve()
    previous = Path(args.previous_reader).resolve() if args.previous_reader else None
    for tool in (test, reader, previous):
        if tool is not None and not tool.is_file():
            parser.error("missing tool: " + str(tool))
    output = args.output.resolve()
    output.mkdir()  # Existing output is never truncated or reused.
    logs, images, traces = (output / name for name in ("logs", "binary", "traces"))
    for directory in (logs, images, traces):
        directory.mkdir()
    commands = []

    def run(label, command):
        """Record complete command output, elapsed time and actual exit status."""
        started = datetime.datetime.now(datetime.timezone.utc).isoformat()
        tick = time.monotonic()
        result = subprocess.run([str(item) for item in command], stdout=subprocess.PIPE,
                                stderr=subprocess.STDOUT, check=False)
        (logs / (label + ".log")).write_bytes(result.stdout)
        commands.append(dict(label=label, command=[str(item) for item in command],
                             started=started, elapsed_seconds=time.monotonic() - tick,
                             exit_status=result.returncode))
        (output / "commands.json").write_text(json.dumps(commands, indent=2) + "\n")
        if result.returncode != 0:
            raise RuntimeError(label + " failed; see " + str(logs / (label + ".log")))
        return result.stdout.decode(errors="replace")

    run("native", [test, "produce", images])
    for stem, count in (("before", 0), ("declared", 1)):
        run("mapped-" + stem, [test, "read", images / ("entry." + stem + ".B"), count])
    run("mapped-clone", [test, "read", images / "entry.after.B", 3, images / "entry.mapped.B"])
    run("mapped-reopen", [test, "read", images / "entry.mapped.B", 3])
    for stem in ("before", "declared", "after", "mapped"):
        run("ascii-" + stem, [reader, "-st", "-src", images / ("entry." + stem + ".B"),
                              traces / ("entry." + stem + ".T")])
    text = {stem: (traces / ("entry." + stem + ".T")).read_text()
            for stem in ("before", "declared", "after", "mapped")}
    for stem, count in (("before", 0), ("declared", 1), ("after", 2), ("mapped", 3)):
        # Count native directive lines only, excluding interleaved source text.
        actual = sum("# DSL_ENTRY_PROFILE," in line and line.lstrip().startswith("PRAGMA ")
                     for line in text[stem].splitlines())
        if actual != count or "<invalid-pragma>" in text[stem]:
            raise RuntimeError("unexpected ASCII declaration census: " + stem)
    for before, after in (("before", "declared"), ("declared", "after"), ("before", "after")):
        delta = difflib.unified_diff(text[before].splitlines(True), text[after].splitlines(True),
                                     fromfile="entry." + before + ".T", tofile="entry." + after + ".T")
        (traces / ("entry." + before + "-" + after + ".diff")).write_text("".join(delta))
    previous_status = "unverified: previous reader not supplied"
    if previous is not None:
        run("previous-legacy", [previous, "-st", "-src", images / "entry.before.B",
                                traces / "entry.previous.T"])
        if (traces / "entry.previous.T").read_bytes() != (traces / "entry.before.T").read_bytes():
            raise RuntimeError("legacy ASCII changed relative to previous reader")
        previous_status = "passed: legacy image and ASCII exact; private declarations require matching readers"
    summary = dict(status="passed", schema_version=1, commands=commands,
                   tools={str(tool): digest(tool) for tool in (test, reader, previous) if tool},
                   images={path.name: digest(path) for path in sorted(images.glob("*.B"))},
                   previous_reader=previous_status,
                   ascii_roundtrip="unsupported by existing ir_a2b with native symbol tables; inspection only",
                   later_gates_open=["DRR1-B executable interface proof", "DRR1-C mandatory dispatch/consumption",
                                     "DRR1-D state authority", "legacy producer migration"])
    (output / "validation.json").write_text(json.dumps(summary, indent=2) + "\n")
    print("DRR1-A native/mapped/clone/ASCII contracts passed: " + str(output))


if __name__ == "__main__":
    main()

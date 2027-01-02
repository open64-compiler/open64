#!/usr/bin/env python3
"""Inspect real DRR2 source-note images with matching and previous readers.

The native fixture owns all WN construction. This process checks mapped
compatibility and raw differences; it never fabricates or normalizes WHIRL.
Design: doc/AI-COMPILER-DSL-REGION-DRR2.md.
"""
import argparse
import datetime
import os
import time
import difflib
import hashlib
import json
from pathlib import Path
import subprocess


def main():
    """Require fresh output and retain every exact native command and artifact."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path)
    for name in ("test", "reader", "previous-reader"):
        parser.add_argument("--" + name, type=Path, required=True)
    args = parser.parse_args()
    for name in ("test", "reader", "previous_reader"):
        tool = getattr(args, name).resolve()
        if not tool.is_file():
            parser.error("missing native tool: " + str(tool))
        setattr(args, name, tool)
    output = args.output.resolve()
    output.mkdir()
    for name in ("binary", "traces", "logs"):
        (output / name).mkdir()
    (output / "traces/previous").mkdir()
    commands = []

    def run(label, command):
        """Keep real process output/status, including any unexpected failure."""
        command = [str(item) for item in command]
        started = datetime.datetime.now(datetime.timezone.utc).isoformat()
        tick = time.monotonic()
        result = subprocess.run(command, stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
        (output / "logs" / (label + ".log")).write_bytes(result.stdout)
        commands.append(dict(label=label, command=command, exit_status=result.returncode,
                             started=started, elapsed_seconds=time.monotonic() - tick,
                             library_path=os.environ.get("LD_LIBRARY_PATH")))
        (output / "commands.json").write_text(json.dumps(commands, indent=2) + "\n")
        if result.returncode:
            raise RuntimeError(label + " failed; see retained log")
        return result.stdout.decode(errors="replace")

    text = run("native", [args.test.resolve(), output / "binary"])
    if "NOTE ALL PASS" not in text:
        raise RuntimeError("native source-note tests did not finish")
    images = {}
    for image in sorted((output / "binary").glob("*.B")):
        current = output / "traces" / (image.stem + ".T")
        previous = output / "traces/previous" / current.name
        run("current-" + image.stem, [args.reader.resolve(), "-st", "-src", image, current])
        run("previous-" + image.stem, [args.previous_reader.resolve(), "-st", "-src", image, previous])
        if current.read_bytes() != previous.read_bytes():
            raise RuntimeError("previous-reader disagreement: " + image.name)
        images[image.name] = hashlib.sha256(image.read_bytes()).hexdigest()
    for before, after, changed in (("before", "refused", False), ("before", "after", True), ("after", "stripped", True)):
        left, right = (output / "traces" / ("comments." + stem + ".T") for stem in (before, after))
        delta = "".join(difflib.unified_diff(left.read_text().splitlines(True), right.read_text().splitlines(True),
                                            fromfile=left.name, tofile=right.name))
        (output / "traces" / ("comments." + before + "-" + after + ".diff")).write_text(delta)
        binary_changed = images["comments." + before + ".B"] != images["comments." + after + ".B"]
        if bool(delta) != changed or binary_changed != changed:
            raise RuntimeError("unexpected native construction/refusal change")
    summary = dict(status="passed", checks=text.count("NOTE PASS "), images=images, commands=commands,
                   qualification="native descriptive notes, refusal and previous-reader compatibility; no CNN migration or numeric execution claim")
    (output / "validation.json").write_text(json.dumps(summary, indent=2) + "\n")
    print("DRR2 native note compatibility passed")


if __name__ == "__main__":
    main()

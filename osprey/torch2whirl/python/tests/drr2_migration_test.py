#!/usr/bin/env python3
"""Qualify paired DRR2 native CNN artifacts through independent compiler readers.

Raw B/T evidence stays intact. Source signatures/eager outputs supplement
native gatekeeper, definition/operand and call-ABI joins; neither a zero wrapper
count nor frontend metadata alone proves the migration. Design:
doc/AI-COMPILER-DSL-REGION-DRR2.md.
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
import sys
import time


def digest(path):
    """Identify exact binary, source or side-payload bytes."""
    return hashlib.sha256(path.read_bytes()).hexdigest()


def main():
    """Run each producer and matching inspector in its own process/fresh folder."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path)
    for name in ("reader", "previous-reader", "auditor"):
        parser.add_argument("--" + name, type=Path, required=True)
    parser.add_argument("--capture", type=Path, default=Path(__file__).with_name("drr2_native_capture.py"))
    args = parser.parse_args()
    for name in ("reader", "previous_reader", "auditor", "capture"):
        tool = getattr(args, name).resolve()
        if not tool.is_file():
            parser.error("missing native input/tool: " + str(tool))
        setattr(args, name, tool)
    output = args.output.resolve(); output.mkdir()
    for name in ("captures", "logs", "pairs"):
        (output / name).mkdir()
    commands, results = [], {}

    def run(label, command, expected_status=0):
        """Keep exact commands, status, environment, time and complete diagnostics."""
        command = [str(item) for item in command]
        tick = time.monotonic(); started = datetime.datetime.now(datetime.timezone.utc).isoformat()
        result = subprocess.run(command, stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
        (output / "logs" / (label + ".log")).write_bytes(result.stdout)
        commands.append(dict(label=label, command=command, started=started, elapsed_seconds=time.monotonic()-tick,
                             exit_status=result.returncode, pythonpath=os.environ.get("PYTHONPATH"),
                             library_path=os.environ.get("LD_LIBRARY_PATH")))
        (output / "commands.json").write_text(json.dumps(commands, indent=2) + "\n")
        if result.returncode != expected_status:
            raise RuntimeError(label + " failed; see retained log")
        return result.stdout.decode(errors="replace")

    for case in ("identity", "projection", "bottleneck", "renamed", "ordinary", "extra-consumer", "nonmatching", "callable"):
        variants = [("native", "normal"), ("native", "none"), ("native", "misleading")]
        if case not in ("extra-consumer", "nonmatching"):
            variants.insert(0, ("legacy", "normal"))
        if case == "callable":
            variants = [("legacy", "normal")]
            refused = output / "captures/callable-native-refused"
            diagnostic = run("refuse-native-callable", [sys.executable, args.capture, refused,
                "--case", case, "--mode", "native"], expected_status=1)
            if "owner-scoped ST metadata" not in diagnostic or (refused / "cnn.B").exists():
                raise RuntimeError("native callable refusal did not preserve the publication boundary")
        for mode, notes in variants:
            key = case + "-" + mode + "-" + notes
            directory = output / "captures" / key
            run("capture-" + key, [sys.executable, args.capture, directory, "--case", case, "--mode", mode, "--notes", notes])
            image = directory / "cnn.B"; trace = directory / "cnn.T"
            run("inspect-" + key, [args.reader, "-st", "-src", image, trace])
            (directory / "previous").mkdir()
            previous = directory / "previous/cnn.T"
            run("old-reader-" + key, [args.previous_reader, "-st", "-src", image, previous])
            if trace.read_bytes() != previous.read_bytes():
                raise RuntimeError("previous-reader mismatch: " + key)
            structure = run("structure-" + key, [args.auditor, image, "structure"])
            (directory / "structure.txt").write_text(structure)
            rows = run("regions-" + key, [args.auditor, image, "regions"])
            (directory / "regions.txt").write_text(rows)
            row_census = re.findall(r"^REGION_ROWS owner=\S+ bytes=(\d+) interfaces=(\d+)$", rows, re.M)
            if not row_census or "AUDIT COMPLETE" not in rows:
                raise RuntimeError("persisted region census did not complete: " + key)
            if mode == "native" and any(int(size) or int(count) for size, count in row_census):
                raise RuntimeError("native construction retained region rows: " + key)
            # Source-interleaved comments and string tables are not WN regions.
            regions = len(re.findall(r"^\s*REGION \d+", trace.read_text(), re.M))
            expected = (5 if case == "callable" else 0 if case == "ordinary" else 1) if mode == "legacy" else 0
            if regions != expected:
                raise RuntimeError("unexpected actual wrapper census: " + key)
            managed_rows = len(re.findall(r"^REGION id=", rows, re.M))
            if managed_rows != expected:
                raise RuntimeError("unexpected mapped managed-region rows: " + key)
            if "AUDIT COMPLETE" not in structure:
                raise RuntimeError("native structure/ABI proof did not complete")
            results[key] = dict(directory=str(directory), image_sha256=digest(image), regions=regions,
                                persisted_region_rows=row_census,
                                managed_region_rows=managed_rows,
                                structure_sha256=digest(directory / "structure.txt"),
                                nodes=sum(line.startswith("NODE ") for line in structure.splitlines()),
                                calls=sum(line.startswith("CALL ") for line in structure.splitlines()),
                                arguments=sum(line.startswith("ARGUMENT ") for line in structure.splitlines()))
        baseline = case + ("-legacy-normal" if case == "callable" else "-native-normal")
        base = Path(results[baseline]["directory"])
        for mode, notes in variants:
            key = case + "-" + mode + "-" + notes
            directory = Path(results[key]["directory"])
            for name in ("semantic.json", "eager-output.bin", "cnn.safetensors", "structure.txt"):
                if (base / name).read_bytes() != (directory / name).read_bytes():
                    raise RuntimeError("semantic/native/ABI mismatch for " + key + " in " + name)
        if case == "callable":
            if results[baseline]["calls"] != 9 or results[baseline]["arguments"] != 129:
                raise RuntimeError("callable source argument/call census changed")
        if case not in ("extra-consumer", "nonmatching", "callable"):
            left = Path(results[case + "-legacy-normal"]["directory"])
            pair = output / "pairs" / case; pair.mkdir()
            shutil.copy2(base / "cnn.safetensors", pair / "cnn.safetensors")
            for label, directory in (("before", left), ("after", base)):
                image = pair / (case + "." + label + ".B"); shutil.copy2(directory / "cnn.B", image)
                run("paired-dump-" + case + "-" + label, [args.reader, "-st", "-src", image, image.with_suffix(".T")])
            before, after = pair / (case + ".before.T"), pair / (case + ".after.T")
            delta = "".join(difflib.unified_diff(before.read_text().splitlines(True), after.read_text().splitlines(True),
                                                fromfile=before.name, tofile=after.name))
            (pair / (case + ".before-after.diff")).write_text(delta)
            if not delta and case != "ordinary":
                raise RuntimeError("expected descriptive/wrapper representation change missing")
    summary = dict(status="passed", cases=results, commands=commands,
                   producer_variants=len(results), independent_native_structure_and_abi_parity=True,
                   native_callable="explicitly refused before publication; owner-scoped ST metadata gate remains open",
                   previous_reader_parity=True, qualification="source/mapped compiler contracts and eager references; compiler-generated execution, DRR3 FHE acceptance and timing are separate gates")
    (output / "validation.json").write_text(json.dumps(summary, indent=2) + "\n")
    print("DRR2 migration native/mapped parity passed:", len(results), "captures")


if __name__ == "__main__":
    main()

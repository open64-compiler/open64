#!/usr/bin/env python3
"""Validate DRR1-B native/mapped interfaces or an authenticated frozen corpus.

Design: doc/AI-COMPILER-DSL-REGION-DRR1-B.md. Real compiler APIs derive facts;
this driver checks independent fixture/oracle expectations and retains evidence.
"""
import argparse
import datetime
import difflib
import hashlib
import json
from pathlib import Path
import subprocess
import time


def digest(path):
    """Identify exact retained inputs, images and tools."""
    return hashlib.sha256(path.read_bytes()).hexdigest()


def main():
    """Require fresh output and real tools; never substitute a producer rerun."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("mode", choices=("native", "corpus"))
    parser.add_argument("output", type=Path)
    parser.add_argument("--test", type=Path)
    parser.add_argument("--reader", type=Path, required=True)
    parser.add_argument("--previous-reader", type=Path)
    parser.add_argument("--auditor", type=Path)
    parser.add_argument("--receipt", type=Path)
    parser.add_argument("--pins", type=Path)
    parser.add_argument("--oracles", type=Path, default=Path(__file__).with_name("dsl_executable_interface_oracles.json"))
    args = parser.parse_args()
    if args.mode == "native" and (args.test is None or args.previous_reader is None):
        parser.error("native mode requires --test and authenticated --previous-reader")
    if args.mode == "corpus" and any(value is None for value in (args.auditor, args.receipt, args.pins)):
        parser.error("corpus mode requires --auditor, --receipt and --pins")
    for tool in (args.reader, args.test, args.previous_reader, args.auditor):
        if tool is not None and not tool.is_file():
            parser.error("missing tool: " + str(tool))
    output = args.output.resolve()
    output.mkdir()  # Existing evidence is never truncated/reused.
    logs, images, traces = (output / name for name in ("logs", "binary", "traces"))
    for directory in (logs, images, traces):
        directory.mkdir()
    commands = []

    def run(label, command):
        """Retain the exact command, complete output, time and actual status."""
        tick = time.monotonic()
        started = datetime.datetime.now(datetime.timezone.utc).isoformat()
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

    summary = dict(mode=args.mode, status="passed", commands=commands,
                   tools={str(tool): digest(tool) for tool in
                          (args.reader, args.test, args.previous_reader, args.auditor) if tool})
    if args.mode == "native":
        text = run("native", [args.test, "produce", images])
        if "INTERFACE ALL PASS" not in text:
            raise RuntimeError("native fixture did not report completion")
        summary["native_checks"] = text.count("INTERFACE PASS ")
        stems = ("basic", "result", "return_value", "logical", "projection")
        previous_traces = traces / "previous"
        previous_traces.mkdir()
        for image in sorted(images.glob("*.B")):
            run("mapped-" + image.stem, [args.test, "read", image])
            trace = traces / (image.stem + ".T")
            run("dump-" + image.stem, [args.reader, "-st", "-src", image, trace])
            previous = previous_traces / (image.stem + ".T")
            run("previous-" + image.stem, [args.previous_reader, "-st", "-src", image, previous])
            if trace.read_bytes() != previous.read_bytes():
                raise RuntimeError("previous-reader dump changed: " + image.name)
        for stem in stems:
            before, after = (images / (stem + suffix) for suffix in (".before.B", ".after.B"))
            before_trace, after_trace = (traces / (stem + suffix) for suffix in (".before.T", ".after.T"))
            delta = "".join(difflib.unified_diff(before_trace.read_text().splitlines(True),
                after_trace.read_text().splitlines(True), fromfile=before_trace.name, tofile=after_trace.name))
            (traces / (stem + ".before-after.diff")).write_text(delta)
            if before.read_bytes() != after.read_bytes() or delta:
                raise RuntimeError("read-only query changed mapped image: " + stem)
        before, after = traces / "basic.after.T", traces / "basic.clone.T"
        delta = "".join(difflib.unified_diff(before.read_text().splitlines(True), after.read_text().splitlines(True),
                                           fromfile=before.name, tofile=after.name))
        if not delta:
            raise RuntimeError("clone fixture has no observable new callable")
        (traces / "basic.clone.diff").write_text(delta)
        summary["unchanged_query_pairs"] = list(stems)
        summary["images"] = {p.name: digest(p) for p in sorted(images.glob("*.B"))}
    else:
        pins = json.loads(args.pins.read_text())["receipt"]
        root = args.receipt.resolve()
        if digest(root / "receipt.json") != pins["receipt_sha256"] or digest(root / "SHA256SUMS") != pins["manifest_sha256"]:
            raise RuntimeError("frozen receipt authentication failed; do not regenerate it")
        verified = 0
        for line in (root / "SHA256SUMS").read_text().splitlines():
            expected, name = line.split(None, 1)
            path = root / name.strip().lstrip("*")
            if digest(path) != expected:
                raise RuntimeError("retained artifact differs: " + str(path))
            verified += 1
        configuration = (root / "build-config/config.log").read_text()
        if "BUILD_TARGET='X8664'" not in configuration:
            raise RuntimeError("frozen producer configuration is not the authenticated X8664 scaffold")
        pinned_cases = json.loads(args.pins.read_text())["cases"]
        oracle = json.loads(args.oracles.read_text())
        results = {}
        for case, expectation in oracle["cases"].items():
            image = root / expectation["file"]
            before_hash = digest(image)
            header = image.read_bytes()[:20]
            machine = int.from_bytes(header[18:20], "little" if header[5] == 1 else "big")
            if machine != pinned_cases[case]["elf_machine"]:
                raise RuntimeError("frozen image ELF identity changed: " + case)
            text = run("audit-" + case, [args.auditor, image])
            if "AUDIT TARGET x8664 frontend-n64" not in text:
                raise RuntimeError("frozen corpus requires the matching X8664 frontend scaffold auditor")
            pus, regions = [], []
            for line in text.splitlines():
                if not line.startswith(("PU ", "REGION ")):
                    continue
                fields = dict(item.split("=", 1) for item in line.split()[1:])
                row = {key: int(value) for key, value in fields.items()}
                if line.startswith("PU "):
                    pus.append(row["status"])
                else:
                    regions.append([row["status"], row["inputs"] if row["derived"] else None,
                                    row["results"] if row["derived"] else None])
            if pus != expectation["pu_status"] or regions != expectation["regions"] or "AUDIT COMPLETE" not in text:
                raise RuntimeError("corpus disposition oracle failed: " + case + " " + repr((pus, regions)))
            # Inspect in a separate matching-target process. Keep source images
            # in their authenticated receipt; the hash joins them to this trace.
            case_traces = traces / case
            case_traces.mkdir()
            run("dump-" + case, [args.reader, "-st", "-src", image, case_traces / (image.stem + ".T")])
            if digest(image) != before_hash:
                raise RuntimeError("audit mutated retained input: " + case)
            results[case] = dict(input=str(image), sha256=before_hash, pu_status=pus,
                                 regions=regions, reason=expectation["reason"])
        summary.update(cases=results, authenticated_manifest_files=verified,
                       pins_sha256=digest(args.pins), oracles_sha256=digest(args.oracles),
                       matching_target="X8664 frontend scaffold, n64 fixture ABI; ELF machine 10 is the existing x8664 writer placeholder. No producer regeneration or hardware execution")
    (output / "validation.json").write_text(json.dumps(summary, indent=2) + "\n")
    print("DRR1-B " + args.mode + " validation passed: " + str(output))


if __name__ == "__main__":
    main()

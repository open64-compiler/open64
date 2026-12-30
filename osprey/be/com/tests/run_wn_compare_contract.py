#!/usr/bin/env python3
"""Run MP01's native real-caller fixture and retain independently reopened IR."""

import argparse
import difflib
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import subprocess


def digest(path):
    """Identify immutable evidence bytes, not a substitute for structural tests."""
    return hashlib.sha256(path.read_bytes()).hexdigest()


def difference(left, right):
    """Keep raw mapped-IR differences; do not normalize away compiler changes."""
    return "".join(difflib.unified_diff(
        left.read_text().splitlines(True), right.read_text().splitlines(True),
        fromfile=left.name, tofile=right.name))


def main():
    """Execute fresh producers, audit calls and preserve logs even on failure."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--build-dir", type=Path, required=True)
    parser.add_argument("--output-dir", type=Path, required=True)
    parser.add_argument("--baseline-dir", type=Path)
    args = parser.parse_args()
    build, root = args.build_dir.resolve(), args.output_dir.resolve()
    root.mkdir(parents=True, exist_ok=False)
    producer = build / "osprey/targdir/ir_tools/wn_compare_contract_test"
    reader = build / "osprey/targdir/ir_tools/ir_b2a"
    commands = []
    receipt = {"schema": "mp01-contract-v1", "native_gpu": False, "status": "failed"}

    def run(command, log, environment=None):
        """Retain exact invocation/output; a failure never publishes success."""
        command = list(map(str, command))
        commands.append({"argv": command, "cwd": str(root), "environment": environment or {}})
        env = dict(os.environ)
        env.update(environment or {})
        result = subprocess.run(command, cwd=root, env=env, text=True,
                                stdout=subprocess.PIPE, stderr=subprocess.STDOUT, timeout=240)
        (root / log).write_text(result.stdout)
        if result.returncode:
            raise RuntimeError(f"{log}: exit {result.returncode}: {result.stdout}")

    try:
        invocation = [producer, "accumulation.before.B", "accumulation.after.B", "accumulation.t"]
        run(invocation, "before-producer.log", {"OPEN64_ACC_BEFORE_ONLY": "1"})
        run(invocation, "producer.log")
        trace = root / "accumulation.t.mp01.t"
        text = trace.read_text()
        cases = re.findall(r"^MP01 1 CASE (\S+) (pass|fail)$", text, re.M)
        lno = re.findall(r"^MP01 1 LNO (\d+) shared_calls=(\d+) admitted=(\d+)$", text, re.M)
        vho = re.findall(r"^MP01 1 VHO shared_calls=(\d+)$", text, re.M)
        if len(cases) != 18 or any(status != "pass" for _, status in cases):
            raise RuntimeError("missing or failing shared/native comparison case")
        if len(lno) != 4 or any(int(calls) < 1 or int(admitted) != (int(case) == 0)
                                for case, calls, admitted in lno):
            raise RuntimeError("real LNO matcher did not enter the shared API or preserve admission")
        if not vho or int(vho[0]) < 1 or "MP01 1 RESULT pass " not in text:
            raise RuntimeError("real VHO verifier did not enter the shared API")

        images = ["accumulation.before.B", "accumulation.after.B",
                  "accumulation.t.mp01.before.B", "accumulation.t.mp01.after.B"]
        for name in images:
            image = root / name
            run([reader, "-st", "-src", image.name, image.with_suffix(".T").name], name + ".reopen.log")
        no_op = difference(root / "accumulation.t.mp01.before.T", root / "accumulation.t.mp01.after.T")
        (root / "comparison.before-after.diff").write_text(no_op)
        if no_op:
            raise RuntimeError("read-only VHO comparison changed mapped WHIRL")
        (root / "accumulation.before-after.diff").write_text(difference(
            root / "accumulation.before.T", root / "accumulation.after.T"))

        if args.baseline_dir:
            baseline = root / "baseline"
            baseline.mkdir()
            for name in ("accumulation.before.B", "accumulation.after.B"):
                shutil.copy2(args.baseline_dir.resolve() / name, baseline / name)
                run([reader, "-st", "-src", baseline / name,
                     (baseline / name).with_suffix(".T")], name + ".baseline-reopen.log")
                delta = difference((baseline / name).with_suffix(".T"), (root / name).with_suffix(".T"))
                (root / (name + ".retirement.diff")).write_text(delta)
                if delta:
                    raise RuntimeError("duplicate retirement changed mapped producer output: " + name)
            receipt["pre_retirement_mapped_parity"] = True

        reports = root / "reports"
        reports.mkdir()
        header = "# What it summarizes: MP01 robustness, real shared-call evidence and read-only mapped-WHIRL parity.\n"
        summary = (header + f"cases={len(cases)} passed={len(cases)} lno_cases={len(lno)} "
                   "vho_call_path=proved comparison_diff=empty native_gpu=no\n")
        (reports / "optimization-summary.log").write_text(summary)
        (reports / "comparison.log").write_text(header + text)
        receipt.update(status="passed", cases=len(cases), lno_cases=len(lno),
                       read_only_mapped_diff="empty", producer_sha256=digest(producer),
                       reader_sha256=digest(reader), trace_sha256=digest(trace))
    finally:
        (root / "commands.json").write_text(json.dumps(commands, indent=2) + "\n")
        receipt["files"] = {str(path.relative_to(root)): digest(path)
                            for path in sorted(root.rglob("*")) if path.is_file()}
        (root / "receipt.json").write_text(json.dumps(receipt, indent=2, sort_keys=True) + "\n")
    print(json.dumps({key: value for key, value in receipt.items() if key != "files"}, sort_keys=True))


if __name__ == "__main__":
    main()

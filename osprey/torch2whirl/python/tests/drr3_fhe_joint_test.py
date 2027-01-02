"""Check DRR3 capture/conversion/projection/specialization boundaries.

Keep legacy assertions intact and exercise native note variations separately.
Long full-model materialization/publication is a subsequent acceptance lane,
not implied by this focused matrix. All tools run in independent processes.
Design: doc/AI-COMPILER-DRR3-FHE-JOINT-VALIDATION.md.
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


SOURCE_SHA256 = "1362bd7fe87a983f3842136ffb1d4cf3b59ec51309b96b49b17e1dd81c4c8e5e"
PAYLOAD_SHA256 = "3ddba0cee92d2f7e975d59a6a05d03ccd0578d798adae0e812a5ec8fcd617701"
FOLDED_SHA256 = "045a3bf1ac9967bcc8e962ec198179549e6a8beba91ba96195bae1a0452d8ffe"
RANGES_SHA256 = "f9dbcb26f22a9fb12a3bfba046504ae2b88bea81449d10e16a2cb5432c579078"


def digest(path):
    """Identify exact tool/input/output bytes; hashes do not imply acceptance."""
    return hashlib.sha256(path.read_bytes()).hexdigest()


def require(condition, message):
    """Stop on incomplete proof instead of publishing a passing summary."""
    if not condition:
        raise RuntimeError(message)


def main():
    """Run a fresh four-variant matrix with retained commands and raw boundaries."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path)
    for name in ("source", "payload", "ranges", "backend", "reader",
                 "interface-test", "auditor"):
        parser.add_argument("--" + name, required=True, type=Path)
    args = parser.parse_args()
    for name in ("source", "payload", "ranges", "backend", "reader",
                 "interface_test", "auditor"):
        path = getattr(args, name).resolve()
        require(path.is_file(), "missing input/tool: " + str(path))
        setattr(args, name, path)
    for name, expected in (("source", SOURCE_SHA256), ("payload", PAYLOAD_SHA256),
                           ("ranges", RANGES_SHA256)):
        require(digest(getattr(args, name)) == expected, "changed input: " + name)
    output = args.output.resolve()
    output.mkdir()
    (output / "logs").mkdir()
    commands = []

    def run(label, command, cwd=output, extra_env=None, refusal=False):
        """Keep exact vectors, environment, timing and diagnostics on every exit."""
        env = os.environ.copy()
        env.update(extra_env or {})
        command = [str(item) for item in command]
        started = datetime.datetime.now(datetime.timezone.utc).isoformat()
        tick = time.monotonic()
        result = subprocess.run(command, cwd=cwd, env=env,
                                stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
        (output / "logs" / (label + ".log")).write_bytes(result.stdout)
        commands.append(dict(label=label, command=command, cwd=str(cwd),
            started=started, elapsed_seconds=time.monotonic() - tick,
            exit_status=result.returncode, expected_refusal=refusal,
            extra_env=extra_env, library_path=env.get("LD_LIBRARY_PATH"),
            pythonpath=env.get("PYTHONPATH")))
        (output / "commands.json").write_text(json.dumps(commands, indent=2) + "\n")
        require((result.returncode != 0) if refusal else result.returncode == 0,
                label + " unexpected status; see retained log")
        return result.stdout.decode(errors="replace")

    def inspect(label, directory, stem):
        """Reopen into a separate traces directory to avoid `.T`/`.t` collisions."""
        trace = directory / "traces" / (stem + ".T")
        run(label, [args.reader, "-st", "-src", directory / (stem + ".B"), trace],
            cwd=directory)
        text = trace.read_text()
        require("secure_resnet20.py" in text and "def forward" in text,
                label + " lost source interleave")
        return text

    capture = Path(__file__).with_name("drr3_fhe_capture.py")
    results = {}
    structures = {}
    for label, mode, notes in (("legacy", "legacy", "normal"),
            ("native", "native", "normal"), ("native-none", "native", "none"),
            ("native-misleading", "native", "misleading")):
        directory = output / label
        run(label + "-capture", [sys.executable, capture, directory,
            "--source", args.source, "--source-sha256", SOURCE_SHA256,
            "--payload", args.payload, "--payload-sha256", PAYLOAD_SHA256,
            "--mode", mode, "--notes", notes])
        (directory / "traces").mkdir()
        shutil.copy2(args.ranges, directory / "range-manifest.json")
        source_text = inspect(label + "-source", directory, "secure_resnet20")
        require(len(re.findall(r"^FUNC_ENTRY ", source_text, re.M)) == 6,
                label + " source PU census changed")
        require(len(re.findall(r"^\s*REGION \d+", source_text, re.M)) ==
                (5 if mode == "legacy" else 0), label + " wrapper census changed")
        structure = run(label + "-structure", [args.auditor,
            directory / "secure_resnet20.B", "structure"])
        require(structure.count("\nCALL ") == 9 and
                structure.count("\nARGUMENT ") == 129, label + " call ABI changed")
        structures[label] = structure
        (directory / "structure.txt").write_text(structure)
        run(label + "-convert", [args.backend,
            "-FHE:checkpoint=secure_resnet20.fhe.B",
            "-FHE:convert=on:strict_o0=on:calibration_manifest=range-manifest.json:"
            "calibration_sha256=" + RANGES_SHA256, "secure_resnet20.B"], cwd=directory)
        inspect(label + "-converted", directory, "secure_resnet20.fhe")
        require(digest(directory / "secure_resnet20.fhe.safetensors") == FOLDED_SHA256,
                label + " changed historical folded tensor bytes")
        report = (directory / "secure_resnet20.fhe.conversion-report.txt").read_text()
        for fact in ("rewritten_values=13", "context_folds=21", "converted_tensors=42",
                     "relu_calibration_contexts=19"):
            require(fact in report.splitlines(), label + " missing " + fact)
        projected = directory / "secure_resnet20.projected.B"
        interface = run(label + "-project", [args.interface_test], extra_env=dict(
            OPEN64_FHE_INTERFACE_APPLY_INPUT=str(directory / "secure_resnet20.fhe.B"),
            OPEN64_FHE_INTERFACE_APPLY_OUTPUT=str(projected)))
        require("retired_formals=48 retired_actuals=80" in interface and
                "valid=1" in interface, label + " interface did not commit")
        inspect(label + "-projected", directory, "secure_resnet20.projected")
        audit = run(label + "-projected-audit", [args.auditor, projected, "projected"])
        joins = re.findall(r"^PROJECTED_JOIN .*direction=(\d+) ", audit, re.M)
        require(joins.count("1") == 49 and joins.count("2") == 9,
                label + " independently witnessed source projection census changed")
        run(label + "-specialize", [args.backend,
            "-DSL:pu_specialization_checkpoint=secure_resnet20.specialized.B",
            "secure_resnet20.projected.B"], cwd=directory)
        specialized = inspect(label + "-specialized", directory,
                              "secure_resnet20.specialized")
        require(len(re.findall(r"^FUNC_ENTRY ", specialized, re.M)) == 10,
                label + " complete-signature specialization census changed")
        for before, after in (("secure_resnet20", "secure_resnet20.fhe"),
                ("secure_resnet20.fhe", "secure_resnet20.projected"),
                ("secure_resnet20.projected", "secure_resnet20.specialized")):
            delta = "".join(difflib.unified_diff(
                (directory / "traces" / (before + ".T")).read_text().splitlines(True),
                (directory / "traces" / (after + ".T")).read_text().splitlines(True),
                fromfile=before + ".T", tofile=after + ".T"))
            (directory / "traces" / (before + ".to." + after + ".diff")).write_text(delta)
        results[label] = dict(mode=mode, notes=notes, source_inputs=49,
            source_results=9, folded_sha256=FOLDED_SHA256, conversion_report_sha256=
            digest(directory / "secure_resnet20.fhe.conversion-report.txt"))
    for label in ("legacy", "native-none", "native-misleading"):
        require(structures[label] == structures["native"],
                label + " executable source structure changed")
        require(results[label]["conversion_report_sha256"] ==
                results["native"]["conversion_report_sha256"],
                label + " conversion report changed")
    # Contrast the projected-only audit with canonical source tensors. Its
    # refusal must leave the source image byte-identical and publish no image.
    source = output / "native/secure_resnet20.B"
    before = digest(source)
    run("refuse-unprojected-audit", [args.auditor, source, "projected"], refusal=True)
    require(digest(source) == before, "refused audit mutated source image")
    native = output / "native"
    refusals = []
    for label, options, diagnostic in (
            ("missing-range", "", "CFHECNN-RELU-003"),
            ("bad-range-digest", ":calibration_manifest=range-manifest.json:"
             "calibration_sha256=" + "0" * 64, "CFHECNN-RELU-004")):
        text = run(label, [args.backend, "-FHE:checkpoint=" + label + ".B",
            "-FHE:convert=on:strict_o0=on" + options, "secure_resnet20.B"],
            cwd=native, refusal=True)
        require(diagnostic in text, label + " refused at an unrelated boundary")
        require(not (native / (label + ".B")).exists() and
                not (native / (label + ".B.tmp")).exists(),
                label + " published a failed image")
        refusals.append(label)
    committed = [native / name for name in ("secure_resnet20.fhe.B",
        "secure_resnet20.fhe.safetensors", "secure_resnet20.fhe.conversion-report.txt")]
    committed_hashes = [digest(path) for path in committed]
    text = run("stale-conversion", [args.backend,
        "-FHE:checkpoint=secure_resnet20.fhe.B",
        "-FHE:convert=on:strict_o0=on:calibration_manifest=range-manifest.json:"
        "calibration_sha256=" + RANGES_SHA256, "secure_resnet20.B"],
        cwd=native, refusal=True)
    require("CFHE-CHECKPOINT-006" in text and
            [digest(path) for path in committed] == committed_hashes and
            not (native / "secure_resnet20.fhe.B.tmp").exists(),
            "stale conversion changed committed artifacts")
    refusals.append("stale-conversion")
    rejected = native / "late-interface-reject.B"
    text = run("late-interface-reject", [args.interface_test], extra_env=dict(
        OPEN64_FHE_INTERFACE_APPLY_INPUT=str(native / "secure_resnet20.fhe.B"),
        OPEN64_FHE_INTERFACE_APPLY_OUTPUT=str(rejected), OPEN64_FHE_INTERFACE_REJECT_PU="5"),
        refusal=True)
    require("interface apply: PU 5" in text and "valid=0" in text and
            not rejected.exists() and not Path(str(rejected) + ".tmp").exists(),
            "late interface failure left a partial publication")
    require([digest(path) for path in committed] == committed_hashes,
            "late interface refusal changed its input")
    refusals.append("late-interface-reject")
    rejected_capture = output / "bad-source-capture"
    run("bad-source-capture", [sys.executable, capture, rejected_capture,
        "--source", args.source, "--source-sha256", "0" * 64,
        "--payload", args.payload, "--payload-sha256", PAYLOAD_SHA256,
        "--mode", "native"], refusal=True)
    require(not rejected_capture.exists(), "unauthenticated capture was published")
    refusals.append("bad-source-capture")
    (output / "validation.json").write_text(json.dumps(dict(
        status="passed", variants=results, source_structure_note_independent=True,
        publication_refusals=refusals,
        tools={name: digest(getattr(args, name)) for name in
               ("backend", "reader", "interface_test", "auditor")},
        qualification="compiler boundary matrix; full expansion/publication and "
                      "encrypted runtime qualification remain separate"), indent=2) + "\n")
    print("DRR3 FHE joint boundary matrix passed: variants=4 source_joins=49+9")


if __name__ == "__main__":
    main()

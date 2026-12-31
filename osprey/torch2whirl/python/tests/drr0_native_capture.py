"""Capture one authenticated DRR0 reference through the unchanged native API.

Run each case in a fresh process and inspect its .B in another process. This
fixture records eager CPU outputs, not execution of generated compiler code.
Design: doc/AI-COMPILER-DSL-REGION-DRR0-CAPTURE-v0.2.md.
"""

from __future__ import annotations

import argparse
import hashlib
import json
from pathlib import Path
import sys

import torch

from open64_dsc.cli import _load_python_module, _sample_input_from_spec
from open64_dsc.cli import _sample_inputs_from_module
from open64_dsc.export import export_to_whirl, save_as_whirl
from open64_dsc.options import WhirlExportOptions


def digest(data):
    """Identify exact bytes, independently of filenames or tensor formatting."""
    return hashlib.sha256(data).hexdigest()


def tensor_bytes(value):
    """Read dense CPU bytes without modifying the model or its input storage."""
    return value.detach().cpu().contiguous().numpy().tobytes()


def retain_tensors(directory, values):
    """Retain caller-named raw tensors and a shape/dtype/hash manifest."""
    directory.mkdir()
    records = []
    for ordinal, (name, value) in enumerate(values):
        data = tensor_bytes(value)
        filename = f"{ordinal:03d}.bin"
        (directory / filename).write_bytes(data)
        records.append(dict(name=name, dtype=str(value.dtype),
                            shape=list(value.shape), file=filename,
                            sha256=digest(data), bytes=len(data)))
    (directory / "manifest.json").write_text(
        json.dumps(records, indent=2, sort_keys=True) + "\n"
    )
    return records


def capture(args):
    """Pin fixture inputs before invoking the native verifier/writer once.

    Refuse an existing output directory. The standard exporter owns native
    finalization and abort; a failed capture is never reported as a baseline.
    """
    destination = args.output.resolve()
    destination.mkdir(parents=True, exist_ok=False)
    torch.set_num_threads(1)
    torch.use_deterministic_algorithms(True)
    torch.manual_seed(args.seed)
    source = args.model.resolve()
    fixture = _load_python_module(source)
    model = fixture.create_model().eval()
    inputs = _sample_inputs_from_module(fixture)
    if inputs is None:
        if not args.sample_input:
            raise ValueError("fixture requires explicit --sample-input")
        inputs = tuple(_sample_input_from_spec(spec) for spec in args.sample_input)
    inputs = tuple(inputs)
    original_inputs = [tensor_bytes(value) for value in inputs]
    input_records = retain_tensors(
        destination / "inputs", ((str(i), value) for i, value in enumerate(inputs))
    )
    weight_records = retain_tensors(destination / "weights", model.state_dict().items())
    with torch.no_grad():
        output = model(*inputs)
    outputs = output if isinstance(output, (tuple, list)) else (output,)
    output_records = retain_tensors(
        destination / "eager-outputs",
        ((str(i), value) for i, value in enumerate(outputs)),
    )
    options = WhirlExportOptions(
        entry="forward", backend="native", pu_mode=args.pu_mode,
        external_data_file=args.case + ".safetensors", verify=True,
    )
    module = export_to_whirl(model, inputs, options)
    manifest = module.to_manifest()
    (destination / "manifest.json").write_text(
        json.dumps(manifest, indent=2, sort_keys=True) + "\n"
    )
    image = destination / (args.case + ".B")
    save_as_whirl(module, str(image))
    if original_inputs != [tensor_bytes(value) for value in inputs]:
        raise AssertionError("capture or eager reference mutated fixture inputs")
    if weight_records != [dict(record, sha256=digest(tensor_bytes(value)))
                          for record, value in zip(weight_records, model.state_dict().values())]:
        raise AssertionError("capture or eager reference mutated fixture parameters")
    if not image.is_file() or not image.stat().st_size:
        raise AssertionError("native writer produced no mapped image")
    from open64_dsc import _whirl

    record = dict(
        case=args.case, source=str(source), source_sha256=digest(source.read_bytes()),
        arguments=sys.argv, python=sys.version, torch=torch.__version__,
        native_bridge=str(Path(_whirl.__file__).resolve()),
        native_bridge_sha256=digest(Path(_whirl.__file__).read_bytes()),
        seed=args.seed, cpu_threads=1, deterministic_algorithms=True,
        options=dict(entry="forward", backend="native", pu_mode=args.pu_mode,
                     external_data_file=options.external_data_file, verify=True,
                     model_name=options.model_name),
        inputs=input_records, weights=weight_records, eager_outputs=output_records,
        eager_reference_only=True, compiled_execution="not_run",
        graph_source=module.graph_source, image_sha256=digest(image.read_bytes()),
    )
    (destination / "capture.json").write_text(
        json.dumps(record, indent=2, sort_keys=True) + "\n"
    )
    print(f"native {args.case} capture passed: {image}")


def main():
    """Select a fixture and explicit capture options; propagate any failure."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--case", choices=("bottleneck", "resnet", "prefill", "decode"), required=True)
    parser.add_argument("--model", type=Path, required=True)
    parser.add_argument("--output", type=Path, required=True)
    parser.add_argument("--sample-input", action="append")
    parser.add_argument("--pu-mode", choices=("single", "multiple"), default="single")
    parser.add_argument("--seed", type=int, default=329)
    capture(parser.parse_args())
    return 0


if __name__ == "__main__":
    raise SystemExit(main())

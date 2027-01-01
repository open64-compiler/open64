"""Produce one real paired CNN capture with explicit construction/note controls.

Retain input/weight/eager-reference bytes, raw frontend manifest, source graph
facts, mapped WHIRL and side payloads. Eager CPU output is not compiler-generated
execution. Design: doc/AI-COMPILER-DSL-REGION-DRR2.md.
"""
import argparse
import hashlib
import json
from pathlib import Path
import sys
from unittest.mock import patch

import torch
from open64_dsc import export_to_whirl, save_as_whirl
from open64_dsc.cli import _load_python_module
from open64_dsc.interpreter import WhirlExportInterpreter
from open64_dsc.options import WhirlExportOptions


def tensor_record(value):
    """Describe exact dense source bytes without mutating the source tensor."""
    data = value.detach().cpu().contiguous().numpy().tobytes()
    return data, dict(dtype=str(value.dtype), shape=list(value.shape), sha256=hashlib.sha256(data).hexdigest())


def main():
    """Require a fresh destination and one source/mode per native process."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path)
    parser.add_argument("--case", choices=("identity", "projection", "bottleneck", "renamed", "ordinary", "extra-consumer", "nonmatching", "callable"), required=True)
    parser.add_argument("--mode", choices=("legacy", "native"), required=True)
    parser.add_argument("--notes", choices=("normal", "none", "misleading"), default="normal")
    args = parser.parse_args()
    output = args.output.resolve(); output.mkdir()
    torch.set_num_threads(1); torch.use_deterministic_algorithms(True); torch.manual_seed(329)
    source = Path(__file__).with_name("models") / ("secure_resnet20.py" if args.case == "callable" else "drr2_cnn.py")
    fixture = _load_python_module(source)
    model = fixture.create_model().eval() if args.case == "callable" else fixture.create_case(args.case)
    inputs = (torch.ones((1, 3, 32, 32)),) if args.case == "callable" else fixture.open64_sample_inputs()
    references = {}
    for kind, items in (("inputs", enumerate(inputs)), ("weights", model.state_dict().items())):
        directory = output / kind; directory.mkdir()
        references[kind] = []
        for ordinal, (name, value) in enumerate(items):
            data, record = tensor_record(value); filename = f"{ordinal:03d}.bin"
            (directory / filename).write_bytes(data)
            references[kind].append(dict(record, name=str(name), file=kind + "/" + filename))
    with torch.no_grad():
        eager = model(*inputs)
    data, references["eager_output"] = tensor_record(eager)
    (output / "eager-output.bin").write_bytes(data)
    original = WhirlExportInterpreter._append_source_note

    def note(interpreter, owner, text, path, line):
        """Vary descriptive text only; actual operator/binding construction stays fixed."""
        if args.notes != "none":
            original(interpreter, owner, "END misleading unpaired CNN note" if args.notes == "misleading" else text, path, line)

    options = WhirlExportOptions(backend="native", cnn_region_mode=args.mode,
        pu_mode="multiple" if args.case == "callable" else "single",
        model_name="drr2-cnn", external_data_file="cnn.safetensors")
    with patch.object(WhirlExportInterpreter, "_append_source_note", note):
        module = export_to_whirl(model, inputs, options)
    manifest = module.to_manifest()
    (output / "manifest.json").write_text(json.dumps(manifest, indent=2, sort_keys=True) + "\n")
    semantic = dict(
        operators=list(module.operators),
        graphs=[dict(name=op.name, kids=list(op.kids), attrs=dict(op.attrs), metadata=dict(op.metadata)) for op in module.graph_operators],
        values=[dict(name=v.name, type_name=v.type_name, kind=v.value_kind, metadata=dict(v.metadata)) for v in module.values],
        types=[dict(name=t.name, dtype=t.dtype, rank=t.rank, shape=t.logical_shape, descriptor=dict(t.descriptor)) for t in module.tensor_types],
        entry=dict(name=module.entry_function.name, body_markers=list(module.entry_function.body_markers)),
        payloads=[dict(tensor_key=p.tensor_key, dtype=p.dtype, shape=p.logical_shape, checksum=p.checksum) for p in module.tensor_payloads],
    )
    (output / "semantic.json").write_text(json.dumps(semantic, indent=2, sort_keys=True) + "\n")
    save_as_whirl(module, str(output / "cnn.B"))
    for record, value in zip(references["inputs"], inputs):
        assert record["sha256"] == tensor_record(value)[1]["sha256"]
    for record, value in zip(references["weights"], model.state_dict().values()):
        assert record["sha256"] == tensor_record(value)[1]["sha256"]
    from open64_dsc import _whirl
    receipt = dict(case=args.case, mode=args.mode, notes=args.notes, arguments=sys.argv,
        python=sys.version, torch=torch.__version__, native_bridge=str(_whirl.__file__),
        native_bridge_sha256=hashlib.sha256(Path(_whirl.__file__).read_bytes()).hexdigest(),
        source=str(source), source_sha256=hashlib.sha256(source.read_bytes()).hexdigest(),
        image_sha256=hashlib.sha256((output / "cnn.B").read_bytes()).hexdigest(),
        references=references, cpu_threads=1, seed=329, eager_reference_only=True,
        compiled_execution="not_run", historical_gpu_authentication="unverified", timing="unknown")
    (output / "capture.json").write_text(json.dumps(receipt, indent=2, sort_keys=True) + "\n")
    print("DRR2 native capture passed:", args.case, args.mode, args.notes)


if __name__ == "__main__":
    main()

"""Capture paired DRR3 FHE inputs from authenticated source tensor bytes.

This test producer uses the existing frontend and FHE entry builder. It changes
neither production defaults nor approved numerical/provider policy. See
doc/AI-COMPILER-DRR3-FHE-JOINT-VALIDATION.md.
"""

import argparse
import hashlib
import json
from pathlib import Path
import shutil
import struct
from unittest.mock import patch

import numpy
import torch

from fhe_resnet20_capture import _attach_fhe_contract, _load_model
from open64_dsc.export import export_to_whirl, save_as_whirl
from open64_dsc.interpreter import WhirlExportInterpreter
from open64_dsc.options import WhirlExportOptions


def authenticated_bytes(path, expected):
    """Refuse a changed retained input before loading or publishing a model."""
    data = path.read_bytes()
    if hashlib.sha256(data).hexdigest() != expected:
        raise ValueError("input SHA-256 mismatch: " + str(path))
    return data


def restore_parameters(model, data):
    """Restore exact F32 inference state; reject missing or extra tensor keys.

    Safetensors omit PyTorch's unused inference batch counters. Those counters
    remain zero and are recorded separately; no trained-checkpoint claim is
    made. All exported parameters and running statistics must match exactly.
    """
    header_size = struct.unpack("<Q", data[:8])[0]
    header_end = 8 + header_size
    if header_end > len(data):
        raise ValueError("truncated safetensors header")
    header = json.loads(data[8:header_end])
    state = model.state_dict()
    consumed = set()
    counters = []
    for name, value in state.items():
        if name.endswith(".num_batches_tracked"):
            value.zero_()
            counters.append(name)
            continue
        record = header[name]
        first, last = record["data_offsets"]
        raw = data[header_end + first:header_end + last]
        if (record["dtype"] != "F32" or record["shape"] != list(value.shape)
                or first < 0 or last < first or header_end + last > len(data)
                or len(raw) != value.numel() * 4
                or hashlib.sha256(raw).hexdigest() != record["open64_sha256"]):
            raise ValueError("invalid retained parameter: " + name)
        value.copy_(torch.from_numpy(numpy.frombuffer(raw, dtype="<f4").copy()
                                    .reshape(record["shape"])))
        consumed.add(name)
    if consumed != set(header) - {"__metadata__"}:
        raise ValueError("retained payload has unconsumed tensor keys")
    model.load_state_dict(state, strict=True)
    return counters


def main():
    """Publish one fresh legacy/native capture with independently pinned inputs."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path)
    parser.add_argument("--source", type=Path, required=True)
    parser.add_argument("--source-sha256", required=True)
    parser.add_argument("--payload", type=Path, required=True)
    parser.add_argument("--payload-sha256", required=True)
    parser.add_argument("--mode", choices=("legacy", "native"), required=True)
    parser.add_argument("--notes", choices=("normal", "none", "misleading"),
                        default="normal")
    args = parser.parse_args()
    authenticated_bytes(args.source, args.source_sha256)
    payload = authenticated_bytes(args.payload, args.payload_sha256)
    args.output.mkdir()
    source = args.output / "secure_resnet20.py"
    shutil.copyfile(args.source, source)
    torch.set_num_threads(1)
    torch.manual_seed(329)
    # Every variant loads the same authenticated pathname. Keep its source
    # identity stable instead of normalizing path differences out of evidence.
    model, inputs = _load_model(args.source)
    counters = restore_parameters(model, payload)
    options = WhirlExportOptions(
        entry="forward", backend="native", model_name="secure_resnet20",
        external_data_file="secure_resnet20.safetensors", pu_mode="multiple",
        cnn_region_mode=args.mode)
    original = WhirlExportInterpreter._append_source_note

    def note(interpreter, owner, text, path, line):
        """Vary descriptive notes without changing operators or typed bindings."""
        if args.notes != "none":
            original(interpreter, owner,
                     "END misleading unrelated CNN note" if
                     args.notes == "misleading" else text, path, line)

    with patch.object(WhirlExportInterpreter, "_append_source_note", note):
        module = export_to_whirl(model, inputs, options)
    _attach_fhe_contract(module)
    pending = args.output / ".secure_resnet20.pending.B"
    try:
        save_as_whirl(module, str(pending))
        emitted = args.output / "secure_resnet20.safetensors"
        if emitted.read_bytes() != payload:
            raise ValueError("fresh capture changed authenticated parameter payload")
        (args.output / "manifest.json").write_text(
            json.dumps(module.to_manifest(), indent=2, sort_keys=True) + "\n")
        (args.output / "capture.json").write_text(json.dumps(dict(
            mode=args.mode, notes=args.notes, source_sha256=args.source_sha256,
            payload_sha256=args.payload_sha256, payload_byte_identical=True,
            inference_only_zero_counters=counters, torch_version=torch.__version__,
            qualification="compiler capture; no encrypted runtime execution"),
            indent=2, sort_keys=True) + "\n")
        pending.rename(args.output / "secure_resnet20.B")
    finally:
        pending.unlink(missing_ok=True)


if __name__ == "__main__":
    main()

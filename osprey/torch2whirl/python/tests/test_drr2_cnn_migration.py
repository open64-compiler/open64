"""Test native CNN construction without replacing semantic or callable proofs.

Mock captures check source traversal/API routing; separate real native captures
and independent mapped readers qualify WHIRL. Design:
doc/AI-COMPILER-DSL-REGION-DRR2.md.
"""
import importlib.util
from pathlib import Path
import unittest
from unittest.mock import patch

from open64_dsc import export_to_whirl
from open64_dsc.options import WhirlExportOptions
from open64_dsc import _mock_whirl
from open64_dsc.cli import _load_python_module
from open64_dsc.interpreter import WhirlExportInterpreter


TORCH_AVAILABLE = importlib.util.find_spec("torch") is not None


def semantic_signature(module):
    """Compare actual source graph/type/metadata fields, excluding opaque handles."""
    return dict(
        operators=list(module.operators),
        graphs=[(op.name, list(op.kids), dict(op.attrs), dict(op.metadata)) for op in module.graph_operators],
        values=[(v.name, v.type_name, v.value_kind, dict(v.metadata)) for v in module.values],
        types=[(t.name, t.dtype, t.rank, t.logical_shape, dict(t.descriptor)) for t in module.tensor_types],
        procedures=[(module.entry_function.name, list(module.entry_function.body_markers))],
        payloads=[(p.tensor_key, p.dtype, p.logical_shape, p.checksum, p.data) for p in module.tensor_payloads],
    )


@unittest.skipUnless(TORCH_AVAILABLE, "PyTorch capture requires the frontend test image")
class DRR2CnnMigrationTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        """Load real source fixtures; constrain CPU execution for repeatability."""
        import torch
        torch.set_num_threads(1)
        cls.fixture = _load_python_module(Path(__file__).with_name("models") / "drr2_cnn.py")

    def capture(self, model, mode, pu_mode="single", note_mode="normal"):
        """Use actual production traversal, optionally omitting/misleading notes."""
        options = WhirlExportOptions(cnn_region_mode=mode, pu_mode=pu_mode)
        original = WhirlExportInterpreter._append_source_note

        def note(interpreter, owner, text, path, line):
            """Change optional note spelling only; semantic emission is untouched."""
            if note_mode != "none":
                original(interpreter, owner, "END misleading unmatched note" if note_mode == "misleading" else text, path, line)

        with patch.object(WhirlExportInterpreter, "_append_source_note", note):
            module = export_to_whirl(model, self.fixture.open64_sample_inputs() if pu_mode == "single" else self.resnet_input(), options)
        objects = [dict(record) for record in _mock_whirl._objects.values()]
        signature = semantic_signature(module)
        signature["procedures"] = [o["name"] for o in objects if o.get("kind") == "program_unit"]
        signature["returns"] = [
            (o["name"], [_mock_whirl._marker_name(value) for value in o.get("return_values", ())])
            for o in objects if o.get("kind") == "program_unit"
        ]
        return signature, objects

    def resnet_input(self):
        """Keep the existing callable producer's actual source input geometry."""
        import torch
        return (torch.ones((1, 3, 32, 32), dtype=torch.float32),)

    def test_identity_projection_bottleneck_and_renamed(self):
        """Both construction lanes preserve graph, payload and source metadata."""
        import torch
        for case in ("identity", "projection", "bottleneck", "renamed", "ordinary"):
            with self.subTest(case=case):
                torch.manual_seed(329)
                model = self.fixture.create_case(case)
                legacy, _ = self.capture(model, "legacy")
                native, objects = self.capture(model, "native")
                self.assertEqual(legacy, native)
                self.assertFalse(any(o.get("kind") == "region" for o in objects))
                notes = [note for o in objects for note in o.get("comments", ())]
                self.assertEqual(len(notes), 0 if case == "ordinary" else 2)

    def test_extra_consumer_remains_real_use(self):
        """An escaped middle value remains an operand in the ordinary native graph."""
        model = self.fixture.create_case("extra-consumer")
        signature, objects = self.capture(model, "native")
        self.assertEqual(signature["operators"].count("common.residual_add"), 2)
        self.assertEqual(signature["graphs"][-1][1], ["common.relu", "common.relu"])
        self.assertFalse(any(o.get("kind") == "region" for o in objects))

    def test_nonmatching_familiar_class_stays_ordinary(self):
        """A class spelling cannot require two convolutions or authorize retirement."""
        signature, objects = self.capture(self.fixture.create_case("nonmatching"), "native")
        self.assertEqual(signature["operators"], ["cnn.conv2d", "common.relu"])
        self.assertFalse(any(o.get("kind") == "region" for o in objects))

    def test_note_removal_and_misleading_spelling(self):
        """Notes cannot change source admission, operands, types, metadata or payloads."""
        model = self.fixture.create_case("identity")
        normal, _ = self.capture(model, "native")
        for mode in ("none", "misleading"):
            changed, _ = self.capture(model, "native", note_mode=mode)
            self.assertEqual(normal, changed)

    def test_existing_callable_identity_roles_and_results(self):
        """Preserve actual callable identities, roles, returns and metadata in both modes."""
        import torch
        source = _load_python_module(Path(__file__).with_name("models") / "secure_resnet20.py")
        torch.manual_seed(329)
        model = source.create_model().eval()
        legacy, old_objects = self.capture(model, "legacy", pu_mode="multiple")
        native, new_objects = self.capture(model, "native", pu_mode="multiple")
        self.assertEqual(legacy, native)
        self.assertEqual(len(native["procedures"]), 6)
        self.assertEqual(sum(o.get("kind") == "region" for o in old_objects), 5)
        fields = ("canonical_class_name", "instance_path", "context_identity", "call_ordinal", "argument_roles")
        old_calls = [tuple(o[key] for key in fields) for o in old_objects if o.get("kind") == "pu_call"]
        new_calls = [tuple(o[key] for key in fields) for o in new_objects if o.get("kind") == "pu_call"]
        self.assertEqual(old_calls, new_calls)
        self.assertEqual(len(new_calls), 9)
        self.assertEqual(sum(len(o[-1]) for o in new_calls), 129)
        self.assertFalse(any(o.get("kind") == "region" for o in new_objects))

    def test_explicit_staged_default_and_invalid_selection(self):
        """FHE legacy switching stays gated; malformed controls refuse before capture."""
        self.assertEqual(WhirlExportOptions().cnn_region_mode, "legacy")
        with self.assertRaises(ValueError):
            WhirlExportOptions(cnn_region_mode="implicit")


if __name__ == "__main__":
    unittest.main()

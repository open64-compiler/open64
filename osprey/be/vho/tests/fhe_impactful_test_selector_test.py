#!/usr/bin/env python3
"""Focused contract tests for the FHE impactful-test selector."""

from __future__ import annotations

import importlib.util
import unittest
from pathlib import Path


SCRIPT = Path(__file__).with_name("fhe_impactful_test_selector.py")
SPEC = importlib.util.spec_from_file_location("impactful_selector", SCRIPT)
if SPEC is None or SPEC.loader is None:
    raise RuntimeError("could not load impactful-test selector")
SELECTOR = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(SELECTOR)


class ImpactfulTestSelectorTest(unittest.TestCase):
    """Prove narrow selection and conservative escalation boundaries."""

    @classmethod
    def setUpClass(cls) -> None:
        """Load the same checked-in manifest used by the CLI."""

        cls.manifest = SELECTOR.load_manifest(SELECTOR.DEFAULT_MANIFEST)

    def lanes(self, *paths: str) -> set[str]:
        """Return selected lane names for explicit deterministic paths."""

        plan = SELECTOR.select_lanes(list(paths), self.manifest)
        return {lane["name"] for lane in plan["lanes"]}

    def test_documentation_does_not_select_full_model(self) -> None:
        """A prose-only change requires hygiene and no producer replay."""

        self.assertEqual(self.lanes("doc/example.md"), {"hygiene"})

    def test_auditor_reuses_retained_artifact(self) -> None:
        """An auditor change selects cached evidence, not materialization."""

        lanes = self.lanes("osprey/be/vho/tests/example_audit.py")
        self.assertEqual(lanes, {
            "artifact-audit",
            "complete-audit-format",
            "hygiene",
        })

    def test_pure_tail_plan_stays_focused(self) -> None:
        """A pure tail-plan change runs its oracle without full ResNet."""

        lanes = self.lanes("osprey/be/vho/fhe_ckks_tail_plan.cxx")
        self.assertEqual(lanes, {"hygiene", "tail-plan"})

    def test_ckks2c_collector_reuses_cached_image(self) -> None:
        """D2 collection selects focused and retained-image lanes only."""

        lanes = self.lanes(
            "osprey/be/vho/tests/fhe_ckks2c_collect_image_test.cxx"
        )
        self.assertEqual(lanes, {
            "artifact-audit",
            "ckks2c-cached-image",
            "ckks2c-collector",
            "hygiene",
        })

    def test_materializer_requires_miniature_and_final_certification(self) -> None:
        """Executable mutation selects focused, miniature, and final gates."""

        lanes = self.lanes("osprey/be/vho/fhe_ckks_tail_materialize.cxx")
        self.assertIn("tail-plan", lanes)
        self.assertIn("miniature-checkpoint", lanes)
        self.assertIn("full-s6-0c-certification", lanes)

    def test_ckks2c_group_lowering_reuses_cached_receipt(self) -> None:
        """D4 lowering reruns cached evidence without model rematerialization."""

        lanes = self.lanes("osprey/be/vho/fhe_ckks2c_lower.cxx")
        self.assertEqual(lanes, {
            "artifact-audit",
            "backend-link-boundary",
            "ckks2c-group-join",
            "ckks2c-group-lowering",
            "hygiene",
            "mapped-reopen",
        })

    def test_common_transaction_is_conservatively_broad(self) -> None:
        """A generic rewrite change reaches mapped, miniature, and full gates."""

        lanes = self.lanes("osprey/be/com/dsl_ir_rewrite.cxx")
        self.assertIn("common-ckks-transaction", lanes)
        self.assertIn("view-retirement", lanes)
        self.assertIn("mapped-reopen", lanes)
        self.assertIn("full-s6-0c-certification", lanes)

    def test_backend_numerical_contracts_select_linked_gates(self) -> None:
        """Runtime contract owners need real linked consumers, not full ResNet."""

        for stem in ("dsl_accumulation", "dsl_compute_model", "dsl_typed_simt"):
            for suffix in ("h", "cxx"):
                path = f"osprey/be/vho/{stem}.{suffix}"
                with self.subTest(path=path):
                    plan = SELECTOR.select_lanes([path], self.manifest)
                    self.assertEqual(plan["unknown_files"], [])
                    self.assertEqual({lane["name"] for lane in plan["lanes"]}, {
                        "hygiene", "backend-numerical-contracts",
                        "backend-link-boundary", "mapped-reopen",
                    })

    def test_hbt0_tooling_is_offline_only(self) -> None:
        """Exact host-tool paths run receipt/comparator tests, not compiler replay."""

        for name in ("hbt0_baseline.py", "test_hbt0_baseline.py", "hbt0_policy.json",
                     "hbt0_local_compare.py", "test_hbt0_local_compare.py",
                     "hbt0_local_baseline_pin.json"):
            path = "osprey/be/vho/tests/" + name
            with self.subTest(path=path):
                self.assertEqual(self.lanes(path), {"hygiene", "hbt0-baseline"})
                self.assertEqual(SELECTOR.select_lanes(
                    [path], self.manifest)["unknown_files"], [])

    def test_hbt0_native_contracts_reuse_frozen_producers(self) -> None:
        """Host-adapter changes require compiled contract replay, not model regeneration."""
        for name in ("hbt0_offline_contracts.py", "test_hbt0_offline_contracts.py",
                     "hbt0_host_contract.cxx", "hbt0_epilogue_review.py",
                     "hbt0_offline_policy.json"):
            path = "osprey/be/vho/tests/" + name
            with self.subTest(path=path):
                self.assertEqual(self.lanes(path), {
                    "hygiene", "hbt0-baseline", "hbt0-native-contracts"})
                self.assertEqual(SELECTOR.select_lanes(
                    [path], self.manifest)["unknown_files"], [])

    def test_unknown_production_file_escalates(self) -> None:
        """An unclassified source file can never silently skip certification."""

        plan = SELECTOR.select_lanes(["osprey/be/vho/new_pass.cxx"],
                                     self.manifest)
        lanes = {lane["name"] for lane in plan["lanes"]}
        self.assertEqual(plan["unknown_files"],
                         ["osprey/be/vho/new_pass.cxx"])
        self.assertIn("full-s6-0c-certification", lanes)

    def test_callable_image_consumers_select_reentry_oracles(self) -> None:
        """Known emission/admission consumers require real mapped/compiled replay.

        Keep generic transaction escalation for shared verifiers; classify only
        the exact read-only initializer and new harness paths as consumer work.
        """
        for path in ("osprey/be/whirl2c/init2c.cxx",
                     "osprey/be/vho/tests/dsl_callable_reentry_test.py"):
            with self.subTest(path=path):
                plan = SELECTOR.select_lanes([path], self.manifest)
                self.assertEqual(plan["unknown_files"], [])
                self.assertEqual({lane["name"] for lane in plan["lanes"]}, {
                    "hygiene", "callable-image-reentry",
                    "backend-link-boundary", "mapped-reopen"})
        self.assertIn("full-s6-0c-certification", self.lanes(
            "osprey/be/com/dsl_pu_interface_verify.cxx"))

    def test_owner_private_verifier_header_selects_transaction_gates(self) -> None:
        """The new private header reaches the same gates as its implementation."""

        private_header = "osprey/be/com/dsl_pu_interface_verify_internal.h"
        self.assertEqual(self.lanes(private_header), self.lanes(
            "osprey/be/com/dsl_pu_interface_verify.cxx"))
        self.assertEqual(SELECTOR.select_lanes(
            [private_header], self.manifest)["unknown_files"], [])

    def test_direct_object_consumers_select_link_boundary(self) -> None:
        """Reviewed frontend source lists are build wiring, not unknown code."""

        for directory in ("clang2whirl", "crayf90/sgi",
                          "jfe/libb2w/wgen-java/wgen", "kg++fe", "kgccfe",
                          "libwffi", "wgen"):
            with self.subTest(directory=directory):
                plan = SELECTOR.select_lanes(
                    ["osprey/" + directory + "/Makefile.gbase"], self.manifest)
                self.assertEqual(plan["unknown_files"], [])
                self.assertEqual({lane["name"] for lane in plan["lanes"]},
                                 {"hygiene", "backend-link-boundary"})


if __name__ == "__main__":
    unittest.main()

"""Independent HBT0 authentication and exact-comparison failure tests.

Synthetic files exercise comparator behavior only, never H20 correctness,
native binary reproducibility or historical receipt authenticity.
Design: doc/AI-COMPILER-H20-BF16-TILING-INTEGRATION-DESIGN-v0.1.md.
"""
import copy
import json
from pathlib import Path
import shutil
import tempfile
import subprocess
import sys
import unittest

import hbt0_baseline as hbt0


class BaselineGateTests(unittest.TestCase):
    """Keep protected baseline inputs independent of each mutated candidate."""

    def setUp(self):
        """Allocate disposable test-only files; never touch retained artifacts."""
        self.temp = tempfile.TemporaryDirectory()
        self.addCleanup(self.temp.cleanup)
        self.root = Path(self.temp.name)
        self.policy_sha = hbt0.sha256(hbt0.DEFAULT_POLICY)
        self.policy = hbt0.load_policy(hbt0.DEFAULT_POLICY, self.policy_sha)

    def receipt(self):
        """Create a minimal complete checksum inventory for authentication tests."""
        root = self.root / 'receipt'
        root.mkdir()
        (root / 'receipt.json').write_text('{"fixture_only":true}\n')
        (root / 'kernel.cubin').write_bytes(b'fixture-not-a-GPU-program')
        self.rehash(root)
        return root

    def rehash(self, root):
        """Inventory fixture bytes; no external receipt is changed or trusted."""
        rows = []
        for path in sorted(root.iterdir()):
            if path.name != 'SHA256SUMS':
                rows.append(hbt0.sha256(path) + '  ' + path.name)
        (root / 'SHA256SUMS').write_text('\n'.join(rows) + '\n')

    def snapshot(self, name):
        """Construct distinct role files with a complete test snapshot inventory."""
        root = self.root / name
        root.mkdir()
        data = dict(schema='open64.hbt0.snapshot.v1', case_id='fixture-only',
                    baseline_commit=self.policy['baseline_commit'],
                    policy_sha256=self.policy_sha, artifacts={})
        for role in self.policy['snapshot_roles']:
            path = root / (role + '.fixture')
            path.write_bytes(('fixture-only/' + role).encode())
            data['artifacts'][role] = dict(path=path.name, sha256=hbt0.sha256(path))
        (root / 'snapshot.json').write_text(json.dumps(data))
        return root

    def test_frozen_coverage(self):
        """Protect the chosen revision, request matrix, no-exclusion rule and pending pins."""
        self.assertEqual(self.policy['baseline_commit'], 'e4f50f87c8c26331e730512e98fdafca120935cd')
        self.assertEqual(len(self.policy['protected_requests']), 25)
        self.assertEqual(len(self.policy['historical_receipts']), 11)
        self.assertTrue(all(x['trusted_manifest_sha256'] is None for x in self.policy['historical_receipts']))
        self.assertEqual(self.policy['comparison']['exclusions'], [])

    def test_wrong_policy_pin(self):
        """A changed policy cannot authenticate itself with its own declaration."""
        with self.assertRaisesRegex(ValueError, 'policy SHA-256 mismatch'):
            hbt0.load_policy(hbt0.DEFAULT_POLICY, '0' * 64)

    def test_verified_bytes_do_not_attest_history(self):
        """Valid arbitrary hashes stay lineage-pending until independently pinned."""
        root = self.receipt()
        self.assertEqual(hbt0.audit_receipt(root, None)['status'], 'bytes_verified_lineage_pending')
        pin = hbt0.sha256(root / 'SHA256SUMS')
        report = hbt0.audit_receipt(root, pin)
        self.assertEqual(report['status'], 'manifest_authenticated')
        self.assertEqual(report['historical_case_toolchain_and_job_joins'], 'separate_review_required')

    def test_changed_receipt_bytes(self):
        """Tampering cannot pass the reused production manifest verifier."""
        root = self.receipt()
        (root / 'kernel.cubin').write_bytes(b'tampered')
        with self.assertRaises(RuntimeError):
            hbt0.audit_receipt(root, None)

    def test_wrong_manifest_pin(self):
        """Self-consistent replacement still fails the trusted manifest identity."""
        root = self.receipt()
        with self.assertRaisesRegex(ValueError, 'pin mismatch'):
            hbt0.audit_receipt(root, '0' * 64)

    def test_unsafe_manifest_paths(self):
        """Traversal, absolute, alias and separator spellings cannot escape inventory."""
        root = self.receipt()
        for name in ('../outside', '/etc/passwd', './receipt.json', 'a//b', 'a\\b'):
            with self.subTest(name=name):
                (root / 'SHA256SUMS').write_text('0' * 64 + '  ' + name + '\n')
                with self.assertRaises(ValueError):
                    hbt0.audit_receipt(root, None)

    def test_symlink_manifest_member(self):
        """Even an internally resolving symlink is not an immutable member."""
        root = self.receipt()
        (root / 'alias').symlink_to(root / 'kernel.cubin')
        self.rehash(root)
        with self.assertRaisesRegex(ValueError, 'symlink'):
            hbt0.audit_receipt(root, None)

    def test_duplicate_manifest_member(self):
        """Repeated inventory rows cannot conceal incomplete coverage."""
        root = self.receipt()
        manifest = root / 'SHA256SUMS'
        manifest.write_text(manifest.read_text() * 2)
        with self.assertRaisesRegex(ValueError, 'duplicate inventory'):
            hbt0.audit_receipt(root, None)

    def test_unlisted_file(self):
        """A positive checksum list must account for every retained regular file."""
        root = self.receipt()
        (root / 'unlisted').write_text('unverified')
        with self.assertRaisesRegex(ValueError, 'unlisted'):
            hbt0.audit_receipt(root, None)

    def test_duplicate_json(self):
        """Duplicate metadata keys are rejected before semantic interpretation."""
        path = self.root / 'duplicate.json'
        path.write_text('{"id":1,"id":2}')
        with self.assertRaisesRegex(ValueError, 'duplicate JSON'):
            hbt0.read_json(path)

    def test_nonfinite_json(self):
        """NaN and infinity cannot enter frozen metadata or thresholds."""
        for value in ('NaN', 'Infinity', '-Infinity'):
            path = self.root / 'nonfinite.json'
            path.write_text('{"value":' + value + '}')
            with self.assertRaisesRegex(ValueError, 'nonfinite'):
                hbt0.read_json(path)

    def test_exact_equality_has_limited_claim(self):
        """Byte parity reports no hardware or native repeatability acceptance."""
        before = self.snapshot('before')
        after = self.root / 'after'
        shutil.copytree(before, after)
        report = hbt0.compare_snapshots(before, after, self.policy, self.policy_sha)
        self.assertEqual(report['status'], 'artifact_bytes_equal_not_hardware_acceptance')
        self.assertEqual(report['gpu_execution'], 'not_run')
        self.assertEqual(report['native_repeatability'], 'separate_gate')

    def test_every_role_mutation(self):
        """Rehashed changes to selection, code, constants/resources or host data reject."""
        before = self.snapshot('before')
        for role in self.policy['snapshot_roles']:
            with self.subTest(role=role):
                after = self.root / ('after-' + role)
                shutil.copytree(before, after)
                manifest = after / 'snapshot.json'
                data = json.loads(manifest.read_text())
                path = after / data['artifacts'][role]['path']
                path.write_bytes(path.read_bytes() + b'/mutation')
                data['artifacts'][role]['sha256'] = hbt0.sha256(path)
                manifest.write_text(json.dumps(data))
                result = hbt0.compare_snapshots(before, after, self.policy, self.policy_sha)
                self.assertEqual(result['status'], 'hardware_requalification_required')
                self.assertEqual(result['changed_roles'], [role])

    def test_unsigned_snapshot_change(self):
        """A role change without an updated checksum is detected before comparison."""
        root = self.snapshot('before')
        (root / 'cubin.fixture').write_bytes(b'changed')
        with self.assertRaisesRegex(ValueError, 'changed role'):
            hbt0.read_snapshot(root, self.policy, self.policy_sha)

    def test_missing_role_and_empty_file(self):
        """Missing native/host evidence and empty output never become equal success."""
        root = self.snapshot('before')
        path = root / 'snapshot.json'
        data = json.loads(path.read_text())
        missing = copy.deepcopy(data)
        del missing['artifacts']['launch']
        path.write_text(json.dumps(missing))
        with self.assertRaisesRegex(ValueError, 'missing or extra'):
            hbt0.read_snapshot(root, self.policy, self.policy_sha)
        path.write_text(json.dumps(data))
        (root / 'cuda.fixture').write_bytes(b'')
        with self.assertRaisesRegex(ValueError, 'empty or changed'):
            hbt0.read_snapshot(root, self.policy, self.policy_sha)

    def test_case_identity(self):
        """A different workload cannot pass because its fixture artifact bytes match."""
        before = self.snapshot('before')
        after = self.root / 'after'
        shutil.copytree(before, after)
        path = after / 'snapshot.json'
        data = json.loads(path.read_text())
        data['case_id'] = 'other-workload'
        path.write_text(json.dumps(data))
        with self.assertRaisesRegex(ValueError, 'case identity'):
            hbt0.compare_snapshots(before, after, self.policy, self.policy_sha)

    def test_missing_originals_is_incomplete(self):
        """Missing archives remain an explicit refusal, not an empty-corpus pass."""
        result = hbt0.audit_inventory(self.root, self.policy)
        self.assertEqual(result['status'], 'incomplete')
        self.assertEqual(len(result['receipts']), 11)
        self.assertTrue(all(x['status'] == 'incomplete' for x in result['receipts']))


    def test_forbidden_exclusion(self):
        """A separately hashed candidate policy still cannot add silent exclusions."""
        path = self.root / 'policy.json'
        data = copy.deepcopy(self.policy)
        data['comparison']['exclusions'] = ['cuda']
        path.write_text(json.dumps(data))
        with self.assertRaisesRegex(ValueError, 'unsupported policy'):
            hbt0.load_policy(path, hbt0.sha256(path))

    def test_snapshot_source_and_policy(self):
        """Wrong source or numerical-policy lineage refuses before byte comparison."""
        root = self.snapshot('before')
        path = root / 'snapshot.json'
        data = json.loads(path.read_text())
        for key in ('baseline_commit', 'policy_sha256'):
            changed = copy.deepcopy(data)
            changed[key] = 'wrong'
            path.write_text(json.dumps(changed))
            with self.assertRaisesRegex(ValueError, 'snapshot identity'):
                hbt0.read_snapshot(root, self.policy, self.policy_sha)

    def test_empty_symlink_directory(self):
        """Unlisted empty directory links are refused as well as linked files."""
        root = self.receipt()
        elsewhere = self.root / 'elsewhere'
        elsewhere.mkdir()
        (root / 'alias').symlink_to(elsewhere, target_is_directory=True)
        with self.assertRaisesRegex(ValueError, 'symlink'):
            hbt0.audit_receipt(root, None)

    def test_cli_no_report_overwrite(self):
        """CLI refuses to replace retained output even when comparison is equal."""
        before = self.snapshot('before')
        after = self.root / 'after'
        shutil.copytree(before, after)
        output = self.root / 'report.json'
        output.write_text('protected')
        command = [sys.executable, '-B', str(Path(hbt0.__file__)),
                   '--policy-sha256', self.policy_sha, '--output', str(output),
                   'compare', '--left', str(before), '--right', str(after)]
        result = subprocess.run(command, capture_output=True, text=True)
        self.assertNotEqual(result.returncode, 0)
        self.assertEqual(output.read_text(), 'protected')

if __name__ == '__main__':
    unittest.main(verbosity=2)

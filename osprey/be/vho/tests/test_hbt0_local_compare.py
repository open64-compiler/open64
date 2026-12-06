"""Test local-baseline byte gates independently of compiler/GPU execution.

Fixtures cannot attest hardware. Design:
doc/AI-COMPILER-H20-BF16-TILING-INTEGRATION-DESIGN-v0.1.md.
"""
import json
from pathlib import Path
import tempfile
import subprocess
import sys
import unittest

import hbt0_local_compare as local
from hbt0_baseline import sha256


class LocalComparisonTests(unittest.TestCase):
    """Keep baseline pins separate while mutating each candidate artifact."""

    def setUp(self):
        """Create one minimal test corpus and a protected independent manifest."""
        self.temp = tempfile.TemporaryDirectory()
        self.addCleanup(self.temp.cleanup)
        self.root = Path(self.temp.name)
        self.candidate = self.root / 'candidate'
        case = self.candidate / '00'
        case.mkdir(parents=True)
        self.cuda = b'/' + b'*' * 55 + b'\n * C file translated from WHIRL Sun Dec  6 08:17:30 2026\n */\nvoid kernel() {}\n'
        files = {}
        for name in local.REQUIRED:
            path = case / name
            path.write_bytes(self.cuda if name == 'selected.cu' else ('fixture/' + name).encode())
            files[name] = dict(sha256=sha256(path))
            if name == 'selected.cu':
                files[name]['body_sha256'] = local.cuda_body_sha256(path.read_bytes())
        self.manifest = self.root / 'baseline.json'
        self.manifest.write_text(json.dumps(dict(schema='open64.hbt0.local-baseline.v1',
            lineage='new_offline_reconstruction', historical_gpu_authentication='unverified',
            gpu_timing='unverified', comparison='exact_except_first_cuda_timestamp_line',
            cases=[dict(id='00', files=files)])))
        self.pin = sha256(self.manifest)

    def compare(self):
        """Use the unchanged caller pin for every candidate comparison."""
        return local.compare_local(self.manifest, self.pin, self.candidate)

    def test_equal_is_offline_only(self):
        """Even exact whole-product equality cannot upgrade hardware evidence."""
        result = self.compare()
        self.assertEqual(result['status'], 'offline_local_repeatability_pass')
        self.assertEqual(result['gpu_execution'], 'not_run')
        self.assertEqual(result['historical_gpu_authentication'], 'unverified')
        self.assertEqual(result['gpu_timing'], 'unverified')
        self.assertFalse(result['automatic_promotion'])

    def test_only_first_timestamp_line_is_incidental(self):
        """A clock-only header change passes while source/body changes reject."""
        path = self.candidate / '00/selected.cu'
        path.write_bytes(self.cuda.replace(b'08:17:30', b'09:18:31'))
        self.assertEqual(self.compare()['incidental_timestamp_only'], ['00/selected.cu'])
        path.write_bytes(path.read_bytes().replace(b'kernel()', b'changed()'))
        self.assertEqual(self.compare()['changed'], ['00/selected.cu'])
        path.write_bytes(self.cuda + b'// C file translated from WHIRL changed\n')
        self.assertEqual(self.compare()['changed'], ['00/selected.cu'])

    def test_all_protected_bytes_reject(self):
        """IR, executable constants/resources, decisions and request changes fail."""
        for name in sorted(local.REQUIRED - {'selected.cu'}):
            with self.subTest(name=name):
                path = self.candidate / '00' / name
                original = path.read_bytes()
                path.write_bytes(original + b'changed')
                self.assertEqual(self.compare()['changed'], ['00/' + name])
                path.write_bytes(original)

    def test_missing_and_empty_evidence(self):
        """A missing role or empty ASCII dump cannot become an equality pass."""
        path = self.candidate / '00/input.T'
        path.write_bytes(b'')
        with self.assertRaisesRegex(ValueError, 'empty protected'):
            self.compare()
        path.unlink()
        with self.assertRaises(ValueError):
            self.compare()

    def test_wrong_pin(self):
        """Self-consistent replacement cannot alter an independently held pin."""
        self.manifest.write_text(self.manifest.read_text() + '\n')
        with self.assertRaisesRegex(ValueError, 'pin mismatch'):
            self.compare()

    def test_unlisted_device_product(self):
        """An additional selected image cannot be hidden outside the manifest."""
        (self.candidate / '00/extra.B').write_bytes(b'not reviewed')
        with self.assertRaisesRegex(ValueError, 'unlisted'):
            self.compare()

    def test_symlink_artifact(self):
        """Linked candidate bytes are refused even if they resolve internally."""
        path = self.candidate / '00/input.T'
        path.unlink()
        path.symlink_to('selected.T')
        with self.assertRaisesRegex(ValueError, 'symlink'):
            self.compare()

    def test_unknown_header(self):
        """Unexpected emitter formats require review instead of broad stripping."""
        (self.candidate / '00/selected.cu').write_bytes(b'// date\nvoid kernel() {}')
        with self.assertRaisesRegex(ValueError, 'unrecognized CUDA'):
            self.compare()


    def test_case_inventory_no_omissions(self):
        """An unexpected case cannot silently escape the protected finite corpus."""
        (self.candidate / '01').mkdir()
        with self.assertRaisesRegex(ValueError, 'case inventory'):
            self.compare()

    def test_historical_upgrade_rejected(self):
        """Even a separately repinned local document cannot attest H20 history."""
        data = json.loads(self.manifest.read_text())
        data['historical_gpu_authentication'] = 'verified'
        self.manifest.write_text(json.dumps(data))
        self.pin = sha256(self.manifest)
        with self.assertRaisesRegex(ValueError, 'unsupported local lineage'):
            self.compare()

    def test_cli_no_overwrite(self):
        """An otherwise equal candidate cannot replace an existing report."""
        output = self.root / 'report.json'
        output.write_text('protected')
        result = subprocess.run([sys.executable, '-B', local.__file__,
            '--baseline', str(self.manifest), '--baseline-sha256', self.pin,
            '--candidate', str(self.candidate), '--output', str(output)],
            stdout=subprocess.PIPE, stderr=subprocess.PIPE)
        self.assertNotEqual(result.returncode, 0)
        self.assertEqual(output.read_text(), 'protected')

if __name__ == '__main__':
    unittest.main(verbosity=2)

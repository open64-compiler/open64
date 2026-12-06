"""Independent HBT0 recipe/host-lifetime/cost refusal tests; fixtures are not IR.

Design: doc/AI-COMPILER-H20-BF16-TILING-INTEGRATION-DESIGN-v0.1.md.
Native selected-image and compiled adapter evidence is retained separately.
"""
import copy
import json
from pathlib import Path
import tempfile
import unittest

from hbt0_offline_contracts import cost_gate, expected_geometry, host_contract, validate_events


class OfflineContractsTests(unittest.TestCase):
    """Protect oracle boundaries and prohibit upgrading mocks into GPU evidence."""

    def setUp(self):
        """Create disposable synthetic parser files and an independent cost envelope."""
        self.temp = tempfile.TemporaryDirectory()
        self.addCleanup(self.temp.cleanup)
        self.root = Path(self.temp.name)
        request = dict(shape=[128, 128, 144], optimization=3, gemm_compute='hopper_wgmma')
        identity = 'MMA4_H_V1 M=128 N=128 K=144 threads=128 input=6 output=6 timing=unknown smem=4096'
        source = '/' + '*' * 55 + '\n * C file translated from WHIRL Sun Dec  6 08:17:30 2026\n */\n'
        source += 'extern "C" __global__ void ai_matmul_bf16(_UINT16 *a,_UINT16 *b,_UINT16 *c) {\n'
        source += '/* ' + identity + ' */\n'
        source += 'if(((blockDim).x)==128LL && ((blockDim).y)==1LL && ((blockDim).z)==1LL && ((blockIdx).x)<2LL && ((blockIdx).y)<2LL) {} }\n'
        contents = {'selected.cu': source, 'selected.T': identity + ' dtype=bfloat16 attr.accum_dtype=float32',
                    'selected.ptx': '.entry ai_matmul_bf16(.param .u64 a,.param .u64 b,.param .u64 c)',
                    'resources.log': 'Function ai_matmul_bf16:\nREG:72 STACK:128 SHARED:5120',
                    'selected.B': 'fixture-not-native-WHIRL', 'selected.cubin': 'fixture-not-native-cubin',
                    'request.json': json.dumps(request)}
        for name, value in contents.items():
            (self.root / name).write_text(value)
        self.policy = dict(warmups=1, samples=7, maximum_relative_mad=.05,
                           maximum_cpu_median_ratio=1.10, maximum_elapsed_median_ratio=1.10,
                           maximum_peak_rss_median_ratio=1.05)
        self.samples = {side: [dict(cpu=10., elapsed=12., rss_kib=50000.) for _ in range(7)]
                        for side in ('a', 'b')}

    def test_literal_recipe_geometry(self):
        """Check independent large-case CTA/thread/ring/dynamic reservations."""
        for name, literal in [
            ('hopper_wgmma_tma_producer_3', (64, 64, 160, 3, 49152, False)),
            ('hopper_wgmma_tma_tile_128x128', (128, 128, 512, 2, 65536, False)),
            ('hopper_wgmma_tma_atom_64x128', (64, 128, 128, 2, 49152, False))]:
            self.assertEqual(expected_geometry(dict(shape=[1024]*3, gemm_compute=name, optimization=3)), literal)

    def test_pilot_fallback_and_default(self):
        """K144 retains the cooperative atom; absent requests retain typed defaults."""
        self.assertEqual(expected_geometry(dict(shape=[128,128,144], optimization=3,
            gemm_compute='hopper_wgmma_tma_producer_4')), (64,64,128,0,0,False))
        for level in range(4):
            self.assertEqual(expected_geometry(dict(shape=[128,128,144], optimization=level)),
                             (0,0,1 if level<3 else 128,0,0,False))

    def test_unknown_recipe_or_shape(self):
        """No extrapolated shape or misspelled request inherits finite acceptance."""
        for shape, compute in [([128,128,144], 'hopper_wgmma_typo'), ([64,64,16], None)]:
            with self.assertRaises(ValueError):
                expected_geometry(dict(shape=shape, gemm_compute=compute, optimization=3))

    def test_host_descriptor_is_offline_only(self):
        """Native padding is charged separately while hardware claims stay unknown."""
        contract = host_contract(self.root)
        self.assertEqual(contract['grid'], [2,2,1])
        self.assertEqual(contract['static_shared_bytes'], 5120)
        self.assertEqual(contract['logical_shared_bytes'], 4096)
        self.assertEqual(contract['gpu_timing'], 'unverified')
        self.assertFalse(contract['compiler_generated_host_pu'])

    def test_representation_mutations(self):
        """Reject changed ABI, guard, grid, precision, native params and kernel entry."""
        for name, old, new in [
            ('selected.cu', '_UINT16 *a', '_UINT8 *a'),
            ('selected.cu', 'x)==128LL', 'x)==64LL'),
            ('selected.cu', 'x)<2LL', 'x)<3LL'),
            ('selected.T', 'dtype=bfloat16', 'dtype=float32'),
            ('selected.ptx', '.param .u64 c', '.param .u32 c'),
            ('resources.log', 'Function ai_matmul_bf16:', 'Function other:')]:
            path = self.root / name
            original = path.read_text()
            self.assertIn(old, original)
            path.write_text(original.replace(old, new))
            with self.assertRaises(ValueError):
                host_contract(self.root)
            path.write_text(original)

    def test_host_order_and_lifetimes(self):
        """Every transfer/launch/completion/release event is mandatory and ordered."""
        contract = dict(slots=2, max_dynamic_optin_bytes=65536)
        events = ['bind_A','upload_A','bind_B','upload_B','bind_C','encode_A','encode_B',
                  'upload_maps','setup_complete','set_dynamic_optin','launch','record_completion',
                  'wait_completion','download_C','release_C','release_B','release_A','release_maps']
        self.assertTrue(validate_events(contract, events))
        for index in range(len(events)):
            with self.assertRaises(ValueError):
                validate_events(contract, events[:index] + events[index+1:])
        wrong = events[:]
        wrong[12], wrong[13] = wrong[13], wrong[12]
        with self.assertRaises(ValueError):
            validate_events(contract, wrong)

    def test_cost_equal_pass(self):
        """The exact corpus envelope passes only with all independent samples."""
        self.assertEqual(cost_gate(self.samples, self.policy)['status'], 'passed')

    def test_each_cost_ratio_fails(self):
        """CPU, elapsed and peak-RSS limits remain independently binding."""
        for metric, ratio in [('cpu',1.11),('elapsed',1.11),('rss_kib',1.051)]:
            samples = copy.deepcopy(self.samples)
            for row in samples['b']:
                row[metric] *= ratio
            self.assertEqual(cost_gate(samples,self.policy)['status'], 'failed_ratio')

    def test_noise_is_inconclusive(self):
        """High dispersion cannot become a pass or be hidden by favorable ratios."""
        for row, value in zip(self.samples['a'], [8.,9.,10.,11.,12.,13.,14.]):
            row['cpu'] = value
        self.assertEqual(cost_gate(self.samples,self.policy)['status'], 'inconclusive_noise')

    def test_incomplete_or_invalid_samples(self):
        """Missing, nonfinite, nonpositive or boolean samples fail before statistics."""
        for value in [float('nan'),float('inf'),0.,-1.,True]:
            samples = copy.deepcopy(self.samples)
            samples['a'][0]['cpu'] = value
            with self.assertRaises(ValueError):
                cost_gate(samples,self.policy)
        self.samples['a'].pop()
        with self.assertRaises(ValueError):
            cost_gate(self.samples,self.policy)

    def test_no_relaxed_policy(self):
        """A caller cannot silently loosen any frozen acceptance threshold."""
        for key in self.policy:
            policy = dict(self.policy)
            policy[key] *= 2
            with self.assertRaises(ValueError):
                cost_gate(self.samples,policy)


if __name__ == '__main__':
    unittest.main(verbosity=2)

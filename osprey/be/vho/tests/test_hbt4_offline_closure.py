"""Independent HBT4 fail-closed audit tests; fixtures are not compiler/GPU proof.

Exercise protected bytes, inventory, source-impact and report publication, reusing
HBT0 numerical/host/cost tests. Design:
doc/AI-COMPILER-H20-BF16-TILING-INTEGRATION-PLAN-v0.1.md.
"""
import json
import shutil
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest
from unittest import mock

import hbt4_offline_closure as closure
from hbt0_baseline import audit_receipt, sha256


class ClosureTests(unittest.TestCase):
    """Keep caller-protected baselines separate from mutated candidate bytes."""

    def setUp(self):
        """Create disposable unequal roots without asserting native validity."""
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.root = Path(temp.name)
        self.left, self.right = self.root / 'baseline', self.root / 'candidate'
        self.left.mkdir()
        self.right.mkdir()
        cuda = b'/' + b'*' * 55 + b'\n * C file translated from WHIRL Sun Dec  6 08:17:30 2026\n */\nvoid kernel() {}\n'
        self.files = {'input.B': b'fixture input', 'input.T': b'fixture input text',
                      'selected.B': b'fixture selected', 'selected.T': b'fixture selected text',
                      'selected.cu': cuda, 'selected.ptx': b'add.f32',
                      'selected.cubin': b'fixture ELF constants and instructions',
                      'resources.log': b'REG:72 SHARED:4096',
                      'sass.log': b'FADD', 'compiler.log': b'execution=SIMT timing=unknown'}
        for base in (self.left, self.right):
            for name, data in self.files.items():
                (base / name).write_bytes(data)

    def compare(self):
        """Protect the complete role inventory independently of candidate files."""
        return closure.compare_case(self.left, self.right, 'fixture', self.files)

    def test_equal_is_finite_offline_preservation(self):
        """Exact byte comparison yields no GPU/timing/promotion authority."""
        result = self.compare()
        self.assertEqual(result['disposition'], 'offline_execution_preserved')
        self.assertEqual(len(result['evidence']), len(self.files))
        self.assertNotIn('gpu_timing', result)

    def test_each_semantic_role_mutation_blocks(self):
        """Instructions, constants, resources, selection, ABI and IR all bind."""
        for name, data in self.files.items():
            with self.subTest(name=name):
                path = self.right / name
                path.write_bytes(data + b'changed')
                row = self.compare()
                self.assertEqual(row['disposition'], 'hardware_requalification_required')
                self.assertEqual(row['changed'], [name])
                path.write_bytes(data)

    def test_only_frozen_timestamp_is_incidental(self):
        """No broad comment, identity or instruction normalization is allowed."""
        p = self.right / 'selected.cu'
        p.write_bytes(self.files['selected.cu'].replace(b'08:17:30', b'09:18:31'))
        row = self.compare()
        self.assertEqual(row['disposition'], 'offline_execution_preserved')
        self.assertEqual(row['incidental_timestamp_only'], ['selected.cu'])
        p.write_bytes(p.read_bytes() + b'// requested recipe changed\n')
        self.assertEqual(self.compare()['disposition'], 'hardware_requalification_required')

    def test_missing_or_empty_cannot_be_unsupported(self):
        """Every missing/empty role remains incomplete, never silently skipped."""
        for name, data in self.files.items():
            with self.subTest(name=name):
                p = self.right / name
                p.write_bytes(b'')
                self.assertEqual(self.compare()['disposition'], 'incomplete')
                p.unlink()
                self.assertEqual(self.compare()['disposition'], 'incomplete')
                p.write_bytes(data)

    def test_extra_image_and_symlink_block(self):
        """Unlisted executable state and linked artifact substitutions cannot pass."""
        p = self.right / 'extra.B'
        p.write_bytes(b'unreviewed')
        self.assertEqual(self.compare()['disposition'], 'hardware_requalification_required')
        p.unlink()
        p = self.right / 'selected.B'
        p.unlink()
        p.symlink_to(self.left / 'selected.B')
        self.assertEqual(self.compare()['disposition'], 'incomplete')

    def test_case_census_rejects_every_omission(self):
        """An omitted, repeated, renamed or unsupported-labeled case blocks closure."""
        good = [{'case': 'a'}, {'case': 'b'}]
        closure.exact_ids(good, 'case', {'a', 'b'})
        for wrong in (good[:1], good + good[:1], [{'case': 'a'}, {'case': 'unsupported'}]):
            with self.assertRaises(ValueError):
                closure.exact_ids(wrong, 'case', {'a', 'b'})

    def test_forged_pass_flags_have_no_authority(self):
        """A candidate report cannot override a changed selected image."""
        (self.right / 'report.json').write_text(json.dumps(dict(passed=True, disposition='offline_execution_preserved')))
        (self.right / 'selected.B').write_bytes(b'changed')
        self.assertEqual(self.compare()['disposition'], 'hardware_requalification_required')

    def test_receipt_repin_cannot_replace_held_pin(self):
        """Self-consistent changed content cannot authenticate a new baseline."""
        root = self.root / 'receipt'
        root.mkdir()
        (root / 'receipt.json').write_text('{}')
        (root / 'payload').write_text('before')
        manifest = root / 'SHA256SUMS'
        manifest.write_text(sha256(root / 'receipt.json') + '  receipt.json\n' + sha256(root / 'payload') + '  payload\n')
        pin = sha256(manifest)
        audit_receipt(root, pin)
        (root / 'payload').write_text('after')
        manifest.write_text(sha256(root / 'receipt.json') + '  receipt.json\n' + sha256(root / 'payload') + '  payload\n')
        with self.assertRaisesRegex(ValueError, 'pin mismatch'):
            audit_receipt(root, pin)

    def test_source_reuse_rejects_production_and_untracked_changes(self):
        """Any production delta invalidates inherited compiler evidence immediately."""
        def git_output(argv, **kwargs):
            """Model Git read results only; never invoke or mutate another repository."""
            if 'diff' in argv:
                return changed[0] + '\n'
            if 'ls-files' in argv:
                return untracked[0] + '\n'
            return closure.PRODUCER + '\n'
        changed, untracked = ['doc/AI-COMPILER-HBT4-OFFLINE-INTEGRATION-CLOSURE.md'], ['']
        with mock.patch.object(subprocess, 'check_output', side_effect=git_output), mock.patch.object(subprocess, 'run'):
            self.assertEqual(closure.audit_source(self.root)['production_inputs'], 'unchanged')
            changed[0] = 'doc/HOST-TARGET-COMPILER-DEVELOPMENT-PROTOCOL.md'
            self.assertEqual(closure.audit_source(self.root)['production_inputs'], 'unchanged')
            changed[0] = 'osprey/be/vho/dsl_lower.cxx'
            with self.assertRaisesRegex(ValueError, 'production change'):
                closure.audit_source(self.root)
            changed[0] = ''
            untracked[0] = 'osprey/be/vho/new_backend.cxx'
            with self.assertRaisesRegex(ValueError, 'production change'):
                closure.audit_source(self.root)

    def test_option_vector_is_independently_bound(self):
        """Equal products cannot authorize a different request or profile vector."""
        expected = ['compiler', '-O3', 'forced_request']
        for root in (self.left, self.right):
            (root / 'command.json').write_text(json.dumps(expected))
        closure.audit_command_pair(self.left, self.right, expected)
        (self.right / 'command.json').write_text(json.dumps(['compiler', '-O3', 'default']))
        with self.assertRaisesRegex(ValueError, 'option vector'):
            closure.audit_command_pair(self.left, self.right, expected)

    def test_host_pending_contract_is_bounded_not_a_timing_claim(self):
        """Thread scheduling may change depth within the existing simulator bound."""
        def reference(pending):
            """Construct one independently literal valid two-panel host trace."""
            return ('census ctas=1 tiles=10 issued=10 completed=10 released=10 max_pending=%d\n'
                    'reference_max_error=0 issued_pairs=10 delayed_pairs=10 released_pairs=10 max_pending=%d gpu_verified=no\n' % (pending, pending) +
                    '\n'.join('PASS H4 ordered_payload=%d elements=4096' % i for i in range(5)))
        result = closure.compare_h4_reference(reference(2), reference(1))
        self.assertEqual(result['candidate_pending'], 1)
        for bad in (reference(3), reference(0), reference(1).replace('released_pairs=10', 'released_pairs=9'),
                    reference(1).replace('reference_max_error=0', 'reference_max_error=1')):
            with self.assertRaises(ValueError):
                closure.compare_h4_reference(reference(2), bad)

    def test_failure_observer_is_not_an_IR_normalization(self):
        """Only reviewed unknown shadow rows may augment an expected failure log."""
        before = b'checkpoint failed\nno publication\n'
        work = b'AI_BF16_SHADOW 1 candidate=1 rank=shadow_only GPU_timing=unknown\n'
        cost = b'AI_BF16_SHADOW 1 COST estimate=unknown measured=0 execution=unchanged\n'
        summary = b'AI_BF16_SHADOW 1 SUMMARY nominal=0 bounded=0 execution=unchanged timing=unknown\n'
        (self.left / 'input.T').write_bytes(before)
        (self.right / 'input.T').write_bytes(work * 15 + cost * 45 + summary + before)
        result = closure.audit_failure_phase(self.left, self.right, 'pilot-checkpoint-failure')
        self.assertEqual(result['reviewed_shadow_rows'], 61)
        (self.right / 'input.T').write_bytes((self.right / 'input.T').read_bytes() + b'changed native statement\n')
        with self.assertRaises(ValueError):
            closure.audit_failure_phase(self.left, self.right, 'pilot-checkpoint-failure')

    def test_full_sdk_inputs_not_just_tool_version(self):
        """Modified headers, libdevice, extra inputs and link substitutions reject."""
        import io
        import tarfile
        sdk, archives = self.root / 'sdk', self.root / 'archives'
        (sdk / 'include').mkdir(parents=True)
        (sdk / 'lib').mkdir()
        archives.mkdir()
        package = archives / 'sdk.tar'
        with tarfile.open(package, 'w') as tar:
            for name, payload in [('include/header.h', b'header'), ('lib/libdevice', b'code')]:
                info = tarfile.TarInfo('package/' + name)
                info.size = len(payload)
                tar.addfile(info, io.BytesIO(payload))
                (sdk / name).write_bytes(payload)
            link = tarfile.TarInfo('package/lib/device-link')
            link.type = tarfile.SYMTYPE
            link.linkname = 'libdevice'
            tar.addfile(link)
        (sdk / 'lib/device-link').symlink_to('libdevice')
        (archives / 'toolchain-receipt.json').write_text(json.dumps(dict(components=[dict(relative_path='x/sdk.tar', sha256=sha256(package))])))
        self.assertEqual(closure.audit_sdk(sdk, archives)['installed_inputs'], 3)
        (sdk / 'include/header.h').write_bytes(b'changed')
        with self.assertRaisesRegex(ValueError, 'SDK input changed'):
            closure.audit_sdk(sdk, archives)
        (sdk / 'include/header.h').write_bytes(b'header')
        (sdk / 'lib/extra').write_bytes(b'unreviewed')
        with self.assertRaisesRegex(ValueError, 'inventory changed'):
            closure.audit_sdk(sdk, archives)

    def make_extra_fixture(self):
        """Prepare caller-level source-boundary data; these bytes are not native IR."""
        baseline, supplement = self.root / 'frozen', self.root / 'supplement'
        rows = []
        for name in closure.EXTRA_CASES:
            before = baseline / 'extra-boundaries' / name
            before.mkdir(parents=True)
            argv = ['compiler', name]
            (before / 'command.json').write_text(json.dumps(argv))
            (before / 'input.B').write_bytes(b'fixed input')
            (before / 'input.T').write_bytes(b'fixed input text')
            refusal = name == 'unsupported-two-op'
            (before / 'compiler.log').write_bytes(b'expects one verified dense BF16 matmul' if refusal else b'ok')
            if not refusal:
                (before / 'selected.B').write_bytes(b'fixed selected')
                (before / 'selected.T').write_bytes(b'fixed selected text')
            for side in ('a', 'b'):
                after = supplement / 'extra-pairs' / name / side
                shutil.copytree(before, after)
                (after / 'command.json').write_text(json.dumps(dict(argv=argv, returncode=2 if refusal else 0)))
            rows.append(dict(case=name))
        (supplement / 'extra-pairs/report.json').write_text(json.dumps(rows))
        return baseline, supplement

    def test_extra_caller_requires_outputs_on_both_sides(self):
        """The real extra-lane caller cannot shrink its gate by deleting both images."""
        baseline, supplement = self.make_extra_fixture()
        self.assertTrue(all(x['disposition'] == 'offline_execution_preserved'
                            for x in closure.audit_extra_cases(baseline, supplement)))
        for side in ('a', 'b'):
            folder = supplement / 'extra-pairs/pilot-explicit-unknown' / side
            (folder / 'selected.B').unlink()
            (folder / 'selected.T').unlink()
        with self.assertRaises((ValueError, OSError)):
            closure.audit_extra_cases(baseline, supplement)

    def test_extra_caller_rejects_forged_outcome_and_known_class(self):
        """Matching fresh artifacts cannot override frozen refusal or predecessor."""
        baseline, supplement = self.make_extra_fixture()
        folder = supplement / 'extra-pairs/unsupported-two-op/a'
        record = json.loads((folder / 'command.json').read_text())
        record['returncode'] = 0
        (folder / 'command.json').write_text(json.dumps(record))
        with self.assertRaisesRegex(ValueError, 'outcome changed'):
            closure.audit_extra_cases(baseline, supplement)
        record['returncode'] = 2
        (folder / 'command.json').write_text(json.dumps(record))
        for side in ('a', 'b'):
            (supplement / 'extra-pairs/pilot-explicit-unknown' / side / 'selected.B').write_bytes(b'other known class')
        with self.assertRaisesRegex(ValueError, 'frozen baseline output'):
            closure.audit_extra_cases(baseline, supplement)

    def test_fresh_record_must_include_real_integer_outcome(self):
        """A copied command without outcome or a boolean success cannot certify work."""
        expected = ['compiler', 'fixed request']
        for bad in (expected, dict(argv=expected), dict(argv=expected, returncode=False),
                    dict(argv=expected, returncode=1)):
            (self.right / 'command.json').write_text(json.dumps(bad))
            with self.assertRaises(ValueError):
                closure.audit_record(self.right, expected, 0)

    def test_f32_caller_fixes_image_and_every_tool_outcome(self):
        """Alternate/traversing images or failed reader/emitter handoffs cannot pass."""
        case = self.root / 'f32'
        case.mkdir()
        row = dict(case='joint-short', selected_image='gemm.device.B')
        commands = []
        for side in ('a', 'b'):
            cwd = '/closure/f32-closure-v4/joint-short/' + side
            for argv in [
                ['/build/osprey/targdir/ir_tools/ir_b2a', '-st', '-src', 'gemm.device.B'],
                ['/build/osprey/targdir/whirl2c/whirl2c', '-cuda', '-ft,emit.phase.trace',
                 '-CLIST:dotc_file=kernel.cu', '-fB,gemm.device.B', 'source.cu']]:
                commands.append(dict(argv=argv, returncode=0, side=side, cwd=cwd))
        path = case / 'commands.json'
        path.write_text(json.dumps(commands))
        self.assertEqual(closure.audit_f32_commands(case, row), 'gemm.device.B')
        for name in ('gemm.B', '../selected.B', '/tmp/selected.B'):
            with self.assertRaisesRegex(ValueError, 'selected image'):
                closure.audit_f32_commands(case, dict(row, selected_image=name))
        for index in range(4):
            wrong = json.loads(json.dumps(commands))
            wrong[index]['returncode'] = 1
            path.write_text(json.dumps(wrong))
            with self.assertRaisesRegex(ValueError, 'command/outcome'):
                closure.audit_f32_commands(case, row)

    def test_staged_production_change_cannot_cancel_in_worktree(self):
        """A restored working copy cannot hide a staged producer delta from reuse."""
        def git_output(argv, **kwargs):
            """Expose an index-only delta while the net working source looks clean."""
            if '--cached' in argv:
                return 'osprey/be/vho/dsl_lower.cxx\n'
            if 'diff' in argv or 'ls-files' in argv:
                return ''
            return closure.PRODUCER + '\n'
        with mock.patch.object(subprocess, 'check_output', side_effect=git_output), mock.patch.object(subprocess, 'run'):
            with self.assertRaisesRegex(ValueError, 'production change'):
                closure.audit_source(self.root)

    def test_quiet_log_exception_never_allows_empty_IR(self):
        """Frozen empty success logs remain required, and do not weaken image roles."""
        for root in (self.left, self.right):
            (root / 'quiet.log').write_bytes(b'')
        names = set(self.files) | {'quiet.log'}
        self.assertEqual(closure.compare_case(self.left, self.right, 'quiet', names, empty_logs=True)['disposition'], 'offline_execution_preserved')
        (self.right / 'selected.B').write_bytes(b'')
        self.assertEqual(closure.compare_case(self.left, self.right, 'quiet', names, empty_logs=True)['disposition'], 'incomplete')

    def test_functional_caller_preserves_all_ids_and_fixed_H4_roles(self):
        """Real functional-lane aggregation cannot collapse IDs or omit both outputs."""
        d, h, supplement = self.root / 'd', self.root / 'h', self.root / 's'
        for i in range(13):
            for root in (d, h):
                folder = root / 'f32-joint' / ('context%d' % i)
                folder.mkdir(parents=True)
                (folder / 'selected.B').write_bytes(b'fixture image')
                (folder / 'selected.T').write_bytes(b'fixture text')
        commands, pairs = [], []
        for i in range(18):
            name = 'context%d' % i
            folder = d / 'f32-h4' / name
            folder.mkdir(parents=True)
            (folder / 'selected.B').write_bytes(b'fixture image')
            (folder / 'selected.T').write_bytes(b'fixture text')
            argv = ['compiler', name]
            commands.append(dict(label='driver', cwd='/evidence/f32-h4/' + name, argv=argv, returncode=0))
            for side in ('a', 'b'):
                target = supplement / 'f32-h4-pairs' / name / side
                shutil.copytree(folder, target)
                (target / 'compiler.log').write_bytes(b'fixture success')
                (target / 'command.json').write_text(json.dumps(dict(argv=argv, returncode=0)))
            pairs.append(dict(case=name))
        (d / 'f32-h4/commands.json').write_text(json.dumps(commands))
        (supplement / 'f32-h4-pairs/report.json').write_text(json.dumps(pairs))
        reference = ('reference_max_error=0 issued_pairs=0 delayed_pairs=0 released_pairs=0 max_pending=0 gpu_verified=no\n' +
                     '\n'.join('PASS H4 ordered_payload=%d elements=4096' % i for i in range(5)))
        for root in (d, h):
            (root / 'f32-h4').mkdir(exist_ok=True)
            (root / 'f32-h4/report.json').write_text(json.dumps(dict(cases=[dict(case='ref%d' % i, device='fixture', reference=reference) for i in range(12)])))
        rows = closure.audit_functional_f32(dict(baseline=d, integrated=h), supplement)
        self.assertEqual(len(rows), 31)
        self.assertEqual(len({x['case'] for x in rows}), 31)
        self.assertIn('functional-h4/context0', {x['case'] for x in rows})
        for side in ('a', 'b'):
            (supplement / 'f32-h4-pairs/context0' / side / 'selected.B').unlink()
        with self.assertRaises((OSError, ValueError)):
            closure.audit_functional_f32(dict(baseline=d, integrated=h), supplement)

    def test_fallback_handoff_binds_trace_and_emitter(self):
        """Correct selected B cannot authorize a substituted known trace or emitter."""
        command = dict(cwd='/evidence/fallback-native-v2/fixed/b', returncode=0,
                       argv=['/build/osprey/targdir/whirl2c/whirl2c', '-cuda',
                             '-ft,emitter.phase.trace', '-CLIST:dotc_file=selected.cu',
                             '-fB,selected.B', 'source.cu'])
        closure.audit_fallback_handoff(self.right, self.left, 'fixed', 'b', [command])
        (self.right / 'selected.T').write_bytes(b'another known native class')
        with self.assertRaisesRegex(ValueError, 'handoff changed: selected.T'):
            closure.audit_fallback_handoff(self.right, self.left, 'fixed', 'b', [command])
        (self.right / 'selected.T').write_bytes(self.files['selected.T'])
        for bad in ([], [dict(command, returncode=1)], [dict(command, returncode=False)],
                    [dict(command, argv=command['argv'][:-1] + ['different.cu'])],
                    [dict(command, cwd='/evidence/fallback-native-v2/fixed/a')], [command, command]):
            with self.assertRaisesRegex(ValueError, 'emitter command/outcome changed'):
                closure.audit_fallback_handoff(self.right, self.left, 'fixed', 'b', bad)

    def test_cli_incomplete_and_no_overwrite(self):
        """Missing immutable evidence exits nonzero and cannot replace a prior report."""
        output = self.root / 'closure.json'
        cmd = [sys.executable, '-B', closure.__file__, '--review-root', str(self.root),
               '--repo', str(self.root), '--supplement', str(self.root),
               '--cuda-root', str(self.root), '--output', str(output)]
        result = subprocess.run(cmd, stdout=subprocess.PIPE, stderr=subprocess.PIPE)
        self.assertNotEqual(result.returncode, 0)
        data = output.read_bytes()
        self.assertEqual(json.loads(data)['status'], 'incomplete')
        result = subprocess.run(cmd, stdout=subprocess.PIPE, stderr=subprocess.PIPE)
        self.assertNotEqual(result.returncode, 0)
        self.assertEqual(output.read_bytes(), data)


if __name__ == '__main__':
    unittest.main(verbosity=2)

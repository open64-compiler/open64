"""Offline HBT5 receiver/lease regressions using explicitly synthetic returns.

No CUDA library, compiler, sanitizer, remote job or physical GPU is used.
Fixture PASS labels test parsers only, never hardware qualification. Contract:
doc/AI-COMPILER-HBT5-BF16-QUALIFICATION.md.
"""
import copy
from pathlib import Path
import struct
import subprocess
import sys
import tempfile
import unittest

import hbt5_contract as contract
from hbt5_contract import SIDES, TOOLS, WALL, EVENT, digest, metadata, write, sha, require
from hbt5_return import collect, review
from hbt5_worker import prepare, registration, HBT5_BACKEND
from hbt5_runner import lease_check
from gpu_test_worker_state import Store
from gpu_test_worker import identity, Worker

ROOT = Path(tempfile.mkdtemp(prefix='hbt5-offline-contract-'))


def seal(root):
    """Seal one disposable synthetic fixture; never modify durable evidence."""
    text = ''.join(sha(p)+'  '+p.relative_to(root).as_posix()+'\n'
                   for p in sorted(root.rglob('*')) if p.is_file() and p.name != 'SHA256SUMS')
    (root/'SHA256SUMS').write_text(text)
    return digest(text.encode())


def fixture(root, n=2):
    """Create reviewed-schema examples with fake native bytes for CPU checks only."""
    root.mkdir()
    def put(name, raw):
        """Persist exact fixture bytes and return the source-owned reference."""
        path = root/name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_bytes(raw)
        return dict(path=name, sha256=digest(raw))
    def json(name, value):
        """Freeze a typed fixture document using production finite JSON output."""
        write(root/name, value)
        return dict(path=name, sha256=sha(root/name))
    precision = dict(storage='bf16', operand='bf16', accumulator='f32', result='bf16', conversion='rne')
    case = dict(id='synthetic-parser-only', m=2, n=n, k=8, precision=precision,
                source_B=put('source.B', b'synthetic source B'),
                source_T=put('source.T', b'synthetic source T'), sides={}, variants=[])
    for side in SIDES:
        host = dict(abi='bf16-pointers-v1', entry='ai_matmul_bf16', grid=[1, 1, 1],
                    threads=128, dynamic_shared_bytes=0, maps=[], source_precision=precision,
                    arithmetic='ordered-f32')
        artifacts = {key: put(side+'-'+key, (side+' synthetic '+key).encode())
                     for key in contract.ARTIFACTS-{'host_contract'}}
        artifacts['host_contract'] = json(side+'-host.json', host)
        case['sides'][side] = dict(host=host, artifacts=artifacts, reassociate_permission=False)
    for index in range(2):
        a = put('a%d.bin' % index, struct.pack('<16H', *([0x3f80+index]*16)))
        b = put('b%d.bin' % index, struct.pack('<%dH' % (8*n), *([0x3f80]*(8*n))))
        output = put('reference%d.bin' % index, struct.pack('<%dH' % (2*n), *([0x4100]*(2*n))))
        references = {side: dict(kind='bf16-bits', arithmetic='ordered-f32', output=output)
                      for side in SIDES}
        oracle = dict(input_sha256=[a['sha256'], b['sha256']], precision=precision,
                      independent=True, references=references,
                      implementation=put('oracle%d.txt' % index, b'synthetic oracle identity'))
        case['variants'].append(dict(id='input%d' % index, a=a, b=b, references=references,
                                    oracle_provenance=json('oracle%d.json' % index, oracle)))
    table = dict(schema=contract.SCHEMA, gpu_device='h20_96gb', source_commit='1'*40,
                 baseline_commit='2'*40, automatic_promotion=False, search_invocations=0,
                 runner_sha256=sha(Path(__file__).with_name('hbt5_runner.py')),
                 target_runtime=dict(driver_sha256='3'*64, sanitizer_sha256='4'*64),
                 source_snapshot=put('snapshot.txt', b'synthetic snapshot'),
                 producer_receipt=put('producer.json', b'{"synthetic":true}'),
                 protected_inventory=json('protected.json', ['synthetic/execute', 'synthetic/refusal']),
                 coverage=[dict(row_id='synthetic/execute', kind='execute', case_id=case['id'],
                                offline_evidence=put('execute.txt', b'synthetic offline evidence')),
                           dict(row_id='synthetic/refusal', kind='refusal', case_id=None,
                                offline_evidence=put('refusal.txt', b'synthetic refusal evidence'))],
                 cases=[case], policy=dict(reviewed=True, reviewer='CPU fixture only', pairs=4,
                 warmup=1, repetitions=1, bootstrap=100, step_timeout_seconds=10,
                 cache='warm-resident-inputs', interval='paired-ratio-mean-bootstrap-bonferroni-v1',
                 confidence=.95, max_regression=.05, max_relative_interval=.2))
    write(root/'hbt5.json', table)
    return table, seal(root)


def fake_run(root, table, packet_id):
    """Construct synthetic data for every receiver gate, without executing kernels."""
    root.mkdir()
    (root/'logs').mkdir()
    help_text = 'check-bulk-copy error-exitcode report-api-errors racecheck-fence-proxy-async '+\
                'racecheck-memcpy-async racecheck-detect-level initcheck-address-space'
    (root/'sanitizer-help.txt').write_text(help_text)
    steps = []
    for label in ('correctness', *TOOLS, 'timing'):
        argv = ['/synthetic/python3', '/frozen/packet/tools/hbt5_runner.py', '--packet', '/frozen/packet',
                '--expected-sha256', packet_id, '--output', '/synthetic/run/'+label,
                '--mode', 'timing' if label == 'timing' else 'correctness', '--store', '/synthetic/store',
                '--job-id', 'synthetic-job']
        if label in TOOLS:
            argv = ['synthetic-sanitizer', *contract.sanitizer_flags(label, help_text), *argv]
        steps.append(dict(label=label, argv=argv, exit_code=0))
    write(root/'workflow.json', dict(packet_sha256=packet_id, session_id='synthetic',
          job_id='synthetic-job', check_only=False, automatic_promotion=False, steps=steps,
          sanitizer_sha256='4'*64, exit_code=0))
    device = dict(name='NVIDIA H20', uuid='a'*32, total_memory_bytes=96*1024**3,
                  compute_capability=[9, 0], mig_enabled=False, driver_sha256='3'*64,
                  shared_optin_bytes_per_block=232448, max_threads_per_block=1024,
                  registers_per_block=65536, grid_x=2147483647, grid_y=65535, grid_z=65535)
    case = table['cases'][0]
    def row(folder, variant, side, offset, repeat, boundary=''):
        """Emit raw guards/output matching the frozen synthetic parser example."""
        tag = '%s-%s-%d-%d%s' % (variant['id'], side, offset, repeat, '-'+boundary if boundary else '')
        buffers, guards = {}, {}
        for index, name in enumerate(('a', 'b', 'c')):
            prefix = 256+(offset if name == 'c' else 0)
            buffers[name] = dict(base=4096*(index+1), address=4096*(index+1)+prefix,
                                 prefix=prefix, size=8 if name == 'c' else 32)
            path = tag+'-'+name+'-guard.bin'
            (folder/path).write_bytes(b'\xa7'*(prefix+256))
            guards[name] = path
        output = tag+'-output.bin'
        (folder/output).write_bytes(struct.pack('<4H', *([0x4100]*4)))
        return dict(case_id=case['id'], variant=variant['id'], side=side, offset=offset,
                    repeat=repeat, boundary=boundary or None, output=output, guards=guards,
                    buffers=buffers, descriptors=[], arguments=[buffers[x]['address'] for x in ('a', 'b', 'c')],
                    selected_sha256=digest(contract.canonical(case['sides'][side]).encode()),
                    inputs={n: variant[n]['sha256'] for n in ('a', 'b')},
                    resources=dict(attributes=dict(max_threads=1024, static_shared=0, local_bytes=0,
                                   registers=32, ptx_version=90, binary_version=90),
                                   dynamic_shared_bytes=0, active_blocks_per_sm=2), setup_us=1,
                    completion='stream-synchronized-before-download-and-release')
    for lane in ('correctness', *TOOLS, 'timing'):
        folder = root/lane
        folder.mkdir()
        environment = []
        for label in ('environment-before', 'environment-after'):
            (folder/(label+'.stdout')).write_text('synthetic environment; no GPU')
            (folder/(label+'.stderr')).write_text('')
            environment.append(dict(argv=['nvidia-smi', '-q'], exit_code=0,
                                    stdout=label+'.stdout', stderr=label+'.stderr'))
        rows = []
        if lane != 'timing':
            for variant in case['variants']:
                for side in SIDES:
                    for offset in (0, 2):
                        for repeat in (0, 1):
                            rows.append(row(folder, variant, side, offset, repeat))
        else:
            for side in SIDES:
                for offset in (0, 2):
                    for pair in range(table['policy']['pairs']):
                        for boundary in ('wall', 'event'):
                            rows.append(row(folder, case['variants'][0], side, offset, pair, boundary))
        timings = [dict(case_id=case['id'], offset=offset, boundary=boundary,
                   scope=WALL if boundary == 'wall' else EVENT,
                   pairs=[dict(pair=i, order=list(SIDES if i % 2 == 0 else SIDES[::-1]),
                               us=dict(baseline=10, candidate=10)) for i in range(table['policy']['pairs'])])
                   for offset in (0, 2) for boundary in ('wall', 'event')] if lane == 'timing' else []
        write(folder/'report.json', dict(status='PASS', gpu_execution=True, packet_sha256=packet_id,
            job_id='synthetic-job', device=device, mode='timing' if lane == 'timing' else 'correctness',
            profiled=False, search_invocations=0, environment=environment, cases=rows, timings=timings,
            policy=table['policy']))
        (root/'logs'/(lane+'.stdout')).write_text('RACECHECK SUMMARY: 0 hazards displayed\n' if lane == 'racecheck'
                                                else 'ERROR SUMMARY: 0 errors\n')
        (root/'logs'/(lane+'.stderr')).write_text('')


class HBT5_TEST(unittest.TestCase):
    """Test actual adapter APIs using disposable retained CPU-only examples."""
    def setUp(self):
        """Allocate a unique retained test family to avoid cross-test state reuse."""
        self.root = Path(tempfile.mkdtemp(prefix=self._testMethodName+'-', dir=ROOT))
        self.packet = self.root/'packet'
        self.table, self.pin = fixture(self.packet)

    def reseal(self):
        """Reissue a synthetic request identity after an intentional metadata mutation."""
        write(self.packet/'hbt5.json', self.table)
        self.pin = seal(self.packet)

    def run_fixture(self, mutate=None):
        """Collect through the real delegate and audit with the held source identity."""
        run = self.root/'run'
        fake_run(run, self.table, self.pin)
        if mutate:
            mutate(run)
        archive = self.root/'return.tar.gz'
        collect(self.packet, self.pin, run, archive)
        return review(archive, sha(archive), self.packet, self.pin)

    def test_valid_complete_return_requires_external_authentication(self):
        """Internally valid synthetic data cannot authenticate physical execution."""
        result = self.run_fixture()
        self.assertEqual(result['overall'], 'INCOMPLETE')
        self.assertFalse(result['target_provenance_authenticated'])
        self.assertFalse(result['automatic_promotion'])
        self.assertEqual(result['gates']['timing'], 'validated')

    def test_metadata_negatives(self):
        """Reject incomplete protected coverage, source/precision/host/oracle joins."""
        original = copy.deepcopy(self.table)
        mutations = [lambda t: t.update(automatic_promotion=True),
                     lambda t: t.update(gpu_device='h20_141gb'),
                     lambda t: t['coverage'].pop(),
                     lambda t: t['coverage'][0].update(case_id='swapped'),
                     lambda t: t['cases'][0]['precision'].update(result='f32'),
                     lambda t: t['cases'][0]['sides']['candidate']['host'].update(threads=0),
                     lambda t: t['cases'][0]['variants'].pop(),
                     lambda t: t['policy'].update(reviewed=False),
                     lambda t: t['policy'].update(pairs=5),
                     lambda t: t['policy'].update(max_regression=float('nan'))]
        for mutate in mutations:
            with self.subTest(mutation=mutate):
                self.table = copy.deepcopy(original)
                mutate(self.table)
                if self.table['policy']['max_regression'] != self.table['policy']['max_regression']:
                    with self.assertRaises(ValueError):
                        write(self.packet/'hbt5.json', self.table)
                    continue
                self.reseal()
                with self.assertRaises(ValueError):
                    metadata(self.packet, self.pin)

    def test_exact_serial_simt_launch_contract(self):
        """Admit the frozen one-thread default ABI without changing its numerical rules."""
        side = self.table['cases'][0]['sides']['baseline']
        original_rule = copy.deepcopy(self.table['cases'][0]['variants'][0]['references']['baseline'])
        side['host']['threads'] = 1
        path = self.packet/side['artifacts']['host_contract']['path']
        write(path, side['host'])
        side['artifacts']['host_contract']['sha256'] = sha(path)
        self.reseal()
        _, admitted = metadata(self.packet, self.pin)
        self.assertEqual(admitted['cases'][0]['sides']['baseline']['host']['threads'], 1)
        self.assertEqual(admitted['cases'][0]['variants'][0]['references']['baseline'], original_rule)
        self.assertEqual(self.run_fixture()['overall'], 'INCOMPLETE')
        side['host']['threads'] = 2
        write(path, side['host'])
        side['artifacts']['host_contract']['sha256'] = sha(path)
        self.reseal()
        with self.assertRaisesRegex(ValueError, 'invalid selected launch'):
            metadata(self.packet, self.pin)

    def test_inventory_tamper_addition_link_and_wrong_pin(self):
        """Authenticate full inventory, not only files consumed by a happy path."""
        metadata(self.packet, self.pin)
        with self.assertRaises(ValueError):
            metadata(self.packet, 'f'*64)
        extra = self.packet/'unlisted'
        extra.write_text('x')
        with self.assertRaises(ValueError):
            metadata(self.packet, self.pin)
        extra.unlink()
        extra.symlink_to('source.B')
        with self.assertRaises(ValueError):
            metadata(self.packet, self.pin)
        extra.unlink()
        (self.packet/'source.B').write_bytes(b'tampered')
        with self.assertRaises(ValueError):
            metadata(self.packet, self.pin)

    def test_raw_gate_mutations(self):
        """Receiver rejects raw corruption and forged status/census/resource records."""
        def report(run, lane, mutate):
            """Mutate staged data only, never a retained accepted result."""
            path = run/lane/'report.json'
            doc = contract.loads(path.read_bytes())
            mutate(doc)
            write(path, doc)
        mutations = [lambda r: report(r, 'correctness', lambda d: d['cases'].pop()),
                     lambda r: report(r, 'correctness', lambda d: d['cases'].append(d['cases'][0])),
                     lambda r: report(r, 'correctness', lambda d: d.update(gpu_execution=False)),
                     lambda r: report(r, 'memcheck', lambda d: d['device'].update(uuid='b'*32)),
                     lambda r: report(r, 'correctness', lambda d: d['cases'][0].update(selected_sha256='0'*64)),
                     lambda r: report(r, 'correctness', lambda d: d['cases'][0]['resources'].update(active_blocks_per_sm=0)),
                     lambda r: report(r, 'correctness', lambda d: d['cases'][0]['inputs'].update(a='0'*64)),
                     lambda r: report(r, 'correctness', lambda d: d['cases'][0]['arguments'].reverse()),
                     lambda r: report(r, 'correctness', lambda d: d['cases'][0].update(repeat=False)),
                     lambda r: report(r, 'timing', lambda d: d['timings'][0]['pairs'][1].update(order=list(SIDES))),
                     lambda r: report(r, 'timing', lambda d: d['timings'][0]['pairs'][0]['us'].update(candidate=0)),
                     lambda r: (r/'logs/memcheck.stdout').write_text('ERROR SUMMARY: 1 error\n'),
                     lambda r: (r/'logs/racecheck.stdout').write_text('no summary'),
                     lambda r: next((r/'correctness').glob('*output.bin')).write_bytes(b'wrong'),
                     lambda r: next((r/'correctness').glob('*guard.bin')).write_bytes(b'wrong')]
        for index, mutate in enumerate(mutations):
            with self.subTest(index=index):
                root = self.root/str(index)
                root.mkdir()
                run = root/'run'
                fake_run(run, self.table, self.pin)
                mutate(run)
                archive = root/'return.tar.gz'
                collect(self.packet, self.pin, run, archive)
                with self.assertRaises((ValueError, KeyError)):
                    review(archive, sha(archive), self.packet, self.pin)

    def test_comparator_signed_zero_nonfinite_tolerance(self):
        """BF16 conversion classes and explicit FP64 policies are independently checked."""
        exact = dict(kind='bf16-bits')
        contract.compare_output(b'\0\0', b'\0\0', exact)
        for actual in (b'\0\x80', b'\x80\x3f'):
            with self.assertRaises(ValueError):
                contract.compare_output(actual, b'\0\0', exact)
        rule = dict(kind='bf16-vs-f64', atol=0, rtol=0)
        for bits, value in [(0x3f80, 1.), (0x7f80, float('inf')), (0x7fc0, float('nan'))]:
            contract.compare_output(struct.pack('<H', bits), struct.pack('<d', value), rule)
        with self.assertRaises(ValueError):
            contract.compare_output(struct.pack('<H', 0x8000), struct.pack('<d', 0.), rule)

    def test_rotation_and_uncertainty(self):
        """No zero/wrapped/missing samples or optimistic interval claims are admitted."""
        policy = self.table['policy']
        rows = [dict(pair=i, order=list(SIDES if i % 2 == 0 else SIDES[::-1]),
                     us=dict(baseline=10, candidate=12)) for i in range(4)]
        self.assertEqual(contract.paired_summary(rows, policy, 4)['disposition'], 'regression')
        rows[0]['us']['candidate'] = 1
        self.assertEqual(contract.paired_summary(rows, policy, 4)['disposition'], 'inconclusive')
        rows[0]['us'] = dict(baseline=1e-300, candidate=1e300)
        with self.assertRaisesRegex(ValueError, 'overflow/underflow'):
            contract.paired_summary(rows, policy, 4)

    def test_prepare_registration_and_check_only(self):
        """Installed tools reuse services; actual runner check-only launches no GPU."""
        self.table['target_runtime'] = None
        self.reseal()
        info = prepare(self.packet, self.pin, self.root/'installed')
        record = registration(info['path'], info['packet_sha256'], info['archive'], info['archive_sha256'])
        store = Store(self.root/'store')
        store.register_packet(record)
        backend = HBT5_BACKEND(store, self.root/'missing-sanitizer')
        backend.verify(record)
        out = self.root/'check'
        command = [sys.executable, Path(info['path'])/'tools/hbt5_runner.py', '--packet', info['path'],
                   '--expected-sha256', info['packet_sha256'], '--output', out, '--check-only']
        result = subprocess.run(list(map(str, command)), capture_output=True, text=True, timeout=20)
        self.assertEqual(result.returncode, 0, result.stderr)
        archive = out/'Open64_GPU_Test_results.tar.gz'
        result = review(archive, sha(archive), info['path'], info['packet_sha256'])
        self.assertEqual(result['overall'], 'INCOMPLETE')
        self.assertFalse(result['execution_gpu_uuids'])
        with self.assertRaises(ValueError):
            collect(info['path'], info['packet_sha256'], out, archive)
        request = dict(schema='open64.gpu-test.job-request.v1', packet_id=info['packet_sha256'],
            profile='combined', mode='check-only', retry_of=None, target_gpu_uuid=None,
            samples=4, warmup=1, profiling='off', profile_timeline=False, execution_timeout_seconds=60)
        job = store.submit(request, 'offline-test', 'real-gs1-check-only')
        job = store.claim(identity(), job['job_id'])
        final = Worker(store, backend=backend).execute(job)
        self.assertEqual(final['state'], 'completed', final)
        self.assertEqual(final['receiver_verdict'], 'INCOMPLETE')
        self.assertEqual(final['lease_binding'], 'not_applicable')

    def test_real_gs1_lease_join_and_stale_owner(self):
        """Borrow actual SQLite lease ownership; no mock Driver or device launch."""
        import os
        from unittest.mock import patch
        store = Store(self.root/'store')
        store.register_packet(dict(packet_id=self.pin, path=str(self.packet)))
        gpu = 'GPU-aaaaaaaa-aaaa-aaaa-aaaa-aaaaaaaaaaaa'
        store.register_gpu(gpu)
        request = dict(schema='open64.gpu-test.job-request.v1', packet_id=self.pin, profile='combined',
            mode='qualify', retry_of=None, target_gpu_uuid=gpu, samples=4, warmup=1,
            profiling='off', profile_timeline=False, execution_timeout_seconds=60)
        job = store.submit(request, 'offline-test', 'lease-test')
        job = store.claim(identity(), job['job_id'])
        with patch.dict(os.environ, CUDA_VISIBLE_DEVICES=gpu):
            with self.assertRaises(ValueError):
                lease_check(store.root, job['job_id'], self.pin)
            store.change(job['job_id'], job['owner_token'], 'fixture running', state='running')
            lease_check(store.root, job['job_id'], self.pin)
            with self.assertRaises(ValueError):
                lease_check(store.root, job['job_id'], '0'*64)
            store.finish(job['job_id'], job['owner_token'], 'failed', True)
            with self.assertRaises(ValueError):
                lease_check(store.root, job['job_id'], self.pin)

    def test_timing_predecessor_gate(self):
        """Direct timing entry also refuses incomplete or failed sanitizer evidence."""
        from hbt5_runner import timing_preflight
        run = self.root/'predecessors'
        fake_run(run, self.table, self.pin)
        path = run/'workflow.json'
        workflow = contract.loads(path.read_bytes())
        workflow['steps'][-1].pop('exit_code')
        write(path, workflow)
        timing_preflight(run, self.table, self.pin, 'synthetic-job')
        (run/'logs/racecheck.stdout').write_text('RACECHECK SUMMARY: 1 hazard displayed\n')
        with self.assertRaises(ValueError):
            timing_preflight(run, self.table, self.pin, 'synthetic-job')

    def test_workflow_publishes_pending_timing_command_before_child(self):
        """Exercise the real parent/child metadata order with CPU-only lane delegates."""
        import shutil
        from types import SimpleNamespace
        from unittest.mock import patch
        from hbt5_runner import workflow, timing_preflight
        tool = self.root/'synthetic-sanitizer'
        tool.write_bytes(b'synthetic tool identity; never executed')
        self.table['target_runtime']['sanitizer_sha256'] = sha(tool)
        self.reseal()
        packet, table = metadata(self.packet, self.pin)
        template, out = self.root/'template', self.root/'workflow-run'
        fake_run(template, table, self.pin)
        out.mkdir()
        args = SimpleNamespace(packet=self.packet, expected_sha256=self.pin, job_id='synthetic-job',
                               check_only=False, store=self.root/'unused-store', sanitizer=tool)
        def lane(label, argv, logs, timeout, record):
            """Replace execution only; observe the real pre-spawn workflow bytes."""
            if label == 'timing':
                timing_preflight(out, table, self.pin, 'synthetic-job')
                pending = contract.loads((out/'workflow.json').read_bytes())['steps'][-1]
                self.assertEqual(pending['label'], 'timing')
                self.assertIsNone(pending['exit_code'])
            shutil.copytree(template/label, out/label)
            for extension in ('stdout', 'stderr'):
                shutil.copyfile(template/'logs'/(label+'.'+extension), logs/(label+'.'+extension))
            record.update(label=label, argv=list(map(str, argv)), exit_code=0)
            return 0
        help_text = (template/'sanitizer-help.txt').read_bytes()
        with patch('hbt5_runner.lease_check', return_value={}), \
             patch('hbt5_runner.run_step', side_effect=lane), \
             patch('hbt5_runner.subprocess.run', return_value=SimpleNamespace(returncode=0,
                   stdout=help_text, stderr=b'')):
            self.assertEqual(workflow(args, out, packet, table), 0)
        self.assertTrue((out/'Open64_GPU_Test_results.tar.gz').is_file())

    def test_tma_host_abi_without_gpu(self):
        """Exercise real SESSION setup against an in-memory Driver call recorder."""
        import ctypes as C
        from hbt5_runner import SESSION
        class RECORDING_DRIVER:
            """CPU-only CUDA ABI recorder; it does not interpret or execute a kernel."""
            def __init__(self):
                """Own fake addresses/storage and a finite native-attribute fixture."""
                self.info = dict(shared_optin_bytes_per_block=232448, max_threads_per_block=1024,
                                 registers_per_block=65536, grid_x=65535, grid_y=65535, grid_z=65535)
                self.storage, self.events, self.maps = {}, [], []
                self.next_address, self.active, self.streams = 65536, 2, [None]

            def call(self, name, *args):
                """Record API order; copy only host memory and never call a CUDA library."""
                self.events.append(name)
                if name in ('cuModuleLoadData', 'cuModuleGetFunction'):
                    args[0]._obj.value = 1
                elif name == 'cuFuncGetAttribute':
                    args[0]._obj.value = {0: 1024, 1: 0, 3: 0, 4: 32, 5: 90, 6: 90}[args[1]]
                elif name == 'cuOccupancyMaxActiveBlocksPerMultiprocessor':
                    args[0]._obj.value = self.active
                elif name == 'cuMemAlloc_v2':
                    args[0]._obj.value = self.next_address
                    self.storage[self.next_address] = bytearray(args[1])
                    self.next_address += 65536
                elif name == 'cuMemcpyHtoD_v2':
                    address, source, size = args
                    base = next(b for b, raw in self.storage.items() if b <= address < b+len(raw))
                    self.storage[base][address-base:address-base+size] = C.string_at(source, size)
                elif name == 'cuTensorMapEncodeTiled':
                    self.maps.append(dict(dtype=args[1], rank=args[2], address=args[3],
                        dimensions=list(args[4]), strides=list(args[5]), box=list(args[6]),
                        element=list(args[7]), enums=args[8:]))
                    C.memmove(args[0], b'\x5a'*128, 128)
                elif name == 'cuMemFree_v2':
                    self.storage.pop(args[0].value if hasattr(args[0], 'value') else args[0])
        tma_root = self.root/'tma-packet'
        tma_table, _ = fixture(tma_root, n=8)
        case = tma_table['cases'][0]
        host = case['sides']['candidate']['host']
        host.update(abi='bf16-tma-device-pointers-v1', dynamic_shared_bytes=65536,
                    maps=[dict(dimensions=[8, 2], strides=[16], box=[64, 64]),
                          dict(dimensions=[8, 8], strides=[16], box=[64, 64])])
        host_path = tma_root/case['sides']['candidate']['artifacts']['host_contract']['path']
        write(host_path, host)
        case['sides']['candidate']['artifacts']['host_contract']['sha256'] = sha(host_path)
        write(tma_root/'hbt5.json', tma_table)
        packet, _ = metadata(tma_root, seal(tma_root))
        driver = RECORDING_DRIVER()
        session = SESSION(driver, packet, case, case['variants'][0], 'candidate', 2)
        self.assertEqual(len(session.values), 5)
        self.assertEqual(session.values[2].value % 4, 2)
        self.assertEqual(driver.maps[0], dict(dtype=9, rank=2,
            address=session.buffers['a']['address'], dimensions=[8, 2], strides=[16],
            box=[64, 64], element=[1, 1], enums=(0, 3, 0, 0)))
        self.assertLess(driver.events.index('cuFuncSetAttribute'), driver.events.index('cuMemAlloc_v2'))
        session.close()
        self.assertFalse(driver.storage)
        free = driver.events.index('cuMemFree_v2')
        self.assertEqual(driver.events[free-1], 'cuStreamSynchronize')
        driver = RECORDING_DRIVER()
        driver.active = 0
        with self.assertRaises(ValueError):
            SESSION(driver, packet, case, case['variants'][0], 'candidate', 0)
        self.assertNotIn('cuMemAlloc_v2', driver.events)

    def test_raw_fp64_receiver_path(self):
        """Run the actual second-pass numerical reader on valid and corrupt BF16 bytes."""
        case = self.table['cases'][0]
        for index, variant in enumerate(case['variants']):
            path = self.packet/('fp64-%d.bin' % index)
            path.write_bytes(struct.pack('<4d', 8., 8., 8., 8.))
            reference = dict(path=path.name, sha256=sha(path))
            variant['references'] = {side: dict(kind='bf16-vs-f64', arithmetic='ordered-f32',
                output=reference, rtol=0, atol=0) for side in SIDES}
            provenance = self.packet/variant['oracle_provenance']['path']
            doc = contract.loads(provenance.read_bytes())
            doc['references'] = variant['references']
            write(provenance, doc)
            variant['oracle_provenance']['sha256'] = sha(provenance)
        self.reseal()
        for index in (0, 1):
            run = self.root/('numerical-run%d' % index)
            fake_run(run, self.table, self.pin)
            if index:
                next((run/'correctness').glob('*output.bin')).write_bytes(struct.pack('<4H', *([0x4110]*4)))
            archive = self.root/('numerical-return%d.tar.gz' % index)
            collect(self.packet, self.pin, run, archive)
            if index:
                with self.assertRaisesRegex(ValueError, 'numerical oracle mismatch'):
                    review(archive, sha(archive), self.packet, self.pin)
            else:
                self.assertEqual(review(archive, sha(archive), self.packet, self.pin)['overall'], 'INCOMPLETE')

    def test_held_return_and_provenance_joins(self):
        """Receiver binds transport and separately held operator data, never promotes."""
        run = self.root/'run'
        fake_run(run, self.table, self.pin)
        archive = self.root/'return.tar.gz'
        collect(self.packet, self.pin, run, archive)
        with self.assertRaises(ValueError):
            review(archive, '0'*64, self.packet, self.pin)
        provenance = dict(packet_sha256=self.pin, archive_sha256=sha(archive), job_id='synthetic-job',
            gpu_uuid='a'*32, runner_sha256=self.table['runner_sha256'], operator='synthetic control only',
            reviewed_execution=True, environment_reviewed=True)
        result = review(archive, sha(archive), self.packet, self.pin, provenance)
        self.assertEqual(result['overall'], 'PASS_REPORTED')
        self.assertFalse(result['automatic_promotion'])
        provenance['gpu_uuid'] = 'b'*32
        with self.assertRaises(ValueError):
            review(archive, sha(archive), self.packet, self.pin, provenance)


if __name__ == '__main__':
    print('Retained CPU-only fixture evidence:', ROOT, flush=True)
    unittest.main()

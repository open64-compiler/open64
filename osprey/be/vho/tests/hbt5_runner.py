"""Execute frozen paired BF16 programs through the existing Q7/H7 Driver.

GS1 owns the job, physical lease, recovery and quarantine. This adapter owns
only a bounded experiment and its children. No compilation, recipe selection,
transport or fallback is performed. Contract: doc/AI-COMPILER-HBT5-BF16-QUALIFICATION.md.
"""
import argparse
import ctypes as C
import os
from pathlib import Path
import signal
import subprocess
import sys
import tempfile
import time
import uuid

from hbt5_contract import (SIDES, TOOLS, WALL, EVENT, metadata, artifact, digest,
                          require, eligibility, compare_output, write, loads,
                          sanitizer_flags, check_sanitizer, matrix, execution_code_check, canonical)
from run_h20_h7 import H7_DRIVER
from run_mla_q7 import P, U, Unavailable
from run_mla_q7_workflow import run_step, interrupt, Interrupted

STATE = dict(submission_attempted=False, device=None)


def retain_raw(out, kind, raw):
    """Share byte-identical blobs across invocation records without overwriting.

    Every invocation is still downloaded and independently checked. This keeps
    a large paired matrix bounded while retaining each distinct raw result.
    """
    name = kind+'-'+digest(raw)+'.bin'
    path = out/name
    if path.exists():
        require(not path.is_symlink() and path.read_bytes() == raw, 'raw evidence digest collision')
    else:
        with path.open('xb') as stream:
            stream.write(raw)
    return name


def lease_check(store_root, job_id, packet_id):
    """Borrow an existing live GS1 lease; never acquire or release it here."""
    from gpu_test_worker_state import Store
    store = Store(store_root)
    job = store.get(job_id)
    require(job['packet']['packet_id'] == packet_id and job['state'] == 'running' and
            job['request']['mode'] == 'qualify' and job['owner_token'] and
            job['selected_gpu_uuid'], 'no live GS1 execution ownership')
    gpu = next((x for x in store.gpus() if x['uuid'] == job['selected_gpu_uuid']), {})
    require(gpu.get('state') == 'leased' and gpu.get('job_id') == job_id and
            gpu.get('token') == job['owner_token'], 'physical lease join differs')
    require(os.environ.get('CUDA_VISIBLE_DEVICES') == job['selected_gpu_uuid'],
            'visible device differs from leased physical UUID')
    return job


class HBT5_DRIVER(H7_DRIVER):
    """Add only tensor-map encoding and selected dynamic-shared opt-in APIs."""
    def __init__(self):
        """Own one existing Driver context and query the opt-in capacity."""
        super().__init__(0)
        specs = {'cuFuncSetAttribute': [P, C.c_int, C.c_int],
                 'cuModuleLoadData': [C.POINTER(P), P],
                 'cuTensorMapEncodeTiled': [P, C.c_int, C.c_uint, P,
                     C.POINTER(C.c_uint64), C.POINTER(C.c_uint64),
                     C.POINTER(C.c_uint32), C.POINTER(C.c_uint32),
                     C.c_int, C.c_int, C.c_int, C.c_int]}
        for name, types in specs.items():
            function = getattr(self.lib, name)
            function.argtypes = types
            function.restype = C.c_int
            self.functions[name] = function
        dev = C.c_int()
        self.call('cuDeviceGet', C.byref(dev), 0)
        limit = C.c_int()
        self.call('cuDeviceGetAttribute', C.byref(limit), 97, dev.value)
        self.info['shared_optin_bytes_per_block'] = limit.value
        paths = {line.rsplit(None, 1)[-1] for line in Path('/proc/self/maps').read_text().splitlines()
                 if '/libcuda.so' in line and line.rsplit(None, 1)[-1].startswith('/')}
        require(len(paths) == 1, 'loaded Driver library identity is ambiguous')
        self.info['driver_sha256'] = digest(Path(paths.pop()).read_bytes())


class SESSION:
    """Own selected native resources, guarded BF16 storage and tensor maps."""
    def __init__(self, driver, packet, case, variant, side, offset):
        """Validate actual resources before allocating; partial errors die in child.

        A failed setup/launch does not claim successful drain or release. GS1
        retains ownership until its finalizer and actual device-idle check.
        """
        started = time.perf_counter_ns()
        self.driver, self.packet = driver, packet
        self.case, self.variant, self.side, self.offset = case, variant, side, offset
        self.selected = case['sides'][side]
        self.host = self.selected['host']
        self.buffers, self.maps = {}, []
        self.module, self.function = P(), P()
        # Load the authenticated bytes themselves, closing the pathname reopen
        # gap between a digest check and Driver consumption of the cubin.
        native = C.create_string_buffer(artifact(packet, self.selected['artifacts']['cubin']))
        driver.call('cuModuleLoadData', C.byref(self.module), native)
        driver.call('cuModuleGetFunction', C.byref(self.function), self.module, self.host['entry'].encode())
        attrs = {}
        for name, number in [('max_threads', 0), ('static_shared', 1), ('local_bytes', 3),
                             ('registers', 4), ('ptx_version', 5), ('binary_version', 6)]:
            value = C.c_int()
            driver.call('cuFuncGetAttribute', C.byref(value), number, self.function)
            attrs[name] = value.value
        dynamic, threads = self.host['dynamic_shared_bytes'], self.host['threads']
        require(dynamic + attrs['static_shared'] <= driver.info['shared_optin_bytes_per_block'] and
                threads <= min(attrs['max_threads'], driver.info['max_threads_per_block']) and
                attrs['registers']*threads <= driver.info['registers_per_block'],
                'selected resources exceed actual device limits')
        require(all(g <= driver.info['grid_'+axis] for g, axis in
                    zip(self.host['grid'], ('x', 'y', 'z'))), 'selected grid exceeds actual device')
        if dynamic:
            driver.call('cuFuncSetAttribute', self.function, 8, dynamic)
        active = C.c_int()
        driver.call('cuOccupancyMaxActiveBlocksPerMultiprocessor', C.byref(active),
                    self.function, threads, dynamic)
        require(active.value >= 1, 'no resident CTA at selected static plus dynamic shared allocation')
        self.resources = dict(attributes=attrs, dynamic_shared_bytes=dynamic,
                              active_blocks_per_sm=active.value)
        for name, size in [('a', 2*case['m']*case['k']), ('b', 2*case['k']*case['n']),
                           ('c', 2*case['m']*case['n'])]:
            prefix = 256 + (offset if name == 'c' else 0)
            pointer = U()
            driver.call('cuMemAlloc_v2', C.byref(pointer), prefix+size+256)
            require(pointer.value % 256 == 0, 'unexpected CUDA allocation alignment')
            self.buffers[name] = dict(base=pointer.value, address=pointer.value+prefix,
                                      prefix=prefix, size=size)
            self.store(pointer.value, b'\xa7'*prefix)
            self.store(pointer.value+prefix+size, b'\xa7'*256)
            if name != 'c':
                self.store(pointer.value+prefix, artifact(packet, variant[name]))
        self.values = [U(self.buffers[x]['address']) for x in ('a', 'b', 'c')]
        self.descriptors = []
        if self.host['maps']:
            for name, spec in zip(('a', 'b'), self.host['maps']):
                # CUtensorMap is 128 opaque bytes, aligned to 64 on the host;
                # selected ABI passes aligned device pointers, not by-value maps.
                storage = C.create_string_buffer(191)
                address = (C.addressof(storage)+63) & ~63
                dims = (C.c_uint64*2)(*spec['dimensions'])
                stride = (C.c_uint64*1)(*spec['strides'])
                box = (C.c_uint32*2)(*spec['box'])
                element = (C.c_uint32*2)(1, 1)
                # CUDA Driver enums: BFLOAT16=9; none=0; swizzle128B=3.
                driver.call('cuTensorMapEncodeTiled', address, 9, 2,
                            self.buffers[name]['address'], dims, stride, box, element, 0, 3, 0, 0)
                raw = C.string_at(address, 128)
                pointer = U()
                driver.call('cuMemAlloc_v2', C.byref(pointer), 128)
                require(pointer.value % 64 == 0, 'device descriptor alignment differs')
                self.store(pointer.value, raw)
                self.maps.append(pointer)
                self.values.append(U(pointer.value))
                self.descriptors.append(dict(operand=name, spec=spec, bytes=raw.hex(),
                    host_alignment=64, device_address=pointer.value,
                    source_address=self.buffers[name]['address']))
        self.params = (P*len(self.values))(*[C.cast(C.byref(v), P).value for v in self.values])
        self.reset()
        self.setup_us = (time.perf_counter_ns()-started)/1000

    def store(self, address, raw):
        """Perform host setup/copies outside measured boundaries on owned storage."""
        data = C.create_string_buffer(raw)
        self.driver.call('cuMemcpyHtoD_v2', address, data, len(raw))

    def read(self, address, size):
        """Read only after completion; transfers never enter kernel timing."""
        data = C.create_string_buffer(size)
        self.driver.call('cuMemcpyDtoH_v2', data, address, size)
        return data.raw

    def reset(self):
        """Poison all result bytes outside the timed interval before each batch."""
        b = self.buffers['c']
        self.store(b['address'], b'\xcd'*b['size'])

    def launch(self):
        """Submit exactly the selected grid/block/shared/argument list on one stream."""
        STATE['submission_attempted'] = True
        self.driver.call('cuLaunchKernel', self.function, *self.host['grid'],
                         self.host['threads'], 1, 1, self.host['dynamic_shared_bytes'],
                         self.driver.streams[0], self.params, None)

    def complete(self):
        """Consumer completion, not TMA readiness, gates all download and release."""
        self.driver.call('cuStreamSynchronize', self.driver.streams[0])

    def verify(self, out, tag, repeat, boundary=None):
        """Retain raw results/guards and actual descriptor inputs for receiver review."""
        self.complete()
        guards, inputs = {}, {}
        for name, b in self.buffers.items():
            raw = self.read(b['base'], b['prefix']) + self.read(b['address']+b['size'], 256)
            path = retain_raw(out, 'guard', raw)
            guards[name] = path
            require(raw == b'\xa7'*(b['prefix']+256), tag+': allocation guard changed; raw='+path)
            if name != 'c':
                raw = self.read(b['address'], b['size'])
                if raw != artifact(self.packet, self.variant[name]):
                    path = retain_raw(out, 'mutated-input-'+name, raw)
                    raise ValueError(tag+': immutable input changed; raw='+path)
                inputs[name] = digest(raw)
        b = self.buffers['c']
        raw = self.read(b['address'], b['size'])
        rule = self.variant['references'][self.side]
        output = retain_raw(out, 'output', raw)
        compare_output(raw, artifact(self.packet, rule['output']), rule)
        return dict(case_id=self.case['id'], variant=self.variant['id'], side=self.side,
                    offset=self.offset, repeat=repeat, boundary=boundary, output=output, guards=guards,
                    inputs=inputs, selected_sha256=digest(canonical(self.selected).encode()),
                    resources=self.resources,
                    descriptors=self.descriptors, setup_us=self.setup_us,
                    arguments=[v.value for v in self.values],
                    buffers=self.buffers, completion='stream-synchronized-before-download-and-release')

    def close(self):
        """Release descriptors and buffers only after all owned work completes."""
        self.complete()
        for pointer in self.maps:
            self.driver.call('cuMemFree_v2', pointer)
        for b in self.buffers.values():
            self.driver.call('cuMemFree_v2', b['base'])
        self.driver.call('cuModuleUnload', self.module)


def observation(out, label):
    """Retain raw thermal/clock/power/sharing observations without changing policy."""
    command = ['nvidia-smi', '-q']
    result = subprocess.run(command, capture_output=True, timeout=15)
    (out/(label+'.stdout')).write_bytes(result.stdout)
    (out/(label+'.stderr')).write_bytes(result.stderr)
    require(result.returncode == 0 and result.stdout, 'environment observation unavailable')
    return dict(argv=command, exit_code=result.returncode, stdout=label+'.stdout', stderr=label+'.stderr')


def execute(args, out, packet, table):
    """Execute correctness or separate rotated timing under a currently live lease."""
    job = lease_check(args.store, args.job_id, args.expected_sha256)
    if args.mode == 'timing':
        timing_preflight(out.parent, table, args.expected_sha256, args.job_id)
    driver = HBT5_DRIVER()
    STATE['device'] = driver.info
    ok, reason = eligibility(table['gpu_device'], driver.info)
    require(ok, reason)
    expected_uuid = job['selected_gpu_uuid'][4:].replace('-', '').lower()
    require(driver.info['uuid'] == expected_uuid, 'Driver UUID differs from physical lease')
    require(table['target_runtime'] and driver.info['driver_sha256'] ==
            table['target_runtime']['driver_sha256'], 'Driver differs from frozen target runtime')
    env = [observation(out, 'environment-before')]
    records, timings = [], []
    for case in table['cases']:
        variants = case['variants'] if args.mode == 'correctness' else case['variants'][:1]
        for variant in variants:
            for offset in (0, 2):
                sessions = {side: SESSION(driver, packet, case, variant, side, offset) for side in SIDES}
                tag = '%s-%s-%d' % (case['id'], variant['id'], offset)
                if args.mode == 'correctness':
                    for repeat in (0, 1):
                        for side in SIDES:
                            session = sessions[side]
                            session.reset(); session.launch()
                            records.append(session.verify(out, tag+'-'+side+'-'+str(repeat), repeat))
                else:
                    policy = table['policy']
                    for session in sessions.values():
                        for _ in range(policy['warmup']):
                            session.launch(); session.complete()
                    start, stop = driver.event(), driver.event()
                    for boundary in ('wall', 'event'):
                        pairs = []
                        for pair in range(policy['pairs']):
                            order = list(SIDES if pair % 2 == 0 else SIDES[::-1])
                            samples = {}
                            for side in order:
                                session = sessions[side]
                                session.reset(); session.complete()
                                if boundary == 'wall':
                                    began = time.perf_counter_ns()
                                    for _ in range(policy['repetitions']):
                                        session.launch()
                                    session.complete()
                                    elapsed = (time.perf_counter_ns()-began)/1000
                                else:
                                    driver.call('cuEventRecord', start, driver.streams[0])
                                    for _ in range(policy['repetitions']):
                                        session.launch()
                                    driver.call('cuEventRecord', stop, driver.streams[0])
                                    driver.call('cuEventSynchronize', stop)
                                    duration = C.c_float()
                                    driver.call('cuEventElapsedTime', C.byref(duration), start, stop)
                                    elapsed = duration.value*1000
                                samples[side] = elapsed/policy['repetitions']
                                # Every timed batch has an untimed independent output check.
                                records.append(session.verify(out, tag+'-'+boundary+'-'+str(pair)+'-'+side,
                                                              pair, boundary))
                            pairs.append(dict(pair=pair, order=order, us=samples))
                        timings.append(dict(case_id=case['id'], offset=offset, boundary=boundary,
                                            scope=WALL if boundary == 'wall' else EVENT, pairs=pairs))
                for session in sessions.values():
                    session.close()
    env.append(observation(out, 'environment-after'))
    driver.close()
    return dict(status='PASS', gpu_execution=True, packet_sha256=args.expected_sha256,
                job_id=args.job_id, device=driver.info, mode=args.mode, cases=records,
                timings=timings, environment=env, profiled=False, search_invocations=0,
                policy=table['policy'])


def timing_preflight(root, table, packet_id, job_id):
    """A directly invoked timing child still requires all completed prior gates."""
    correct = loads((root/'correctness/report.json').read_bytes())
    expected = matrix(table)
    workflow = loads((root/'workflow.json').read_bytes())
    require(workflow['packet_sha256'] == packet_id and workflow['job_id'] == job_id and
            [s['label'] for s in workflow['steps']] == ['correctness', *TOOLS, 'timing'] and
            all(type(s.get('exit_code')) is int and s['exit_code'] == 0
                for s in workflow['steps'][:-1]), 'timing predecessor workflow incomplete')
    for lane in ('correctness', *TOOLS):
        report = loads((root/lane/'report.json').read_bytes())
        require(report.get('status') == 'PASS' and report.get('gpu_execution') is True and
                report.get('mode') == 'correctness' and report.get('profiled') is False and
                report.get('packet_sha256') == packet_id and report.get('job_id') == job_id and
                report.get('device') == correct.get('device') and report.get('policy') == table['policy'],
                'timing predecessor identity differs')
        keys = [(r['case_id'], r['variant'], r['side'], r['offset'], r['repeat']) for r in report['cases']]
        require(len(keys) == len(expected) and set(keys) == expected, 'timing predecessor matrix incomplete')
        if lane in TOOLS:
            log = (root/'logs'/(lane+'.stdout')).read_text()+(root/'logs'/(lane+'.stderr')).read_text()
            check_sanitizer(lane, 0, log, report)


def workflow(args, out, packet, table):
    """Reuse Q7 owned-child cleanup and sanitizer gates before any native timing."""
    (out/'logs').mkdir()
    status = dict(packet_sha256=args.expected_sha256, session_id=uuid.uuid4().hex,
                  job_id=args.job_id, check_only=args.check_only, steps=[], exit_code=77,
                  automatic_promotion=False, model_calibration='UNQUALIFIED')
    code = 77
    def step(label, command):
        """Persist each bounded process result before progressing to another gate."""
        # The timing child reads this workflow while its own step is pending;
        # publish the exact command/label before run_step starts that child.
        row = dict(label=label, argv=list(map(str, command)), exit_code=None)
        status['steps'].append(row)
        write(out/'workflow.json', status)
        return run_step(label, command, out/'logs', table['policy']['step_timeout_seconds'], row)
    def child(mode, folder):
        """Children borrow the same GS1 lease and independently authenticate inputs."""
        return [sys.executable, Path(__file__), '--packet', args.packet,
                '--expected-sha256', args.expected_sha256, '--output', out/folder,
                '--mode', mode, '--store', args.store, '--job-id', args.job_id]
    try:
        if args.check_only:
            status['reason'] = 'CPU packet verification only; no GPU/tool probes or execution'
            code = 0
        else:
            if table['target_runtime'] is None:
                raise Unavailable('target runtime pins pending; no execution')
            lease_check(args.store, args.job_id, args.expected_sha256)
            require(digest(args.sanitizer.resolve().read_bytes()) ==
                    table['target_runtime']['sanitizer_sha256'], 'sanitizer differs from frozen target runtime')
            code = step('correctness', child('correctness', 'correctness'))
            if code == 77:
                raise Unavailable('GPU correctness unavailable; later gates denied')
            require(code == 0, 'GPU correctness unavailable/failed; later gates denied')
            sanitizer = args.sanitizer.resolve()
            require(sanitizer.is_file(), 'Compute Sanitizer unavailable; timing denied')
            help_result = subprocess.run([str(sanitizer), '--help'], capture_output=True, timeout=30)
            require(help_result.returncode == 0, 'sanitizer help failed')
            help_text = (help_result.stdout+help_result.stderr).decode()
            (out/'sanitizer-help.txt').write_text(help_text)
            status['sanitizer_sha256'] = digest(sanitizer.read_bytes())
            for tool in TOOLS:
                flags = sanitizer_flags(tool, help_text)
                code = step(tool, [sanitizer, *flags, *child('correctness', tool)])
                report = loads((out/tool/'report.json').read_bytes())
                log = (out/'logs'/(tool+'.stdout')).read_text()+(out/'logs'/(tool+'.stderr')).read_text()
                check_sanitizer(tool, code, log, report)
            code = step('timing', child('timing', 'timing'))
            if code == 77:
                raise Unavailable('paired timing unavailable')
            require(code == 0, 'paired timing failed')
            code = 0
    except Interrupted as error:
        code = 128+error.signum
        status['reason'] = 'owned child interrupted'
    except Unavailable as error:
        code = 77
        status['reason'] = str(error)
    except (OSError, ValueError, RuntimeError, subprocess.SubprocessError) as error:
        code = code if code not in (0, 77) else 1
        status['reason'] = str(error)
    finally:
        status['exit_code'] = code
        write(out/'workflow.json', status)
        # Existing GS1 monitor recognizes this finalizer marker; it is not proof.
        print('Q7 step: q7-results', flush=True)
        from hbt5_return import collect
        try:
            archive = collect(args.packet, args.expected_sha256, out,
                              out/'Open64_GPU_Test_results.tar.gz')
            closed = True
        except (OSError, ValueError) as error:
            archive, closed = None, False
            status['collection_error'] = str(error)
        write(out/'completion.json', dict(exit_code=code, archive_created=closed, archive=archive))
    return code


def main(argv=None):
    """Authenticate before dispatch; check-only never touches Driver or lease state."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--packet', type=Path, required=True)
    parser.add_argument('--expected-sha256', required=True)
    parser.add_argument('--output', type=Path)
    parser.add_argument('--results-parent', type=Path)
    parser.add_argument('--store', type=Path)
    parser.add_argument('--job-id')
    parser.add_argument('--sanitizer', type=Path, default=Path('/usr/local/cuda/bin/compute-sanitizer'))
    parser.add_argument('--check-only', action='store_true')
    parser.add_argument('--mode', choices=('all', 'correctness', 'timing'), default='all')
    args = parser.parse_args(argv)
    STATE.update(submission_attempted=False, device=None)
    packet, table = metadata(args.packet, args.expected_sha256)
    execution_code_check(packet)
    require(digest(Path(__file__).read_bytes()) == table['runner_sha256'],
            'executing runner differs from frozen packet')
    if not args.check_only and (not args.store or not args.job_id):
        parser.error('execution requires existing GS1 store/job ownership')
    if args.check_only and args.mode != 'all':
        parser.error('check-only has no executable child mode')
    require(bool(args.output) != bool(args.results_parent), 'choose output or results-parent')
    parent = (args.results_parent or args.output.parent).resolve()
    require(parent != packet.root and packet.root not in parent.parents, 'output overlaps immutable packet')
    parent.mkdir(parents=True, exist_ok=True)
    out = Path(tempfile.mkdtemp(prefix='gpu-suite-run-', dir=parent)) if args.results_parent else args.output.resolve()
    if args.output:
        out.mkdir(exist_ok=False)
    previous = {sig: signal.signal(sig, interrupt) for sig in (signal.SIGINT, signal.SIGTERM)}
    try:
        if args.mode == 'all':
            return workflow(args, out, packet, table)
        try:
            report = execute(args, out, packet, table)
            code = 0
        except Unavailable as error:
            report, code = dict(status='UNAVAILABLE', gpu_execution=None if STATE['submission_attempted'] else False,
                               device_submission_attempted=STATE['submission_attempted'],
                               device=STATE['device'], reason=str(error)), 77
        except (OSError, ValueError, RuntimeError, AttributeError, subprocess.SubprocessError) as error:
            report, code = dict(status='FAIL', gpu_execution=None if STATE['submission_attempted'] else False,
                               device_submission_attempted=STATE['submission_attempted'],
                               device=STATE['device'], reason=str(error)), 1
        write(out/'report.json', report)
        return code
    finally:
        for sig, handler in previous.items():
            signal.signal(sig, handler)


if __name__ == '__main__':
    raise SystemExit(main())

"""HBT5 packet preparation and a workload delegate for the existing GS1 worker.

GS1 continues to own all jobs, locks, non-expiring GPU leases and recovery.
This module supplies its existing backend injection interface; it is not a new
remote service. Contract: doc/AI-COMPILER-HBT5-BF16-QUALIFICATION.md.
"""
import argparse
import os
from pathlib import Path
import signal
import sys
import tarfile

from hbt5_contract import inventory, metadata, require, loads, write, sha, digest, _services
from gpu_test_suite_common import snapshot
from package_mla_q7_results import snapshot_file
from validate_mla_q7_results import Archive
from gpu_test_worker_state import Store
from gpu_test_worker import Worker, identity

OWNED = ('hbt5_contract.py', 'hbt5_runner.py', 'hbt5_return.py', 'hbt5_worker.py')


def prepare(source, source_id, output):
    """Seal reviewed native/corpus inputs plus trusted adapters in a fresh packet.

    Compile nothing and preserve the original input metadata/manifest alongside
    the installed metadata. The packet is ready only after receiver-side review
    of its new held ID; preparation never approves numerical/timing policies.
    """
    source = Path(source).resolve()
    original = inventory(source, source_id)
    output = Path(output).absolute()
    require(output.resolve() != source and source not in output.resolve().parents,
            'packet output overlaps frozen inputs')
    output.mkdir(parents=True, exist_ok=False)
    table = loads(original.read('hbt5.json'))
    require(not any(n.startswith(('tools/', 'services/')) or n in
                    ('input-hbt5.json', 'input-SHA256SUMS') for n in original.files),
            'input uses reserved adapter paths')
    for name in original.files:
        target = output/name
        require(not snapshot_file(source/name, target), 'input changed during preparation')
        require(sha(target) == original.files[name], 'copied input hash differs')
    (output/'input-hbt5.json').write_bytes(original.read('hbt5.json'))
    (output/'input-SHA256SUMS').write_bytes((source/'SHA256SUMS').read_bytes())
    (output/'tools').mkdir()
    (output/'services').mkdir()
    for name in OWNED:
        require(not snapshot_file(Path(__file__).with_name(name), output/'tools'/name), 'adapter changed')
    # Preserve existing service source bytes. No editable fork is introduced;
    # flat local service imports retain their original owner and contract.
    for path in sorted(_services.glob('*.py')):
        require(not path.is_symlink(), 'linked service source')
        require(not snapshot_file(path, output/'services'/path.name), 'service source changed')
    table.update(runner_sha256=sha(output/'tools/hbt5_runner.py'), input_manifest_sha256=source_id)
    write(output/'hbt5.json', table)
    text = ''.join(sha(p)+'  '+p.relative_to(output).as_posix()+'\n'
                   for p in sorted(output.rglob('*')) if p.is_file())
    (output/'SHA256SUMS').write_text(text)
    identity = digest(text.encode())
    metadata(output, identity)
    archive = Path(str(output)+'.tar.gz')
    with archive.open('xb') as raw:
        with tarfile.open(fileobj=raw, mode='w:gz') as tar:
            for path in sorted(output.rglob('*')):
                tar.add(path, arcname=output.name+'/'+path.relative_to(output).as_posix(), recursive=False)
    return dict(packet_sha256=identity, path=str(output), archive=str(archive), archive_sha256=sha(archive))


def registration(packet_root, packet_id, archive_path, archive_id):
    """Reuse the Q7 archive scanner to bind exact installed and transported bytes."""
    packet, table = metadata(packet_root, packet_id)
    archive_path = Path(archive_path).resolve()
    scanned = Archive(archive_path, archive_id, 8*1024**3, 20000, 32*1024**2,
                      root_prefix=packet.root.name+'/')
    require(scanned.hashes == dict(packet.files, SHA256SUMS=packet_id),
            'installed packet and source archive differ')
    require(table['runner_sha256'] == packet.files['tools/hbt5_runner.py'], 'runner identity differs')
    return dict(packet_id=packet_id, path=str(packet.root), archive=str(archive_path),
                archive_sha256=archive_id, runner_sha256=table['runner_sha256'],
                adapter='open64.hbt5.bf16.gs1.v1', producer_commit=table['source_commit'])


class HBT5_BACKEND:
    """Supply fixed workload commands to GS1 without altering its ownership model."""
    def __init__(self, store, sanitizer):
        """Borrow the one host-local GS1 store and operator-selected tool path."""
        self.store, self.sanitizer = store, Path(sanitizer).resolve()

    def verify(self, packet):
        """Reauthenticate installed and transport bytes before any executable child."""
        require(packet.get('adapter') == 'open64.hbt5.bf16.gs1.v1', 'not an HBT5 packet')
        require(registration(packet['path'], packet['packet_id'], packet['archive'],
                             packet['archive_sha256']) == packet, 'registered source changed')

    def runner(self, job, folder, grace):
        """Translate only controls admitted by the frozen protocol; never retune."""
        _, table = metadata(job['packet']['path'], job['packet']['packet_id'])
        request = job['request']
        require(request['samples'] == table['policy']['pairs'] and
                request['warmup'] == table['policy']['warmup'] and
                request['profiling'] == 'off' and not request['profile_timeline'],
                'job controls differ from frozen BF16 protocol')
        command = [sys.executable, Path(job['packet']['path'])/'tools/hbt5_runner.py',
                   '--packet', job['packet']['path'], '--expected-sha256', job['packet']['packet_id'],
                   '--results-parent', folder/'work', '--store', self.store.root,
                   '--job-id', job['job_id'], '--sanitizer', self.sanitizer]
        if request['mode'] == 'check-only':
            command.append('--check-only')
        return command

    def collector(self, job, run, output):
        """Recovery collection preserves closed partial lanes through the same delegate."""
        return [sys.executable, Path(job['packet']['path'])/'tools/hbt5_return.py', 'collect',
                '--packet', job['packet']['path'], '--expected-sha256', job['packet']['packet_id'],
                '--run', run, '--output', output]

    def validator(self, job, archive, output):
        """A target-local review cannot supply receiving-operator authentication."""
        return [sys.executable, Path(job['packet']['path'])/'tools/hbt5_return.py', 'review',
                '--packet', job['packet']['path'], '--expected-sha256', job['packet']['packet_id'],
                '--archive', archive, '--archive-sha256', sha(archive), '--output', output]


def main(argv=None):
    """Expose preparation/registration and existing GS1 run/recovery, never SSH."""
    parser = argparse.ArgumentParser(description=__doc__)
    sub = parser.add_subparsers(dest='action', required=True)
    prep = sub.add_parser('prepare')
    prep.add_argument('--input', type=Path, required=True)
    prep.add_argument('--input-sha256', required=True)
    prep.add_argument('--output', type=Path, required=True)
    reg = sub.add_parser('register')
    reg.add_argument('--store', type=Path, required=True)
    reg.add_argument('--packet', type=Path, required=True)
    reg.add_argument('--packet-sha256', required=True)
    reg.add_argument('--archive', type=Path, required=True)
    reg.add_argument('--archive-sha256', required=True)
    run = sub.add_parser('run-once')
    run.add_argument('--store', type=Path, required=True)
    run.add_argument('--job-id', required=True)
    run.add_argument('--recover', action='store_true')
    run.add_argument('--sanitizer', type=Path, default=Path('/usr/local/cuda/bin/compute-sanitizer'))
    args = parser.parse_args(argv)
    if args.action == 'prepare':
        print(prepare(args.input, args.input_sha256, args.output))
    elif args.action == 'register':
        record = registration(args.packet, args.packet_sha256, args.archive, args.archive_sha256)
        Store(args.store).register_packet(record)
        print(record)
    else:
        store = Store(args.store)
        require(store.get(args.job_id)['packet'].get('adapter') == 'open64.hbt5.bf16.gs1.v1',
                'explicit HBT5 job required; do not claim unrelated queued work')
        worker = Worker(store, backend=HBT5_BACKEND(store, args.sanitizer))
        for sig in (signal.SIGTERM, signal.SIGINT):
            signal.signal(sig, worker.signal)
        if args.recover:
            result = worker.recover(args.job_id)
        else:
            # Worker.run_once also reconciles every abandoned strategy. Borrow
            # the same claim/execute services for this explicit job only; an
            # HBT5 companion must not recover a foreign backend's pending work.
            job = store.claim(identity(), args.job_id)
            result = worker.execute(job) if job else None
        print(result)
    return 0


if __name__ == '__main__':
    raise SystemExit(main())

"""HBT5 collection and independent, data-only qualification receiver.

Reuse the existing suite snapshot and Q7 streaming archive authenticator.
Returned modules are never imported or executed. No remote transport or lease
service lives here. See doc/AI-COMPILER-HBT5-BF16-QUALIFICATION.md.
"""
import argparse
import os
from pathlib import Path
import tarfile
import tempfile

from hbt5_contract import (RETURN_ROOT, SIDES, TOOLS, WALL, EVENT, metadata,
                          artifact, digest, require, loads, write, sha,
                          eligibility, check_sanitizer, matrix, paired_summary,
                          compare_output, integer, canonical, child_command)
from gpu_test_suite_common import snapshot
from validate_mla_q7_results import Archive


def collect(packet_root, packet_id, run, output):
    """Snapshot only drained named lanes and publish an immutable return pair.

    Preserve partial and failed lanes without upgrading them. This is the
    workload delegate of the existing collector lifecycle, not acceptance.
    """
    packet, _ = metadata(packet_root, packet_id)
    run, output = Path(run).resolve(), Path(output).absolute()
    require(run != packet.root and packet.root not in run.parents and
            output.resolve() != packet.root and packet.root not in output.resolve().parents,
            'return overlaps immutable source packet')
    checksum = Path(str(output)+'.sha256')
    require(not output.exists() and not output.is_symlink() and
            not checksum.exists() and not checksum.is_symlink(), 'return destination exists')
    output.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(prefix='.hbt5-return-', dir=output.parent) as temporary:
        work = Path(temporary)
        root = work/RETURN_ROOT[:-1]
        root.mkdir()
        notes = []
        for name in ('logs', 'correctness', *TOOLS, 'timing'):
            if (run/name).exists():
                snapshot(run/name, root/name, notes)
        for name in ('workflow.json', 'sanitizer-help.txt'):
            if (run/name).is_file() and not (run/name).is_symlink():
                from package_mla_q7_results import snapshot_file
                require(not snapshot_file(run/name, root/name), 'live collector input')
        write(root/'bundle.json', dict(schema='open64.hbt5.bf16.return.v1', packet_sha256=packet_id,
                                      collection_notes=notes, qualification='NOT_ASSESSED'))
        text = ''.join(sha(p)+'  '+p.relative_to(root).as_posix()+'\n'
                       for p in sorted(root.rglob('*')) if p.is_file())
        (root/'SHA256SUMS').write_text(text)
        archive = work/'return.tar.gz'
        with tarfile.open(archive, 'w:gz') as tar:
            for path in sorted(root.rglob('*')):
                tar.add(path, arcname=RETURN_ROOT+path.relative_to(root).as_posix(), recursive=False)
        sidecar = work/'checksum'
        sidecar.write_text(sha(archive)+'  '+output.name+'\n')
        # Existing collectors use same-filesystem link publication: no replace.
        os.link(archive, output)
        os.link(sidecar, checksum)
    return str(output)


def resources_check(resource, host, device):
    """Check actual RF/static/local/occupancy facts; never infer zero spilling."""
    attrs = resource['attributes']
    require(all(integer(attrs.get(x), 0, 2**31-1) for x in
                ('static_shared', 'local_bytes', 'registers', 'ptx_version', 'binary_version')) and
            integer(attrs.get('max_threads'), 1, 1024), 'invalid native function attributes')
    require(resource['dynamic_shared_bytes'] == host['dynamic_shared_bytes'] and
            integer(resource['active_blocks_per_sm'], 1, 64) and
            attrs['static_shared']+host['dynamic_shared_bytes'] <= device['shared_optin_bytes_per_block'] and
            host['threads'] <= min(attrs['max_threads'], device['max_threads_per_block']) and
            attrs['registers']*host['threads'] <= device['registers_per_block'],
            'actual native resource/occupancy limit exceeded')
    require(all(g <= device['grid_'+axis] for g, axis in zip(host['grid'], ('x', 'y', 'z'))),
            'actual grid limit exceeded')


def review(archive_path, archive_sha256, packet_root, packet_id, provenance=None):
    """Recheck all mandatory raw gates against independently held source bytes.

    Integrity alone cannot authenticate an arbitrary runner. An independently
    held operator provenance record is additionally necessary for hardware
    acceptance. Even that acceptance leaves calibration/promotion disabled.
    """
    packet, table = metadata(packet_root, packet_id)
    archive = Archive(archive_path, archive_sha256, 8*1024**3, 200000,
                      64*1024**2, 512*1024**2, root_prefix=RETURN_ROOT)
    require(sha(archive_path) == archive_sha256, 'return changed during authentication')
    def document(name):
        """Parse bounded authenticated data through the existing strict JSON reader."""
        require(name in archive.texts, 'missing/oversized returned document: '+name)
        return loads(archive.texts[name])
    bundle = document('bundle.json')
    require(bundle.get('schema') == 'open64.hbt5.bf16.return.v1' and
            bundle.get('packet_sha256') == packet_id and not bundle.get('collection_notes'),
            'return source/inventory/collection differs')
    workflow = document('workflow.json')
    require(workflow['packet_sha256'] == packet_id and workflow['automatic_promotion'] is False,
            'workflow source/authority differs')
    base = dict(schema='open64.hbt5.bf16.review.v1', archive_sha256=archive_sha256,
                packet_sha256=packet_id, automatic_promotion=False, model_calibration='UNQUALIFIED',
                execution_gpu_uuids=[], gates={}, findings=[])
    if workflow.get('check_only'):
        base.update(overall='INCOMPLETE', reason='CPU packet verification is not GPU qualification')
        return base
    require(type(workflow.get('exit_code')) is int, 'workflow exit is not an integer')
    if workflow['exit_code'] != 0:
        base.update(overall='INCOMPLETE' if workflow.get('exit_code') == 77 else 'FAIL',
                    reason=workflow.get('reason', 'execution did not complete'))
        return base
    steps = workflow['steps']
    require([s['label'] for s in steps] == ['correctness', *TOOLS, 'timing'] and
            all(type(s['exit_code']) is int and s['exit_code'] == 0 for s in steps),
            'missing/failed/duplicate/reordered mandatory child')
    command_identity = child_command(steps[0]['argv'], 'correctness', packet_id, workflow['job_id'])
    require(child_command(steps[-1]['argv'], 'timing', packet_id, workflow['job_id']) == command_identity,
            'timing child environment/path binding differs')
    correct = document('correctness/report.json')
    device = correct['device']
    ok, reason = eligibility(table['gpu_device'], device)
    require(ok, reason)
    require(table['target_runtime'] and device['driver_sha256'] ==
            table['target_runtime']['driver_sha256'] and workflow['sanitizer_sha256'] ==
            table['target_runtime']['sanitizer_sha256'], 'frozen target runtime identity differs')
    base['execution_gpu_uuids'] = [device['uuid']]
    cases = {c['id']: c for c in table['cases']}
    required = matrix(table)
    numerical = {}
    resource_identities = {}
    def check_report(report, lane):
        """Reject wrong native, host, source, oracle, descriptor and census joins."""
        require(report.get('status') == 'PASS' and report.get('gpu_execution') is True and
                report.get('packet_sha256') == packet_id and report.get('device') == device and
                report.get('job_id') == workflow['job_id'] and report.get('profiled') is False and
                report.get('policy') == table['policy'] and
                report.get('search_invocations') == 0 and
                report.get('mode') == ('timing' if lane == 'timing' else 'correctness'),
                'native report target/source/instrumentation differs')
        env = report['environment']
        require(len(env) == 2 and all(r['argv'] == ['nvidia-smi', '-q'] and
                type(r['exit_code']) is int and r['exit_code'] == 0 and
                r['stdout'] == label+'.stdout' and r['stderr'] == label+'.stderr' and
                archive.texts.get(lane+'/'+r['stdout']) and lane+'/'+r['stderr'] in archive.texts
                for r, label in zip(env, ('environment-before', 'environment-after'))),
                'raw environment observations missing')
        seen = set()
        for row in report['cases']:
            key = (row['case_id'], row['variant'], row['side'], row['offset'], row['repeat'])
            require(type(row['offset']) is int and integer(row['repeat'], 0,
                    table['policy']['pairs']-1 if lane == 'timing' else 1), 'untyped invocation ordinal')
            if lane == 'timing':
                # Timing verification occurs after every wall/event paired batch.
                key = (*key, row['boundary'])
            else:
                require(row.get('boundary') is None, 'correctness record has timing authority')
            require(key not in seen, 'duplicate invocation record')
            seen.add(key)
            require(row['case_id'] in cases and row['side'] in SIDES and row['offset'] in (0, 2),
                    'unknown returned invocation')
            case = cases[row['case_id']]
            variant = next((v for v in case['variants'] if v['id'] == row['variant']), None)
            require(variant is not None, 'unknown corpus variant')
            selected = case['sides'][row['side']]
            host = selected['host']
            require(row['selected_sha256'] == digest(canonical(selected).encode()) and row['completion'] ==
                    'stream-synchronized-before-download-and-release', 'selected host/completion differs')
            require(set(row['inputs']) == {'a', 'b'} and row['inputs'] ==
                    {x: variant[x]['sha256'] for x in ('a', 'b')}, 'input identity differs')
            require(set(row['guards']) == {'a', 'b', 'c'} and
                    set(row['buffers']) == {'a', 'b', 'c'}, 'guard/storage census differs')
            sizes = dict(a=2*case['m']*case['k'], b=2*case['k']*case['n'], c=2*case['m']*case['n'])
            for name in ('a', 'b', 'c'):
                buffer = row['buffers'][name]
                prefix = 256+(row['offset'] if name == 'c' else 0)
                require(integer(buffer['base'], 256, 2**64-1) and buffer['base'] % 256 == 0 and
                        buffer['prefix'] == prefix and buffer['size'] == sizes[name] and
                        buffer['address'] == buffer['base']+prefix, 'actual argument storage differs')
                path = lane+'/'+row['guards'][name]
                require(archive.hashes.get(path) == digest(b'\xa7'*(prefix+256)), 'raw guard mismatch')
            ranges = [(b['base'], b['address']+b['size']+256) for b in row['buffers'].values()]
            require(all(a1 <= b0 or b1 <= a0 for i, (a0, a1) in enumerate(ranges)
                        for b0, b1 in ranges[i+1:]), 'aliased actual tensor allocations')
            descriptors = row['descriptors']
            require(len(descriptors) == len(host['maps']), 'descriptor census differs')
            for i, item in enumerate(descriptors):
                require(item['operand'] == ('a', 'b')[i] and item['spec'] == host['maps'][i] and
                        item['source_address'] == row['buffers'][item['operand']]['address'] and
                        item['host_alignment'] == 64 and integer(item['device_address'], 64, 2**64-1) and
                        item['device_address'] % 64 == 0 and len(bytes.fromhex(item['bytes'])) == 128 and
                        bytes.fromhex(item['bytes']) != bytes(128),
                        'actual tensor-map ABI/input differs')
                start = item['device_address']
                require(all(start+128 <= left or right <= start for left, right in ranges),
                        'aliased actual descriptor allocation')
                ranges.append((start, start+128))
            require(row['arguments'] == [row['buffers'][x]['address'] for x in ('a', 'b', 'c')]+
                    [x['device_address'] for x in descriptors], 'actual launch argument order differs')
            resources_check(row['resources'], host, device)
            resource_key = (case['id'], row['side'])
            require(resource_identities.setdefault(resource_key, row['resources']) == row['resources'],
                    'same-cubin native resources differ across lanes')
            require(type(row['setup_us']) in (int, float) and row['setup_us'] >= 0,
                    'missing separate setup measurement')
            rule = variant['references'][row['side']]
            path = lane+'/'+row['output']
            require(path in archive.hashes, 'raw output missing')
            if rule['kind'] == 'bf16-bits':
                require(archive.hashes[path] == rule['output']['sha256'], 'raw BF16 oracle mismatch')
            else:
                numerical.setdefault(path, {})[canonical(rule)] = rule
        expected = required if lane != 'timing' else {
            (c['id'], c['variants'][0]['id'], side, offset, pair, boundary)
            for c in table['cases'] for side in SIDES for offset in (0, 2)
            for pair in range(table['policy']['pairs']) for boundary in ('wall', 'event')}
        require(seen == expected, 'incomplete invocation/alignment/repeat/corpus census')
    check_report(correct, 'correctness')
    for tool in TOOLS:
        report = document(tool+'/report.json')
        log = archive.texts['logs/'+tool+'.stdout'].decode()+archive.texts['logs/'+tool+'.stderr'].decode()
        check_sanitizer(tool, 0, log, report)
        require('sanitizer-help.txt' in archive.texts, 'missing sanitizer capability evidence')
        flags = __import__('mla_q7_common').sanitizer_flags(tool, archive.texts['sanitizer-help.txt'].decode())
        argv = next(s['argv'] for s in steps if s['label'] == tool)
        require(argv[1:1+len(flags)] == flags, 'sanitizer instrumentation differs')
        require(child_command(argv[1+len(flags):], tool, packet_id, workflow['job_id']) == command_identity,
                'sanitizer child source/owner binding differs')
        check_report(report, tool)
    timing = document('timing/report.json')
    check_report(timing, 'timing')
    expected = {(c['id'], offset, boundary) for c in table['cases']
                for offset in (0, 2) for boundary in ('wall', 'event')}
    seen, statistics = set(), []
    for row in timing['timings']:
        key = (row['case_id'], row['offset'], row['boundary'])
        require(key in expected and key not in seen and row['scope'] ==
                (WALL if row['boundary'] == 'wall' else EVENT), 'timing census/boundary differs')
        seen.add(key)
        statistics.append(dict(case_id=row['case_id'], offset=row['offset'], boundary=row['boundary'],
                               **paired_summary(row['pairs'], table['policy'], len(expected))))
    require(seen == expected, 'missing paired timing boundary')
    # The original Archive authenticates every raw member first. A second
    # bounded streaming pass reads numerical outputs only, without extraction.
    if numerical:
        with tarfile.open(archive_path, 'r|*') as tar:
            for member in tar:
                name = member.name[len(RETURN_ROOT):]
                if name in numerical:
                    require(member.size <= 32*1024**2, 'numerical output exceeds budget')
                    raw = tar.extractfile(member).read()
                    for rule in numerical.pop(name).values():
                        compare_output(raw, artifact(packet, rule['output']), rule)
        require(not numerical, 'numerical output disappeared')
        require(sha(archive_path) == archive_sha256, 'return changed during numerical read')
    authenticated = False
    if provenance is not None:
        require(provenance.get('packet_sha256') == packet_id and
                provenance.get('archive_sha256') == archive_sha256 and
                provenance.get('job_id') == workflow['job_id'] and
                provenance.get('gpu_uuid') == device['uuid'] and
                provenance.get('runner_sha256') == table['runner_sha256'] and
                provenance.get('reviewed_execution') is True and
                provenance.get('environment_reviewed') is True and bool(provenance.get('operator')),
                'independently held target provenance differs')
        authenticated = True
    resource_rows = [dict(case_id=key[0], side=key[1], **value)
                     for key, value in resource_identities.items()]
    base.update(overall='PASS_REPORTED' if authenticated else 'INCOMPLETE', statistics=statistics,
                native_resources=resource_rows, target_provenance_authenticated=authenticated,
                gates=dict(correctness='validated', resources='validated', sanitizers='validated',
                           timing='validated' if all(r['disposition'] == 'no_material_regression'
                                                     for r in statistics) else 'inconclusive',
                           hardware_acceptance='validated' if authenticated else 'incomplete',
                           automatic_selection='disabled'),
                reason='finite raw gates rechecked; calibration and automatic selection remain unqualified')
    if any(r['disposition'] == 'regression' for r in statistics):
        base['overall'] = 'FAIL'
    elif any(r['disposition'] == 'inconclusive' for r in statistics):
        base['overall'] = 'INCOMPLETE'
    return base


def main(argv=None):
    """Collect closed data or inspect a held return without executing its code."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('action', choices=('collect', 'review'))
    parser.add_argument('--packet', type=Path, required=True)
    parser.add_argument('--expected-sha256', required=True)
    parser.add_argument('--run', type=Path)
    parser.add_argument('--archive', type=Path)
    parser.add_argument('--archive-sha256')
    parser.add_argument('--provenance', type=Path)
    parser.add_argument('--output', type=Path, required=True)
    args = parser.parse_args(argv)
    if args.action == 'collect':
        collect(args.packet, args.expected_sha256, args.run, args.output)
        return 0
    args.output.mkdir(parents=True, exist_ok=False)
    try:
        result = review(args.archive, args.archive_sha256, args.packet, args.expected_sha256,
                        loads(args.provenance.read_bytes()) if args.provenance else None)
    except (OSError, ValueError, KeyError, TypeError, tarfile.TarError) as error:
        result = dict(overall='INVALID', reason=str(error), automatic_promotion=False,
                      execution_gpu_uuids=[])
    write(args.output/'summary.json', result)
    (args.output/'summary.md').write_text('# HBT5 BF16 receiver\n\n'+result['overall']+'\n\n'+
                                       result.get('reason', '')+'\n\nAutomatic promotion: disabled.\n')
    return {'PASS_REPORTED': 0, 'FAIL': 1, 'INCOMPLETE': 2, 'INVALID': 3}[result['overall']]


if __name__ == '__main__':
    raise SystemExit(main())

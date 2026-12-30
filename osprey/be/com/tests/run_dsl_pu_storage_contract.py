#!/usr/bin/env python3
"""Exercise real program-pool lifetimes and retain independently reopened IR."""
import argparse
import difflib
import hashlib
import json
import os
from pathlib import Path
import re
import subprocess


def main():
    """Run only into a fresh directory; failures retain exact commands/logs."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--build-dir', type=Path, required=True)
    parser.add_argument('--output-dir', type=Path, required=True)
    args = parser.parse_args()
    root = args.output_dir.resolve()
    root.mkdir(parents=True, exist_ok=False)
    build = args.build_dir.resolve() / 'osprey/targdir'
    commands = []
    receipt = dict(schema='dsl-pu-storage-v1', status='failed', gpu_verified=False)

    def run(argv, log, environment=None):
        """Preserve invocation and both streams without hiding failed checks."""
        env = dict(os.environ)
        env.update(environment or {})
        argv = list(map(str, argv))
        result = subprocess.run(argv, cwd=root, env=env, text=True,
            stdout=subprocess.PIPE, stderr=subprocess.STDOUT, timeout=240)
        (root / log).write_text(result.stdout)
        commands.append(dict(argv=argv, cwd=str(root), environment=environment or {},
                             returncode=result.returncode))
        if result.returncode:
            raise RuntimeError(log + ': ' + result.stdout[-3000:])

    try:
        run([build / 'ir_tools/dsl_pu_storage_contract_test', root], 'producer.log')
        trace = (root / 'storage.t').read_text()
        rows = [line.split() for line in trace.splitlines() if line.startswith('PU_STORAGE 1 CYCLE ')]
        if len(rows) != 16 or any(row[3:] != [str(i), str(int(i % 2 == 0)), '1', '0', 'inactive', 'real']
                                  for i, row in enumerate(rows)):
            raise RuntimeError('incomplete ownership/lifetime cycle evidence')
        if 'PU_STORAGE 1 RESULT pass 16 8 no\n' not in trace:
            raise RuntimeError('fixture did not complete')
        for i in range(0, 16, 2):
            for boundary in ('before', 'after'):
                image = root / f'case-{i}.{boundary}.B'
                run([build / 'ir_tools/ir_b2a', '-st', '-src', image,
                     image.with_suffix('.T')], image.name + '.reopen.log')
            before = root / f'case-{i}.before.T'
            after = root / f'case-{i}.after.T'
            delta = ''.join(difflib.unified_diff(before.read_text().splitlines(True),
                after.read_text().splitlines(True), fromfile=before.name, tofile=after.name))
            (root / f'case-{i}.before-after.diff').write_text(delta)
            if delta:
                raise RuntimeError('ownership/output boundary changed mapped semantics')
        for label, env in (
            ('dst-lifecycle', {'OPEN64_DSL_DST_LIFECYCLE_ONLY': '1'}),
            ('structured-region', {'OPEN64_DSL_STRUCTURED_REGION_ONLY': '1'})):
            run([build / 'ir_tools/dsl_builder_contract_test'], label + '.log', env)
        diagnostic = root / 'pool-diagnostic'
        diagnostic.mkdir()
        run([build / 'ir_tools/dsl_pu_storage_contract_test', diagnostic],
            'pool-diagnostic/producer.log',
            {'PURIFY_MEMPOOLS': 'ON-TRACE', 'MALLOC_CHECK_': '3'})
        owners = ('DSL builder program metadata', 'pool lifetime clone metadata')
        live = {owner: set() for owner in owners}
        allocations = dict.fromkeys(owners, 0)
        pattern = re.compile(r'^pool (.*), (alloc|realloc|free|pop-free|freed block) (\S+)')
        for line in (diagnostic / 'producer.log').read_text().splitlines():
            match = pattern.match(line)
            if not match or match[1] not in live:
                continue
            owner, operation, address = match.groups()
            address = address.rstrip(',')
            if operation in ('alloc', 'realloc'):
                if address in live[owner]:
                    raise RuntimeError('duplicate live pool allocation: ' + line)
                live[owner].add(address)
                allocations[owner] += 1
            else:
                if address not in live[owner]:
                    raise RuntimeError('unmatched pool release: ' + line)
                live[owner].remove(address)
        if any(live.values()) or not all(allocations.values()):
            raise RuntimeError('corrected metadata pools were not fully reclaimed')
        reports = root / 'reports'
        reports.mkdir()
        summary = ('# What it summarizes: builder/clone pool ownership, repeated release, real output survival and mapped parity.\n'
                   'cycles=16 output_pairs=8 mapped_reopens=16 raw_diffs=empty '
                   'clone_frames=explicit builder_frames=replacement_or_abort gpu=no\n'
                   'pool_diagnostic=PURIFY_MEMPOOLS_ON_TRACE metadata_outstanding=0 '
                   'whole_compiler_leak_certification=no\n')
        (reports / 'optimization-summary.log').write_text(summary)
        (reports / 'storage.log').write_text(summary.splitlines(True)[0] + trace)
        receipt.update(status='passed', cycles=16, output_pairs=8, mapped_reopens=16,
                       raw_differences='empty', focused_builder_lanes=2,
                       diagnostic_allocations=allocations, metadata_outstanding=0,
                       whole_compiler_leak_certification=False)
    finally:
        (root / 'commands.json').write_text(json.dumps(commands, indent=2) + '\n')
        receipt['files'] = {str(p.relative_to(root)): hashlib.sha256(p.read_bytes()).hexdigest()
                            for p in sorted(root.rglob('*')) if p.is_file()}
        (root / 'receipt.json').write_text(json.dumps(receipt, indent=2, sort_keys=True) + '\n')
    print(json.dumps({key: value for key, value in receipt.items() if key != 'files'}, sort_keys=True))


if __name__ == '__main__':
    main()

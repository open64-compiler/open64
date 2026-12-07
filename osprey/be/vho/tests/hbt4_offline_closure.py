"""Read-only HBT4 offline integration audit over authenticated HBT0/HBT3 evidence.

Reuse the frozen byte comparator, host/event oracle and cost gate. New compiler
work belongs to existing runners, never this auditor. No GPU timing, opaque-map
or hardware correctness is inferred. Controlling plan:
doc/AI-COMPILER-H20-BF16-TILING-INTEGRATION-PLAN-v0.1.md.
"""
import argparse
import json
import math
import os
from pathlib import Path
import re
import subprocess
import hashlib
import tarfile

from hbt0_baseline import HEX, audit_receipt, checked_file, read_json, sha256
from hbt0_local_compare import compare_local, cuda_body_sha256
from hbt0_offline_contracts import cost_gate, host_contract, validate_events

PRODUCER = 'bf8386b9b3d2a9e113b2e83806f7aab8634e5ef0'
A7 = 'a7daf6cc9d161f11786a88be96a76278695ec7103b210621485fb1be1c049dd5'
D3 = 'd3a4e0b11988cdc177cfa9a4b91f46e65f772b3ec8de19d78356c4842de12f44'
PINS = {
    'movement': ('ai-optimization/research/h3-movement-cost/sha256-20ea93a69bc38a24b7fd70686686a60dd73da81a00718e23619af132a51aadcd',
                 '15240a82a67e3e5c52c3a00d90dfad5914cb95b1a3582e48f74fddb2363cbdf4'),
    'routing': ('ai-optimization/h20-bf16/hbt2/sha256-b9eeca6f4ffea3051a387613653cd3065c031510d07d7b044243be47b59b2766',
                '88925f9abdae7436e9b4b2b4c6ed04950d97ac9c7b0ad214959264cddab56f21'),
    'baseline': ('ai-optimization/h20-bf16/hbt0/local/closure/sha256-' + D3,
                 'e7e256b5e45d21efa72e6376b4c012f2fb300774df1ee0c7b21c57429e2c661d'),
    'integrated': ('ai-optimization/h20-bf16/hbt3/sha256-67f200f3b379a58e7f758fd63cf8ef5fa11f5de4720f3d84e5fa4878c36ee5a1',
                   'c17f9ea1fbf079a0722cb44313f1a841cb67e4e1a7c7e78bfc882447f78ddaaf'),
    'completion': ('ai-optimization/h20-bf16/hbt3/completion/sha256-a685bfba5c4b33dbe846465d958fe2305ccf8992676b67cc92e173b96cbde896',
                   'bdfa03af557fd46ef9d9f80bf9dc21e29ad2deec5dece5b5e10a619ae51c3df0')}
AUDIT_FILES = {
    'osprey/be/vho/tests/hbt4_offline_closure.py',
    'osprey/be/vho/tests/test_hbt4_offline_closure.py',
    'osprey/be/vho/tests/fhe_impactful_test_manifest.json',
    'doc/AI-COMPILER-HBT4-OFFLINE-INTEGRATION-CLOSURE.md',
    'doc/HOST-TARGET-COMPILER-DEVELOPMENT-PROTOCOL.md',
    'doc/AI-COMPILER-H20-BF16-TILING-INTEGRATION-PLAN-v0.1.md'}
PRODUCT_SUFFIXES = {'.B', '.T', '.cu', '.ptx', '.cubin'}
F32_CASES = {'joint-' + x for x in ('short', 'long', 'edges', 'default')} | {
    'h4-' + x for x in ('aligned', 'budget', 'legacy')}
EXTRA_CASES = {'pilot-explicit-unknown', 'large-explicit-unknown',
               'ragged-full-tile-refusal', 'unsupported-two-op'}
FALLBACK_CASES = {
    'k64-refused', 'tma-refused', 'producer3-optin-refused',
    'producer4-optin-refused', 'producer-threads-refused', 'outer-threads-refused',
    'wide-register-refused', 'wide-optin-refused', 'outer-optin-refused',
    'producer4-sm-refused', 'k64-sm-refused'} | {'no-checkpoint-%02d' % x for x in range(14)}


def require(condition, reason):
    """Refuse incomplete/contradictory audit inputs without modifying evidence."""
    if not condition:
        raise ValueError(reason)


def exact_ids(rows, field, expected):
    """Require a complete unique protected census; no unsupported relabeling."""
    observed = [row[field] for row in rows]
    require(len(observed) == len(set(observed)) and set(observed) == set(expected),
            'missing, extra or duplicate protected case')


def case_disposition(changed, missing):
    """Missing proof blocks closure; any executed-product difference needs H20."""
    return ('incomplete' if missing else 'hardware_requalification_required'
            if changed else 'offline_execution_preserved')


def compare_case(left, right, case_id, names, empty_logs=False):
    """Compare raw products independently; only the frozen CUDA clock may differ.

    The caller authenticates the baseline and supplies its fixed required roles.
    Explicit empty_logs accepts a frozen quiet-success log, never empty IR or
    native output; log presence is still mandatory. Missing/unsafe evidence and
    extra selected products are visible blockers, never normalized or omitted.
    """
    left, right = Path(left), Path(right)
    expected = set(names)
    if (left / 'compiler.log').exists():
        expected.add('compiler.log')
    require(expected, 'empty protected case')
    changed, missing, incidental, evidence = [], [], [], []
    actual = {p.name for p in right.iterdir() if p.suffix in PRODUCT_SUFFIXES}
    for name in sorted(actual - expected):
        changed.append('extra:' + name)
    for name in sorted(expected):
        try:
            before, after = checked_file(left, name), checked_file(right, name)
            require(before.stat().st_size and after.stat().st_size or
                    empty_logs and name.endswith('.log') and before.stat().st_size == 0, 'empty protected file')
            a, b = sha256(before), sha256(after)
            if a != b:
                if name.endswith('.cu') and cuda_body_sha256(before.read_bytes()) == cuda_body_sha256(after.read_bytes()):
                    incidental.append(name)
                else:
                    changed.append(name)
            evidence.append(dict(name=name, baseline_sha256=a, candidate_sha256=b))
        except (OSError, ValueError) as error:
            missing.append(name + ': ' + str(error))
    return dict(case=case_id, disposition=case_disposition(changed, missing),
                changed=changed, missing=missing, incidental_timestamp_only=incidental,
                evidence=evidence)


def audit_command_pair(left, right, expected):
    """Bind actual option vectors to independently frozen caller intent."""
    for root in (left, right):
        value = read_json(checked_file(root, 'command.json'))
        argv = value['argv'] if isinstance(value, dict) else value
        require(argv == expected, 'paired option vector changed')


def protected_roles(root):
    """Derive required image roles only from an independently authenticated root."""
    return {p.name for p in root.iterdir() if p.suffix in PRODUCT_SUFFIXES} | {'compiler.log'}


def audit_record(root, expected, outcome):
    """Require a fresh producer's exact command and explicit successful/refusal exit."""
    value = read_json(checked_file(root, 'command.json'))
    require(isinstance(value, dict) and value.get('argv') == expected and
            type(value.get('returncode')) is int, 'fresh command/outcome record missing or changed')
    code = value['returncode']
    require(code != 0 if outcome == 'refusal' else code == outcome, 'fresh producer outcome changed')


def audit_extra_cases(baseline, supplement):
    """Check all four frozen source boundaries with mandatory success/refusal roles."""
    rows = read_json(supplement / 'extra-pairs/report.json')
    exact_ids(rows, 'case', EXTRA_CASES)
    results = []
    for row in rows:
        name = row['case']
        before = baseline / 'extra-boundaries' / name
        c = supplement / 'extra-pairs' / name
        expected = read_json(before / 'command.json')
        outcome = 'refusal' if name == 'unsupported-two-op' else 0
        for side in ('a', 'b'):
            audit_record(c / side, expected, outcome)
            if outcome == 'refusal':
                require(not (c / side / 'selected.B').exists() and
                        b'expects one verified dense BF16 matmul' in (c / side / 'compiler.log').read_bytes(),
                        'unsupported source no-output/diagnostic contract changed')
        require(sha256(c / 'a/input.B') == sha256(before / 'input.B'), 'extra input was rebaselined')
        names = protected_roles(before)
        result = compare_case(c / 'a', c / 'b', 'extra/' + name, names)
        anchor = compare_case(before, c / 'a', 'baseline-extra/' + name, names)
        require(anchor['disposition'] == 'offline_execution_preserved', 'extra frozen baseline output changed')
        results.append(result)
    return results


def audit_defaults(baseline, integrated, supplement):
    """Bind all twelve default/control edges to frozen options and required outputs."""
    frozen = read_json(baseline / 'matched-defaults/report.json')
    require(len(frozen) == 12, 'frozen default census')
    results = []
    for row in frozen:
        name = row['case']
        before = baseline / 'matched-defaults' / name
        after = supplement / 'matched-defaults-v2' / name
        audit_record(after, read_json(before / 'command.json'), 0)
        result = compare_case(before, after, 'default/' + name + ':' + row['reference'], protected_roles(before))
        target = integrated / 'boundaries-v3' / row['reference']
        require(sha256(after / 'selected.B') == sha256(target / 'selected.B'), 'default/control image changed')
        results.append(result)
    return results


def audit_f32_commands(case, row):
    """Fix each selected-image filename and both independent reader/emitter handoffs."""
    name = row['case']
    image = 'gemm.device.B' if name.startswith('joint-') else 'selected.B'
    require(row.get('selected_image') == image, 'wrong F32 selected image')
    commands = read_json(case / 'commands.json')
    expected = []
    for side in ('a', 'b'):
        cwd = '/closure/f32-closure-v4/' + name + '/' + side
        reader = ['/build/osprey/targdir/ir_tools/ir_b2a', '-st', '-src', image]
        emitter = ['/build/osprey/targdir/whirl2c/whirl2c', '-cuda', '-ft,emit.phase.trace',
                   '-CLIST:dotc_file=kernel.cu', '-fB,' + image, 'source.cu']
        expected.extend(dict(argv=argv, returncode=0, side=side, cwd=cwd) for argv in (reader, emitter))
    require(commands == expected, 'F32 reader/emitter command/outcome changed')
    return image


def authenticate(review_root):
    """Authenticate immutable receipts and the complete original-file supplement.

    The original manifest's historical nested-manifest omission is covered by
    its already pinned HBT0 supplement, never repaired or silently ignored here.
    """
    roots, records = {}, {}
    for role, (relative, pin) in PINS.items():
        roots[role] = Path(review_root) / relative
        records[role] = audit_receipt(roots[role], pin)
    original = Path(review_root) / ('ai-optimization/h20-bf16/hbt0/local/sha256-' + A7)
    manifest = checked_file(roots['baseline'], 'parent-complete-inventory.SHA256SUMS')
    require(sha256(manifest) == '8f205c5a1b417579526c78b210df89a2a4b8c48206facbae63ea5329e29103bd', 'original supplement pin')
    names = set()
    for line in manifest.read_text().splitlines():
        digest, name = line.split('  ', 1)
        require(HEX.fullmatch(digest) and name not in names, 'bad original supplement')
        require(sha256(checked_file(original, name)) == digest, 'original artifact digest')
        names.add(name)
    members = list(original.rglob('*'))
    require(not any(p.is_symlink() for p in members), 'original symlink')
    require({str(p.relative_to(original)) for p in members if p.is_file()} == names, 'original inventory changed')
    require(sha256(original / 'baseline.json') == A7, 'original baseline pin')
    require(sha256(roots['baseline'] / 'extended-baseline.json') == D3, 'admitted baseline pin')
    completion = read_json(roots['completion'] / 'report.json')
    require(completion['commit'] == PRODUCER and completion['committed_sources_match_retained_snapshot'] is True,
            'integration producer source binding')
    require(completion['primary_manifest_sha256'] == PINS['integrated'][1] and
            completion['final_path_replay']['status'] == 'passed', 'integration final-path binding')
    roots['original'] = original
    records['original'] = dict(status='complete_supplement_authenticated', files=len(names))
    return roots, records


def audit_source(repo):
    """Prove all production inputs still match the certified integration commit.

    HBT4 may change only these audit/test/documentation files. Include untracked
    paths and all staged edits; unknown production impact invalidates reuse.
    """
    def git(*args):
        """Read source identity only; never switch branches or fetch objects."""
        return subprocess.check_output(['git', '-C', str(repo), *args], text=True).strip()
    subprocess.run(['git', '-C', str(repo), 'merge-base', '--is-ancestor', PRODUCER, 'HEAD'], check=True)
    changed = set(git('diff', '--name-only', PRODUCER, 'HEAD').splitlines())
    changed.update(git('diff', '--cached', '--name-only', PRODUCER).splitlines())
    changed.update(git('diff', '--name-only').splitlines())
    changed.update(git('ls-files', '--others', '--exclude-standard').splitlines())
    require(changed <= AUDIT_FILES, 'unreviewed production change invalidates inherited producer')
    return dict(producer_commit=PRODUCER, audit_commit=git('rev-parse', 'HEAD'),
                changed_files=sorted(changed), production_inputs='unchanged')


def audit_cost(root, baseline):
    """Recompute every fixed observation and exact paired image, not pass flags."""
    protocol = read_json(root / 'cost-protocol-v3.json')
    require(protocol == read_json(baseline / 'cost-protocol-v3.json'), 'cost protocol changed')
    folder = root / 'cost/full-corpus-final'
    commands = read_json(folder / 'frozen-commands.json')
    expected = []
    for c in sorted((baseline / 'recipes-a').glob('[0-9][0-9]')):
        cmd = next(read_json_line['argv'] for read_json_line in
                   (json.loads(line) for line in (c / 'commands.jsonl').read_text().splitlines())
                   if '/driver/opencc' in read_json_line['argv'][0])
        expected.append([c.name, cmd])
    for label in ('short', 'long', 'edges', 'default'):
        cmd = next(json.loads(line) for line in (baseline / 'f32-joint' / label / 'commands.log').read_text().splitlines()
                   if '/driver/opencc' in line)
        expected.append(['f32-joint-' + label, cmd])
    h4 = read_json(baseline / 'f32-h4/commands.json')
    for label in ('h20_96gb-aligned', 'h20_96gb-budget', 'h20_96gb-legacy'):
        row = next(x for x in h4 if x['label'] == 'driver' and Path(x['cwd']).name == label)
        cmd = [re.sub(r'gemm_hierarchy_checkpoint=[^:]+', 'gemm_hierarchy_checkpoint=retention', x) for x in row['argv']]
        expected.append(['f32-h4-' + label, cmd])
    require(commands == expected and len(commands) == 40, 'cost command corpus changed')
    raw = read_json(folder / 'raw.json')
    require(len(raw) == 16 and {(x['sample'], x['build']) for x in raw} ==
            {(i, side) for i in range(-1, 7) for side in ('a', 'b')}, 'missing cost observations')
    order = [(i, side) for i in range(-1, 7) for side in (('a', 'b') if i % 2 == 0 else ('b', 'a'))]
    require([(x['sample'], x['build']) for x in raw] == order, 'cost observation rotation changed')
    samples = {'a': [], 'b': []}
    for row in raw:
        items = row['invocations']
        exact_ids(items, 'case', {x[0] for x in commands})
        require(all(not isinstance(x[k], bool) and isinstance(x[k], (int, float)) and x[k] > 0 and math.isfinite(x[k])
                    for x in items for k in ('cpu', 'elapsed', 'rss_kib')), 'invalid invocation observation')
        for metric in ('cpu', 'elapsed'):
            require(abs(sum(x[metric] for x in items) - row[metric]) < 1e-9, 'cost sum mismatch')
        require(max(x['rss_kib'] for x in items) == row['rss_kib'], 'peak RSS mismatch')
        if row['sample'] >= 0:
            samples[row['build']].append(row)
    gate = cost_gate(samples, protocol)
    comparisons = 0
    for batch in range(8):
        a, b = folder / ('%02d-a' % batch), folder / ('%02d-b' % batch)
        left = {str(p.relative_to(a)): p for p in a.rglob('*.B')}
        right = {str(p.relative_to(b)): p for p in b.rglob('*.B')}
        require(left.keys() == right.keys(), 'cost image census')
        for name, path in left.items():
            require(sha256(path) == sha256(right[name]), 'paired compiler image changed')
            comparisons += 1
    require(comparisons == 1056, 'missing paired compiler images')
    require(gate['status'] == 'passed', 'compiler cost is not qualified: ' + gate['status'])
    return dict(gate=gate, paired_B_comparisons=comparisons, evidence='authenticated inherited HBT3 window')


def audit_host(root):
    """Recheck all caller descriptors and raw events; mocks stay explicitly mocks."""
    report = read_json(root / 'host/report.json')
    rows = report['results']
    observed = [(r['case'], r['alignment']) for r in rows]
    require(len(observed) == 66 and set(observed) == {(('%02d' % i), align) for i in range(33) for align in (2, 4)}, 'host alignment coverage')
    contracts = {}
    for index in range(33):
        cid = '%02d' % index
        c = host_contract(root / 'recipes-admitted-final' / cid)
        require(c == read_json(root / 'recipes-admitted-final' / cid / 'host-contract.json'), 'host descriptor changed')
        contracts[cid] = c
    mutations = 0
    for row in rows:
        name = row['case'] + '-align' + ('0' if row['alignment'] == 4 else '2') + '.log'
        events = (root / 'host' / name).read_text().splitlines()
        require(events == row['events'], 'host report/raw trace disagreement')
        validate_events(contracts[row['case']], events)
        for i in range(len(events)):
            try:
                validate_events(contracts[row['case']], events[:i] + events[i + 1:])
            except ValueError:
                mutations += 1
            else:
                raise ValueError('host event deletion accepted')
    require(mutations == 916, 'host mutation coverage changed')
    epilogue = read_json(root / 'host/epilogues/report.json')
    require(len(epilogue['results']) == 16 and epilogue['alignment_mutation_rejected'] == 8,
            'epilogue guard coverage')
    return dict(mock_runs=66, event_deletions_rejected=mutations, selected_epilogue_runs=16,
                scope='external caller adapter only; native map bits and GPU races unverified')


def audit_protocol(root):
    """Require the authenticated numerical/protocol/link/source-isolation lanes."""
    for name in ('final-build-commands.json', 'final-capture-commands.json',
                 'validation-commands.json', 'extra-validation-commands.json'):
        require(all(x['returncode'] == 0 for x in read_json(root / name)), 'failed inherited required lane')
    for path, count in (('typed-simt/receipt.json', 18), ('wgmma-review/receipt.json', 10),
                        ('pipeline-review/receipt.json', 20)):
        require(len(read_json(root / path)['cases']) == count, 'numeric/protocol census')
    for name in ('typed-contract-final', 'typed-budget-final', 'live-pilot-final', 'live-large-final'):
        require('PASS' in (root / 'logs' / (name + '.log')).read_text(), 'missing shadow/source/budget evidence')
    for name in ('be.so', 'lw_inline'):
        text = (root / 'compiler-hbt3-final' / (name + '.nm.txt')).read_text()
        require('DSL_Builder_' not in text and 'Json::' not in text and 'DSL_h3_search_test_clock_us' not in text,
                'backend symbol leakage')
        require('not found' not in (root / 'compiler-hbt3-final' / (name + '.ldd.txt')).read_text(), 'backend link closure')
    return dict(status='passed', evidence='authenticated unchanged HBT3 compiler/native/host producers')


def audit_sdk(cuda_root, archive_root):
    """Verify every installed compiler/header/libdevice input against pinned SDK archives.

    Follow the existing assembler's ordered directory merge without extracting
    archives, modifying the toolkit, or trusting its installation timestamp.
    """
    description = read_json(archive_root / 'toolchain-receipt.json')
    expected = {}
    for component in description['components']:
        package = checked_file(archive_root, Path(component['relative_path']).name)
        require(sha256(package) == component['sha256'], 'CUDA SDK archive changed')
        with tarfile.open(package) as archive:
            for member in archive.getmembers():
                parts = Path(member.name).parts
                require(not Path(member.name).is_absolute() and '..' not in parts, 'unsafe SDK member')
                if len(parts) < 3 or member.isdir():
                    continue
                name = '/'.join(parts[1:])
                if member.issym():
                    require(not Path(member.linkname).is_absolute() and '..' not in Path(member.linkname).parts, 'unsafe SDK link')
                    expected[name] = ('link', member.linkname)
                else:
                    stream = archive.extractfile(member)
                    require(stream is not None, 'SDK member is not a regular input')
                    digest = hashlib.sha256()
                    for chunk in iter(lambda: stream.read(1048576), b''):
                        digest.update(chunk)
                    expected[name] = ('file', digest.hexdigest())
    members = list(cuda_root.rglob('*'))
    actual = {str(p.relative_to(cuda_root)) for p in members if p.is_file() or p.is_symlink()}
    require(actual == set(expected), 'installed CUDA SDK inventory changed')
    for name, (kind, value) in expected.items():
        path = cuda_root / name
        if kind == 'link':
            require(path.is_symlink() and os.readlink(path) == value, 'installed CUDA SDK link changed')
            path.resolve().relative_to(cuda_root.resolve())
        else:
            require(not path.is_symlink() and sha256(checked_file(cuda_root, name)) == value, 'installed CUDA SDK input changed')
    return dict(archives=len(description['components']), installed_inputs=len(expected), status='all_bytes_match')


def audit_fallback_handoff(slot, original, case, side, commands):
    """Bind the native view to both authoritative IR roles and its exact emitter.

    Equal native pairs cannot substitute another known class's trace/source for
    the selected image. This is a read-only handoff check, not a new producer.
    """
    for name in ('selected.B', 'selected.T'):
        require(sha256(checked_file(slot, name)) == sha256(checked_file(original, name)),
                'fallback native handoff changed: ' + name)
    cwd = '/evidence/fallback-native-v2/' + case + '/' + side
    actual = [x for x in commands if x['cwd'] == cwd and
              x['argv'][0] == '/build/osprey/targdir/whirl2c/whirl2c']
    expected = ['/build/osprey/targdir/whirl2c/whirl2c', '-cuda',
                '-ft,emitter.phase.trace', '-CLIST:dotc_file=selected.cu',
                '-fB,selected.B', 'source.cu']
    require(len(actual) == 1 and actual[0]['argv'] == expected and
            type(actual[0]['returncode']) is int and actual[0]['returncode'] == 0,
            'fallback emitter command/outcome changed')


def audit_fallback_native(supplement, integrated):
    """Verify both native products and caller traces for every fallback option.

    Reuse requires exact canonical source and native bytes. A new declaration
    order needs both pinned native compilations; identical geometry is not enough.
    Effective host views remain separate from the frozen original request.
    """
    folder = supplement / 'fallback-native-v2'
    rows = read_json(folder / 'report.json')
    exact_ids(rows, 'case', FALLBACK_CASES)
    commands = read_json(folder / 'commands.json')
    known, identities = {}, {}
    for c in sorted((integrated / 'recipes-admitted-final').glob('[0-9][0-9]')):
        known.setdefault(cuda_body_sha256((c / 'selected.cu').read_bytes()), c)
        text = re.findall(r'/\* (MMA4_H_V1 .*?) \*/', (c / 'selected.cu').read_text())
        if text:
            identities.setdefault(text[0], c)
    fresh = 0
    for row in rows:
        c = folder / row['case']
        hashes = [cuda_body_sha256((c / side / 'selected.cu').read_bytes()) for side in ('a', 'b')]
        require(hashes[0] == hashes[1] == row['cuda_body_sha256'], 'fallback CUDA pair changed')
        parent = known.get(hashes[0])
        if parent is None:
            require(row['native_evidence'] == 'fresh_both_sides', 'unqualified native source reuse')
            for side in ('a', 'b'):
                slot = '/evidence/fallback-native-v2/' + row['case'] + '/' + side
                actual = [x for x in commands if x['cwd'] == slot and x['argv'][0] == '/cuda/bin/nvcc']
                expected = [['/cuda/bin/nvcc', '-std=c++11', '-arch=sm_90a', '--fmad=false', '--ftz=false',
                             '-I/open64/osprey/be/whirl2c'] + mode + ['selected.cu', '-o', 'selected.' + ext]
                            for ext, mode in [('ptx', ['--ptx']), ('cubin', ['-cubin', '-Xptxas=-v'])]]
                require([x['argv'] for x in actual] == expected and all(x['returncode'] == 0 for x in actual),
                        'missing paired native compile')
            fresh += 1
        for name in ('selected.B', 'selected.T', 'selected.ptx', 'selected.cubin', 'resources.log', 'sass.log'):
            require(sha256(c / 'a' / name) == sha256(c / 'b' / name), 'fallback executed image changed')
        for side in ('a', 'b'):
            slot = c / side
            original = supplement / 'fallback-pairs-v4' / row['case'] / side
            audit_fallback_handoff(slot, original, row['case'], side, commands)
            if parent:
                old = parent / side if (parent / side).is_dir() else parent
                for name in ('selected.ptx', 'selected.cubin', 'resources.log', 'sass.log'):
                    require(sha256(slot / name) == sha256(old / name), 'reused native bytes changed')
            identity = re.findall(r'/\* (MMA4_H_V1 .*?) \*/', (slot / 'selected.cu').read_text())
            require(len(identity) == 1 and identity[0] in identities, 'unknown effective fallback recipe')
            reference = identities[identity[0]]
            require(sha256(slot / 'request.json') == sha256(reference / 'request.json'), 'effective host view changed')
            contract = host_contract(slot)
            require(contract == read_json(slot / 'host-contract.json'), 'fallback host descriptor changed')
            for alignment in (0, 2):
                validate_events(contract, (slot / ('host-align%d.log' % alignment)).read_text().splitlines())
        known.setdefault(hashes[0], c)
    require(all(x['returncode'] == 0 for x in commands), 'native/host command failure')
    return dict(cases=25, fresh_native_source_pairs=fresh, host_mock_runs=100,
                evidence='whole PTX/cubin/resources/SASS; exact-input reuse only')

def audit_tools(cuda_root, supplement, integrated, original):
    """Require the pinned CUDA bytes and successful Linux version probes now."""
    tools = read_json(integrated / 'dependency-authentication.json')['tools']
    probes = read_json(supplement / 'tools.json')
    exact_ids(probes, 'path', {x['path'] for x in tools})
    for tool in tools:
        row = next(x for x in probes if x['path'] == tool['path'])
        require(sha256(checked_file(cuda_root, tool['path'])) == tool['sha256'] == row['sha256'], 'CUDA tool changed')
        require(row['returncode'] == 0 and row['stdout'] and row['argv'][1:] == ['--version'], 'CUDA tool unavailable')
    expected = {(x['path'], x['sha256']) for x in read_json(integrated / 'compiler-hbt3-final/identity.json')['products']}
    baseline = {(x['path'], x['sha256']) for x in read_json(original / 'compiler-a-final/identity.json')['products']}
    ids = read_json(supplement / 'producer-identity.json')
    for side, wanted in (('baseline', baseline), ('candidate', expected)):
        got = [(x['path'], x['sha256']) for x in ids['products'] if x['build'] == side]
        require(len(got) == 12 and set(got) == wanted, 'wrong paired compiler identity')
    require(ids['source_candidate'] == PRODUCER, 'paired source identity')
    libraries = read_json(supplement / 'library-identity.json')
    for side, parent, name in [('baseline', original, 'compiler-a-final/identity.json'),
                               ('candidate', integrated, 'compiler-hbt3-final/identity.json')]:
        expected = {(x['path'], x['sha256']) for x in read_json(parent / name)['library_closure']}
        observed = [(x['path'], x['sha256']) for x in libraries if x['build'] == side]
        require(len(observed) == 21 and set(observed) == expected, 'build library closure changed')
    return dict(status='passed', installed_tools=4, authenticated_compiler_products=24)


def audit_failure_phase(before, after, case_id):
    """Review raw failure diagnostics separately from independently printed IR.

    The four checkpoint failures acquire the explicitly authorized shadow-only
    observer rows. Keep their raw hashes/diff; selected images and compiler.log
    still compare exactly. This is not an IR/native timestamp exclusion.
    """
    def phase(root):
        """Borrow a phase trace by its actual spelling on either filesystem."""
        found = [p for p in root.iterdir() if p.name.lower() == 'input.t']
        require(len(found) <= 1, 'ambiguous failure phase trace')
        return found[0] if found else None
    left, right = phase(before), phase(after)
    require(bool(left) == bool(right), 'missing failure diagnostics')
    if not left:
        return dict(role='not emitted')
    a, b = left.read_bytes(), right.read_bytes()
    if a == b:
        return dict(role='raw_failure_diagnostics', exact=True, baseline_sha256=sha256(left), candidate_sha256=sha256(right))
    require(case_id.endswith(('checkpoint-failure', 'checkpoint-preserves-output')), 'unexpected changed failure trace')
    lines = b.splitlines(keepends=True)
    added = [line for line in lines if line.startswith(b'AI_BF16_SHADOW 1 ')]
    require(b''.join(line for line in lines if line not in added) == a and len(added) == 61,
            'failure trace contains more than reviewed shadow observer rows')
    for line in added:
        if line.startswith(b'AI_BF16_SHADOW 1 COST'):
            require(b'estimate=unknown measured=0 execution=unchanged' in line, 'failure cost timing claim')
        elif line.startswith(b'AI_BF16_SHADOW 1 SUMMARY'):
            require(b'nominal=0 bounded=0' in line and b'execution=unchanged timing=unknown' in line, 'failure rank authority')
        else:
            require(b'rank=shadow_only GPU_timing=unknown' in line, 'unreviewed failure diagnostic')
    return dict(role='raw_failure_diagnostics', exact=False, baseline_sha256=sha256(left),
                candidate_sha256=sha256(right), reviewed_shadow_rows=len(added))


def compare_h4_reference(before, after):
    """Check the existing CPU simulator's exact output and bounded queue contract.

    executable_pipeline_sim.cpp permits observed pending depth 1..min(2, tiles);
    host-thread scheduling is not a selected device-plan difference. Preserve
    both raw observations and compare all other census/numerical fields exactly.
    """
    def parse(text):
        """Validate one retained simulator trace against its production test invariant."""
        lines = text.splitlines()
        asynchronous = bool(lines and lines[0].startswith('census '))
        census = re.fullmatch(r'census ctas=(\d+) tiles=(\d+) issued=(\d+) completed=(\d+) released=(\d+) max_pending=(\d+)', lines[0]) if asynchronous else None
        require(not asynchronous or census is not None, 'invalid H4 host census')
        index = 1 if asynchronous else 0
        match = re.fullmatch(r'reference_max_error=0 issued_pairs=(\d+) delayed_pairs=(\d+) released_pairs=(\d+) max_pending=(\d+) gpu_verified=no', lines[index])
        require(match is not None and len(lines) == index + 6, 'H4 host numeric result missing')
        issued, delayed, released, pending = map(int, match.groups())
        counts = None
        if asynchronous:
            ctas, tiles, ci, cd, cr, cp = map(int, census.groups())
            require(issued == delayed == released == ci == cd == cr == ctas * tiles and ctas > 0 and tiles > 0 and
                    cp == pending and 1 <= pending <= min(2, tiles), 'H4 queue/readiness/completion invariant')
            counts = [ctas, tiles, ci, cd, cr]
        else:
            require(issued == delayed == released == pending == 0, 'synchronous H4 acquired async work')
        payloads = lines[index + 1:]
        require(all(re.fullmatch(r'PASS H4 ordered_payload=' + str(i) + r' elements=[1-9][0-9]*', line)
                    for i, line in enumerate(payloads)), 'H4 ordered FP32 cases missing')
        return dict(census=counts, payloads=payloads, pending=pending)
    old, new = parse(before), parse(after)
    require(old['census'] == new['census'] and old['payloads'] == new['payloads'], 'H4 host/protocol work changed')
    return dict(baseline_pending=old['pending'], candidate_pending=new['pending'],
                evidence='raw observations retained; existing bounded host-thread schedule contract')


def audit_functional_f32(roots, supplement):
    """Preserve all frozen F32 functional contexts beyond seven native examples."""
    d, h = roots['baseline'], roots['integrated']
    joint = {p.name for p in (d / 'f32-joint').iterdir() if p.is_dir()}
    require(len(joint) == 13, 'frozen joint functional census')
    require(joint == {p.name for p in (h / 'f32-joint').iterdir() if p.is_dir()}, 'joint context omission')
    rows = []
    for name in sorted(joint):
        before, after = d / 'f32-joint' / name, h / 'f32-joint' / name
        names = {p.name for p in before.iterdir() if p.suffix in PRODUCT_SUFFIXES or p.suffix == '.log'}
        if name in {'invalid', 'o0', 'no-output'}:
            names.discard('rejection.log')
            a, b = (before / 'rejection.log').read_text(), (after / 'rejection.log').read_text()
            messages = lambda text: [line for line in text.splitlines() if line.startswith('### gemm_plan_search')]
            require(len(messages(a)) == 1 and messages(a) == messages(b) and
                    not (before / 'gemm.device.B').exists() and not (after / 'gemm.device.B').exists(),
                    'joint expected rejection or atomic no-output changed')
        row = compare_case(before, after, 'functional-joint/' + name, names, empty_logs=True)
        if name in {'invalid', 'o0', 'no-output'}:
            row['expected_rejection'] = dict(message=messages(a)[0], raw_log_bytes_equal=a == b,
                scope='same diagnostic contract and no output; raw debug stacks retained without normalization')
        rows.append(row)
    frozen = [x for x in read_json(d / 'f32-h4/commands.json') if x['label'] == 'driver']
    require(len(frozen) == 18, 'frozen H4 functional census')
    pairs = read_json(supplement / 'f32-h4-pairs/report.json')
    exact_ids(pairs, 'case', {Path(x['cwd']).name for x in frozen})
    for item in frozen:
        name = Path(item['cwd']).name
        expected = [re.sub(r'gemm_hierarchy_checkpoint=[^:]+', 'gemm_hierarchy_checkpoint=retention', x)
                    for x in item['argv']]
        c = supplement / 'f32-h4-pairs' / name
        audit_command_pair(c / 'a', c / 'b', expected)
        for side in ('a', 'b'):
            require(read_json(c / side / 'command.json')['returncode'] == item['returncode'] == 0, 'H4 return status')
        original = d / 'f32-h4' / name
        names = {p.name for p in original.iterdir() if p.suffix in {'.B', '.T'}} | {'compiler.log'}
        # Reopening is mandatory even for old negative-layout fixtures whose
        # original harness kept only B; derive trace roles from frozen images.
        names.update(str(Path(name).with_suffix('.T')) for name in list(names) if name.endswith('.B'))
        for image_name in names:
            if image_name.endswith('.B'):
                require(sha256(checked_file(c / 'a', image_name)) == sha256(checked_file(original, image_name)),
                        'H4 frozen baseline image changed')
        rows.append(compare_case(c / 'a', c / 'b', 'functional-h4/' + name, names))
    old, current = read_json(d / 'f32-h4/report.json'), read_json(h / 'f32-h4/report.json')
    require(len(old['cases']) == len(current['cases']) == 12, 'H4 host-reference coverage')
    for item in old['cases']:
        other = next(x for x in current['cases'] if x['device'] == item['device'] and x['case'] == item['case'])
        compare_h4_reference(item['reference'], other['reference'])
    return rows


def audit_mutations(supplement, integrated):
    """Re-run byte comparisons on real mutated roles, not stored rejection flags."""
    folder = supplement / 'semantic-mutations-v2'
    rows = read_json(folder / 'report.json')
    expected = {'native-instruction', 'native-constant', 'native-resource', 'launch',
                'wait', 'selection', 'PTX', 'source-precision', 'host-setup'}
    exact_ids(rows, 'case', expected)
    original = integrated / 'recipes-admitted-final/24'
    names = {p.name for p in original.iterdir() if p.suffix in PRODUCT_SUFFIXES} | {
        'compiler.log', 'resources.log', 'sass.log', 'request.json', 'host-contract.json'}
    for row in rows:
        result = compare_case(original, folder / row['case'], row['case'], names)
        require(result['disposition'] == 'hardware_requalification_required' and result['changed'] == [row['role']],
                'semantic/native mutation escaped comparator')
    return dict(status='passed', real_mutations_rejected=len(rows), evidence='raw mutants retained; GPU not run')


def audit_closure(review_root, repo, supplement, cuda_root):
    """Recompute cumulative gates and per-case dispositions without producing IR.

    A failed prerequisite raises; the CLI publishes an incomplete report. Case
    differences are retained as blockers. No case acquires hardware acceptance.
    """
    roots, authentication = authenticate(review_root)
    source = audit_source(repo)
    d, h, s = roots['baseline'], roots['integrated'], Path(supplement)
    tools = audit_tools(Path(cuda_root), s, h, roots['original'])
    tools['full_sdk'] = audit_sdk(Path(cuda_root), roots['original'] / 'cuda')
    fallback_native = audit_fallback_native(s, h)
    costs, host, protocol = audit_cost(h, d), audit_host(h), audit_protocol(h)
    mutations = audit_mutations(s, h)
    cases = []
    admitted = h / 'recipes-admitted-final'
    execution_classes = {}
    for c in sorted(admitted.glob('[0-9][0-9]')):
        execution_classes.setdefault(cuda_body_sha256((c / 'selected.cu').read_bytes()), c)
    for role, manifest, pin, oldname in [('original', 'baseline.json', A7, 'repeat-a'),
                                        ('baseline', 'extended-baseline.json', D3, 'recipes-a')]:
        label = 'original' if role == 'original' else 'admitted'
        candidate = h / ('recipes-' + label + '-final')
        local = compare_local(roots[role] / manifest, pin, candidate)
        require(local['cases'] == 33 and not local['changed'], 'protected BF16 corpus changed')
        for c in sorted(candidate.glob('[0-9][0-9]')):
            row = compare_case(roots[role] / oldname / c.name, c, label + '/' + c.name,
                               set(read_json(roots[role] / manifest)['cases'][int(c.name)]['files']))
            reference = execution_classes[cuda_body_sha256((c / 'selected.cu').read_bytes())]
            for name in ('selected.T', 'selected.ptx', 'selected.cubin', 'resources.log'):
                require(sha256(c / name) == sha256(reference / name), 'host execution-class mismatch')
            row['host_evidence'] = dict(equivalent_admitted_case=reference.name,
                scope='exact selected text, CUDA and whole native image; original request retained')
            cases.append(row)
    before, after = read_json(d / 'boundaries-v3/report.json'), read_json(h / 'boundaries-v3/report.json')
    require(len(before) == 44, 'frozen boundary census')
    exact_ids(after, 'id', {x['id'] for x in before})
    for row in before:
        current = next(x for x in after if x['id'] == row['id'])
        require(current == row and row['passed'] is True, 'boundary disposition/controls changed')
        result = compare_case(d / 'boundaries-v3' / row['id'], h / 'boundaries-v3' / row['id'],
                              'boundary/' + row['id'], protected_roles(d / 'boundaries-v3' / row['id']))
        result['expected_refusal'] = 'reject' in row
        if result['expected_refusal']:
            result['phase_diagnostics'] = audit_failure_phase(d / 'boundaries-v3' / row['id'],
                                                              h / 'boundaries-v3' / row['id'], row['id'])
        cases.append(result)
    cases.extend(audit_extra_cases(d, s))
    cases.extend(audit_defaults(d, h, s))
    fallback = read_json(s / 'fallback-pairs-v4/report.json')
    frozen_fallback = read_json(roots['routing'] / 'fallback-parity-v2/report.json')
    exact_ids(frozen_fallback, 'case', FALLBACK_CASES)
    exact_ids(fallback, 'case', FALLBACK_CASES)
    native = read_json(s / 'fallback-native-v2/report.json')
    exact_ids(native, 'case', FALLBACK_CASES)
    for row in fallback:
        c = s / 'fallback-pairs-v4' / row['case']
        frozen = roots['routing'] / 'fallback-parity-v2' / row['case']
        expected_argv = read_json(frozen / 'a/command.json')
        for side in ('a', 'b'):
            audit_record(c / side, expected_argv, 0)
        for name in protected_roles(frozen / 'a'):
            require(sha256(checked_file(c / 'a', name)) == sha256(checked_file(frozen / 'a', name)),
                    'fallback frozen predecessor changed')
        expected = next(x for x in frozen_fallback if x['case'] == row['case'])
        require(all(row[k] == expected[k] for k in ('request', 'packed', 'checkpoint')), 'fallback case relabeled')
        require(sha256(c / 'a/input.B') == sha256(d / 'recipes-a/11/input.B'), 'fallback input changed')
        result = compare_case(c / 'a', c / 'b', 'fallback/' + row['case'], protected_roles(frozen / 'a'))
        result['native_host_evidence'] = 'independent exact pair; fallback-native-v2/' + row['case']
        cases.append(result)
    f32 = read_json(s / 'f32-closure-v4/report.json')
    exact_ids(f32, 'case', F32_CASES)
    for row in f32:
        c = s / 'f32-closure-v4' / row['case']
        image = audit_f32_commands(c, row)
        expected_case = ('f32-' + row['case'] if row['case'].startswith('joint-') else
                         'f32-h4-h20_96gb-' + row['case'][3:])
        for side in ('a', 'b'):
            old = h / 'cost/full-corpus-final' / ('00-' + side) / expected_case / image
            require(sha256(c / side / image) == sha256(old), 'F32 input pair changed')
        result = compare_case(c / 'a', c / 'b', 'f32/' + row['case'], {image, 'selected.T', 'kernel.cu'})
        native = d / 'f32-native-final' / row['case']
        require(cuda_body_sha256((c / 'a/kernel.cu').read_bytes()) == cuda_body_sha256((native / 'kernel.cu').read_bytes()), 'F32 native producer input changed')
        for name in ('kernel.ptx', 'kernel.cubin', 'resources.log'):
            require(sha256(c / name) == sha256(native / name), 'F32 native image changed')
        cases.append(result)
    traced = read_json(h / 'trace-parity/report.json')
    exact_ids(traced, 'case', {'00', '11', '15', '18', '21', '32'})
    for row in traced:
        c = h / 'trace-parity' / row['case']
        names = {p.name for p in c.iterdir() if p.suffix in {'.B', '.T'}}
        cases.append(compare_case(admitted / row['case'], c, 'shadow/' + row['case'], names))
        trace = (c / 'shadow.phase.trace').read_text()
        summary = [line for line in trace.splitlines() if line.startswith('AI_BF16_SHADOW 1 SUMMARY')]
        require(len(summary) == 1 and 'nominal=0 bounded=0' in summary[0] and
                'execution=unchanged timing=unknown' in summary[0], 'shadow rank acquired timing/selection authority')
    cases.extend(audit_functional_f32(roots, s))
    require(len(cases) == 195 and len({x['case'] for x in cases}) == 195, 'closure matrix census')
    blockers = [x['case'] for x in cases if x['disposition'] != 'offline_execution_preserved']
    return dict(schema='open64.hbt4.offline-closure.v1', status='HBT4_OFFLINE_COMPLETE' if not blockers else 'incomplete',
                source=source, authentication=authentication, tools=tools, cost=costs, host=host,
                protocol=protocol, fallback_native=fallback_native, mutations=mutations, cases=cases, protected_cases=len(cases), blockers=blockers,
                evidence_class='fresh downstream audit with authenticated unchanged producers and fresh paired gaps',
                historical_gpu_authentication='unverified', gpu_execution='not_run', gpu_timing='unverified',
                opaque_tensor_map_bits='unverified', automatic_selection=False,
                scope='finite kernel checkpoint and external caller-obligation adapter; no production host PU',
                next_milestone='HBT5 applicable hardware qualification and separately authorized automatic selection')


def main():
    """Publish a new JSON disposition report; never overwrite an existing report."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--review-root', type=Path, required=True)
    parser.add_argument('--repo', type=Path, required=True)
    parser.add_argument('--supplement', type=Path, required=True)
    parser.add_argument('--cuda-root', type=Path, required=True)
    parser.add_argument('--output', type=Path, required=True)
    args = parser.parse_args()
    try:
        report = audit_closure(args.review_root, args.repo, args.supplement, args.cuda_root)
    except (OSError, ValueError, KeyError, TypeError, IndexError, StopIteration, subprocess.CalledProcessError) as error:
        report = dict(schema='open64.hbt4.offline-closure.v1', status='incomplete', blockers=[str(error)],
                      historical_gpu_authentication='unverified', gpu_execution='not_run', gpu_timing='unverified')
    with args.output.open('x') as stream:
        json.dump(report, stream, indent=2, sort_keys=True)
        stream.write('\n')
    print(report['status'])
    return 0 if report['status'] == 'HBT4_OFFLINE_COMPLETE' else 2


if __name__ == '__main__':
    raise SystemExit(main())

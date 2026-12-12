"""Frozen BF16 qualification contracts; no compiler or execution authority.

The receiver and runner share structural checks, not returned acceptance flags.
Reuse Q7 packet reads, H7 device admission and standard diagnostic contracts.
Owner: test infrastructure. See doc/AI-COMPILER-HBT5-BF16-QUALIFICATION.md.
"""
import hashlib
import math
from pathlib import Path
import random
import re
import statistics
import struct
import sys

# Installed packets preserve the existing services in a separate directory.
_services = Path(__file__).resolve().parent.parent / 'services'
if not _services.is_dir():
    _services = Path(__file__).resolve().parents[2] / 'lno/tests'
sys.path.insert(0, str(_services))
from gpu_test_results import loads, canonical
from validate_gpu_results import Packet, read, safe
from validate_mla_q7_results import manifest
from h20_h7_common import eligibility, write, sha
from mla_q7_common import check_sanitizer, sanitizer_flags

SCHEMA = 'open64.hbt5.bf16.packet.v1'
RETURN_ROOT = 'Open64_HBT5_results/'
SIDES = ('baseline', 'candidate')
TOOLS = ('memcheck', 'racecheck', 'initcheck', 'synccheck')
WALL = 'enqueue-stream-complete.us.separate-wall-batch.v1'
EVENT = 'cuda-events.us.separate-device-batch.v1'
ARTIFACTS = {'selected_B', 'selected_T', 'cuda', 'ptx', 'cubin', 'host_contract', 'plan'}


def require(condition, message):
    """Release-build validation never depends on Python assertion settings."""
    if not condition:
        raise ValueError(message)


def digest(data):
    """Identify exact raw bytes, including unnormalized IR and outputs."""
    return hashlib.sha256(data).hexdigest()


def integer(value, low, high):
    """Reject booleans and oversized execution budgets before any allocation."""
    return type(value) is int and low <= value <= high


def inventory(root, expected):
    """Authenticate the complete installed packet, rejecting links and additions."""
    root = Path(root).resolve()
    packet = Packet(root, expected)
    actual = set()
    for path in root.rglob('*'):
        require(not path.is_symlink() and (path.is_dir() or path.is_file()),
                'linked/special packet entry')
        if path.is_file():
            actual.add(path.relative_to(root).as_posix())
    require(actual == set(packet.files) | {'SHA256SUMS'}, 'packet inventory differs')
    require(len(actual) <= 20000, 'packet member budget exceeded')
    for name in packet.files:
        packet.read(name)
    return packet


def artifact(packet, row):
    """Bind a source-owned file reference to its explicit held digest."""
    require(isinstance(row, dict) and set(row) == {'path', 'sha256'}, 'invalid artifact reference')
    raw = packet.read(row['path'])
    require(raw and digest(raw) == row['sha256'], 'empty or substituted artifact')
    return raw


def execution_code_check(packet):
    """Bind executable adapter/services to the packet, even from a source checkout."""
    for name in ('hbt5_contract.py', 'hbt5_runner.py', 'hbt5_return.py', 'hbt5_worker.py'):
        require(digest(Path(__file__).with_name(name).read_bytes()) == packet.files.get('tools/'+name),
                'executing adapter differs from frozen packet: '+name)
    service_names = {name[len('services/'):] for name in packet.files if name.startswith('services/')}
    require(service_names and all('/' not in name for name in service_names),
            'frozen service inventory missing')
    for name in service_names:
        require(digest((_services/name).read_bytes()) == packet.files['services/'+name],
                'executing service differs from frozen packet: '+name)


def policy_check(policy):
    """Admit only an explicit reviewed finite protocol; supply no tolerances."""
    require(policy.get('reviewed') is True and bool(policy.get('reviewer')),
            'numerical/timing policy is not reviewed')
    for key, low, high in [('pairs', 4, 1000), ('warmup', 1, 1000),
                           ('repetitions', 1, 1000), ('bootstrap', 100, 20000),
                           ('step_timeout_seconds', 1, 86400)]:
        require(integer(policy.get(key), low, high), 'invalid protocol ' + key)
    require(policy['pairs'] % 2 == 0, 'rotation requires balanced even pairs')
    require(policy.get('cache') == 'warm-resident-inputs' and
            policy.get('interval') == 'paired-ratio-mean-bootstrap-bonferroni-v1',
            'unsupported cache/interval protocol')
    for key in ('confidence', 'max_regression', 'max_relative_interval'):
        value = policy.get(key)
        require(type(value) in (int, float) and math.isfinite(value), 'invalid ' + key)
    require(.5 < policy['confidence'] < 1 and 0 <= policy['max_regression'] < 1 and
            0 < policy['max_relative_interval'] <= 1, 'invalid statistical limits')


def metadata(root, expected):
    """Validate fixed selected native/host/corpus joins without choosing recipes.

    This authenticates a reviewed packet, not the compiler's semantic proof.
    Producer receipts and complete protected-row mapping must be supplied by
    the compiler owner and held by the receiving reviewer before execution.
    """
    packet = inventory(root, expected)
    table = loads(packet.read('hbt5.json'))
    require(table.get('schema') == SCHEMA and table.get('gpu_device') == 'h20_96gb',
            'only explicitly admitted H20 96GB BF16 packet v1 is supported')
    require(table.get('automatic_promotion') is False and type(table.get('search_invocations')) is int and
            table['search_invocations'] == 0,
            'qualification cannot select/promote/search')
    require(re.fullmatch('[0-9a-f]{64}', table.get('runner_sha256', '')) is not None,
            'runner source identity missing')
    runtime = table.get('target_runtime')
    require(runtime is None or (isinstance(runtime, dict) and
            set(runtime) == {'driver_sha256', 'sanitizer_sha256'} and
            all(re.fullmatch('[0-9a-f]{64}', x) for x in runtime.values())),
            'invalid target runtime pins')
    policy_check(table['policy'])
    for key in ('source_commit', 'baseline_commit'):
        require(re.fullmatch('[0-9a-f]{40}', table.get(key, '')) is not None,
                'full source commit required')
    artifact(packet, table['source_snapshot'])
    artifact(packet, table['producer_receipt'])
    coverage = loads(artifact(packet, table['protected_inventory']))
    require(isinstance(coverage, list) and coverage and len(coverage) <= 10000,
            'protected inventory missing')
    require(all(isinstance(x, str) and safe(x) for x in coverage) and
            len(set(coverage)) == len(coverage), 'ambiguous protected row inventory')
    rows = table['coverage']
    require(len(rows) == len(coverage) and {r['row_id'] for r in rows} == set(coverage),
            'protected row coverage differs')
    cases = table['cases']
    require(0 < len(cases) <= 256, 'empty or unbounded native catalog')
    require(len(cases)*table['policy']['pairs']*8 <= 16000 and
            sum(len(c['variants'])*8 for c in cases) <= 4000,
            'returned invocation metadata exceeds bounded adapter budget')
    ids = [c['id'] for c in cases]
    require(len(set(ids)) == len(ids) and all(re.fullmatch('[a-z0-9_-]{1,80}', x) for x in ids),
            'invalid/duplicate case identity')
    mapped = set()
    for row in rows:
        artifact(packet, row['offline_evidence'])
        require(row['kind'] in ('execute', 'refusal'), 'unknown coverage role')
        if row['kind'] == 'execute':
            require(row['case_id'] in ids, 'unmapped native row')
            mapped.add(row['case_id'])
        else:
            require(row['case_id'] is None, 'refusal row invents a launch')
    require(mapped == set(ids), 'native class absent from protected coverage')
    for case in cases:
        m, n, k = (case[x] for x in ('m', 'n', 'k'))
        require(all(integer(x, 1, 4096) for x in (m, n, k)) and
                2 * (m*k+k*n+m*n) <= 256*1024**2, 'shape/buffer budget exceeded')
        require(case['precision'] == dict(storage='bf16', operand='bf16', accumulator='f32',
                                          result='bf16', conversion='rne'),
                'unsupported source precision contract')
        artifact(packet, case['source_B']); artifact(packet, case['source_T'])
        require(set(case['sides']) == set(SIDES), 'paired source sides required')
        for side in SIDES:
            selected = case['sides'][side]
            require(set(selected['artifacts']) == ARTIFACTS, 'selected artifact census differs')
            for item in selected['artifacts'].values():
                artifact(packet, item)
            host = selected['host']
            require(set(host) == {'abi', 'entry', 'grid', 'threads', 'dynamic_shared_bytes',
                                  'maps', 'source_precision', 'arithmetic'},
                    'unknown/missing selected host ABI field')
            require(loads(artifact(packet, selected['artifacts']['host_contract'])) == host,
                    'selected host contract differs')
            require(host['abi'] in ('bf16-pointers-v1', 'bf16-tma-device-pointers-v1') and
                    re.fullmatch('[A-Za-z_][A-Za-z_0-9]*', host['entry']) is not None,
                    'unsupported argument ABI/entry')
            require(len(host['grid']) == 3 and all(integer(x, 1, 2147483647) for x in host['grid']) and
                    type(host['threads']) is int and host['threads'] in (1, 32, 64, 128, 160, 256, 512) and
                    integer(host['dynamic_shared_bytes'], 0, 232448), 'invalid selected launch')
            require(host['source_precision'] == case['precision'], 'host precision differs')
            require(host['arithmetic'] in ('ordered-f32', 'reassociate-f32') and
                    (host['arithmetic'] == 'ordered-f32' or selected.get('reassociate_permission') is True),
                    'missing arithmetic permission')
            if host['abi'] == 'bf16-tma-device-pointers-v1':
                require(host['maps'] == [dict(dimensions=[k, m], strides=[2*k], box=[64, 64]),
                                         dict(dimensions=[n, k], strides=[2*n], box=[64, 64])] and
                        k % 8 == n % 8 == 0, 'unsupported selected BF16 tensor maps')
            else:
                require(host['maps'] == [], 'pointer ABI carries unexpected descriptors')
        variants = case['variants']
        require(2 <= len(variants) <= 32 and len({v['id'] for v in variants}) == len(variants),
                'changed-input corpus requires distinct variants')
        inputs = set()
        for variant in variants:
            require(re.fullmatch('[a-z0-9_-]{1,80}', variant['id']) is not None, 'unsafe variant')
            a, b = artifact(packet, variant['a']), artifact(packet, variant['b'])
            require(len(a) == 2*m*k and len(b) == 2*k*n, 'BF16 input extent differs')
            inputs.add((digest(a), digest(b)))
            oracle = loads(artifact(packet, variant['oracle_provenance']))
            require(oracle['input_sha256'] == [digest(a), digest(b)] and
                    oracle['precision'] == case['precision'] and oracle['independent'] is True,
                    'independent oracle/source join differs')
            artifact(packet, oracle['implementation'])
            require(set(variant['references']) == set(SIDES), 'paired reference census differs')
            for side in SIDES:
                rule = variant['references'][side]
                require(rule['arithmetic'] == case['sides'][side]['host']['arithmetic'] and
                        oracle['references'][side] == rule, 'oracle arithmetic/reference join differs')
                expected_bytes = artifact(packet, rule['output'])
                require(rule['kind'] in ('bf16-bits', 'bf16-vs-f64'), 'unapproved numerical comparator')
                require(len(expected_bytes) == m*n*(2 if rule['kind'] == 'bf16-bits' else 8),
                        'reference extent differs')
                if rule['kind'] == 'bf16-vs-f64':
                    require(all(type(rule[x]) in (int, float) and math.isfinite(rule[x]) and
                                rule[x] >= 0 for x in ('atol', 'rtol')), 'invalid reviewed tolerance')
        require(len(inputs) == len(variants), 'changed inputs were duplicated')
    return packet, table


def compare_output(actual, expected, rule):
    """Receiver independently compares every BF16 result, including signed zero.

    Exact bits is the default only when explicitly requested. The alternative
    accepts a frozen reviewed error policy against independent FP64 bytes.
    """
    if rule['kind'] == 'bf16-bits':
        require(actual == expected, 'BF16 bitwise oracle mismatch')
        return
    require(len(actual) % 2 == 0 and len(expected) == len(actual)*4, 'output extent differs')
    for (bits,), (ref,) in zip(struct.iter_unpack('<H', actual), struct.iter_unpack('<d', expected)):
        value = struct.unpack('<f', struct.pack('<I', bits << 16))[0]
        if math.isnan(ref):
            good = math.isnan(value)
        elif math.isinf(ref):
            good = value == ref
        elif ref == 0 and value == 0:
            good = math.copysign(1, value) == math.copysign(1, ref)
        else:
            good = math.isfinite(value) and abs(value-ref) <= rule['atol'] + rule['rtol']*abs(ref)
        require(good, 'BF16 independent numerical oracle mismatch')


def matrix(table):
    """Enumerate mandatory changed-input, alignment and repeat invocations."""
    return {(c['id'], v['id'], side, offset, repeat)
            for c in table['cases'] for v in c['variants'] for side in SIDES
            for offset in (0, 2) for repeat in (0, 1)}


def child_command(argv, lane, packet_id, job_id):
    """Validate actual fixed child argv, preserving target path spellings as data."""
    require(isinstance(argv, list) and len(argv) == 14 and all(isinstance(x, str) for x in argv),
            'child command arity differs')
    keys = argv[2::2]
    require(set(keys) == {'--packet', '--expected-sha256', '--output', '--mode', '--store', '--job-id'} and
            len(keys) == len(set(keys)), 'child options differ')
    options = dict(zip(keys, argv[3::2]))
    require(options['--expected-sha256'] == packet_id and options['--job-id'] == job_id and
            options['--mode'] == ('timing' if lane == 'timing' else 'correctness') and
            Path(options['--packet']).is_absolute() and Path(options['--store']).is_absolute() and
            Path(argv[1]) == Path(options['--packet'])/'tools/hbt5_runner.py' and
            Path(options['--output']).is_absolute() and Path(options['--output']).name == lane,
            'child source/output/mode/owner binding differs')
    return (argv[0], argv[1], options['--packet'], options['--store'],
            str(Path(options['--output']).parent))


def paired_summary(rows, policy, comparisons):
    """Recompute balanced paired means and a deterministic familywise interval.

    The explicitly frozen bootstrap is conditional on this finite experiment;
    an interval wider than the reviewed noise budget remains inconclusive.
    """
    require(len(rows) == policy['pairs'], 'missing paired timing samples')
    ratios = []
    for i, row in enumerate(rows):
        require(type(row['pair']) is int and row['pair'] == i and
                row['order'] == list(SIDES if i % 2 == 0 else SIDES[::-1]),
                'paired order or index differs')
        require(set(row['us']) == set(SIDES), 'paired timing side missing')
        for value in row['us'].values():
            require(type(value) in (int, float) and math.isfinite(value) and value > 0,
                    'nonpositive/nonfinite timing sample')
        ratio = row['us']['candidate']/row['us']['baseline']
        require(math.isfinite(ratio) and ratio > 0, 'timing ratio overflow/underflow')
        ratios.append(ratio)
    rng = random.Random(0)
    means = sorted(statistics.mean(rng.choices(ratios, k=len(ratios)))
                   for _ in range(policy['bootstrap']))
    alpha = (1-policy['confidence'])/comparisons/2
    low = means[int(alpha*(len(means)-1))]
    high = means[math.ceil((1-alpha)*(len(means)-1))]
    mean = statistics.mean(ratios)
    stable = (high-low)/mean <= policy['max_relative_interval']
    return dict(mean_ratio=mean, lower=low, upper=high, stable=stable,
                disposition='no_material_regression' if stable and high <= 1+policy['max_regression']
                else 'regression' if stable and low > 1+policy['max_regression'] else 'inconclusive')

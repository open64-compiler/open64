"""Compare a separately pinned local HBT0 reconstruction without GPU claims.

Only the emitter's first timestamp comment is incidental. Every WHIRL byte,
PTX byte, whole cubin and recorded resource/selection byte remains protected.
Design: doc/AI-COMPILER-H20-BF16-TILING-INTEGRATION-DESIGN-v0.1.md.
"""
import argparse
import hashlib
from pathlib import Path
import re

from hbt0_baseline import HEX, checked_file, read_json, sha256

TIMESTAMP = re.compile(rb"\A/\*{55}\n \* C file translated from WHIRL "
                       rb"(?:Mon|Tue|Wed|Thu|Fri|Sat|Sun) "
                       rb"(?:Jan|Feb|Mar|Apr|May|Jun|Jul|Aug|Sep|Oct|Nov|Dec) "
                       rb"[ 0-3][0-9] [0-2][0-9]:[0-5][0-9]:[0-6][0-9] [0-9]{4}\n")
REQUIRED = {'request.json', 'input.B', 'input.T', 'selected.B', 'selected.T',
            'selected.cu', 'selected.ptx', 'selected.cubin', 'compiler.log',
            'resources.log', 'sass.log'}


def cuda_body_sha256(data):
    """Ignore exactly one pinned emitter timestamp line; reject other headers.

    No source is rewritten. All remaining source, including comments, must
    match, and PTX/whole-cubin identity is checked separately by the caller.
    """
    match = TIMESTAMP.match(data)
    if match is None:
        raise ValueError('unrecognized CUDA timestamp header')
    return hashlib.sha256(data[match.end():]).hexdigest()


def compare_local(baseline_path, baseline_sha256, candidate):
    """Verify a candidate against an independently pinned local file inventory.

    The caller protects the manifest pin. Missing, empty, unlisted executable
    products and any changed semantic bytes fail closed. History, host launch
    execution, GPU correctness and timing stay outside this finite corpus gate.
    """
    if not HEX.fullmatch(baseline_sha256) or sha256(baseline_path) != baseline_sha256:
        raise ValueError('local baseline pin mismatch')
    baseline = read_json(baseline_path)
    if (baseline.get('schema') != 'open64.hbt0.local-baseline.v1' or
            baseline.get('lineage') != 'new_offline_reconstruction' or
            baseline.get('historical_gpu_authentication') != 'unverified' or
            baseline.get('gpu_timing') != 'unverified' or
            baseline.get('comparison') != 'exact_except_first_cuda_timestamp_line'):
        raise ValueError('unsupported local lineage or comparison')
    cases = baseline.get('cases', [])
    if not cases or len({case['id'] for case in cases}) != len(cases):
        raise ValueError('empty or duplicate cases')
    candidate = Path(candidate)
    if candidate.is_symlink():
        raise ValueError('symlink candidate root')
    observed = {p.name for p in candidate.iterdir() if re.fullmatch(r'[0-9]{2}', p.name)}
    if observed != {case['id'] for case in cases}:
        raise ValueError('case inventory mismatch')
    changed, incidental = [], []
    for case in cases:
        case_id, files = case['id'], case['files']
        if not re.fullmatch(r'[0-9]{2}', case_id) or not REQUIRED <= set(files):
            raise ValueError('incomplete case inventory')
        root = Path(candidate) / case_id
        # A new image or device product cannot escape review by remaining unlisted.
        products = {path.name for path in root.iterdir()
                    if path.suffix in ('.B', '.cu', '.ptx', '.cubin')}
        if products != {name for name in files if Path(name).suffix in ('.B', '.cu', '.ptx', '.cubin')}:
            raise ValueError('unlisted or missing executable product')
        for name, expected in files.items():
            path = checked_file(root, name)
            if not path.stat().st_size:
                raise ValueError('empty protected artifact: ' + name)
            actual = sha256(path)
            if actual == expected['sha256']:
                continue
            if name == 'selected.cu' and cuda_body_sha256(path.read_bytes()) == expected['body_sha256']:
                incidental.append(case_id + '/' + name)
            else:
                changed.append(case_id + '/' + name)
    return dict(status='changed_local_artifacts' if changed else 'offline_local_repeatability_pass',
                cases=len(cases), changed=changed, incidental_timestamp_only=incidental,
                baseline_sha256=baseline_sha256, historical_gpu_authentication='unverified',
                gpu_execution='not_run', gpu_timing='unverified',
                host_launch_execution='not_run', automatic_promotion=False)


def main():
    """Emit a fresh comparison report without overwriting retained evidence."""
    import json
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--baseline', type=Path, required=True)
    parser.add_argument('--baseline-sha256', required=True)
    parser.add_argument('--candidate', type=Path, required=True)
    parser.add_argument('--output', type=Path, required=True)
    args = parser.parse_args()
    report = compare_local(args.baseline, args.baseline_sha256, args.candidate)
    with args.output.open('x') as stream:
        json.dump(report, stream, indent=2, sort_keys=True)
        stream.write('\n')
    print(report['status'])
    return int(bool(report['changed']))


if __name__ == '__main__':
    raise SystemExit(main())

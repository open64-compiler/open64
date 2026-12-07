"""HBT0 finite host/launch and cost audits; never attest H20 execution.

Read selected WHIRL/CUDA and native resources, using independent finite recipe
expectations. Reuse existing ASM parsing and strict metadata helpers. Design:
doc/AI-COMPILER-H20-BF16-TILING-INTEGRATION-DESIGN-v0.1.md.
"""
import math
from pathlib import Path
import re
import statistics

from ai_matmul_cuda.wgmma_report import ASM
from hbt0_baseline import read_json, sha256
from hbt0_local_compare import cuda_body_sha256


def expected_geometry(request):
    """Return the frozen admitted-corpus oracle, not a production selector.

    Applicable only to the explicitly mocked allocation and two protected
    shapes. Unknown requests fail rather than extrapolating new recipes.
    """
    shape = request['shape']
    compute = request.get('gemm_compute')
    if shape not in ([128, 128, 144], [1024, 1024, 1024]):
        raise ValueError('unqualified oracle shape')
    if compute is None:
        return (0, 0, 1 if request['optimization'] < 3 else 128, 0, 0, False)
    admitted = {'hopper_wgmma', 'hopper_wgmma_register_accumulators',
                'hopper_wgmma_spatial_locality', 'hopper_wgmma_tma_prefetch',
                'hopper_wgmma_tma_packed_store', 'hopper_wgmma_tma_producer_2',
                'hopper_wgmma_tma_producer_3', 'hopper_wgmma_tma_producer_4',
                'hopper_wgmma_tma_atom_64x128', 'hopper_wgmma_tma_tile_128x64',
                'hopper_wgmma_tma_tile_128x128'}
    if compute not in admitted:
        raise ValueError('unknown explicit compute request')
    if shape == [128, 128, 144] or compute == 'hopper_wgmma':
        return (64, 64, 128, 0, 0, False)
    if shape != [1024, 1024, 1024]:
        raise ValueError('unqualified oracle shape')
    if compute in ('hopper_wgmma_register_accumulators', 'hopper_wgmma_spatial_locality'):
        return (64, 64, 128, 0, 0, False)
    if compute in ('hopper_wgmma_tma_prefetch', 'hopper_wgmma_tma_packed_store'):
        return (64, 64, 128, 2, 0, compute.endswith('packed_store'))
    if compute.startswith('hopper_wgmma_tma_producer_'):
        slots = int(compute.rsplit('_', 1)[1])
        if slots not in (2, 3, 4):
            raise ValueError('unqualified producer depth')
        return (64, 64, 160, slots, 0 if slots == 2 else slots * 16384,
                request.get('pack_output_stores', False))
    if compute == 'hopper_wgmma_tma_atom_64x128':
        return (64, 128, 128, 2, 49152, False)
    if compute == 'hopper_wgmma_tma_tile_128x64':
        return (128, 64, 256, 2, 49152, False)
    if compute == 'hopper_wgmma_tma_tile_128x128':
        return (128, 128, 512, 2, 65536, False)
    raise ValueError('unqualified recipe')


def host_contract(case):
    """Cross-check selected representation and freeze caller obligations.

    Metadata is corroborated by actual formals/launch guards, dynamic arrays,
    transfer instructions and cubin resources. The returned descriptor is a
    test adapter contract, not a compiler-generated host PU or queried device.
    """
    case = Path(case)
    request = read_json(case / 'request.json')
    source = (case / 'selected.cu').read_text()
    whirl = (case / 'selected.T').read_text()
    ptx = (case / 'selected.ptx').read_text()
    resources = (case / 'resources.log').read_text()
    m, n, k = request['shape']
    tm, tn, threads, slots, dynamic, packed = expected_geometry(request)
    compact = re.sub(r'\s+', '', source)
    match = re.search(r'extern "C" __global__ void ai_matmul_bf16\((.*?)\)', source, re.S)
    if not match:
        raise ValueError('kernel entry/ABI missing')
    formals = re.findall(r'(_UINT\d+)\s*\*\s*(\w+)', match[1])
    expected_formals = [('_UINT16', x) for x in ('a', 'b', 'c')]
    if slots:
        expected_formals += [('_UINT8', x) for x in ('tma_a', 'tma_b')]
    if formals != expected_formals:
        raise ValueError('kernel ABI differs')
    entry = re.search(r'\.entry ai_matmul_bf16\((.*?)\)', ptx, re.S)
    if not entry or len(re.findall(r'\.param \.u64', entry[1])) != len(formals):
        raise ValueError('native parameter ABI differs')
    if 'Function ai_matmul_bf16:' not in resources:
        raise ValueError('native kernel entry differs')
    if 'dtype=bfloat16' not in whirl or 'attr.accum_dtype=float32' not in whirl:
        raise ValueError('source precision contract missing')
    if tm:
        identities = re.findall(r'/\* (MMA4_H_V1 .*?) \*/', source)
        if len(identities) != 1 or identities[0] not in whirl:
            raise ValueError('selected WHIRL identity differs')
        identity = dict(re.findall(r'(\w+)=([^ ]+)', identities[0]))
        for key, expected in [('M', m), ('N', n), ('K', k), ('threads', threads), ('input', 6), ('output', 6)]:
            if identity.get(key) != str(expected):
                raise ValueError('selected identity ' + key)
        if identity.get('timing') != 'unknown':
            raise ValueError('invented timing')
        for axis, expected in [('x', threads), ('y', 1), ('z', 1)]:
            if '((blockDim).%s)==%dLL' % (axis, expected) not in compact:
                raise ValueError('launch guard differs')
        grid = [n // tn, m // tm, 1]
        for axis, expected in [('x', grid[0]), ('y', grid[1])]:
            if '((blockIdx).%s)<%dLL' % (axis, expected) not in compact:
                raise ValueError('grid coverage differs')
        if bool('delivery=tma' in identities[0]) != bool(slots):
            raise ValueError('TMA selection differs')
        if slots and (identity.get('slots') != str(slots) or
                      'cp.async.bulk.tensor.2d' not in ptx or
                      identity.get('swizzle') != '128'):
            raise ValueError('tensor delivery contract differs')
        if bool('output_store=guarded_bf16_pair' in identities[0]) != packed:
            raise ValueError('packed store selection differs')
    else:
        identity = {}
        grid = [1, 1, 1] if threads == 1 else [(n + 127) // 128, m, 1]
        if 'wgmma.mma_async' in ptx:
            raise ValueError('default unexpectedly tensorized')
    if packed and ('if(((_UINT64)(c)&3ULL)==0ULL)' not in compact or
                   'st.global.b32' not in source or 'cvt.rn.bf16x2.f32' not in ptx):
        raise ValueError('packed alignment/conversion body differs')
    declared_dynamic = bool(re.search(r'extern\s+__shared__', source))
    if declared_dynamic != bool(dynamic):
        raise ValueError('dynamic shared ABI differs')
    if dynamic and identity.get('dynamic_bytes') != str(dynamic):
        raise ValueError('dynamic reservation differs')
    native = re.search(r'REG:(\d+) STACK:(\d+) SHARED:(\d+)', resources)
    if not native:
        raise ValueError('native resource inventory missing')
    static = int(native[3])
    # Native alignment/padding may exceed the logical metadata reservation.
    # Host launch accounting protects the actual cubin allocation plus dynamic.
    maps = []
    if slots:
        for name, dims, stride in [('A', [k, m], k * 2), ('B', [n, k], n * 2)]:
            maps.append(dict(operand=name, dtype='BF16', rank=2, dimensions=dims,
                             byte_strides=[stride], box=[64, 64], element_strides=[1, 1],
                             interleave='none', swizzle=128, l2_promotion='none',
                             oob_fill='none', bytes=128, device_alignment=64))
    return dict(schema='open64.hbt0.host-contract.v1', origin='offline_caller_obligation_adapter',
                compiler_generated_host_pu=False, problem=[m, n, k], entry='ai_matmul_bf16',
                abi=[list(x) for x in formals], grid=grid, block=[threads, 1, 1], launch_count=1,
                static_shared_bytes=static, dynamic_shared_bytes=dynamic,
                max_dynamic_optin_bytes=dynamic if static + dynamic > 49152 else 0,
                logical_shared_bytes=int(identity.get('smem', 0)), slots=slots,
                buffer_bytes=dict(A=m*k*2, B=k*n*2, C=m*n*2), global_repacking=False,
                maps=maps, map_reuse='only while address/shape/stride/dtype unchanged and no in-flight mutation',
                stream='one caller-supplied stream', completion='event synchronize before download/release',
                output_alignment=[4, 2], packed_output=packed, source_body_sha256=cuda_body_sha256((case/'selected.cu').read_bytes()),
                whirl_sha256=sha256(case/'selected.B'), cubin_sha256=sha256(case/'selected.cubin'),
                gpu_execution='not_run', historical_gpu_authentication='unverified', gpu_timing='unverified')


def validate_events(contract, events):
    """Reject host lifetime/order violations in a mock execution trace.

    This audits external caller obligations; it cannot validate real CUDA
    driver behavior, opaque tensor-map bits or GPU completion/races.
    """
    expected = ['bind_A', 'upload_A', 'bind_B', 'upload_B', 'bind_C']
    if contract['slots']:
        expected += ['encode_A', 'encode_B', 'upload_maps', 'setup_complete']
    if contract['max_dynamic_optin_bytes']:
        expected += ['set_dynamic_optin']
    expected += ['launch', 'record_completion', 'wait_completion', 'download_C',
                 'release_C', 'release_B', 'release_A']
    if contract['slots']:
        expected += ['release_maps']
    if events != expected:
        raise ValueError('host event order/lifetime differs')
    return True


def cost_gate(samples, policy):
    """Evaluate fixed independent paired observations without dropping noise.

    Exactly seven complete samples per side are required; finite positive
    observations and all frozen noise/ratio checks must pass. No GPU timing
    is inferred, and this function never launches or retries measurements.
    """
    limits = {'warmups': 1, 'samples': 7, 'maximum_relative_mad': .05,
              'maximum_cpu_median_ratio': 1.10, 'maximum_elapsed_median_ratio': 1.10,
              'maximum_peak_rss_median_ratio': 1.05}
    if any(policy.get(key) != value for key, value in limits.items()) or set(samples) != {'a', 'b'}:
        raise ValueError('invalid frozen cost protocol')
    summary = {}
    for label, rows in samples.items():
        if len(rows) != 7:
            raise ValueError('incomplete cost samples')
        summary[label] = {}
        for metric in ('cpu', 'elapsed', 'rss_kib'):
            values = [row[metric] for row in rows]
            if any(isinstance(x, bool) or not isinstance(x, (float, int)) or x <= 0 or not math.isfinite(x) for x in values):
                raise ValueError('invalid cost observation')
            median = statistics.median(values)
            summary[label][metric] = dict(median=median, relative_mad=statistics.median(abs(x-median) for x in values)/median)
    noise = any(x['relative_mad'] > .05 for metrics in summary.values() for x in metrics.values())
    ratios = {metric:summary['b'][metric]['median']/summary['a'][metric]['median'] for metric in summary['a']}
    passed = not noise and ratios['cpu'] <= 1.10 and ratios['elapsed'] <= 1.10 and ratios['rss_kib'] <= 1.05
    return dict(status='passed' if passed else 'inconclusive_noise' if noise else 'failed_ratio', summary=summary,
                ratios_b_over_a=ratios, gpu_timing='unverified')

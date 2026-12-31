"""Audit repeated DRR0 captures without rewriting their mapped bytes.

Require identical dumps, payloads, tensors and live image bytes. Explain every
raw image difference using measured ABI padding or reserved index-zero rows;
retain the full byte-difference report. This is no semantic profile verifier.
Design: doc/AI-COMPILER-DSL-REGION-DRR0-CAPTURE-v0.2.md.
"""

from __future__ import annotations

import argparse
from collections import Counter
import hashlib
import json
from pathlib import Path
import re
import struct


def require(condition, message):
    """Fail the audit explicitly, including when Python assertions are disabled."""
    if not condition:
        raise ValueError(message)


def digest(data):
    """Identify unchanged bytes while keeping both original files available."""
    return hashlib.sha256(data).hexdigest()


def global_tables(data):
    """Read the existing ELF64 little-endian global table directory, bounded
    by its section. Refuse another ABI instead of guessing record offsets.
    """
    require(data[:6] == b"\x7fELF\x02\x01", "expected ELF64 little-endian WHIRL")
    offset = struct.unpack_from("<Q", data, 40)[0]
    size, count, names_index = struct.unpack_from("<HHH", data, 58)
    require(size == 64 and names_index < count, "unexpected ELF section directory")
    require(offset + size * count <= len(data), "truncated ELF directory")
    rows = [struct.unpack_from("<IIQQQQIIQQ", data, offset + size * i)
            for i in range(count)]
    names_row = rows[names_index]
    names = data[names_row[4]:names_row[4] + names_row[5]]
    section = next(row for row in rows
                   if names[row[0]:].split(b"\0", 1)[0] == b".WHIRL.globals")
    base, length = section[4:6]
    require(base + length <= len(data), "truncated globals")
    header_size, entries = struct.unpack_from("<II", data, base)
    require(entries == 16 and header_size == 8 + 24 * entries,
            "unreviewed global directory layout")
    tables = []
    for i in range(entries):
        start, length, entry_size, alignment, kind = struct.unpack_from(
            "<QQIHH", data, base + 8 + 24 * i
        )
        require(start + length <= section[5], "global table escapes section")
        tables.append(dict(start=base + start, size=length,
                           entry_size=entry_size, kind=kind))
    return tables


def compare_images(first, second, layout):
    """Require all differences to be within explicitly measured unused bytes.
    The source writer copies complete records; no valid table field is ignored.
    """
    require(len(first) == len(second), "image sizes differ")
    tables = global_tables(first)
    require(tables == global_tables(second), "global directories differ")
    expected = {"TY_size": 40, "TY_data_end": 36, "PU_size": 32,
                "PU_lexical": 12, "PU_misc": 16, "PU_gp": 20,
                "PU_src_lang": 21, "PU_flags": 24, "ST_size": 64,
                "INITO_size": 8, "ST_ATTR_size": 16}
    require(layout == expected, "ABI padding needs a new review")
    required_sizes = {2: 64, 3: 40, 4: 32, 12: 8, 15: 16}
    for table in tables:
        if table["kind"] in required_sizes:
            require(table["entry_size"] == required_sizes[table["kind"]],
                    "mapped row does not match measured ABI")
    differences = []
    for offset, (a, b) in enumerate(zip(first, second)):
        if a == b:
            continue
        table = next((row for row in tables
                      if row["start"] <= offset < row["start"] + row["size"]), None)
        require(table is not None, f"difference outside global tables at {offset}")
        row, member = divmod(offset - table["start"], table["entry_size"])
        kind = table["kind"]
        if kind in (2, 12, 15) and row == 0:
            reason = "reserved_index_zero"
        elif kind == 3 and 36 <= member < 40:
            reason = "TY_tail_padding"
        elif kind == 4 and (13 <= member < 16 or member == 23):
            reason = "PU_alignment_padding"
        else:
            raise ValueError(f"live byte differs at {offset}: table {kind}, row {row}, member {member}")
        differences.append(dict(offset=offset, table=kind, row=row,
                                member=member, first=a, second=b, reason=reason))
    return differences


def audit(root):
    """Check all six declared contract forms and the callable reference, keeping
    declared legacy rows distinct from future independently derived authority.
    """
    layout = json.loads((root / "logs/layout-probe.log").read_text())
    cases = {
        "bottleneck": ("bottleneck", {"cnn.bottleneck.v1": 2}),
        "resnet": ("resnet", {"cnn.basic_block.v1": 2}),
        "prefill": ("prefill", {"transformer.prefill.v1": 1,
                                 "transformer.decoder_layer.v1": 2}),
        "decode": ("decode", {"transformer.decode.v1": 1,
                               "transformer.decoder_layer.v2": 2}),
        "resnet20-callable": ("resnet", {"cnn.basic_block.v1": 5}),
    }
    results = {}
    for label, (stem, contracts) in cases.items():
        first, second = root / "qualified" / label, root / "repeat" / label
        text = (first / (stem + ".T")).read_text()
        require(Counter(re.findall(r"contract=([^\s]+)", text)) == contracts,
                f"wrong declared contract census: {label}")
        require("LOC 1 " in text and "source files:" in text,
                f"missing source interleave: {label}")
        require(not re.search(r"\b(?:OPR_DSL|MDSL)\b", text), "private escape in dump")
        for suffix in ("T", "safetensors"):
            name = stem + "." + suffix
            require((first / name).read_bytes() == (second / name).read_bytes(),
                    f"repeat mismatch: {label}/{name}")
        for family in ("inputs", "weights", "eager-outputs"):
            before = {p.name: p.read_bytes() for p in (first / family).iterdir()}
            after = {p.name: p.read_bytes() for p in (second / family).iterdir()}
            require(before == after, f"tensor repeat mismatch: {label}/{family}")
        a, b = (first / (stem + ".B")).read_bytes(), (second / (stem + ".B")).read_bytes()
        differences = compare_images(a, b, layout)
        results[label] = dict(
            contracts=contracts, image_sha256=digest(a), repeat_image_sha256=digest(b),
            trace_sha256=digest((first / (stem + ".T")).read_bytes()),
            payload_sha256=digest((first / (stem + ".safetensors")).read_bytes()),
            raw_byte_identical=a == b, live_bytes_identical=True,
            differences=differences,
            difference_census=dict(Counter(row["reason"] for row in differences)),
            elf_machine=struct.unpack_from("<H", a, 18)[0],
        )
    manifest = json.loads((root / "qualified/bottleneck/manifest.json").read_text())
    operations = manifest["graph_operators"]
    census = Counter(op["name"] for op in operations)
    require(census["cnn.conv2d"] == 7 and census["cnn.batch_norm_infer"] == 7
            and census["common.residual_add"] == 2, "Bottleneck paths changed")
    convs = {op["metadata"]["fx_target"]: op["attrs"]
             for op in operations if op["name"] == "cnn.conv2d"}
    for block in (0, 1):
        for conv, kernel in ((1, "1,1"), (2, "3,3"), (3, "1,1")):
            attrs = convs[f"blocks.{block}.conv{conv}"]
            require(attrs["attr.kernel_shape"] == kernel, "wrong Bottleneck kernel")
            require(attrs["attr.stride"] == ("2,2" if block == 1 and conv == 2 else "1,1"),
                    "wrong Bottleneck stride")
    require("blocks.0.downsample.0" not in convs and
            convs["blocks.1.downsample.0"]["attr.stride"] == "2,2",
            "identity/projection contrast missing")
    decode = (root / "qualified/decode/decode.T").read_text()
    names = re.findall(r"STATE \[\d+\] name=([^ ]+)", decode)
    require(names == [f"layer{i}.{role}_cache" for i in (0, 1) for role in ("key", "value")],
            "declared decode state identity/order changed")
    effects = re.findall(r"EFFECT \[\d+\] node=(\d+) state=(\d+) ordinal=(\d+) kind=modify", decode)
    require(len(effects) == 4 and [int(row[1]) for row in effects] == [1, 2, 3, 4]
            and [int(row[2]) for row in effects] == [0, 1, 0, 1]
            and effects[0][0] == effects[1][0] and effects[2][0] == effects[3][0]
            and effects[0][0] != effects[2][0], "declared decode effect joins changed")
    callable_text = (root / "qualified/resnet20-callable/resnet.T").read_text()
    require(len(re.findall(r"^FUNC_ENTRY", callable_text, re.M)) == 6,
            "callable CNN PU census changed")
    require(len(re.findall(r"^ +[A-Z0-9]*CALL ", callable_text, re.M)) == 9,
            "callable CNN call census changed")
    require(len(re.findall(r"^  \[\d+\] callsite=\d+ callee=", callable_text, re.M)) == 129,
            "callable CNN argument-binding census changed")
    # Counterexamples prove that unused-byte handling cannot hide a live edit.
    original = (root / "qualified/bottleneck/bottleneck.B").read_bytes()
    ty = next(row for row in global_tables(original) if row["kind"] == 3)
    for offset in (0, ty["start"] + ty["entry_size"]):
        mutated = bytearray(original)
        mutated[offset] ^= 1
        try:
            compare_images(original, bytes(mutated), layout)
        except ValueError:
            pass
        else:
            raise ValueError("audit accepted a live/header byte mutation")
    return dict(status="passed", cases=results, bottleneck_operator_census=dict(census),
                mutation_negatives=2, decoded_effects=effects,
                semantic_profile_or_state_authority_proof=False)


def main():
    """Write a fresh audit report, refusing replacement of retained evidence."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("root", type=Path)
    parser.add_argument("--output", type=Path, required=True)
    args = parser.parse_args()
    report = audit(args.root)
    with args.output.open("x") as stream:
        stream.write(json.dumps(report, indent=2, sort_keys=True) + "\n")
    print("DRR0 repeat, topology, source, declared-state and live-byte checks passed")


if __name__ == "__main__":
    main()

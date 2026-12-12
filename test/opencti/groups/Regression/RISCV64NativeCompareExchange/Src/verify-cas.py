"""Check LLVM LR/SC ordering and the encoded compare-exchange reservation."""
from pathlib import Path
import re
import sys

WORD_OR_XLEN = {
    "cas_word": ("lr.w.aqrl", "sc.w.rl"),
    "cas_xlen": ("lr.d", "sc.d.rl"),
    "cas_discard": ("lr.w.aq", "sc.w.rl"),
    "cas_indirect": ("lr.w.aq", "sc.w"),
    "cas_formals": ("lr.w.aq", "sc.w.rl"),
}
SCALAR_LOCALS = {
    "cas_local_word": ("lr.w", "sc.w"),
    "cas_conditional_word": ("lr.w.aq", "sc.w.rl"),
}
BYTE_OR_HALFWORD = {
    "cas_byte": ("lr.w.aqrl", "sc.w.rl"),
    "cas_half": ("lr.w", "sc.w"),
    "cas_byte_discard": ("lr.w.aq", "sc.w.rl"),
    "cas_half_indirect": ("lr.w.aq", "sc.w.rl"),
}


def read_assembly(path):
    """Collect the ordered reservation operations for each source procedure."""
    procedures = {}
    active = None
    for raw in path.read_text().splitlines():
        line = raw.split("#", 1)[0].strip()
        label = re.fullmatch(r"(\w+):", line)
        if label:
            active = label[1]
            procedures[active] = []
        if active and re.match(r"^(lr\.|sc\.|amo\w+\.|fence)", line):
            procedures[active].append(line.split()[0])
    return procedures


def field(bits, start, count=5):
    """Extract a register or another unsigned instruction bit field."""
    return (bits >> start) & ((1 << count) - 1)


def branch_offset(bits):
    """Decode a signed B-type displacement relative to the branch PC."""
    offset = (field(bits, 31, 1) << 12) | (field(bits, 7, 1) << 11)
    offset |= (field(bits, 25, 6) << 5) | (field(bits, 8, 4) << 1)
    return offset - (1 << 13) if offset & (1 << 12) else offset


mode = sys.argv[1]
masked = mode == "masked"
expected_procedures = {
    "locals": SCALAR_LOCALS, "masked": BYTE_OR_HALFWORD, "cas": WORD_OR_XLEN,
}[mode]
for path in map(Path, sys.argv[2:4]):
    procedures = read_assembly(path)
    for name, pair in expected_procedures.items():
        assert procedures.get(name) == list(pair), (path, name, procedures.get(name), pair)
        print(path, name, " | ".join(pair))

object_dump = Path(sys.argv[4]).read_text()
instruction = re.compile(r"^\s*([0-9a-f]+):\s+([0-9a-f]{8})\s+(\S+)", re.M)
rows = [(int(addr, 16), int(bits, 16), name) for addr, bits, name in instruction.findall(object_dump)]
loops = 0

for index, (address, lr, name) in enumerate(rows):
    if not name.startswith("lr."):
        continue
    length = 8 if masked else 4
    group = rows[index:index + length]
    assert [pos - address for pos, _, _ in group] == list(range(0, 4 * length, 4))
    mismatch_row = 2 if masked else 1
    assert group[mismatch_row][2] == group[-1][2] == "bne" and group[-2][2].startswith("sc.")
    mismatch, sc, retry = group[mismatch_row][1], group[-2][1], group[-1][1]
    observed, base = field(lr, 7), field(lr, 15)
    expected, status = field(mismatch, 20), field(sc, 7)
    assert field(lr, 20) == 0 and field(sc, 15) == base
    assert field(lr, 12, 3) == field(sc, 12, 3)
    if masked:
        assert [row[2] for row in group[3:6]] == ["xor", "and", "xor"]
        assert group[1][2] == "and"
        compare, delta, limit, merge = [group[pos][1] for pos in (1, 3, 4, 5)]
        mask, desired = field(compare, 20), field(delta, 20)
        assert len({0, observed, base, expected, desired, status, mask}) == 7
        assert field(compare, 15) == field(delta, 15) == field(merge, 20) == observed
        assert field(compare, 7) == field(delta, 7) == field(limit, 7) == field(merge, 7) == status
        assert field(limit, 15) == field(merge, 15) == field(sc, 20) == status
        assert field(limit, 20) == mask and field(mismatch, 15) == status
    else:
        assert len({0, observed, base, expected, field(sc, 20), status}) == 6
        assert field(mismatch, 15) == observed
    assert branch_offset(mismatch) == 4 * (length - mismatch_row)
    assert field(retry, 15) == status and field(retry, 20) == 0
    assert branch_offset(retry) == -4 * (length - 1)
    print(f"0x{address:x} mismatch skips SC; failed SC retries with no intervening memory access")
    loops += 1
assert loops == len(expected_procedures)

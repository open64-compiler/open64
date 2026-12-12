"""Check LLVM LR/SC ordering and the encoded compare-exchange reservation."""
from pathlib import Path
import re
import sys

EXPECTED = {
    "cas_word": ("lr.w.aqrl", "sc.w.rl"),
    "cas_xlen": ("lr.d", "sc.d.rl"),
    "cas_discard": ("lr.w.aq", "sc.w.rl"),
    "cas_indirect": ("lr.w.aq", "sc.w"),
    "cas_formals": ("lr.w.aq", "sc.w.rl"),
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


for path in map(Path, sys.argv[1:3]):
    procedures = read_assembly(path)
    for name, pair in EXPECTED.items():
        assert procedures.get(name) == list(pair), (path, name, procedures.get(name), pair)
        print(path, name, " | ".join(pair))

object_dump = Path(sys.argv[3]).read_text()
instruction = re.compile(r"^\s*([0-9a-f]+):\s+([0-9a-f]{8})\s+(\S+)", re.M)
rows = [(int(addr, 16), int(bits, 16), name) for addr, bits, name in instruction.findall(object_dump)]
loops = 0

for index, (address, lr, name) in enumerate(rows):
    if not name.startswith("lr."):
        continue
    group = rows[index:index + 4]
    assert [pos - address for pos, _, _ in group] == [0, 4, 8, 12]
    assert group[1][2] == group[3][2] == "bne" and group[2][2].startswith("sc.")
    _, mismatch, sc, retry = [bits for _, bits, _ in group]
    observed, base = field(lr, 7), field(lr, 15)
    expected, desired, status = field(mismatch, 20), field(sc, 20), field(sc, 7)
    assert len({0, observed, base, expected, desired, status}) == 6
    assert field(lr, 20) == 0 and field(sc, 15) == base
    assert field(lr, 12, 3) == field(sc, 12, 3)
    assert field(mismatch, 15) == observed and branch_offset(mismatch) == 12
    assert field(retry, 15) == status and field(retry, 20) == 0 and branch_offset(retry) == -12
    print(f"0x{address:x} mismatch skips SC; failed SC retries with no intervening memory access")
    loops += 1
assert loops == len(EXPECTED)

"""Check LLVM selections and the live operands of each RV64 reservation."""
from pathlib import Path
import re
import sys

EXPECTED = {
    "byte_fetch_add": ("lr.w", "sc.w"),
    "byte_fetch_sub": ("lr.w", "sc.w.rl"),
    "byte_and_fetch": ("amoand.w.aq",),
    "byte_exchange": ("lr.w.aq", "sc.w.rl"),
    "half_add_fetch": ("lr.w.aqrl", "sc.w.rl"),
    "half_fetch_or": ("amoor.w.aq",),
    "half_xor_fetch": ("amoxor.w",),
    "half_discard_nand": ("lr.w.aq", "sc.w.rl"),
    "half_nand_fetch": ("lr.w.aqrl", "sc.w.rl"),
}
UPDATES = {
    "byte_fetch_add": ("add",),
    "byte_fetch_sub": ("sub",),
    "byte_exchange": (),
    "half_add_fetch": ("add",),
    "half_discard_nand": ("and", "xori"),
    "half_nand_fetch": ("and", "xori"),
}


def selections(path):
    """Return each procedure's memory operation and order suffixes."""
    procedures = {}
    for raw in path.read_text().splitlines():
        line = raw.split("#", 1)[0].strip()
        label = re.fullmatch(r"(\w+):", line)
        if label:
            active = procedures.setdefault(label[1], [])
        if procedures and re.match(r"^(lr\.|sc\.|amo\w+\.|fence)", line):
            active.append(line.split()[0])
    return procedures


def field(bits, low, count=5):
    """Decode a register or an unsigned field from a fixed-width instruction."""
    return (bits >> low) & ((1 << count) - 1)


def branch_offset(bits):
    """Return a signed B-type displacement relative to the branch PC."""
    offset = (field(bits, 31, 1) << 12) | (field(bits, 7, 1) << 11)
    offset |= (field(bits, 25, 6) << 5) | (field(bits, 8, 4) << 1)
    return offset - (1 << 13) if offset & (1 << 12) else offset


for path in map(Path, sys.argv[1:3]):
    procedures = selections(path)
    for name, expected in EXPECTED.items():
        assert procedures.get(name) == list(expected), (path, name, procedures.get(name), expected)
        print(path, name, " | ".join(expected))

object_dump = Path(sys.argv[3]).read_text()
procedure_heading = re.compile(r"^\s*[0-9a-f]+ <(\w+)>:", re.M)
instruction = re.compile(r"^\s*([0-9a-f]+):\s+([0-9a-f]{8})\s+(\S+)", re.M)
headings = list(procedure_heading.finditer(object_dump))
for name, update in UPDATES.items():
    heading = next(index for index, item in enumerate(headings) if item[1] == name)
    end = headings[heading + 1].start() if heading + 1 < len(headings) else len(object_dump)
    body = object_dump[headings[heading].end():end]
    rows = [(int(pos, 16), int(bits, 16), mnemonic) for pos, bits, mnemonic in instruction.findall(body)]
    start = next(index for index, row in enumerate(rows) if row[2].startswith("lr."))
    window = rows[start:start + len(update) + 6]
    origin, lr, _ = window[0]
    assert [pos - origin for pos, _, _ in window] == list(range(0, 4 * len(window), 4)), name
    expected = (*EXPECTED[name][:1], *update, "xor", "and", "xor", EXPECTED[name][1], "bne")
    assert tuple(row[2] for row in window) == expected, name
    old, base = field(lr, 7), field(lr, 15)
    delta, masked, merge, sc, retry = [row[1] for row in window[-5:]]
    scratch, mask = field(sc, 7), field(masked, 20)
    shifted = field(window[1][1], 20) if update else field(delta, 15)
    assert len({0, old, base, scratch, mask, shifted}) == 6, name
    assert field(sc, 15) == base and field(sc, 20) == scratch
    assert field(delta, 7) == field(masked, 7) == field(merge, 7) == scratch
    assert field(delta, 20) == field(merge, 20) == old
    assert field(masked, 15) == field(merge, 15) == scratch
    assert field(retry, 15) == scratch and field(retry, 20) == 0
    assert branch_offset(retry) == -4 * (len(window) - 1)
    print(f"{name} at 0x{origin:x}: {len(window)} instructions with same-address word reservation")

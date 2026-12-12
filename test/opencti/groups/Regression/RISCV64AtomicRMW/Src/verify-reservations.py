"""Validate the late LR/SC loop at its instruction and register boundaries."""
from pathlib import Path
import re
import sys

EXPECTED = {
    "fetch_nand32_relaxed": ("lr.w", "sc.w"),
    "nand_fetch32_release": ("lr.w", "sc.w.rl"),
    "fetch_nand64_acquire": ("lr.d.aq", "sc.d"),
    "fetch_nand64_acqrel": ("lr.d.aq", "sc.d.rl"),
    "nand_fetch64_seq": ("lr.d.aqrl", "sc.d.rl"),
    "nand_discard": ("lr.w.aqrl", "sc.w.rl"),
}


def read_assembly(path):
    """Collect each source procedure's LR and SC order and width."""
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


for path in map(Path, sys.argv[1:3]):
    procedures = read_assembly(path)
    for name, pair in EXPECTED.items():
        if procedures.get(name) != list(pair):
            raise SystemExit(f"{path} {name}: {procedures.get(name)} != {pair}")
        print(path, name, " | ".join(pair))

object_dump = Path(sys.argv[3]).read_text()
instruction = re.compile(r"^\s*([0-9a-f]+):\s+([0-9a-f]{8})\s+(\S+)", re.M)
rows = [(int(addr, 16), int(bits, 16), name) for addr, bits, name in instruction.findall(object_dump)]
loops = 0


def field(bits, start, count=5):
    return (bits >> start) & ((1 << count) - 1)


for index, (address, lr, name) in enumerate(rows):
    if not name.startswith("lr."):
        continue
    group = rows[index:index + 5]
    assert [pos - address for pos, _, _ in group] == [0, 4, 8, 12, 16]
    assert [name for _, _, name in group[1:]] in (
        ["and", "xori", "sc.w", "bne"],
        ["and", "xori", "sc.w.rl", "bne"],
        ["and", "xori", "sc.d", "bne"],
        ["and", "xori", "sc.d.rl", "bne"],
    )
    _, bit_and, bit_not, sc, retry = [bits for _, bits, _ in group]
    lr_result = field(lr, 7)
    address_reg = field(lr, 15)
    value = field(bit_and, 20)
    scratch = field(bit_and, 7)
    assert lr_result != scratch
    assert {lr_result, scratch}.isdisjoint({0, address_reg, value})
    assert field(lr, 20) == 0 and field(sc, 15) == address_reg
    assert field(lr, 12, 3) == field(sc, 12, 3)
    assert field(bit_and, 15) == lr_result
    assert field(bit_not, 7) == field(bit_not, 15) == scratch
    assert field(bit_not, 20, 12) == 0xfff
    assert field(sc, 7) == field(sc, 20) == scratch
    assert field(retry, 15) == scratch and field(retry, 20) == 0
    offset = (field(retry, 31, 1) << 12) | (field(retry, 7, 1) << 11)
    offset |= (field(retry, 25, 6) << 5) | (field(retry, 8, 4) << 1)
    assert offset == (1 << 13) - 16
    print(f"0x{address:x} constrained five-instruction LR/SC loop")
    loops += 1
assert loops == len(EXPECTED)

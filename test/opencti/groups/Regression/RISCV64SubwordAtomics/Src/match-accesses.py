"""Compare subword access widths and fence placement."""
from pathlib import Path
import re
import sys

EXPECTED = {
    "load_byte": ["load8", "fence r,rw"],
    "load_half": ["fence rw,rw", "load16", "fence r,rw"],
    "load_half_to_int": ["load16"],
    "store_byte": ["fence rw,w", "sb"],
    "store_half": ["fence rw,w", "sh", "fence rw,rw"],
    "load_into_byte": ["load8", "fence r,rw", "sb"],
    "store_from_half": ["load16", "fence rw,w", "sh"],
}

for path in map(Path, sys.argv[1:]):
    active = None
    operations = {}
    for raw in path.read_text().splitlines():
        line = raw.split("#", 1)[0].strip()
        label = re.fullmatch(r"(\w+):", line)
        if label:
            active = label[1]
            operations[active] = []
        if active is None:
            continue
        if line.startswith("fence"):
            operations[active].append("fence " + "".join(line.split()[1:]))
        if re.match(r"^(?:lbu?|lhu?|lwu?|ld|sb|sh|sw|sd)\s", line):
            if not re.search(r"\((sp|s0)\)", line):
                op = line.split()[0]
                # LLVM may extend a narrow value when reloading its spill.
                # The assembly caller tests the final ABI register extension.
                widths = {"lb": "load8", "lbu": "load8", "lh": "load16", "lhu": "load16"}
                operations[active].append(widths.get(op, op))
    for name, expected in EXPECTED.items():
        if operations.get(name) != expected:
            raise SystemExit(f"{path} {name}: {operations.get(name)} != {expected}")
        print(path, name, " | ".join(expected))

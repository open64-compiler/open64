"""Compare the atomic operations selected for implicit C11 syntax."""
from pathlib import Path
import re
import sys

EXPECTED = {
    "load_implicit": ["fence rw,rw", "lw", "fence r,rw"],
    "store_implicit": ["fence rw,w", "sw", "fence rw,rw"],
    "increment_implicit": ["amoadd.w.aqrl"],
    "decrement_implicit": ["amoadd.w.aqrl"],
    "add_implicit": ["amoadd.w.aqrl"],
    "xor_implicit": ["amoxor.d.aqrl"],
    "load_byte_implicit": ["fence rw,rw", "load8", "fence r,rw"],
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
        elif re.match(r"^(?:amo\w+\.|lr\.|sc\.)", line):
            operations[active].append(line.split()[0])
        elif re.match(r"^(?:lbu?|lhu?|lwu?|ld|sb|sh|sw|sd)\s", line):
            if not re.search(r"\((sp|s0)\)", line):
                op = line.split()[0]
                operations[active].append("load8" if op in {"lb", "lbu"} else op)
    for name, expected in EXPECTED.items():
        if operations.get(name) != expected:
            raise SystemExit(f"{path} {name}: {operations.get(name)} != {expected}")
        print(path, name, " | ".join(expected))

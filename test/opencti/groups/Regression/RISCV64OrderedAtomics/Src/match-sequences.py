"""Compare Clang and Open64 memory instructions and fences per procedure."""
from pathlib import Path
import re
import sys

EXPECTED = {
    "load_relaxed": ["lw"],
    "load_consume": ["lw", "fence r,rw"],
    "load_acquire": ["lw", "fence r,rw"],
    "load_seq": ["fence rw,rw", "ld", "fence r,rw"],
    "load_discard": ["lw", "fence r,rw"],
    "store_release": ["fence rw,w", "sw"],
    "store_seq": ["fence rw,w", "sd", "fence rw,rw"],
    "store_then_load": ["fence rw,w", "sw", "lw", "fence r,rw"],
    "load_to_word": ["fence rw,rw", "lw", "fence r,rw", "sw"],
    "store_from_xlen": ["ld", "fence rw,w", "sd"],
    "thread_fence_acq": ["fence r,rw"],
    "thread_fence_rel": ["fence rw,w"],
    "thread_fence_both": ["fence.tso"],
    "thread_fence_seq": ["fence rw,rw"],
    "thread_fence_relaxed": [],
    "signal_fence_seq": [],
}


def sequences(source):
    """Read only source-level memory accesses, excluding the harness frames."""
    observed = {}
    active = None
    for raw in source.read_text().splitlines():
        line = raw.split("#", 1)[0].strip()
        label = re.fullmatch(r"(\w+):", line)
        if label:
            active = label[1]
            observed[active] = []
        if active is None:
            continue
        if line.startswith("fence"):
            observed[active].append(line.split()[0] + (
                " " + "".join(line.split()[1:]) if line.split()[1:] else ""
            ))
        elif re.match(r"^(?:lbu?|lhu?|lwu?|ld|sb|sh|sw|sd)\s", line):
            if not re.search(r"\((sp|s0)\)", line):
                observed[active].append(line.split()[0])
        elif re.match(r"^(amo\w*|lr\.|sc\.)", line):
            observed[active].append(line.split()[0])
    return observed


for path in map(Path, sys.argv[1:]):
    actual = sequences(path)
    for name, expected in EXPECTED.items():
        if actual.get(name) != expected:
            raise SystemExit(f"{path} {name}: {actual.get(name)} != {expected}")
        print(path, name, " | ".join(expected))

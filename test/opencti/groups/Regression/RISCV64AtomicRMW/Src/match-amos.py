"""Require one direct AMO with the expected width and order per procedure."""
from pathlib import Path
import re
import sys

EXPECTED = {
    "c11_add_acq_rel": "amoadd.w.aqrl",
    "add_fetch_release": "amoadd.w.rl",
    "fetch_sub_acquire": "amoadd.d.aq",
    "fetch_xor_discard": "amoxor.d.aqrl",
    "and_fetch_relaxed": "amoand.w",
    "or_fetch_consume": "amoor.d.aq",
    "exchange_seq": "amoswap.d.aqrl",
    "home_update": "amoadd.w",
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
        if active and re.match(r"^(amo\w+\.|lr\.|sc\.|fence)", line):
            operations[active].append(line.split()[0])
    for name, expected in EXPECTED.items():
        if operations.get(name) != [expected]:
            raise SystemExit(f"{path} {name}: {operations.get(name)} != {expected}")
        print(path, name, expected)
